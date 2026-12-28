use rusqlite::{params, Connection, OpenFlags, OptionalExtension};
use std::{
    fs::{self, OpenOptions},
    io::Read,
    path::{Path, PathBuf},
    time::Duration,
};

const APPLICATION_ID: i64 = 0x4d435458;
const SCHEMA_VERSION: i64 = 3;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum InstallationPhase {
    Installing,
    Complete,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Installation {
    pub user_id: String,
    pub device_name: String,
    pub phase: InstallationPhase,
}

#[derive(Debug)]
pub enum StoreError {
    Io(std::io::Error),
    Database(rusqlite::Error),
    InvalidIdentity,
    InvalidStore,
    IdentityMismatch,
    AlreadyOpen,
    InvalidLifecycle,
    SnapshotNotReady,
    ReconciliationRequired,
    WriterRetired,
}

impl std::fmt::Display for StoreError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Io(error) => write!(f, "Installation storage I/O failed: {error}"),
            Self::Database(error) => write!(f, "Installation database failed: {error}"),
            Self::InvalidIdentity => f.write_str("Invalid installation identity"),
            Self::InvalidStore => f.write_str("Invalid or incompatible installation store"),
            Self::IdentityMismatch => f.write_str("Installation identity does not match"),
            Self::AlreadyOpen => f.write_str("Installation is already open by another process"),
            Self::InvalidLifecycle => {
                f.write_str("Invalid installation runtime lifecycle transition")
            }
            Self::SnapshotNotReady => {
                f.write_str("Installation is not ready for an offline snapshot")
            }
            Self::ReconciliationRequired => {
                f.write_str("Restored installation requires reconciliation before writing")
            }
            Self::WriterRetired => f.write_str("Installation writer has been locally retired"),
        }
    }
}

impl std::error::Error for StoreError {}

impl From<std::io::Error> for StoreError {
    fn from(error: std::io::Error) -> Self {
        Self::Io(error)
    }
}

impl From<rusqlite::Error> for StoreError {
    fn from(error: rusqlite::Error) -> Self {
        Self::Database(error)
    }
}

pub struct InstallationStore {
    connection: Connection,
    _lease: InstallationLease,
    runtime_started: bool,
}

struct InstallationLease(fs::File);

#[derive(Debug, PartialEq, Eq)]
enum RuntimeState {
    Unclean,
    Running,
    Clean,
}

struct Lifecycle {
    runtime: RuntimeState,
    reconciliation_required: bool,
    writer_retired: bool,
}

impl Drop for InstallationLease {
    fn drop(&mut self) {
        use std::os::unix::io::AsRawFd;
        if unsafe { libc::flock(self.0.as_raw_fd(), libc::LOCK_UN) } != 0 {
            eprintln!(
                "Could not release installation lease: {}",
                std::io::Error::last_os_error()
            );
        }
    }
}

impl InstallationStore {
    pub fn create(path: &Path, user_id: &str, device_name: &str) -> Result<Self, StoreError> {
        Self::create_inner(path, user_id, device_name, false)
    }

    /// Create an isolated restore marker that can never start as a normal installation.
    pub fn create_restored(
        path: &Path,
        user_id: &str,
        device_name: &str,
    ) -> Result<Self, StoreError> {
        Self::create_inner(path, user_id, device_name, true)
    }

    fn create_inner(
        path: &Path,
        user_id: &str,
        device_name: &str,
        reconciliation_required: bool,
    ) -> Result<Self, StoreError> {
        validate_identity(user_id, device_name)?;
        let path = resolve_path(path)?;
        let path = path.as_path();
        let lease = Self::acquire_lease(path)?;
        let mut options = OpenOptions::new();
        options.write(true).create_new(true);
        #[cfg(unix)]
        {
            use std::os::unix::fs::OpenOptionsExt;
            options.mode(0o600).custom_flags(libc::O_NOFOLLOW);
        }
        drop(options.open(path)?);
        check_file(path)?;
        let mut connection = open_connection(path)?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(&format!(
            "PRAGMA application_id = {APPLICATION_ID};
             PRAGMA user_version = {SCHEMA_VERSION};
             CREATE TABLE installation (
                 singleton INTEGER PRIMARY KEY CHECK (singleton = 1),
                 user_id TEXT NOT NULL,
                 device_name TEXT NOT NULL,
                 phase TEXT NOT NULL CHECK (phase IN ('installing', 'complete'))
             );
             CREATE TABLE lifecycle (
                 singleton INTEGER PRIMARY KEY CHECK (singleton = 1),
                 runtime TEXT NOT NULL CHECK (runtime IN ('unclean', 'running', 'clean')),
                 reconciliation_required INTEGER NOT NULL CHECK (reconciliation_required IN (0, 1)),
                 writer_retired INTEGER NOT NULL CHECK (writer_retired IN (0, 1))
             );"
        ))?;
        transaction.execute(
            "INSERT INTO lifecycle VALUES (1, 'unclean', ?1, 0)",
            params![i64::from(reconciliation_required)],
        )?;
        transaction.execute(
            "INSERT INTO installation VALUES (1, ?1, ?2, 'installing')",
            params![user_id, device_name],
        )?;
        transaction.commit()?;
        fs::File::open(path.parent().ok_or(StoreError::InvalidStore)?)?.sync_all()?;
        Ok(Self {
            connection,
            _lease: lease,
            runtime_started: false,
        })
    }

    pub fn open(path: &Path) -> Result<Self, StoreError> {
        let path = resolve_path(path)?;
        let path = path.as_path();
        check_file(path)?;
        check_header(path)?;
        let lease = Self::acquire_lease(path)?;
        let connection = open_connection(path)?;
        let application_id: i64 =
            connection.pragma_query_value(None, "application_id", |r| r.get(0))?;
        let version: i64 = connection.pragma_query_value(None, "user_version", |r| r.get(0))?;
        if application_id != APPLICATION_ID || !(1..=SCHEMA_VERSION).contains(&version) {
            return Err(StoreError::InvalidStore);
        }
        let mut store = Self {
            connection,
            _lease: lease,
            runtime_started: false,
        };
        store.read()?;
        if version == 1 {
            let transaction = store.connection.transaction()?;
            transaction.execute_batch(
                "CREATE TABLE lifecycle (
                    singleton INTEGER PRIMARY KEY CHECK (singleton = 1),
                    runtime TEXT NOT NULL CHECK (runtime IN ('unclean', 'running', 'clean')),
                    reconciliation_required INTEGER NOT NULL CHECK (reconciliation_required IN (0, 1))
                 );
                 INSERT INTO lifecycle VALUES (1, 'unclean', 0);
                 PRAGMA user_version = 2;",
            )?;
            transaction.commit()?;
        }
        if version <= 2 {
            let transaction = store.connection.transaction()?;
            transaction.execute_batch(
                "ALTER TABLE lifecycle ADD COLUMN writer_retired INTEGER NOT NULL DEFAULT 0
                    CHECK (writer_retired IN (0, 1));
                 PRAGMA user_version = 3;",
            )?;
            transaction.commit()?;
        }
        store.lifecycle()?;
        Ok(store)
    }

    fn acquire_lease(path: &Path) -> Result<InstallationLease, StoreError> {
        use std::os::unix::fs::{MetadataExt, OpenOptionsExt, PermissionsExt};
        use std::os::unix::io::AsRawFd;

        let mut lease_path = path.as_os_str().to_os_string();
        lease_path.push(".lock");
        let lease = OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .mode(0o600)
            .custom_flags(libc::O_NOFOLLOW | libc::O_CLOEXEC)
            .open(lease_path)?;
        let metadata = lease.metadata()?;
        if !metadata.is_file()
            || metadata.permissions().mode() & 0o077 != 0
            || metadata.uid() != unsafe { libc::geteuid() }
            || metadata.nlink() != 1
        {
            return Err(StoreError::InvalidStore);
        }
        if unsafe { libc::flock(lease.as_raw_fd(), libc::LOCK_EX | libc::LOCK_NB) } != 0 {
            let error = std::io::Error::last_os_error();
            if error.kind() == std::io::ErrorKind::WouldBlock {
                return Err(StoreError::AlreadyOpen);
            }
            return Err(StoreError::Io(error));
        }
        Ok(InstallationLease(lease))
    }

    pub fn read(&self) -> Result<Installation, StoreError> {
        let row: Option<(String, String, String)> = self
            .connection
            .query_row(
                "SELECT user_id, device_name, phase FROM installation WHERE singleton = 1",
                [],
                |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?)),
            )
            .optional()?;
        let (user_id, device_name, phase) = row.ok_or(StoreError::InvalidStore)?;
        validate_identity(&user_id, &device_name).map_err(|_| StoreError::InvalidStore)?;
        let phase = match phase.as_str() {
            "installing" => InstallationPhase::Installing,
            "complete" => InstallationPhase::Complete,
            _ => return Err(StoreError::InvalidStore),
        };
        Ok(Installation {
            user_id,
            device_name,
            phase,
        })
    }

    pub fn mark_complete(&mut self, user_id: &str, device_name: &str) -> Result<(), StoreError> {
        validate_identity(user_id, device_name)?;
        let transaction = self.connection.transaction()?;
        let changed = transaction.execute(
            "UPDATE installation SET phase = 'complete' WHERE singleton = 1 AND user_id = ?1 AND device_name = ?2",
            params![user_id, device_name],
        )?;
        if changed != 1 {
            return Err(StoreError::IdentityMismatch);
        }
        transaction.commit()?;
        Ok(())
    }

    fn lifecycle(&self) -> Result<Lifecycle, StoreError> {
        let row: Option<(String, i64, i64)> = self
            .connection
            .query_row(
                "SELECT runtime, reconciliation_required, writer_retired FROM lifecycle WHERE singleton = 1",
                [],
                |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?)),
            )
            .optional()?;
        let (runtime, reconciliation_required, writer_retired) =
            row.ok_or(StoreError::InvalidStore)?;
        Ok(Lifecycle {
            runtime: match runtime.as_str() {
                "unclean" => RuntimeState::Unclean,
                "running" => RuntimeState::Running,
                "clean" => RuntimeState::Clean,
                _ => return Err(StoreError::InvalidStore),
            },
            reconciliation_required: match reconciliation_required {
                0 => false,
                1 => true,
                _ => return Err(StoreError::InvalidStore),
            },
            writer_retired: match writer_retired {
                0 => false,
                1 => true,
                _ => return Err(StoreError::InvalidStore),
            },
        })
    }

    /// Record this before starting any installation writer.
    pub fn start_runtime(&mut self) -> Result<(), StoreError> {
        if self.runtime_started || self.read()?.phase != InstallationPhase::Complete {
            return Err(StoreError::InvalidLifecycle);
        }
        let lifecycle = self.lifecycle()?;
        if lifecycle.reconciliation_required {
            return Err(StoreError::ReconciliationRequired);
        }
        if lifecycle.writer_retired {
            return Err(StoreError::WriterRetired);
        }
        if lifecycle.runtime == RuntimeState::Running {
            return Err(StoreError::InvalidLifecycle);
        }
        let changed = self.connection.execute(
            "UPDATE lifecycle SET runtime = 'running' WHERE singleton = 1 AND reconciliation_required = 0 AND writer_retired = 0",
            [],
        )?;
        if changed != 1 {
            return Err(StoreError::InvalidStore);
        }
        self.runtime_started = true;
        Ok(())
    }

    /// Call only after all writers have stopped, dirty data is flushed, and handles are closed.
    pub fn record_clean_shutdown(&mut self) -> Result<(), StoreError> {
        if !self.runtime_started {
            return Err(StoreError::InvalidLifecycle);
        }
        let changed = self.connection.execute(
            "UPDATE lifecycle SET runtime = 'clean' WHERE singleton = 1",
            [],
        )?;
        if changed != 1 {
            return Err(StoreError::InvalidStore);
        }
        self.runtime_started = false;
        Ok(())
    }

    /// Mark an isolated restored profile before exposing it to any writer.
    pub fn require_reconciliation(&mut self) -> Result<(), StoreError> {
        if self.runtime_started {
            return Err(StoreError::InvalidLifecycle);
        }
        let changed = self.connection.execute(
            "UPDATE lifecycle SET runtime = 'unclean', reconciliation_required = 1 WHERE singleton = 1",
            [],
        )?;
        if changed != 1 {
            return Err(StoreError::InvalidStore);
        }
        Ok(())
    }

    /// Retire this local writer after shutdown; this is not a distributed fence.
    pub fn retire_clean_writer(&mut self) -> Result<(), StoreError> {
        self.ensure_snapshot_ready()?;
        let changed = self.connection.execute(
            "UPDATE lifecycle SET writer_retired = 1
             WHERE singleton = 1 AND runtime = 'clean' AND reconciliation_required = 0",
            [],
        )?;
        if changed != 1 {
            return Err(StoreError::InvalidStore);
        }
        Ok(())
    }

    /// This journal check is necessary but not sufficient for a consistent snapshot.
    pub fn ensure_snapshot_ready(&self) -> Result<(), StoreError> {
        let lifecycle = self.lifecycle()?;
        if lifecycle.reconciliation_required {
            return Err(StoreError::ReconciliationRequired);
        }
        if self.runtime_started
            || self.read()?.phase != InstallationPhase::Complete
            || lifecycle.runtime != RuntimeState::Clean
        {
            return Err(StoreError::SnapshotNotReady);
        }
        Ok(())
    }
}

fn validate_identity(user_id: &str, device_name: &str) -> Result<(), StoreError> {
    if [user_id, device_name]
        .iter()
        .any(|value| value.is_empty() || value.len() > 255 || value.chars().any(char::is_control))
    {
        return Err(StoreError::InvalidIdentity);
    }
    Ok(())
}

fn check_parent(path: &Path) -> Result<(), StoreError> {
    let parent = path
        .parent()
        .filter(|parent| !parent.as_os_str().is_empty())
        .ok_or(StoreError::InvalidStore)?;
    let metadata = fs::symlink_metadata(parent)?;
    if !metadata.is_dir() {
        return Err(StoreError::InvalidStore);
    }
    #[cfg(unix)]
    {
        use std::os::unix::fs::{MetadataExt, PermissionsExt};
        if metadata.permissions().mode() & 0o077 != 0
            || metadata.uid() != unsafe { libc::geteuid() }
        {
            return Err(StoreError::InvalidStore);
        }
    }
    Ok(())
}

fn resolve_path(path: &Path) -> Result<PathBuf, StoreError> {
    check_parent(path)?;
    let parent = path.parent().ok_or(StoreError::InvalidStore)?;
    let file_name = path.file_name().ok_or(StoreError::InvalidStore)?;
    Ok(fs::canonicalize(parent)?.join(file_name))
}

fn check_file(path: &Path) -> Result<(), StoreError> {
    let metadata = fs::symlink_metadata(path)?;
    if !metadata.is_file() {
        return Err(StoreError::InvalidStore);
    }
    #[cfg(unix)]
    {
        use std::os::unix::fs::{MetadataExt, PermissionsExt};
        if metadata.permissions().mode() & 0o077 != 0
            || metadata.uid() != unsafe { libc::geteuid() }
            || metadata.nlink() != 1
        {
            return Err(StoreError::InvalidStore);
        }
    }
    Ok(())
}

fn check_header(path: &Path) -> Result<(), StoreError> {
    use std::os::unix::fs::OpenOptionsExt;
    let mut file = OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NOFOLLOW)
        .open(path)?;
    let mut header = [0_u8; 100];
    file.read_exact(&mut header)?;
    if &header[..16] != b"SQLite format 3\0"
        || !(1..=SCHEMA_VERSION).contains(&i64::from(u32::from_be_bytes(
            header[60..64].try_into().unwrap(),
        )))
        || i64::from(u32::from_be_bytes(header[68..72].try_into().unwrap())) != APPLICATION_ID
    {
        return Err(StoreError::InvalidStore);
    }
    Ok(())
}

fn open_connection(path: &Path) -> Result<Connection, StoreError> {
    let connection = Connection::open_with_flags(
        path,
        OpenFlags::SQLITE_OPEN_READ_WRITE
            | OpenFlags::SQLITE_OPEN_NO_MUTEX
            | OpenFlags::SQLITE_OPEN_NOFOLLOW,
    )?;
    connection.busy_timeout(Duration::from_secs(5))?;
    connection.execute_batch("PRAGMA synchronous = FULL; PRAGMA fullfsync = ON;")?;
    let journal_mode: String = connection.pragma_query_value(None, "journal_mode", |r| r.get(0))?;
    if journal_mode != "delete" {
        return Err(StoreError::InvalidStore);
    }
    Ok(connection)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::os::unix::fs::PermissionsExt;

    fn private_tempdir() -> tempfile::TempDir {
        tempfile::Builder::new()
            .permissions(fs::Permissions::from_mode(0o700))
            .tempdir()
            .unwrap()
    }

    #[test]
    fn staged_and_completed_installations_survive_reopen_without_replacement() {
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        let mut store = InstallationStore::create(&path, "synthetic-user", "device").unwrap();
        assert_eq!(store.read().unwrap().phase, InstallationPhase::Installing);
        assert!(InstallationStore::create(&path, "another", "device").is_err());
        assert!(matches!(
            InstallationStore::open(&path),
            Err(StoreError::AlreadyOpen)
        ));
        assert!(matches!(
            store.mark_complete("another", "device"),
            Err(StoreError::IdentityMismatch)
        ));
        drop(store);
        let mut store = InstallationStore::open(&path).unwrap();
        assert_eq!(store.read().unwrap().phase, InstallationPhase::Installing);
        store.mark_complete("synthetic-user", "device").unwrap();
        store.mark_complete("synthetic-user", "device").unwrap();
        drop(store);
        assert_eq!(
            InstallationStore::open(&path)
                .unwrap()
                .read()
                .unwrap()
                .phase,
            InstallationPhase::Complete
        );
    }

    #[test]
    fn snapshot_eligibility_requires_a_clean_shutdown_in_this_session() {
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        let mut store = InstallationStore::create(&path, "user", "device").unwrap();
        assert!(matches!(
            store.start_runtime(),
            Err(StoreError::InvalidLifecycle)
        ));
        store.mark_complete("user", "device").unwrap();
        assert!(matches!(
            store.ensure_snapshot_ready(),
            Err(StoreError::SnapshotNotReady)
        ));
        assert!(matches!(
            store.record_clean_shutdown(),
            Err(StoreError::InvalidLifecycle)
        ));
        store.start_runtime().unwrap();
        assert!(matches!(
            store.ensure_snapshot_ready(),
            Err(StoreError::SnapshotNotReady)
        ));
        assert!(matches!(
            store.require_reconciliation(),
            Err(StoreError::InvalidLifecycle)
        ));
        store.record_clean_shutdown().unwrap();
        store.ensure_snapshot_ready().unwrap();
        drop(store);

        let mut store = InstallationStore::open(&path).unwrap();
        store.ensure_snapshot_ready().unwrap();
        store.start_runtime().unwrap();
        drop(store);
        let mut store = InstallationStore::open(&path).unwrap();
        assert!(matches!(
            store.ensure_snapshot_ready(),
            Err(StoreError::SnapshotNotReady)
        ));
        assert!(matches!(
            store.record_clean_shutdown(),
            Err(StoreError::InvalidLifecycle)
        ));
        assert!(matches!(
            store.start_runtime(),
            Err(StoreError::InvalidLifecycle)
        ));
    }

    #[test]
    fn restored_marker_blocks_writers_across_reopen_without_changing_source() {
        let source = private_tempdir();
        let target = private_tempdir();
        let source_path = source.path().join("installation.sqlite");
        let target_path = target.path().join("installation.sqlite");
        let mut original = InstallationStore::create(&source_path, "user", "device").unwrap();
        original.mark_complete("user", "device").unwrap();
        original.start_runtime().unwrap();
        original.record_clean_shutdown().unwrap();
        fs::copy(&source_path, &target_path).unwrap();
        let mut restored = InstallationStore::open(&target_path).unwrap();
        restored.require_reconciliation().unwrap();
        assert!(matches!(
            restored.start_runtime(),
            Err(StoreError::ReconciliationRequired)
        ));
        assert!(matches!(
            restored.ensure_snapshot_ready(),
            Err(StoreError::ReconciliationRequired)
        ));
        drop(restored);
        let mut restored = InstallationStore::open(&target_path).unwrap();
        assert!(matches!(
            restored.start_runtime(),
            Err(StoreError::ReconciliationRequired)
        ));
        original.ensure_snapshot_ready().unwrap();
    }

    #[test]
    fn restored_staging_is_blocked_from_creation_and_cannot_replace_a_store() {
        let dir = private_tempdir();
        let path = dir.path().join("restore.sqlite");
        let restored = InstallationStore::create_restored(&path, "user", "device").unwrap();
        assert!(matches!(
            restored.ensure_snapshot_ready(),
            Err(StoreError::ReconciliationRequired)
        ));
        drop(restored);

        let mut restored = InstallationStore::open(&path).unwrap();
        assert_eq!(
            restored.read().unwrap().phase,
            InstallationPhase::Installing
        );
        restored.mark_complete("user", "device").unwrap();
        assert!(matches!(
            restored.start_runtime(),
            Err(StoreError::ReconciliationRequired)
        ));
        drop(restored);
        assert!(InstallationStore::create_restored(&path, "other", "device").is_err());
        let mut reopened = InstallationStore::open(&path).unwrap();
        assert_eq!(reopened.read().unwrap().user_id, "user");
        assert!(matches!(
            reopened.start_runtime(),
            Err(StoreError::ReconciliationRequired)
        ));
    }

    #[test]
    fn retired_writer_stays_blocked_across_reopen() {
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        let mut store = InstallationStore::create(&path, "user", "device").unwrap();
        store.mark_complete("user", "device").unwrap();
        assert!(matches!(
            store.retire_clean_writer(),
            Err(StoreError::SnapshotNotReady)
        ));
        store.start_runtime().unwrap();
        assert!(matches!(
            store.retire_clean_writer(),
            Err(StoreError::SnapshotNotReady)
        ));
        store.record_clean_shutdown().unwrap();
        store.retire_clean_writer().unwrap();
        store.ensure_snapshot_ready().unwrap();
        assert!(matches!(
            store.start_runtime(),
            Err(StoreError::WriterRetired)
        ));
        drop(store);

        let mut reopened = InstallationStore::open(&path).unwrap();
        reopened.ensure_snapshot_ready().unwrap();
        assert!(matches!(
            reopened.start_runtime(),
            Err(StoreError::WriterRetired)
        ));
    }

    #[test]
    fn retirement_failure_does_not_claim_to_fence_a_writer() {
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        let mut store = InstallationStore::create(&path, "user", "device").unwrap();
        store.mark_complete("user", "device").unwrap();
        store.start_runtime().unwrap();
        store.record_clean_shutdown().unwrap();
        store
            .connection
            .execute_batch(
                "CREATE TEMP TRIGGER reject_retirement BEFORE UPDATE OF writer_retired ON lifecycle
                 BEGIN SELECT RAISE(ABORT, 'injected failure'); END;",
            )
            .unwrap();
        assert!(matches!(
            store.retire_clean_writer(),
            Err(StoreError::Database(_))
        ));
        store
            .connection
            .execute_batch("DROP TRIGGER reject_retirement;")
            .unwrap();
        store.start_runtime().unwrap();
    }

    #[test]
    fn local_retirement_cannot_fence_an_older_marker_copy() {
        let source = private_tempdir();
        let old_copy = private_tempdir();
        let source_path = source.path().join("installation.sqlite");
        let copy_path = old_copy.path().join("installation.sqlite");
        let mut original = InstallationStore::create(&source_path, "user", "device").unwrap();
        original.mark_complete("user", "device").unwrap();
        original.start_runtime().unwrap();
        original.record_clean_shutdown().unwrap();
        fs::copy(&source_path, &copy_path).unwrap();
        original.retire_clean_writer().unwrap();

        let mut copied_marker = InstallationStore::open(&copy_path).unwrap();
        copied_marker.start_runtime().unwrap();
    }

    #[test]
    fn legacy_store_migration_never_infers_a_clean_shutdown() {
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        let mut store = InstallationStore::create(&path, "user", "device").unwrap();
        store.mark_complete("user", "device").unwrap();
        store
            .connection
            .execute_batch("DROP TABLE lifecycle; PRAGMA user_version = 1;")
            .unwrap();
        drop(store);
        let store = InstallationStore::open(&path).unwrap();
        assert!(matches!(
            store.ensure_snapshot_ready(),
            Err(StoreError::SnapshotNotReady)
        ));
        assert_eq!(store.lifecycle().unwrap().runtime, RuntimeState::Unclean);
        drop(store);
        assert!(InstallationStore::open(&path).is_ok());
    }

    #[test]
    fn version_two_migration_preserves_reconciliation_block() {
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        let mut store = InstallationStore::create_restored(&path, "user", "device").unwrap();
        store.mark_complete("user", "device").unwrap();
        store
            .connection
            .execute_batch(
                "ALTER TABLE lifecycle DROP COLUMN writer_retired; PRAGMA user_version = 2;",
            )
            .unwrap();
        drop(store);
        let mut store = InstallationStore::open(&path).unwrap();
        assert!(!store.lifecycle().unwrap().writer_retired);
        assert!(matches!(
            store.start_runtime(),
            Err(StoreError::ReconciliationRequired)
        ));
        drop(store);
        assert!(InstallationStore::open(&path).is_ok());
    }

    #[test]
    fn failed_lifecycle_writes_do_not_authorize_start_or_clean_shutdown() {
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        let mut store = InstallationStore::create(&path, "user", "device").unwrap();
        store.mark_complete("user", "device").unwrap();
        store
            .connection
            .execute_batch(
                "CREATE TEMP TRIGGER reject_lifecycle BEFORE UPDATE ON lifecycle
                 BEGIN SELECT RAISE(ABORT, 'injected failure'); END;",
            )
            .unwrap();
        assert!(matches!(
            store.start_runtime(),
            Err(StoreError::Database(_))
        ));
        assert!(matches!(
            store.record_clean_shutdown(),
            Err(StoreError::InvalidLifecycle)
        ));
        store
            .connection
            .execute_batch("DROP TRIGGER reject_lifecycle;")
            .unwrap();
        store.start_runtime().unwrap();
        store
            .connection
            .execute("DELETE FROM lifecycle", [])
            .unwrap();
        assert!(matches!(
            store.record_clean_shutdown(),
            Err(StoreError::InvalidStore)
        ));
        drop(store);
        assert!(matches!(
            InstallationStore::open(&path),
            Err(StoreError::InvalidStore)
        ));
    }

    #[test]
    fn uncommitted_completion_is_rolled_back_and_invalid_files_are_rejected() {
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        let store = InstallationStore::create(&path, "user", "device").unwrap();
        store
            .connection
            .execute_batch("BEGIN IMMEDIATE; UPDATE installation SET phase = 'complete';")
            .unwrap();
        drop(store);
        assert_eq!(
            InstallationStore::open(&path)
                .unwrap()
                .read()
                .unwrap()
                .phase,
            InstallationPhase::Installing
        );
        let other = dir.path().join("unrelated.sqlite");
        fs::write(&other, b"not an installation").unwrap();
        assert!(InstallationStore::open(&other).is_err());
        assert!(InstallationStore::open(&dir.path().join("missing.sqlite")).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn refuses_unsafe_permissions_and_symlinks() {
        use std::os::unix::fs::symlink;
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        drop(InstallationStore::create(&path, "user", "device").unwrap());
        let link = dir.path().join("link.sqlite");
        symlink(&path, &link).unwrap();
        assert!(matches!(
            InstallationStore::open(&link),
            Err(StoreError::InvalidStore)
        ));
        let hard_link = dir.path().join("hard-link.sqlite");
        fs::hard_link(&path, &hard_link).unwrap();
        assert!(matches!(
            InstallationStore::open(&path),
            Err(StoreError::InvalidStore)
        ));
        fs::remove_file(hard_link).unwrap();
        fs::set_permissions(&path, fs::Permissions::from_mode(0o644)).unwrap();
        assert!(matches!(
            InstallationStore::open(&path),
            Err(StoreError::InvalidStore)
        ));
        fs::set_permissions(dir.path(), fs::Permissions::from_mode(0o755)).unwrap();
        let other = dir.path().join("other.sqlite");
        assert!(matches!(
            InstallationStore::create(&other, "user", "device"),
            Err(StoreError::InvalidStore)
        ));
        assert!(!other.exists());
    }

    #[test]
    fn refuses_unsafe_lease_files() {
        use std::os::unix::fs::symlink;
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        drop(InstallationStore::create(&path, "user", "device").unwrap());
        let lock = dir.path().join("installation.sqlite.lock");
        fs::set_permissions(&lock, fs::Permissions::from_mode(0o644)).unwrap();
        assert!(matches!(
            InstallationStore::open(&path),
            Err(StoreError::InvalidStore)
        ));
        fs::remove_file(&lock).unwrap();
        let target = dir.path().join("other");
        fs::write(&target, b"unchanged").unwrap();
        symlink(&target, &lock).unwrap();
        assert!(InstallationStore::open(&path).is_err());
        assert_eq!(fs::read(target).unwrap(), b"unchanged");
    }

    #[test]
    #[ignore]
    fn lease_process_helper() {
        use std::io::Write;
        let path = std::env::var_os("MYCONTEXTS_TEST_LEASE_PATH").expect("test path");
        let mut store = InstallationStore::open(Path::new(&path)).unwrap();
        if std::env::var_os("MYCONTEXTS_TEST_START_RUNTIME").is_some() {
            store.start_runtime().unwrap();
        }
        if std::env::var_os("MYCONTEXTS_TEST_RETIRE_WRITER").is_some() {
            store.retire_clean_writer().unwrap();
        }
        println!("installation lease acquired");
        std::io::stdout().flush().unwrap();
        std::thread::sleep(Duration::from_secs(30));
    }

    #[test]
    fn lease_blocks_another_process_and_is_released_after_exit() {
        use std::{
            io::{BufRead, BufReader},
            process::{Command, Stdio},
        };
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        let mut store = InstallationStore::create(&path, "user", "device").unwrap();
        store.mark_complete("user", "device").unwrap();
        drop(store);
        let mut child = Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "installation_store::tests::lease_process_helper",
                "--ignored",
                "--nocapture",
            ])
            .env("MYCONTEXTS_TEST_LEASE_PATH", &path)
            .env("MYCONTEXTS_TEST_START_RUNTIME", "1")
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut stdout = BufReader::new(child.stdout.take().unwrap());
        let mut line = String::new();
        loop {
            line.clear();
            assert_ne!(
                stdout.read_line(&mut line).unwrap(),
                0,
                "lease child exited"
            );
            if line.contains("installation lease acquired") {
                break;
            }
        }
        assert!(matches!(
            InstallationStore::open(&path),
            Err(StoreError::AlreadyOpen)
        ));
        child.kill().unwrap();
        child.wait().unwrap();
        let mut reopened = InstallationStore::open(&path).unwrap();
        assert_eq!(reopened.read().unwrap().user_id, "user");
        assert!(matches!(
            reopened.ensure_snapshot_ready(),
            Err(StoreError::SnapshotNotReady)
        ));
        assert!(matches!(
            reopened.start_runtime(),
            Err(StoreError::InvalidLifecycle)
        ));
    }

    #[test]
    fn retired_writer_remains_blocked_after_process_exit() {
        use std::{
            io::{BufRead, BufReader},
            process::{Command, Stdio},
        };
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        let mut store = InstallationStore::create(&path, "user", "device").unwrap();
        store.mark_complete("user", "device").unwrap();
        store.start_runtime().unwrap();
        store.record_clean_shutdown().unwrap();
        drop(store);

        let mut child = Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "installation_store::tests::lease_process_helper",
                "--ignored",
                "--nocapture",
            ])
            .env("MYCONTEXTS_TEST_LEASE_PATH", &path)
            .env("MYCONTEXTS_TEST_RETIRE_WRITER", "1")
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut stdout = BufReader::new(child.stdout.take().unwrap());
        let mut line = String::new();
        loop {
            line.clear();
            assert_ne!(
                stdout.read_line(&mut line).unwrap(),
                0,
                "lease child exited"
            );
            if line.contains("installation lease acquired") {
                break;
            }
        }
        child.kill().unwrap();
        child.wait().unwrap();
        let mut reopened = InstallationStore::open(&path).unwrap();
        assert!(matches!(
            reopened.start_runtime(),
            Err(StoreError::WriterRetired)
        ));
    }

    #[cfg(target_os = "macos")]
    #[test]
    fn interrupted_process_cannot_commit_installation() {
        use std::{
            io::{BufRead, BufReader, Write},
            process::{Command, Stdio},
        };
        let dir = private_tempdir();
        let path = dir.path().join("installation.sqlite");
        drop(InstallationStore::create(&path, "user", "device").unwrap());
        let mut child = Command::new("/usr/bin/sqlite3")
            .arg(&path)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut stdin = child.stdin.take().unwrap();
        let mut stdout = BufReader::new(child.stdout.take().unwrap());
        stdin
            .write_all(
                b"BEGIN IMMEDIATE; UPDATE installation SET phase = 'complete';\n.print ready\n",
            )
            .unwrap();
        stdin.flush().unwrap();
        let mut line = String::new();
        stdout.read_line(&mut line).unwrap();
        assert_eq!(line.trim(), "ready");
        child.kill().unwrap();
        child.wait().unwrap();
        assert_eq!(
            InstallationStore::open(&path)
                .unwrap()
                .read()
                .unwrap()
                .phase,
            InstallationPhase::Installing
        );
    }
}
