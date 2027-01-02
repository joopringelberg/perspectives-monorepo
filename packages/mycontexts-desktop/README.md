# MyContexts desktop

The order of work and current progress are in the [milestone plan](PLAN.md).
The sections up to and including "The PDR host" describe the application. The rest of this
document describes the experiments done before it, all in `diagnostics/`.

## The development app

On macOS, a debug build is a working MyContexts: install an account, work, quit and
continue later. It is for synthetic accounts only. To give the app to someone else, see
[the next section](#an-app-to-give-to-someone). Other platforms still show that the
desktop version is not available.

You need the prerequisites below, a Rust toolchain, and Node 23.6.1 or a later version
with `node:sqlite`. The path of the Node that builds the app is stored in the app.

```sh
pnpm --filter mycontexts-desktop run build:development  # builds everything
pnpm --filter mycontexts-desktop run test:m2            # installing and working, in the real app
pnpm --filter mycontexts-desktop run test:m3            # quitting, crashing and upgrading, in the real app
pnpm --filter mycontexts-desktop run test:m4            # working with a browser user, through a real broker
pnpm --filter mycontexts-desktop run test:m5            # backups and moving to another computer
pnpm --filter mycontexts-desktop run test:m7            # going on with a backup after losing the computer
pnpm --filter mycontexts-desktop run test:m8            # moving from the browser to the desktop
pnpm --filter mycontexts-desktop run test:m9            # updating the app, with the packaged app
```

These scripts in `scripts/` save time and show only the results. If Rust is not installed for your user, set
`MYCONTEXTS_RUST` to a directory with its `rustup` and `cargo` homes.

- `rebuild.sh` rebuilds the app after a change; `rebuild.sh core` also the PDR for the browser, which the
  tests with Chrome need after a change in `perspectives-core` or `perspectives-proxy`.
- `run-one.sh m8` runs one test file against what has been built.
- `run-all.sh` runs the tests of all milestones and of the shared code; `run-all.sh release` does so with the
  packaged app and then makes the disk image.
- `with-rust.sh <command>` runs any other command that needs Rust.

The program is `src-tauri/target/debug/mycontexts-desktop-spike` (or in `CARGO_TARGET_DIR`).

- **Data** is in `~/Library/Application Support/domains.perspectives.mycontexts.desktop-development/`.
  The file `installed` in it marks that an installation exists, so a missing installation
  file is reported and never replaced.
- **Private keys** are in the macOS Keychain only. After a rebuild, macOS asks permission
  to read them, because the app is not signed; the window stays empty until you answer.
- **Windows** are ordinary MyContexts pages. `window/bridge.mjs` gives each of them a
  connection to the PDR and access to the settings. `src-tauri/src/desktop.rs` passes the
  messages on in pieces of at most 1 MiB. A window that closes loses its subscriptions.
- **Quitting** first lets the windows send what was typed but not sent yet. Then the PDR
  finishes and saves its work, and only then the app ends. If that fails, or takes longer
  than 30 seconds, a dialog asks what to do. Closing the last window also quits.
- **A failed save**, for example on a full disk, shows the same dialog while you work.
  Only the last change is lost. When trying again succeeds, a new PDR goes on from there.
- **After a crash of the PDR** the app starts it again and the windows reload. After three
  times within five minutes it stops trying and shows a message. Everything that the PDR
  has confirmed is still there; only the change that it was working on is lost.
- **Other users.** The PDR connects to the broker service as in the browser, and each
  installation has its own queue. After a lost connection it reconnects within seconds. When
  nobody reports the loss, as after sleep, that takes about half a minute.
- **One copy at a time.** Opening the app again shows the existing window. The files `lock`
  and `show` in the data directory are used for that.
- **The browser version** uses the same screens. `src/desktopHost.ts` in `mycontexts`
  tells them which of the two they run in.
- **Backups** are described [below](#backups-and-moving).
- **Not available yet:** the ARC editor, removing an installation, and every item of the
  later milestones.

These commands build everything first. They start the app with its own data directory and
keychain and open windows on your screen for a few minutes. They need a logged-in macOS
session. Run one at a time, and do not build MyContexts for the browser meanwhile: all of
them write to the same build directories.

`test:m3` starts from `test/fixtures/made-by-m2.tar.xz`, an installation with a synthetic
account that was made by the version of M2. It imitates sleep by suspending the processes.

`test:m4`, `test:m5`, `test:m7`, `test:m8` and `test:m9` also need Google Chrome and a running RabbitMQ on this computer with the web STOMP
plugin (port 15674), and `rabbitmqctl`. Chrome runs without a window, with a profile that is
thrown away. `test/test-network.mjs` answers for `perspectives.domains`, `joopringelberg.nl`
and `mycontexts.com`, so no real server is contacted and `/etc/hosts` does not matter. In
RabbitMQ the test uses its own virtual host; that and its accounts are named or tagged
`mycontexts-test` and are removed afterwards, or at the next run.

## An app to give to someone

```sh
pnpm --filter mycontexts-desktop run test:release     # M2 to M5 and M7 to M9 with the packaged app
pnpm --filter mycontexts-desktop run make:release     # makes dist/MyContexts-<version>.dmg and dist/versions
pnpm --filter mycontexts-desktop run publish:release  # puts dist/versions on the server
```

The disk image has the app and a [read-me](release/read-me-first.txt) in Dutch and English. It
needs a Mac with an Apple chip and macOS 13.5 or newer, and nothing else: Node and the PDR are in
the app. `release/make.mjs` downloads an official build of Node with a fixed version and hash.

- **Not registered with Apple.** That needs a paid developer account. macOS therefore refuses the
  app until the user allows it in System Settings > Privacy & Security, once for each version.
  This is meant for a few people who get the file directly, not for publication.
- **Next to the development app.** It has its own identifier, `domains.perspectives.mycontexts.desktop`,
  so its data and keys are separate. That identifier must stay the same.
- **A new version.** Raise `version` in `src-tauri/tauri.conf.json` and tell in `release/news.json` what is new,
  in English and Dutch. `make:release` signs it with [the signing key](#the-signing-key), so only the person who
  has that can make it. The disk image is for new users and for versions before 0.1.4.
- **Log.** `~/Library/Logs/domains.perspectives.mycontexts.desktop/MyContexts.log`, or Help > Show Log.
  It can contain parts of the user's data. A log over 10 MB is put aside at the next start.

During `test:release` the app cannot read this repository or the installed Node, which shows that
it does not depend on them. The app that is tested is a debug build with the development identifier,
because a release build cannot be operated by tests. It refuses to start without a data directory and a
keychain of the test, so that it never opens the development installation of the user.

## Updates

The app looks for a new version at the start, once a day, and with "Check for Updates" in its menu. `test:m9`
covers this section. The [updater of Tauri](https://v2.tauri.app/plugin/updater/) gets, checks and places a
version; `src-tauri/src/updates.rs` and `replace_application` in `desktop.rs` do the rest.

- **On the server** there is `https://mycontexts.com/versions/`, with a file for each version and `latest.json`.
  That says which version is the newest, where it is, what is new, which macOS it needs, and has the signature.
  `publish:release` puts `latest.json` there last. Publishing MyContexts for the browser leaves this directory alone.
- **Trust.** The app has our public key. It refuses what was not signed with the private key, is damaged, or is not
  newer. The signature also covers the number of the version (`requireSignedVersion`), because `latest.json` is not
  signed: otherwise somebody with access to the server could present an old version as a new one.
- **Consent.** Nothing is fetched before the user agrees. Then the app fetches the version while the user works.
- **Before installing** the PDR saves everything and ends, and a backup is made and verified. Without backups the app
  keeps a copy of the installation file, `installation.mycontexts.before-update`, until the new version works. If any
  of this fails, nothing is installed, the PDR starts again and the user goes on.
- **Installing** exchanges the two versions in one step, so there is always a complete one. After a crash at any
  moment the user has the old or the new version, with all data.
- **What macOS asks: nothing**, as tested on macOS 26.6 with an app in Applications that had been downloaded and
  approved. What an app fetches itself is not marked as downloaded. Each version is another program to the Keychain,
  so the old version gives the keys to the new one, which stores them as its own. If the app crashes in the moment
  before that, macOS asks for the password as after replacing the app by hand. macOS can ask again for access to
  a protected folder with backups, such as Documents, and asks for an administrator if the user may not replace the app.
- **An app on the disk image**, or one that has not been moved after downloading, cannot be replaced. It says so.
- **Older versions.** The PDR records which version has upgraded the data (`CurrentPDRVersion`). A version with an
  older PDR refuses those data, and backups and files from a browser with them, and leaves them as they are. It can
  still be updated. Versions before 0.1.4 do not check this.

If a new version does not work, the user can install a repaired one in the same way. To look at the data from before
the update, open the last backup; the copy `before-update` is an installation file, which can be put in the place of
`installation.mycontexts` while the app is closed, with the previous version of the app.

### The signing key

Installed apps only accept versions that were signed with the key that belongs to `release/updater.pub`. That file is
public and is in the repository. The private key and its password are in the login keychain of whoever makes releases,
under "MyContexts update signing key". They never come into the repository, a log, a command line or an environment
variable, and never go to a tool or assistant: run these commands yourself, in Terminal.

**Making it, once.** In `packages/mycontexts-desktop`:

1. Make a password of at least 16 characters in your password manager and save it there.
2. `node release/signing-key.mjs create`. It asks for the password twice and does not show it.
3. macOS asks twice whether `security` can use the key. Give your Mac password and choose **Allow**. Do not choose
   Always Allow: every program could then read the key unnoticed.
4. Commit `release/updater.pub`, and nothing else.

It refuses to replace an existing key. `make:release` asks the same two questions each time that it signs.

**Backup.** Do this right away. Losing the key or its password means that no installed app can be updated any more.

1. Connect a USB stick that you keep elsewhere, preferably an encrypted one.
2. `node release/signing-key.mjs backup /Volumes/<name>`. It makes one file, which is locked with the password, and tries
   it with the password that you type, so that you know that both are right.
3. Do the same with a second stick in another place.
4. Keep the password apart from the sticks: in the password manager, and for example on paper in a safe.

Time Machine has the keychain as well, but that can only be used with your Mac password of that time.

**Recovery**, on another Mac or after losing the keychain: get this repository, connect the stick and run
`node release/signing-key.mjs restore "/Volumes/<name>/MyContexts update signing key (locked).txt"`. It only accepts
the key that belongs to `release/updater.pub`. `node release/signing-key.mjs check` tries the key at any time.

**If the key or the password is lost for good**, existing apps have to be replaced by hand once: remove
`release/updater.pub` and what is left in the keychain, make a new key, and give everybody a new disk image.

**If somebody else may have the key**, he still needs access to the server to do harm. Protect the server first. Then
make a last version that is signed with the old key and has the new public key in it; `make:release` refuses that now,
because it checks the signature against `release/updater.pub`, so it needs a change at that moment.

## Backups and moving

The user sets this up in Settings, tab Backup, with a folder and a passphrase. Until then a
notice says that there are no backups. `test:m5` covers this section.

- **When.** Every four hours if something has changed, soon after the start if that time has
  passed, and on request. A failed backup is tried again after ten minutes. A notice appears
  when the last good backup is more than three days old.
- **What.** Everything in the installation file at one moment, and the keys. The host copies
  the file between two transactions; on APFS that takes milliseconds. A separate thread does
  the rest, so the user can go on working.
- **Checked.** Each backup is first written as `.partial`, then restored to a temporary file,
  compared and opened. Only then does it get its name. An unfinished file is refused, even
  if it is renamed, and removed later.
- **Kept.** The last six, and the last one of each of the past 14 days. Only files that this
  installation made are removed, and never the last one of a move.
- **Locked** with a key made from the passphrase (scrypt, AES-256-GCM; the format is described
  in `host/backup-file.mjs`). The Keychain keeps that key, not the passphrase. **Without the
  passphrase a backup cannot be opened by anyone.** The folder, the times and the last
  problem are in `backup.json` in the data directory.
- **Opening a backup** is possible in an app without an installation, or after a move. It is read-only: the PDR
  refuses every change, does not connect to the broker, and nothing that it writes for itself
  stays in the file, unless the user [goes on with it](#going-on-after-losing-the-computer). "Close this backup" removes it and its keys from that computer.
- **Moving** makes a last backup, `(move)`, that others can write with. First the PDR stops.
  The installation is then `retiring`; if the backup fails, the user can try again or go on.
  When it has been checked the installation becomes `retired`, which cannot be undone, and only
  then the file gets its name. Messages that were waiting go along. A retired installation keeps
  its data, so that the file can be made again.
- **One computer.** A move file that has been opened is marked as used and then opens
  read-only. A copy of the file does not know this: using two copies is a mistake that the app
  cannot prevent. It only tells the user.

## Going on after losing the computer

Somebody whose computer is lost opens the last backup elsewhere and chooses "Continue with this backup".
The PDR then asks all contacts what they know; the
[protocol](../perspectives-core/docsources/recovery.md) is part of `perspectives-core`. `test:m7` covers this.

- **Until all contacts have answered** the installation is `recovering`: everything can be looked up and
  nothing changed. It can be interrupted at any moment. A contact answers when he uses MyContexts, in
  the browser or on the desktop, with a version that has this protocol.
- **Continuing without some contacts** is possible. What the user shares with them stays locked until
  they have answered.
- **The report** in Settings, tab Backup, tells which contexts came back, which changes could not be put
  back, what the old computer still sent, and since when unshared changes are missing.
- **The old computer** hears that it has been replaced as soon as it is online. It is then `superseded`:
  it can be consulted but not changed. The same goes for a second copy that the user went on with by
  mistake, after he has chosen between the two. "Continue here" reverses that choice.
- **Nothing is thrown away.** If another backup is opened on a superseded computer, its installation file
  stays in the data directory as `superseded <time>.mycontexts`.

The access of the installation file (`host/installation-file.mjs`) decides; the PDR reports to the host
when it has to change, and the host then replaces the process.

## Moving from the browser

Somebody who uses MyContexts in a browser moves to the app in Settings, tab Desktop app. That makes a file like
the last backup of a [move](#backups-and-moving), which is opened in the app in the same way. `test:m8` covers this.

- **The keys.** A browser cannot export the private keys that it works with. It does keep a copy of a key pair
  that it made itself, at the first installation of the user. Otherwise the user has to choose the key file
  that was saved then ("MyContexts-passport"). Before anything changes, MyContexts says so and checks that the
  file belongs to this account.
- **Without the key file** the installation stays in the browser and nothing changes. The user is told how the
  file is called, and that the browser in which he started can move without it.
- **What goes along.** All current revisions of all documents with their files, including waiting messages, and the
  settings. The desktop goes on with the same queue at the broker. Views are made again.
- **The file** has format 2: documents instead of an installation file, which a browser cannot make.
  `moveFile.ts` of `mycontexts` writes it and `host/browser-documents.mjs` turns it into an installation file.
  Versions of the app before 0.1.3 say that they are too old for it.
- **One page at a time.** The page that moves the installation holds a lock, stops the PDR for all windows, writes
  the file and reads it back. Only then it records `movedToDesktop`, after which this browser never starts the PDR
  again. Until then a failure, or closing the page, leaves everything as it was.
- **Afterwards** the data stay in the browser, with the keys, so that the file can be made again if it got lost.
  The page `manage.html` can remove them.
- **Not possible** for an installation with its data in a CouchDB database of the user, or in a browser without
  `indexedDB.databases` or `CompressionStream` (Firefox before 126, Safari before 16.4). The user is told.

The tests use Chrome. Safari, in which the PDR runs in a page, has to be checked by hand.

## The PDR host

`host/` contains the process that runs the PDR; the application starts and stops it.
It speaks framed messages over standard input and output (`main.mjs`, `frames.mjs`), so
logging goes to standard error. Clients use the ordinary `perspectives-proxy`.

- **One file per installation.** `installation-file.mjs` keeps every PDR database
  and the key-value data in one SQLite file. It uses `node:sqlite`, which is still
  marked experimental in the Node version used here (23.6.1).
- **PouchDB on top of it.** `pouch-storage.mjs` supplies PouchDB's own LevelDB
  adapter with that file as its store. The adapter reports read errors as missing
  documents; after a storage error the host therefore refuses all further access.
- **Creating and opening are separate.** Creating refuses an existing file. Opening
  checks the whole file and refuses it when it is missing, damaged, unfinished,
  already in use or readable by other users. Nothing is replaced by an empty database.
- **Keys** are passed in when an installation is opened, kept in memory, and refused
  by the file. The application keeps them in the Keychain.
- **Whole transactions.** While the PDR runs, everything that it writes becomes permanent at
  the end of a PDR transaction, in one SQLite transaction (`groupWrites` and `commit`). Only
  then does it send messages to peers and acknowledge those of others. After a forced kill
  the file is therefore as it was after the last complete transaction.
- **Stopping** uses `stopPDR` of the PDR. The file then records that it was closed cleanly;
  every other ending leaves it marked as not clean.
- **Backups** are made by `backups.mjs` and `backup-worker.mjs`. The column `access` in the
  installation file says whether it is writable, read-only, retiring or retired.
- **Versions.** A file of an older version is converted when it is opened (`UPGRADES` in
  `installation-file.mjs`). A file of a newer version, or with data of a newer PDR, is refused and left as it is.

```sh
pnpm --filter mycontexts-desktop run test:m1       # builds everything and runs all M1 tests
pnpm --filter mycontexts-desktop run test:storage  # only the storage tests
```

The first run reads the public models from `perspectives.domains` and records them in
`test/.fixtures/`; later runs are offline. Delete that directory to use newer models.
The tests cover forced process kills, not power failure.

## The experiments

These were made with an experimental Tauri shell around the existing MyContexts web build.
It is **not a supported application** and must not be used with real
installations or sensitive data. It does not implement backup, browser-to-desktop
migration, native storage, updates, signing, or production security policy.

In these diagnostic builds the shared MyContexts UI blocks startup and installation
with an explicit message.
Browser behavior is unchanged.

The desktop shell has its own experimental application identifier and does not
automatically import the browser installation. Its storage location and
isolation from existing browser profiles must be verified before use. The
identifier and storage location may change. The UI and PDR remain shared with
the browser application.

## Prerequisites

Install the workspace dependencies, a current Rust toolchain, and the platform
prerequisites in the [Tauri guide](https://v2.tauri.app/start/prerequisites/).
Build the shared packages needed by MyContexts, including `perspectives-core`,
`perspectives-proxy`, `perspectives-react`, `perspectives-pageworker` and
`perspectives-sharedworker`. A MyContexts Vite development server also needs
the local HTTPS certificates described in [local development](../../localdevelopment.md);
the production frontend build does not.

From the monorepo root:

```sh
pnpm install --frozen-lockfile
pnpm --filter perspectives-core run build
pnpm --filter perspectives-proxy run build
pnpm --filter perspectives-react run build
pnpm --filter perspectives-pageworker run build
pnpm --filter mycontexts run build:root
pnpm --filter mycontexts-desktop run dev:desktop
```

The dev command uses Tauri's built-in development server for the already-built
frontend; rebuild MyContexts after frontend changes.
`pnpm --filter mycontexts-desktop run build:desktop` asks MyContexts to build its root-path
frontend and builds a native executable without an installer. These commands
depend on the shared package builds and certificates above.

## Experimental protected identity storage

The macOS prototype contains a Keychain generic-password vault and an
account-bound, length-limited pipe protocol. The host chooses the account;
the child cannot choose a different one. Provisioning stores the signing and
transport JWKs together in a single write-once entry. The Node prototype
validates both key pairs before writing or loading and imports private keys as
non-extractable Web Crypto keys. Missing, locked, malformed, mismatched and
duplicate entries fail rather than creating replacement keys. Key material
still enters the native and Node processes' memory; this is not a
hardware-backed-key claim.

Tests create separate temporary keychains containing synthetic data only. They
exercise a separate Node process over dedicated pipes, a second child restart,
concurrent writes, locked/unlocked and missing entries, malformed frames,
account mismatches and disconnects. A diagnostic adapter also supplies the
four keys through the Node PDR key-value seam; its metadata store is only an
in-memory test store, and deletion or clearing is deliberately rejected. The
user Keychain search list and default
were unchanged on the development host. Run on macOS with Node and Rust:

```sh
cargo test --manifest-path packages/mycontexts-desktop/src-tauri/Cargo.toml keychain_
node --test packages/mycontexts-desktop/diagnostics/identity-bundle.test.mjs \
  packages/mycontexts-desktop/diagnostics/identity-ipc.test.mjs
```

This is **not wired into the Tauri launcher, a running PDR, or installation**,
and the existing diagnostic webview bridge is not used for secrets. The
prototype uses deprecated macOS Keychain APIs; production access
control, signed and bundled executable identity, process
ownership, provisioning UI, recovery, storage and network policy remain
unvalidated. Do not use this prototype with real keys or installations.

## Installation-state prototype

The Unix native host includes a SQLite installation marker containing only a
user ID, device name and installing/complete phase, not credentials or PDR
data. Creation is exclusive, writes are transactional with full synchronous
settings, and opening requires an existing recognized database in a
user-owned, private directory. Tests cover restart, a killed process with an
uncommitted transaction, mismatched identities, unsafe permissions and
symlinks. A persistent adjacent lock file gives cooperating native hosts an
exclusive, non-blocking installation lease, held until the marker is closed;
tests cover a competing process and release after it is killed. The lock file
must not be removed while an installation is in use. This only protects
callers that acquire the lease; it does not yet govern a PDR or sidecar.
The prototype also journals runtime startup and clean shutdown. Snapshot
eligibility requires a completed installation and a clean shutdown recorded by
the same store instance that started the runtime; starting again invalidates
eligibility before returning. An interrupted runtime remains in the running
state and cannot be restarted or snapshotted through this prototype.
Version-1 markers migrate as unclean. An isolated restored marker can be
marked as requiring reconciliation, which persistently blocks runtime startup;
there is no method to clear that condition. A new restored marker can instead
be created exclusively with reconciliation required from its first committed
state, avoiding a window where an initialized staging marker is writable.
The prototype can also permanently retire a clean local writer. Its marker
then rejects runtime startup across reopen; a failed retirement is reported.
Version-2 markers migrate with retirement unset, preserving their other
lifecycle state. This is only a local guard: an older copied marker, a rollback,
or a writer on another device is not fenced. It cannot authorize a restore.

These are only host-controlled prerequisites, not proof of a consistent
snapshot or an implemented restore gate. The host must actually stop and join
all writers, flush data and close handles before recording a clean shutdown.
The store is not integrated into PDR startup, IPC, a snapshot operation or a
restore workflow. A future restore must remain inaccessible in isolated staging
until its reconciliation marker is committed; merely copying a clean marker
and opening it normally would not identify it as a restore. Orphan processes,
non-cooperating writers, recovery after interruption, storage durability and
peer reconciliation remain unresolved. Do not use the prototype with real
installations.
The store is not connected to the UI or runtime; the caller will
need to establish key and PDR database durability before marking completion.
This is not a power-loss test, a backup, encrypted storage, or a replacement
for the PDR databases. Access-control lists, full host/sidecar lifecycle and
packaged-app filesystem behavior remain unverified.

```sh
cargo test --manifest-path packages/mycontexts-desktop/src-tauri/Cargo.toml installation_store
```

## Disposable Node sidecar diagnostic

This is a diagnostic, **not a supported desktop app**. Its command-line test
forks the actual Node PDR bundle and simulates two clients. It also checks the
real MyContexts proxy over a MessagePort and framed stdio. A separate Tauri
diagnostic app supervises the same sidecar and presents two windows. In a
disposable macOS guest, the two windows connected with distinct channel IDs
and each received its own status response. An initial version broadcast events
to both windows; the corrected diagnostic targets both the emission and the
listener by window. This is a limited manual check, not a complete isolation
or subscription test.
Both transports test the channel-ID handshake and read-only `pdrStarted`
request. Account creation and all other PDR requests are rejected; the PDR is
not started. The Tauri diagnostic serializes window requests with disconnects,
disconnects a connected window when it is destroyed, and permits reconnecting
with a new channel ID. Native unit tests cover command ordering and IPC write
failures; a Node test covers sidecar reconnection. These do not exercise a
real webview destruction event or clean up running PDR subscriptions.

The test creates and removes a uniquely named temporary profile containing only
synthetic data. A Node-only database-factory seam leaves the normal in-memory
test default unchanged and selects a diagnostic PouchDB/LevelDB adapter before
any local database is opened. The test writes a document and attachment, runs a
view, replicates them to a second local database, terminates the child, and
checks the original document, revision, attachment and view after a new child
starts. The compiled PureScript persistence API also writes a separate document
and reads it after restart. A separate test-only key-value adapter persists
only one fixed synthetic string, rejects CryptoKeys and other entries, and
checks write, read and deletion across restart. The tests also check client-ID
isolation, duplicate-write failure and explicit reporting of disk errors.
The sidecar selects that adapter through the Node PDR's key-value provider
seam before its first key-value operation. A provider must implement `get`,
`set`, `del` and `clear`; it cannot be replaced after selection or use.
The standard Node bundle exports `configureNodeKeyValueStore` and
`configureNodeLocalDatabaseFactory` for host setup. Providers must preserve
the expected value types, distinguish missing data from errors, and propagate
failures; these hooks do not themselves implement secure or durable storage.
The experimental LevelDB factory also has an existing-only mode for reopening
an installation: missing or empty databases fail instead of being created.
It requires a private, user-owned profile directory, rejects symlink database
paths and invalid or oversized names, and permits PouchDB to rebuild dependent
view indexes only at names derived from the source database. Tests exercise a
missing database through the compiled PDR, restart after a killed process,
revisions, conflicts, deleted documents, attachments and a new view index.
The crash test is not a power-loss test. This mode is not used by the desktop
launcher: installation, migration and recovery still need an explicit
inventory and authorization for legitimately new databases. LevelDB durability
under power loss, backups and filesystem race resistance remain unverified; the
LevelDB dependencies are deprecated.

The diagnostic requests LevelDB synchronous writes for puts, deletes and
batches, and rejects range clearing because the current native implementation
does not support synchronous clearing. It detects underlying metadata I/O
errors that PouchDB otherwise treats as missing data, blocks further guarded
operations on the affected connection and serializes concurrent opens.
Tests inject read and write failures and check the options received by LevelDB.
Other error paths are not covered: in particular, the upstream adapter ignores
an error fetching a document during an `allDocs` query with `include_docs`.
This uses
private methods of the pinned, deprecated LevelDOWN implementation; it is not
a supported production adapter. Requesting synchronization is not proof of
power-loss durability, filesystem flush behavior, safe database destruction,
or consistency across databases.

The diagnostic also validates each client's channel and correlation IDs,
including unsubscribe IDs; it still accepts only the read-only status request.
Correlation IDs are signed 32-bit integers in one-million-ID client ranges.
The proxy refuses cross-channel IDs and fails explicitly when a range is
exhausted; unsubscribing reuses the original ID even after exhaustion.

Run the storage checks with:

```sh
node --test packages/mycontexts-desktop/diagnostics/synchronous-leveldown.test.mjs \
  packages/mycontexts-desktop/diagnostics/storage.test.mjs \
  packages/mycontexts-desktop/diagnostics/sidecar.test.mjs
```

A separate binary-stream prototype uses bounded 64 KiB frames and an explicit
receiver size limit. A synthetic 32 MiB-plus payload was checked byte-for-byte
through a Node child and back, without converting it to JSON; truncated,
oversized and empty transfers are tested. A failed transfer can leave partial
output, which the eventual caller must discard.

A separate Tauri diagnostic checks raw webview-to-native IPC. It sends one
synthetic 64 KiB-or-smaller chunk at a time, verifies every returned byte and
checks empty, oversized and JSON inputs. In a disposable macOS VM it reported
success for 33,554,449 bytes. The app was staged in a fresh read-only share;
the guest-side checksum could not be verified because the temporary guest RPC
was unavailable. Mock-IPC tests also check that the command rejects calls
from other windows and app identifiers. The native size check happens after
Tauri has received the request, so it is not a defense against a malicious
webview sending an arbitrarily large body. Android does not support Tauri's
raw request body and needs a different path.

A third diagnostic connects that webview probe to a separate synthetic Node
echo child through private framed pipes. In the disposable macOS VM it also
reported 33,554,449 bytes verified end-to-end, in sequential 64 KiB-or-smaller
chunks. The app, Node executable and fixture were staged in a fresh read-only
share, but guest-side checksums could not be verified because guest RPC was
unavailable. The diagnostic permits one named window and one in-flight
request, times out and terminates an unresponsive child, and does not reuse a
failed child. Mock-IPC and process tests cover these restrictions and failures.

Separately, a Node integration test exercises the compiled PDR persistence
API's `toFile`, `addAttachment` and `getAttachment` against the disposable
LevelDB profile. It writes empty and 33,554,449-byte synthetic ArrayBuffers,
restarts the child, and compares all retrieved bytes, revisions, names and
MIME metadata. Invalid input, a duplicate document and an unavailable database
fail explicitly. This test uses Node's whole-message IPC and materializes each
attachment in memory; it is not connected to the webview streaming diagnostic
or the PDR's role-level `SaveFile`/`GetFile` operations.

Separate model-backed PDR tests cover role-level `SaveFile` and `GetFile`,
including filenames, replacement MIME types, same-role property replacements
and stored bytes. Cross-role attachment placement and legacy recovery remain
unresolved. These tests do not connect the role API to desktop IPC or test
synchronization.

The streaming diagnostic's echo child is not the PDR and never accesses files
or installation data.
The size check occurs after Tauri receives a request; arbitrary concurrent
webview calls are not globally memory-bounded. Production transfer ownership,
cancellation, multiplexing, File metadata, persistence and recovery remain
unimplemented. The diagnostic child inherits the macOS outbound-deny
sandbox but does not establish a complete security boundary. Do not treat
this as production IPC.

```sh
cargo test --manifest-path packages/mycontexts-desktop/src-tauri/Cargo.toml binary_transfer
cargo test --manifest-path packages/mycontexts-desktop/src-tauri/Cargo.toml binary_probe
cargo test --manifest-path packages/mycontexts-desktop/src-tauri/Cargo.toml binary_sidecar
node --test packages/mycontexts-desktop/diagnostics/binary-check.test.mjs \
  packages/mycontexts-desktop/diagnostics/binary-echo-server.test.mjs
pnpm --filter mycontexts-desktop run build:binary-diagnostic
```

For the macOS Node echo diagnostic, supply absolute paths when building or
launching it. These are diagnostic executables, not packaged dependencies:

```sh
MYCONTEXTS_BINARY_NODE="$(command -v node)" \
MYCONTEXTS_BINARY_SCRIPT="$PWD/packages/mycontexts-desktop/diagnostics/sidecar/binary-echo-server.mjs" \
  pnpm --filter mycontexts-desktop run build:binary-sidecar-diagnostic
```

The values can be embedded at build time as above, or supplied in the app's
environment at launch. Outside macOS the child fails closed.

```sh
pnpm --filter perspectives-proxy run build
pnpm --filter mycontexts-desktop run build:sidecar-diagnostic
node --test packages/mycontexts-desktop/diagnostics/sidecar.test.mjs \
  packages/perspectives-core/test/nodeLocalDatabaseFactory.test.mjs \
  packages/perspectives-core/test/nodeKeyValueStore.test.mjs
```

Spago's dependencies must already be cached for the offline build. The native
LevelDB dependency must have a binary compatible with the host's Node version
and architecture. It is deprecated and used here only for feasibility, not
selected as a production storage backend.

The Tauri bridge uses pipes, not the Node `fork` IPC test transport. It is
diagnostic-only, limited to two named windows and the read-only status request,
and must not be treated as a production IPC boundary. The app expects an
absolute Node executable, sidecar script and marked disposable profile through
`MYCONTEXTS_SIDECAR_NODE`, `MYCONTEXTS_SIDECAR_SCRIPT` and
`MYCONTEXTS_SIDECAR_TEST_PROFILE`; these can also be supplied when compiling the
diagnostic. It does not package Node or its dependencies.
On macOS this diagnostic launcher clears inherited environment variables and
starts the child under an outbound-deny sandbox. It fails closed on other
platforms. This does not isolate the webview and permits no production broker
or model-server traffic; the network gateway remains unimplemented.

This does not demonstrate PDR startup, an installation, complete proxy or
subscription behavior, real key persistence, crash durability, network
isolation, migration, or backup. The synthetic key-value adapter is not a key
store. The existing general Node key-value stub is also unsuitable for real
installations. Do not supply real installation data.

## Disposable runtime diagnostic

On macOS, after building the shared packages, run:

```sh
pnpm --filter mycontexts-desktop run build:diagnostic
node --test packages/mycontexts-desktop/diagnostics/relay-sw.test.mjs
```

Open the resulting debug application shown in the build output. It has a
different application identifier from the desktop spike. It creates no account
and does not read installation data. Its IndexedDB and PouchDB tests write fixed
markers in dedicated diagnostic databases; quit and reopen the app to check
the markers. It does not delete them.

The desktop shell marks its webviews as standalone before frontend scripts run.
The shared UI blocks standalone startup and installation; the diagnostic can
still invoke the SharedWorker startup path directly. Browser selection is
unchanged. A future mobile host must explicitly provide the same host marker
and validate its own worker and lifecycle support.

The diagnostic invokes the same `startPDR` and proxy used by MyContexts,
checks the selected transport and channel handshake, and sends a read-only
`pdrStarted` request. It does not start an installation. For a page-hosted
transport it registers a **single-client test relay** under a dedicated scope,
not the production service worker; it does not exercise production caching,
updates, multiple windows or relay behavior. The diagnostic is not evidence
that a complete installation can be created or recovered.

## Disposable profile-isolation diagnostic

On macOS, build the separate diagnostic:

```sh
pnpm --filter mycontexts-desktop run build:storage-diagnostic
node --test packages/mycontexts-desktop/diagnostics/isolation-marker.test.mjs
```

Open the resulting app shown in the build output. It opens Profile A and Profile
B windows at the same origin, with distinct, fixed WebKit profile identifiers.
Each writes its own synthetic marker to the same named IndexedDB and PouchDB
databases, without creating an account or running the PDR. Check **both**
windows for errors. Quit the entire app and reopen it: both databases in both
windows should report their own marker. An unexpected marker is reported and
not overwritten; a simultaneous write conflict is also a failure. The app
does not delete the markers.

The test demonstrates only separation and restart persistence between these two
profiles in this app on the tested OS. It does not establish isolation from
Safari or other applications, an on-disk location, crash durability or backup.
The experimental desktop spike itself still uses the default WebKit data store;
the diagnostic does not change it. WebKit named profiles require macOS 14 or
later (iOS 17 or later); Tauri/Wry can fall back to the default store on older
systems, so merely specifying identifiers is not a fail-closed isolation policy.
The diagnostic does not enforce network isolation and is not an installation
environment.

On 2026-12-24, on macOS 26.6.2, the diagnostic was opened, quit and reopened.
The user reported that both IndexedDB and PouchDB in both windows found their
own markers after restart. Profile B's two results were also observed in the
app's accessibility tree. No account was created.

For a negative control, build and open the separate collision diagnostic:

```sh
pnpm --filter mycontexts-desktop run build:storage-collision-diagnostic
```

Its two windows deliberately use the **same** third synthetic profile. For
each database, at least one window should report an unexpected marker or a
write conflict. This control does not touch the two profiles above. On the
same macOS test, the user observed an IndexedDB collision and a PouchDB write
conflict, and after restart both databases reported Profile A's marker in the
Profile B window. These failures are expected for the collision control.

## Local network-boundary diagnostic

The following macOS-only diagnostic pair starts two ephemeral HTTP listeners
bound to `127.0.0.1`. It does not start the PDR, create an account, access
external services or modify system firewall settings:

```sh
pnpm --filter mycontexts-desktop run build:network-control
pnpm --filter mycontexts-desktop run build:network-sandbox
node --test packages/mycontexts-desktop/diagnostics/network-check.test.mjs
```

Open the two resulting apps individually. The control applies no policy. The
sandbox diagnostic applies a process-local macOS sandbox policy that denies
outbound network connections except to one listener. The native process
reports whether it can connect to each port. The WebView and SharedWorker then
attempt HTTP, an HTTP redirect, and WebSocket connections. The listeners count
connections; their WebSocket endpoints deliberately reject the handshake, so a
rejected WebSocket with a recorded connection means the endpoint was reached,
not that the sandbox blocked it. When the allowed listener is inaccessible from
the WebView, its counters are unavailable and the results say `null`.

On macOS 26.6.2 on 2026-12-24, the control reached both listeners from native
code, the WebView and SharedWorker; redirect and WebSocket connection attempts
were observed. In the sandbox diagnostic, native TCP reached the allowed port
and failed to connect to the denied port, but HTTP to both ports failed in the
WebView and SharedWorker, including the allowed port. The counter endpoint was
also unavailable, so the WebSocket and redirect results are inconclusive.
This process sandbox is **not a usable installation test boundary** as tested:
the application cannot reach its required local services. Its WebKit subprocess
coverage and behavior on other OS versions remain unproven. Do not infer safety
from failed requests or use this diagnostic policy for a real installation.

For comparison, a separate Node-only macOS diagnostic runs a child under
`sandbox-exec` and uses ephemeral loopback TCP/UDP and Unix-domain listeners. It
requires a Node version with the built-in `WebSocket` API (for example Node 22
or later):

```sh
node --test packages/mycontexts-desktop/diagnostics/node-network-sandbox.test.mjs
```

On the development host, sandboxed Node reached the allowed listener through
`fetch` and `xhr2`; direct fetch, XHR, TCP, WebSocket and redirected fetch to
the other listener did not reach it. The tested UDP datagram and Unix-domain
connection were also blocked; an unrestricted child reached all three local
listeners and the WebSocket endpoint. This does not start the PDR, cover all
network APIs, other processes or operating systems, or prove a complete offline
boundary. Separately, the sidecar test runs the compiled PDR's
synthetic local persistence operations with outbound networking denied; it
does not start the PDR or install an account. The deny-all policy is now used by
the diagnostic Tauri sidecar launcher, not by a production runtime.

## Feasibility gates

The shell is only a starting point. The browser pageworker uses a Service
Worker to relay ports, while the standalone deliberately does not use that
fallback. Production Tauri assets and the development server have different
origins and WebView behavior. A Rust compile check alone does not establish
that either path works.

Before any real use, test both development and bundled assets with disposable
data: UI startup, PDR port connection, worker support, database reopen after
restart, multiple windows, broker reconnect, sleep/resume, upgrade, and storage
location/backup. Validate CSP and narrowly scoped native permissions before
release. Do not equate an app wrapper or IndexedDB persistence with a backup.

## Initial macOS result

On 2026-12-24, the shared PDR and MyContexts frontend built successfully, and
`build:desktop` produced a macOS executable with the frontend embedded. This
confirms compilation and asset packaging.

A separate debug `.app` bundle was built using the already-built frontend and
opened manually on macOS, with no Vite development server configured. The
MyContexts welcome screen appeared. No installation or account action was
performed. This verifies initial rendering of embedded assets only; it does not
establish PDR port connectivity, storage isolation, persistence or recovery.
To reproduce the bundle after building the frontend:

```sh
pnpm --filter mycontexts-desktop exec tauri build --debug --bundles app \
  --config '{"bundle":{"active":true},"build":{"beforeBuildCommand":""}}'
```

This command embeds the existing `mycontexts/dist` without rebuilding it.

The separate diagnostic, opened and restarted on the same macOS machine on
2026-12-24, reported a secure `tauri:` context, selected SharedWorker, received
the channel handshake and a `pdrStarted` response (`false`, as expected without
starting an installation), and found its IndexedDB marker after restart.
Although `navigator.serviceWorker` was present, registering the diagnostic
service worker failed because WebKit requires an HTTP or HTTPS script URL.
Consequently the page-hosted service-worker relay, production offline caching,
service-worker-based updates and notifications cannot be assumed to work on
this embedded origin. These results do not verify PDR startup, real PouchDB
databases, storage isolation, backups or other platforms.

After explicit host selection was added, the diagnostic reported `standalone`
and again received the SharedWorker handshake and read-only status response.
Its dedicated PouchDB marker was written, reopened and found after a process
restart. A separate disposable host-check bundle reached the real welcome
screen after the handshake. No account or installation was created.

## Preparing an isolated installation test

Do not install into this spike yet. `setupUser` retrieves the System and
repository-registry model bundles from repositories derived from their model
URIs through the runtime's HTTPS URL mapping, and model initialization can
trigger further activity. Supplying a local CouchDB URL in the installation
form alone does not redirect those model requests. A separate app identifier
alone does not prove storage or network isolation.

For preparation only, the fixture collector performs anonymous read-only HTTPS
GETs to `perspectives.domains`, refuses redirects and unsupported domains, and
writes a **new** file without overwriting an existing one. It follows model
dependencies and captures revisioned model documents, their inline attachments,
and installation/versioned manifests. It does not collect accounts or user
installation data. Build `perspectives-core` first, then from the repository
root use a new absolute path outside the repository:

```sh
node packages/mycontexts-desktop/diagnostics/collect-public-model-fixtures.mjs \
  /absolute/path/to/new-public-model-fixtures.json
node --test packages/mycontexts-desktop/diagnostics/public-model-fixtures.test.mjs
```

On 2026-12-24 the collector captured 11 model bundles and 33 documents, including
System 7.0. All 11 bundles were subsequently decoded and checked with the
runtime's `readModelBundle` validation, using in-memory PouchDB and a disabled
key-value store. A deliberately mismatched stable mapping was rejected. To
repeat runtime validation, set `FIXTURE` to the captured file's absolute path:

```sh
cd packages/perspectives-core
pnpm exec spago build --offline
ROLLUP_INPUT=./output/Test.PublicModelFixtures/index.js \
  ROLLUP_OUTPUT=./dist/test.public-model-fixtures.node.js \
  pnpm exec rollup -c rollup.node.config.js
PERSPECTIVES_KEYVAL_STORE='' MYCONTEXTS_PUBLIC_MODEL_FIXTURES="$FIXTURE" \
  node dist/test.public-model-fixtures.node.js
```

The test-only fixture server binds to IPv4 loopback and serves captured
documents, their recorded revisions and attachment bytes. It normally selects
an ephemeral port; a fixed port and an explicit directory of diagnostic HTML
and JavaScript assets can be supplied for the HTTP-origin control below.
Unknown requests fail; writes are refused and nothing is forwarded. After
building the runtime test above, exercise it with the real PDR/PouchDB HTTP
client using:

```sh
cd /absolute/path/to/repository
node packages/mycontexts-desktop/diagnostics/public-model-server.integration.mjs \
  /absolute/path/to/public-model-fixtures.json \
  /absolute/path/to/perspectives-core/dist/test.public-model-fixtures.node.js
# On macOS, additionally restrict the Node test process to the fixture port:
node packages/mycontexts-desktop/diagnostics/public-model-server.integration.mjs \
  /absolute/path/to/public-model-fixtures.json \
  /absolute/path/to/perspectives-core/dist/test.public-model-fixtures.node.js --sandbox
node --test packages/mycontexts-desktop/diagnostics/public-model-server.test.mjs \
  packages/mycontexts-desktop/diagnostics/offline-fixture-fetch.test.mjs
```

On the development macOS host, the sandboxed Node test also decoded all 11
captured model bundles and 22 manifests through the fixture server. This is
model validation, not a PDR installation or proof of complete network isolation.
In the disposable macOS guest, these tests passed using the existing signed
Node runtime and its PouchDB fetch dependency bundled into the read-only test
share. The PDR decoded all 11 captured model bundles and all 22 manifest
documents through the local HTTP server; manifest semantics were not checked.
Overwriting a file on the host share produced stale, inconsistent contents in
the guest; use a fresh directory for each run and verify input hashes.
The separate fetch router rewrites only public model-repository reads to the
loopback server and rejects redirects, writes and other destinations. It is
test-only and is **not installed in the app or worker**. It does not intercept
other network mechanisms such as XMLHttpRequest or WebSockets.

These individually revisioned documents are not an atomic repository snapshot.
The captured file is a disposable test input, not a backup. Neither the server
nor the router establishes browser compatibility, redirects an installation,
proves complete network isolation, or proves that an installation will succeed.

The guest-only SharedWorker diagnostic exercises the browser PDR bundle and
PouchDB against the fixture server. It installs the test router before loading
the runtime, reads the server's model and manifest index, and displays the
number of decoded records. Separate WebView and worker checks write fixed
synthetic IndexedDB markers; each worker also writes and reopens a PouchDB
marker. They do not delete the markers. A second worker disables only the PDR
language key-value read, as a diagnostic control, not a production fallback.
Neither worker initializes an installation or configures the production worker.
Build both origin variants from the repository root:

```sh
pnpm --filter mycontexts-desktop run build:fixture-guest
pnpm --filter mycontexts-desktop run build:fixture-http-guest
node --test packages/mycontexts-desktop/diagnostics/fixture-worker-check.test.mjs
```

Only inside the disposable isolated guest, start the fixture server with the
captured public fixture file, port `38753`, and a fresh copy of the built
`dist/fixture-diagnostic` directory. Then open the two diagnostic apps
separately:

```sh
node public-model-server.mjs /absolute/path/to/public-model-fixtures.json \
  38753 /absolute/path/to/fixture-diagnostic
```

On 2026-12-25 in the macOS 26.6.2 guest, the embedded `tauri://localhost`
WebView opened IndexedDB, but its SharedWorker reported origin `null` and
failed to open IndexedDB or PouchDB with an invalid security-context error.
Reading a synthetic Blob in that worker also failed with an I/O error. The
normal PDR test failed before making repository requests. With the key-value
read disabled, several fixture requests succeeded but bundle validation still
failed; the precise cause of that failure was not established.

The loopback-HTTP control reported `http://127.0.0.1:38753` in both WebView and
SharedWorkers. The normal PDR decoded all 11 captured model bundles and 22
manifest documents; the separate key-value-stub control also succeeded.
Synthetic WebView and worker IndexedDB markers and worker PouchDB markers were
found after the app process was closed and reopened. This is a feasibility
result on one OS, not an installation, crash-durability or recovery test.

The server fails if the selected port is occupied. It has no client
authentication, and its CORS policy permits access to its public test data.
The fetch router does not block other network mechanisms, so the separate guest
network boundary remains essential and is not proven by this diagnostic.
**Do not use this loopback server or origin as a production design**: endpoint
ownership, interference by other local processes, origin/port stability,
storage isolation, CSP and native permissions still require a secure design
and validation. No real identity or installation data was used.

For a disposable macOS guest created with Tart, the experimental launcher
below connects the guest's Ethernet device to a Unix datagram socket whose
other end discards frames; it does not forward them to the host network. It
adds no host directory shares by default and disables audio, USB accessories
and clipboard sharing. An optional `--share /absolute/path` exposes only the
specified directory, read-only, as `diagnostics` in the guest. Use a dedicated
directory containing only disposable test files. The launcher requires a
dedicated Tart workspace and an existing guest:

```sh
python3 packages/mycontexts-desktop/diagnostics/isolated-tart-guest.py \
  --tart /absolute/path/to/tart.app/Contents/MacOS/tart \
  --tart-home /absolute/path/to/dedicated-tart-workspace \
  mycontexts-offline
python3 packages/mycontexts-desktop/diagnostics/isolated-tart-guest.test.py
```

On 2026-12-24, a fresh macOS 26.6.2 guest was started with this launcher.
Inside the guest, IPv4 loopback ping succeeded, no default route was found,
an IPv4 connection to `1.1.1.1:443` failed with network unreachable, an IPv6
connection to `2606:4700:4700::1111:443` failed with no route, and DNS lookup
of `perspectives.domains` failed. After restarting with a read-only share, the
network control diagnostic reached both guest-local HTTP listeners from native
code, the WebView and the SharedWorker. Local redirects succeeded and each
local WebSocket attempt reached its listener, which intentionally rejected the
handshake.

The separate guest-only diagnostic makes anonymous HTTPS and WebSocket attempts
to `1.1.1.1`, directly and, for HTTPS, through a local redirect. Build it with
`pnpm --filter mycontexts-desktop run build:network-guest` and run it only in
the disposable isolated guest. In that guest, both the WebView and SharedWorker
reported failed direct and redirected HTTPS requests and rejected WebSockets,
while the local control checks succeeded. The local server recorded each
external redirect request once, confirming that the redirect was issued before
the reported failure. A rejection can also be caused by TLS, CORS or server
behavior and does not by itself prove a connection was blocked; these checks
do not prove every external path is closed. Tart's initial OS installation uses
its own default networking; no MyContexts installation was started during that
step.

Before attempting installation, prepare a disposable app profile and identity,
a synthetic model repository and any required broker/database services. Enforce
network access to test endpoints only, including redirects and WebSockets;
demonstrate that real service endpoints are unreachable. Verify the actual
storage location and ensure test cleanup cannot affect other applications.
Then test installation, data creation, a full process restart and reopening,
with explicit failures and no real keys or existing identity files. Restore and
broker-offline behavior remain separate tests.

An earlier development configuration used port 5177, which was already occupied;
the spike briefly opened that existing server instead of its own. It was stopped
without an installation or account action. The fixed development URL was then
removed in favor of Tauri's built-in server. The revised development setup and
the embedded application still need the remaining interactive tests with
disposable data.
