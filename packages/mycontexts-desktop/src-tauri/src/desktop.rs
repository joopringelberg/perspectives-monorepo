//! The desktop application: starts the PDR host and connects its windows to it.

use crate::{
    dialog::{ask, choose, local, Question, Wanted},
    frames::{read_frame, Assembler, Frame},
    keychain_vault::KeychainVault,
    single_copy::SingleCopy,
    updates::{self, test_crash, Keys},
};
use objc2::{
    ffi::class_addMethod,
    msg_send,
    runtime::{AnyClass, AnyObject, Imp, Sel},
    sel, MainThreadMarker,
};
use objc2_app_kit::{NSApplication, NSApplicationTerminateReply};
use security_framework::os::macos::keychain::SecKeychain;
use serde_json::value::RawValue;
use std::{
    collections::{HashMap, VecDeque},
    fs,
    io::Write,
    os::{
        fd::AsRawFd,
        unix::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt},
    },
    path::{Path, PathBuf},
    process::{Child, ChildStdin, Command, Stdio},
    sync::{
        atomic::{AtomicBool, AtomicU64, Ordering},
        mpsc, Arc, Condvar, Mutex, OnceLock,
    },
    thread,
    time::{Duration, Instant},
};
use tauri::{
    ipc::{Channel, InvokeBody, InvokeResponseBody},
    menu::{Menu, MenuItem, MenuItemKind},
    webview::{DownloadEvent, NewWindowResponse},
    AppHandle, Manager, State, Url, WebviewUrl, WebviewWindow, WebviewWindowBuilder,
};

/// Determines where the data and the keys are, so it can never change.
pub const IDENTIFIER: &str = "domains.perspectives.mycontexts.desktop";
pub const DEVELOPMENT_IDENTIFIER: &str = "domains.perspectives.mycontexts.desktop-development";
/// A larger log is put aside at the next start.
const MAX_LOG: u64 = 10 * 1024 * 1024;
const INSTALLATION: &str = "installation.mycontexts";
/// Its presence means that an installation was completed here, so that a missing file is an error.
const INSTALLED: &str = "installed";
/// The name of the key for backups in the keychain.
const BACKUP_KEY: &str = "backup";
/// What the installation file was before an update, if there are no backups. The host removes it when the new
/// version works.
const BEFORE_UPDATE: &str = "installation.mycontexts.before-update";
const PIECE: usize = 1024 * 1024;
/// After this time the user decides whether to go on waiting.
const STOP_LIMIT: Duration = Duration::from_secs(30);
/// A window that does not answer cannot keep the application open.
const FINISH_LIMIT: Duration = Duration::from_secs(3);
/// More failures than this within the period are not solved by starting the PDR again.
const RESTARTS: usize = 3;
const RESTART_PERIOD: Duration = Duration::from_secs(300);
const STOPPED: &str = "MyContexts has stopped working";

type Answer = Result<Box<RawValue>, String>;

struct Window {
    client: String,
    channel: Channel<InvokeResponseBody>,
    assembler: Assembler,
}

struct Launch {
    node: PathBuf,
    script: PathBuf,
    arguments: Vec<String>,
}

enum Phase {
    Starting,
    Ready,
    Failed(String),
}

pub struct Desktop {
    directory: PathBuf,
    launch: Launch,
    copy: SingleCopy,
    keychain: Mutex<KeychainVault>,
    backup_keychain: Mutex<KeychainVault>,
    /// What the user has chosen in a dialog. Windows cannot name another folder or file.
    backup_folder: Mutex<Option<PathBuf>>,
    backup_file: Mutex<Option<PathBuf>>,
    phase: Mutex<Phase>,
    phase_changed: Condvar,
    /// Held while the PDR starts, and while the application is replaced, when it must not start.
    starting: Mutex<()>,
    child: Mutex<Option<Child>>,
    // Never locked while holding another lock, because writing can take as long as the PDR is busy.
    // Only start() does, when nobody can write yet.
    input: Mutex<Option<ChildStdin>>,
    windows: Mutex<HashMap<String, Window>>,
    /// The clients that have been asked to send what they still have.
    finishing: Mutex<Vec<String>>,
    finished: Condvar,
    failures: Mutex<VecDeque<Instant>>,
    stopping: AtomicBool,
    /// The PDR process ends on purpose, to be replaced by a new one.
    replacing: AtomicBool,
    /// Everything has been saved, or the user chose not to wait for that.
    may_exit: AtomicBool,
    /// macOS waits for an answer before it ends the application.
    system_waits: AtomicBool,
    // Questions of this application. Their ids are texts; those of windows are numbers.
    waiting: Mutex<HashMap<String, mpsc::Sender<Answer>>>,
    next: AtomicU64,
}

impl Desktop {
    fn new(
        directory: PathBuf,
        launch: Launch,
        copy: SingleCopy,
        keychain: KeychainVault,
        backup_keychain: KeychainVault,
    ) -> Self {
        Self {
            directory,
            launch,
            copy,
            keychain: Mutex::new(keychain),
            backup_keychain: Mutex::new(backup_keychain),
            backup_folder: Mutex::new(None),
            backup_file: Mutex::new(None),
            phase: Mutex::new(Phase::Starting),
            phase_changed: Condvar::new(),
            starting: Mutex::new(()),
            child: Mutex::new(None),
            input: Mutex::new(None),
            windows: Mutex::new(HashMap::new()),
            finishing: Mutex::new(Vec::new()),
            finished: Condvar::new(),
            failures: Mutex::new(VecDeque::new()),
            stopping: AtomicBool::new(false),
            replacing: AtomicBool::new(false),
            may_exit: AtomicBool::new(false),
            system_waits: AtomicBool::new(false),
            waiting: Mutex::new(HashMap::new()),
            next: AtomicU64::new(1),
        }
    }

    pub fn wait_until_ready(&self) -> Result<(), String> {
        let phase = self
            .phase_changed
            .wait_while(self.phase.lock().unwrap(), |phase| {
                matches!(phase, Phase::Starting)
            })
            .unwrap();
        match &*phase {
            Phase::Failed(error) => Err(error.clone()),
            _ => Ok(()),
        }
    }

    fn write(&self, frame: Frame) -> Result<(), String> {
        let bytes = frame.encode()?;
        let mut input = self.input.lock().unwrap();
        let stream = input.as_mut().ok_or(STOPPED)?;
        stream
            .write_all(&bytes)
            .and_then(|_| stream.flush())
            .map_err(|error| format!("{STOPPED}: {error}"))
    }

    /// Asks the PDR host something. Must not be used by the thread that reads its answers.
    fn request(&self, frame: Frame) -> Answer {
        self.question(frame)?
            .recv()
            .unwrap_or_else(|_| Err(STOPPED.into()))
    }

    fn question(&self, frame: Frame) -> Result<mpsc::Receiver<Answer>, String> {
        let id = self.next.fetch_add(1, Ordering::Relaxed).to_string();
        let (sender, receiver) = mpsc::channel();
        self.waiting.lock().unwrap().insert(id.clone(), sender);
        if let Err(error) = self.write(frame.with("id", &id)) {
            self.waiting.lock().unwrap().remove(&id);
            return Err(error);
        }
        Ok(receiver)
    }

    /// Starts the PDR and opens the installation. Windows wait for this.
    fn start(self: &Arc<Self>) {
        let _starting = self.starting.lock().unwrap();
        loop {
            let reader = self.start_process();
            let result = reader
                .as_ref()
                .map_err(String::clone)
                .and_then(|_| self.open());
            let mut phase = self.phase.lock().unwrap();
            // ended() removes the input before it looks at the phase, so a failure is not missed.
            let running = self.input.lock().unwrap().is_some();
            *phase = match result {
                Ok(()) if running => Phase::Ready,
                Err(error) if !error.starts_with(STOPPED) => Phase::Failed(error),
                _ if self.may_restart() => {
                    drop(phase);
                    self.kill();
                    // Otherwise it could still disconnect the next process.
                    let _ = reader.map(thread::JoinHandle::join);
                    continue;
                }
                _ => Phase::Failed(STOPPED.into()),
            };
            return self.phase_changed.notify_all();
        }
    }

    fn may_restart(&self) -> bool {
        !self.stopping.load(Ordering::SeqCst)
            && may_restart(&mut self.failures.lock().unwrap(), Instant::now())
    }

    fn start_process(self: &Arc<Self>) -> Result<thread::JoinHandle<()>, String> {
        let mut child = Command::new(&self.launch.node)
            .arg("--no-warnings")
            .args(&self.launch.arguments)
            .arg(&self.launch.script)
            // Threads of Node do not start when the present directory is gone or not accessible.
            .current_dir(&self.directory)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .map_err(|error| format!("The PDR could not be started: {error}"))?;
        let mut output = child.stdout.take().ok_or("Missing output of the PDR")?;
        *self.input.lock().unwrap() = child.stdin.take();
        *self.child.lock().unwrap() = Some(child);
        let desktop = self.clone();
        Ok(thread::spawn(move || {
            loop {
                match read_frame(&mut output) {
                    Ok(Some(frame)) => desktop.handle(frame),
                    Ok(None) => break,
                    Err(error) => {
                        eprintln!("The connection with the PDR failed: {error}");
                        break;
                    }
                }
            }
            desktop.ended();
        }))
    }

    fn open(&self) -> Result<(), String> {
        let mode = if self.directory.join(INSTALLED).exists() {
            "open"
        } else {
            "start"
        };
        let mut command = Frame::new("open")
            .with("path", &self.directory.join(INSTALLATION))
            .with("mode", &mode);
        if let Some(pause) = test_setting("BACKUP_PAUSE").and_then(|pause| pause.parse().ok()) {
            let pause: u32 = pause;
            command = command.with("backupPause", &pause);
        }
        let answer = self.request(command)?;
        let opened: serde_json::Value =
            serde_json::from_str(answer.get()).map_err(|error| error.to_string())?;
        if opened["stoppedCleanly"] == false {
            eprintln!("The PDR did not stop cleanly the last time");
        }
        if opened["state"] == "complete" {
            let account = opened["account"]
                .as_str()
                .ok_or("The installation does not name its account")?;
            let keys = self.stored_identity(account)?.ok_or("keysMissing")?;
            self.set_identity(account, &keys)?;
            // There are no backups of a backup.
            if opened["access"] != "readonly" && opened["access"] != "superseded" {
                self.use_backup_key();
            }
        }
        Ok(())
    }

    /// Without the key the user has to set up backups again; the status tells that.
    fn use_backup_key(&self) {
        let keychain = self.backup_keychain.lock().unwrap();
        let stored = match keychain
            .adopt(BACKUP_KEY)
            .and_then(|_| keychain.read(BACKUP_KEY))
        {
            Ok(key) => serde_json::from_slice::<Box<RawValue>>(key.as_ref())
                .map_err(|error| error.to_string()),
            Err(error) if KeychainVault::is_missing(&error) => return,
            Err(error) => Err(error.to_string()),
        };
        let used =
            stored.and_then(|key| self.request(Frame::new("configureBackup").with("secret", &key)));
        if let Err(error) = used {
            eprintln!("The key for backups cannot be used: {error}");
        }
    }

    /// The host checks that the keys form valid pairs and belong to the account.
    fn set_identity(&self, account: &str, keys: &RawValue) -> Result<(), String> {
        self.request(
            Frame::new("identity")
                .with("userId", &account)
                .with("keys", &keys),
        )
        .map(|_| ())
    }

    fn stored_identity(&self, account: &str) -> Result<Option<Box<RawValue>>, String> {
        let keychain = self.keychain.lock().unwrap();
        let stored = keychain.adopt(account).and_then(|_| keychain.read(account));
        match stored {
            Ok(keys) => serde_json::from_slice(keys.as_ref())
                .map(Some)
                .map_err(|_| "The keys in the keychain are damaged".into()),
            Err(error) if KeychainVault::is_missing(&error) => Ok(None),
            Err(error) => Err(error.to_string()),
        }
    }

    fn store_identity(&self, account: &str, keys: &RawValue) -> Result<(), String> {
        self.set_identity(account, keys)?;
        self.keep_identity(account, keys)
    }

    fn keep_identity(&self, account: &str, keys: &RawValue) -> Result<(), String> {
        let value = |keys: &RawValue| serde_json::from_str::<serde_json::Value>(keys.get()).ok();
        match self.stored_identity(account)? {
            Some(stored) if value(&stored) == value(keys) => Ok(()),
            Some(_) => Err("The keychain of this Mac has other keys for this account".into()),
            None => self
                .keychain
                .lock()
                .unwrap()
                .write_once(account, keys.get().as_bytes())
                .map_err(|error| error.to_string()),
        }
    }

    fn handle(self: &Arc<Self>, frame: Frame) {
        let kind = frame.text("type");
        if let (Some("result" | "error"), Some(id)) = (kind.as_deref(), frame.text("id")) {
            if let Some(sender) = self.waiting.lock().unwrap().remove(&id) {
                let result = frame.header.message.get("result").cloned();
                let _ = sender.send(match frame.text("error") {
                    Some(error) => Err(error),
                    None => Ok(result.unwrap_or_default()),
                });
            }
        } else if let Some(client) = frame.text("client") {
            self.deliver(&client, &frame);
        } else if kind.as_deref() == Some("installed") {
            if let Err(error) = fs::write(self.directory.join(INSTALLED), "") {
                eprintln!("Could not record the installation: {error}");
            }
        } else if kind.as_deref() == Some("restarting") {
            self.replacing.store(true, Ordering::SeqCst);
        } else if kind.as_deref() == Some("saveFailed") {
            let desktop = self.clone();
            let reason = frame.text("error").unwrap_or_default();
            thread::spawn(move || desktop.save_failed(reason));
        }
    }

    /// The PDR could not write the installation file, which now is as it was before the last change. Lets
    /// the user solve that. Then a new PDR goes on from there, because this one remembers more.
    fn save_failed(&self, mut reason: String) {
        // While stopping, stop() asks this question.
        while !self.stopping.load(Ordering::SeqCst) {
            if !ask(&not_saved(&reason)) {
                return self.end_now();
            }
            self.replacing.store(true, Ordering::SeqCst);
            match self.request(Frame::new("stop")) {
                Ok(_) => return,
                Err(error) => reason = error,
            }
            self.replacing.store(false, Ordering::SeqCst);
        }
    }

    /// The user chose to lose what is not saved.
    fn end_now(&self) {
        self.stopping.store(true, Ordering::SeqCst);
        self.may_exit.store(true, Ordering::SeqCst);
        self.kill();
        if let Some(app) = APP.get() {
            app.exit(1);
        }
    }

    fn kill(&self) {
        if let Some(mut child) = self.child.lock().unwrap().take() {
            let _ = child.kill();
            let _ = child.wait();
        }
    }

    fn deliver(&self, client: &str, frame: &Frame) {
        let channel = self
            .windows
            .lock()
            .unwrap()
            .values()
            .find(|window| window.client == client)
            .map(|window| window.channel.clone());
        if let Some(channel) = channel {
            send_in_pieces(&channel, frame);
        }
    }

    /// The PDR process is gone. Unless that is on purpose, starts it again and lets the windows reconnect.
    fn ended(self: &Arc<Self>) {
        *self.input.lock().unwrap() = None;
        self.waiting.lock().unwrap().clear();
        if self.stopping.load(Ordering::SeqCst) {
            return;
        }
        let mut phase = self.phase.lock().unwrap();
        // While it is starting, start() deals with it.
        if !matches!(*phase, Phase::Ready) {
            return;
        }
        let again = self.replacing.swap(false, Ordering::SeqCst) || self.may_restart();
        *phase = if again {
            Phase::Starting
        } else {
            Phase::Failed(STOPPED.into())
        };
        drop(phase);
        self.kill();
        let windows = std::mem::take(&mut *self.windows.lock().unwrap());
        if again {
            eprintln!("The PDR has ended and is started again");
            let desktop = self.clone();
            thread::spawn(move || desktop.start());
        }
        for window in windows.values() {
            send_in_pieces(&window.channel, &Frame::new("stopped"));
        }
    }

    /// Lets windows send what the user has entered but what has not been sent yet.
    fn finish(&self, label: Option<&str>) {
        let asked: Vec<_> = self
            .windows
            .lock()
            .unwrap()
            .iter()
            .filter(|(name, _)| label.is_none_or(|label| label == name.as_str()))
            .map(|(_, window)| (window.client.clone(), window.channel.clone()))
            .collect();
        self.finishing
            .lock()
            .unwrap()
            .extend(asked.iter().map(|(client, _)| client.clone()));
        for (_, channel) in &asked {
            send_in_pieces(channel, &Frame::new("finish"));
        }
        let busy =
            |waiting: &mut Vec<String>| asked.iter().any(|(client, _)| waiting.contains(client));
        let (mut waiting, result) = self
            .finished
            .wait_timeout_while(self.finishing.lock().unwrap(), FINISH_LIMIT, busy)
            .unwrap();
        if result.timed_out() {
            eprintln!("A window did not finish in time");
        }
        waiting.retain(|client| asked.iter().all(|(other, _)| other != client));
    }

    fn has_finished(&self, client: &str) {
        self.finishing
            .lock()
            .unwrap()
            .retain(|other| other != client);
        self.finished.notify_all();
    }

    fn connect(&self, label: &str, channel: Channel<InvokeResponseBody>) -> Result<(), String> {
        self.wait_until_ready()?;
        // A window that is reloaded connects again, as another client.
        self.disconnect(label);
        let client = format!("{label}#{}", self.next.fetch_add(1, Ordering::Relaxed));
        self.windows.lock().unwrap().insert(
            label.into(),
            Window {
                client: client.clone(),
                channel,
                assembler: Assembler::default(),
            },
        );
        self.request(Frame::new("connect").with("client", &client))
            .map(|_| ())
    }

    fn disconnect(&self, label: &str) {
        let window = self.windows.lock().unwrap().remove(label);
        if let Some(window) = window {
            self.has_finished(&window.client);
            let command = Frame::new("disconnect").with("client", &window.client);
            if let Err(error) = self.write(command) {
                eprintln!("Could not disconnect a window: {error}");
            }
        }
    }

    /// What a window asks about backups. This can take minutes and show dialogs.
    fn backup(&self, request: &Frame) -> Answer {
        let operation = request.text("operation").unwrap_or_default();
        match operation.as_str() {
            "status" => self.request(Frame::new("backupStatus")),
            "now" => self.request(Frame::new("backupNow")),
            "chooseFolder" => self.choose_path(Wanted::Folder, &self.backup_folder),
            "chooseBackup" => self.choose_path(Wanted::File, &self.backup_file),
            "configure" => self.configure_backup(request.text("passphrase")),
            "recoveryStatus" | "continueWithout" => self.request(Frame::new(&operation)),
            "move" | "cancelMove" | "recover" => {
                self.finish(None);
                self.last_request(Frame::new(&operation))
            }
            "restore" => self.restore(request.text("passphrase")),
            "discard" => self.discard(),
            _ => Err("Unknown request about backups".into()),
        }
    }

    fn choose_path(&self, wanted: Wanted, chosen: &Mutex<Option<PathBuf>>) -> Answer {
        let app = APP.get().ok_or("The application is starting")?;
        let message = match wanted {
            Wanted::Folder => local(
                "Choose the folder for your backups",
                "Kies de map voor uw reservekopieën",
            ),
            Wanted::File => local(
                "Choose a backup of MyContexts",
                "Kies een reservekopie van MyContexts",
            ),
        };
        let path = choose(app, wanted, message);
        if path.is_some() {
            chosen.lock().unwrap().clone_from(&path);
        }
        serde_json::value::to_raw_value(&path).map_err(|error| error.to_string())
    }

    /// A folder or passphrase that has not been given stays the same.
    fn configure_backup(&self, passphrase: Option<String>) -> Answer {
        let mut settings = Frame::new("configureBackup").with("make", &true);
        if let Some(folder) = &*self.backup_folder.lock().unwrap() {
            settings = settings.with("folder", folder);
        }
        if let Some(passphrase) = passphrase {
            let key = self.request(Frame::new("createSecret").with("passphrase", &passphrase))?;
            self.backup_keychain
                .lock()
                .unwrap()
                .replace(BACKUP_KEY, key.get().as_bytes())
                .map_err(|error| error.to_string())?;
            settings = settings.with("secret", &key);
        }
        self.request(settings)
    }

    /// Puts the installation in the chosen backup in the place of the one on this computer.
    fn restore(&self, passphrase: Option<String>) -> Answer {
        #[derive(serde::Deserialize)]
        struct Restored {
            account: String,
            keys: Box<RawValue>,
            access: String,
        }
        let source = self.backup_file.lock().unwrap().clone();
        let source = source.ok_or("No backup has been chosen")?;
        let answer = self.request(
            Frame::new("restore")
                .with("source", &source)
                .with("passphrase", &passphrase),
        )?;
        let restored: Restored =
            serde_json::from_str(answer.get()).map_err(|error| error.to_string())?;
        self.keep_identity(&restored.account, &restored.keys)?;
        self.finish(None);
        let answer = self.last_request(
            Frame::new("replace")
                .with("source", &source)
                .with("access", &restored.access),
        )?;
        if let Err(error) = self.backup_keychain.lock().unwrap().remove(BACKUP_KEY) {
            eprintln!("Could not remove the key for backups: {error}");
        }
        fs::write(self.directory.join(INSTALLED), "").map_err(|error| error.to_string())?;
        Ok(answer)
    }

    /// Removes a backup that was opened to consult it, with the keys that came with it.
    fn discard(&self) -> Answer {
        let status = self.request(Frame::new("backupStatus"))?;
        let status: serde_json::Value =
            serde_json::from_str(status.get()).map_err(|error| error.to_string())?;
        if status["access"] != "readonly" {
            return Err("Only an opened backup can be closed".into());
        }
        // Without this mark a missing installation is not an error.
        match fs::remove_file(self.directory.join(INSTALLED)) {
            Err(error) if error.kind() != std::io::ErrorKind::NotFound => {
                return Err(error.to_string())
            }
            _ => {}
        }
        let answer = self.last_request(Frame::new("discard"))?;
        let left: serde_json::Value =
            serde_json::from_str(answer.get()).map_err(|error| error.to_string())?;
        if let Some(account) = left["account"].as_str() {
            if let Err(error) = self.keychain.lock().unwrap().remove(account) {
                eprintln!("Could not remove the keys: {error}");
            }
        }
        Ok(answer)
    }

    /// A request after which the PDR process ends, to be replaced by a new one.
    fn last_request(&self, frame: Frame) -> Answer {
        self.replacing.store(true, Ordering::SeqCst);
        let answer = self.request(frame);
        if answer.is_err() {
            self.replacing.store(false, Ordering::SeqCst);
        }
        answer
    }

    /// Stops the PDR and lets install put another version in the place of this application, which then gets the
    /// keys and is opened. If this fails before that, the PDR starts again and the user goes on.
    pub fn replace_application(
        &self,
        install: impl FnOnce() -> Result<(), String>,
        hand_over: impl FnOnce(&Keys) -> Result<(), String>,
        open: impl FnOnce() -> Result<(), String>,
    ) -> Result<(), String> {
        let starting = self.starting.lock().unwrap();
        let runs = matches!(*self.phase.lock().unwrap(), Phase::Ready);
        let account = if runs {
            self.make_way()?
        } else {
            // This version cannot open the installation; perhaps the next one can.
            self.kill();
            self.keep_copy()?;
            None
        };
        test_crash("prepared");
        // Once it has been replaced, the keychain may no longer recognise this program.
        let keys = self.keys_of(account);
        install()?;
        // From here on this program only ends. The PDR of the new version must not start in it.
        std::mem::forget(starting);
        self.stopping.store(true, Ordering::SeqCst);
        if let Err(error) = hand_over(&keys) {
            eprintln!("The user has to allow the use of the keys: {error}");
        }
        test_crash("handed over");
        if QUITTING.load(Ordering::SeqCst) {
            *self.phase.lock().unwrap() = Phase::Failed(STOPPED.into());
            self.phase_changed.notify_all();
            return Ok(());
        }
        self.copy.stop_listening();
        if let Err(error) = open() {
            eprintln!("Could not open the new version: {error}");
        }
        self.may_exit.store(true, Ordering::SeqCst);
        if let Some(app) = APP.get() {
            app.exit(0);
        }
        Ok(())
    }

    /// Lets the PDR save everything, make a backup and end. Returns the account.
    fn make_way(&self) -> Result<Option<String>, String> {
        #[derive(serde::Deserialize)]
        struct Prepared {
            backup: String,
            account: Option<String>,
        }
        self.finish(None);
        self.replacing.store(true, Ordering::SeqCst);
        eprintln!("The PDR makes way for the new version");
        let answer = self.question(Frame::new("prepareUpdate"))?;
        let answer = loop {
            match answer.recv_timeout(STOP_LIMIT) {
                Ok(Ok(answer)) => break answer,
                Ok(Err(reason)) => {
                    self.replacing.store(false, Ordering::SeqCst);
                    return Err(reason);
                }
                Err(mpsc::RecvTimeoutError::Timeout) => {
                    // When the PDR has ended after all, another one takes over.
                    if !ask(&still_preparing()) {
                        return Err(local(
                            "MyContexts was still busy.",
                            "MyContexts was nog bezig.",
                        )
                        .into());
                    }
                }
                Err(mpsc::RecvTimeoutError::Disconnected) => return Err(STOPPED.into()),
            }
        };
        let prepared: Prepared =
            serde_json::from_str(answer.get()).map_err(|error| error.to_string())?;
        self.wait_for_end();
        match prepared.backup.as_str() {
            "made" => {}
            "none" => self.keep_copy()?,
            _ => {
                return Err(local(
                    "First a backup has to be made, and that failed. You can see why in Settings, tab Backup.",
                    "Eerst moet er een reservekopie worden gemaakt, en dat is mislukt. U ziet waarom in Settings, tabblad Reservekopie.",
                )
                .into())
            }
        }
        Ok(prepared.account)
    }

    /// Nothing may have the installation file open.
    fn keep_copy(&self) -> Result<(), String> {
        let source = self.directory.join(INSTALLATION);
        let copy = self.directory.join(BEFORE_UPDATE);
        // No version has worked with the data since an earlier copy, so that one is the better one.
        if copy.exists() || !source.exists() {
            return Ok(());
        }
        let with = |path: &Path, end: &str| {
            let mut path = path.as_os_str().to_owned();
            path.push(end);
            PathBuf::from(path)
        };
        let partial = with(&copy, ".partial");
        let mut parts = vec![(source.clone(), partial.clone())];
        let log = with(&source, "-wal");
        if log.exists() {
            parts.insert(0, (log, with(&copy, "-wal")));
        }
        for (from, to) in parts {
            let output = Command::new("/bin/cp")
                .arg("-c")
                .args([from, to])
                .output()
                .map_err(|error| error.to_string())?;
            if !output.status.success() {
                let _ = fs::remove_file(&partial);
                return Err(String::from_utf8_lossy(&output.stderr).into());
            }
        }
        fs::rename(partial, copy).map_err(|error| error.to_string())
    }

    /// The keys that the next version needs to go on without questions.
    fn keys_of(&self, account: Option<String>) -> Keys {
        let mut keys = Keys::default();
        let places = [
            (&self.keychain, account),
            (&self.backup_keychain, Some(BACKUP_KEY.into())),
        ];
        for (keychain, account) in places {
            let keychain = keychain.lock().unwrap();
            let Some(account) = account else { continue };
            match keychain.read(&account) {
                Ok(value) => {
                    if let Ok(value) = serde_json::from_slice(value.as_ref()) {
                        keys.0.insert(keychain.service().into(), (account, value));
                    }
                }
                Err(error) if KeychainVault::is_missing(&error) => {}
                Err(error) => eprintln!("Could not read a key for the next version: {error}"),
            }
        }
        keys
    }

    fn receive(self: &Arc<Self>, label: &str, piece: &[u8]) -> Result<(), String> {
        let (client, frames) = {
            let mut windows = self.windows.lock().unwrap();
            let window = windows
                .get_mut(label)
                .ok_or("This window is not connected")?;
            (window.client.clone(), window.assembler.push(piece)?)
        };
        for frame in frames {
            if frame.header.message.contains_key("id") && frame.number("id").is_none() {
                return Err("Windows number their messages".into());
            }
            match frame.text("type").as_deref() {
                // The window does not decide on whose behalf it speaks.
                Some("message") | Some("keyValue") => self.write(frame.with("client", &client))?,
                Some("storeIdentity") => {
                    let account = frame.text("userId").ok_or("Missing account")?;
                    let keys = frame.header.message.get("keys").ok_or("Missing keys")?;
                    let answer = match self.store_identity(&account, keys) {
                        Ok(()) => Frame::new("result"),
                        Err(error) => Frame::new("error").with("error", &error),
                    };
                    self.deliver(&client, &answer.with("id", &frame.number("id")));
                }
                Some("backup") => {
                    let (desktop, client) = (self.clone(), client.clone());
                    thread::spawn(move || {
                        let answer = match desktop.backup(&frame) {
                            Ok(result) => Frame::new("result").with("result", &result),
                            Err(error) => Frame::new("error").with("error", &error),
                        };
                        desktop.deliver(&client, &answer.with("id", &frame.number("id")));
                    });
                }
                Some("finished") => self.has_finished(&client),
                _ => return Err("Windows cannot send this message".into()),
            }
        }
        Ok(())
    }

    /// Lets the PDR finish and save its work and ends it. Goes on until that has succeeded or the user
    /// chooses to quit anyway.
    fn stop(&self) {
        // The PDR may be starting again after a failure.
        let _ = self.wait_until_ready();
        self.stopping.store(true, Ordering::SeqCst);
        while let Ok(answer) = self.question(Frame::new("stop")) {
            let question = loop {
                match answer.recv_timeout(STOP_LIMIT) {
                    Ok(Ok(_)) => return self.wait_for_end(),
                    Ok(Err(reason)) => break not_saved(&reason),
                    Err(mpsc::RecvTimeoutError::Timeout) => {
                        if !ask(&still_busy()) {
                            return self.kill();
                        }
                    }
                    Err(mpsc::RecvTimeoutError::Disconnected) => {
                        eprintln!("The PDR ended before it had saved everything");
                        return self.kill();
                    }
                }
            };
            if !ask(&question) {
                return self.kill();
            }
        }
        self.kill();
    }

    fn wait_for_end(&self) {
        let start = Instant::now();
        while start.elapsed() < FINISH_LIMIT {
            match self.child.lock().unwrap().as_mut().map(Child::try_wait) {
                Some(Ok(None)) => {}
                _ => break,
            }
            thread::sleep(Duration::from_millis(10));
        }
        self.kill();
    }
}

fn may_restart(failures: &mut VecDeque<Instant>, now: Instant) -> bool {
    failures.retain(|failure| now.duration_since(*failure) < RESTART_PERIOD);
    failures.push_back(now);
    failures.len() <= RESTARTS
}

fn not_saved(reason: &str) -> Question {
    let text = local(
        "Your last change was not saved; everything before it was. Check whether there is room on the disk and try again.",
        "Uw laatste wijziging is niet opgeslagen, alles daarvoor wel. Kijk of er ruimte is op de schijf en probeer het opnieuw.",
    );
    Question {
        title: local(
            "MyContexts cannot save your changes",
            "MyContexts kan uw wijzigingen niet opslaan",
        ),
        text: format!("{text}\n\n{reason}"),
        buttons: vec![
            local("Try Again", "Probeer opnieuw"),
            local("Quit Anyway", "Stop toch"),
        ],
        serious: true,
    }
}

fn still_busy() -> Question {
    Question {
        title: local(
            "MyContexts is still saving your changes",
            "MyContexts is nog bezig uw wijzigingen op te slaan",
        ),
        text: local(
            "If you quit now, your latest changes can be lost.",
            "Als u nu stopt, kunnen uw laatste wijzigingen verloren gaan.",
        )
        .into(),
        buttons: vec![
            local("Keep Waiting", "Wacht nog even"),
            local("Quit Anyway", "Stop toch"),
        ],
        serious: true,
    }
}

fn still_preparing() -> Question {
    Question {
        title: local(
            "MyContexts is still saving your work",
            "MyContexts is nog bezig uw werk te bewaren",
        ),
        text: local(
            "That has to be finished before the new version can be installed.",
            "Dat moet klaar zijn voordat de nieuwe versie kan worden geïnstalleerd.",
        )
        .into(),
        buttons: vec![
            local("Keep Waiting", "Wacht nog even"),
            local("Do Not Install", "Niet installeren"),
        ],
        serious: false,
    }
}

/// Which windows the PDR serves; only used by the tests.
pub fn status(app: &AppHandle) -> Result<String, String> {
    let desktop = app.state::<Arc<Desktop>>().inner().clone();
    desktop
        .request(Frame::new("status"))
        .map(|status| status.get().to_owned())
}

fn send_in_pieces(channel: &Channel<InvokeResponseBody>, frame: &Frame) {
    let sent = frame.encode().and_then(|bytes| {
        for piece in bytes.chunks(PIECE) {
            channel
                .send(InvokeResponseBody::Raw(piece.to_vec()))
                .map_err(|error| error.to_string())?;
        }
        Ok(())
    });
    if let Err(error) = sent {
        eprintln!("Could not deliver a message to a window: {error}");
    }
}

#[tauri::command(async)]
pub fn host_connect(
    window: WebviewWindow,
    desktop: State<'_, Arc<Desktop>>,
    channel: Channel<InvokeResponseBody>,
) -> Result<(), String> {
    desktop.connect(window.label(), channel)
}

#[tauri::command(async)]
pub fn host_send(
    window: WebviewWindow,
    desktop: State<'_, Arc<Desktop>>,
    request: tauri::ipc::Request<'_>,
) -> Result<(), String> {
    match request.body() {
        InvokeBody::Raw(piece) if piece.len() <= PIECE => desktop.receive(window.label(), piece),
        _ => Err("Expected a piece of a message".into()),
    }
}

/// Settings for the automated tests. Release builds ignore them.
pub fn test_setting(name: &str) -> Option<String> {
    if cfg!(debug_assertions) {
        std::env::var(format!("MYCONTEXTS_TEST_{name}")).ok()
    } else {
        None
    }
}

/// A debug build with everything in it is only made for tests. Without this check one that does not get its
/// settings would open the development installation of this user.
fn own_test_setting(name: &str) -> Result<Option<String>, String> {
    let setting = test_setting(name);
    if setting.is_none() && cfg!(debug_assertions) && own_resources().is_some() {
        return Err(format!("A test application needs the setting {name}"));
    }
    Ok(setting)
}

pub fn open_keychain() -> Result<SecKeychain, Box<dyn std::error::Error>> {
    use security_framework::os::macos::keychain::CreateOptions;
    const TEST_PASSWORD: &str = "synthetic-test-password";
    let Some(path) = own_test_setting("KEYCHAIN")? else {
        return Ok(SecKeychain::default()?);
    };
    // A test must fail instead of asking the user for a password that only the test knows.
    std::mem::forget(SecKeychain::disable_user_interaction()?);
    if !Path::new(&path).exists() {
        return Ok(CreateOptions::new().password(TEST_PASSWORD).create(&path)?);
    }
    let mut keychain = SecKeychain::open(&path)?;
    keychain.unlock(Some(TEST_PASSWORD))?;
    Ok(keychain)
}

static APP: OnceLock<AppHandle> = OnceLock::new();
/// The user wants to quit.
static QUITTING: AtomicBool = AtomicBool::new(false);

/// Where this application has what it needs to work on every Mac. A development build does not have that.
fn own_resources() -> Option<PathBuf> {
    // Tauri does not give this when there is a link in the path.
    let program = std::env::current_exe().ok()?.canonicalize().ok()?;
    let resources = program.parent()?.parent()?.join("Resources");
    (resources.ends_with("Contents/Resources") && resources.join("host").is_dir())
        .then_some(resources)
}

fn find_host() -> Result<Launch, Box<dyn std::error::Error>> {
    let arguments = match test_setting("NODE_IMPORT") {
        Some(module) => vec!["--import".to_string(), module],
        None => vec![],
    };
    if let Some(resources) = own_resources() {
        return Ok(Launch {
            node: resources.join("node"),
            script: resources.join("host/pdr-host.mjs"),
            arguments,
        });
    }
    #[cfg(debug_assertions)]
    return Ok(Launch {
        node: env!("MYCONTEXTS_NODE").into(),
        script: Path::new(env!("CARGO_MANIFEST_DIR")).join("../dist/host/pdr-host.mjs"),
        arguments,
    });
    #[cfg(not(debug_assertions))]
    Err("This application is not complete".into())
}

/// Nobody sees the messages of an application that was started from the Finder. From here on they go to a
/// file, as do those of the PDR process. It stays on this computer.
fn log_to_file(app: &AppHandle) -> Result<PathBuf, Box<dyn std::error::Error>> {
    let directory = app.path().app_log_dir()?;
    fs::create_dir_all(&directory)?;
    let path = directory.join("MyContexts.log");
    if fs::metadata(&path).is_ok_and(|log| log.len() > MAX_LOG) {
        fs::rename(&path, directory.join("MyContexts previous.log"))?;
    }
    let log = fs::OpenOptions::new()
        .create(true)
        .append(true)
        .mode(0o600)
        .open(&path)?;
    if unsafe { libc::dup2(log.as_raw_fd(), libc::STDERR_FILENO) } < 0 {
        return Err(std::io::Error::last_os_error().into());
    }
    eprintln!("--- MyContexts {}", app.package_info().version);
    Ok(path)
}

pub fn setup(app: &AppHandle) -> Result<(), Box<dyn std::error::Error>> {
    let directory = match own_test_setting("DIRECTORY")? {
        Some(directory) => PathBuf::from(directory),
        None => app.path().app_data_dir()?,
    };
    fs::DirBuilder::new()
        .recursive(true)
        .mode(0o700)
        .create(&directory)?;
    fs::set_permissions(&directory, fs::Permissions::from_mode(0o700))?;

    let Some(copy) = SingleCopy::claim(&directory)? else {
        std::process::exit(0);
    };
    let shown = app.clone();
    copy.listen(move || show(&shown))?;

    let launch = find_host()?;
    let log = match test_setting("DIRECTORY") {
        None if own_resources().is_some() => Some(log_to_file(app)?),
        _ => None,
    };
    let keychain = open_keychain()?;
    let identifier = &app.config().identifier;
    let vault = KeychainVault::for_service(keychain.clone(), identifier);
    let backup_vault = KeychainVault::for_service(keychain, &format!("{identifier}.backup"));
    let desktop = Arc::new(Desktop::new(directory, launch, copy, vault, backup_vault));
    app.manage(desktop.clone());
    let _ = APP.set(app.clone());
    decide_on_termination()?;
    thread::spawn(move || desktop.start());
    updates::start(app)?;

    let menu = Menu::default(app)?;
    if let (true, Some(MenuItemKind::Submenu(submenu))) =
        (updates::is_available(app), menu.items()?.first())
    {
        // Below "About".
        let item = MenuItem::with_id(app, "updates", "Check for Updates…", true, None::<&str>)?;
        submenu.insert(&item, 1)?;
    }
    for item in menu.items()? {
        if let MenuItemKind::Submenu(submenu) = item {
            if submenu.text()? == "File" {
                let new_window =
                    MenuItem::with_id(app, "new-window", "New Window", true, Some("CmdOrCtrl+N"))?;
                submenu.prepend(&new_window)?;
            }
            if log.is_some() && submenu.text()? == "Help" {
                submenu.append(&MenuItem::with_id(
                    app,
                    "log",
                    "Show Log",
                    true,
                    None::<&str>,
                )?)?;
            }
        }
    }
    app.set_menu(menu)?;
    app.on_menu_event(move |app, event| {
        if event.id() == "new-window" {
            open_window(app, "index.html");
        } else if event.id() == "updates" {
            let app = app.clone();
            thread::spawn(move || updates::check(&app, true));
        } else if let (true, Some(log)) = (event.id() == "log", &log) {
            if let Err(error) = Command::new("/usr/bin/open").arg("-R").arg(log).status() {
                eprintln!("Could not show the log: {error}");
            }
        }
    });
    open_window(app, "index.html");
    Ok(())
}

/// Opens a page of MyContexts in a new window.
pub fn open_window(app: &AppHandle, page: &str) {
    static COUNT: AtomicU64 = AtomicU64::new(0);
    let label = match COUNT.fetch_add(1, Ordering::Relaxed) {
        0 => "main".into(),
        number => format!("window-{number}"),
    };
    let opener = app.clone();
    let navigator = app.clone();
    let result = WebviewWindowBuilder::new(app, label, WebviewUrl::App(page.into()))
        .title(app.package_info().name.clone())
        .inner_size(1200.0, 800.0)
        .initialization_script(include_str!("../../dist/window/bridge.js"))
        // Tests must not leave anything in, or depend on, the window storage of this user.
        .incognito(test_setting("DIRECTORY").is_some())
        // Links to MyContexts open in a window of this application, other links in the browser.
        .on_new_window(move |url, _| {
            let app = opener.clone();
            thread::spawn(move || follow(&app, &url));
            NewWindowResponse::Deny
        })
        .on_navigation(move |url| {
            let own = is_own(url) || matches!(url.scheme(), "about" | "blob" | "data");
            if !own {
                follow(&navigator, url);
            }
            own
        })
        .on_download(|webview, event| {
            if let DownloadEvent::Requested { destination, .. } = event {
                let directory = test_setting("DOWNLOADS")
                    .map(PathBuf::from)
                    .or_else(|| webview.path().download_dir().ok());
                let name = destination.file_name().map(PathBuf::from);
                if let (Some(directory), Some(name)) = (directory, name) {
                    *destination = unused_path(&directory, &name);
                }
            }
            true
        })
        .build();
    if let Err(error) = result {
        eprintln!("Could not open a window: {error}");
    }
}

fn is_own(url: &Url) -> bool {
    url.scheme() == "tauri" && url.host_str() == Some("localhost")
}

fn follow(app: &AppHandle, url: &Url) {
    if is_own(url) {
        let query = url
            .query()
            .map_or(String::new(), |query| format!("?{query}"));
        let page = match url.path().trim_start_matches('/') {
            "" => "index.html",
            path => path,
        };
        open_window(app, &format!("{page}{query}"));
    } else if matches!(url.scheme(), "https" | "http" | "mailto") {
        if test_setting("DRIVER").is_some() {
            return eprintln!("Test: would open {url} in the browser");
        }
        if let Err(error) = Command::new("/usr/bin/open").arg(url.as_str()).status() {
            eprintln!("Could not open {url}: {error}");
        }
    }
}

fn unused_path(directory: &Path, name: &Path) -> PathBuf {
    let stem = name.file_stem().unwrap_or_default().to_string_lossy();
    let extension = name.extension().map_or(String::new(), |extension| {
        format!(".{}", extension.to_string_lossy())
    });
    (0..)
        .map(|number| match number {
            0 => directory.join(name),
            _ => directory.join(format!("{stem} ({number}){extension}")),
        })
        .find(|path| !path.exists())
        .expect("there is always an unused name")
}

pub fn window_closed(app: &AppHandle, label: &str) {
    if let Some(desktop) = app.try_state::<Arc<Desktop>>() {
        let desktop = desktop.inner().clone();
        let label = label.to_owned();
        thread::spawn(move || desktop.disconnect(&label));
    }
}

/// Lets a window send its last changes before it closes. Returns whether that is still going on.
pub fn closing(app: &AppHandle, label: &str) -> bool {
    let Some(desktop) = app.try_state::<Arc<Desktop>>() else {
        return false;
    };
    let (desktop, app, label) = (desktop.inner().clone(), app.clone(), label.to_owned());
    thread::spawn(move || {
        desktop.finish(Some(&label));
        if let Some(window) = app.get_webview_window(&label) {
            if let Err(error) = window.destroy() {
                eprintln!("Could not close a window: {error}");
            }
        }
    });
    true
}

/// Saves everything and then ends the application. Returns whether that is still going on.
pub fn quit(app: &AppHandle) -> bool {
    let Some(desktop) = app.try_state::<Arc<Desktop>>() else {
        return false;
    };
    if desktop.may_exit.load(Ordering::SeqCst) {
        return false;
    }
    if QUITTING.swap(true, Ordering::SeqCst) {
        return true;
    }
    let (desktop, app) = (desktop.inner().clone(), app.clone());
    thread::spawn(move || {
        desktop.finish(None);
        desktop.copy.stop_listening();
        desktop.stop();
        desktop.may_exit.store(true, Ordering::SeqCst);
        if desktop.system_waits.load(Ordering::SeqCst) {
            let _ = app.run_on_main_thread(|| {
                if let Some(thread) = MainThreadMarker::new() {
                    NSApplication::sharedApplication(thread)
                        .replyToApplicationShouldTerminate(true);
                }
            });
        } else {
            app.exit(0);
        }
    });
    true
}

/// The last moment; there is only something to do if macOS ended the application without asking.
pub fn exiting(app: &AppHandle) {
    if let Some(desktop) = app.try_state::<Arc<Desktop>>() {
        if !desktop.may_exit.swap(true, Ordering::SeqCst) {
            desktop.stop();
        }
    }
}

/// Quitting from the menu or the Dock, and logging out, do not go through Tauri. This adds the method
/// with which macOS asks an application whether it can end.
fn decide_on_termination() -> Result<(), String> {
    type Method =
        extern "C-unwind" fn(&AnyObject, Sel, *mut AnyObject) -> NSApplicationTerminateReply;
    extern "C-unwind" fn should_terminate(
        _delegate: &AnyObject,
        _method: Sel,
        _application: *mut AnyObject,
    ) -> NSApplicationTerminateReply {
        let Some(app) = APP.get() else {
            return NSApplicationTerminateReply::TerminateNow;
        };
        if let Some(desktop) = app.try_state::<Arc<Desktop>>() {
            desktop.system_waits.store(true, Ordering::SeqCst);
        }
        if quit(app) {
            NSApplicationTerminateReply::TerminateLater
        } else {
            NSApplicationTerminateReply::TerminateNow
        }
    }
    let thread = MainThreadMarker::new().ok_or("Not on the main thread")?;
    let delegate = NSApplication::sharedApplication(thread)
        .delegate()
        .ok_or("The application has no delegate")?;
    let added = unsafe {
        let class: *const AnyClass = msg_send![&*delegate, class];
        class_addMethod(
            class.cast_mut(),
            sel!(applicationShouldTerminate:),
            std::mem::transmute::<Method, Imp>(should_terminate),
            c"Q@:@".as_ptr(),
        )
    };
    if added.as_bool() {
        Ok(())
    } else {
        Err("Quitting cannot be controlled".into())
    }
}

/// Brings the running application to the front.
fn show(app: &AppHandle) {
    let windows = app.webview_windows();
    let window = windows
        .values()
        .find(|window| window.is_focused().unwrap_or(false))
        .or_else(|| windows.get("main"))
        .or_else(|| windows.values().next());
    if let Some(window) = window {
        let shown = window
            .unminimize()
            .and_then(|_| window.show())
            .and_then(|_| window.set_focus());
        if let Err(error) = shown {
            eprintln!("Could not show a window: {error}");
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn downloads_do_not_replace_existing_files() {
        let directory = tempfile::tempdir().unwrap();
        let name = Path::new("report.pdf");
        let first = directory.path().join("report.pdf");
        assert_eq!(unused_path(directory.path(), name), first);
        fs::write(first, "").unwrap();
        assert_eq!(
            unused_path(directory.path(), name),
            directory.path().join("report (1).pdf")
        );
    }

    #[test]
    fn a_pdr_that_keeps_failing_is_not_started_again() {
        let start = Instant::now();
        let at = |seconds| start + Duration::from_secs(seconds);
        let mut failures = VecDeque::new();
        let restarts = [0, 10, 20, 30, 40].map(|time| may_restart(&mut failures, at(time)));
        assert_eq!(restarts, [true, true, true, false, false]);
        assert!(may_restart(&mut failures, at(341)));
    }

    #[test]
    fn only_bundled_pages_are_own_pages() {
        for (url, own) in [
            ("tauri://localhost/index.html?opencontext=x", true),
            ("https://localhost/", false),
            ("https://mycontexts.com/", false),
            ("file:///etc/passwd", false),
        ] {
            assert_eq!(is_own(&Url::parse(url).unwrap()), own, "{url}");
        }
    }
}
