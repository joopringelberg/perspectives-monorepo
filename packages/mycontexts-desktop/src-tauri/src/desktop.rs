//! The desktop application: starts the PDR host and connects its windows to it.

use crate::{
    frames::{read_frame, Assembler, Frame},
    keychain_vault::KeychainVault,
};
use security_framework::os::macos::keychain::SecKeychain;
use serde_json::value::RawValue;
use std::{
    collections::HashMap,
    fs,
    io::Write,
    os::unix::fs::{DirBuilderExt, PermissionsExt},
    path::{Path, PathBuf},
    process::{Child, ChildStdin, Command, Stdio},
    sync::{
        atomic::{AtomicU64, Ordering},
        mpsc, Arc, Condvar, Mutex,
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

pub const IDENTIFIER: &str = "domains.perspectives.mycontexts.desktop-development";
const INSTALLATION: &str = "installation.mycontexts";
/// Its presence means that an installation was completed here, so that a missing file is an error.
const INSTALLED: &str = "installed";
const PIECE: usize = 1024 * 1024;
const STOP_LIMIT: Duration = Duration::from_secs(30);
const STOPPED: &str = "MyContexts has stopped working";

type Answer = Result<Box<RawValue>, String>;

struct Window {
    client: String,
    channel: Channel<InvokeResponseBody>,
    assembler: Assembler,
}

enum Phase {
    Starting,
    Ready,
    Failed(String),
}

pub struct Desktop {
    directory: PathBuf,
    keychain: Mutex<KeychainVault>,
    phase: Mutex<Phase>,
    phase_changed: Condvar,
    child: Mutex<Option<Child>>,
    // Never locked while holding another lock, because writing can take as long as the PDR is busy.
    input: Mutex<Option<ChildStdin>>,
    windows: Mutex<HashMap<String, Window>>,
    // Questions of this application. Their ids are texts; those of windows are numbers.
    waiting: Mutex<HashMap<String, mpsc::Sender<Answer>>>,
    next: AtomicU64,
}

impl Desktop {
    fn new(directory: PathBuf, keychain: KeychainVault) -> Self {
        Self {
            directory,
            keychain: Mutex::new(keychain),
            phase: Mutex::new(Phase::Starting),
            phase_changed: Condvar::new(),
            child: Mutex::new(None),
            input: Mutex::new(None),
            windows: Mutex::new(HashMap::new()),
            waiting: Mutex::new(HashMap::new()),
            next: AtomicU64::new(1),
        }
    }

    fn set_phase(&self, phase: Phase) {
        *self.phase.lock().unwrap() = phase;
        self.phase_changed.notify_all();
    }

    fn wait_until_ready(&self) -> Result<(), String> {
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
        let id = self.next.fetch_add(1, Ordering::Relaxed).to_string();
        let (sender, receiver) = mpsc::channel();
        self.waiting.lock().unwrap().insert(id.clone(), sender);
        if let Err(error) = self.write(frame.with("id", &id)) {
            self.waiting.lock().unwrap().remove(&id);
            return Err(error);
        }
        receiver.recv().unwrap_or_else(|_| Err(STOPPED.into()))
    }

    fn start(
        self: &Arc<Self>,
        node: &Path,
        script: &Path,
        arguments: &[String],
    ) -> Result<(), String> {
        let mut child = Command::new(node)
            .arg("--no-warnings")
            .args(arguments)
            .arg(script)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .map_err(|error| format!("The PDR could not be started: {error}"))?;
        let mut output = child.stdout.take().ok_or("Missing output of the PDR")?;
        *self.input.lock().unwrap() = child.stdin.take();
        *self.child.lock().unwrap() = Some(child);
        let desktop = self.clone();
        thread::spawn(move || {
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
        });
        self.open()
    }

    fn open(&self) -> Result<(), String> {
        let mode = if self.directory.join(INSTALLED).exists() {
            "open"
        } else {
            "start"
        };
        let answer = self.request(
            Frame::new("open")
                .with("path", &self.directory.join(INSTALLATION))
                .with("mode", &mode),
        )?;
        let opened: serde_json::Value =
            serde_json::from_str(answer.get()).map_err(|error| error.to_string())?;
        if opened["state"] == "complete" {
            let account = opened["account"]
                .as_str()
                .ok_or("The installation does not name its account")?;
            let keys = self
                .stored_identity(account)?
                .ok_or("The keys of this installation are not in the keychain of this Mac")?;
            self.set_identity(account, &keys)?;
        }
        Ok(())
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
        match self.keychain.lock().unwrap().read(account) {
            Ok(keys) => serde_json::from_slice(keys.as_ref())
                .map(Some)
                .map_err(|_| "The keys in the keychain are damaged".into()),
            Err(error) if KeychainVault::is_missing(&error) => Ok(None),
            Err(error) => Err(error.to_string()),
        }
    }

    fn store_identity(&self, account: &str, keys: &RawValue) -> Result<(), String> {
        self.set_identity(account, keys)?;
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

    fn handle(&self, frame: Frame) {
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

    fn ended(&self) {
        *self.input.lock().unwrap() = None;
        self.waiting.lock().unwrap().clear();
        let mut phase = self.phase.lock().unwrap();
        if matches!(*phase, Phase::Ready) {
            *phase = Phase::Failed(STOPPED.into());
        }
        drop(phase);
        let channels: Vec<_> = self
            .windows
            .lock()
            .unwrap()
            .values()
            .map(|window| window.channel.clone())
            .collect();
        for channel in channels {
            send_in_pieces(&channel, &Frame::new("stopped"));
        }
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
            let command = Frame::new("disconnect").with("client", &window.client);
            if let Err(error) = self.write(command) {
                eprintln!("Could not disconnect a window: {error}");
            }
        }
    }

    fn receive(&self, label: &str, piece: &[u8]) -> Result<(), String> {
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
                _ => return Err("Windows cannot send this message".into()),
            }
        }
        Ok(())
    }

    /// Lets the PDR save its data and ends it.
    fn stop(&self) {
        let Some(mut child) = self.child.lock().unwrap().take() else {
            return;
        };
        if self.input.lock().unwrap().is_some() {
            if let Err(error) = self.write(Frame::new("stop")) {
                eprintln!("{error}");
            }
        }
        let start = Instant::now();
        while start.elapsed() < STOP_LIMIT {
            match child.try_wait() {
                Ok(Some(status)) if status.success() => return,
                Ok(Some(status)) => return eprintln!("The PDR did not stop cleanly: {status}"),
                Ok(None) => thread::sleep(Duration::from_millis(20)),
                Err(error) => {
                    eprintln!("Could not wait for the PDR: {error}");
                    break;
                }
            }
        }
        eprintln!("The PDR did not stop in time and is ended");
        let _ = child.kill();
        let _ = child.wait();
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

fn open_keychain() -> Result<SecKeychain, Box<dyn std::error::Error>> {
    use security_framework::os::macos::keychain::CreateOptions;
    const TEST_PASSWORD: &str = "synthetic-test-password";
    let Some(path) = test_setting("KEYCHAIN") else {
        return Ok(SecKeychain::default()?);
    };
    if !Path::new(&path).exists() {
        return Ok(CreateOptions::new().password(TEST_PASSWORD).create(&path)?);
    }
    let mut keychain = SecKeychain::open(&path)?;
    keychain.unlock(Some(TEST_PASSWORD))?;
    Ok(keychain)
}

pub fn setup(app: &AppHandle) -> Result<(), Box<dyn std::error::Error>> {
    let directory = match test_setting("DIRECTORY") {
        Some(directory) => PathBuf::from(directory),
        None => app.path().app_data_dir()?,
    };
    fs::DirBuilder::new()
        .recursive(true)
        .mode(0o700)
        .create(&directory)?;
    fs::set_permissions(&directory, fs::Permissions::from_mode(0o700))?;

    let vault = KeychainVault::for_service(open_keychain()?, IDENTIFIER);
    let desktop = Arc::new(Desktop::new(directory, vault));
    app.manage(desktop.clone());
    let arguments = match test_setting("NODE_IMPORT") {
        Some(module) => vec!["--import".to_string(), module],
        None => vec![],
    };
    thread::spawn(move || {
        let started = desktop.start(
            Path::new(env!("MYCONTEXTS_NODE")),
            &Path::new(env!("CARGO_MANIFEST_DIR")).join("../dist/host/pdr-host.mjs"),
            &arguments,
        );
        desktop.set_phase(match started {
            Ok(()) => Phase::Ready,
            Err(error) => Phase::Failed(error),
        });
    });

    let menu = Menu::default(app)?;
    for item in menu.items()? {
        if let MenuItemKind::Submenu(submenu) = item {
            if submenu.text()? == "File" {
                let new_window =
                    MenuItem::with_id(app, "new-window", "New Window", true, Some("CmdOrCtrl+N"))?;
                submenu.prepend(&new_window)?;
            }
        }
    }
    app.set_menu(menu)?;
    app.on_menu_event(|app, event| {
        if event.id() == "new-window" {
            open_window(app, "index.html");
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
        .title("MyContexts Development")
        .inner_size(1200.0, 800.0)
        .initialization_script(include_str!("../../dist/window/bridge.js"))
        // Tests must not leave anything in, or depend on, the window storage of this user.
        .incognito(test_setting("DRIVER").is_some())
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

pub fn exiting(app: &AppHandle) {
    if let Some(desktop) = app.try_state::<Arc<Desktop>>() {
        desktop.stop();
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
