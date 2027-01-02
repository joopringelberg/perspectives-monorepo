//! Looks for new versions of the application and installs them when the user agrees. The updater of Tauri
//! downloads a version, checks that it was signed by us and puts it in the place of this one in one step.

use crate::{
    desktop::{open_keychain, test_setting, Desktop},
    dialog::{ask, local, Question},
    keychain_vault::KeychainVault,
};
use semver::Version;
use serde::{Deserialize, Serialize};
use serde_json::{value::RawValue, Value};
use std::{
    collections::BTreeMap,
    ffi::CString,
    io::Write,
    os::unix::{ffi::OsStrExt, process::CommandExt},
    path::{Path, PathBuf},
    process::{Command, Stdio},
    sync::{Arc, Mutex},
    thread,
    time::{Duration, Instant, SystemTime},
};
use tauri::{async_runtime::block_on, AppHandle, Manager, Url};
use tauri_plugin_updater::{Error, Update, UpdaterExt};

const EVERY: Duration = Duration::from_secs(24 * 60 * 60);
const PAUSE: Duration = Duration::from_secs(600);
/// For the description of the newest version.
const ANSWER_LIMIT: Duration = Duration::from_secs(30);
/// Without anything arriving.
const SILENCE_LIMIT: Duration = Duration::from_secs(60);
const KEYS_LIMIT: Duration = Duration::from_secs(20);
const MAX_NEWS: usize = 2000;
/// With this parameter the program only stores the keys that it gets from the previous version.
pub const TAKE_KEYS: &str = "--take-keys";

/// Only an application that was made with our public key can be updated.
pub fn start(app: &AppHandle) -> Result<(), Box<dyn std::error::Error>> {
    // Other tests do not contact our server.
    let silent = test_setting("DRIVER").is_some() && test_setting("UPDATES").is_none();
    if !is_available(app) || silent {
        return Ok(());
    }
    app.plugin(tauri_plugin_updater::Builder::new().build())?;
    let app = app.clone();
    let every = test_setting("UPDATE_EVERY")
        .and_then(|every| every.parse().ok())
        .map_or(EVERY, Duration::from_millis);
    thread::spawn(move || {
        let _ = app.state::<Arc<Desktop>>().wait_until_ready();
        loop {
            check(&app, false);
            // A computer that sleeps does not count that time, so this compares the clock.
            let checked = SystemTime::now();
            while checked.elapsed().is_ok_and(|elapsed| elapsed < every) {
                thread::sleep(every.min(PAUSE));
            }
        }
    });
    Ok(())
}

pub fn is_available(app: &AppHandle) -> bool {
    app.config().plugins.0.contains_key("updater")
}

/// asked: the user wants to know, also when there is nothing new.
pub fn check(app: &AppHandle, asked: bool) {
    static CHECKING: Mutex<()> = Mutex::new(());
    let Ok(_checking) = CHECKING.try_lock() else {
        return;
    };
    match find(app) {
        Ok(Some(update)) => offer(app, &update),
        Ok(None) if asked => tell(
            local("You have the newest version", "U hebt de nieuwste versie"),
            format!("MyContexts {}", app.package_info().version),
        ),
        Ok(None) => {}
        Err(error) => {
            eprintln!("Could not look for a new version: {error}");
            if asked {
                tell(
                    local(
                        "MyContexts cannot see whether there is a new version",
                        "MyContexts kan niet zien of er een nieuwe versie is",
                    ),
                    explain(&error),
                );
            }
        }
    }
}

fn find(app: &AppHandle) -> Result<Option<Update>, Error> {
    let mut updater = app
        .updater_builder()
        .timeout(ANSWER_LIMIT)
        .configure_client(|client| client.read_timeout(SILENCE_LIMIT));
    if let Some(address) = test_setting("UPDATES") {
        updater = updater.endpoints(vec![Url::parse(&address).expect("the test gives a URL")])?;
    }
    block_on(updater.build()?.check())
}

fn offer(app: &AppHandle, update: &Update) {
    let agreed = ask(&Question {
        title: local(
            "There is a new version of MyContexts",
            "Er is een nieuwe versie van MyContexts",
        ),
        text: format!(
            "{}\n\n{}",
            news(&update.raw_json, &update.current_version, &update.version),
            local(
                "MyContexts downloads it while you go on working. Then it saves your work, closes and opens again by itself.",
                "MyContexts haalt haar op terwijl u doorwerkt. Daarna bewaart het uw werk, sluit het en opent het vanzelf weer.",
            )
        ),
        buttons: vec![
            local("Install", "Installeren"),
            local("Not Now", "Niet nu"),
        ],
        serious: false,
    });
    if !agreed {
        return;
    }
    eprintln!("Installing version {}", update.version);
    let result = install(app, update);
    set_titles(app, None);
    if let Err(reason) = result {
        eprintln!("The new version has not been installed: {reason}");
        tell(
            local(
                "The new version has not been installed",
                "De nieuwe versie is niet geïnstalleerd",
            ),
            format!(
                "{}\n\n{reason}",
                local(
                    "You can go on with this version.",
                    "U kunt doorgaan met deze versie."
                )
            ),
        );
    }
}

fn tell(title: &'static str, text: String) {
    ask(&Question {
        title,
        text,
        buttons: vec![local("OK", "OK")],
        serious: false,
    });
}

/// What has changed in all versions that the user does not have yet, the newest first.
fn news(description: &Value, current: &str, newest: &str) -> String {
    let current = Version::parse(current).ok();
    let mut versions: Vec<(Version, String)> = description["news"]
        .as_object()
        .into_iter()
        .flatten()
        .filter_map(|(version, texts)| {
            let text = texts[local("en", "nl")].as_str()?;
            Some((Version::parse(version).ok()?, text.to_owned()))
        })
        .filter(|(version, _)| Some(version) > current.as_ref())
        .collect();
    versions.sort_by(|one, other| other.cmp(one));
    if versions.is_empty() {
        return format!("MyContexts {newest}");
    }
    let texts: Vec<_> = versions
        .into_iter()
        .map(|(version, text)| format!("MyContexts {version}\n{text}"))
        .collect();
    // The server is not trusted to keep it short.
    texts.join("\n\n").chars().take(MAX_NEWS).collect()
}

fn explain(error: &Error) -> String {
    match error {
        Error::Minisign(_)
        | Error::Base64(_)
        | Error::SignatureUtf8(_)
        | Error::MissingSignedVersion
        | Error::SignedVersionMismatch { .. } => local(
            "What is on the server is damaged, or was not made by the makers of MyContexts.",
            "Wat op de server staat is beschadigd, of niet gemaakt door de makers van MyContexts.",
        )
        .into(),
        Error::Reqwest(_) | Error::Network(_) | Error::ReleaseNotFound => local(
            "The server does not answer as expected. Are you connected to the internet?",
            "De server antwoordt niet zoals verwacht. Hebt u verbinding met internet?",
        )
        .into(),
        other => other.to_string(),
    }
}

fn install(app: &AppHandle, update: &Update) -> Result<(), String> {
    let application = application_path()?;
    require_possible_place(&application)?;
    require_system(&update.raw_json)?;
    let mut received = 0;
    let mut shown = None;
    let bytes = block_on(update.download(
        |size, total| {
            received += size as u64;
            let part = total.map(|total| received * 100 / total.max(1));
            if part != shown {
                shown = part;
                set_titles(app, part);
            }
        },
        || {},
    ))
    .map_err(|error| {
        eprintln!("Could not get the new version: {error}");
        explain(&error)
    })?;
    test_crash("downloaded");
    app.state::<Arc<Desktop>>().replace_application(
        || {
            update.install(&bytes).map_err(|error| error.to_string())?;
            // Also after a power failure the new version has to be complete.
            unsafe { libc::sync() };
            test_crash("installed");
            Ok(())
        },
        |keys| hand_over(&application, keys),
        || open_again(&application),
    )
}

/// Ends the application as a crash at this moment would. Only for tests.
pub fn test_crash(moment: &str) {
    if test_setting("UPDATE_CRASH").as_deref() == Some(moment) {
        unsafe { libc::kill(libc::getpid(), libc::SIGKILL) };
    }
}

fn set_titles(app: &AppHandle, part: Option<u64>) {
    let name = &app.package_info().name;
    let title = match part {
        Some(part) => format!(
            "{name} – {} ({part}%)",
            local("getting the new version", "haalt de nieuwe versie op")
        ),
        None => name.clone(),
    };
    for window in app.webview_windows().values() {
        let _ = window.set_title(&title);
    }
}

fn application_path() -> Result<PathBuf, String> {
    let program = std::env::current_exe().map_err(|error| error.to_string())?;
    program
        .ancestors()
        .find(|path| path.extension().is_some_and(|extension| extension == "app"))
        .map(PathBuf::from)
        .ok_or_else(|| "This is not a complete application".into())
}

/// An application that is opened from the disk image, or that macOS runs from a hidden copy because it was
/// not moved after it had been downloaded, cannot be replaced.
fn require_possible_place(application: &Path) -> Result<(), String> {
    let directory = application.parent().unwrap_or(application);
    let path = CString::new(directory.as_os_str().as_bytes()).map_err(|error| error.to_string())?;
    let writable = unsafe { libc::access(path.as_ptr(), libc::W_OK) } == 0;
    if !writable && std::io::Error::last_os_error().raw_os_error() == Some(libc::EROFS) {
        return Err(local(
            "Quit MyContexts, drag it to the folder Applications and open it there. Then it can be replaced.",
            "Stop MyContexts, sleep het naar de map Programma's en open het daar. Dan kan het worden vervangen.",
        )
        .into());
    }
    Ok(())
}

/// Otherwise the user would be left with an application that macOS refuses to open.
fn require_system(description: &Value) -> Result<(), String> {
    let Some(required) = description["macOS"].as_str() else {
        return Ok(());
    };
    let output = Command::new("/usr/bin/sw_vers")
        .arg("-productVersion")
        .output()
        .map_err(|error| error.to_string())?;
    let present = String::from_utf8_lossy(&output.stdout);
    if numbers(present.trim()) >= numbers(required) {
        return Ok(());
    }
    Err(format!(
        "{} {required}.",
        local(
            "The new version needs a newer version of macOS:",
            "De nieuwe versie heeft een nieuwere versie van macOS nodig:"
        )
    ))
}

fn numbers(version: &str) -> Vec<u32> {
    version
        .split('.')
        .map_while(|part| part.parse().ok())
        .collect()
}

/// The keys by the service under which the keychain has them, with the account.
#[derive(Default, Serialize, Deserialize)]
pub struct Keys(pub BTreeMap<String, (String, Box<RawValue>)>);

/// Without an Apple Developer account each version is another program to the keychain, and the user would have
/// to give his password before it can read the keys. It can always read what it has stored itself.
fn hand_over(application: &Path, keys: &Keys) -> Result<(), String> {
    let name = std::env::current_exe()
        .ok()
        .and_then(|program| program.file_name().map(PathBuf::from))
        .ok_or("The program has no name")?;
    let mut child = Command::new(application.join("Contents/MacOS").join(name))
        .arg(TAKE_KEYS)
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .spawn()
        .map_err(|error| error.to_string())?;
    let text = serde_json::to_vec(keys).map_err(|error| error.to_string())?;
    let written = child
        .stdin
        .take()
        .ok_or("No input")?
        .write_all(&text)
        .map_err(|error| error.to_string());
    let start = Instant::now();
    loop {
        match child.try_wait() {
            Ok(Some(status)) if status.success() => return written,
            Ok(None) if start.elapsed() < KEYS_LIMIT => thread::sleep(Duration::from_millis(20)),
            result => {
                let _ = child.kill();
                let _ = child.wait();
                return Err(format!("The new version did not store them: {result:?}"));
            }
        }
    }
}

/// What the new version does with TAKE_KEYS. It uses them when it starts; see KeychainVault::adopt.
pub fn take_keys() -> Result<(), Box<dyn std::error::Error>> {
    let Keys(keys) = serde_json::from_reader(std::io::stdin().lock())?;
    let keychain = open_keychain()?;
    for (service, (account, value)) in keys {
        KeychainVault::for_service(keychain.clone(), &service)
            .hand_over(&account, value.get().as_bytes())?;
    }
    Ok(())
}

/// Opens the new version, which waits until this one has ended.
fn open_again(application: &Path) -> Result<(), String> {
    if test_setting("DRIVER").is_some() && test_setting("REOPEN").is_none() {
        // The test goes on with the same process.
        let program = std::env::current_exe().map_err(|error| error.to_string())?;
        let parameters = std::env::args_os().skip(1);
        return Err(Command::new(program).args(parameters).exec().to_string());
    }
    let mut open = Command::new("/usr/bin/open");
    open.arg("-n").arg(application);
    if test_setting("REOPEN").is_some() {
        // The new version gets the other settings as well, but no test operates it.
        open.env_remove("MYCONTEXTS_TEST_DRIVER").args([
            "--args",
            "-ApplePersistenceIgnoreState",
            "YES",
        ]);
    }
    let status = open.status().map_err(|error| error.to_string())?;
    status
        .success()
        .then_some(())
        .ok_or_else(|| status.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn the_news_is_about_versions_that_the_user_does_not_have() {
        let text = |text: &str| json!({ "en": text, "nl": text });
        let description = json!({ "news": {
            "0.1.9": text("nine"), "0.1.10": text("ten"), "0.1.8": text("eight"), "wrong": text("wrong"),
        } });
        assert_eq!(
            news(&description, "0.1.8", "0.1.10"),
            "MyContexts 0.1.10\nten\n\nMyContexts 0.1.9\nnine"
        );
        assert_eq!(news(&json!({}), "0.1.8", "0.1.10"), "MyContexts 0.1.10");
        let long = json!({ "news": { "0.1.9": text(&"é".repeat(10_000)) } });
        assert_eq!(news(&long, "0.1.8", "0.1.9").chars().count(), MAX_NEWS);
    }

    #[test]
    fn a_version_for_a_newer_system_is_refused() {
        assert!(require_system(&json!({})).is_ok());
        assert!(require_system(&json!({ "macOS": "13.5" })).is_ok());
        assert!(require_system(&json!({ "macOS": "999" })).is_err());
        assert!(numbers("13.10.1") > numbers("13.9"));
    }
}
