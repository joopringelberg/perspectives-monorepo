//! Lets the automated tests operate the windows. Only in debug builds started by a test.
//! Each line on standard input is a command; each line on standard output is its answer.

use crate::{
    desktop::{status, test_setting},
    updates,
};
use serde_json::{json, Value};
use std::{
    io::{stdin, BufRead},
    path::PathBuf,
    sync::{mpsc, Mutex},
};
use tauri::{AppHandle, Manager};

fn answer(value: Value) {
    println!("{value}");
}

static CHOICE: Mutex<Option<mpsc::Sender<Value>>> = Mutex::new(None);

fn question(question: Value) -> Option<Value> {
    let (sender, receiver) = mpsc::channel();
    *CHOICE.lock().unwrap() = Some(sender);
    answer(json!({ "question": question }));
    receiver.recv().ok()
}

/// Lets the test answer a question to the user: the position of the chosen button.
pub fn ask(text: &str, buttons: &[&str]) -> usize {
    question(json!({ "text": text, "buttons": buttons }))
        .and_then(|choice| choice.as_u64())
        .map_or(1, |button| button as usize)
}

/// Lets the test choose a folder or file; null cancels.
pub fn choose_path(text: &str) -> Option<PathBuf> {
    question(json!({ "text": text }))?
        .as_str()
        .map(PathBuf::from)
}

pub fn start(app: &AppHandle) {
    if test_setting("DRIVER").is_none() {
        return;
    }
    let app = app.clone();
    std::thread::spawn(move || {
        for line in stdin().lock().lines().map_while(Result::ok) {
            let command: Value = serde_json::from_str(&line).expect("the test sends JSON");
            perform(&app, &command);
        }
        app.exit(0);
    });
}

fn perform(app: &AppHandle, command: &Value) {
    let id = &command["id"];
    let window = app.get_webview_window(command["window"].as_str().unwrap_or_default());
    match (command["type"].as_str(), window) {
        (Some("windows"), _) => {
            let labels: Vec<_> = app.webview_windows().into_keys().collect();
            answer(json!({ "id": id, "value": labels }));
        }
        (Some("status"), _) => match status(app) {
            Ok(status) => {
                answer(json!({ "id": id, "value": serde_json::from_str::<Value>(&status).ok() }))
            }
            Err(error) => answer(json!({ "id": id, "error": error })),
        },
        // As "Check for Updates" in the menu does.
        (Some("checkForUpdates"), _) => {
            let app = app.clone();
            std::thread::spawn(move || updates::check(&app, true));
            answer(json!({ "id": id }));
        }
        // As the Quit command in the menu does.
        (Some("quit"), _) => {
            // Not from within the event handling of Tauri, which would then wait for itself.
            use objc2::{class, msg_send, runtime::AnyObject, sel};
            unsafe {
                let application: *mut AnyObject =
                    msg_send![class!(NSApplication), sharedApplication];
                let none: *mut AnyObject = std::ptr::null_mut();
                let _: () = msg_send![
                    application,
                    performSelectorOnMainThread: sel!(terminate:),
                    withObject: none,
                    waitUntilDone: false
                ];
            }
        }
        (Some("choose"), _) => {
            let sender = CHOICE.lock().unwrap().take();
            let choice = command["choice"].clone();
            let sent = sender.is_some_and(|sender| sender.send(choice).is_ok());
            answer(json!({ "id": id, "value": sent }));
        }
        (Some("minimize"), Some(window)) => {
            let error = window.minimize().err().map(|error| error.to_string());
            answer(json!({ "id": id, "error": error }));
        }
        (Some("minimized"), Some(window)) => {
            answer(json!({ "id": id, "value": window.is_minimized().ok() }));
        }
        (Some("close"), Some(window)) => {
            let error = window.close().err().map(|error| error.to_string());
            answer(json!({ "id": id, "error": error }));
        }
        (Some("run"), Some(window)) => {
            let script = format!(
                "(async () => {{
                  const report = answer => window.__TAURI_INTERNALS__.invoke('test_report', {{ answer: {{ id: {id}, ...answer }} }});
                  try {{ await report({{ value: await ({})(...{}) }}); }} catch (error) {{ await report({{ error: String(error) }}); }}
                }})()",
                command["script"].as_str().unwrap_or_default(),
                command["parameters"],
            );
            if let Err(error) = window.eval(script) {
                answer(json!({ "id": id, "error": error.to_string() }));
            }
        }
        _ => answer(json!({ "id": id, "error": "Unknown command or window" })),
    }
}

#[tauri::command]
pub fn test_report(answer: Value) -> Result<(), String> {
    test_setting("DRIVER").ok_or("This is not a test")?;
    self::answer(answer);
    Ok(())
}
