//! Lets the automated tests operate the windows. Only in debug builds started by a test.
//! Each line on standard input is a command; each line on standard output is its answer.

use crate::desktop::{status, test_setting};
use serde_json::{json, Value};
use std::io::{stdin, BufRead};
use tauri::{AppHandle, Manager};

fn answer(value: Value) {
    println!("{value}");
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
        (Some("quit"), _) => app.exit(0),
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
