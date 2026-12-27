use std::{
    collections::HashSet,
    env,
    io::{BufRead, BufReader, Write},
    path::Path,
    process::{Child, ChildStdin},
    sync::{mpsc, Mutex},
    thread,
    time::Duration,
};
use tauri::{Emitter, Manager, State, WebviewWindow};

pub struct SidecarProbe {
    input: Mutex<ProbeInput<ChildStdin>>,
    child: Mutex<Child>,
}

struct ProbeInput<W> {
    stdin: W,
    clients: HashSet<String>,
    failed: bool,
}

impl<W: Write> ProbeInput<W> {
    fn send(&mut self, label: &str, mut command: serde_json::Value) -> Result<(), String> {
        if label != "sidecar-a" && label != "sidecar-b" {
            return Err("Window is not part of the sidecar diagnostic".into());
        }
        if self.failed {
            return Err("Sidecar IPC has failed".into());
        }
        let kind = command["type"].as_str().ok_or("Missing command type")?;
        match kind {
            "connect" if self.clients.contains(label) => {
                return Err("Window is already connected".into())
            }
            "request" if !self.clients.contains(label) => {
                return Err("Window is not connected".into())
            }
            "disconnect" if !self.clients.contains(label) => return Ok(()),
            "connect" | "request" | "disconnect" => {}
            _ => return Err("Invalid sidecar command".into()),
        }
        let kind = kind.to_owned();
        command["client"] = label.into();
        command["id"] = label.into();
        if let Err(error) = writeln!(self.stdin, "{command}").and_then(|_| self.stdin.flush()) {
            self.failed = true;
            return Err(format!("Sidecar IPC failed: {error}"));
        }
        match kind.as_str() {
            "connect" => {
                self.clients.insert(label.to_owned());
            }
            "disconnect" => {
                self.clients.remove(label);
            }
            _ => {}
        }
        Ok(())
    }
}

impl Drop for SidecarProbe {
    fn drop(&mut self) {
        if let Ok(child) = self.child.get_mut() {
            let _ = child.kill();
            let _ = child.wait();
        }
    }
}

fn diagnostic_path(name: &str) -> Result<String, String> {
    let built_in = match name {
        "MYCONTEXTS_SIDECAR_NODE" => option_env!("MYCONTEXTS_SIDECAR_NODE"),
        "MYCONTEXTS_SIDECAR_SCRIPT" => option_env!("MYCONTEXTS_SIDECAR_SCRIPT"),
        "MYCONTEXTS_SIDECAR_TEST_PROFILE" => option_env!("MYCONTEXTS_SIDECAR_TEST_PROFILE"),
        _ => None,
    };
    let value = env::var(name)
        .ok()
        .or_else(|| built_in.map(str::to_owned))
        .ok_or_else(|| format!("{name} must be set"))?;
    if !Path::new(&value).is_absolute() {
        return Err(format!("{name} must be absolute"));
    }
    Ok(value)
}

pub fn start(app: &tauri::AppHandle) -> Result<SidecarProbe, Box<dyn std::error::Error>> {
    let node = diagnostic_path("MYCONTEXTS_SIDECAR_NODE")?;
    let script = diagnostic_path("MYCONTEXTS_SIDECAR_SCRIPT")?;
    let profile = diagnostic_path("MYCONTEXTS_SIDECAR_TEST_PROFILE")?;
    let mut child = crate::restricted_sidecar::spawn(
        Path::new(&node),
        Path::new(&script),
        Path::new(&profile),
    )?;
    let stdin = child.stdin.take().ok_or("Missing sidecar stdin")?;
    let stdout = child.stdout.take().ok_or("Missing sidecar stdout")?;
    let (ready_tx, ready_rx) = mpsc::sync_channel(1);
    let handle = app.clone();
    thread::spawn(move || {
        for line in BufReader::new(stdout).lines() {
            let value: serde_json::Value = match line {
                Ok(line) => match serde_json::from_str(&line) {
                    Ok(value) => value,
                    Err(error) => {
                        eprintln!("Invalid sidecar message: {error}");
                        break;
                    }
                },
                Err(error) => {
                    eprintln!("Sidecar output failed: {error}");
                    break;
                }
            };
            if value["type"] == "ready" {
                let _ = ready_tx.try_send(());
            } else if value["type"] == "message" || value["type"] == "error" {
                let label = if value["type"] == "message" {
                    value["client"].as_str()
                } else {
                    value["id"].as_str()
                };
                if let Some(label) =
                    label.filter(|label| handle.get_webview_window(label).is_some())
                {
                    if let Err(error) = handle.emit_to(label, "sidecar-probe", value.clone()) {
                        eprintln!("Could not deliver sidecar message: {error}");
                    }
                }
            }
        }
        if let Err(error) = handle.emit("sidecar-probe-stopped", "Sidecar process stopped") {
            eprintln!("Could not report sidecar exit: {error}");
        }
    });
    if ready_rx.recv_timeout(Duration::from_secs(15)).is_err() {
        let _ = child.kill();
        let _ = child.wait();
        return Err("Sidecar did not become ready".into());
    }
    Ok(SidecarProbe {
        input: Mutex::new(ProbeInput {
            stdin,
            clients: HashSet::new(),
            failed: false,
        }),
        child: Mutex::new(child),
    })
}

fn send(
    state: &SidecarProbe,
    window: &WebviewWindow,
    command: serde_json::Value,
) -> Result<(), String> {
    state
        .input
        .lock()
        .map_err(|error| error.to_string())?
        .send(window.label(), command)
}

pub fn disconnect(state: &SidecarProbe, label: &str) -> Result<(), String> {
    state
        .input
        .lock()
        .map_err(|error| error.to_string())?
        .send(label, serde_json::json!({ "type": "disconnect" }))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn disconnect_is_ordered_with_requests_and_allows_reconnection() {
        let mut input = ProbeInput {
            stdin: Vec::new(),
            clients: HashSet::new(),
            failed: false,
        };
        assert!(input
            .send("sidecar-a", json!({ "type": "request" }))
            .is_err());
        input
            .send("sidecar-a", json!({ "type": "connect" }))
            .unwrap();
        assert!(input
            .send("sidecar-a", json!({ "type": "connect" }))
            .is_err());
        input
            .send("sidecar-a", json!({ "type": "request", "message": {} }))
            .unwrap();
        input
            .send("sidecar-a", json!({ "type": "disconnect" }))
            .unwrap();
        input
            .send("sidecar-a", json!({ "type": "disconnect" }))
            .unwrap();
        assert!(input
            .send("sidecar-a", json!({ "type": "request" }))
            .is_err());
        input
            .send("sidecar-a", json!({ "type": "connect" }))
            .unwrap();
        assert!(input.send("other", json!({ "type": "connect" })).is_err());
        let commands: Vec<serde_json::Value> = std::str::from_utf8(&input.stdin)
            .unwrap()
            .lines()
            .map(|line| serde_json::from_str(line).unwrap())
            .collect();
        assert_eq!(
            commands
                .iter()
                .map(|c| c["type"].as_str().unwrap())
                .collect::<Vec<_>>(),
            ["connect", "request", "disconnect", "connect"]
        );
        assert!(commands.iter().all(|c| c["client"] == "sidecar-a"));
    }

    #[test]
    fn failed_writer_is_not_reused() {
        struct Broken;
        impl Write for Broken {
            fn write(&mut self, _: &[u8]) -> std::io::Result<usize> {
                Err(std::io::Error::new(
                    std::io::ErrorKind::BrokenPipe,
                    "closed",
                ))
            }
            fn flush(&mut self) -> std::io::Result<()> {
                Ok(())
            }
        }
        let mut input = ProbeInput {
            stdin: Broken,
            clients: HashSet::new(),
            failed: false,
        };
        assert!(input
            .send("sidecar-a", json!({ "type": "connect" }))
            .unwrap_err()
            .contains("failed"));
        assert!(input
            .send("sidecar-a", json!({ "type": "connect" }))
            .unwrap_err()
            .contains("has failed"));
        assert!(input.clients.is_empty());
    }
}

#[tauri::command]
pub fn sidecar_probe_connect(
    window: WebviewWindow,
    state: State<'_, SidecarProbe>,
) -> Result<(), String> {
    send(&state, &window, serde_json::json!({ "type": "connect" }))
}

#[tauri::command]
pub fn sidecar_probe_request(
    window: WebviewWindow,
    state: State<'_, SidecarProbe>,
    message: serde_json::Value,
) -> Result<(), String> {
    send(
        &state,
        &window,
        serde_json::json!({ "type": "request", "message": message }),
    )
}
