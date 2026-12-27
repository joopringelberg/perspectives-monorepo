use std::{
    env,
    io::{self, Read, Write},
    path::{Path, PathBuf},
    process::{Child, ChildStdin, ChildStdout, Command, Stdio},
    sync::{
        atomic::{AtomicBool, Ordering},
        mpsc, Arc, Mutex,
    },
    thread,
    time::Duration,
};
use tauri::{
    ipc::{InvokeBody, Request, Response},
    Manager, Runtime, State, WebviewWindow,
};

const DIAGNOSTIC_ID: &str = "domains.perspectives.mycontexts.binary-sidecar-diagnostic";
const DIAGNOSTIC_WINDOW: &str = "binary-sidecar-probe";
const TIMEOUT: Duration = Duration::from_secs(10);

struct Job {
    bytes: Vec<u8>,
    reply: mpsc::SyncSender<Result<Vec<u8>, String>>,
}

struct Inner {
    sender: mpsc::Sender<Job>,
    child: Mutex<Child>,
    busy: AtomicBool,
    failed: AtomicBool,
    timeout: Duration,
}

impl Drop for Inner {
    fn drop(&mut self) {
        let child = match self.child.get_mut() {
            Ok(child) => child,
            Err(error) => {
                eprintln!("Binary diagnostic child lock failed: {error}");
                return;
            }
        };
        if let Err(error) = stop_child(child) {
            eprintln!("Could not stop binary diagnostic child: {error}");
        }
    }
}

fn stop_child(child: &mut Child) -> io::Result<()> {
    if child.try_wait()?.is_none() {
        if let Err(error) = child.kill() {
            if child.try_wait()?.is_some() {
                return Ok(());
            }
            return Err(error);
        }
        child.wait()?;
    }
    Ok(())
}

#[derive(Clone)]
pub struct BinarySidecar(Arc<Inner>);

struct BusyGuard<'a>(&'a AtomicBool);

impl Drop for BusyGuard<'_> {
    fn drop(&mut self) {
        self.0.store(false, Ordering::Release);
    }
}

fn configured_path(name: &str, built_in: Option<&str>) -> Result<PathBuf, String> {
    let path = env::var_os(name)
        .map(PathBuf::from)
        .or_else(|| built_in.map(PathBuf::from))
        .ok_or_else(|| format!("{name} must be set"))?;
    if !path.is_absolute() {
        return Err(format!("{name} must be absolute"));
    }
    Ok(path)
}

pub fn start() -> Result<BinarySidecar, String> {
    let node = configured_path(
        "MYCONTEXTS_BINARY_NODE",
        option_env!("MYCONTEXTS_BINARY_NODE"),
    )?;
    let script = configured_path(
        "MYCONTEXTS_BINARY_SCRIPT",
        option_env!("MYCONTEXTS_BINARY_SCRIPT"),
    )?;
    BinarySidecar::spawn(&node, &script, TIMEOUT)
}

impl BinarySidecar {
    fn spawn(node: &Path, script: &Path, timeout: Duration) -> Result<Self, String> {
        if !node.is_absolute() || !script.is_absolute() {
            return Err("Binary diagnostic paths must be absolute".into());
        }
        #[cfg(target_os = "macos")]
        let mut command = {
            let mut command = Command::new("/usr/bin/sandbox-exec");
            command.args(["-p", "(version 1)(allow default)(deny network-outbound)"]);
            command.arg(node);
            command
        };
        #[cfg(not(target_os = "macos"))]
        return Err("Binary diagnostic child isolation is unavailable".into());

        #[cfg(target_os = "macos")]
        {
            let mut child = command
                .arg(script)
                .env_clear()
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::inherit())
                .spawn()
                .map_err(|error| format!("Could not start binary diagnostic child: {error}"))?;
            let stdin = child
                .stdin
                .take()
                .ok_or("Missing binary diagnostic stdin")?;
            let stdout = child
                .stdout
                .take()
                .ok_or("Missing binary diagnostic stdout")?;
            let (sender, receiver) = mpsc::channel::<Job>();
            thread::spawn(move || worker(stdin, stdout, receiver));
            Ok(Self(Arc::new(Inner {
                sender,
                child: Mutex::new(child),
                busy: AtomicBool::new(false),
                failed: AtomicBool::new(false),
                timeout,
            })))
        }
    }

    fn exchange(&self, bytes: Vec<u8>) -> Result<Vec<u8>, String> {
        if bytes.len() > crate::binary_transfer::CHUNK_BYTES {
            return Err("Binary diagnostic chunk exceeds limit".into());
        }
        if self.0.failed.load(Ordering::Acquire) {
            return Err("Binary diagnostic child has failed".into());
        }
        if self
            .0
            .busy
            .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
            .is_err()
        {
            return Err("Binary diagnostic already has a request in flight".into());
        }
        let _busy = BusyGuard(&self.0.busy);
        if self.0.failed.load(Ordering::Acquire) {
            return Err("Binary diagnostic child has failed".into());
        }
        let (reply, response) = mpsc::sync_channel(1);
        let result = self
            .0
            .sender
            .send(Job { bytes, reply })
            .map_err(|_| "Binary diagnostic child is unavailable".to_string())
            .and_then(|_| {
                response
                    .recv_timeout(self.0.timeout)
                    .map_err(|error| format!("Binary diagnostic child did not respond: {error}"))
            })
            .and_then(|result| result);
        if let Err(original) = &result {
            self.0.failed.store(true, Ordering::Release);
            let mut child = self
                .0
                .child
                .lock()
                .map_err(|error| format!("Binary diagnostic child lock failed: {error}"))?;
            if let Err(error) = stop_child(&mut child) {
                return Err(format!(
                    "{original}; could not stop diagnostic child: {error}"
                ));
            }
        }
        result
    }
}

fn worker(mut stdin: ChildStdin, mut stdout: ChildStdout, receiver: mpsc::Receiver<Job>) {
    for Job { bytes, reply } in receiver {
        let result = exchange_frame(&mut stdin, &mut stdout, &bytes)
            .map_err(|error| format!("Binary diagnostic pipe failed: {error}"));
        let failed = result.is_err();
        if reply.send(result).is_err() || failed {
            break;
        }
    }
}

fn exchange_frame(
    stdin: &mut impl Write,
    stdout: &mut impl Read,
    bytes: &[u8],
) -> io::Result<Vec<u8>> {
    stdin.write_all(&(bytes.len() as u32).to_be_bytes())?;
    stdin.write_all(bytes)?;
    stdin.flush()?;
    let mut header = [0; 4];
    stdout.read_exact(&mut header)?;
    let size = u32::from_be_bytes(header) as usize;
    if size != bytes.len() {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "Unexpected binary diagnostic response length",
        ));
    }
    let mut result = vec![0; size];
    stdout.read_exact(&mut result)?;
    Ok(result)
}

#[tauri::command]
pub async fn binary_sidecar_echo<R: Runtime>(
    window: WebviewWindow<R>,
    state: State<'_, BinarySidecar>,
    request: Request<'_>,
) -> Result<Response, String> {
    if window.app_handle().config().identifier != DIAGNOSTIC_ID
        || window.label() != DIAGNOSTIC_WINDOW
    {
        return Err("Binary sidecar diagnostic is unavailable to this window".into());
    }
    let bytes = match request.body() {
        InvokeBody::Raw(bytes) if bytes.len() <= crate::binary_transfer::CHUNK_BYTES => {
            bytes.clone()
        }
        InvokeBody::Raw(_) => return Err("Binary diagnostic chunk exceeds limit".into()),
        InvokeBody::Json(_) => return Err("Binary diagnostic requires raw bytes".into()),
    };
    let sidecar = state.inner().clone();
    let bytes = tauri::async_runtime::spawn_blocking(move || sidecar.exchange(bytes))
        .await
        .map_err(|error| format!("Binary diagnostic task failed: {error}"))??;
    Ok(Response::new(bytes))
}

#[cfg(all(test, target_os = "macos"))]
mod tests {
    use super::*;
    use tauri::{
        ipc::{CallbackFn, InvokeResponseBody},
        test::{get_ipc_response, mock_builder, mock_context, noop_assets, INVOKE_KEY},
        webview::InvokeRequest,
        WebviewWindowBuilder,
    };

    fn node() -> PathBuf {
        let output = Command::new("which").arg("node").output().unwrap();
        assert!(output.status.success());
        PathBuf::from(std::str::from_utf8(&output.stdout).unwrap().trim())
    }

    fn fixture(timeout: Duration) -> BinarySidecar {
        let script = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../diagnostics/sidecar/binary-echo-server.mjs");
        BinarySidecar::spawn(&node(), &script, timeout).unwrap()
    }

    fn request(body: InvokeBody) -> InvokeRequest {
        InvokeRequest {
            cmd: "binary_sidecar_echo".into(),
            callback: CallbackFn(0),
            error: CallbackFn(1),
            url: "tauri://localhost".parse().unwrap(),
            body,
            headers: Default::default(),
            invoke_key: INVOKE_KEY.into(),
        }
    }

    #[test]
    fn mock_ipc_round_trips_frames_and_rejects_other_windows_and_inputs() {
        let mut context = mock_context(noop_assets());
        context.config_mut().identifier = DIAGNOSTIC_ID.into();
        let app = mock_builder()
            .invoke_handler(tauri::generate_handler![binary_sidecar_echo])
            .manage(fixture(TIMEOUT))
            .build(context)
            .unwrap();
        let allowed = WebviewWindowBuilder::new(&app, DIAGNOSTIC_WINDOW, Default::default())
            .build()
            .unwrap();
        let other = WebviewWindowBuilder::new(&app, "other", Default::default())
            .build()
            .unwrap();

        for bytes in [
            vec![],
            vec![0, 255, 128],
            vec![42; crate::binary_transfer::CHUNK_BYTES],
        ] {
            match get_ipc_response(&allowed, request(InvokeBody::Raw(bytes.clone()))).unwrap() {
                InvokeResponseBody::Raw(result) => assert_eq!(result, bytes),
                InvokeResponseBody::Json(_) => panic!("Expected a raw IPC response"),
            }
        }
        assert!(get_ipc_response(&other, request(InvokeBody::Raw(vec![1]))).is_err());
        assert!(
            get_ipc_response(&allowed, request(InvokeBody::Json(serde_json::json!({})))).is_err()
        );
        assert!(get_ipc_response(
            &allowed,
            request(InvokeBody::Raw(vec![
                0;
                crate::binary_transfer::CHUNK_BYTES + 1
            ]))
        )
        .is_err());
        assert!(get_ipc_response(&allowed, request(InvokeBody::Raw(vec![7]))).is_ok());
    }

    #[test]
    fn failed_child_is_not_reused() {
        let sidecar = fixture(TIMEOUT);
        {
            let mut child = sidecar.0.child.lock().unwrap();
            child.kill().unwrap();
            child.wait().unwrap();
        }
        assert!(sidecar.exchange(vec![1]).is_err());
        assert_eq!(
            sidecar.exchange(vec![1]).unwrap_err(),
            "Binary diagnostic child has failed"
        );
    }

    #[test]
    fn mock_ipc_rejects_the_wrong_app_identifier() {
        let app = mock_builder()
            .invoke_handler(tauri::generate_handler![binary_sidecar_echo])
            .manage(fixture(TIMEOUT))
            .build(mock_context(noop_assets()))
            .unwrap();
        let window = WebviewWindowBuilder::new(&app, DIAGNOSTIC_WINDOW, Default::default())
            .build()
            .unwrap();
        assert!(get_ipc_response(&window, request(InvokeBody::Raw(vec![1]))).is_err());
    }

    #[test]
    fn streams_large_synthetic_payload_in_sequential_frames() {
        const SIZE: usize = 32 * 1024 * 1024 + 17;
        let sidecar = fixture(TIMEOUT);
        for offset in (0..SIZE).step_by(crate::binary_transfer::CHUNK_BYTES) {
            let len = (SIZE - offset).min(crate::binary_transfer::CHUNK_BYTES);
            let bytes: Vec<u8> = (0..len).map(|i| ((offset + i) % 251) as u8).collect();
            assert_eq!(sidecar.exchange(bytes.clone()).unwrap(), bytes);
        }
    }

    #[test]
    fn timeout_kills_child_and_rejects_concurrent_requests() {
        let directory = tempfile::tempdir().unwrap();
        let script = directory.path().join("stall.mjs");
        std::fs::write(&script, "setInterval(() => {}, 1000);\n").unwrap();
        let sidecar = BinarySidecar::spawn(&node(), &script, Duration::from_millis(500)).unwrap();
        let first = sidecar.clone();
        let running = thread::spawn(move || first.exchange(vec![1]));
        let deadline = std::time::Instant::now() + Duration::from_secs(2);
        while !sidecar.0.busy.load(Ordering::Acquire) {
            assert!(std::time::Instant::now() < deadline);
            thread::yield_now();
        }
        assert_eq!(
            sidecar.exchange(vec![2]).unwrap_err(),
            "Binary diagnostic already has a request in flight"
        );
        assert!(running
            .join()
            .unwrap()
            .unwrap_err()
            .contains("did not respond"));
        assert!(sidecar
            .exchange(vec![3])
            .unwrap_err()
            .contains("has failed"));
    }

    #[test]
    fn rejects_incorrect_response_length() {
        let mut sent = Vec::new();
        assert!(exchange_frame(&mut sent, &mut &[0, 0, 0, 2][..], &[5]).is_err());
    }
}
