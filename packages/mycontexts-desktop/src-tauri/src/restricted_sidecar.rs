use std::{io, path::Path, process::Child};

#[cfg(target_os = "macos")]
pub fn spawn(node: &Path, script: &Path, profile: &Path) -> io::Result<Child> {
    use std::process::{Command, Stdio};

    if !node.is_absolute() || !script.is_absolute() || !profile.is_absolute() {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "Sidecar paths must be absolute",
        ));
    }
    Command::new("/usr/bin/sandbox-exec")
        .args(["-p", "(version 1)(allow default)(deny network-outbound)"])
        .arg(node)
        .arg(script)
        .arg("--stdio")
        .env_clear()
        .env("MYCONTEXTS_SIDECAR_TEST_PROFILE", profile)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::inherit())
        .spawn()
}

#[cfg(not(target_os = "macos"))]
pub fn spawn(_node: &Path, _script: &Path, _profile: &Path) -> io::Result<Child> {
    Err(io::Error::new(
        io::ErrorKind::Unsupported,
        "Sidecar network isolation is unavailable",
    ))
}

#[cfg(all(test, target_os = "macos"))]
mod tests {
    use super::*;
    use std::{io::Read, net::TcpListener, process::Command};

    #[test]
    fn spawned_child_cannot_connect_and_does_not_inherit_environment() {
        let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        listener.set_nonblocking(true).unwrap();
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(
            dir.path().join("port"),
            listener.local_addr().unwrap().port().to_string(),
        )
        .unwrap();
        let node = Command::new("which").arg("node").output().unwrap();
        assert!(node.status.success());
        let node = std::str::from_utf8(&node.stdout).unwrap().trim();
        let script =
            Path::new(env!("CARGO_MANIFEST_DIR")).join("../diagnostics/sidecar/sandbox-probe.mjs");
        let mut child = spawn(Path::new(node), &script, dir.path()).unwrap();
        let mut output = String::new();
        child
            .stdout
            .take()
            .unwrap()
            .read_to_string(&mut output)
            .unwrap();
        assert!(child.wait().unwrap().success());
        assert_eq!(output.trim(), "blocked");
        assert_eq!(
            listener.accept().unwrap_err().kind(),
            io::ErrorKind::WouldBlock
        );
    }
}
