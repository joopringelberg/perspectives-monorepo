use crate::keychain_vault::{KeychainVault, VaultError};
use base64::{engine::general_purpose::STANDARD, Engine};
use serde_json::{json, Value};
use std::io::{self, Read, Write};

const MAX_FRAME: usize = 100_000;

fn read_frame(reader: &mut impl Read) -> io::Result<Option<Vec<u8>>> {
    let mut length = [0; 4];
    if reader.read(&mut length[..1])? == 0 {
        return Ok(None);
    }
    reader.read_exact(&mut length[1..])?;
    let length = u32::from_be_bytes(length) as usize;
    if length == 0 || length > MAX_FRAME {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "Invalid vault frame length",
        ));
    }
    let mut data = vec![0; length];
    reader.read_exact(&mut data)?;
    Ok(Some(data))
}

fn write_frame(writer: &mut impl Write, value: &Value) -> io::Result<()> {
    let data = serde_json::to_vec(value)?;
    if data.len() > MAX_FRAME {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "Invalid vault response length",
        ));
    }
    writer.write_all(&(data.len() as u32).to_be_bytes())?;
    writer.write_all(&data)?;
    writer.flush()
}

fn failure(error: VaultError) -> Value {
    match error {
        VaultError::Keychain(error) => {
            json!({ "ok": false, "error": "Keychain operation failed", "code": error.code() })
        }
        VaultError::InvalidAccount => json!({ "ok": false, "error": "Invalid identity account" }),
        VaultError::InvalidBundle => {
            json!({ "ok": false, "error": "Invalid identity bundle size" })
        }
    }
}

/// Serves one host-selected account over a dedicated child-process stream.
pub fn serve(
    mut reader: impl Read,
    mut writer: impl Write,
    vault: &KeychainVault,
    account: &str,
) -> io::Result<()> {
    while let Some(frame) = read_frame(&mut reader)? {
        let value: Value = serde_json::from_slice(&frame)
            .map_err(|_| io::Error::new(io::ErrorKind::InvalidData, "Invalid vault request"))?;
        let object = value
            .as_object()
            .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidData, "Invalid vault request"))?;
        let response = match object.get("operation").and_then(Value::as_str) {
            Some("identity") if object.len() == 1 => json!({ "ok": true, "account": account }),
            Some("read") if object.len() == 1 => match vault.read(account) {
                Ok(bundle) => json!({ "ok": true, "bundle": STANDARD.encode(bundle.as_ref()) }),
                Err(error) => failure(error),
            },
            Some("writeOnce") if object.len() == 2 => {
                let encoded = object
                    .get("bundle")
                    .and_then(Value::as_str)
                    .ok_or_else(|| {
                        io::Error::new(io::ErrorKind::InvalidData, "Invalid vault request")
                    })?;
                let bundle = STANDARD.decode(encoded).map_err(|_| {
                    io::Error::new(io::ErrorKind::InvalidData, "Invalid vault request")
                })?;
                match vault.write_once(account, &bundle) {
                    Ok(()) => json!({ "ok": true }),
                    Err(error) => failure(error),
                }
            }
            _ => {
                return Err(io::Error::new(
                    io::ErrorKind::InvalidData,
                    "Invalid vault request",
                ))
            }
        };
        write_frame(&mut writer, &response)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use security_framework::os::macos::keychain::{CreateOptions, SecKeychain};
    use std::{
        path::Path,
        process::{Command, Stdio},
    };

    #[test]
    fn child_uses_separate_account_bound_pipe_to_provision_and_reload() {
        let _lock = crate::KEYCHAIN_TEST_LOCK.lock().unwrap();
        let _interaction = SecKeychain::disable_user_interaction().unwrap();
        let dir = tempfile::tempdir().unwrap();
        let keychain = CreateOptions::new()
            .password("synthetic-test-password")
            .create(dir.path().join("ipc.keychain"))
            .unwrap();
        let vault = KeychainVault::new(keychain);
        let script = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../diagnostics/sidecar/identity-ipc-fixture.mjs");
        let run_child = |reload: bool| {
            let mut command = Command::new("node");
            command
                .arg(&script)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped());
            if reload {
                command.arg("--reload");
            }
            let mut child = command.spawn().unwrap();
            let input = child.stdout.take().unwrap();
            let output = child.stdin.take().unwrap();
            let result = serve(input, output, &vault, "synthetic-account");
            let status = child.wait().unwrap();
            result.unwrap();
            assert!(status.success());
        };
        run_child(false);
        let original = vault.read("synthetic-account").unwrap().to_vec();
        run_child(true);
        assert_eq!(vault.read("synthetic-account").unwrap().as_ref(), original);
        assert!(vault.read("other-account").is_err());
    }

    #[test]
    fn rejects_invalid_and_truncated_frames_without_echoing_them() {
        let _lock = crate::KEYCHAIN_TEST_LOCK.lock().unwrap();
        let _interaction = SecKeychain::disable_user_interaction().unwrap();
        let dir = tempfile::tempdir().unwrap();
        let keychain = CreateOptions::new()
            .password("synthetic-test-password")
            .create(dir.path().join("invalid.keychain"))
            .unwrap();
        let vault = KeychainVault::new(keychain);
        let mut output = Vec::new();
        assert!(serve(&[0, 1, 134, 161][..], &mut output, &vault, "test").is_err());
        assert!(serve(&[0, 0, 0, 3, 1][..], &mut output, &vault, "test").is_err());
        let mut cross_account = Vec::new();
        write_frame(
            &mut cross_account,
            &json!({ "operation": "read", "account": "other" }),
        )
        .unwrap();
        assert!(serve(&cross_account[..], &mut output, &vault, "test").is_err());
        assert!(output.is_empty());
    }
}
