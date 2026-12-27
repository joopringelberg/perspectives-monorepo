use std::io::{self, Read, Write};

pub const CHUNK_BYTES: usize = 64 * 1024;

/// Writes one binary transfer to a dedicated stream, ending with an empty frame.
pub fn send(mut input: impl Read, mut output: impl Write) -> io::Result<u64> {
    let mut buffer = vec![0_u8; CHUNK_BYTES];
    let mut total = 0_u64;
    loop {
        let count = match input.read(&mut buffer) {
            Ok(count) => count,
            Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
            Err(error) => return Err(error),
        };
        if count == 0 {
            output.write_all(&0_u32.to_be_bytes())?;
            output.flush()?;
            return Ok(total);
        }
        total = total.checked_add(count as u64).ok_or_else(|| {
            io::Error::new(io::ErrorKind::InvalidData, "Transfer length overflow")
        })?;
        output.write_all(&(count as u32).to_be_bytes())?;
        output.write_all(&buffer[..count])?;
    }
}

/// Receives one transfer; callers must discard partial output on error.
pub fn receive(mut input: impl Read, mut output: impl Write, max_bytes: u64) -> io::Result<u64> {
    let mut buffer = vec![0_u8; CHUNK_BYTES];
    let mut total = 0_u64;
    loop {
        let mut header = [0_u8; 4];
        input.read_exact(&mut header)?;
        let count = u32::from_be_bytes(header) as usize;
        if count == 0 {
            output.flush()?;
            return Ok(total);
        }
        if count > CHUNK_BYTES {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "Transfer chunk exceeds limit",
            ));
        }
        total = total
            .checked_add(count as u64)
            .filter(|length| *length <= max_bytes)
            .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidData, "Transfer exceeds limit"))?;
        input.read_exact(&mut buffer[..count])?;
        output.write_all(&buffer[..count])?;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{
        path::Path,
        process::{Command, Stdio},
        thread,
    };

    struct PatternReader(u64);

    impl Read for PatternReader {
        fn read(&mut self, output: &mut [u8]) -> io::Result<usize> {
            let count = output.len().min(self.0 as usize);
            for byte in &mut output[..count] {
                *byte = (self.0 % 251) as u8;
                self.0 -= 1;
            }
            Ok(count)
        }
    }

    struct VerifyPattern(u64);

    impl Write for VerifyPattern {
        fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
            for &byte in bytes {
                if self.0 == 0 || byte != (self.0 % 251) as u8 {
                    return Err(io::Error::new(
                        io::ErrorKind::InvalidData,
                        "Incorrect transfer data",
                    ));
                }
                self.0 -= 1;
            }
            Ok(bytes.len())
        }
        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    #[test]
    fn binary_transfer_round_trips_large_payload_through_node_with_backpressure() {
        const SIZE: u64 = 32 * 1024 * 1024 + 17;
        let script =
            Path::new(env!("CARGO_MANIFEST_DIR")).join("../diagnostics/sidecar/binary-echo.mjs");
        let mut child = Command::new("node")
            .arg(script)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let input = child.stdout.take().unwrap();
        let output = child.stdin.take().unwrap();
        let sender = thread::spawn(move || send(PatternReader(SIZE), output));
        let mut verifier = VerifyPattern(SIZE);
        assert_eq!(receive(input, &mut verifier, SIZE).unwrap(), SIZE);
        assert_eq!(verifier.0, 0);
        assert_eq!(sender.join().unwrap().unwrap(), SIZE);
        assert!(child.wait().unwrap().success());
    }

    #[test]
    fn empty_truncated_and_oversized_transfers_are_handled_explicitly() {
        let mut empty = Vec::new();
        assert_eq!(send(&[][..], &mut empty).unwrap(), 0);
        assert_eq!(receive(&empty[..], Vec::new(), 0).unwrap(), 0);
        assert!(receive(&[0, 0, 0, 3, 1][..], Vec::new(), 3).is_err());
        assert!(receive(&[0, 1, 0, 1][..], Vec::new(), u64::MAX).is_err());
        assert!(receive(&[0, 0, 0, 4][..], Vec::new(), 3).is_err());
        assert!(receive(&[][..], Vec::new(), 0).is_err());
    }

    #[test]
    fn interrupted_reads_are_retried() {
        struct Interrupted(u8);
        impl Read for Interrupted {
            fn read(&mut self, output: &mut [u8]) -> io::Result<usize> {
                match self.0 {
                    0 => {
                        self.0 = 1;
                        Err(io::Error::from(io::ErrorKind::Interrupted))
                    }
                    1 if !output.is_empty() => {
                        self.0 = 2;
                        output[0] = 42;
                        Ok(1)
                    }
                    _ => Ok(0),
                }
            }
        }
        let mut output = Vec::new();
        assert_eq!(send(Interrupted(0), &mut output).unwrap(), 1);
        let mut received = Vec::new();
        assert_eq!(receive(&output[..], &mut received, 1).unwrap(), 1);
        assert_eq!(received, [42]);
    }
}
