//! Lets one copy of the application use an installation. Opening the application again shows the
//! windows of the running copy.

use std::{
    ffi::CString,
    fs::{File, OpenOptions},
    io::{Error, ErrorKind, Read, Write},
    os::{
        fd::AsRawFd,
        unix::{ffi::OsStrExt, fs::OpenOptionsExt},
    },
    path::{Path, PathBuf},
    thread,
    time::{Duration, Instant},
};

/// The running copy can be saving and ending; then this copy takes over.
const LIMIT: Duration = Duration::from_secs(60);

pub struct SingleCopy {
    _lock: File,
    signal: PathBuf,
}

impl SingleCopy {
    /// None if there is another copy, which has been asked to show itself.
    pub fn claim(directory: &Path) -> Result<Option<Self>, Error> {
        let lock = OpenOptions::new()
            .write(true)
            .create(true)
            .truncate(false)
            .mode(0o600)
            .open(directory.join("lock"))?;
        let signal = directory.join("show");
        let start = Instant::now();
        loop {
            if unsafe { libc::flock(lock.as_raw_fd(), libc::LOCK_EX | libc::LOCK_NB) } == 0 {
                return Ok(Some(Self {
                    _lock: lock,
                    signal,
                }));
            }
            let error = Error::last_os_error();
            if error.kind() != ErrorKind::WouldBlock || start.elapsed() > LIMIT {
                return Err(error);
            }
            // Without a listener this fails at once.
            let listener = OpenOptions::new()
                .write(true)
                .custom_flags(libc::O_NONBLOCK)
                .open(&signal);
            if listener.is_ok_and(|mut listener| listener.write_all(b"!").is_ok()) {
                return Ok(None);
            }
            thread::sleep(Duration::from_millis(100));
        }
    }

    /// Calls the function each time that the application is opened again.
    pub fn listen(&self, show: impl Fn() + Send + 'static) -> Result<(), Error> {
        self.stop_listening();
        let path = CString::new(self.signal.as_os_str().as_bytes())?;
        if unsafe { libc::mkfifo(path.as_ptr(), 0o600) } != 0 {
            return Err(Error::last_os_error());
        }
        // Opened for writing as well, so that it does not end when a writer goes away.
        let mut signal = OpenOptions::new()
            .read(true)
            .write(true)
            .open(&self.signal)?;
        thread::spawn(move || {
            while signal.read_exact(&mut [0]).is_ok() {
                show();
            }
        });
        Ok(())
    }

    /// From now on, another copy waits until this one has ended.
    pub fn stop_listening(&self) {
        let _ = std::fs::remove_file(&self.signal);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::mpsc;

    #[test]
    fn a_second_copy_shows_the_first_or_waits_for_its_end() {
        let directory = tempfile::tempdir().unwrap();
        let first = SingleCopy::claim(directory.path()).unwrap().unwrap();
        let (sender, shown) = mpsc::channel();
        first.listen(move || sender.send(()).unwrap()).unwrap();
        for _ in 0..2 {
            assert!(SingleCopy::claim(directory.path()).unwrap().is_none());
            shown.recv_timeout(Duration::from_secs(5)).unwrap();
        }

        first.stop_listening();
        let path = directory.path().to_owned();
        let second = thread::spawn(move || SingleCopy::claim(&path).unwrap().is_some());
        thread::sleep(Duration::from_millis(300));
        assert!(!second.is_finished());
        drop(first);
        assert!(second.join().unwrap());
    }
}
