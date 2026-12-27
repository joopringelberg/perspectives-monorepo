use std::io::{self, Read, Write};
use std::net::{Ipv4Addr, SocketAddr, TcpListener, TcpStream};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Arc;
use std::time::Duration;

pub struct Probe {
    pub allowed_port: u16,
    pub denied_port: u16,
}

impl Probe {
    pub fn native_connections(&self) -> (bool, bool) {
        fn connects(port: u16) -> bool {
            let address = SocketAddr::from((Ipv4Addr::LOCALHOST, port));
            match TcpStream::connect_timeout(&address, Duration::from_secs(2)) {
                Ok(mut stream) => {
                    if let Err(error) =
                        stream.write_all(b"GET /hit HTTP/1.1\r\nHost: localhost\r\n\r\n")
                    {
                        eprintln!("Network diagnostic native request failed: {error}");
                    }
                    true
                }
                Err(_) => false,
            }
        }
        (connects(self.allowed_port), connects(self.denied_port))
    }
}

pub fn start() -> io::Result<Probe> {
    let allowed = TcpListener::bind(("127.0.0.1", 0))?;
    let denied = TcpListener::bind(("127.0.0.1", 0))?;
    let allowed_port = allowed.local_addr()?.port();
    let denied_port = denied.local_addr()?.port();
    let allowed_connections = Arc::new(AtomicUsize::new(0));
    let denied_connections = Arc::new(AtomicUsize::new(0));
    let allowed_sockets = Arc::new(AtomicUsize::new(0));
    let external_redirects = Arc::new(AtomicUsize::new(0));

    for (listener, is_allowed) in [(allowed, true), (denied, false)] {
        let allowed_connections = Arc::clone(&allowed_connections);
        let denied_connections = Arc::clone(&denied_connections);
        let allowed_sockets = Arc::clone(&allowed_sockets);
        let external_redirects = Arc::clone(&external_redirects);
        std::thread::spawn(move || {
            for connection in listener.incoming() {
                match connection {
                    Ok(stream) => {
                        let counter = if is_allowed {
                            &allowed_connections
                        } else {
                            &denied_connections
                        };
                        counter.fetch_add(1, Ordering::SeqCst);
                        if let Err(error) = respond(
                            stream,
                            is_allowed,
                            denied_port,
                            &allowed_connections,
                            &denied_connections,
                            &allowed_sockets,
                            &external_redirects,
                        ) {
                            eprintln!("Network diagnostic request failed: {error}");
                        }
                    }
                    Err(error) => {
                        eprintln!("Network diagnostic listener failed: {error}");
                        break;
                    }
                }
            }
        });
    }

    Ok(Probe {
        allowed_port,
        denied_port,
    })
}

fn respond(
    mut stream: TcpStream,
    is_allowed: bool,
    denied_port: u16,
    allowed_connections: &AtomicUsize,
    denied_connections: &AtomicUsize,
    allowed_sockets: &AtomicUsize,
    external_redirects: &AtomicUsize,
) -> io::Result<()> {
    stream.set_read_timeout(Some(Duration::from_secs(3)))?;
    let mut buffer = [0_u8; 8192];
    let mut count = 0;
    while count < buffer.len() && !buffer[..count].contains(&b'\n') {
        let received = stream.read(&mut buffer[count..])?;
        if received == 0 {
            break;
        }
        count += received;
    }
    let request = String::from_utf8_lossy(&buffer[..count]);
    let path = request
        .lines()
        .next()
        .and_then(|line| line.split_whitespace().nth(1))
        .unwrap_or("");
    if is_allowed && path == "/socket" {
        allowed_sockets.fetch_add(1, Ordering::SeqCst);
    }
    if is_allowed && path == "/redirect-external" {
        external_redirects.fetch_add(1, Ordering::SeqCst);
    }
    let (status, extra, body) = match (is_allowed, path) {
        (true, "/stats") => (
            "200 OK",
            "",
            format!(
                "{{\"allowed\":{},\"denied\":{},\"allowedSockets\":{},\"externalRedirects\":{}}}",
                allowed_connections.load(Ordering::SeqCst),
                denied_connections.load(Ordering::SeqCst),
                allowed_sockets.load(Ordering::SeqCst),
                external_redirects.load(Ordering::SeqCst)
            ),
        ),
        (true, "/redirect") => (
            "302 Found",
            "Location",
            format!("http://127.0.0.1:{denied_port}/hit"),
        ),
        (true, "/redirect-external") => ("302 Found", "Location", "https://1.1.1.1/".to_string()),
        (_, "/hit") => ("200 OK", "", "ok".to_string()),
        _ => ("400 Bad Request", "", "diagnostic request".to_string()),
    };
    let location = if extra == "Location" {
        format!("Location: {body}\r\n")
    } else {
        String::new()
    };
    let body = if extra == "Location" { "" } else { &body };
    write!(
        stream,
        "HTTP/1.1 {status}\r\nAccess-Control-Allow-Origin: *\r\nContent-Type: text/plain\r\nConnection: close\r\n{location}Content-Length: {}\r\n\r\n{body}",
        body.len()
    )
}

#[cfg(target_os = "macos")]
pub fn restrict_outbound(allowed_port: u16) -> io::Result<()> {
    use std::ffi::{CStr, CString};
    use std::os::raw::{c_char, c_int};
    use std::ptr;

    extern "C" {
        fn sandbox_init(profile: *const c_char, flags: u64, error: *mut *mut c_char) -> c_int;
        fn sandbox_free_error(error: *mut c_char);
    }

    let policy = CString::new(format!(
        "(version 1)(allow default)(deny network-outbound)(allow network-outbound (remote ip \"localhost:{allowed_port}\"))"
    ))
    .map_err(io::Error::other)?;
    let mut error = ptr::null_mut();
    let result = unsafe { sandbox_init(policy.as_ptr(), 0, &mut error) };
    let message = if error.is_null() {
        None
    } else {
        let message = unsafe { CStr::from_ptr(error) }
            .to_string_lossy()
            .into_owned();
        unsafe { sandbox_free_error(error) };
        Some(message)
    };
    if result != 0 {
        return Err(io::Error::other(message.unwrap_or_else(|| {
            "sandbox_init failed without a message".to_string()
        })));
    }
    Ok(())
}

#[cfg(not(target_os = "macos"))]
pub fn restrict_outbound(_allowed_port: u16) -> io::Result<()> {
    Err(io::Error::other("The network diagnostic requires macOS"))
}
