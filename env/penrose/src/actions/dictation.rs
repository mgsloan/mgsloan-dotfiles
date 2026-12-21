use std::{
    fs::{OpenOptions, TryLockError},
    io,
    net::UdpSocket,
    path::PathBuf,
    thread,
    time::{Duration, Instant},
};

use penrose::{builtin::actions::key_handler, core::bindings::KeyEventHandler};

use crate::{Conn, env, notify::notify, process};

pub fn toggle() -> Box<dyn KeyEventHandler<Conn>> {
    key_handler(|_, _| {
        thread::spawn(|| {
            if let Err(error) = toggle_dictation() {
                notify(&format!("Whisrs: {error}"));
            }
        });
        Ok(())
    })
}

fn toggle_dictation() -> io::Result<()> {
    let runtime = std::env::var_os("XDG_RUNTIME_DIR")
        .ok_or_else(|| io::Error::other("XDG_RUNTIME_DIR is unset"))?;
    let lock = OpenOptions::new()
        .append(true)
        .create(true)
        .open(PathBuf::from(runtime).join("penrose-dictate.lock"))?;
    match lock.try_lock() {
        Ok(()) => {}
        Err(TryLockError::WouldBlock) => return Ok(()),
        Err(TryLockError::Error(error)) => return Err(error),
    }

    let executable = env::get().home(".cargo/bin/whisrs");
    match whisrs(&executable, &["status"])?.as_str() {
        "idle" => {
            let mut profile = if has_network_route() {
                "online"
            } else {
                "base"
            };
            let mut answer = whisrs(&executable, &["profile", profile]);
            if profile == "online" && answer.is_err() {
                profile = "base";
                answer = whisrs(&executable, &["profile", profile]);
            }
            let mut answer = answer?;
            let ready = format!("already on {profile}");
            let deadline = Instant::now() + Duration::from_secs(10);

            // The switch replies before the new daemon is ready. Confirm the
            // active profile before starting, in case the restart fails.
            while answer != ready {
                if Instant::now() >= deadline {
                    return Err(io::Error::other(format!("did not switch to {profile}")));
                }
                #[allow(clippy::disallowed_methods, reason = "runs on the dictation worker")]
                thread::sleep(Duration::from_millis(200));
                answer = whisrs(&executable, &["profile", profile]).unwrap_or_default();
            }
        }
        "recording" => {}
        _ => return Ok(()),
    }
    whisrs(&executable, &["toggle"])?;
    Ok(())
}

fn has_network_route() -> bool {
    // Connecting a UDP socket asks the kernel for a route without sending a packet.
    [
        ("0.0.0.0:0", "1.1.1.1:443"),
        ("[::]:0", "[2606:4700:4700::1111]:443"),
    ]
    .into_iter()
    .any(|(local, remote)| {
        UdpSocket::bind(local)
            .and_then(|socket| socket.connect(remote))
            .is_ok()
    })
}

fn whisrs(executable: &str, args: &[&str]) -> io::Result<String> {
    // Penrose ignores SIGCHLD. Have the shell report the status on the pipe.
    let mut command = vec![
        "-c",
        r#"timeout 12 "$0" "$@" 2>&1; printf '\n%s\n' "$?""#,
        executable,
    ];
    command.extend_from_slice(args);
    let output = process::read_output("sh", &command)?;
    let (message, status) = output
        .trim_end()
        .rsplit_once('\n')
        .ok_or_else(|| io::Error::other("missing Whisrs exit status"))?;
    if status == "0" {
        Ok(message.trim().to_owned())
    } else if message.trim().is_empty() {
        Err(io::Error::other(format!(
            "Whisrs exited with status {status}"
        )))
    } else {
        Err(io::Error::other(message.trim().to_owned()))
    }
}
