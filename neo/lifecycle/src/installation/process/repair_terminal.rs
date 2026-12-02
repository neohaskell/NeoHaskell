use std::fs::{File, OpenOptions};
use std::io;
use std::os::fd::{AsRawFd, RawFd};
use std::os::unix::fs::OpenOptionsExt;
use std::os::unix::process::CommandExt;
use std::process::Command;

pub(super) struct RepairTerminal {
    tty: File,
    original_group: libc::pid_t,
    child_group: Option<libc::pid_t>,
}

impl RepairTerminal {
    pub(super) fn prepare(command: &mut Command) -> io::Result<Self> {
        let tty = OpenOptions::new()
            .read(true)
            .write(true)
            .custom_flags(libc::O_NOCTTY)
            .open("/dev/tty")?;
        let fd = tty.as_raw_fd();
        let original_group = unsafe { libc::getpgrp() };
        if unsafe { libc::tcgetpgrp(fd) } != original_group {
            return Err(io::Error::other("repair terminal is not in the foreground"));
        }
        unsafe {
            command.pre_exec(move || {
                let child_group = libc::getpgrp();
                if child_group != libc::getpid() || libc::tcgetpgrp(fd) != original_group {
                    return Err(io::Error::from_raw_os_error(libc::EPERM));
                }
                set_foreground_group(fd, child_group)
            });
        }
        Ok(Self {
            tty,
            original_group,
            child_group: None,
        })
    }

    pub(super) fn spawned(&mut self, pid: u32) {
        self.child_group = Some(pid as libc::pid_t);
    }

    pub(super) fn resume_if_stopped(&self) -> io::Result<bool> {
        let Some(group) = self.child_group else {
            return Ok(false);
        };
        let mut status = unsafe { std::mem::zeroed::<libc::siginfo_t>() };
        if unsafe {
            libc::waitid(
                libc::P_PID,
                group as _,
                &mut status,
                libc::WSTOPPED | libc::WNOHANG,
            )
        } != 0
        {
            let error = io::Error::last_os_error();
            return match error.raw_os_error() {
                Some(libc::EINTR | libc::ECHILD) => Ok(false),
                _ => Err(error),
            };
        }
        let stopped = unsafe { status.si_pid() } != 0;
        if stopped {
            unsafe { libc::kill(-group, libc::SIGCONT) };
        }
        Ok(stopped)
    }

    pub(super) fn restore(&self) -> io::Result<()> {
        let fd = self.tty.as_raw_fd();
        let foreground = unsafe { libc::tcgetpgrp(fd) };
        if foreground == self.original_group {
            return Ok(());
        }
        if foreground > 0 && self.child_group != Some(foreground) {
            let exists = unsafe { libc::kill(-foreground, 0) } == 0
                || io::Error::last_os_error().raw_os_error() != Some(libc::ESRCH);
            if exists {
                return Err(io::Error::other("repair terminal foreground group changed"));
            }
        }
        set_foreground_group(fd, self.original_group)
    }
}

impl Drop for RepairTerminal {
    fn drop(&mut self) {
        let _ = self.restore();
    }
}

fn set_foreground_group(fd: RawFd, group: libc::pid_t) -> io::Result<()> {
    unsafe {
        let mut blocked = std::mem::zeroed::<libc::sigset_t>();
        let mut previous = std::mem::zeroed::<libc::sigset_t>();
        libc::sigemptyset(&mut blocked);
        libc::sigaddset(&mut blocked, libc::SIGTTOU);
        let status = libc::pthread_sigmask(libc::SIG_BLOCK, &blocked, &mut previous);
        if status != 0 {
            return Err(io::Error::from_raw_os_error(status));
        }
        let terminal = if libc::tcsetpgrp(fd, group) == 0 {
            Ok(())
        } else {
            Err(io::Error::last_os_error())
        };
        let status = libc::pthread_sigmask(libc::SIG_SETMASK, &previous, std::ptr::null_mut());
        if status == 0 {
            terminal
        } else {
            Err(io::Error::from_raw_os_error(status))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::{Read, Write};
    use std::os::fd::FromRawFd;
    use std::process::Stdio;

    #[test]
    fn privileged_prompt_gets_terminal_input_and_returns_foreground() {
        let mut master = -1;
        let mut slave = -1;
        assert_eq!(
            unsafe {
                libc::openpty(
                    &mut master,
                    &mut slave,
                    std::ptr::null_mut(),
                    std::ptr::null_mut(),
                    std::ptr::null_mut(),
                )
            },
            0
        );
        assert_eq!(
            unsafe { libc::fcntl(master, libc::F_SETFD, libc::FD_CLOEXEC) },
            0
        );
        let mut master = unsafe { File::from_raw_fd(master) };
        let slave = unsafe { File::from_raw_fd(slave) };
        let mut settings = unsafe { std::mem::zeroed() };
        assert_eq!(
            unsafe { libc::tcgetattr(slave.as_raw_fd(), &mut settings) },
            0
        );
        settings.c_lflag &= !libc::ECHO;
        assert_eq!(
            unsafe { libc::tcsetattr(slave.as_raw_fd(), libc::TCSANOW, &settings) },
            0
        );
        let mut command = Command::new(std::env::current_exe().unwrap());
        command
            .args([
                "--ignored",
                "--exact",
                "installation::process::repair_terminal::tests::foreground_fixture",
            ])
            .stdin(Stdio::from(slave));
        unsafe {
            command.pre_exec(|| {
                if libc::setsid() < 0 || libc::ioctl(0, libc::TIOCSCTTY as _, 0) < 0 {
                    return Err(io::Error::last_os_error());
                }
                Ok(())
            });
        }
        let mut fixture = command.spawn().unwrap();
        drop(command);
        let mut ready = libc::pollfd {
            fd: master.as_raw_fd(),
            events: libc::POLLIN,
            revents: 0,
        };
        let ready = unsafe { libc::poll(&mut ready, 1, 5000) } > 0;
        let mut prompt = [0; 5];
        let input = ready
            && master.read_exact(&mut prompt).is_ok()
            && &prompt == b"ready"
            && master.write_all(b"approved\n").is_ok();
        if !input {
            let _ = fixture.kill();
            let _ = fixture.wait();
            panic!("interactive repair did not read from the foreground terminal");
        }
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        loop {
            if let Some(status) = fixture.try_wait().unwrap() {
                assert!(status.success());
                break;
            }
            if std::time::Instant::now() >= deadline {
                drop(master);
                let _ = fixture.kill();
                let _ = fixture.wait();
                panic!("interactive repair did not complete");
            }
            std::thread::sleep(std::time::Duration::from_millis(10));
        }
    }

    #[test]
    #[ignore]
    fn foreground_fixture() {
        let mut command = Command::new("/bin/sh");
        command
            .args([
                "-c",
                "exec </dev/tty >/dev/tty; printf ready; read answer && test \"$answer\" = approved",
            ])
            .process_group(0);
        let mut terminal = RepairTerminal::prepare(&mut command).unwrap();
        let mut child = command.spawn().unwrap();
        terminal.spawned(child.id());
        assert!(child.wait().unwrap().success());
        terminal.restore().unwrap();
        let mut command = Command::new("/bin/sh");
        command.args(["-c", "kill -STOP $$"]).process_group(0);
        let mut terminal = RepairTerminal::prepare(&mut command).unwrap();
        let mut child = command.spawn().unwrap();
        terminal.spawned(child.id());
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(2);
        while !terminal.resume_if_stopped().unwrap() {
            if std::time::Instant::now() >= deadline {
                let _ = child.kill();
                let _ = child.wait();
                panic!("interactive repair did not observe the stopped child");
            }
            std::thread::sleep(std::time::Duration::from_millis(10));
        }
        assert!(child.wait().unwrap().success());
        terminal.restore().unwrap();
        assert_eq!(
            unsafe { libc::tcgetpgrp(terminal.tty.as_raw_fd()) },
            unsafe { libc::getpgrp() }
        );
    }
}
