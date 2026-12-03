import argparse
import errno
import fcntl
import json
import os
from pathlib import Path
import pty
import select
import signal
import struct
import sys
import subprocess
import tempfile
import termios
import time


def drive(command, home, mode=None, action=None, piped=False, *, terminal_stdin=False, shell='/bin/zsh', user=None, prompt_reply=None, interrupt_when=None):
    master, slave = pty.openpty()
    if user is not None:
        os.fchown(slave, user.pw_uid, user.pw_gid)
    fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack('HHHH', 30, 100, 0, 0))
    original = termios.tcgetattr(slave)
    env = dict(os.environ, HOME=str(home), TERM='xterm-256color', SHELL=shell)
    env.pop('CI', None)
    env.pop('XDG_STATE_HOME', None)
    if mode is not None:
        env.update(NEO_DASHBOARD_FIXTURE=str(home), NEO_DASHBOARD_MODE=mode)
    if terminal_stdin:
        env['NEO_CLARITY_STDIN_TTY'] = 'yes'
    def session():
        os.setsid()
        fcntl.ioctl(1, termios.TIOCSCTTY, 0)
        if user is not None:
            os.initgroups(user.pw_name, user.pw_gid)
            os.setgid(user.pw_gid)
            os.setuid(user.pw_uid)
    terminal_result = home / 'terminal-settings.txt'
    terminal_result.unlink(missing_ok=True)
    child_pid = home / 'terminal-child.pid'
    child_pid.unlink(missing_ok=True)
    wrapper = """import os,pathlib,subprocess,sys,termios
stdin = open('/dev/tty', 'rb') if os.environ.get('NEO_CLARITY_STDIN_TTY') == 'yes' else None
child = subprocess.Popen(sys.argv[3:], stdin=stdin, pass_fds=(int(os.environ['NEO_CLARITY_READY_FD']),))
pathlib.Path(sys.argv[2]).write_text(str(child.pid))
code = child.wait()
pathlib.Path(sys.argv[1]).write_text(repr(termios.tcgetattr(1)))
sys.exit(code)
"""
    ready_read, ready_write = os.pipe()
    env['NEO_CLARITY_READY_FD'] = str(ready_write)
    process = subprocess.Popen([sys.executable, '-c', wrapper, str(terminal_result), str(child_pid), *command], stdin=subprocess.PIPE if piped else slave,
                               stdout=slave, stderr=slave, env=env, preexec_fn=session, pass_fds=(ready_write,))
    os.close(ready_write)
    data = bytearray()
    sent = False
    replied = False
    ready_closed = False
    interrupted = False
    deadline = time.monotonic() + 30
    try:
        while time.monotonic() < deadline:
            ready = select.select([master, ready_read] if action and not sent and not ready_closed else [master], [], [], 0.1)[0]
            if ready_read in ready:
                marker = os.read(ready_read, 1)
                if marker == b'R':
                    os.write(master, action)
                    sent = True
                else:
                    assert not marker, marker
                    ready_closed = True
            if master in ready:
                try:
                    chunk = os.read(master, 65536)
                except OSError as error:
                    if error.errno != errno.EIO:
                        raise
                    break
                if not chunk:
                    break
                data.extend(chunk)
                if prompt_reply is not None and not replied and prompt_reply[0] in data:
                    os.write(master, prompt_reply[1])
                    replied = True
            if interrupt_when is not None and not interrupted and interrupt_when():
                os.kill(int(child_pid.read_text()), signal.SIGINT)
                interrupted = True
            if process.poll() is not None and not ready:
                break
        else:
            raise AssertionError('installer did not finish within 30 seconds\n' + bytes(data[-65536:]).decode(errors='replace'))
        code = process.wait(timeout=2)
        assert terminal_result.read_text() == repr(original), 'terminal settings were not restored'
        if action:
            assert sent, bytes(data).decode(errors='replace')
        if prompt_reply is not None:
            assert replied, bytes(data).decode(errors='replace')
        if interrupt_when is not None:
            assert interrupted, bytes(data).decode(errors='replace')
        return code, bytes(data)
    finally:
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        process.wait(timeout=2)
        if process.stdin:
            process.stdin.close()
        os.close(ready_read)
        os.close(master)
        os.close(slave)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--installer', type=Path)
    parser.add_argument('--test-binary', type=Path)
    parser.add_argument('--cargo-artifacts', type=Path)
    args = parser.parse_args()
    if args.cargo_artifacts:
        artifacts = [json.loads(line) for line in args.cargo_artifacts.read_text().splitlines() if line.startswith('{')]
        for artifact in artifacts:
            if artifact.get('reason') != 'compiler-artifact' or not artifact.get('executable'):
                continue
            target = artifact['target']
            if target['name'] == 'neo_lifecycle' and artifact['profile']['test']:
                args.test_binary = Path(artifact['executable'])
            if target['name'] == 'neo-installer' and not artifact['profile']['test']:
                args.installer = Path(artifact['executable'])
    if not args.installer or not args.test_binary:
        parser.error('provide current Cargo artifacts or both binary paths')
    installer = str(args.installer.resolve())
    fixture = [str(args.test_binary.resolve()), '--exact',
               'installation::dashboard::tests::terminal_owner_fixture', '--ignored', '--nocapture']
    for piped, terminal_stdin in [(False, False), (True, False), (True, True)]:
        with tempfile.TemporaryDirectory() as temporary:
            home = Path(temporary).resolve()
            command = home / '.local/bin/neo'
            command.parent.mkdir(parents=True)
            command.write_bytes(b'preserve standalone neo')
            command.chmod(0o755)
            code, output = drive([installer, 'install'], home, piped=piped, terminal_stdin=terminal_stdin)
            assert code == 1, output
            assert str(command).encode() in output, output
            assert b'existing command' in output, output
            assert b'could not fully restore' not in output, output
            assert command.read_bytes() == b'preserve standalone neo'
            assert b'\x1b[?1049h' in output and b'\x1b[?1049l' in output, output
            print(f'PASS native conflict, piped stdin={piped}, terminal stdin={terminal_stdin}, terminal restored')
    for mode, action, expected in [('normal', b'\r', 'complete'),
                                   ('normal', b'q', 'cancelled'),
                                   ('signal-restore-primary', b'p', 'cancelled')]:
        with tempfile.TemporaryDirectory() as temporary:
            home = Path(temporary).resolve()
            code, output = drive(fixture, home, mode, action, piped=True)
            assert code == 0, output
            result = json.loads((home / 'result.json').read_text())
            assert result.get('outcome', result.get('operation')) == expected, result
            assert result['restored'], result
            if mode != 'signal-restore-primary':
                assert result['primary'] is None, result
            if mode == 'signal-restore-primary':
                assert result['primary'] == 'panic', result
                assert result['signal_action_handler_preserved'], result
                assert result['signal_action_flags_preserved'], result
                assert result['signal_action_mask_preserved'], result
                assert result['foreign_action_preserved'], result
                assert result['cleanup'] == ['signal_handlers'], result
                assert result['restored'], result
                assert output.count(b'could not restore its signal handlers') == 1, output
                assert b'could not fully restore the terminal' not in output, output
            print(f'PASS fixture {mode} {expected}, terminal restored')
    with tempfile.TemporaryDirectory() as temporary:
        home = Path(temporary).resolve()
        code, output = drive(fixture, home, 'normal', b'\r', piped=True, terminal_stdin=True)
        assert code == 0, output
        result = json.loads((home / 'result.json').read_text())
        assert result['restored'], result
        assert result['primary'] is None, result
        assert b'could not fully restore the terminal' not in output, output
        print('PASS bootstrap-style terminal input, completed operation, terminal restored')


if __name__ == '__main__':
    main()
