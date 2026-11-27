#!/usr/bin/env python3
"""Drive a shell in a pseudo-terminal, answering terminal queries the way
Ghostty does, and time what the person feels.

  pty.py prompt MARKER -- CMD...   ms from exec to the first prompt (MARKER seen)
  pty.py ready MARKER -- CMD...    ms until the editor's own prompt, after cljsh's
                                   instant prompt is erased (\r ESC[nA ESC[J)
  pty.py echo MARKER -- CMD...     ms from writing a key to seeing it echoed
  pty.py script MARKER FILE -- CMD...  run a scripted session (tests), print the screen bytes

MARKER is a Python string literal such as '\\u00a0  '. Output is JSON.
"""
import json, os, pty, re, select, signal, statistics, sys, time

QUERIES = [
    (re.compile(rb'\x1b\[0?c'), b'\x1b[?62;22c'),         # DA1
    (re.compile(rb'\x1b\[6n'), b'\x1b[1;1R'),             # cursor position
    (re.compile(rb'\x1b\[\?(\d+)\$p'), None),              # DECRQM: reply 'not recognised'
    (re.compile(rb'\x1b\[\?u'), None),                     # kitty keyboard: not supported
]

def spawn(cmd, rows=40, cols=120):
    pid, fd = pty.fork()
    if pid == 0:
        os.environ['TERM'] = 'xterm-256color'
        os.environ['COLUMNS'] = str(cols); os.environ['LINES'] = str(rows)
        os.execvp(cmd[0], cmd)
    import fcntl, termios, struct
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', rows, cols, 0, 0))
    return pid, fd

class Session:
    def __init__(self, cmd):
        self.t0 = time.monotonic()
        self.pid, self.fd = spawn(cmd)
        self.buf = b''
        self.answered = 0
    def pump(self, timeout):
        r, _, _ = select.select([self.fd], [], [], timeout)
        if not r:
            return False
        try:
            data = os.read(self.fd, 65536)
        except OSError:
            raise EOFError
        if not data:
            raise EOFError
        self.buf += data
        for rx, reply in QUERIES:
            for m in rx.finditer(self.buf[self.answered:]):
                if reply is None and m.re.pattern.startswith(rb'\x1b\[\?(\d+)'):
                    reply_b = b'\x1b[?' + m.group(1) + b';0$y'
                elif reply is None:
                    continue
                else:
                    reply_b = reply
                os.write(self.fd, reply_b)
        self.answered = len(self.buf)
        return True
    def wait_for(self, needle, timeout=10.0, start=0):
        end = time.monotonic() + timeout
        while needle not in self.buf[start:]:
            left = end - time.monotonic()
            if left <= 0:
                raise TimeoutError(repr(needle) + ' not seen; tail=' + repr(self.buf[-400:]))
            try:
                self.pump(left)
            except EOFError:
                raise EOFError('exited; output=' + repr(self.buf[-2000:]))
        return time.monotonic()
    def send(self, b):
        os.write(self.fd, b)
    def close(self):
        try:
            os.kill(self.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        try:
            os.waitpid(self.pid, 0)
        except ChildProcessError:
            pass

def marker_bytes(s):
    return s.encode('utf-8').decode('unicode_escape').encode('utf-8')

def main():
    mode, marker = sys.argv[1], marker_bytes(sys.argv[2])
    rest = sys.argv[3:]
    script = None
    if mode == 'script':
        script, rest = rest[0], rest[1:]
    cmd = rest[rest.index('--') + 1:]
    s = Session(cmd)
    try:
        t = s.wait_for(marker)
        if mode == 'ready':
            end = time.monotonic() + 10.0
            while True:
                m = re.search(rb'\r(\x1b\[\d+A)?\x1b\[J', s.buf)
                if m and marker in s.buf[m.end():]:
                    t = time.monotonic(); break
                if time.monotonic() > end:
                    raise TimeoutError('no redraw; tail=' + repr(s.buf[-400:]))
                s.pump(end - time.monotonic())
            print(json.dumps({'ready_ms': round((t - s.t0) * 1000, 2)}))
        elif mode == 'prompt':
            print(json.dumps({'prompt_ms': round((t - s.t0) * 1000, 2)}))
        elif mode == 'echo':
            time.sleep(0.5)  # let background loading finish
            s.pump(0.05)
            prefix = b'ls | (filter #(> (:size %) 10240)) | (sort-by :size) | reverse && echo '
            s.send(prefix); time.sleep(0.3); s.pump(0.2)
            lat = []
            for i in range(40):
                ch = bytes([ord('a') + i % 26])
                mark = len(s.buf)
                t1 = time.monotonic(); s.send(ch)
                t2 = s.wait_for(ch, 5.0, mark)
                lat.append((t2 - t1) * 1000)
                time.sleep(0.02); s.pump(0.01)
            print(json.dumps({'echo_ms_median': round(statistics.median(lat), 2),
                              'echo_ms_p95': round(sorted(lat)[int(len(lat) * 0.95) - 1], 2)}))
        elif mode == 'script':
            steps = json.load(open(script))
            for st in steps:
                if 'send' in st:
                    s.send(st['send'].encode('utf-8'))
                if 'resize' in st:
                    # TIOCSWINSZ on the master: the kernel sends SIGWINCH.
                    import fcntl, termios, struct
                    rows, cols = st['resize']
                    fcntl.ioctl(s.fd, termios.TIOCSWINSZ, struct.pack('HHHH', rows, cols, 0, 0))
                if 'sleep' in st:
                    time.sleep(st['sleep'])
                if 'expect' in st:
                    s.wait_for(st['expect'].encode('utf-8'), st.get('timeout', 10.0), st.get('from', 0) if 'from' in st else 0)
            try:
                s.pump(0.2)
            except EOFError:
                pass
            sys.stdout.buffer.write(s.buf)
    finally:
        s.close()

if __name__ == '__main__':
    main()
