#!/usr/bin/env python3
"""Closing the pane (SIGHUP) or SIGTERM ends cljsh and every job it started:
a background job, a stopped one and the one in the foreground
(verify/quint/jobs.qnt, hangup). Run from the project root by ./check.sh."""
import importlib.util, os, signal, subprocess, sys, time

spec = importlib.util.spec_from_file_location('ptydrv', 'bench/pty.py')
ptydrv = importlib.util.module_from_spec(spec); spec.loader.exec_module(ptydrv)
MARK = '\u00a0  '.encode()

def sleeps(tag):
    out = subprocess.run(['ps', '-eo', 'pid,args'], capture_output=True, text=True).stdout
    return [int(l.split()[0]) for l in out.splitlines() if l.rstrip().endswith('sleep ' + tag)]

def run(how, tag):
    s = ptydrv.Session(['bb', '-cp', 'src', '-m', 'cljsh.main'])
    try:
        s.wait_for(MARK); time.sleep(0.8)
        s.send(('sleep %s &\r' % tag).encode()); s.wait_for(b'[1] ', 10)
        s.send(('sleep %s\r' % tag).encode()); time.sleep(0.8)
        s.send(b'\x1a'); s.wait_for(b'stopped', 10)
        s.send(('sleep %s\r' % tag).encode()); time.sleep(0.8)
        before = sleeps(tag)
        if len(before) != 3:
            sys.exit('%s: wanted 3 jobs, saw %r' % (how, before))
        if how == 'hangup':
            os.close(s.fd)
        else:
            os.kill(s.pid, signal.SIGTERM)
        end = time.monotonic() + 5
        while time.monotonic() < end and os.waitpid(s.pid, os.WNOHANG)[0] == 0:
            time.sleep(0.05)
        time.sleep(0.3)
        left = sleeps(tag)
        for p in left:
            os.kill(p, signal.SIGKILL)
        if left:
            sys.exit('%s: jobs outlived the shell: %r' % (how, left))
    finally:
        try: os.kill(s.pid, signal.SIGKILL)
        except ProcessLookupError: pass
        try: os.waitpid(s.pid, 0)
        except ChildProcessError: pass

run('hangup', '311')
run('SIGTERM', '312')
print('hangup ok')
