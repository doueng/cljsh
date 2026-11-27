#!/usr/bin/env python3
"""Reads the screen bytes of test/session/resize.json: the table printed
before the window shrank fills 120 columns, the one after fits in 60."""
import re, sys
text = sys.stdin.buffer.read().decode('utf-8', 'replace')
text = re.sub(r'\x1b\[[0-9;?]*[ -/]*[@-~]|\x1b[=>]|\x1b\][^\x07\x1b]*(\x07|\x1b\\)', '', text)
before, _, after = text.partition('RESIZED')
def widest(part):
    rows = [l for l in part.replace('\r', '').split('\n') if 'aaaa' in l and 'bbbb' in l]
    return max((len(l.rstrip()) for l in rows), default=0)
b, a = widest(before), widest(after)
if not (60 < b <= 120 and 0 < a <= 60):
    sys.exit('resize: table widths %d before and %d after, wanted over 60 then at most 60' % (b, a))
print('resize ok (%d then %d columns)' % (b, a))
