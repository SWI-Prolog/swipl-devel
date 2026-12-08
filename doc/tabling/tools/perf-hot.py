#!/usr/bin/env python3
# usage: perf-hot.py perf.data event-substring N [libswipl.so]
# Aggregate the samples of one event per instruction and map them to
# source lines (with the inline chain).  Needs a build with debug info.
import sys, subprocess, collections, re
data, ev, n = sys.argv[1], sys.argv[2], int(sys.argv[3])
lib = sys.argv[4] if len(sys.argv) > 4 else 'build/src/libswipl.so'
out = subprocess.run(['perf','script','-i',data,'-F','event,ip,sym,symoff,dso'],
                     capture_output=True, text=True).stdout
cnt = collections.Counter(); tot = 0
for l in out.splitlines():
    if ev not in l.split(':')[0]: continue
    tot += 1
    m = re.search(r'\s(\S+)\+0x([0-9a-f]+) \((\S+)\)', l)
    if m: cnt[(m.group(1), int(m.group(2),16), m.group(3))] += 1
nm = {}
for l in subprocess.run(['nm','-C','--defined-only',lib],capture_output=True,text=True).stdout.splitlines():
    p = l.split()
    if len(p) >= 3: nm.setdefault(p[2], int(p[0],16))
print(f"total {tot} samples of {ev}")
for (sym,off,dso),c in cnt.most_common(n):
    src = ''
    if dso.endswith('libswipl.so.10.1.18') or 'libswipl' in dso:
        a = nm.get(sym)
        if a is not None:
            r = subprocess.run(['addr2line','-i','-e',lib,hex(a+off)],capture_output=True,text=True).stdout.split()
            src = ' < '.join(x.split('/')[-1] for x in r[:3])
    print(f"{100*c/tot:5.1f}% {c:6d} {sym}+{off:#x} {src}")
