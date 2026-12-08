#!/usr/bin/env python3
# usage: lbr-calls.py lib pkl -- call targets in executed vs never-executed code
import sys, subprocess, pickle, collections, re
lib, pkl = sys.argv[1], sys.argv[2]
base,size,cnt = pickle.load(open(pkl,'rb'))
dis = subprocess.run(['objdump','-d','--no-show-raw-insn',f'--start-address={base:#x}',f'--stop-address={base+size:#x}',lib],capture_output=True,text=True).stdout
cold=collections.Counter(); hot=collections.Counter()
for l in dis.splitlines():
    m=re.match(r'\s*([0-9a-f]+):\s+call\s+\S+\s+<([^>]+)>', l)
    if not m: continue
    a=int(m.group(1),16)-base
    t=re.sub(r'\+0x[0-9a-f]+$','',m.group(2)).replace('@plt','')
    (hot if cnt[a] else cold)[t]+=1
print("never-executed call sites by target (cold sites, executed sites):")
for t,v in cold.most_common(70): print(f"{v:4d} {hot.get(t,0):4d} {t}")
