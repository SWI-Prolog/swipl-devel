#!/usr/bin/env python3
# usage: lbr-cold.py lib func pkl N -- attribute cold bytes in executed cache lines to source
import sys, subprocess, pickle, collections
lib, func, pkl, N = sys.argv[1], sys.argv[2], sys.argv[3], int(sys.argv[4])
base,size,cnt = pickle.load(open(pkl,'rb'))
dis = subprocess.run(['objdump','-d','--no-show-raw-insn',f'--start-address={base:#x}',f'--stop-address={base+size:#x}',lib],capture_output=True,text=True).stdout
ins=[]
for l in dis.splitlines():
    p=l.strip().split(':',1)
    if len(p)==2 and all(c in '0123456789abcdef' for c in p[0]) and p[0]:
        ins.append(int(p[0],16)-base)
ins.append(size)
hotline=set(i//64 for i in range(size) if cnt[i])
addrs=[]; lens=[]; kinds=[]
for a,b in zip(ins,ins[1:]):
    if a>=size: continue
    executed = cnt[a]>0
    inhot = (a//64) in hotline
    addrs.append(a); lens.append(b-a); kinds.append((executed,inhot))
r=subprocess.run(['addr2line','-i','-e',lib]+[hex(base+a) for a in addrs] ,capture_output=True,text=True).stdout
# addr2line -i prints multiple lines per address; use -a to separate
r=subprocess.run(['addr2line','-a','-i','-e',lib]+[hex(base+a) for a in addrs],capture_output=True,text=True).stdout.splitlines()
locs=[];cur=None
for l in r:
    if l.startswith('0x'):
        if cur is not None: locs.append(cur)
        cur=[]
    else: cur.append(l.split('/')[-1].split(' ')[0])
locs.append(cur)
def key(chain):
    # outermost pl-vmi.c line gives the VMI context, innermost the construct
    vmi=[c for c in chain if c.startswith('pl-vmi.c') or c.startswith('pl-wam.c')]
    return (chain[0] if chain else '?') + ('  <' + vmi[-1] if vmi and vmi[-1]!=chain[0] else '')
cold_hot=collections.Counter(); cold_all=collections.Counter(); hot=collections.Counter()
for a,n,(ex,inhot),ch in zip(addrs,lens,kinds,locs):
    k=key(ch)
    if not ex:
        cold_all[k]+=n
        if inhot: cold_hot[k]+=n
    else: hot[k]+=n
print("cold bytes in executed lines:", sum(cold_hot.values()), " cold total:", sum(cold_all.values()), " hot:", sum(hot.values()))
for k,v in cold_hot.most_common(N): print(f"{v:6d} {k}")
