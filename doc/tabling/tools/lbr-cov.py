#!/usr/bin/env python3
# usage: lbr-cov.py lib func data... -- executed-range coverage of func from LBR samples
import sys, subprocess, re, collections, pickle
lib, func, files = sys.argv[1], sys.argv[2], sys.argv[3:]
size = None
for l in subprocess.run(['nm','-S',lib],capture_output=True,text=True).stdout.splitlines():
    p=l.split()
    if len(p)==4 and p[3]==func: base,size=int(p[0],16),int(p[1],16)
cnt=[0]*size
pat=re.compile(re.escape(func)+r'\+0x([0-9a-f]+)/'+re.escape(func)+r'\+0x([0-9a-f]+)/')
for f in files:
    out=subprocess.Popen(['perf','script','-i',f,'-F','brstacksym'],stdout=subprocess.PIPE,text=True,stderr=subprocess.DEVNULL)
    for l in out.stdout:
        ents=l.split()
        br=[]
        for e in ents:
            parts=e.split('/')
            if len(parts)<2: continue
            br.append((parts[0],parts[1]))
        # br[0] most recent. range executed: to(k+1) .. from(k)
        for k in range(len(br)-1):
            t=br[k+1][1]; fr=br[k][0]
            if t.startswith(func+'+0x') and fr.startswith(func+'+0x'):
                a=int(t.split('+0x')[1],16); b=int(fr.split('+0x')[1],16)
                if 0<=a<=b<size and b-a<4096:
                    for i in range(a,b+1): cnt[i]+=1
pickle.dump((base,size,cnt),open(func+'.pkl','wb'))
ex=sum(1 for c in cnt if c)
print(f"{func}: size {size}, executed bytes {ex} ({100*ex/size:.1f}%)")
lines=[cnt[i:i+64] for i in range(0,size,64)]
hot=[ln for ln in lines if any(ln)]
print(f"lines {len(lines)}, executed lines {len(hot)} = {len(hot)*64/1024:.1f}KB; executed bytes in those {sum(1 for ln in hot for c in ln if c)/1024:.1f}KB")
# weighted: lines needed for 99% of byte-executions
w=sorted((sum(ln) for ln in lines), reverse=True); tot=sum(w); acc=0
for i,v in enumerate(w):
    acc+=v
    if acc>=0.99*tot: print(f"99% of executions in {i+1} lines = {(i+1)*64/1024:.1f}KB"); break
