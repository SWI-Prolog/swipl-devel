#!/usr/bin/env python3
"""Check which deterministic foreign kernel predicates may be called as
light predicates (I_CALLLIGHT, see ../light-calls.md).

For each det, non-transparent PRED_DEF in src/ it searches the call graph
for a path from its C function to a forbidden function: calling Prolog,
handling signals, printing messages, stream or system I/O, waiting,
exiting, indirect calls, or reading the environment frame or context
module.  Predicates tagged PL_FA_LIGHT are marked `L`; such a predicate
must report OK.

The call graph comes from GCC's -fcallgraph-info.  Create it with

    mkdir build.cg && cd build.cg
    cmake -G Ninja -DCMAKE_BUILD_TYPE=Release \
          -DCMAKE_C_FLAGS=-fcallgraph-info -DSWIPL_PACKAGES=OFF ..
    ninja swiplobjs

Usage (from the source root):

    doc/vm/tools/light-check.py [--build DIR] [--safe FILE] [--pred Name/Arity]

--build defaults to build.cg and --safe to light-safe.txt next to this
script.  That file lists reviewed exceptions:

    fn            do not follow calls into fn
    a->b          do not follow the call from a to b
    !fn           fn is not forbidden itself; its callees are checked
    a->b ? REGEX  as a->b, but reject a predicate if a function it
                  reaches has a body that matches REGEX
"""
import re, glob, sys, collections, os
HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, '..', '..', '..'))
args = sys.argv[1:]
def opt(name, default=None):
    return args[args.index(name)+1] if name in args else default
build = opt('--build', os.path.join(ROOT, 'build.cg'))
CI = os.path.join(build, 'src/CMakeFiles/swiplobjs.dir')
safe_file = opt('--safe', os.path.join(HERE, 'light-safe.txt'))
only = opt('--pred')
if not glob.glob(CI + '/**/*.ci', recursive=True):
    sys.exit(f'No call graph (*.ci) in {CI}; see the header of this script')

def bare(t):
    t = t.split(':')[-1]
    t = re.sub(r'___LD$', '', t)
    t = re.sub(r'\.(constprop|isra|part|cold|lto_priv)\.\d+$', '', t)
    t = re.sub(r'\.(constprop|isra|part|cold)\.\d+', '', t)
    return t

edges = collections.defaultdict(set)
for f in glob.glob(CI + '/**/*.ci', recursive=True):
    for m in re.finditer(r'edge: \{ sourcename: "([^"]+)" targetname: "([^"]+)"', open(f).read()):
        edges[bare(m.group(1))].add(bare(m.group(2)))

FORBIDDEN = {
  'callProlog': 'calls Prolog', 'PL_next_solution': 'calls Prolog',
  'PL_open_query': 'calls Prolog', 'PL_call_predicate': 'calls Prolog',
  'PL_call': 'calls Prolog', 'PL_handle_signals': 'signals',
  'handleSignals': 'signals', 'printMessage': 'message',
  'printMessagev': 'message', 'pthread_cond_wait': 'waits',
  'pthread_cond_timedwait': 'waits', 'nanosleep': 'waits', 'usleep': 'waits',
  'Pause': 'waits', 'poll': 'waits', 'select': 'waits', 'read': 'I/O',
  'S__fillbuf': 'stream I/O', 'S__flushbuf': 'stream I/O', 'Sflush': 'stream I/O',
  'Slock': 'stream I/O', 'Sclose': 'stream I/O', 'Sopen_file': 'stream I/O',
  '__indirect_call': 'indirect call', 'PL_context': 'frame',
  'PL_strip_module': 'frame (context module)', 'contextModule': 'frame',
  'PL_unify_frame': 'frame',
  'write': 'I/O', 'fwrite': 'I/O', 'putchar': 'I/O', 'tputs': 'I/O',
  'fflush': 'I/O', 'open': 'I/O', 'fopen': 'I/O', 'dlopen': 'runs foreign code',
  'dlclose': 'runs foreign code', 'system': 'waits', 'fork': 'process',
  'waitpid': 'waits', 'sleep': 'waits', 'ioctl': 'I/O', 'tcsetattr': 'I/O',
  'exit': 'exits', 'pthread_exit': 'exits', 'PL_thread_exit': 'exits',
  'longjmp': 'non-local exit', 'siglongjmp': 'non-local exit',
}
# functions whose body reads the environment frame (incl. PRED_IMPL bodies)
src = {}
bodies = {}
FRAME_PREDS = set()
for f in glob.glob(ROOT+'/src/*.c') + glob.glob(ROOT+'/src/os/*.c'):
    s = open(f, errors='replace').read()
    for m in re.finditer(r'^([A-Za-z_]\w*)\((?:DECL_LD)?[^;{]*?\)\s*\n\{(.*?)\n\}\n', s, re.M|re.S):
        bodies[m.group(1)] = bodies.get(m.group(1), '') + m.group(2)
    for m in re.finditer(r'^PRED_IMPL\("(?:[^"\\]|\\.)*",\s*(\d+),\s*(\w+),[^)]*\)\s*\n\{(.*?)\n\}\n', s, re.M|re.S):
        fn = f'pl_{m.group(2)}{m.group(1)}_va'
        bodies[fn] = m.group(3)
        if re.search(r'\benvironment_frame\b|LD->environment\b|PL__ctx|CTX_|PL_context\(', m.group(3)):
            FRAME_PREDS.add(fn)
        if re.search(r'\benvironment_frame\b|LD->environment\b', m.group(2)):
            FORBIDDEN.setdefault(m.group(1), 'reads environment frame')

safe = set()                       # 'fn' or 'from->to'
exempt = set()                     # '!fn': not forbidden, traverse
guards = []                        # (regex, cut): cut only if no reachable body matches
if safe_file:
    for l in open(safe_file):
        l = l.split('#')[0].strip()
        if '?' in l:
            l, tok = [x.strip() for x in l.split('?', 1)]
            guards.append((tok, l))
        if l.startswith('!'): exempt.add(l[1:])
        elif l: safe.add(l)

preds = []
for f in sorted(glob.glob(ROOT+'/src/*.c') + glob.glob(ROOT+'/src/os/*.c')):
    s = open(f, errors='replace').read()
    for m in re.finditer(r'PRED_DEF\("((?:[^"\\]|\\.)*)",\s*(\d+),\s*(\w+),\s*([\w|]+)\)', s):
        name, ar, fn, flags = m.groups()
        if re.search(r'NONDETERMINISTIC|TRANSPARENT|META', flags):
            continue
        preds.append((name.replace('\\\\','\\'), int(ar), f'pl_{fn}{ar}_va', flags, os.path.basename(f)))

def search(start):
    parent = {start: None}
    q = collections.deque([start])
    while q:
        n = q.popleft()
        if n != start and n in FORBIDDEN and n not in safe and n not in exempt:
            path = [n]
            while parent[path[-1]] is not None: path.append(parent[path[-1]])
            return FORBIDDEN[n], list(reversed(path))
        for c in edges.get(n, ()):
            if c in parent or c in safe or f'{n}->{c}' in safe: continue
            parent[c] = n; q.append(c)
    for tok, cut in guards:
        cutfrom = cut.split('->')[0]
        if cutfrom in parent:
            for fn in parent:
                if fn != cutfrom and re.search(tok, bodies.get(fn, '')):
                    path = [fn]
                    while parent[path[-1]] is not None: path.append(parent[path[-1]])
                    return f'uses {tok} ({cut})', list(reversed(path))
    return None, None

failed = []
for name, ar, fn, flags, f in preds:
    pi = f'{name}/{ar}'
    if only and pi != only: continue
    if fn not in edges and fn not in FORBIDDEN:
        print(f'{"?":4} {pi:28} {f:14} (no call graph for {fn})'); continue
    why, path = search(fn)
    if not why and fn in FRAME_PREDS:
        why, path = 'uses frame or control context in body', [fn]
    light = 'L' if 'LIGHT' in flags else ' '
    if why:
        print(f'NO {light} {pi:28} {f:14} {why}: {" > ".join(path[1:])}')
        if light == 'L': failed.append(pi)
    else:   print(f'OK {light} {pi:28} {f:14}')

if failed:
    sys.exit('Light predicates that fail the check: ' + ' '.join(failed))
