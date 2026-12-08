#!/usr/bin/env python3
"""Attribute callgrind costs to categories.

usage: cgcat.py file.cg [--roots] [--top N]

Each function's exclusive cost is propagated to its callers in proportion
to the inclusive call cost (gprof style) until it reaches a *root*: a
function that has a category.  Roots are the tabling foreign predicates,
the VMIs (build with VMI_FUNCTIONS=ON), GC, etc.  Costs that never reach a
root are reported as 'other'.
"""
import re, sys
from collections import defaultdict

def clean(name):
    name = re.sub(r"'\d+$", "", name)
    name = re.sub(r"\.(isra|part|constprop|cold|lto_priv)\.\d+", "", name)
    name = re.sub(r"\.(isra|part|constprop|cold)$", "", name)
    return name

def parse(path):
    names = {}
    self_cost = defaultdict(int)
    calls = defaultdict(int)            # (caller, callee) -> inclusive
    ncalls = defaultdict(int)           # callee -> number of calls
    fn = None; cfn = None; pending = False
    def ref(s):
        m = re.match(r"\((\d+)\)(?:\s+(.*))?$", s)
        if m:
            if m.group(2) is not None:
                names[m.group(1)] = clean(m.group(2))
            return names[m.group(1)]
        return clean(s)
    for line in open(path):
        line = line.rstrip("\n")
        if not line:
            continue
        c = line[0]
        if c.isdigit() or c in "+-*":
            parts = line.split()
            cost = int(parts[1]) if len(parts) > 1 else 0
            if pending:
                if cfn != fn:
                    calls[(fn, cfn)] += cost
                pending = False
            else:
                self_cost[fn] += cost
        elif line.startswith("fn="):
            fn = ref(line[3:])
        elif line.startswith("cfn="):
            cfn = ref(line[4:])
        elif line.startswith("calls="):
            pending = True
            if cfn != fn:
                ncalls[cfn] += int(line[6:].split()[0])
        elif line.startswith("summary:") or line.startswith("totals:"):
            pass
    return self_cost, calls, ncalls

CATS = [
    # (category, regex on function name), first match wins
    ("variant lookup",   r"^pl_tbl_variant_table|^pl_tbl_existing_variant_table|^pl_tbl_moded_variant_table|^pl_tbl_abstract_table"),
    ("compile trie",     r"^compile_trie(___LD)?$|^trie_discard_nodes$|^pl_trie_gen_compiled|^pl_compile_trie"),
    ("completion",       r"^pl_tbl_leader_complete|^pl_tbl_table_complete_all|^pl_tbl_free_component|^pl_tbl_completed"),
    ("answer insert",    r"^tbl_reset_add_answer|^pl_tbl_wkl_add_answer|^pl_tbl_wkl_mode_add_answer|^pl_tbl_wkl_add_suspension|^pl_tbl_wkl_make_follower"),
    ("worklist",         r"^pl_tbl_pop_worklist|^pl_tbl_wkl_work|^pl_tbl_wkl_negative|^pl_tbl_wkl_done"),
    ("answer return",    r"^instr_T_|^pl_trie_gen|^trie_gen_raw|^pl_tbl_answer|^pl_trie_gen_compiled"),
    ("suspension",       r"^instr_I_RESET|^instr_I_EXITRESET|^pl_shift|^shift$|^pl_reset|^pl_call_continuation|^put_environment|^unify_continuation|^instr_I_CALLCONT|^instr_I_SHIFT|^pl_tbl_wkl_add_suspension"),
    ("other tabling C",  r"^pl_tbl_|^pl_idg_|^pl_tnot|^pl_tbl"),
    ("GC",               r"^garbageCollect$|^growStacks$|^makeMoreStackSpace$"),
    ("atom GC",          r"^pl_garbage_collect_atoms|^pl_agc"),
    ("malloc",           r"^malloc$|^free$|^realloc$|^calloc$|^tc_|^operator new|^operator delete"),
    ("VM",               r"^instr_|^PL_next_solution"),
]
COUNTS = [
    ("variant calls",  r"^pl_tbl_variant_table6"),
    ("new tables",     r"^new_variant_table|^new_answer_trie"),
    ("components",     r"^new_component$"),
    ("add answer",     r"^pl_tbl_wkl_add_answer4|^tbl_reset_add_answer"),
    ("new answers",    r"^new_answer_node|^new_trie_node"),
    ("compile trie",   r"^compile_trie(___LD)?$"),
    ("pop worklist",   r"^pl_tbl_pop_worklist"),
    ("suspensions",    r"^pl_tbl_wkl_add_suspension"),
    ("shift",          r"^shift(___LD)?$|^pl_shift"),
    ("GC",             r"^garbageCollect$"),
]
CATRE = [(c, re.compile(r)) for c, r in CATS]

def category(name):
    for c, r in CATRE:
        if r.search(name):
            return c
    return None

def main():
    args = sys.argv[1:]
    path = args[0]
    top = 0
    if "--top" in args:
        top = int(args[args.index("--top")+1])
    self_cost, calls, ncalls = parse(path)
    total = sum(self_cost.values())
    callers = defaultdict(list)
    for (a, b), v in calls.items():
        callers[b].append((a, v))
    memo = {}
    def dist(f, depth=0, stack=()):
        """distribution {category: fraction} for cost incurred in f"""
        if f in memo:
            return memo[f]
        c = category(f)
        if c:
            return {c: 1.0}
        if depth > 40 or f in stack:
            return {"other": 1.0}
        cl = [(a, v) for a, v in callers.get(f, []) if v > 0]
        tot = sum(v for _, v in cl)
        if tot == 0:
            return {"other": 1.0}
        d = defaultdict(float)
        for a, v in cl:
            for k, x in dist(a, depth+1, stack+(f,)).items():
                d[k] += x*v/tot
        if not stack:
            memo[f] = d
        return d
    cat = defaultdict(float)
    contrib = defaultdict(lambda: defaultdict(float))
    for f, v in self_cost.items():
        for k, x in dist(f).items():
            cat[k] += v*x
            contrib[k][f] += v*x
    print(f"total {total:,}")
    if "--counts" in args:
        for k, pat in COUNTS:
            n = sum(v for f, v in ncalls.items() if re.search(pat, f))
            print(f"#{k:16s} {n:12,}")
    for k, v in sorted(cat.items(), key=lambda kv: -kv[1]):
        print(f"{k:18s} {v/1e6:9.1f}M {100*v/total:5.1f}%")
        if top:
            for f, x in sorted(contrib[k].items(), key=lambda kv: -kv[1])[:top]:
                print(f"    {x/1e6:8.1f}M  {f}")

main()
