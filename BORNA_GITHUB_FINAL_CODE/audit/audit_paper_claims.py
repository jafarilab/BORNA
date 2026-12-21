#!/usr/bin/env python3
"""Independent audit of every numerical claim in the revised BORNA manuscript.
Parts A-E use no project code: everything is rebuilt from the definition of the catalogue.
Parts F-G read the result files in BORNA_GITHUB_FINAL_RESULTS and re-derive the clustering statistics."""
import itertools as it, sys
from collections import Counter
from pathlib import Path
import numpy as np, pandas as pd

RES = Path(__file__).resolve().parent.parent / "BORNA_GITHUB_FINAL_RESULTS"
S = ["00", "01", "10", "11"]
checks = []
def check(name, got, want):
    ok = got == want
    checks.append(ok); print(f"[{'OK ' if ok else 'FAIL'}] {name}: {got}" + ("" if ok else f"   (paper says {want})"))

# ---------------- A. graph enumeration
mats = list(it.product((-1, 0, 1), repeat=4))            # (AA, AB, BA, BB): XY = edge X->Y
sw = lambda m: (m[3], m[2], m[1], m[0])
check("A1 labelled signed digraphs 3^4", len(mats), 81)
check("A2 fixed by swap", sum(sw(m) == m for m in mats), 9)
check("A3 non-isomorphic graphs", len({min(m, sw(m)) for m in mats}), 45)
conn = [m for m in mats if m[1] or m[2]]
check("A4 labelled connected", len(conn), 72)
check("A5 connected fixed by swap", sum(sw(m) == m for m in conn), 6)
graphs = sorted({min(m, sw(m)) for m in conn})
check("A6 connected non-isomorphic graphs", len(graphs), 39)
def cls(m):
    AA, AB, BA, BB = [int(x != 0) for x in m]; loops = AA + BB; cross = AB + BA
    if cross == 2: return {0: 2, 1: 5, 2: 7}[loops]
    if loops == 0: return 1
    if loops == 2: return 6
    src_loop = (AB and AA) or (BA and BB)
    return 3 if src_loop else 4
check("A7 graphs per class", [Counter(cls(g) for g in graphs)[c] for c in range(1, 8)], [2, 3, 4, 4, 8, 8, 10])
check("A8 symmetric graphs per class", [sum(1 for g in graphs if cls(g) == c and sw(g) == g) for c in range(1, 8)], [0, 2, 0, 0, 0, 0, 4])

# ---------------- B. networks from the definition (AND/OR of signed literals, constants)
def rules(m, node):                                       # all admissible truth tables for a node
    ins = [("A", m[0]), ("B", m[2])] if node == "A" else [("A", m[1]), ("B", m[3])]
    ins = [(v, s) for v, s in ins if s]
    def lit(v, s, st): x = int(st[0] if v == "A" else st[1]); return x if s > 0 else 1 - x
    if not ins: return [tuple(1 for _ in S), tuple(0 for _ in S)]
    if len(ins) == 1: return [tuple(lit(*ins[0], st) for st in S)]
    return [tuple(int(all(lit(v, s, st) for v, s in ins)) for st in S), tuple(int(any(lit(v, s, st) for v, s in ins)) for st in S)]
def swnet(n): ta, tb = n; f = lambda t: (t[0], t[2], t[1], t[3]); return (f(tb), f(ta))
labelled = {(ta, tb) for m in conn for ta in rules(m, "A") for tb in rules(m, "B")}
check("B1 labelled connected networks", len(labelled), 180)
check("B2 fixed by swap", sum(swnet(n) == n for n in labelled), 10)
nets = sorted({min(n, swnet(n)) for n in labelled})
check("B3 networks up to relabelling", len(nets), 95)
def graph_of(n):
    ta, tb = n; out = []
    for t, pairs in ((ta, [(0, 2), (1, 3)]), (tb, [(0, 2), (1, 3)])): pass
    def infl(t, var):
        pr = [(0, 2), (1, 3)] if var == "A" else [(0, 1), (2, 3)]; d = [t[h] - t[l] for l, h in pr]
        return 0 if not any(d) else (1 if min(d) >= 0 else (-1 if max(d) <= 0 else 2))
    return (infl(ta, "A"), infl(tb, "A"), infl(ta, "B"), infl(tb, "B"))   # AA, AB, BA, BB
per = Counter(cls(graph_of(n)) for n in nets)
check("B4 networks per class", [per[c] for c in range(1, 8)], [4, 3, 4, 16, 16, 16, 36])
# B5: the catalogue = all sign-definite networks with every edge essential and a cross-edge
allnets = {(ta, tb) for ta in it.product((0, 1), repeat=4) for tb in it.product((0, 1), repeat=4)}
unate = {n for n in allnets if 2 not in graph_of(n) and (graph_of(n)[1] or graph_of(n)[2])}
check("B5 catalogue equals all sign-definite connected networks", labelled == unate, True)
dual = lambda n: tuple(tuple(1 - t[3 - i] for i in range(4)) for t in n)
check("B6 classes if 0/1 mirrors are merged", len({min(n, swnet(n), dual(n), swnet(dual(n))) for n in labelled}), 53)

# ---------------- C. attractors
def F(n): return {s: f"{n[0][i]}{n[1][i]}" for i, s in enumerate(S)}
def sync_att(f):
    out = set()
    for s in S:
        seen, x = [], s
        while x not in seen: seen.append(x); x = f[x]
        out.add(frozenset(seen[seen.index(x):]))
    return frozenset(out)
def async_att(f):
    succ = {s: {f[s][0] + s[1], s[0] + f[s][1]} for s in S}; reach = {}
    for s in S:
        r, st = {s}, [s]
        while st:
            u = st.pop()
            for v in succ[u]:
                if v not in r: r.add(v); st.append(v)
        reach[s] = r
    return frozenset(frozenset(reach[s]) for s in S if all(s in reach[t] for t in reach[s]))
def typ(c):
    fp = sum(len(a) == 1 for a in c); cy = len(c) - fp
    return "mixed" if fp and cy else ("cyc" if cy else ("fp1" if fp == 1 else "fpN"))
def canon(c):
    k = lambda c: sorted(sorted(a) for a in c); s2 = frozenset(frozenset(x[::-1] for x in a) for a in c)
    return str(min(k(c), k(s2)))
def parts(s):
    s = list(s)
    if not s: yield []; return
    for p in parts(s[1:]):
        yield [[s[0]]] + p
        for i in range(len(p)): yield p[:i] + [[s[0]] + p[i]] + p[i + 1:]
allc = {frozenset(frozenset(b) for b in p) for r in range(1, 5) for sub in it.combinations(S, r) for p in parts(sub)}
check("C1 labelled attractor configurations", len(allc), 51)
check("C2 configurations up to relabelling", len({canon(c) for c in allc}), 35)
SY = [sync_att(F(n)) for n in nets]; AS = [async_att(F(n)) for n in nets]
check("C3 sync configurations realised", len({canon(c) for c in SY}), 27)
check("C4 async configurations realised", len({canon(c) for c in AS}), 20)
ts = Counter(map(typ, SY)); ta = Counter(map(typ, AS))
check("C5 sync types (single FP, multi FP, cyclic, mixed)", [ts["fp1"], ts["fpN"], ts["cyc"], ts["mixed"]], [24, 24, 30, 17])
check("C6 async types", [ta["fp1"], ta["fpN"], ta["cyc"], ta["mixed"]], [31, 26, 30, 8])
na = Counter(len(c) for c in AS); check("C7 async networks with 1/2/3 attractors", [na[1], na[2], na[3]], [61, 27, 7])
check("C8 async: fixed point present", sum(any(len(a) == 1 for a in c) for c in AS), 65)
check("C9 async: non-singleton component present", sum(any(len(a) > 1 for a in c) for c in AS), 38)
ml = Counter(max(len(a) for a in c) for c in AS); check("C10 async max attractor size 1/2/3/4", [ml[1], ml[2], ml[3], ml[4]], [57, 20, 3, 15])
cross = Counter((typ(a), typ(b)) for a, b in zip(SY, AS))
check("C11 sync single FP -> async single FP", cross[("fp1", "fp1")], 24)
check("C12 sync multi FP -> async multi FP", cross[("fpN", "fpN")], 24)
check("C13 sync cyclic -> async cyclic", cross[("cyc", "cyc")], 30)
check("C14 sync mixed -> async mixed / multi FP / single FP", [cross[("mixed", "mixed")], cross[("mixed", "fpN")], cross[("mixed", "fp1")]], [8, 2, 7])
check("C15 no network without a sync cycle gains an async cyclic component", sum(1 for a, b in zip(SY, AS) if typ(a) in ("fp1", "fpN") and typ(b) in ("cyc", "mixed")), 0)
check("C16 fixed points identical under both schemes (all networks)", all({a for a in x if len(a) == 1} == {a for a in y if len(a) == 1} for x, y in zip(SY, AS)), True)

# ---------------- F. data files agree with the independent catalogue and with the research code
sy = pd.read_csv(RES / "borna_final_sync_features_95.csv", encoding="utf-8-sig")
asy = pd.read_csv(RES / "borna_final_async_features_95.csv", encoding="utf-8-sig")
tt = pd.read_csv(RES / "borna_final_sync_truth_table_95.csv", dtype=str, encoding="utf-8-sig")
filenets = set()
for nid, g in tt.groupby("network_id"):
    m = dict(zip(g["start_state"], g["sync_next_state"])); n = (tuple(int(m[s][0]) for s in S), tuple(int(m[s][1]) for s in S)); filenets.add(min(n, swnet(n)))
check("F1 truth-table file holds exactly the 95 independent networks", filenets == set(nets), True)
meta = {"network_id", "class", "graph_in_class", "graph_global_id", "edge_AA", "edge_AB", "edge_BA", "edge_BB"}
def retained(df): n = df.select_dtypes("number").drop(columns=[c for c in meta if c in df.columns]); return n.loc[:, n.nunique() > 1]
check("F4 sync features computed / retained", [sy.select_dtypes("number").shape[1] - 4, retained(sy).shape[1]], [22, 20])
check("F5 async features computed / retained", [asy.select_dtypes("number").shape[1] - 4, retained(asy).shape[1]], [41, 38])

# ---------------- G. clustering re-derived
from sklearn.cluster import KMeans
from sklearn.metrics import silhouette_score, adjusted_rand_score
from sklearn.decomposition import PCA
def scale(df):
    x = retained(df); med = x.median(); iqr = (x.quantile(.75) - x.quantile(.25)).replace(0, 1.0); return ((x - med) / iqr).to_numpy(float), list(x.columns)
out = {}
for name, df, col, want in [("sync", sy, ["Single fixed point", "Multiple fixed points", "Cyclic only", "Mixed (fixed point + cycle)"], [[0, 15, 0, 8], [24, 0, 4, 0], [0, 0, 26, 0], [0, 9, 0, 9]]),
                            ("async", asy, ["Single fixed point", "Multiple fixed points", "Cyclic only", "Mixed (fixed point + cycle)"], [[0, 26, 0, 0], [0, 0, 15, 8], [31, 0, 0, 0], [0, 0, 15, 0]])]:
    X, feats = scale(df); lab = KMeans(4, random_state=42, n_init=20).fit_predict(X)
    tab = [[int(((lab == k) & (df["Attractor_Type"] == c)).sum()) for c in col] for k in range(4)]
    check(f"G1 {name} cluster x type table", tab, want)
    sil = {k: round(float(silhouette_score(X, KMeans(k, random_state=42, n_init=20).fit_predict(X))), 3) for k in range(2, 9)}
    out[name] = (X, feats, lab, sil); print(f"      {name} silhouette:", sil)
    aris = [adjusted_rand_score(lab, KMeans(4, random_state=s, n_init=20).fit_predict(X)) for s in range(50)]
    print(f"      {name} K=4 stability over 50 other seeds: min ARI {min(aris):.3f}, share identical {np.mean(np.array(aris) > 0.999):.2f}")
    print(f"      {name} distinct feature vectors among 95 networks: {len({tuple(np.round(r, 9)) for r in X})}")
check("G2 sync silhouette K=2..8 as in S3", list(out["sync"][3].values()), [0.363, 0.381, 0.442, 0.482, 0.506, 0.507, 0.526])
check("G3 async silhouette K=2..8 as in S3", list(out["async"][3].values()), [0.420, 0.439, 0.479, 0.511, 0.562, 0.571, 0.576])
X, feats, lab, _ = out["sync"]; p = PCA(2, random_state=42).fit(X)
for i in (0, 1):
    o = np.argsort(-np.abs(p.components_[i]))[:4]; print(f"      sync PC{i+1} ({100*p.explained_variance_ratio_[i]:.1f}% var) top loadings:", [(feats[j], round(float(p.components_[i][j]), 2)) for j in o])
d = sy.assign(cl=lab + 1); cc = d[d["cl"].isin([1, 4])]
print("      sync clusters 1 vs 4, feature means:"); print(cc.groupby("cl")[["Number of Attractors", "Number of Fixed Points", "Number of Limit Cycles", "Max Basin Size", "Basin Size Variance", "Maximum Transient Length", "Garden of Eden Count"]].mean().round(2).to_string())
print(f"\n{sum(checks)} of {len(checks)} checks passed")
