#!/usr/bin/env python3
"""BORNA visual catalogue in one uniform, code-drawn format.
Usage: python make_catalogue.py 1        (one class)
       python make_catalogue.py 1 2 3    (several classes -> one PDF per class)
Every panel is drawn from borna_final_95_network_catalogue.csv, so drawings cannot disagree with the data."""
import sys
from pathlib import Path
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.backends.backend_pdf import PdfPages
from matplotlib.patches import Circle, FancyArrowPatch, FancyBboxPatch, Rectangle
from matplotlib.path import Path as MP
import pandas as pd

HERE = Path(__file__).resolve().parent
NAVY, GREEN, RED, INK, ATT, GREY = "#1f2d5a", "#1a9850", "#d62728", "#1b1f33", "#cfe0f7", "#8a8f9c"
S = ["00", "01", "10", "11"]
CLASS_TITLE = {1: "one cross-edge, no self-loops", 2: "two cross-edges, no self-loops", 3: "one cross-edge, self-loop on the source",
               4: "one cross-edge, self-loop on the target", 5: "two cross-edges, one self-loop", 6: "one cross-edge, two self-loops",
               7: "two cross-edges, two self-loops"}
plt.rcParams["font.family"] = "DejaVu Sans"

def ev(rule, s):
    e = rule.split("=", 1)[1].replace("!", " not ").replace("&", " and ").replace("|", " or ")
    return int(eval(e, {}, {"A": bool(int(s[0])), "B": bool(int(s[1]))}))
def pretty(rule):
    lhs, rhs = rule.replace("'", "").split("=", 1)
    for op, word in (("&", "AND"), ("|", "OR")):
        if op in rhs:                                    # write the A term first, as in the manuscript
            terms = sorted((t.strip() for t in rhs.split(op)), key=lambda t: t.lstrip("!"))
            return f"{lhs.strip()} = {f' {word} '.join(terms)}"
    return f"{lhs.strip()} = {rhs.strip()}"

# ---------------------------------------------------------------- signed graph
def reg_edge(ax, verts, codes, sign):
    style = "-|>,head_length=0.6,head_width=0.3" if sign > 0 else "|-|,widthA=0,widthB=0.6"
    ax.add_patch(FancyArrowPatch(path=MP(verts, codes), arrowstyle=style, mutation_scale=11, color=GREEN if sign > 0 else RED, lw=1.6, zorder=2))
def draw_graph(ax, e, labels=True):
    ax.set_xlim(-1.0, 3.0); ax.set_ylim(-1.0, 1.35); ax.set_aspect("equal"); ax.axis("off")
    M, C3, C4 = MP.MOVETO, MP.CURVE3, MP.CURVE4; r = 0.3
    g = lambda sign: 0.13 if sign < 0 else 0.0           # an inhibition bar stops short of the node
    for x, key in ((0, "AA"), (2, "BB")):
        if e[key]: reg_edge(ax, [(x - 0.16, 0.27), (x - 0.7, 1.15), (x + 0.7, 1.15), (x + 0.19 + g(e[key]) * 0.4, 0.31 + g(e[key]))], [M, C4, C4, C4], e[key])
    both = e["AB"] and e["BA"]
    if e["AB"]: reg_edge(ax, [(0.28, 0.13 if both else 0), (1.0, 0.6 if both else 0), (1.70 - g(e["AB"]), (0.15 + g(e["AB"]) * 0.5) if both else 0)], [M, C3, C3], e["AB"])
    if e["BA"]: reg_edge(ax, [(1.72, -0.13 if both else 0), (1.0, -0.6 if both else 0), (0.30 + g(e["BA"]), (-0.15 - g(e["BA"]) * 0.5) if both else 0)], [M, C3, C3], e["BA"])
    for x, lab in ((0, "A"), (2, "B")):
        ax.add_patch(Circle((x, 0), r, fc="white", ec=INK, lw=1.5, zorder=3))
        if labels: ax.text(x, 0, lab, ha="center", va="center", fontsize=10.5, color=INK, zorder=4)

# ---------------------------------------------------------------- Boolean network (graph + logic)
def wire(ax, pts, sign):
    """Right-angled wire through pts; ends in an arrowhead (activation) or a bar (inhibition)."""
    col = GREEN if sign > 0 else RED
    (x0, y0), (x1, y1) = pts[-2], pts[-1]
    L = ((x1 - x0) ** 2 + (y1 - y0) ** 2) ** 0.5; ux, uy = (x1 - x0) / L, (y1 - y0) / L
    if sign > 0:
        tip = (x1, y1); base = (x1 - ux * 0.24, y1 - uy * 0.24); end = base
        ax.add_patch(plt.Polygon([tip, (base[0] - uy * 0.11, base[1] + ux * 0.11), (base[0] + uy * 0.11, base[1] - ux * 0.11)], closed=True, fc=col, ec=col, zorder=4))
    else:
        end = (x1 - ux * 0.10, y1 - uy * 0.10)
        ax.plot([end[0] - uy * 0.21, end[0] + uy * 0.21], [end[1] + ux * 0.21, end[1] - ux * 0.21], color=col, lw=1.6, solid_capstyle="butt", zorder=4)
    xs = [q[0] for q in pts[:-1]] + [end[0]]; ys = [q[1] for q in pts[:-1]] + [end[1]]
    ax.plot(xs, ys, color=col, lw=1.6, solid_joinstyle="miter", solid_capstyle="butt", zorder=2)

def gate(ax, x, kind):
    """AND gate (flat top, round bottom) or OR gate (curved top, pointed bottom) above a node."""
    top, bot, w = 1.22, 0.56, 0.27
    if kind == "AND":
        v = [(x - w, top), (x - w, bot + 0.27), (x - w, bot), (x, bot), (x + w, bot), (x + w, bot + 0.27), (x + w, top), (x - w, top)]
        c = [MP.MOVETO, MP.LINETO, MP.CURVE3, MP.CURVE3, MP.CURVE3, MP.CURVE3, MP.LINETO, MP.CLOSEPOLY]
    else:
        v = [(x - w, top), (x, top - 0.17), (x + w, top), (x + w, bot + 0.38), (x + 0.2, bot + 0.1), (x, bot - 0.08),
             (x - 0.2, bot + 0.1), (x - w, bot + 0.38), (x - w, top)]
        c = [MP.MOVETO, MP.CURVE3, MP.CURVE3, MP.LINETO, MP.CURVE3, MP.CURVE3, MP.CURVE3, MP.CURVE3, MP.LINETO]
    ax.add_patch(matplotlib.patches.PathPatch(MP(v, c), fc="white", ec=INK, lw=1.5, zorder=3))
    for dx in (-0.12, 0.12):                             # two input pins
        ax.plot([x + dx, x + dx], [top - (0.08 if kind == "OR" else 0), PIN], color=INK, lw=1.5, zorder=3)
    ax.plot([x, x], [0.3, bot - (0.06 if kind == "OR" else 0)], color=INK, lw=1.5, zorder=3)   # output to the node
PIN = 1.36

def draw_bn(ax, e, n, tall=None):
    """Boolean network drawn as a wiring diagram with right-angled wires.
    No input: constant node (cross-hatched = 1, dot = 0). One input: the wire enters the node
    directly. Two inputs: the wires enter an AND or OR gate drawn above the node; the outer
    pin is the node's own self-loop and the inner pin is the input from the other node."""
    kA = (e["AA"] != 0) + (e["BA"] != 0); kB = (e["BB"] != 0) + (e["AB"] != 0)
    gA, gB = kA == 2, kB == 2
    tall = (gA or gB) if tall is None else tall
    ax.set_xlim(-1.0, 3.0); ax.set_ylim(-1.0, 2.2 if tall else 1.35); ax.set_aspect("equal"); ax.axis("off")
    r, H, TOP, MID = 0.3, 0.78, 1.95, 1.62
    # ---- cross-edges
    if e["AB"] and e["BA"] and not gA and not gB:        # both enter nodes directly: over and under
        wire(ax, [(0, r), (0, H), (2, H), (2, r)], e["AB"]); wire(ax, [(2, -r), (2, -H), (0, -H), (0, -r)], e["BA"])
    else:
        straight_into_A = e["BA"] and not gA; straight_into_B = e["AB"] and not gB
        if straight_into_B: wire(ax, [(r, 0), (2 - r, 0)], e["AB"])
        if straight_into_A: wire(ax, [(2 - r, 0), (r, 0)], e["BA"])
        if e["AB"] and gB:                               # A -> inner pin of B's gate, along the top
            start = [(0, r), (0, TOP)] if straight_into_A else [(r, 0), (0.85, 0), (0.85, TOP)]
            wire(ax, start + [(2 - 0.12, TOP), (2 - 0.12, PIN)], e["AB"])
        if e["BA"] and gA:                               # B -> inner pin of A's gate, one level lower
            col = GREEN if e["BA"] > 0 else RED
            start = [(2, r), (2, MID)] if straight_into_B else [(2 - r, 0), (1.15, 0), (1.15, MID)]
            if e["AB"] and gB and not straight_into_A:   # crosses the A->B wire at x = 0.85: draw a hop
                ax.plot([q[0] for q in start] + [0.97], [q[1] for q in start] + [MID], color=col, lw=1.6, solid_joinstyle="miter", zorder=2)
                ax.add_patch(matplotlib.patches.PathPatch(MP([(0.97, MID), (0.97, MID + 0.17), (0.73, MID + 0.17), (0.73, MID)], [MP.MOVETO, MP.CURVE4, MP.CURVE4, MP.CURVE4]), fc="none", ec=col, lw=1.6, zorder=2))
                wire(ax, [(0.73, MID), (0.12, MID), (0.12, PIN)], e["BA"])
            else:
                wire(ax, start + [(0.12, MID), (0.12, PIN)], e["BA"])
    # ---- self-loops
    if e["AA"]:
        wire(ax, [(-r, 0), (-0.8, 0), (-0.8, TOP), (-0.12, TOP), (-0.12, PIN)] if gA else [(-r, 0), (-0.8, 0), (-0.8, H), (0, H), (0, r)], e["AA"])
    if e["BB"]:
        wire(ax, [(2 + r, 0), (2.8, 0), (2.8, TOP), (2.12, TOP), (2.12, PIN)] if gB else [(2 + r, 0), (2.8, 0), (2.8, H), (2, H), (2, r)], e["BB"])
    # ---- gates and nodes
    if gA: gate(ax, 0, n["gate_A"])
    if gB: gate(ax, 2, n["gate_B"])
    for x, k, rule in ((0, kA, n["rule_A"]), (2, kB, n["rule_B"])):
        const = rule.split("=", 1)[1].strip()
        ax.add_patch(Circle((x, 0), r, fc="white", ec=INK, lw=1.5, hatch="xxxxx" if (k == 0 and const == "1") else None, zorder=3))
        if k == 0 and const == "0": ax.add_patch(Circle((x, 0), 0.075, fc=INK, ec=INK, zorder=3.5))

# ---------------------------------------------------------------- STG
POS = {"00": (0, 1), "01": (1.7, 1), "10": (0, 0), "11": (1.7, 0)}
BW, BH = 0.5, 0.34
def sync_edges(F): return [(s, F[s]) for s in S]
def async_edges(F):
    E = []
    for s in S: E += [(s, F[s][0] + s[1]), (s, s[0] + F[s][1])]
    return sorted(set(E))
def attractors(E):
    succ = {s: {t for u, t in E if u == s} for s in S}; reach = {}
    for s in S:
        r, st = {s}, [s]
        while st:
            u = st.pop()
            for v in succ[u]:
                if v not in r: r.add(v); st.append(v)
        reach[s] = r
    return {s for s in S if all(s in reach[t] for t in reach[s])}
def draw_stg(ax, E):
    att = attractors(E)
    ax.set_xlim(-0.85, 2.55); ax.set_ylim(-0.72, 1.72); ax.set_aspect("equal"); ax.axis("off")
    for s, (x, y) in POS.items():
        ax.add_patch(FancyBboxPatch((x - BW / 2, y - BH / 2), BW, BH, boxstyle="round,pad=0,rounding_size=0.06", fc=ATT if s in att else "white", ec=NAVY, lw=1.2, zorder=3))
        ax.text(x, y, s, ha="center", va="center", fontsize=9, color=INK, zorder=4)
    es = set(E); kw = dict(arrowstyle="-|>,head_length=0.5,head_width=0.25", mutation_scale=10, color=INK, lw=1.0, zorder=2, shrinkA=0, shrinkB=0)
    for (s, t) in E:
        (x1, y1), (x2, y2) = POS[s], POS[t]
        if s == t:                                       # self-loop: a small loop on the outer corner
            sx = -1 if x1 == 0 else 1; sy = 1 if y1 == 1 else -1
            a = (x1 + sx * 0.1, y1 + sy * BH / 2); b = (x1 + sx * BW / 2, y1 + sy * 0.05)
            path = MP([a, (x1 + sx * 0.10, y1 + sy * 0.80), (x1 + sx * 0.95, y1 + sy * 0.62), b], [MP.MOVETO, MP.CURVE4, MP.CURVE4, MP.CURVE4])
            ax.add_patch(FancyArrowPatch(path=path, **kw)); continue
        dx, dy = x2 - x1, y2 - y1; L = (dx * dx + dy * dy) ** 0.5; ux, uy = dx / L, dy / L
        off = 0.07 if (t, s) in es else 0.0; nx, ny = -uy * off, ux * off
        def ex(x, y, ux, uy):
            k = min((BW / 2) / abs(ux) if ux else 9, (BH / 2) / abs(uy) if uy else 9); return x + ux * k, y + uy * k
        a = ex(x1, y1, ux, uy); b = ex(x2, y2, -ux, -uy)
        ax.add_patch(FancyArrowPatch((a[0] + nx, a[1] + ny), (b[0] + nx, b[1] + ny), **kw))

# ---------------------------------------------------------------- page layout
def build(cls):
    cat = pd.read_csv(HERE / "borna_final_95_network_catalogue.csv", encoding="utf-8-sig")
    d = cat[cat["class"] == cls].sort_values(["graph_in_class", "network_id"]).reset_index(drop=True)
    d["bn"] = d.groupby("graph_in_class").cumcount() + 1
    rows = d.to_dict("records"); per_page = 6
    out = HERE / f"BORNA_catalogue_class{cls}.pdf"
    with PdfPages(out) as pdf:
        pages = [rows[i:i + per_page] for i in range(0, len(rows), per_page)]
        for pi, chunk in enumerate(pages):
            fig = plt.figure(figsize=(8.27, 11.69))
            fig.add_artist(Rectangle((0.05, 0.945), 0.90, 0.032, fc=NAVY, ec="none", transform=fig.transFigure))
            fig.text(0.5, 0.961, f"CLASS {cls}   ·   {CLASS_TITLE[cls]}", ha="center", va="center", color="white", fontsize=12.5, weight="bold")
            for x, t in ((0.135, "Signed graph"), (0.315, "Boolean network"), (0.46, "Update rules"), (0.655, "Synchronous STG"), (0.855, "Asynchronous STG")):
                fig.text(x, 0.928, t, ha="center", va="center", fontsize=9, color=NAVY, weight="bold")
            fig.add_artist(plt.Line2D([0.05, 0.95], [0.917, 0.917], color=NAVY, lw=0.8))
            rh = 0.142
            for k, n in enumerate(chunk):
                y0 = 0.917 - (k + 1) * rh
                e = {x: int(n[f"edge_{x}"]) for x in ("AA", "AB", "BA", "BB")}
                F = {s: f"{ev(n['rule_A'], s)}{ev(n['rule_B'], s)}" for s in S}
                fig.text(0.055, y0 + rh - 0.016, f"C{cls}-G{n['graph_in_class']}-BN{n['bn']}", fontsize=9.5, weight="bold", color=INK, va="center")
                fig.text(0.945, y0 + rh - 0.016, f"N{n['network_id']}", fontsize=7.5, color=GREY, va="center", ha="right")
                draw_graph(fig.add_axes([0.045, y0 + 0.008, 0.18, rh - 0.03]), e)
                draw_bn(fig.add_axes([0.225, y0 + 0.004, 0.18, rh - 0.022]), e, n)
                fig.text(0.46, y0 + rh * 0.60, pretty(n["rule_A"]), ha="center", va="center", fontsize=9.5, color=INK)
                fig.text(0.46, y0 + rh * 0.38, pretty(n["rule_B"]), ha="center", va="center", fontsize=9.5, color=INK)
                draw_stg(fig.add_axes([0.545, y0 + 0.004, 0.22, rh - 0.012]), sync_edges(F))
                draw_stg(fig.add_axes([0.745, y0 + 0.004, 0.22, rh - 0.012]), async_edges(F))
                fig.add_artist(plt.Line2D([0.05, 0.95], [y0, y0], color="#d5d8e0", lw=0.6))
            # legend
            ly = 0.035
            lg = fig.add_axes([0.05, ly - 0.012, 0.9, 0.026]); lg.set_xlim(0, 90); lg.set_ylim(0, 2.6); lg.set_aspect("equal"); lg.axis("off")
            lg.add_patch(FancyArrowPatch((1, 1.3), (7, 1.3), arrowstyle="-|>,head_length=0.6,head_width=0.3", mutation_scale=11, color=GREEN, lw=1.6)); lg.text(8, 1.3, "activation", va="center", fontsize=8)
            lg.add_patch(FancyArrowPatch((20, 1.3), (26, 1.3), arrowstyle="|-|,widthA=0,widthB=0.55", mutation_scale=11, color=RED, lw=1.6)); lg.text(27, 1.3, "inhibition", va="center", fontsize=8)
            lg.add_patch(FancyBboxPatch((38, 0.6), 4.2, 1.4, boxstyle="round,pad=0,rounding_size=0.3", fc=ATT, ec=NAVY, lw=1.0)); lg.text(43.2, 1.3, "attractor state", va="center", fontsize=8)
            lg.add_patch(Circle((58, 1.3), 1.1, fc="white", ec=INK, lw=1.2, hatch="xxxxx")); lg.text(60, 1.3, "constant 1", va="center", fontsize=8)
            lg.add_patch(Circle((74, 1.3), 1.1, fc="white", ec=INK, lw=1.2)); lg.add_patch(Circle((74, 1.3), 0.3, fc=INK, ec=INK)); lg.text(76, 1.3, "constant 0", va="center", fontsize=8)
            note = "States are written AB. A loop on a state means that an update leaves it unchanged."
            if cls >= 4: note += "  Gate above a node: flat top = AND, curved top = OR."
            fig.text(0.05, 0.012, note, fontsize=7, color=GREY)
            fig.text(0.95, 0.9835, f"Class {cls}, page {pi + 1} of {len(pages)}", ha="right", va="center", fontsize=7, color=GREY)
            pdf.savefig(fig); plt.close(fig)
    print("wrote", out, "-", len(rows), "networks")

if __name__ == "__main__":
    classes = [int(x) for x in sys.argv[1:]] or [1, 2, 3, 4, 5, 6, 7]
    for c in classes: build(c)
    if classes == [1, 2, 3, 4, 5, 6, 7]:                 # all classes: also write one combined PDF
        from pypdf import PdfReader, PdfWriter
        w = PdfWriter()
        for c in classes:
            for page in PdfReader(str(HERE / f"BORNA_catalogue_class{c}.pdf")).pages: w.add_page(page)
        out = HERE / "BORNA_catalogue_95_all_classes.pdf"; w.write(str(out)); print("wrote", out, "-", len(w.pages), "pages")
