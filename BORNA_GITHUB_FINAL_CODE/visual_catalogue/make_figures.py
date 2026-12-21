#!/usr/bin/env python3
"""Main-text Figures 2 and 3 drawn with the same code as the visual catalogue.
Figure 2: all 95 Boolean networks as wiring diagrams. Figure 3: Class 7 state-transition graphs."""
from pathlib import Path
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, Rectangle
import pandas as pd
import make_catalogue as mc

HERE = Path(__file__).resolve().parent; PKG = HERE.parent
cat = pd.read_csv(HERE / "borna_final_95_network_catalogue.csv", encoding="utf-8-sig").sort_values(["class", "graph_in_class", "network_id"]).reset_index(drop=True)
cat["bn"] = cat.groupby(["class", "graph_in_class"]).cumcount() + 1
rows = cat.to_dict("records")
edges = lambda n: {x: int(n[f"edge_{x}"]) for x in ("AA", "AB", "BA", "BB")}
name = lambda n: f"C{n['class']}-G{n['graph_in_class']}-BN{n['bn']}"

def figure2():
    cols = 9; nrows = -(-len(rows) // cols)
    fig = plt.figure(figsize=(13.5, 17.2))
    fig.add_artist(Rectangle((0.03, 0.965), 0.94, 0.024, fc=mc.NAVY, ec="none", transform=fig.transFigure))
    fig.text(0.5, 0.977, "BOOLEAN NETWORKS", ha="center", va="center", color="white", fontsize=17, weight="bold")
    cw, rh = 0.94 / cols, 0.935 / nrows
    for k, n in enumerate(rows):
        r, c = divmod(k, cols); x0 = 0.03 + c * cw; y0 = 0.955 - (r + 1) * rh
        mc.draw_bn(fig.add_axes([x0 + 0.004, y0 + rh * 0.20, cw - 0.008, rh * 0.78]), edges(n), n, tall=True)
        fig.text(x0 + cw / 2, y0 + rh * 0.13, name(n), ha="center", va="center", fontsize=9.5, weight="bold", color=mc.INK)
    out = PKG / "Figure2_Boolean_Networks.png"; fig.savefig(out, dpi=220, facecolor="white"); plt.close(fig); print("wrote", out)

def figure3():
    c7 = [n for n in rows if n["class"] == 7]; cols = 4; nrows = -(-len(c7) // cols)
    fig = plt.figure(figsize=(13.5, 17.6))
    fig.add_artist(Rectangle((0.03, 0.968), 0.94, 0.022, fc=mc.NAVY, ec="none", transform=fig.transFigure))
    fig.text(0.5, 0.979, "CLASS 7 - STATE TRANSITION GRAPHS", ha="center", va="center", color="white", fontsize=17, weight="bold")
    cw, rh = 0.94 / cols, 0.955 / nrows
    for k, n in enumerate(c7):
        r, c = divmod(k, cols); x0 = 0.03 + c * cw; y0 = 0.962 - (r + 1) * rh
        fig.add_artist(FancyBboxPatch((x0 + 0.004, y0 + 0.003), cw - 0.008, rh - 0.006, boxstyle="round,pad=0,rounding_size=0.006", fc="#f7f9fd", ec="#c3cde2", lw=0.8, transform=fig.transFigure, zorder=0))
        fig.text(x0 + cw / 2, y0 + rh - 0.012, name(n), ha="center", va="center", fontsize=11, weight="bold", color=mc.NAVY)
        F = {s: f"{mc.ev(n['rule_A'], s)}{mc.ev(n['rule_B'], s)}" for s in mc.S}
        for j, (E, lab) in enumerate(((mc.sync_edges(F), "SYNC"), (mc.async_edges(F), "ASYNC"))):
            mc.draw_stg(fig.add_axes([x0 + 0.008 + j * (cw - 0.016) / 2, y0 + rh * 0.16, (cw - 0.016) / 2, rh * 0.66]), E)
            fig.text(x0 + 0.008 + (j + 0.5) * (cw - 0.016) / 2, y0 + rh * 0.10, lab, ha="center", va="center", fontsize=9.5, weight="bold", color=mc.NAVY)
    out = PKG / "Figure3_Class7_STGs.png"; fig.savefig(out, dpi=220, facecolor="white"); plt.close(fig); print("wrote", out)

if __name__ == "__main__":
    figure2(); figure3()
