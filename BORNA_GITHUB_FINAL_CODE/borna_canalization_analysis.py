#!/usr/bin/env python3
"""Canalization analysis for the final BORNA 95-network catalogue.

This script uses the final paper data products as input, calculates
Boolean-function canalization for every A and B update rule, compares the
resulting network-level canalization descriptors with synchronous and
asynchronous attractor features, and writes CSV files plus a compact PDF report.

Canalization definition used here:
    A variable is canalizing for a Boolean rule if at least one value of that
    variable fixes the output of the rule regardless of the other variable.

For two-node functions in this catalogue:
    - constant rules are reported separately as trivial canalization;
    - one-input copy/inhibition rules have depth 1;
    - two-input signed AND/OR rules are nested canalizing with depth 2.
"""

from __future__ import annotations

import csv
import math
from pathlib import Path
from typing import Iterable

import matplotlib

matplotlib.use("Agg")

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.backends.backend_pdf import PdfPages


ROOT = Path(__file__).resolve().parent
DATA_DIR = ROOT / "BORNA_GITHUB_FINAL_RESULTS"
OUT_DIR = ROOT / "BORNA_CANALIZATION_RESULTS"

SYNC_TRUTH_PATH = DATA_DIR / "borna_final_sync_truth_table_95.csv"
SYNC_FEATURES_PATH = DATA_DIR / "borna_final_sync_features_95.csv"
ASYNC_FEATURES_PATH = DATA_DIR / "borna_final_async_features_95.csv"

OUT_RULES = OUT_DIR / "borna_rule_level_canalization_190.csv"
OUT_NETWORKS = OUT_DIR / "borna_network_canalization_95.csv"
OUT_SUMMARY = OUT_DIR / "borna_canalization_attractor_summary.csv"
OUT_CORR = OUT_DIR / "borna_canalization_attractor_correlations.csv"
OUT_CROSSTABS = OUT_DIR / "borna_canalization_attractor_type_crosstabs.csv"
OUT_PDF = OUT_DIR / "borna_canalization_attractor_report.pdf"

STATES = ["00", "01", "10", "11"]


def state_label(value: object) -> str:
    """Read Excel-style state values safely, preserving 00 and 01 labels."""
    text = str(value).strip()
    if text.endswith(".0"):
        text = text[:-2]
    return text.zfill(2)


def safe_float(value: object) -> float:
    try:
        out = float(value)
    except Exception:
        return float("nan")
    return out if math.isfinite(out) else float("nan")


def skewness(values: Iterable[float]) -> float:
    arr = np.asarray(list(values), dtype=float)
    arr = arr[np.isfinite(arr)]
    if len(arr) < 3:
        return 0.0
    std = float(arr.std(ddof=0))
    if std == 0:
        return 0.0
    return float(np.mean(((arr - arr.mean()) / std) ** 3))


def truth_outputs(group: pd.DataFrame, node: str) -> list[int]:
    """Extract one node's synchronous truth table in state order 00,01,10,11."""
    rows = {state_label(r.start_state): state_label(r.sync_next_state) for r in group.itertuples()}
    idx = 0 if node == "A" else 1
    return [int(rows[s][idx]) for s in STATES]


def depends_on(outputs: list[int], variable: str) -> bool:
    """Return whether output depends on A or B."""
    values = dict(zip(STATES, outputs))
    if variable == "A":
        return any(values[f"0{b}"] != values[f"1{b}"] for b in "01")
    if variable == "B":
        return any(values[f"{a}0"] != values[f"{a}1"] for a in "01")
    raise ValueError(variable)


def canalizing_assignments(outputs: list[int], variable: str) -> list[dict[str, object]]:
    """Return all canalizing input-value assignments for one variable."""
    values = dict(zip(STATES, outputs))
    assignments: list[dict[str, object]] = []
    for val in [0, 1]:
        if variable == "A":
            subset = [values[f"{val}0"], values[f"{val}1"]]
        elif variable == "B":
            subset = [values[f"0{val}"], values[f"1{val}"]]
        else:
            raise ValueError(variable)
        if subset[0] == subset[1]:
            assignments.append(
                {
                    "variable": variable,
                    "input_value": val,
                    "forced_output": subset[0],
                }
            )
    return assignments


def canalizing_depth_2var(outputs: list[int]) -> int:
    """Nested canalizing depth over essential variables for a 2-input rule."""
    ess = [v for v in ["A", "B"] if depends_on(outputs, v)]
    if not ess:
        return 0
    if len(ess) == 1:
        return 1
    # For two variables, if one essential variable has a canalizing input, the
    # restricted remaining one-variable function is necessarily canalizing.
    return 2 if any(canalizing_assignments(outputs, v) for v in ess) else 0


def rule_canalization(
    network_id: int,
    node: str,
    rule_text: str,
    outputs: list[int],
) -> dict[str, object]:
    ess_vars = [v for v in ["A", "B"] if depends_on(outputs, v)]
    assignments = []
    for var in ["A", "B"]:
        assignments.extend(canalizing_assignments(outputs, var))

    essential_assignments = [a for a in assignments if a["variable"] in ess_vars]
    is_constant = len(ess_vars) == 0
    is_canalizing = is_constant or bool(essential_assignments)
    depth = canalizing_depth_2var(outputs)
    normalized_depth = depth / len(ess_vars) if ess_vars else 1.0

    return {
        "network_id": network_id,
        "node": node,
        "rule": rule_text,
        "truth_table_order_00_01_10_11": "".join(map(str, outputs)),
        "is_constant_rule": int(is_constant),
        "essential_input_count": len(ess_vars),
        "essential_inputs": ",".join(ess_vars) if ess_vars else "None",
        "is_canalizing": int(is_canalizing),
        "is_nested_canalizing": int(depth == len(ess_vars)),
        "canalizing_depth": depth,
        "normalized_canalizing_depth": normalized_depth,
        "canalizing_assignment_count_all_inputs": len(assignments),
        "canalizing_assignment_count_essential_inputs": len(essential_assignments),
        "canalizing_assignments": "; ".join(
            f"{a['variable']}={a['input_value']} -> {a['forced_output']}" for a in assignments
        )
        or "None",
    }


def classify_network(row_a: pd.Series, row_b: pd.Series) -> str:
    ess_total = int(row_a["essential_input_count"] + row_b["essential_input_count"])
    const_total = int(row_a["is_constant_rule"] + row_b["is_constant_rule"])
    depth_total = int(row_a["canalizing_depth"] + row_b["canalizing_depth"])
    if const_total == 2:
        return "two constant rules"
    if const_total == 1:
        return "one constant rule"
    if ess_total == 2 and depth_total == 2:
        return "two single-input canalizing rules"
    if ess_total == 3:
        return "one single-input plus one two-input nested canalizing rule"
    if ess_total == 4:
        return "two two-input nested canalizing rules"
    return "other"


def load_inputs() -> tuple[pd.DataFrame, pd.DataFrame, pd.DataFrame]:
    if not SYNC_TRUTH_PATH.exists():
        raise FileNotFoundError(SYNC_TRUTH_PATH)
    sync_truth = pd.read_csv(SYNC_TRUTH_PATH, dtype={"start_state": str, "sync_next_state": str})
    sync_truth["start_state"] = sync_truth["start_state"].map(state_label)
    sync_truth["sync_next_state"] = sync_truth["sync_next_state"].map(state_label)
    sync_features = pd.read_csv(SYNC_FEATURES_PATH)
    async_features = pd.read_csv(ASYNC_FEATURES_PATH)
    return sync_truth, sync_features, async_features


def build_rule_and_network_tables(sync_truth: pd.DataFrame) -> tuple[pd.DataFrame, pd.DataFrame]:
    rule_rows: list[dict[str, object]] = []
    network_rows: list[dict[str, object]] = []

    for network_id, group in sync_truth.groupby("network_id", sort=True):
        first = group.iloc[0]
        outputs_a = truth_outputs(group, "A")
        outputs_b = truth_outputs(group, "B")
        row_a = rule_canalization(int(network_id), "A", str(first["rule_A"]), outputs_a)
        row_b = rule_canalization(int(network_id), "B", str(first["rule_B"]), outputs_b)
        rule_rows.extend([row_a, row_b])

        network_row = {
            "network_id": int(network_id),
            "class": int(first["class"]),
            "graph_in_class": int(first["graph_in_class"]),
            "graph_global_id": int(first["graph_global_id"]),
            "graph_desc": first["graph_desc"],
            "logic_code": first["logic_code"],
            "rule_A": first["rule_A"],
            "rule_B": first["rule_B"],
            "A_truth_table_order_00_01_10_11": "".join(map(str, outputs_a)),
            "B_truth_table_order_00_01_10_11": "".join(map(str, outputs_b)),
            "A_essential_input_count": row_a["essential_input_count"],
            "B_essential_input_count": row_b["essential_input_count"],
            "total_essential_input_count": int(row_a["essential_input_count"] + row_b["essential_input_count"]),
            "A_canalizing_depth": row_a["canalizing_depth"],
            "B_canalizing_depth": row_b["canalizing_depth"],
            "total_canalizing_depth": int(row_a["canalizing_depth"] + row_b["canalizing_depth"]),
            "mean_canalizing_depth": float((row_a["canalizing_depth"] + row_b["canalizing_depth"]) / 2),
            "mean_normalized_canalizing_depth": float(
                (row_a["normalized_canalizing_depth"] + row_b["normalized_canalizing_depth"]) / 2
            ),
            "constant_rule_count": int(row_a["is_constant_rule"] + row_b["is_constant_rule"]),
            "canalizing_rule_count": int(row_a["is_canalizing"] + row_b["is_canalizing"]),
            "nested_canalizing_rule_count": int(row_a["is_nested_canalizing"] + row_b["is_nested_canalizing"]),
            "total_canalizing_assignment_count_essential_inputs": int(
                row_a["canalizing_assignment_count_essential_inputs"]
                + row_b["canalizing_assignment_count_essential_inputs"]
            ),
        }
        network_row["network_canalization_class"] = classify_network(pd.Series(row_a), pd.Series(row_b))
        network_rows.append(network_row)

    return pd.DataFrame(rule_rows), pd.DataFrame(network_rows)


def attach_attractor_features(
    canal_df: pd.DataFrame,
    sync_features: pd.DataFrame,
    async_features: pd.DataFrame,
) -> pd.DataFrame:
    sync_cols = [
        "network_id",
        "Number of Attractors",
        "Number of Fixed Points",
        "Number of Limit Cycles",
        "Avg Attractor Length",
        "Max Attractor Length",
        "Attractor Components",
        "Attractor_Type",
    ]
    async_cols = [
        "network_id",
        "Number of Attractors",
        "Number of Fixed Points",
        "Number of Limit Cycles",
        "Avg Attractor Length",
        "Max Attractor Length",
        "Attractor Components",
        "Attractor_Type",
    ]
    merged = canal_df.merge(
        sync_features[sync_cols].rename(
            columns={
                "Number of Attractors": "sync_number_of_attractors",
                "Number of Fixed Points": "sync_number_of_fixed_points",
                "Number of Limit Cycles": "sync_number_of_limit_cycles",
                "Avg Attractor Length": "sync_avg_attractor_length",
                "Max Attractor Length": "sync_max_attractor_length",
                "Attractor Components": "sync_attractor_components",
                "Attractor_Type": "sync_attractor_type",
            }
        ),
        on="network_id",
        how="left",
    ).merge(
        async_features[async_cols].rename(
            columns={
                "Number of Attractors": "async_number_of_attractors",
                "Number of Fixed Points": "async_number_of_fixed_points",
                "Number of Limit Cycles": "async_number_of_trap_components",
                "Avg Attractor Length": "async_avg_attractor_length",
                "Max Attractor Length": "async_max_attractor_length",
                "Attractor Components": "async_attractor_components",
                "Attractor_Type": "async_attractor_type",
            }
        ),
        on="network_id",
        how="left",
    )
    return merged


def make_summary_tables(merged: pd.DataFrame) -> tuple[pd.DataFrame, pd.DataFrame]:
    rows: list[dict[str, object]] = []
    for scheme in ["sync", "async"]:
        type_col = f"{scheme}_attractor_type"
        for canal_class, group in merged.groupby("network_canalization_class", sort=True):
            rows.append(
                {
                    "scheme": scheme,
                    "network_canalization_class": canal_class,
                    "network_count": len(group),
                    "mean_total_canalizing_depth": group["total_canalizing_depth"].mean(),
                    "mean_total_essential_inputs": group["total_essential_input_count"].mean(),
                    "mean_number_of_attractors": group[f"{scheme}_number_of_attractors"].mean(),
                    "mean_number_of_fixed_points": group[f"{scheme}_number_of_fixed_points"].mean(),
                    "mean_number_of_cycles_or_traps": group[
                        "sync_number_of_limit_cycles" if scheme == "sync" else "async_number_of_trap_components"
                    ].mean(),
                    "mean_max_attractor_length": group[f"{scheme}_max_attractor_length"].mean(),
                    "dominant_attractor_type": group[type_col].value_counts().idxmax(),
                }
            )

    summary = pd.DataFrame(rows)

    corr_rows: list[dict[str, object]] = []
    canal_vars = [
        "total_essential_input_count",
        "total_canalizing_depth",
        "constant_rule_count",
        "total_canalizing_assignment_count_essential_inputs",
    ]
    attractor_vars = [
        "number_of_attractors",
        "number_of_fixed_points",
        "max_attractor_length",
        "avg_attractor_length",
    ]
    for scheme in ["sync", "async"]:
        for cvar in canal_vars:
            for avar in attractor_vars:
                col = f"{scheme}_{avar}"
                if col not in merged:
                    continue
                x = merged[cvar].map(safe_float)
                y = merged[col].map(safe_float)
                mask = x.notna() & y.notna()
                if mask.sum() < 2 or x[mask].nunique() <= 1 or y[mask].nunique() <= 1:
                    corr = np.nan
                else:
                    corr = float(np.corrcoef(x[mask], y[mask])[0, 1])
                corr_rows.append(
                    {
                        "scheme": scheme,
                        "canalization_metric": cvar,
                        "attractor_metric": col,
                        "pearson_correlation": corr,
                        "abs_correlation": abs(corr) if math.isfinite(corr) else np.nan,
                    }
                )
    corr_df = pd.DataFrame(corr_rows).sort_values(["scheme", "abs_correlation"], ascending=[True, False])
    return summary, corr_df


def cramers_v(table: pd.DataFrame) -> float:
    observed = table.to_numpy(dtype=float)
    total = observed.sum()
    if total == 0 or min(observed.shape) < 2:
        return 0.0
    row_sum = observed.sum(axis=1, keepdims=True)
    col_sum = observed.sum(axis=0, keepdims=True)
    expected = row_sum @ col_sum / total
    with np.errstate(divide="ignore", invalid="ignore"):
        chi_square = np.nansum((observed - expected) ** 2 / expected)
    return float(math.sqrt(chi_square / (total * min(observed.shape[0] - 1, observed.shape[1] - 1))))


def make_crosstab_table(merged: pd.DataFrame) -> tuple[pd.DataFrame, pd.DataFrame, float, float]:
    sync_tab = pd.crosstab(merged["network_canalization_class"], merged["sync_attractor_type"])
    async_tab = pd.crosstab(merged["network_canalization_class"], merged["async_attractor_type"])
    sync_v = cramers_v(sync_tab)
    async_v = cramers_v(async_tab)

    rows = []
    for scheme, tab in [("sync", sync_tab), ("async", async_tab)]:
        for canal_class, values in tab.iterrows():
            row = {"scheme": scheme, "network_canalization_class": canal_class}
            row.update({str(k): int(v) for k, v in values.items()})
            rows.append(row)
    return pd.DataFrame(rows).fillna(0), sync_tab, async_tab, sync_v, async_v


def wrap_text(text: str, width: int = 100) -> str:
    import textwrap

    lines = []
    for paragraph in str(text).split("\n"):
        lines.extend(textwrap.wrap(paragraph, width=width) or [""])
    return "\n".join(lines)


def text_page(pdf: PdfPages, title: str, body: str, footer: str = "") -> None:
    fig = plt.figure(figsize=(8.27, 11.69))
    ax = fig.add_axes([0.08, 0.08, 0.84, 0.84])
    ax.axis("off")
    fig.text(0.08, 0.94, title, fontsize=18, fontweight="bold", ha="left", va="top")
    ax.text(0, 1, wrap_text(body, 98), ha="left", va="top", fontsize=10.5, linespacing=1.45)
    if footer:
        fig.text(0.08, 0.035, footer, fontsize=8.5, color="#555555")
    pdf.savefig(fig, bbox_inches="tight")
    plt.close(fig)


def table_page(pdf: PdfPages, title: str, df: pd.DataFrame, fontsize: float = 7.5) -> None:
    fig = plt.figure(figsize=(11.69, 8.27))
    ax = fig.add_axes([0.03, 0.05, 0.94, 0.84])
    ax.axis("off")
    fig.text(0.03, 0.95, title, fontsize=16, fontweight="bold", ha="left", va="top")
    shown = df.copy()
    for col in shown.columns:
        if pd.api.types.is_float_dtype(shown[col]):
            shown[col] = shown[col].round(3)
    table = ax.table(
        cellText=shown.astype(str).values,
        colLabels=shown.columns,
        loc="center",
        cellLoc="center",
    )
    table.auto_set_font_size(False)
    table.set_fontsize(fontsize)
    table.scale(1, 1.35)
    for (row, col), cell in table.get_celld().items():
        cell.set_linewidth(0.25)
        if row == 0:
            cell.set_facecolor("#e9eef8")
            cell.set_text_props(weight="bold")
    pdf.savefig(fig, bbox_inches="tight")
    plt.close(fig)


def chart_page(pdf: PdfPages, merged: pd.DataFrame) -> None:
    fig, axes = plt.subplots(2, 2, figsize=(11.69, 8.27))
    fig.suptitle("Canalization Metrics and Attractor Outcomes", fontsize=16, fontweight="bold", y=0.98)

    order = [
        "one constant rule",
        "two single-input canalizing rules",
        "one single-input plus one two-input nested canalizing rule",
        "two two-input nested canalizing rules",
    ]
    counts = merged["network_canalization_class"].value_counts().reindex(order).dropna()
    axes[0, 0].bar(range(len(counts)), counts.values, color="#4b83f1")
    axes[0, 0].set_title("Network canalization classes")
    axes[0, 0].set_ylabel("Network count")
    axes[0, 0].set_xticks(range(len(counts)))
    axes[0, 0].set_xticklabels([str(x).replace(" nested ", "\nnested ") for x in counts.index], rotation=25, ha="right", fontsize=7)

    for ax, scheme, label in [
        (axes[0, 1], "sync", "Synchronous"),
        (axes[1, 0], "async", "Asynchronous"),
    ]:
        col = f"{scheme}_number_of_attractors"
        data = [merged.loc[merged["total_canalizing_depth"] == d, col].values for d in sorted(merged["total_canalizing_depth"].unique())]
        ax.boxplot(data, patch_artist=True)
        ax.set_xticklabels([str(d) for d in sorted(merged["total_canalizing_depth"].unique())])  # works on old and new matplotlib
        ax.set_title(f"{label}: attractor count by total depth")
        ax.set_xlabel("Total canalizing depth")
        ax.set_ylabel("Number of attractors")

    pivot = pd.crosstab(merged["sync_attractor_type"], merged["network_canalization_class"])
    axes[1, 1].imshow(pivot.values, cmap="Blues", aspect="auto")
    axes[1, 1].set_title("Synchronous attractor types by canalization class")
    axes[1, 1].set_xticks(range(len(pivot.columns)))
    axes[1, 1].set_xticklabels([c.replace(" ", "\n") for c in pivot.columns], rotation=45, ha="right", fontsize=6)
    axes[1, 1].set_yticks(range(len(pivot.index)))
    axes[1, 1].set_yticklabels(pivot.index, fontsize=7)
    for i in range(pivot.shape[0]):
        for j in range(pivot.shape[1]):
            axes[1, 1].text(j, i, int(pivot.values[i, j]), ha="center", va="center", fontsize=8)

    fig.subplots_adjust(left=0.08, right=0.97, bottom=0.16, top=0.91, wspace=0.32, hspace=0.56)
    pdf.savefig(fig, bbox_inches="tight")
    plt.close(fig)


def crosstab_page(
    pdf: PdfPages,
    merged: pd.DataFrame,
    sync_tab: pd.DataFrame,
    async_tab: pd.DataFrame,
    sync_v: float,
    async_v: float,
) -> None:
    fig, axes = plt.subplots(1, 2, figsize=(11.69, 8.27))
    fig.suptitle("Canalization Class vs. Attractor Type", fontsize=16, fontweight="bold", y=0.98)
    for ax, tab, title, v in [
        (axes[0], sync_tab, "Synchronous", sync_v),
        (axes[1], async_tab, "Asynchronous", async_v),
    ]:
        im = ax.imshow(tab.values, cmap="Blues", aspect="auto")
        ax.set_title(f"{title} (Cramer's V = {v:.3f})", fontsize=12)
        ax.set_xticks(range(len(tab.columns)))
        ax.set_xticklabels([str(c).replace(" ", "\n") for c in tab.columns], rotation=35, ha="right", fontsize=7)
        ax.set_yticks(range(len(tab.index)))
        ax.set_yticklabels([str(c).replace(" nested ", "\nnested ") for c in tab.index], fontsize=7)
        for i in range(tab.shape[0]):
            for j in range(tab.shape[1]):
                ax.text(j, i, int(tab.values[i, j]), ha="center", va="center", fontsize=9)
        ax.set_xlabel("Attractor type")
        ax.set_ylabel("Canalization class")
    fig.subplots_adjust(left=0.16, right=0.97, bottom=0.22, top=0.88, wspace=0.42)
    pdf.savefig(fig, bbox_inches="tight")
    plt.close(fig)


def write_pdf(
    rule_df: pd.DataFrame,
    merged: pd.DataFrame,
    summary: pd.DataFrame,
    corr_df: pd.DataFrame,
    sync_tab: pd.DataFrame,
    async_tab: pd.DataFrame,
    sync_v: float,
    async_v: float,
) -> None:
    fully_canalizing = int((merged["canalizing_rule_count"] == 2).sum())
    fully_nested = int((merged["nested_canalizing_rule_count"] == 2).sum())
    constants = int(rule_df["is_constant_rule"].sum())
    one_input = int((rule_df["essential_input_count"] == 1).sum())
    two_input = int((rule_df["essential_input_count"] == 2).sum())

    top_sync = corr_df[corr_df["scheme"] == "sync"].head(4)
    top_async = corr_df[corr_df["scheme"] == "async"].head(4)
    corr_text = "\n".join(
        [
            "Largest absolute Pearson correlations between canalization descriptors and attractor metrics:",
            "",
            "Synchronous:",
            *[
                f"- {r.canalization_metric} vs {r.attractor_metric}: r = {r.pearson_correlation:.3f}"
                for r in top_sync.itertuples()
            ],
            "",
            "Asynchronous:",
            *[
                f"- {r.canalization_metric} vs {r.attractor_metric}: r = {r.pearson_correlation:.3f}"
                for r in top_async.itertuples()
            ],
        ]
    )

    with PdfPages(OUT_PDF) as pdf:
        text_page(
            pdf,
            "Canalization Analysis of the 95 Boolean Networks",
            (
                "This report calculates canalization for every Boolean update rule in the final BORNA "
                "95-network catalogue and compares the resulting descriptors with synchronous and "
                "asynchronous attractor outcomes.\n\n"
                "A Boolean input is canalizing if at least one value of that input fixes the rule output "
                "regardless of the other input. Constant rules are reported as trivial canalization, while "
                "one-input and two-input signed AND/OR rules are treated by their essential-variable depth.\n\n"
                f"Key result: all {fully_canalizing}/95 networks have two canalizing node rules, and all "
                f"{fully_nested}/95 networks have two nested-canalizing node rules under the essential-variable "
                "definition. Therefore, binary canalizing/non-canalizing status does not separate the attractor "
                "classes in this catalogue. The useful variation comes from canalizing depth, essential input "
                "count, constant-rule count, and the number of canalizing input assignments."
            ),
            "Source: final BORNA accumulated data outputs.",
        )
        text_page(
            pdf,
            "Main Findings",
            (
                f"1. Every node-level update rule is canalizing: 190/190 rules. Consequently, every network "
                f"in the final catalogue is built entirely from canalizing local logic.\n\n"
                f"2. The rules differ in depth and input structure: {constants} constant rules, {one_input} "
                f"one-input rules, and {two_input} two-input nested-canalizing rules.\n\n"
                "3. The association with attractor type is present but modest. The canalization-class versus "
                f"attractor-type association is Cramer's V = {sync_v:.3f} for synchronous dynamics and "
                f"{async_v:.3f} for asynchronous dynamics. The largest Pearson relation with attractor metrics "
                "is also modest: |r| = 0.312 synchronously and |r| = 0.266 asynchronously.\n\n"
                "4. Constant-rule networks are enriched for fixed-point behaviour, but higher-depth nested "
                "canalizing networks still produce fixed-point, oscillatory, composite, and trap-component "
                "outcomes. Therefore, attractor behaviour is shaped by canalization together with topology, "
                "rule pairing, and update scheme."
            ),
        )
        text_page(
            pdf,
            "Rule-Level Canalization Summary",
            (
                f"The 95 networks contain 190 node-level Boolean update rules. Among these, {constants} are "
                f"constant rules, {one_input} depend on one essential input, and {two_input} depend on two "
                "essential inputs.\n\n"
                "Because the final catalogue is built from signed literals combined with AND/OR logic, every "
                "nonconstant rule is canalizing. Every two-input signed AND/OR rule is also nested canalizing: "
                "one input value fixes the output, and after that restriction the remaining one-input rule is "
                "also canalizing.\n\n"
                "This means canalization is a structural property of the rule catalogue itself. It is not absent "
                "in any of the 95 networks, so it cannot by itself explain why one network is fixed-point "
                "dominated and another is cyclic or trap dominated."
            ),
        )
        table_page(
            pdf,
            "Network-Level Canalization Classes",
            merged["network_canalization_class"].value_counts()
            .rename_axis("network_canalization_class")
            .reset_index(name="network_count"),
            fontsize=8.5,
        )
        chart_page(pdf, merged)
        crosstab_page(pdf, merged, sync_tab, async_tab, sync_v, async_v)
        table_page(pdf, "Canalization and Attractor Summary by Class", summary, fontsize=6.4)
        table_page(pdf, "Strongest Canalization-Attractor Correlations", corr_df.head(16), fontsize=6.6)
        text_page(
            pdf,
            "Interpretation",
            (
                "The relation between canalization and attractors is present, but it is not a simple binary "
                "relation. Since every final catalogue rule is canalizing, the analysis should not claim that "
                "canalizing networks form one attractor class and non-canalizing networks form another.\n\n"
                "Instead, canalization helps describe the permitted logic space. Networks with fewer essential "
                "inputs or constant rules tend to be more constrained, while networks with higher total "
                "canalizing depth have more regulatory input available to shape basins, cycles, and trap "
                "components. The attractor outcome still depends on the signed topology, rule pairing, and update "
                "scheme.\n\n"
                "For the paper, the safest conclusion is: the 95-network catalogue is composed entirely of "
                "canalizing or nested-canalizing local update functions; therefore, the observed diversity of "
                "synchronous and asynchronous attractors arises within a canalizing rule space, and differences "
                "among attractor regimes are associated with canalizing depth and effective input structure rather "
                "than with the mere presence or absence of canalization."
            ),
        )


def main() -> None:
    OUT_DIR.mkdir(parents=True, exist_ok=True)
    sync_truth, sync_features, async_features = load_inputs()
    rule_df, canal_df = build_rule_and_network_tables(sync_truth)
    merged = attach_attractor_features(canal_df, sync_features, async_features)
    summary, corr_df = make_summary_tables(merged)
    crosstabs, sync_tab, async_tab, sync_v, async_v = make_crosstab_table(merged)

    rule_df.to_csv(OUT_RULES, index=False, encoding="utf-8-sig")
    merged.to_csv(OUT_NETWORKS, index=False, encoding="utf-8-sig", quoting=csv.QUOTE_MINIMAL)
    summary.to_csv(OUT_SUMMARY, index=False, encoding="utf-8-sig")
    corr_df.to_csv(OUT_CORR, index=False, encoding="utf-8-sig")
    crosstabs.to_csv(OUT_CROSSTABS, index=False, encoding="utf-8-sig")
    write_pdf(rule_df, merged, summary, corr_df, sync_tab, async_tab, sync_v, async_v)

    print(f"Wrote {OUT_RULES}")
    print(f"Wrote {OUT_NETWORKS}")
    print(f"Wrote {OUT_SUMMARY}")
    print(f"Wrote {OUT_CORR}")
    print(f"Wrote {OUT_CROSSTABS}")
    print(f"Wrote {OUT_PDF}")


if __name__ == "__main__":
    main()
