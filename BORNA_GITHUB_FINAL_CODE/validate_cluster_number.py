#!/usr/bin/env python3
"""Validate the choice of K for BORNA sync/async STG clustering.

This script uses the final cleaned/scaled feature matrices produced by
``borna_generate_final_outputs.py``.  The ``network_id`` column is removed
before clustering because it is metadata, not an STG descriptor.

Outputs:
    BORNA_GITHUB_FINAL_RESULTS/cluster_k_validation_scores.csv
    BORNA_GITHUB_FINAL_RESULTS/cluster_k_validation_elbow_silhouette.svg
"""

from pathlib import Path

import pandas as pd
from sklearn.cluster import KMeans
from sklearn.metrics import (
    calinski_harabasz_score,
    davies_bouldin_score,
    silhouette_score,
)


ROOT = Path(__file__).resolve().parent
OUT = ROOT / "BORNA_GITHUB_FINAL_RESULTS"
INPUTS = {
    "sync": OUT / "borna_final_sync_scaled_features.csv",
    "async": OUT / "borna_final_async_scaled_features.csv",
}
K_RANGE = range(2, 11)
RANDOM_STATE = 42


def load_feature_matrix(path: Path):
    df = pd.read_csv(path)
    feature_df = df.drop(columns=["network_id"], errors="ignore")
    return feature_df


def score_k_values(name: str, X: pd.DataFrame):
    rows = []
    for k in K_RANGE:
        model = KMeans(n_clusters=k, random_state=RANDOM_STATE, n_init=50)
        labels = model.fit_predict(X)
        rows.append(
            {
                "scheme": name,
                "k": k,
                "inertia": model.inertia_,
                "silhouette": silhouette_score(X, labels),
                "calinski_harabasz": calinski_harabasz_score(X, labels),
                "davies_bouldin": davies_bouldin_score(X, labels),
            }
        )
    return rows


def plot_scores(scores: pd.DataFrame, out_path: Path) -> None:
    metrics = [
        ("inertia", "Elbow curve: lower is better, look for bend"),
        ("silhouette", "Silhouette score: higher is better"),
        ("calinski_harabasz", "Calinski-Harabasz: higher is better"),
        ("davies_bouldin", "Davies-Bouldin: lower is better"),
    ]
    colors = {"sync": "#4285F4", "async": "#DB4437"}

    width, height = 1300, 820
    margin_left, margin_right, margin_top, margin_bottom = 86, 36, 72, 70
    gap_x, gap_y = 86, 94
    panel_w = (width - margin_left - margin_right - gap_x) / 2
    panel_h = (height - margin_top - margin_bottom - gap_y) / 2

    def sx(k, col):
        return margin_left + col * (panel_w + gap_x) + (k - min(K_RANGE)) / (max(K_RANGE) - min(K_RANGE)) * panel_w

    def sy(value, ymin, ymax, row):
        if ymax == ymin:
            ymax = ymin + 1.0
        top = margin_top + row * (panel_h + gap_y)
        return top + panel_h - (value - ymin) / (ymax - ymin) * panel_h

    svg = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" viewBox="0 0 {width} {height}">',
        '<rect width="100%" height="100%" fill="white"/>',
        '<text x="650" y="34" text-anchor="middle" font-family="Arial, sans-serif" font-size="22" font-weight="700">Cluster-number validation for final BORNA STG feature matrices</text>',
        '<style>text{font-family:Arial,sans-serif}.axis{stroke:#6b7280;stroke-width:1}.grid{stroke:#d1d5db;stroke-width:1;stroke-dasharray:4 4}.line{fill:none;stroke-width:3}.tick{fill:#374151;font-size:12}.title{fill:#111827;font-size:16px;font-weight:700}.label{fill:#374151;font-size:13px}.legend{fill:#111827;font-size:13px;font-weight:700}</style>',
    ]

    for idx, (metric, title) in enumerate(metrics):
        row, col = divmod(idx, 2)
        x0 = margin_left + col * (panel_w + gap_x)
        y0 = margin_top + row * (panel_h + gap_y)
        vals = scores[metric].tolist()
        ymin, ymax = min(vals), max(vals)
        pad = (ymax - ymin) * 0.08 if ymax != ymin else 1.0
        ymin, ymax = ymin - pad, ymax + pad

        svg.append(f'<text class="title" x="{x0 + panel_w / 2:.1f}" y="{y0 - 22:.1f}" text-anchor="middle">{title}</text>')
        svg.append(f'<line class="axis" x1="{x0:.1f}" y1="{y0 + panel_h:.1f}" x2="{x0 + panel_w:.1f}" y2="{y0 + panel_h:.1f}"/>')
        svg.append(f'<line class="axis" x1="{x0:.1f}" y1="{y0:.1f}" x2="{x0:.1f}" y2="{y0 + panel_h:.1f}"/>')

        for k in K_RANGE:
            x = sx(k, col)
            svg.append(f'<line class="grid" x1="{x:.1f}" y1="{y0:.1f}" x2="{x:.1f}" y2="{y0 + panel_h:.1f}"/>')
            svg.append(f'<text class="tick" x="{x:.1f}" y="{y0 + panel_h + 22:.1f}" text-anchor="middle">{k}</text>')

        for frac in [0, 0.25, 0.5, 0.75, 1.0]:
            val = ymin + frac * (ymax - ymin)
            y = sy(val, ymin, ymax, row)
            svg.append(f'<line class="grid" x1="{x0:.1f}" y1="{y:.1f}" x2="{x0 + panel_w:.1f}" y2="{y:.1f}"/>')
            svg.append(f'<text class="tick" x="{x0 - 10:.1f}" y="{y + 4:.1f}" text-anchor="end">{val:.2g}</text>')

        k4x = sx(4, col)
        svg.append(f'<line x1="{k4x:.1f}" y1="{y0:.1f}" x2="{k4x:.1f}" y2="{y0 + panel_h:.1f}" stroke="#111827" stroke-width="1.4" stroke-dasharray="7 5" opacity="0.7"/>')
        svg.append(f'<text class="label" x="{x0 + panel_w / 2:.1f}" y="{y0 + panel_h + 48:.1f}" text-anchor="middle">Number of clusters K</text>')
        svg.append(f'<text class="label" x="{x0 - 58:.1f}" y="{y0 + panel_h / 2:.1f}" text-anchor="middle" transform="rotate(-90 {x0 - 58:.1f} {y0 + panel_h / 2:.1f})">{metric.replace("_", " ").title()}</text>')

        for scheme, part in scores.groupby("scheme"):
            points = [
                (sx(int(r.k), col), sy(float(getattr(r, metric)), ymin, ymax, row))
                for r in part.itertuples()
            ]
            point_attr = " ".join(f"{x:.1f},{y:.1f}" for x, y in points)
            svg.append(f'<polyline class="line" points="{point_attr}" stroke="{colors[scheme]}"/>')
            for x, y in points:
                svg.append(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="5.2" fill="{colors[scheme]}" stroke="white" stroke-width="1.4"/>')

    svg.append('<circle cx="1040" cy="36" r="6" fill="#4285F4"/><text class="legend" x="1054" y="41">SYNC</text>')
    svg.append('<circle cx="1120" cy="36" r="6" fill="#DB4437"/><text class="legend" x="1134" y="41">ASYNC</text>')
    svg.append("</svg>")
    out_path.write_text("\n".join(svg), encoding="utf-8")


def main() -> None:
    all_rows = []
    for name, path in INPUTS.items():
        X = load_feature_matrix(path)
        if X.shape[0] != 95:
            raise RuntimeError(f"{name} expected 95 rows, found {X.shape[0]}")
        all_rows.extend(score_k_values(name, X))

    scores = pd.DataFrame(all_rows)
    scores_path = OUT / "cluster_k_validation_scores.csv"
    plot_path = OUT / "cluster_k_validation_elbow_silhouette.svg"
    scores.to_csv(scores_path, index=False)
    plot_scores(scores, plot_path)

    print("Saved:", scores_path)
    print("Saved:", plot_path)
    print()
    for scheme, part in scores.groupby("scheme"):
        best_sil = part.loc[part["silhouette"].idxmax()]
        best_ch = part.loc[part["calinski_harabasz"].idxmax()]
        best_db = part.loc[part["davies_bouldin"].idxmin()]
        print(f"{scheme.upper()}:")
        print(f"  best silhouette: K={int(best_sil.k)} score={best_sil.silhouette:.4f}")
        print(f"  best Calinski-Harabasz: K={int(best_ch.k)} score={best_ch.calinski_harabasz:.4f}")
        print(f"  best Davies-Bouldin: K={int(best_db.k)} score={best_db.davies_bouldin:.4f}")
        k4 = part.loc[part["k"] == 4].iloc[0]
        print(f"  K=4 silhouette={k4.silhouette:.4f}, inertia={k4.inertia:.4f}")


if __name__ == "__main__":
    main()
