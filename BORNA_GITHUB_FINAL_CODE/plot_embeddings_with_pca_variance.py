#!/usr/bin/env python3
"""Regenerate final BORNA PCA/t-SNE/UMAP plots with PCA variance annotations.

The embeddings and cluster labels are read from the final generated CSV files,
so this script preserves the final clustering/coordinates.  PCA explained
variance is recomputed directly from the final scaled feature matrices using
NumPy SVD.  t-SNE and UMAP are nonlinear embeddings and do not have explained
variance percentages, so their panels are annotated accordingly.

Outputs:
    BORNA_GITHUB_FINAL_RESULTS/borna_final_figure4_sync_pca_tsne_umap_with_variance.png
    BORNA_GITHUB_FINAL_RESULTS/borna_final_figure4_sync_pca_tsne_umap_with_variance.svg
    BORNA_GITHUB_FINAL_RESULTS/borna_final_figure5_async_pca_tsne_umap_with_variance.png
    BORNA_GITHUB_FINAL_RESULTS/borna_final_figure5_async_pca_tsne_umap_with_variance.svg
"""

from __future__ import annotations

import csv
import os
from pathlib import Path

import matplotlib

matplotlib.use("Agg")

import matplotlib.pyplot as plt
import numpy as np
from matplotlib.patches import Ellipse


ROOT = Path(__file__).resolve().parent
OUT = ROOT / "BORNA_GITHUB_FINAL_RESULTS"
os.environ.setdefault("MPLCONFIGDIR", str(ROOT / ".matplotlib_cache"))

GOOGLE_COLORS = {
    "Cluster_1": "#4285F4",
    "Cluster_2": "#DB4437",
    "Cluster_3": "#F4B400",
    "Cluster_4": "#0F9D58",
}
CLUSTER_ORDER = ["Cluster_1", "Cluster_2", "Cluster_3", "Cluster_4"]


def read_numeric_csv(path: Path) -> tuple[list[str], np.ndarray]:
    with path.open(newline="", encoding="utf-8-sig") as handle:
        reader = csv.DictReader(handle)
        fieldnames = reader.fieldnames or []
        feature_names = [name for name in fieldnames if name != "network_id"]
        rows = [[float(row[name]) for name in feature_names] for row in reader]
    return feature_names, np.asarray(rows, dtype=float)


def read_embedding_csv(path: Path) -> list[dict[str, str]]:
    with path.open(newline="", encoding="utf-8-sig") as handle:
        return list(csv.DictReader(handle))


def pca_variance_percentages(x: np.ndarray) -> tuple[float, float, float]:
    centered = x - x.mean(axis=0, keepdims=True)
    _, singular_values, _ = np.linalg.svd(centered, full_matrices=False)
    explained_variance = (singular_values ** 2) / (len(x) - 1)
    ratio = explained_variance / explained_variance.sum()
    pc1 = float(ratio[0] * 100)
    pc2 = float(ratio[1] * 100)
    return pc1, pc2, pc1 + pc2


def embedding_array(rows: list[dict[str, str]], x_col: str, y_col: str) -> np.ndarray:
    return np.asarray([[float(row[x_col]), float(row[y_col])] for row in rows], dtype=float)


def cluster_labels(rows: list[dict[str, str]]) -> np.ndarray:
    return np.asarray([row["Cluster"] for row in rows])


def add_points_and_ellipses(ax: plt.Axes, z: np.ndarray, labels: np.ndarray) -> None:
    for cluster in CLUSTER_ORDER:
        mask = labels == cluster
        if not np.any(mask):
            continue
        color = GOOGLE_COLORS[cluster]
        points = z[mask]
        display_name = cluster.replace("_", " ")
        ax.scatter(
            points[:, 0],
            points[:, 1],
            s=94,
            color=color,
            alpha=0.94,
            edgecolor="white",
            linewidth=0.6,
            label=display_name,
            zorder=5,
        )
        center = points.mean(axis=0)
        ax.scatter(center[0], center[1], s=132, color="white", edgecolor="black", linewidth=1.0, zorder=10)
        ax.text(center[0], center[1], display_name, ha="center", va="center", fontsize=8, weight="bold", zorder=11)
        if len(points) >= 3:
            cov = np.cov(points.T)
            vals, vecs = np.linalg.eigh(cov)
            order = vals.argsort()[::-1]
            vals, vecs = vals[order], vecs[:, order]
            angle = np.degrees(np.arctan2(*vecs[:, 0][::-1]))
            width, height = 2 * np.sqrt(np.maximum(vals, 0)) * 1.6
            ax.add_patch(
                Ellipse(
                    center,
                    width,
                    height,
                    angle=angle,
                    facecolor=color,
                    alpha=0.16,
                    edgecolor=color,
                    lw=1.3,
                    zorder=2,
                )
            )


def add_panel_note(ax: plt.Axes, text: str) -> None:
    ax.text(
        0.02,
        0.98,
        text,
        transform=ax.transAxes,
        ha="left",
        va="top",
        fontsize=10,
        color="#111827",
        bbox=dict(facecolor="white", edgecolor="#d1d5db", boxstyle="round,pad=0.35", alpha=0.92),
        zorder=30,
    )


def draw_scheme(prefix: str, title_suffix: str) -> None:
    _, scaled = read_numeric_csv(OUT / f"borna_final_{prefix}_scaled_features.csv")
    rows = read_embedding_csv(OUT / f"borna_final_{prefix}_embedding_coordinates.csv")
    labels = cluster_labels(rows)
    pc1, pc2, total = pca_variance_percentages(scaled)

    panels = [
        ("PCA", embedding_array(rows, "PCA_1", "PCA_2"), f"Explained variance\nPC1 = {pc1:.2f}%\nPC2 = {pc2:.2f}%\nTotal = {total:.2f}%"),
        ("t-SNE", embedding_array(rows, "TSNE_1", "TSNE_2"), "No explained\nvariance percentage\nnonlinear embedding"),
        ("UMAP", embedding_array(rows, "UMAP_1", "UMAP_2"), "No explained\nvariance percentage\nnonlinear embedding"),
    ]

    plt.rcParams["figure.dpi"] = 140
    plt.style.use("default")
    fig, axes = plt.subplots(1, 3, figsize=(20, 6.5))
    fig.suptitle(title_suffix, fontsize=16, weight="bold", y=0.98)

    for ax, (name, z, note) in zip(axes, panels):
        add_points_and_ellipses(ax, z, labels)
        ax.set_title(name, fontsize=15, pad=18)
        ax.set_xlabel(f"{name} dimension 1", fontsize=11)
        ax.set_ylabel(f"{name} dimension 2", fontsize=11)
        ax.axhline(0, color="gray", lw=0.9, alpha=0.5, linestyle="--")
        ax.axvline(0, color="gray", lw=0.9, alpha=0.5, linestyle="--")
        ax.grid(False)
        add_panel_note(ax, note)

    handles, legend_labels = axes[0].get_legend_handles_labels()
    fig.legend(
        handles,
        legend_labels,
        title="4 clusters",
        loc="center right",
        bbox_to_anchor=(1.02, 0.5),
        fontsize=11,
        title_fontsize=12,
        frameon=True,
        edgecolor="lightgray",
    )
    fig.subplots_adjust(left=0.055, right=0.90, bottom=0.13, top=0.87, wspace=0.30)

    stem = f"borna_final_figure{'4_sync' if prefix == 'sync' else '5_async'}_pca_tsne_umap_with_variance"
    png_path = OUT / f"{stem}.png"
    svg_path = OUT / f"{stem}.svg"
    fig.savefig(png_path, dpi=300, bbox_inches="tight")
    fig.savefig(svg_path, bbox_inches="tight")
    plt.close(fig)
    print(f"{prefix.upper()} PCA variance: PC1={pc1:.2f}%, PC2={pc2:.2f}%, total={total:.2f}%")
    print("Saved:", png_path)
    print("Saved:", svg_path)


def main() -> None:
    draw_scheme("sync", "Synchronous STG feature embeddings with PCA variance")
    draw_scheme("async", "Asynchronous STG feature embeddings with PCA variance")


if __name__ == "__main__":
    main()
