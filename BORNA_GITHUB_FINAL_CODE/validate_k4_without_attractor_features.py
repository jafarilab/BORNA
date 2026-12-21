#!/usr/bin/env python3
"""Validate K=4 without using attractor-derived features.

The goal is to check whether a four-cluster view is still defensible from
non-attractor STG structure alone.  This avoids circular reasoning where
clusters are created from attractor variables and then interpreted by
attractor type.

Excluded fields include attractor counts, fixed points, limit cycles,
cycle/trap descriptors, basin descriptors, transient lengths, common-sea,
and specific-part counts.

Outputs:
    BORNA_GITHUB_FINAL_RESULTS/cluster_k_validation_no_attractor_scores.csv
    BORNA_GITHUB_FINAL_RESULTS/cluster_k_validation_no_attractor_features_used.csv
    BORNA_GITHUB_FINAL_RESULTS/cluster_k4_no_attractor_profiles.csv
    BORNA_GITHUB_FINAL_RESULTS/cluster_k4_no_attractor_assignments.csv
"""

from __future__ import annotations

from pathlib import Path

import pandas as pd
from sklearn.cluster import KMeans
from sklearn.metrics import calinski_harabasz_score, davies_bouldin_score, silhouette_score


ROOT = Path(__file__).resolve().parent
OUT = ROOT / "BORNA_GITHUB_FINAL_RESULTS"
INPUTS = {
    "sync": OUT / "borna_final_sync_scaled_features.csv",
    "async": OUT / "borna_final_async_scaled_features.csv",
}
K_RANGE = range(2, 11)
RANDOM_STATE = 42

EXCLUDE_FRAGMENTS = (
    "attractor",
    "fixed point",
    "limit cycle",
    "cycle",
    "trap",
    "basin",
    "transient",
    "common sea",
    "specific part",
)
METADATA_COLUMNS = {"network_id"}


def is_non_attractor_feature(column: str) -> bool:
    if column in METADATA_COLUMNS:
        return False
    lower = column.lower()
    return not any(fragment in lower for fragment in EXCLUDE_FRAGMENTS)


def load_non_attractor_matrix(path: Path) -> pd.DataFrame:
    df = pd.read_csv(path)
    keep = [col for col in df.columns if is_non_attractor_feature(col)]
    if not keep:
        raise RuntimeError(f"No non-attractor columns remained for {path}")
    return df[keep]


def score_k_values(scheme: str, X: pd.DataFrame) -> list[dict[str, float | int | str]]:
    rows = []
    for k in K_RANGE:
        model = KMeans(n_clusters=k, random_state=RANDOM_STATE, n_init=50)
        labels = model.fit_predict(X)
        rows.append(
            {
                "scheme": scheme,
                "k": k,
                "feature_count": X.shape[1],
                "inertia": model.inertia_,
                "silhouette": silhouette_score(X, labels),
                "calinski_harabasz": calinski_harabasz_score(X, labels),
                "davies_bouldin": davies_bouldin_score(X, labels),
            }
        )
    return rows


def k4_assignments_and_profiles(scheme: str, X: pd.DataFrame) -> tuple[pd.DataFrame, pd.DataFrame]:
    model = KMeans(n_clusters=4, random_state=RANDOM_STATE, n_init=50)
    labels = model.fit_predict(X)
    assignments = pd.DataFrame(
        {
            "scheme": scheme,
            "network_id": range(1, len(labels) + 1),
            "non_attractor_cluster": [f"Cluster {label + 1}" for label in labels],
        }
    )
    prof = X.copy()
    prof["non_attractor_cluster"] = assignments["non_attractor_cluster"]
    profiles = prof.groupby("non_attractor_cluster").agg(["mean", "std", "count"]).round(4)
    profiles.columns = ["__".join(col).strip("_") for col in profiles.columns.to_flat_index()]
    profiles.insert(0, "scheme", scheme)
    profiles = profiles.reset_index()
    return assignments, profiles


def main() -> None:
    all_scores = []
    features_used = []
    all_assignments = []
    all_profiles = []

    for scheme, path in INPUTS.items():
        X = load_non_attractor_matrix(path)
        features_used.extend({"scheme": scheme, "feature": col} for col in X.columns)
        all_scores.extend(score_k_values(scheme, X))
        assignments, profiles = k4_assignments_and_profiles(scheme, X)
        all_assignments.append(assignments)
        all_profiles.append(profiles)

    scores = pd.DataFrame(all_scores)
    scores.to_csv(OUT / "cluster_k_validation_no_attractor_scores.csv", index=False)
    pd.DataFrame(features_used).to_csv(OUT / "cluster_k_validation_no_attractor_features_used.csv", index=False)
    pd.concat(all_assignments, ignore_index=True).to_csv(
        OUT / "cluster_k4_no_attractor_assignments.csv", index=False
    )
    pd.concat(all_profiles, ignore_index=True).to_csv(
        OUT / "cluster_k4_no_attractor_profiles.csv", index=False
    )

    print("No-attractor K validation")
    print("=========================")
    for scheme, part in scores.groupby("scheme"):
        best_sil = part.loc[part["silhouette"].idxmax()]
        best_ch = part.loc[part["calinski_harabasz"].idxmax()]
        best_db = part.loc[part["davies_bouldin"].idxmin()]
        k4 = part.loc[part["k"] == 4].iloc[0]
        print(f"\n{scheme.upper()} feature count: {int(k4.feature_count)}")
        print(f"  K=4 silhouette={k4.silhouette:.4f}, CH={k4.calinski_harabasz:.4f}, DB={k4.davies_bouldin:.4f}")
        print(f"  best silhouette: K={int(best_sil.k)} score={best_sil.silhouette:.4f}")
        print(f"  best Calinski-Harabasz: K={int(best_ch.k)} score={best_ch.calinski_harabasz:.4f}")
        print(f"  best Davies-Bouldin: K={int(best_db.k)} score={best_db.davies_bouldin:.4f}")

    print("\nSaved files:")
    print("  cluster_k_validation_no_attractor_scores.csv")
    print("  cluster_k_validation_no_attractor_features_used.csv")
    print("  cluster_k4_no_attractor_profiles.csv")
    print("  cluster_k4_no_attractor_assignments.csv")


if __name__ == "__main__":
    main()
