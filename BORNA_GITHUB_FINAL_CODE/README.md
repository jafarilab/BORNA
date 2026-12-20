# BORNA Research Analysis Code

This package contains the final **research and data-analysis code** for BORNA
(BOolean network two-node dynamics via state-tRansition graph aNAlysis). It
does not contain the BORNA web app.

The code reconstructs the complete catalogue of signed two-node Boolean
networks and follows the analysis from regulatory structure to Boolean rules,
state-transition graphs (STGs), numerical features, clustering, dimensionality
reduction, figures, tables, and canalization analysis.

## Main scientific workflow

1. Define the 39 connected, non-isomorphic signed two-node graph structures.
2. Assign the permitted signed AND/OR Boolean rules in manuscript order.
3. Generate the catalogue of 95 graph-rule Boolean networks (N90-N95 are the
   AND-OR networks on the six Class 7 graphs that are not symmetric under
   exchanging A and B).
4. Evaluate all four states: `00`, `01`, `10`, and `11`.
5. Construct one synchronous and one asynchronous STG for every network.
6. Extract attractor and non-attractor descriptors from every STG.
7. Robust-scale the retained numerical features.
8. cluster the networks with K-means using `K = 4`.
9. Compute PCA, t-SNE, and UMAP coordinates and manuscript figures.
10. Generate the cluster/attractor tables and validation analyses.
11. Optionally calculate canalization for all 190 node-level update rules.

The result is a paired catalogue of **95 synchronous STGs and 95 asynchronous
STGs** derived from the same 95 Boolean networks.

## Folder contents

```text
BORNA_GITHUB_FINAL_CODE/
├── README.md
├── METHODS_AND_CODE_GUIDE.md
├── requirements.txt
├── borna_generate_final_outputs.py
├── plot_embeddings_with_pca_variance.py
├── validate_cluster_number.py
├── validate_k4_without_attractor_features.py
├── borna_canalization_analysis.py
├── BORNA_GITHUB_FINAL_RESULTS/     (outputs of the main script and validations)
├── BORNA_CANALIZATION_RESULTS/     (outputs of the canalization script)
├── visual_catalogue/               (code-drawn catalogue of all 95 networks, Figures 2-3)
└── audit/                          (independent check of every number in the manuscript)
```

## Installation

Python 3.12 was used for the final local run.

```bash
python3.12 -m venv .venv
source .venv/bin/activate
python -m pip install -r requirements.txt
```

## Run the complete BORNA analysis

From the package root, run:

```bash
python borna_generate_final_outputs.py
```

It writes `BORNA_GITHUB_FINAL_RESULTS/` beside the script.

The main script is self-contained: it generates the 39 structures and 95
Boolean networks directly in Python. It does not require the web app or an app
export.

## Run the supporting analyses

```bash
python validate_cluster_number.py
python validate_k4_without_attractor_features.py
python plot_embeddings_with_pca_variance.py
python borna_canalization_analysis.py
```

The validation scripts expect the main outputs to exist first. The included
`reference_outputs` directory contains the final checked outputs for inspection
and comparison.

## Update definitions

### Synchronous

Both nodes are evaluated from the same current state and updated together:

```text
(A, B) -> (A', B')
```

Every state therefore has one successor.

### Asynchronous

Exactly one selected node is updated from the current state:

```text
A only: (A, B) -> (A', B)
B only: (A, B) -> (A, B')
```

The resulting state becomes the current state before the next update. The
asynchronous STG stores all possible one-node transitions, while one random
trajectory would represent only one path through that STG.

Self-loops are part of the asynchronous graph: a self-loop is kept whenever
updating a node leaves the state unchanged. A fixed point is a state whose
only transitions are self-loops.

## Reproducibility

K-means, t-SNE, and UMAP use fixed random seeds. Small coordinate differences
can occur across library versions, especially for t-SNE and UMAP. The network
catalogue, truth tables, STG transitions, attractor calculations, and aggregate
counts are deterministic.

For a detailed explanation of every stage and output, read
`METHODS_AND_CODE_GUIDE.md`.

## Conventions

- Rule assignments are counted per signed graph: on the six Class 7 graphs that
  are not symmetric under exchanging A and B (G2, G4, G5, G6, G7, G9), AND-OR
  and OR-AND are different networks.
- Asynchronous STGs keep self-loops; the asynchronous Garden of Eden count is
  the number of states with no predecessor other than themselves.
