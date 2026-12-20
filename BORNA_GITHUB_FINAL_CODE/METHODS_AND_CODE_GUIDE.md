# BORNA Methods and Code Guide

## 1. Purpose of the code

BORNA studies how regulatory structure, Boolean logic, and update scheme shape
the dynamics of small Boolean networks. The code converts each network into an
STG and then converts each STG into a numerical dynamic signature. This makes
it possible to compare networks using their full state-space organization
rather than relying only on their drawings or attractor labels.

The catalogue is exhaustive within the rule conventions used in the study. It
contains two nodes, `A` and `B`, four possible directed edge positions, signed
activation/inhibition, and the final permitted AND/OR rule assignments.

## 2. From graph structures to 95 Boolean networks

For two nodes, the possible directed edge positions are:

- `A -> A`
- `A -> B`
- `B -> A`
- `B -> B`

Each edge can be activation, inhibition, or absent. There are therefore
`3^4 = 81` labelled signed matrices. Nine cases have no connection between A
and B and are excluded. Node relabelling duplicates are removed using the swap
symmetry between A and B, leaving 39 connected non-isomorphic signed graphs.

The program then assigns the permitted signed Boolean rules. A positive input
appears as the input itself, and a negative input appears as its negation.
Multiple inputs are combined using the final AND/OR conventions. These
structure-rule combinations produce the 95 networks `N01` through `N95`.
Rule assignments are counted per signed graph: AND-OR and OR-AND coincide
after exchanging A and B only on graphs that are symmetric under that
exchange. `N90`-`N95` are the AND-OR networks on the six asymmetric Class 7
graphs.

The master output is:

```text
borna_final_95_network_catalogue.csv
```

It records the network ID, structural class, graph number, signed edges, rule
code, and the update rules for A and B.

## 3. Truth tables

Each two-node network has four states:

```text
00, 01, 10, 11
```

The first digit is A and the second digit is B. State columns are written as
text so leading zeros remain visible.

The synchronous truth table evaluates both rules from the same starting state.
The asynchronous truth table reports two alternatives from each state:

- update A only;
- update B only.

These files provide the direct audit trail from Boolean rules to STG edges:

```text
borna_final_sync_truth_table_95.csv
borna_final_async_truth_table_95.csv
```

## 4. State-transition graphs

### Synchronous STGs

The synchronous graph is deterministic. Each of its four states has exactly
one outgoing transition because A and B update together.

### Asynchronous STGs

The asynchronous graph is generally nondeterministic. A state may have an
A-update successor, a B-update successor, or the same successor under both
choices. Every edge is calculated from the current state using exactly one
node rule. Later updates are calculated from the new state reached by the
previous update.

The asynchronous attractors are terminal strongly connected components: sets
of states that can reach one another and have no transition leaving the set.
A one-state terminal component is a fixed point. A larger terminal component is
an asynchronous trap component.

The transition files are:

```text
borna_final_sync_stg_transitions_95.csv
borna_final_async_stg_transitions_95.csv
```

The 95-page PDF places the signed graph and both STGs together for every
network:

```text
borna_final_sync_async_stg_catalogue_95.pdf
```

## 5. Dynamic feature extraction

Attractors are central to the analysis because they represent long-term
behaviour. The program also calculates descriptors of the rest of the STG so
networks with the same attractor label can still be distinguished.

Feature groups include:

- **Attractor features:** number of attractors, fixed points, cycles or trap
  components, attractor lengths, and attractor coverage.
- **Basin features:** average and maximum basin size, variance, and skewness.
- **Transient features:** typical and maximum distance before an attractor is
  reached.
- **Connectivity features:** degree statistics, strongly connected components,
  predecessor structure, and Garden of Eden states.
- **Transition features:** transition entropy and Hamming distance between
  connected states.
- **Sensitivity features:** Derrida-style response to a one-bit perturbation.
- **State-space organization:** common regions shared by attractor basins and
  regions specific to individual attractors.
- **Spectral descriptors:** numerical properties of the STG adjacency or
  Laplacian representation.

Raw feature files include metadata and labels. Before clustering, catalogue
identifiers such as network ID, class, and graph number are excluded. Constant
features are removed because they cannot separate networks.

```text
borna_final_sync_features_95.csv
borna_final_async_features_95.csv
borna_final_sync_scaled_features.csv
borna_final_async_scaled_features.csv
```

## 6. Scaling and dimensionality reduction

The retained numerical features have different units and ranges. They are
scaled using the median and interquartile range, which reduces the influence of
extreme values.

Three two-dimensional views are calculated:

- **PCA** summarizes the largest linear sources of variance and provides
  interpretable component loadings.
- **t-SNE** emphasizes local neighborhoods and helps show groups of networks
  with similar feature profiles.
- **UMAP** provides another nonlinear neighborhood view and often preserves
  more of the wider arrangement than t-SNE.

PCA, t-SNE, and UMAP are visual summaries. K-means is fitted to the full scaled
feature matrix rather than to the two-dimensional coordinates.

## 7. Why four clusters are used

The code evaluates several values of K using silhouette scores and the elbow
pattern in within-cluster sum of squares. `K = 4` gives a useful balance between
separating major dynamic regimes and avoiding small fragmented groups.

The four-cluster result is also tested after all attractor-related features are
removed. A meaningful four-group structure remains, supporting the conclusion
that clustering reflects broader STG organization and is not only reproducing
attractor categories.

Relevant scripts:

```text
validate_cluster_number.py
validate_k4_without_attractor_features.py
```

## 8. Cluster interpretation

After K-means assigns each network to a cluster, the program cross-tabulates
cluster membership with independently calculated attractor categories. The
clusters are created from the full numerical feature matrix; attractor labels
are used afterward to interpret the groups.

Outputs include:

```text
borna_final_sync_cluster_assignments.csv
borna_final_async_cluster_assignments.csv
borna_final_table2_sync_cluster_attractor_types.csv
borna_final_table3_async_cluster_attractor_types.csv
borna_final_tables_2_3_latex.tex
```

## 9. Figures and coordinates

The code saves both the coordinates and the publication figures:

```text
borna_final_sync_embedding_coordinates.csv
borna_final_async_embedding_coordinates.csv
borna_final_figure4_sync_pca_tsne_umap.png
borna_final_figure5_async_pca_tsne_umap.png
```

The variance-labelled plotting script generates PNG and SVG versions that show
the PCA variance values directly with the figure.

## 10. Canalization extension

The optional canalization script reconstructs each node rule's four-output
truth table and asks whether fixing one input to a particular value forces the
output regardless of the other input.

It reports:

- essential input count;
- canalizing variables and values;
- canalizing depth;
- constant rules;
- one-input canalizing rules;
- two-input nested canalizing rules;
- network-level canalization summaries;
- associations with synchronous and asynchronous attractor descriptors.

For this catalogue, all 190 node rules are canalizing under the stated
definition. The useful differences therefore concern canalizing depth,
essential inputs, and constant-rule content rather than a binary
canalizing/non-canalizing division.

## 11. What each Python file does

### `borna_generate_final_outputs.py`

The main end-to-end pipeline. It defines the graph catalogue and rule catalogue,
builds truth tables and STGs, calculates features and attractors, performs
scaling/clustering/embedding, validates aggregate counts, and writes the main
CSV, image, LaTeX, and PDF outputs.

### `validate_cluster_number.py`

Runs the elbow and silhouette checks across candidate K values and saves the
validation scores and figure.

### `validate_k4_without_attractor_features.py`

Removes attractor-related columns, repeats the K validation, and checks whether
four clusters remain supported by non-attractor STG organization.

### `plot_embeddings_with_pca_variance.py`

Reads the generated feature/assignment data and produces manuscript-quality
PCA, t-SNE, and UMAP panels with PCA explained variance displayed.

### `borna_canalization_analysis.py`

Calculates rule-level and network-level canalization for all 95 networks and
compares those descriptors with synchronous and asynchronous attractors.

## 12. Scientific limits

The exhaustive claim applies to the two-node signed structures and rule
conventions defined in this project. It does not enumerate all 256 possible
pairs of arbitrary two-input Boolean truth tables. The catalogue deliberately
uses signed, biologically interpretable AND/OR rules consistent with each
regulatory graph.

The two-node catalogue is a reference system for testing dynamic signatures.
Applying it to larger Boolean models requires an explicit mapping from a larger
network to an effective two-node motif and validation against the full model.
