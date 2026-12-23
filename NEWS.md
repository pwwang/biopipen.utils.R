## 0.5.6

- fix(scrna): `RunSeuratClustering()` and `RunSeuratSubClustering()` now resolve a single `dims`
  that is shared by `FindNeighbors` and `RunUMAP` (default `1:min(30, ceiling(ncells/3), ncol(reduction))`).
  Previously `FindNeighbors` silently used Seurat's default `1:10` while `RunUMAP` used `1:30`, so the
  clusters and the UMAP were computed in different subspaces. A warning is logged when both are set
  to different ranges.
- docs: sync inherited Rd for VizDEGs and RunEnrichment

## 0.5.5

- ci: fix red build - pin RcppEigen for celda, refresh re-exports.Rd (#6)
- test: property tests for historical bug fixes (#8)
- test: implicit invariants audit: proofs, argued-only invariants and minimized counterexamples (#9)
- perf: lazy-load scplotter, plotthis and enrichit namespaces in biopipen.utils (namespace load ~2.5x faster) (#7)
- docs(scrna): document decontX batch, doublet prerequisites, and DE preflight errors (#10)

## 0.5.4

### Bug fixes

* `RunDEGAnalysis()` reported the fold change as `ident_2 / ident_1` instead of
  `ident_1 / ident_2`. The factor levels were ordered `c(ident_1, ident_2)`, and both
  engines return the last coefficient (`DESeq2::results()` with no contrast,
  `edgeR::glmLRT(coef = 2)`), which under treatment coding is the second level versus the
  first. A positive `log2FC` therefore meant "higher in `ident_2`" — the opposite of the
  documented meaning and the opposite of `MarkersFinder`, which hands `ident_1` to Seurat's
  `ident.1`, where positive means higher in `ident_1`.

  **This flips the sign of every `log2FC` produced by `RunDEGAnalysis()`, including all
  `PseudoBulkDEG` output in biopipen pipelines.** `p_val`, `p_val_adj`, `baseMean`, `lfcSE`
  and `stat` change sign where applicable but not in magnitude; only the direction of the
  effect changes. Re-run affected analyses, or invert the sign when reading old results.

