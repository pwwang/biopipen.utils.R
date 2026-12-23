# Run doublet detection on a Seurat object

Run doublet detection on a Seurat object

## Usage

``` r
RunSeuratDoubletDetection(
  object,
  tool = "DoubletFinder",
  DoubletFinderArgs = list(),
  scDblFinderArgs = list(),
  filter = TRUE,
  log = NULL,
  cache = NULL
)
```

## Arguments

- object:

  Seurat object

- tool:

  Doublet detection tool. Either "DoubletFinder" or "scDblFinder"

- DoubletFinderArgs:

  Arguments to pass to
  [RunSeuratDoubletFinder](https://pwwang.github.io/biopipen.utils.R/reference/RunSeuratDoubletFinder.md).
  `ident`, if supplied, must name an existing cluster column (for
  example `seurat_clusters`), not a sample column such as `Sample`.

- scDblFinderArgs:

  Arguments to pass to
  [RunSeuratScDblFinder](https://pwwang.github.io/biopipen.utils.R/reference/RunSeuratScDblFinder.md).
  This function calls scDblFinder on a counts matrix, not a
  `SingleCellExperiment`. Pass per-cell label vectors for `samples` and
  `clusters`; a metadata column name only works on an SCE. Passing a
  single string such as `samples = "Sample"` fails with
  `Passing a column name to the samples or clusters argument only works if sce is a SingleCellExperiment. Please pass the vector of labels.`
  The Smart-Cyto wrapper expands a metadata column name such as
  `"Sample"` to its per-cell vector, so the wrapper JSON form
  `{"tool":"scDblFinder","scDblFinderArgs":{"samples":"Sample"},"filter":true}`
  is valid there.

- filter:

  Whether to filter out doublets. Default is TRUE. If you want to
  visualize the singlets and doublets, set it to FALSE so that the
  doublets are not filtered out. Then you will need to filter them out
  manually. For example:
  `object <- subset(object, subset = DoubletFinder_DropletType != "doublet")`

- log:

  Logger

- cache:

  Directory to cache the results. Set to `FALSE` to disable caching

## Value

The Seurat object with doublet detection results in `@misc$doublets`

## Prerequisites

With `tool = "DoubletFinder"` (the default), the object must already
contain a PCA reduction. Without PCA, calls fail with
`DoubletFinder requires a PCA reduction ...` or
`'pca' not found in this Seurat object`. In a pipeline that runs doublet
detection before PCA (as Smart-Cyto does), use `tool = "scDblFinder"`
unless the object already has PCA.

`DoubletFinderArgs$ident` must name an existing cell-level cluster
column (for example `seurat_clusters`); `Sample` is a sample label, not
a cluster identity. If `ident` is absent or not found, the wrapper runs
`FindNeighbors()`/`FindClusters()`, which also requires PCA.

`tool = "scDblFinder"` does not require PCA.

## Examples

``` r
# \donttest{
obj <- SeuratObject::pbmc_small
# scDblFinder does not require PCA; samples must be a per-cell label vector
obj <- RunSeuratDoubletDetection(
    obj,
    tool = "scDblFinder",
    scDblFinderArgs = list(samples = obj$groups)
)
#> INFO    [2026-12-23 20:29:21] Running doublet detection using scDblFinder ...
#> Assuming the input to be a matrix of counts or expected counts.
#> Warning: Some cells in `sce` have an extremely low read counts; note that these could trigger errors and might best be filtered out
#> 
  |                                                                            
  |                                                                      |   0%
#> Warning: Some cells in `sce` have an extremely low read counts; note that these could trigger errors and might best be filtered out
#> Warning: scDblFinder might not work well with very low numbers of cells.
#> 
  |                                                                            
  |===================================                                   |  50%
#> Warning: Some cells in `sce` have an extremely low read counts; note that these could trigger errors and might best be filtered out
#> Warning: scDblFinder might not work well with very low numbers of cells.
#> 
  |                                                                            
  |======================================================================| 100%
#> 
#> INFO    [2026-12-23 20:29:31] Filtering out doublets ...
# DoubletFinder requires an existing PCA reduction and a cluster identity
# (run only if DoubletFinder is installed; it is a Suggests/Remotes package)
if (requireNamespace("DoubletFinder", quietly = TRUE)) {
    obj$seurat_clusters <- obj$groups
    obj <- RunSeuratDoubletDetection(
        obj,
        tool = "DoubletFinder",
        DoubletFinderArgs = list(ident = "seurat_clusters")
    )
}
# }
```
