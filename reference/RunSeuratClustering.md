# Run seurat unsupervised clustering

Run seurat unsupervised clustering

## Usage

``` r
RunSeuratClustering(
  object,
  RunPCAArgs = list(),
  RunUMAPArgs = list(),
  RunTSNEArgs = NULL,
  FindNeighborsArgs = list(),
  FindClustersArgs = list(),
  log = NULL,
  cache = NULL
)
```

## Arguments

- object:

  Seurat object

- RunPCAArgs:

  Arguments to pass to
  [`Seurat::RunPCA()`](https://satijalab.org/seurat/reference/RunPCA.html)

- RunUMAPArgs:

  Arguments to pass to
  [`Seurat::RunUMAP()`](https://satijalab.org/seurat/reference/RunUMAP.html).
  `RunUMAPArgs$features` can be a character vector of features directly
  used for UMAP, or a list with the following fields:

  - `order`: The order of the markers to use for UMAP, e.g.
    "desc(abs(avg_log2FC))"

  - `n`: The number of total features to use for UMAP, e.g. 30 If
    `RunUMAPArgs$features` is a list, it will run
    [`RunSeuratDEAnalysis()`](https://pwwang.github.io/biopipen.utils.R/reference/RunSeuratDEAnalysis.md)
    to get the markers for each group, and then select the top
    `n`/`ngroups` features for each group based on the `order` field.

- RunTSNEArgs:

  Arguments to pass to
  [`RunSeuratTSNE()`](https://pwwang.github.io/biopipen.utils.R/reference/RunSeuratTSNE.md).
  If `NULL` (default), t-SNE is skipped; if a list, runs t-SNE after
  UMAP using
  [`RunSeuratTSNE()`](https://pwwang.github.io/biopipen.utils.R/reference/RunSeuratTSNE.md).

- FindNeighborsArgs:

  Arguments to pass to
  [`Seurat::FindNeighbors()`](https://satijalab.org/seurat/reference/FindNeighbors.html)
  `dims` is shared between `FindNeighbors` and `RunUMAP` by default
  (same default `1:min(30, ceiling(ncells/3), ncol(reduction))`); if
  both are set and differ a warning is logged.

- FindClustersArgs:

  Arguments to pass to
  [`Seurat::FindClusters()`](https://satijalab.org/seurat/reference/FindClusters.html)

- log:

  Logger

- cache:

  Directory to cache the results. Set to `FALSE` to disable caching

## Value

The Seurat object with clustering results

## Examples

``` r
# \donttest{
obj <- RunSeuratClustering(SeuratObject::pbmc_small)
#> INFO    [2026-12-23 20:29:12] Running RunPCA (npcs=50, dims=1:30) ...
#> Warning: You're computing too large a percentage of total singular values, use a standard svd instead.
#> Warning: Requested number is larger than the number of available items (20). Setting to 20.
#> Warning: Requested number is larger than the number of available items (20). Setting to 20.
#> Warning: Requested number is larger than the number of available items (20). Setting to 20.
#> Warning: Requested number is larger than the number of available items (20). Setting to 20.
#> Warning: Requested number is larger than the number of available items (20). Setting to 20.
#> PC_ 1 
#> Positive:  SDPR, PF4, PPBP, TUBB1, CA2, TREML1, MYL9, PGRMC1, RUFY1, PARVB 
#> Negative:  HLA-DPB1, HLA-DQA1, S100A9, S100A8, GNLY, RP11-290F20.3, CD1C, AKR1C3, IGLL5, VDAC3 
#> PC_ 2 
#> Positive:  HLA-DPB1, HLA-DQA1, S100A8, S100A9, CD1C, RP11-290F20.3, PARVB, IGLL5, MYL9, SDPR 
#> Negative:  GNLY, AKR1C3, VDAC3, PGRMC1, TUBB1, PF4, TREML1, RUFY1, CA2, PPBP 
#> PC_ 3 
#> Positive:  HLA-DQA1, CD1C, IGLL5, HLA-DPB1, RUFY1, PF4, VDAC3, SDPR, TREML1, CA2 
#> Negative:  S100A9, S100A8, RP11-290F20.3, AKR1C3, PARVB, GNLY, PPBP, PGRMC1, MYL9, TUBB1 
#> PC_ 4 
#> Positive:  CD1C, AKR1C3, S100A8, GNLY, HLA-DPB1, HLA-DQA1, S100A9, PGRMC1, RUFY1, SDPR 
#> Negative:  IGLL5, RP11-290F20.3, VDAC3, PPBP, TUBB1, TREML1, PF4, CA2, PARVB, MYL9 
#> PC_ 5 
#> Positive:  MYL9, PARVB, IGLL5, TREML1, AKR1C3, PGRMC1, HLA-DPB1, S100A9, TUBB1, PF4 
#> Negative:  VDAC3, RP11-290F20.3, RUFY1, CD1C, HLA-DQA1, CA2, S100A8, PPBP, GNLY, SDPR 
#> INFO    [2026-12-23 20:29:13] Running FindNeighbors (reduction=pca, dims=1:19) ...
#> Computing nearest neighbor graph
#> Computing SNN
#> INFO    [2026-12-23 20:29:14] Running FindClusters ...
#> INFO    [2026-12-23 20:29:14]   applying resolution: 0.8
#> Modularity Optimizer version 1.3.0 by Ludo Waltman and Nees Jan van Eck
#> 
#> Number of nodes: 80
#> Number of edges: 2430
#> 
#> Running Louvain algorithm...
#> Maximum modularity in 10 random starts: 0.3643
#> Number of communities: 2
#> Elapsed time: 0 seconds
#> INFO    [2026-12-23 20:29:15]   Found clusters (with resolution 0.8):
#> INFO    [2026-12-23 20:29:15]    | c1(43), c2(37)
#> INFO    [2026-12-23 20:29:15] Running RunUMAP ...
#> INFO    [2026-12-23 20:29:15]   reduction=pca, dims=1:19, umap.method=uwot, n.neighbors=30
#> 20:29:15 UMAP embedding parameters a = 0.9922 b = 1.112
#> 20:29:15 Read 80 rows and found 19 numeric columns
#> 20:29:15 Using Annoy for neighbor search, n_neighbors = 30
#> 20:29:15 Building Annoy index with metric = cosine, n_trees = 50
#> 0%   10   20   30   40   50   60   70   80   90   100%
#> [----|----|----|----|----|----|----|----|----|----|
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> *
#> |
#> 20:29:15 Writing NN index file to temp file /tmp/RtmpFHbdj0/file2d193effd6a4
#> 20:29:15 Searching Annoy index using 1 thread, search_k = 3000
#> 20:29:15 Annoy recall = 100%
#> 20:29:16 Commencing smooth kNN distance calibration using 1 thread
#>  with target n_neighbors = 30
#> 20:29:16 7 smooth knn distance failures
#> 20:29:18 Initializing from normalized Laplacian + noise (using RSpectra)
#> 20:29:18 Commencing optimization for 500 epochs, with 2664 positive edges
#> 20:29:18 Using rng type: pcg
#> 20:29:19 Optimization finished
GetIdentityColumn(obj)
#> Warning: [GetIdentityColumn] Using 'seurat_clusters' as the identity column, other candidates: seurat_clusters.0.8
#> [1] "seurat_clusters"
table(obj$seurat_clusters)
#> 
#> c1 c2 
#> 43 37 
# }
```
