# Run SCDblFinder on a Seurat object

Run SCDblFinder on a Seurat object

## Usage

``` r
RunSeuratScDblFinder(object, ncores = 1, ...)
```

## Arguments

- object:

  Seurat object

- ncores:

  Number of cores to use

- ...:

  Additional arguments to pass to
  [scDblFinder::scDblFinder](https://plger.github.io/scDblFinder/reference/scDblFinder.html)

## Value

The Seurat object with doublet detection results in `@misc$scDblFinder`

## Details

This function passes `GetAssayData(object, layer = "counts")` as `sce`
to
[`scDblFinder::scDblFinder()`](https://plger.github.io/scDblFinder/reference/scDblFinder.html):
it is a counts matrix, not a `SingleCellExperiment`. Therefore `samples`
and `clusters` in `...` must be per-cell label vectors (for example
`object$Sample`). A single metadata column name such as `"Sample"` is
only accepted for an SCE and fails here with
`Passing a column name to the samples or clusters argument only works if sce is a SingleCellExperiment. Please pass the vector of labels.`
Smart-Cyto's stage wrapper resolves a metadata column name to its
per-cell vector before calling this function.
