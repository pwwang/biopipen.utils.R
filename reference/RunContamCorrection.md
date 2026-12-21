# Run contaminant RNA correction on a Seurat object

Run contaminant RNA correction on a Seurat object

## Usage

``` r
RunContamCorrection(
  object,
  method,
  decontXArgs = list(),
  scCDCArgs = list(Detection = list(), Quantification = list(), Correction = list()),
  keep_contam_assay = FALSE,
  log = NULL
)
```

## Arguments

- object:

  Seurat object

- method:

  Method to use for contaminant RNA correction. Must be one of "decontx"
  (using decontX function from the celda package) and "sccdc" (using
  scCDC package), case-insensitively.

- decontXArgs:

  Arguments to pass to decontX function from the celda package. See
  [`?celda::decontX`](https://rdrr.io/pkg/celda/man/decontX.html) for
  details. `batch`, if supplied, must be a character vector with one
  value per cell (length `ncol(object)`), not a metadata column name.
  Omit `batch` in Smart-Cyto to let the wrapper use the `Sample` column;
  passing `batch = "Sample"` as a single string fails.

- scCDCArgs:

  Arguments to pass to scCDC function from the scCDC package. It is a
  list with 3 elements: Detection, Quantification and Correction, which
  are lists of arguments to pass to the corresponding functions from the
  scCDC package: `scCDC::ContaminationDetection`,
  `scCDC::ContaminationQuantification` and
  `scCDC::ContaminationCorrection`.

- keep_contam_assay:

  Whether to keep the `Contaminated` assay (the original counts before
  contamination correction) in the object. If `FALSE` (default), the
  assay is dropped right after the correction to save memory.

- log:

  Logger

## Value

A Seurat object with contaminant RNA corrected counts in the "RNA"
assay, the original counts in the "Contaminated" assay (unless
`keep_contam_assay` is `FALSE`), and the tool used in
`@misc$contamination$tool`. For scCDC, the detected GCGs and
contamination ratios are recorded in `@misc$contamination` as well.

## Details

For `method = "decontx"`, `decontXArgs` is passed directly to
[`celda::decontX()`](https://rdrr.io/pkg/celda/man/decontX.html).
`batch` is a per-cell vector, not a metadata column name: it must have
one value per cell (length `ncol(object)`). Passing a single string such
as `batch = "Sample"` fails with
`length of Dimnames[[2]] (1) is not equal to Dim[2] (...)`.

In Smart-Cyto, omit `batch` from `decontXArgs`; the stage wrapper uses
the object's `Sample` metadata column when present. If you pass `batch`
explicitly, pass a per-cell vector such as `object$Sample`, not the
string `"Sample"`.

decontX on a large merged object can run past a 20-minute client limit.
The daemon call can continue after the client times out; inspect
`seurat_object.json` and the object before retrying. A blind retry can
run a second decontX and exhaust memory.

## Common errors

- `length of Dimnames[[2]] (1) is not equal to Dim[2] (...)`:
  `decontXArgs$batch` was a single string such as `"Sample"` instead of
  a per-cell vector. Omit `batch` (the Smart-Cyto wrapper fills it from
  `Sample`) or pass `object$Sample`.

- `OUT_OF_ME+` after a long decontX call: the client timed out before
  the daemon finished. Inspect the object and sidecar before retrying.

## Examples

``` r
# \donttest{
obj <- SeuratObject::pbmc_small
obj <- RunContamCorrection(obj, method = "decontx")
#> INFO    [2026-12-21 21:29:11] Performing contaminant RNA correction with method 'decontx' on 'SeuratProject' ...
#> --------------------------------------------------
#> Starting DecontX
#> --------------------------------------------------
#> Mon Dec 21 21:29:11 2026 .. Analyzing all cells
#> Mon Dec 21 21:29:11 2026 .... Generating UMAP and estimating cell types
#> Mon Dec 21 21:29:16 2026 .... Estimating contamination
#> Mon Dec 21 21:29:16 2026 ...... Completed iteration: 10 | converge: 0.005426
#> Mon Dec 21 21:29:16 2026 ...... Completed iteration: 20 | converge: 0.001366
#> Mon Dec 21 21:29:16 2026 ...... Completed iteration: 24 | converge: 0.0009348
#> Mon Dec 21 21:29:16 2026 .. Calculating final decontaminated matrix
#> --------------------------------------------------
#> Completed DecontX. Total time: 4.086092 secs
#> --------------------------------------------------
#> Renaming default assay from RNA to Contaminated
#> Warning: Key ‘rna_’ taken, using ‘contaminated_’ instead
# }
```
