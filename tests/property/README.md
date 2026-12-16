# Property tests

These tests encode general invariants restored by historical bug fixes in
biopipen.utils.R: round-trip and idempotency of table/cache/object helpers,
deterministic cache signatures, option/argument inheritance, metadata and
attribute preservation, argument validation and error reporting, ordering
stability, alias equivalence, and no silent loss or mutation in Seurat marker,
scale-data, DE and module-scoring helpers.

Run them from the package root with:

```sh
/home/pwwang/miniconda3/bin/Rscript --vanilla -e 'testthat::test_local(".", filter="property", reporter="summary")'
```

Generators are base-R deterministic functions in `tests/testthat/helper-property.R`
(and inline loops in each test); every `test_that()` sets `set.seed(20261216)`
and checks 10-25 generated cases. Tests are offline, use only `tempdir()` for
temporary files and require no packages beyond those already in Suggests/Imports.

`mapping.json` maps every commit in `propdata/fixes.json` to its property test
(or records why no test applies); `MAPPING.md` is generated from it.
