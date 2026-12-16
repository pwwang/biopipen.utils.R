# Property-test mapping for biopipen.utils.R

- Repo: biopipen.utils.R
- Branch: property-tests
- Base: origin/master
- Run command: `cd /home/pwwang/github/.r-opt-run/biopipen.utils.R/prop && /home/pwwang/miniconda3/bin/Rscript --vanilla -e 'testthat::test_local("/home/pwwang/github/.r-opt-run/biopipen.utils.R/prop", filter="property", reporter="summary", stop_on_failure=FALSE)'`
- Test count: 21
- Pre-fix verification: each test was run in a detached worktree at its primary fix's parent commit (see tests/property/verification.json for the raw outcomes).
- Pre-fix outcomes: {'failed_pre_fix': 12, 'load_or_run_error_pre_fix': 2, 'errored_pre_fix': 7}

## Per-test invariants

### `tests/testthat/test-property-core.R::Cache signatures are deterministic and injective and caches round-trip data`

- Invariant: Cache signatures are a deterministic, injective fingerprint of object structure and saved caches round-trip identical values.
- Primary fix: `203533b3a8e5e9d1f6d6bae00d2172d8888ec3b3` (fix: update .sig_str function to improve object string representation for caching)
- Pre-fix commit: `d0c202feb273f67c4f8b6c2c6d3520a3e5c3114a`
- Pre-fix demonstration: confirmed: FAILED at pre-fix d0c202feb2
- Related commits: `203533b3a8e5e9d1f6d6bae00d2172d8888ec3b3`, `a29eaf3860d156e25d137551f58927836a757490`, `4c4f5d1039b3c369e6c18105a57284aaf116723e`, `334312b3bf868975a6b9880200c1549d95bf186d`, `438623ff08ada3b01bea2d1f0926b7d878255633`, `d5e7d6abdf3fe47bc7cbccf6cacc36e500489c0b`, `920ce022244f488d6140562cf2f2f8434af6b43d`, `2b7cc566234b6d94e8a08864a8ac2e1cbd323e75`, `888e6bac6db77580352c4ed29176561f5edcf5bc`

### `tests/testthat/test-property-core.R::Reporter$image returns well-formed components for static and interactive plots`

- Invariant: Reporter$image returns a well-formed image or plotly component with exactly the requested download entries.
- Primary fix: `9266177a6fd476f90e8658fb0d8683209e742410` (fix: make Reporter$image() return neat image component)
- Pre-fix commit: `73d97c4adccb42eeba85277fe45ebe7df60b307e`
- Pre-fix demonstration: not demonstrated: package load/run error at pre-fix 73d97c4adc
- Related commits: `9266177a6fd476f90e8658fb0d8683209e742410`

### `tests/testthat/test-property-core.R::write_table/read_table round-trip preserves data, factor levels and literal names`

- Invariant: write_table/read_table round-trip preserves values, types, factor levels and literal column names for annotated and plain tables.
- Primary fix: `1a0d6a02262fb0bdd2de131741634b15a9a5264f` (fix(read_write_table): use read.delim instead of read.table for read_table/write_table)
- Pre-fix commit: `d821265e9c3137a836945d401edc250a4ada5995`
- Pre-fix demonstration: confirmed: FAILED at pre-fix d821265e9c
- Related commits: `1a0d6a02262fb0bdd2de131741634b15a9a5264f`, `5e46310f2f9b660f1ceb9178b212671e12c223d8`, `75719fd78754804bf48ad4c014852fb41a224040`

### `tests/testthat/test-property-core.R::case_info builds sectioned prefixes with hyphen slugs and creates targets`

- Invariant: case_info composes sectioned prefixes from hyphen slugified segments, strips sections from the name and creates the target path.
- Primary fix: `5f9b84e640a9d9101aca85f04db42b706d024426` (fix(case_info): update prefix generation to use hyphen for section slugs)
- Pre-fix commit: `c4f56139389cd88f4a92529127bdd9676aee33e0`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix c4f5613938
- Related commits: `5f9b84e640a9d9101aca85f04db42b706d024426`, `98ca3c6495eed50a684ffa4783942f1cb97aad3d`

### `tests/testthat/test-property-core.R::run_command exposes the original output when a command fails`

- Invariant: run_command reports the failing exit code while streaming the command's original output to stderr in full.
- Primary fix: `d477e8d82ccba1ee0623eae9a1b55e79087afe43` (0.5.0 (#5))
- Pre-fix commit: `ea2c82d5a2cd57526d6fc10a3642f410a9cc70ec`
- Pre-fix demonstration: confirmed: FAILED at pre-fix ea2c82d5a2
- Related commits: `d477e8d82ccba1ee0623eae9a1b55e79087afe43`

### `tests/testthat/test-property-core.R::require_package uses Python distribution metadata for installed packages`

- Invariant: require_package for Python accepts distributions present in importlib.metadata even without an importable module and rejects missing ones.
- Primary fix: `7f49d162a6fef18af9fe95878e82aebe4ff392b7` (fix(require_package): update import command to use importlib.metadata for package checking)
- Pre-fix commit: `822310d7336488e1bbd018c33397ea13b7cf5f7d`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix 822310d733
- Related commits: `7f49d162a6fef18af9fe95878e82aebe4ff392b7`

### `tests/testthat/test-property-modules.R::RunModuleScoring preserves existing metadata and names unnamed or repeated modules stably`

- Invariant: RunModuleScoring preserves existing metadata columns and keeps each repeated module's columns distinct and stably named.
- Primary fix: `0db45dc7e39a2ea801c02969a5a7c88dad816cc7` (fix(RunModuleScoring): preserve existing column names when adding cell cycle scores)
- Pre-fix commit: `23f27d72103bf1da863f23ff53f8250ac850e250`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 23f27d7210
- Related commits: `0db45dc7e39a2ea801c02969a5a7c88dad816cc7`

### `tests/testthat/test-property-scrna.R::marker converters preserve direction semantics and canonical columns`

- Invariant: Marker converters canonicalize columns, map direction aliases consistently and preserve positive/negative gene semantics in every target format.
- Primary fix: `76b0a7d99cd965b0e38abb2c33f51c5a1e2ca9dc` (feat(scrna-markers): move the universal marker-table helpers and majority_vote from biopipen (#3))
- Pre-fix commit: `979e0f52ab391072651058fa0ced50b2fdca5d83`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix 979e0f52ab
- Related commits: `76b0a7d99cd965b0e38abb2c33f51c5a1e2ca9dc`

### `tests/testthat/test-property-scrna.R::marker filters and majority_vote are sound and deterministic`

- Invariant: Marker filters select exactly the matching rows or error loudly, and majority_vote returns the per-cluster mode ignoring unknown and NA labels.
- Primary fix: `76b0a7d99cd965b0e38abb2c33f51c5a1e2ca9dc` (feat(scrna-markers): move the universal marker-table helpers and majority_vote from biopipen (#3))
- Pre-fix commit: `979e0f52ab391072651058fa0ced50b2fdca5d83`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix 979e0f52ab
- Related commits: `76b0a7d99cd965b0e38abb2c33f51c5a1e2ca9dc`

### `tests/testthat/test-property-scrna.R::sctype_score is finite with zero-variance marker genes and equivalent empty gs2`

- Invariant: sctype_score returns finite per-cell-type scores when marker genes have zero variance and treats empty negative sets like NULL.
- Primary fix: `5c4507d560af6845e2065bb9c270a4a161bcc31e` (fix(sctype_score): add guards for zero-variance genes and empty score matrices)
- Pre-fix commit: `930eb5976b7a6709ce6946c27335293f102d8db8`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 930eb5976b
- Related commits: `5c4507d560af6845e2065bb9c270a4a161bcc31e`

### `tests/testthat/test-property-scrna.R::.expand_number, .expand_findclusters_resolution and .recode_clusters preserve ordering`

- Invariant: Resolution and cluster helpers expand numeric specs, collapse duplicates keeping the last occurrence and recode cluster levels in order.
- Primary fix: `d86449ed10371e6ffb1f2536ebb0bd95f996cc12` (fix(RunSeuratClustering): implement resolution expansion for FindClusters)
- Pre-fix commit: `b7cb773f88d777d16a31e95d6e1eabe9db3ff1b4`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix b7cb773f88
- Related commits: `d86449ed10371e6ffb1f2536ebb0bd95f996cc12`, `bc3d343667610a0140e3dd807694a01220351399`, `17659a94ff30819cdbd2f6537b91f338c8533211`

### `tests/testthat/test-property-scrna.R::.load_expression_data reports the sample and missing path`

- Invariant: .load_expression_data's stop message includes both the sample name and the missing path.
- Primary fix: `a3aaf09d954a5700dcd0e8c89d1a0e5549be1207` (fix: fix the stop message of .load_expression_data)
- Pre-fix commit: `441c405f03b2168389d95eb00ebb1214db64dfb3`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 441c405f03
- Related commits: `a3aaf09d954a5700dcd0e8c89d1a0e5549be1207`, `958ff4c691d3ec8f9bf9c699c610cd6b71e427ae`

### `tests/testthat/test-property-scrna.R::GetIdentityColumn picks the shortest/keyword candidate and return_all returns all matches`

- Invariant: GetIdentityColumn returns all matching metadata columns with the shortest keyword-preferred candidate chosen by default.
- Primary fix: `71e90a6866fb375637850500f41901f3d5fd3d91` (fix(GetIdentityColumn): return the shortest matching column name if multiple candidates are found)
- Pre-fix commit: `049287b51ea9e62b513f2af91a6cf21dac04ac3d`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 049287b51e
- Related commits: `71e90a6866fb375637850500f41901f3d5fd3d91`, `abefc4fa759d0b324ff32c526367825251355e99`

### `tests/testthat/test-property-scrna.R::EnsureSeuratScaleData merges missing rows without touching existing rows or metadata names`

- Invariant: EnsureSeuratScaleData adds only missing features, preserves existing scale.data rows and ignores metadata column names.
- Primary fix: `8d66b8314f257e7e459aaa6c4b311e6ac24318da` (fix(EnsureSeuratScaleData): exclude metadata column names from missing features check)
- Pre-fix commit: `4a7d6fef4e7f426d8a5721bd4d316a54887739a1`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix 4a7d6fef4e
- Related commits: `8d66b8314f257e7e459aaa6c4b311e6ac24318da`, `50630a8f7fe86163c4ca3db9ce3b1b1b16e8baf2`, `55e4e26b7f38ebff174d82d81a22e4fe3ebfe646`, `265149e25ddf65152b2f98e0406091b77a49f600`, `93c0d5f9cf5213b7c685a36ef88049ad2d587108`, `031020050efff0472ec1d16dc82c328b946b8fdd`, `c7eff448414314902ebdf3c7b8bd00063513b52f`

### `tests/testthat/test-property-scrna.R::RunSeuratUMAP forwards and records the resolved reduction and umap-learn metric`

- Invariant: RunSeuratUMAP resolves the reduction (explicit, integrated_new_reduction, pca) into RunUMAPArgs, records it and defaults umap-learn's metric to correlation.
- Primary fix: `d50de6d78dd0fd70083bcc52a0b72812613e53fa` (fix(RunSeuratUMAP): pass the resolved reduction to RunUMAP)
- Pre-fix commit: `d477e8d82ccba1ee0623eae9a1b55e79087afe43`
- Pre-fix demonstration: confirmed: FAILED at pre-fix d477e8d82c
- Related commits: `d50de6d78dd0fd70083bcc52a0b72812613e53fa`, `3ba941e7495a7a06e77b8b1727cc3aea9d7c72a8`, `8c11abc388cd9b78874474d4b2eac7de56057806`, `d46e3ace497209f051a3305fc97c2d6830c03f6d`, `c567355a3393470ff08603ff18e87c8adbd8075b`, `01c8ac119c9f40f977b2d306c698142b32c38143`, `58a8a4b05c8631481fbb8d411bb8c9003f9ed9d5`, `4f5afa280b3c33a808d56d9db7c1a233f2465d0c`

### `tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis missing identities warn and return an empty result or error`

- Invariant: RunSeuratDEAnalysis returns a structured empty result with a warning when requested identities are missing and error=FALSE, or errors when error=TRUE.
- Primary fix: `28f9c39c9a043fd55a3eb901242dff1f9c4f4fd0` (fix(RunSeuratDEAnalysis): enhance error handling for ident_1 and ident_2 with warnings and empty result return)
- Pre-fix commit: `fc16d0dbcde8dafe481e741cbdb145a8557507c9`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix fc16d0dbcd
- Related commits: `28f9c39c9a043fd55a3eb901242dff1f9c4f4fd0`, `990cfa6839ba1a2f7298938b2939cb4ee279c07e`, `1e3eaf91b7db3a46bd1218acabe85a8a73cffd2b`, `de4e80b8b8973f227a733397a9aecd89d0ec3282`, `e99435995a415c75aca5111a5fee139283dc50ab`, `e77f59b1e104f595ba2b3f44b0eff077aed658c9`, `0d0539af3b24ae4a852a2e680448ff176e29e016`, `5adb9cc36f3b02af8bb914ac40814efb5210ff40`, `477056d03c96cdcb3dcd74ecbf7b778c765f4f89`

### `tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis replaces infinite avg_log2FC with finite sentinels`

- Invariant: RunSeuratDEAnalysis maps +/-Inf avg_log2FC to finite sentinels just beyond the finite extremes (or +/-9 when none) leaving finite values unchanged.
- Primary fix: `3b693925f9b5d9afb391e9c6ac1a7f3e0f063e9e` (fix(RunSeuratDEAnalysis): handle +Inf/-Inf values in avg_log2FC to make visualization works)
- Pre-fix commit: `c520ced6c32e8eabcb730d4467826a029ca80cc9`
- Pre-fix demonstration: confirmed: FAILED at pre-fix c520ced6c3
- Related commits: `3b693925f9b5d9afb391e9c6ac1a7f3e0f063e9e`

### `tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis cache separates results computed on different assays`

- Invariant: RunSeuratDEAnalysis cache keys include the assay so results computed on different assays do not collide.
- Primary fix: `d0c202feb273f67c4f8b6c2c6d3520a3e5c3114a` (fix: include assay parameter in cache for RunSeuratDEAnalysis function)
- Pre-fix commit: `888e6bac6db77580352c4ed29176561f5edcf5bc`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 888e6bac6d
- Related commits: `d0c202feb273f67c4f8b6c2c6d3520a3e5c3114a`

### `tests/testthat/test-property-scrna.R::ConvertAnnDataToSeurat accepts .Rds and other documented outfile extensions`

- Invariant: ConvertAnnDataToSeurat accepts all documented case variants of outfile extensions including .Rds and rejects unknown ones.
- Primary fix: `171fee3c73ed28dde9a257c1387ee1f841ba8d34` (fix: support .Rds file when an RDS file is involved)
- Pre-fix commit: `82f3c85a87ccd415fc11ce4967a379ab0b9eadef`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 82f3c85a87
- Related commits: `171fee3c73ed28dde9a257c1387ee1f841ba8d34`

### `tests/testthat/test-property-scrna.R::AddSeuratCommand records the exact name, params, call string, assay and timestamp`

- Invariant: AddSeuratCommand records the supplied name, params, call string, assay and timestamp verbatim in the object's commands.
- Primary fix: `98bb602ea5ffea499778117836544a951e6c40a3` (fix: add time.stamp parameter to AddSeuratCommand and ensure consistent timestamp usage in FinishSeuratQC)
- Pre-fix commit: `f2620616a60052824e0eb1c048277bcfc578f38c`
- Pre-fix demonstration: not demonstrated: package load/run error at pre-fix f2620616a6
- Related commits: `98bb602ea5ffea499778117836544a951e6c40a3`

### `tests/testthat/test-property-scrna.R::RunDEGAnalysis puts ident_1 last so log2FC is ident_1 / ident_2`

- Invariant: RunDEGAnalysis puts ident_1 last in the grouping factor so positive log2FC denotes higher expression in ident_1.
- Primary fix: `2ad92e56f63dd11f9c16be7c079b11a2e749e932` (fix(RunDEGAnalysis): report log2FC as ident_1 / ident_2)
- Pre-fix commit: `2ccba67cca1a6904e6bc36d6878c2912096563e6`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 2ccba67cca
- Related commits: `2ad92e56f63dd11f9c16be7c079b11a2e749e932`

## Per-commit mapping

| sha | date | module | subject | test / reason |
|---|---|---|---|---|
| 9c7bfa8c28 | 2026-12-11 | - | ci: fix red build - pin RcppEigen for celda, refresh re-exports.Rd (#6) | unmapped: CI workflow pin and generated re-exports Rd refresh only |
| 2ad92e56f6 | 2026-12-11 | R/rnaseq.R | fix(RunDEGAnalysis): report log2FC as ident_1 / ident_2 | tests/testthat/test-property-scrna.R::RunDEGAnalysis puts ident_1 last so log2FC is ident_1 / ident_2 |
| d50de6d78d | 2026-11-18 | R/scrna-clustering.R | fix(RunSeuratUMAP): pass the resolved reduction to RunUMAP | tests/testthat/test-property-scrna.R::RunSeuratUMAP forwards and records the resolved reduction and umap-learn metric |
| d477e8d82c | 2026-11-14 | R/calling.R | 0.5.0 (#5) | tests/testthat/test-property-core.R::run_command exposes the original output when a command fails |
| 1abaef54e3 | 2026-11-14 | R/scrna-interop.R | fix(ConvertAnnDataToSeurat): read the nullable string columns of anndata >= 0.13 h5ad files | unmapped: fix targets anndata >= 0.13 binary HDF5 nullable-string layout; needs external h5ad fixture not constructible with a deterministic base-R generator |
| 7d099ef5d2 | 2026-11-13 | R/scrna-celltype-annotation.R | fix(sctype_score): use utils::tail for safer tail operation on usable levels | unmapped: defensive utils::tail namespace qualification in sctype marker level selection; no behavioural invariant observable without a full marker-DB annotation run |
| a3aaf09d95 | 2026-10-30 | R/scrna-utils.R | fix: fix the stop message of .load_expression_data | tests/testthat/test-property-scrna.R::.load_expression_data reports the sample and missing path |
| 259c878a28 | 2026-10-14 | - | test: Skip ScInfeR runner tests when ScInfeR is not installed (#4) | unmapped: test-only change skipping optional ScInfeR runner tests when ScInfeR is absent |
| 5c4507d560 | 2026-09-30 | R/scrna-celltype-annotation.R | fix(sctype_score): add guards for zero-variance genes and empty score matrices | tests/testthat/test-property-scrna.R::sctype_score is finite with zero-variance marker genes and equivalent empty gs2 |
| 081e2da74c | 2026-09-22 | R/scrna-celltype-annotation.R | fix(RunCellTypeAnnotation): patch ScInfeR's subtype_classification to handle all-zero marker columns | unmapped: requires optional ScInfeR package (not installed) to exercise the patched subtype_classification |
| 0dd00f8b4e | 2026-09-18 | R/scrna-celltype-annotation.R | fix(sctype_score): enhance assay and layer handling for GetAssayData calls | unmapped: assay/layer argument resolution inside .run_celltypeannotation_sctype; requires full marker-DB Seurat annotation run rather than a standalone helper |
| d728a19d44 | 2026-09-18 | R/scps.R | fix(GS_PCA_Calculation): improve error handling for unscaled genes and ensure scaling | unmapped: requires Bioconductor package GSEABase (not installed) for GS_PCA_Calculation |
| bac5caa542 | 2026-09-18 | R/scrna-viz.R | fix(VizDEGs): restrict plot types to 'heatmap' and 'dot' for scale.data recovery | unmapped: plot-type guard around scale.data recovery in VizDEGs depends on scplotter plotting internals, not a pure data invariant |
| 4c5db282e0 | 2026-09-17 | R/scrna-celltype-annotation.R | fix(sctype_score): add cellmatch from scCATCH for marker assignment | unmapped: requires scCATCH cellmatch database (package not installed) to exercise cellmatch assignment |
| 76b0a7d99c | 2026-09-17 | R/biopipen.utils-package.R | feat(scrna-markers): move the universal marker-table helpers and majority_vote from biopipen (#3) | tests/testthat/test-property-scrna.R::marker converters preserve direction semantics and canonical columns |
| 50630a8f7f | 2026-09-06 | R/scrna-macros.R | fix(EnsureSeuratScaleData): remove GetResidual import and update residual handling logic | tests/testthat/test-property-scrna.R::EnsureSeuratScaleData merges missing rows without touching existing rows or metadata names |
| 8d66b8314f | 2026-09-05 | R/scrna-macros.R | fix(EnsureSeuratScaleData): exclude metadata column names from missing features check | tests/testthat/test-property-scrna.R::EnsureSeuratScaleData merges missing rows without touching existing rows or metadata names |
| 0db45dc7e3 | 2026-08-28 | R/scrna-macros.R | fix(RunModuleScoring): preserve existing column names when adding cell cycle scores | tests/testthat/test-property-modules.R::RunModuleScoring preserves existing metadata and names unnamed or repeated modules stably |
| f17517c770 | 2026-08-28 | R/scrna-macros.R | fix(RunModuleScoring): handle unnamed gene sets and suppress warnings in tests | unmapped: fix targets GSVA >= 2.0 named gene-set path in .RunModuleScoringMatrix; GSVA is not installed in the offline environment |
| 55e4e26b7f | 2026-08-28 | R/scrna-macros.R | fix(scrna-macros): specify assay parameter in SetAssayData call in EnsureSeuratScaleData function | tests/testthat/test-property-scrna.R::EnsureSeuratScaleData merges missing rows without touching existing rows or metadata names |
| cb97eadac0 | 2026-08-28 | - | fix(ci): add github::sgsokol/Deriv@v4.2.0 to extra-packages in main.yml | unmapped: CI workflow extra-packages update only |
| d0cbe01dba | 2026-08-28 | R/rnaseq.R | fix(VizBulkDEGs): set center_zero to FALSE in feature_stat_plot | unmapped: plot style argument forwarded to scplotter internal .feature_stat_plot; rendering behavior not a pure data invariant |
| e32bc81f2e | 2026-08-28 | R/scps.R | fix(scps): use methods::is for GeneSetCollection checks in GS_PCA_Calculation and GS_Experssion_Calculation | unmapped: requires Bioconductor package GSEABase (not installed) for GeneSetCollection checks |
| 8cc2ec5cd2 | 2026-08-28 | R/scrna-macros.R | fix(RunModuleScoring): specify Seurat namespace for NormalizeData and add example output | unmapped: Seurat namespace qualification on NormalizeData and example documentation only; no behavioural difference with Seurat imported |
| dfd77cd17d | 2026-08-22 | R/scrna-macros.R | fix(LoadSeuratAndPerformQC): handle factor levels in metadata | unmapped: LoadSeuratAndPerformQC file-loading pipeline needs on-disk 10X/H5/loom fixtures; factor-level metadata branch is not a standalone helper |
| 93c0d5f9cf | 2026-08-19 | R/scrna-macros.R | fix(EnsureSeuratScaleData): handle cases with insufficient cells in SCT models to prevent crashes | tests/testthat/test-property-scrna.R::EnsureSeuratScaleData merges missing rows without touching existing rows or metadata names |
| 031020050e | 2026-08-17 | R/scrna-macros.R | fix(EnsureSeuratScaleData): update documentation to clarify 'features' parameter as a character vector or list | tests/testthat/test-property-scrna.R::EnsureSeuratScaleData merges missing rows without touching existing rows or metadata names |
| 265149e25d | 2026-08-17 | R/scrna-macros.R | fix(EnsureSeuratScaleData): improve handling of scale.data merging and missing features | tests/testthat/test-property-scrna.R::EnsureSeuratScaleData merges missing rows without touching existing rows or metadata names |
| ece03b7c23 | 2026-08-17 | - | fix(meta.yaml): specify minimum version for r-doubletfinder as >=2.0.6 | unmapped: conda recipe version constraint metadata only |
| 1f96d68345 | 2026-08-17 | R/scrna-viz.R | fix(VizDEGs): replace deprecated parameters 'subset_by' and 'subset_as_facet' with 'each' and 'facet_each' in function and documentation | unmapped: argument rename in VizDEGs plotting wrapper; rendering depends on scplotter and is not a pure data invariant |
| c7eff44841 | 2026-08-17 | R/scrna-macros.R | fix(EnsureSeuratScaleData): remove unused log parameter from function and documentation | tests/testthat/test-property-scrna.R::EnsureSeuratScaleData merges missing rows without touching existing rows or metadata names |
| 75719fd787 | 2026-08-17 | R/misc.R | fix(read_write_table): update parameter inheritance and add coercion details for x | tests/testthat/test-property-core.R::write_table/read_table round-trip preserves data, factor levels and literal names |
| 5e46310f2f | 2026-08-17 | R/misc.R | fix(read_table): correct function call to do.call and remove unnecessary arguments | tests/testthat/test-property-core.R::write_table/read_table round-trip preserves data, factor levels and literal names |
| 1a0d6a0226 | 2026-08-17 | R/misc.R | fix(read_write_table): use read.delim instead of read.table for read_table/write_table | tests/testthat/test-property-core.R::write_table/read_table round-trip preserves data, factor levels and literal names |
| 171fee3c73 | 2026-07-22 | R/scrna-macros.R | fix: support .Rds file when an RDS file is involved | tests/testthat/test-property-scrna.R::ConvertAnnDataToSeurat accepts .Rds and other documented outfile extensions |
| 82f3c85a87 | 2026-07-22 | R/scrna-macros.R | fix(ConvertSeuratToAnnData): add null check for active_ident before creating attribute | unmapped: null active_ident attribute branch inside Seurat-to-AnnData HDF5 conversion; needs full conversion fixture |
| 9d5cf0e3b6 | 2026-07-20 | - | fix(.Rbuildignore): add pattern to ignore .qs files | unmapped: build-ignore configuration only (.qs pattern) |
| 70fb511657 | 2026-07-07 | R/scrna-macros.R | fix(RunSeuratDoubletDetection): add JoinLayers import and usage in RunSeuratMap2Ref function | unmapped: RunSeuratMap2Ref mapping pipeline needs DoubletFinder/reference fixtures and heavy integration; no standalone helper |
| 90405a17b8 | 2026-07-07 | R/scrna-macros.R | fix(RunSeuratMap2Ref): correct refdata check in RunSeuratMap2Ref function | unmapped: RunSeuratMap2Ref mapping pipeline needs reference/query datasets and runs heavy integration |
| 7a2935049b | 2026-07-05 | - | fix(conda): add bioconductor-data-packages to requirements (0.4.2-2) | unmapped: conda recipe metadata only |
| cc3d99023c | 2026-07-05 | R/seurat-disk-patch.R | fix(list_to_h5group): add other assays to layers | unmapped: operates on live HDF5 group handles written by SeuratDisk assay layout; requires full HDF5 assay fixture rather than base-R generator |
| 83ef6d97ca | 2026-07-05 | R/seurat-disk-patch.R | fix(list_to_h5group): improve dimension retrieval for H5D and H5Group objects | unmapped: HDF5 dimension inspection on live H5D/H5Group handles produced by SeuratDisk conversion |
| 1da3109de1 | 2026-07-05 | R/scrna-macros.R | fix(ConvertAnnDataToSeurat): enable monkey patching for AssembleAssay function | unmapped: namespace monkey-patch wiring for SeuratDisk AssembleAssay exercised only during full h5ad conversion |
| f10fc4efe5 | 2026-07-04 | R/scrna-macros.R | fix(ConvertAnnDataToSeurat): handle null assay and ident attributes when converting h5ad files | unmapped: requires h5ad input fixture with null assay/ident attributes to exercise full HDF5 conversion path |
| 6a631e739e | 2026-06-07 | R/scrna-macros.R | fix(ConvertSeuratToAnnData): handle empty meta.features in Assay5 conversion | unmapped: Assay5 to h5ad conversion with empty meta.features needs binary HDF5 conversion fixture |
| 6d8cdf109c | 2026-05-12 | R/scrna-macros.R | fix(scrna): cast assays to Assay5 for Seurat v5 | unmapped: Seurat v5 Assay5 casting inside Seurat/h5ad interop conversion; requires full conversion fixture |
| 0373fd37b5 | 2026-05-12 | R/seurat-disk-patch.R | fix(seurat-disk-patch): fixed dimension check in h5group_to_list | unmapped: h5group_to_list dimension check operates on live HDF5 group handles from SeuratDisk conversion |
| 76e922248e | 2026-04-27 | - | fix: add .vscode to .Rbuildignore to exclude Visual Studio Code settings | unmapped: build-ignore configuration only (.vscode pattern) |
| d5e7d6abdf | 2026-04-27 | R/caching.R | fix: replace captureOutput with utils::capture.output in .sig_str function for consistency | tests/testthat/test-property-core.R::Cache signatures are deterministic and injective and caches round-trip data |
| 438623ff08 | 2026-04-27 | R/caching.R | fix: remove namespace from captureOutput in .sig_str function for improved readability | tests/testthat/test-property-core.R::Cache signatures are deterministic and injective and caches round-trip data |
| 334312b3bf | 2026-04-26 | R/caching.R | fix: enhance .sig_str function to handle empty lists and improve name handling for list elements | tests/testthat/test-property-core.R::Cache signatures are deterministic and injective and caches round-trip data |
| 4c4f5d1039 | 2026-04-26 | R/caching.R | fix: update .sig_str function to include .level parameter for recursive indentation tracking | tests/testthat/test-property-core.R::Cache signatures are deterministic and injective and caches round-trip data |
| a29eaf3860 | 2026-04-25 | R/caching.R | fix: update .sig_str function to use 'wrap' for strict.width parameter | tests/testthat/test-property-core.R::Cache signatures are deterministic and injective and caches round-trip data |
| 203533b3a8 | 2026-04-25 | R/caching.R | fix: update .sig_str function to improve object string representation for caching | tests/testthat/test-property-core.R::Cache signatures are deterministic and injective and caches round-trip data |
| d0c202feb2 | 2026-04-25 | R/scrna-macros.R | fix: include assay parameter in cache for RunSeuratDEAnalysis function | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis cache separates results computed on different assays |
| 888e6bac6d | 2026-04-25 | R/scrna-macros.R | fix: update digest calls to use .sig_str for improved signature generation | tests/testthat/test-property-core.R::Cache signatures are deterministic and injective and caches round-trip data |
| 920ce02224 | 2026-04-25 | R/caching.R | fix(Cache): update signature generation description to reflect serialization | tests/testthat/test-property-core.R::Cache signatures are deterministic and injective and caches round-trip data |
| 1bec16e675 | 2026-04-24 | R/zzz.R | fix(onAttach): ensure SeuratDisk namespace is available before proceeding | unmapped: .onAttach package hook guarding optional SeuratDisk namespace; not safely testable in-process without attach/detach side effects |
| 4eecd8737c | 2026-04-24 | R/seurat-disk-patch.R | fix(WriteH5Group.Seurat): enhance handling of extended slots for non-Assay objects | unmapped: WriteH5Group.Seurat extended-slot handling operates on live HDF5 group handles of SeuratDisk |
| f714c92dda | 2026-04-23 | R/seurat-disk-patch.R | fix: enhance handling of H5Group objects in h5group_to_list and related functions | unmapped: h5group_to_list handles live HDF5 group objects created by SeuratDisk |
| cb4def60e9 | 2026-04-23 | R/scrna-macros.R | fix: update methods for SeuratDisk compatibility and add error handling in .onAttach | unmapped: SeuratDisk compatibility methods and .onAttach error handling; attach-hook side effects not isolated |
| 51baa23c33 | 2026-04-23 | R/scrna-macros.R | fix(RunSeuratMap2Ref): correctly set default dimension reduction using namespace function | unmapped: RunSeuratMap2Ref requires full reference mapping pipeline (anchors, transfer, integration) |
| 109574bf64 | 2026-04-23 | R/scrna-macros.R | fix(RunSeuratMap2Ref): fix default dimension reduction setting for query | unmapped: RunSeuratMap2Ref requires full reference mapping pipeline (anchors, transfer, integration) |
| 22489ad118 | 2026-04-09 | R/scrna-macros.R | fix(RunSeuratMap2Ref): ensure normalization targets RNA assay when default is SCT | unmapped: RunSeuratMap2Ref normalization path requires full mapping pipeline and SCT reference object |
| fc8d166fbe | 2026-04-09 | R/gsea.R | fix(VizGSEA): add error handling for no significant pathways found | unmapped: VizGSEA plotting path depends on GSEA result object and plotthis schema; no pure data invariant |
| 98ca3c6495 | 2026-04-07 | R/casing.R | fix(case_info): refactor prefix generation to use rlang::exec for improved flexibility | tests/testthat/test-property-core.R::case_info builds sectioned prefixes with hyphen slugs and creates targets |
| 5f9b84e640 | 2026-04-07 | R/casing.R | fix(case_info): update prefix generation to use hyphen for section slugs | tests/testthat/test-property-core.R::case_info builds sectioned prefixes with hyphen slugs and creates targets |
| aeac6fdb8a | 2026-04-07 | R/scrna-macros.R | fix(RunSeuratMap2Ref): fix FindTransferAnchors with reduction = 'cca' | unmapped: RunSeuratMap2Ref FindTransferAnchors path requires full reference mapping datasets and integration |
| 990cfa6839 | 2026-03-10 | R/scrna-macros.R | fix(RunSeuratDEAnalysis): enhance error handling for missing identities in the object (which can be subsetted) | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis missing identities warn and return an empty result or error |
| 3ba941e749 | 2026-02-27 | R/scrna-macros.R | fix(RunSeuratUMAP): set default metric to correlation for umap-learn method | tests/testthat/test-property-scrna.R::RunSeuratUMAP forwards and records the resolved reduction and umap-learn metric |
| c034ec48e9 | 2026-02-25 | R/scrna-macros.R | fix(LoadSeuratAndPerformQC): fix cell_meta object not found for loom or h5 input | unmapped: LoadSeuratAndPerformQC cell_meta handling requires on-disk loom/h5 input fixtures |
| 8c11abc388 | 2026-01-24 | R/scrna-macros.R | fix(RunSeurat*): replace dot notation with bracket notation for reduction assignment | tests/testthat/test-property-scrna.R::RunSeuratUMAP forwards and records the resolved reduction and umap-learn metric |
| 9c22070f01 | 2026-01-24 | R/scrna-macros.R | fix(RunSeuratSubClustering): prioritize integrated_new_reduction in UMAP reduction assignment | unmapped: RunSeuratSubClustering requires full subset PCA/neighbor/cluster pipeline over >=10 cells |
| d46e3ace49 | 2026-01-22 | R/scrna-macros.R | fix(RunSeuratUMAP): prioritize integrated_new_reduction in UMAP reduction assignment | tests/testthat/test-property-scrna.R::RunSeuratUMAP forwards and records the resolved reduction and umap-learn metric |
| 1e3eaf91b7 | 2026-01-17 | R/scrna-macros.R | fix(RunSeuratDEAnalysis): correct order of identifiers in group_by assignment | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis missing identities warn and return an empty result or error |
| de4e80b8b8 | 2026-01-17 | R/scrna-macros.R | fix(RunSeuratDEAnalysis): improve handling of factor levels in group_by parameter | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis missing identities warn and return an empty result or error |
| bc3d343667 | 2026-01-16 | R/scrna-macros.R | fix(RunSeuratSubClustering): enhance resolution handling in clustering process | tests/testthat/test-property-scrna.R::.expand_number, .expand_findclusters_resolution and .recode_clusters preserve ordering |
| 17659a94ff | 2026-01-16 | R/scrna-macros.R | fix(RunSeuratClustering): fix multiple resolution handling in clustering process | tests/testthat/test-property-scrna.R::.expand_number, .expand_findclusters_resolution and .recode_clusters preserve ordering |
| 6e2ffff110 | 2026-01-07 | R/scrna-macros.R | fix(WriteH5Group): implement patch for Assay objects to resolve compatibility issue with SeuratObject 5.3.0 | unmapped: WriteH5Group.Seurat patch for Assay objects with SeuratObject 5.3.0 requires live HDF5 group handles from SeuratDisk conversion |
| 94e1245c43 | 2026-01-07 | R/seurat-disk-patch.R | fix(WriteH5Group): add method for Assay objects to resolve compatibility issue with SeuratObject 5.3.0 | unmapped: WriteH5Group Assay method for SeuratObject 5.3.0 compatibility operates on live HDF5 group handles |
| 3b693925f9 | 2025-12-16 | R/scrna-macros.R | fix(RunSeuratDEAnalysis): handle +Inf/-Inf values in avg_log2FC to make visualization works | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis replaces infinite avg_log2FC with finite sentinels |
| abefc4fa75 | 2025-12-05 | R/scrna-macros.R | fix(GetIdentityColumn): enhance candidate selection logic for identity column | tests/testthat/test-property-scrna.R::GetIdentityColumn picks the shortest/keyword candidate and return_all returns all matches |
| 15594c82cb | 2025-12-03 | R/scrna-macros.R | fix(RunSeuratUMAP): update example to assign result of RunSeuratClustering to obj | unmapped: documentation/example-only change updating RunSeuratUMAP example and Rd |
| c567355a33 | 2025-12-03 | R/scrna-macros.R | fix(RunSeuratUMAP): enhance feature handling by treating numeric input as feature count | tests/testthat/test-property-scrna.R::RunSeuratUMAP forwards and records the resolved reduction and umap-learn metric |
| 01c8ac119c | 2025-12-02 | R/scrna-macros.R | fix(RunSeuratUMAP): adjust dims calculation to consider cell count for better handling | tests/testthat/test-property-scrna.R::RunSeuratUMAP forwards and records the resolved reduction and umap-learn metric |
| 58a8a4b05c | 2025-12-02 | R/scrna-macros.R | fix(RunSeuratUMAP): avoid changing of identity when using features for RunUMAP | tests/testthat/test-property-scrna.R::RunSeuratUMAP forwards and records the resolved reduction and umap-learn metric |
| 4f5afa280b | 2025-12-02 | R/scrna-macros.R | fix: update RunUMAPArgs to use the correct reduction and improve dims handling | tests/testthat/test-property-scrna.R::RunSeuratUMAP forwards and records the resolved reduction and umap-learn metric |
| 7427331767 | 2025-12-02 | R/zzz.R | fix: improve system fonts handling in .onAttach function | unmapped: system-font handling inside .onAttach package hook; not safely testable in-process |
| d5c30fd1db | 2025-12-01 | R/scrna-macros.R | fix: make sure RNA assay always got converted in ConvertSeuratToAnnData | unmapped: RNA assay conversion inside Seurat-to-AnnData HDF5 conversion requires full conversion fixture |
| de34f86664 | 2025-11-25 | R/scrna-macros.R | fix(ConvertSeuratToAnnData): update to save active identity and assay attributes | unmapped: active identity/assay attribute round-trip requires full Seurat-to-AnnData h5ad conversion fixture |
| 7f49d162a6 | 2025-11-25 | R/misc.R | fix(require_package): update import command to use importlib.metadata for package checking | tests/testthat/test-property-core.R::require_package uses Python distribution metadata for installed packages |
| 28f9c39c9a | 2025-11-25 | R/scrna-macros.R | fix(RunSeuratDEAnalysis): enhance error handling for ident_1 and ident_2 with warnings and empty result return | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis missing identities warn and return an empty result or error |
| e99435995a | 2025-11-14 | R/scrna-macros.R | fix(RunSeuratDEAnalysis): improve error handling by returning empty data frame on logic error and adding traceback on stop | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis missing identities warn and return an empty result or error |
| f2da3ccbc0 | 2025-11-10 | R/seurat-disk-patch.R | fix(seurat-disk-patch): add PadMatrix function import in list_to_h5group | unmapped: PadMatrix namespace import inside list_to_h5group HDF5 writer; requires live SeuratDisk HDF5 conversion |
| c2c9e1270c | 2025-11-09 | R/scrna-macros.R | fix(ConvertSeuratToAnnData): add monkey patch for H5SeuratToH5AD function to make sure feature names attached to raw | unmapped: H5SeuratToH5AD monkey patch for raw feature names requires full HDF5 conversion fixture |
| 5c991c4f68 | 2025-11-09 | R/scrna-macros.R | fix(ConvertSeuratToAnnData): handle default assay assignment when input is a file | unmapped: default assay assignment for file input inside ConvertSeuratToAnnData conversion path |
| a008cf9146 | 2025-11-08 | R/scrna-macros.R | fix(RunSeuratClustering): remove redundant assignment of cluster name and update identity assignment | unmapped: RunSeuratClustering cluster metadata naming inside full PCA/neighbors/FindClusters pipeline |
| c3ec975c38 | 2025-11-08 | R/scrna-macros.R | fix(RunSeuratSubClustering): remove redundant assignment of cluster name and update identity assignment | unmapped: RunSeuratSubClustering cluster metadata naming inside full subset clustering pipeline |
| 90fe272b84 | 2025-11-08 | R/scrna-macros.R | fix(RunSeuratSubClustering): ensure correct cluster name assignment and remove redundant recoding | unmapped: RunSeuratSubClustering cluster metadata naming inside full subset clustering pipeline |
| a11037a4e6 | 2025-11-08 | R/scrna-macros.R | fix(RunSeuratClustering): enforce single cluster name for FindClustersArgs and update identity assignment | unmapped: RunSeuratClustering multiple cluster.name validation occurs inside full clustering pipeline after neighbors step |
| 71e90a6866 | 2025-11-08 | R/scrna-macros.R | fix(GetIdentityColumn): return the shortest matching column name if multiple candidates are found | tests/testthat/test-property-scrna.R::GetIdentityColumn picks the shortest/keyword candidate and return_all returns all matches |
| e77f59b1e1 | 2025-11-07 | R/scrna-macros.R | fix(RunSeuratDEAnalysis): improve error handling in differential expression analysis to avoid entire result to be empty if one group fails when ident_1 is NULL | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis missing identities warn and return an empty result or error |
| fbabff8392 | 2025-11-06 | R/scrna-macros.R | fix(ConvertSeuratToAnnData): fix issue while converting when default assay is not RNA | unmapped: default non-RNA assay handling inside Seurat-to-AnnData conversion requires full conversion fixture |
| 10decb1023 | 2025-11-05 | R/scrna-macros.R | fix(ConvertSeuratToAnnData): handle NA values in obs/categories during conversion to AnnData | unmapped: NA values in obs categories handling inside Seurat-to-AnnData HDF5 conversion |
| 0d0539af3b | 2025-11-03 | R/scrna-macros.R | fix: fix obtaining all identities when subset is provided for RunSeuratDEAnalysis | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis missing identities warn and return an empty result or error |
| 5adb9cc36f | 2025-10-24 | R/scrna-macros.R | fix: try `recorrect_umi = FALSE` for RunSeuratDEAnalysis even when error is FALSE | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis missing identities warn and return an empty result or error |
| 958ff4c691 | 2025-10-21 | R/scrna-macros.R | fix: correct variable name in error message for LoadSeuratSample | tests/testthat/test-property-scrna.R::.load_expression_data reports the sample and missing path |
| 04d63f6a80 | 2025-08-12 | R/scrna-macros.R | fix(ConvertSeuratToAnnData): empty `@commands` to fix conversion failure sometimes | unmapped: clearing @commands before Seurat-to-AnnData conversion; requires full conversion failure fixture |
| b68cf2b706 | 2025-07-26 | R/gsea.R | fix(VizGSEA): fix examples for VizGSEA | unmapped: documentation/example-only change fixing VizGSEA examples and Rd |
| ef3a0957a9 | 2025-07-22 | R/scrna-macros.R | fix(ConvertSeuratToAnnData): close all HDF5 files properly | unmapped: closing HDF5 file handles inside Seurat-to-AnnData conversion; requires binary conversion fixture |
| a2d9a1a6e5 | 2025-07-21 | R/seurat-disk-patch.R | fix(ConvertAnnDataToSeurat): ignore some cases when writing to misc | unmapped: misc-slot write filtering inside SeuratDisk h5ad conversion patch; requires live HDF5 conversion |
| cb32c1c56d | 2025-07-21 | R/seurat-disk-patch.R | fix: update getFromNamespace parameters for consistency | unmapped: getFromNamespace argument consistency inside SeuratDisk patch helper; no standalone invariant |
| 7c14168e5e | 2025-07-03 | R/scrna-viz.R | fix(VizDEGs): adopt group as rows_split_by in 'dot' plot | unmapped: VizDEGs dot-plot rows_split_by visual option; rendering via scplotter not a data invariant |
| da3fb7c03e | 2025-07-03 | R/scrna-viz.R | fix(VizDEGs): fix visualize degs with heatmap | unmapped: VizDEGs heatmap visualization requires scplotter rendering and Seurat expression fixture |
| fee81182d3 | 2025-06-23 | R/seurat-disk-patch.R | fix(.AssembleAssay): improve handling of layer features and update rownames assignment | unmapped: AssembleAssay layer-feature/rownames handling in HDF5 AnnData assembly path |
| 9dbfabfa5e | 2025-06-23 | R/seurat-disk-patch.R | fix(.AssembleAssay): handle layer features when initializing counts and data | unmapped: AssembleAssay layer-feature handling in HDF5 AnnData assembly path |
| 9b922afa50 | 2025-06-23 | R/h5ad_to_h5seurat.R | fix(list_to_h5group): improve error handling when creating attributes | unmapped: list_to_h5group attribute creation error handling on live HDF5 group handles |
| 0533534443 | 2025-06-23 | R/h5ad_to_h5seurat.R | fix(list_to_h5group): update attribute assignment to use create_attr method | unmapped: list_to_h5group create_attr HDF5 attribute assignment on live group handles |
| 1bf7184a3f | 2025-06-21 | R/scrna-macros.R | fix(ConvertAnnDataToSeurat): enhance handling of categorical data during conversion | unmapped: categorical data resnapshot handling during SeuratDisk h5ad conversion requires HDF5 fixture |
| b2bb6d6cd9 | 2025-06-20 | R/scrna-macros.R | fix: fix subset not working with is.na for ConvertSeuratToAnndata | unmapped: subset/is.na handling inside Seurat-to-AnnData conversion requires full conversion fixture |
| d86449ed10 | 2025-06-03 | R/scrna-macros.R | fix(RunSeuratClustering): implement resolution expansion for FindClusters | tests/testthat/test-property-scrna.R::.expand_number, .expand_findclusters_resolution and .recode_clusters preserve ordering |
| b7cb773f88 | 2025-06-02 | R/scrna-macros.R | fix(RunSeuratClustering): update cluster name assignment to use resolution from FindClustersArgs | unmapped: RunSeuratClustering cluster-name assignment inside full FindClusters pipeline |
| 605cceb851 | 2025-05-25 | R/sctcr-marcos.R | fix(ScRepSubset): update filter method to use tidyseurat instead of subset | unmapped: ScRepSubset filtering requires tidyseurat/screp S4 object fixture and package-specific subsetting semantics |
| ac6b53f64a | 2025-05-23 | R/scrna-macros.R | fix(RunSeuratMap2Ref): fix mclapply returns gc instead seurat object | unmapped: RunSeuratMap2Ref parallel mclapply result collection inside full reference mapping pipeline |
| 4c7009e01b | 2025-05-23 | R/scrna-macros.R | fix(RunSeuratClustering): use ncells variable for dimension calculations in PCA and UMAP | unmapped: RunSeuratClustering ncells dimension calculations inside full clustering pipeline |
| 34c190be2b | 2025-05-23 | R/scrna-macros.R | fix(scrna-macros): ensure object is passed correctly to functions and clean up arguments | unmapped: broad internal argument cleanup across Seurat helper calls; no isolated invariant |
| f127e51b9b | 2025-05-17 | R/gsea.R | fix(RunGSEA): convert leadingEdge genes to string for compatibility with saving | unmapped: target function RunGSEA was removed/refactored out of the current package; no current API surface |
| 3c2353ebca | 2025-04-22 | R/scrna-viz.R | fix: update identity comparison logic in VizSeuratMap2Ref function | unmapped: VizSeuratMap2Ref identity comparison inside reference-mapping visualization requiring mapping results |
| e2ac9b20a2 | 2025-04-22 | R/scrna-viz.R | fix: correct regex usage for reduction parameter in VizSeuratMap2Ref function | unmapped: VizSeuratMap2Ref reduction regex handling inside reference-mapping visualization with plotly/scplotter |
| 98bb602ea5 | 2025-04-21 | R/scrna-macros.R | fix: add time.stamp parameter to AddSeuratCommand and ensure consistent timestamp usage in FinishSeuratQC | tests/testthat/test-property-scrna.R::AddSeuratCommand records the exact name, params, call string, assay and timestamp |
| f2620616a6 | 2025-04-18 | R/scrna-macros.R | fix(scrna): correct cache saving reference in RunSeuratMap2Ref function | unmapped: RunSeuratMap2Ref cache saving reference inside full reference mapping pipeline |
| 72179c9842 | 2025-04-15 | R/scrna-macros.R | fix(scrna): correct gene exclusion logic in PerformGeneQC function | unmapped: PerformGeneQC gene exclusion logic operates inside LoadSeuratAndPerformQC QC workflow with gene_qc env config |
| 624aaaf56b | 2025-04-15 | R/scrna-macros.R | fix(scrna): simplify gene QC condition in LoadSeuratAndPerformQC function | unmapped: LoadSeuratAndPerformQC gene QC condition inside full sample-loading/QC pipeline |
| 31d079f241 | 2025-04-14 | R/scrna-viz.R | fix(scrna-viz): adjust RidgePlot function to allow free x-axis scales in cell QC visualization | unmapped: RidgePlot free x-axis scale plotting option requires ggplot rendering |
| 9a752de42a | 2025-04-14 | R/scrna-viz.R | fix(scrna-viz): reverse factor levels for QC status in cell QC visualization | unmapped: QC status factor level reversal inside cell QC plotting requires ggplot rendering |
| 2b7cc56623 | 2025-04-14 | R/caching.R | fix(save_to_cache): ensure cache directory is created before saving cached data | tests/testthat/test-property-core.R::Cache signatures are deterministic and injective and caches round-trip data |
| 7399c6733d | 2025-03-18 | - | fix: correct casing of SeuratDisk in DESCRIPTION file | unmapped: DESCRIPTION metadata casing only (SeuratDisk) |
| 477056d03c | 2025-01-25 | R/scrna-macros.R | fix(RunSeuratDEAnalysis): try recorrect_umi = FALSE when failure persists | tests/testthat/test-property-scrna.R::RunSeuratDEAnalysis missing identities warn and return an empty result or error |
| f674066753 | 2024-12-31 | R/scrna-macros.R | fix: correct assignment operator in LoadSeuratAndPerformQC function | unmapped: assignment operator fix inside LoadSeuratAndPerformQC full QC pipeline |
| b3d4c11d4e | 2024-12-31 | R/gsea.R | fix: update DESCRIPTION and NAMESPACE to reflect changes in package dependencies and imports | unmapped: dependency/NAMESPACE declaration updates plus imports; no isolated behavioural invariant |
| ab7644dc12 | 2024-12-31 | - | fix: export LoadSeuratAndPerformQC function for external use | unmapped: NAMESPACE export only (LoadSeuratAndPerformQC) |
| aec6d27160 | 2024-12-31 | R/scrna-macros.R | fix: export PerformSeuratCellQC function for external use | unmapped: export/namespace change only (PerformSeuratCellQC) |
| 643094433d | 2024-12-31 | - | fix: add DoubletFinder as a remote dependency in DESCRIPTION | unmapped: DESCRIPTION remote dependency metadata only (DoubletFinder) |
| 9cd3b554b9 | 2024-12-31 | - | fix update DESCRIPTION to include DoubletFinder as a remote dependency | unmapped: DESCRIPTION remote dependency metadata only (DoubletFinder) |
| 8c6fd75bae | 2024-11-23 | - | fix: remove unnecessary comma in Reporter$image() call | unmapped: manual page documentation only |
| 8042215ad2 | 2024-11-22 | R/reporting.R | fix: remove unnecessary comma in Reporter$image() call | unmapped: syntax cleanup removing an unnecessary comma in Reporter$image() call; no behavioural change |
| 1fff9ec400 | 2024-11-20 | R/scrna-macros.R | feat: add 'assay' parameter to RunDEAnalysis() and fix when subset is provided for SCT assay | unmapped: target RunDEAnalysis was refactored into RunSeuratDEAnalysis; SCT-assay subset engine path requires SCT object and DE engine |
| 9266177a6f | 2024-11-20 | R/reporting.R | fix: make Reporter$image() return neat image component | tests/testthat/test-property-core.R::Reporter$image returns well-formed components for static and interactive plots |
| ab93ecb965 | 2024-11-20 | R/gsea.R | fix: update empty data frame structure in RunEnrichment() | unmapped: target function RunEnrichment was removed/refactored out of the current package; no current API surface |
| e30cb1bd6b | 2024-11-20 | R/misc.R | fix: export slugify | unmapped: export/documentation-only change (adds @export to slugify and a roxygen @param); no behavioural code change |
