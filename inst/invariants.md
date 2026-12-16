# Implicit invariants — `biopipen.utils.R`

Scope: the core utility machinery under `R/` that other package functions and pipeline workers rely on: object/directory caching and signatures (`R/caching.R`), list/table helpers (`R/misc.R`), dynamic calls (`R/calling.R`), string rendering (`R/repr.R`), and report assembly (`R/reporting.R`). These are subtle because their correctness depends on file-namespace disjointness, argument-binding mechanics, and delimiter/glob edge cases that the manual pages only describe in broad terms.

Status legend: **proven** = step-by-step argument from cited lines (plus tests where noted); **argued-only** = argued from cited lines and/or a bounded search, not a proof; **counterexample found** = minimized failing case saved as an `expect_failure` test in `tests/testthat/test-invariants.R`; **unverified** = not established.

| ID | Invariant | Location | Status | Opt-relevant | Evidence |
|---|---|---|---|---|---|
| INV-1 | Cache signatures distinguish character vectors differing only in names or attributes | `R/caching.R:33-61` | counterexample found | Yes — faster signature rendering must stay injective or distinct inputs share a cache key | Counterexample: `.sig_str` takes the plain character branch at lines 54-56 and drops names/attributes, so `c(a = "x")` and `c(b = "x")` yield the same digest and same `Cache$get_path()`. Failing reproducer test `INV-1 character vector signature ignores names`. |
| INV-2 | A prefix cache must not treat its `<prefix>.<sig>.signature.txt` bookkeeping file as a cached payload entry | `R/caching.R:144-153,223-249,274-277` | counterexample found | Yes — any glob-based scan of the cache namespace must exclude signature files | Counterexample: `save_sig = TRUE` writes `p1.<sig>.signature.txt`, which matches the `private$prefix.*` glob used by `is_cached()` and `restore()`; `is_cached()` is TRUE before `save()`, and `restore()` copies the file into the target directory as `signature.txt`. Failing reproducer test `INV-2 prefix cache ignores signature bookkeeping file`. |
| INV-3 | Directory caching copies all entries of the source directory, including dotfiles | `R/caching.R:12-22,213-222,315-321` | counterexample found | Yes — a directory-copy fast path must include hidden entries | Counterexample: `.dir.copy()` calls `list.files(..., include.dirs = TRUE)` without `all.files = TRUE` (line 17), so a `.hidden` file is never saved and is absent after `save()` then `restore()`. Failing reproducer test `INV-3 directory cache preserves dotfiles`. |
| INV-4 | `do_call(fn, args)` passes the caller's argument values intact regardless of the name of the binding that holds `fn` | `R/calling.R:20-31,43-54` | counterexample found | Yes — `do_call` is a hot-path replacement for `do.call` and must preserve binding semantics | Counterexample: the function branch builds a call from `deparse(substitute(fn))` (line 44) and then does `args[[f_name]] <- fn` (line 46), overwriting any argument whose name equals `f_name`; `f <- function(x) x; do_call(f, list(f = 5))` errors with `unused argument (f = f)`. Failing reproducer test `INV-4 do_call preserves arguments when an argument shares the function name`. |
| INV-5 | `write_table()` followed by `read_table()` round-trips factor levels and values | `R/misc.R:301-326,347-360` | counterexample found | No — table serialization format correctness only | Counterexample: `write_table()` joins levels with the raw separator and `read_table()` splits with `strsplit(..., factor_level_sep, fixed = TRUE)` without escaping, so a level containing `|` is split and the observed value is read back as `NA`. Failing reproducer test `INV-5 table round-trip preserves factor levels containing separator`. |
| INV-6 | `Cache$clear()` removes both the cached object and its saved signature bookkeeping file | `R/caching.R:144-153,167-188` | proven | No — cleanup path only | Argument: `initialize()` writes the signature file at `file.path(cache_dir, paste0(prefix, ".", sig, ".signature.txt"))` (lines 145, 150) and sets `private$prefix <- paste0(prefix, ".", sig)` (line 153); `clear()` unlinks `paste0(cached_path, ".qs")` (lines 179-180) and then unlinks `file.path(cache_dir, paste0(private$prefix, ".signature.txt"))` (lines 184-187), which is the same path, so both disappear. Passing test `INV-6 cache clear removes payload and signature bookkeeping`. |
| INV-7 | `repr()` output for character vectors is parseable R text that evaluates back to the input | `R/repr.R:41-53` | counterexample found | No — debugging/string rendering only | Counterexample: single-string rendering is `paste0("\"", x, "\"")` without escaping (line 43), and vector rendering uses `sQuote(y, q = FALSE)` without escaping embedded quotes (lines 45, 49); `repr("a\"b")` returns `"a"b"`, which fails `parse()`. Failing reproducer test `INV-7 repr output for character strings is parseable R`. |
| INV-8 | Repeated `Reporter$add()` calls with the same headings append content in call order and keep distinct `ui` channels separate | `R/reporting.R:33-53,184-186` | proven | No — report assembly only | Argument: `add()` only creates the `h1`/`h2`/`h3`/`ui` lists when they are `NULL` (lines 34-45), then for each `...` item appends `list(content[[i]])` with `c()` to the existing list (lines 46-52), so order is preserved and different `ui` keys index different lists; `clear()` resets `self$report` to `list()` (lines 184-186). Passing test `INV-8 Reporter add appends and separates ui entries`. |

## Details

### INV-1
- Invariant: Cache signatures distinguish character vectors differing only in names or attributes
- Location: `R/caching.R:33-61`
- Status: **counterexample found**
- Optimization relevance: Yes — faster signature rendering must stay injective or distinct inputs share a cache key
- Evidence: `.sig_str()` handles lists recursively (lines 36-53) but dispatches character vectors to `out <- c(out, object)` (lines 54-56), emitting only class and raw values while dropping `names` and other attributes. `Cache$initialize()` digests this string (lines 142-153), so `Cache$new(c(a = "x"), ..., kind = "object")` and `Cache$new(c(b = "x"), ..., kind = "object")` produce identical `get_path()` values (verified with the same `cache_dir`). Reproducer: `tests/testthat/test-invariants.R` test `INV-1 character vector signature ignores names`.

### INV-2
- Invariant: A prefix cache must not treat its `<prefix>.<sig>.signature.txt` bookkeeping file as a cached payload entry
- Location: `R/caching.R:144-153,223-249,274-277`
- Status: **counterexample found**
- Optimization relevance: Yes — any glob-based scan of the cache namespace must exclude signature files
- Evidence: With `save_sig = TRUE`, `initialize()` writes `paste0(prefix, ".", sig, ".signature.txt")` immediately (lines 144-152) and sets `private$prefix <- paste0(prefix, ".", sig)` (line 153). Because the signature filename is `<private$prefix>.signature.txt`, it matches `Sys.glob(file.path(cache_dir, paste0(private$prefix, ".*")))` in `is_cached()` (lines 274-277), returning `TRUE` before anything is saved. `restore()` uses `Sys.glob(paste0(cached_path, ".*"))` (line 224) and computes the destination basename as `substring(basename(file), nchar(private$prefix) + 2)` (line 232), mapping the signature file to `signature.txt` and copying it into the target directory (lines 243-248). Probe confirmed both `is_cached()` before save and `signature.txt` appearing in the restored directory alongside the payload. Reproducer: test `INV-2 prefix cache ignores signature bookkeeping file`.

### INV-3
- Invariant: Directory caching copies all entries of the source directory, including dotfiles
- Location: `R/caching.R:12-22,213-222,315-321`
- Status: **counterexample found**
- Optimization relevance: Yes — a directory-copy fast path must include hidden entries
- Evidence: `.dir.copy()` enumerates entries with `list.files(from, full.names = TRUE, include.dirs = TRUE)` (line 17); because `list.files()` defaults to `all.files = FALSE`, names starting with `.` are skipped. Both the `dir` save path (lines 315-321) and restore path (lines 213-222) go through `.dir.copy()`. A probe with `.hidden` and `visible.txt` restored only `visible.txt`. Reproducer: test `INV-3 directory cache preserves dotfiles`.

### INV-4
- Invariant: `do_call(fn, args)` passes the caller's argument values intact regardless of the name of the binding that holds `fn`
- Location: `R/calling.R:20-31,43-54`
- Status: **counterexample found**
- Optimization relevance: Yes — `do_call` is a hot-path replacement for `do.call` and must preserve binding semantics
- Evidence: For a function `fn`, the code sets `f_name <- deparse(substitute(fn))`, builds `call` from `as.name(f_name)` (lines 44-45), and injects the function into the evaluation list with `args[[f_name]] <- fn` (line 46). When the caller supplies an argument whose name equals the binding name, that line overwrites the argument value, and the call passes `fn(f = f)`; with `f <- function(x) x; do_call(f, list(f = 5))` this errors `unused argument (f = f)`. (A separate probe also showed multiline anonymous functions fail because `deparse()` returns multiple lines, giving `no such index at level 1`.) Reproducer: test `INV-4 do_call preserves arguments when an argument shares the function name`.

### INV-5
- Invariant: `write_table()` followed by `read_table()` round-trips factor levels and values
- Location: `R/misc.R:301-326,347-360`
- Status: **counterexample found**
- Optimization relevance: No — table serialization format correctness only
- Evidence: `write_table()` serializes each factor as `paste0(col, "=", paste(levels(x[[col]]), collapse = factor_level_sep))` (lines 350-352), with default separator `|`. `read_table()` splits the column name at the first `=` (line 311) and then splits levels with `strsplit(..., factor_level_sep, fixed = TRUE)` (lines 312-316), then constructs `factor(out[[col]], levels = flevels[[i]])` (line 322). A factor level `"a|b"` is therefore split into `"a"` and `"b"`, and the data value `"a|b"` reads back as `NA`. Probe confirmed `identical(as.character(out$g), as.character(d$g))` is `FALSE`. Reproducer: test `INV-5 table round-trip preserves factor levels containing separator`.

### INV-6
- Invariant: `Cache$clear()` removes both the cached object and its saved signature bookkeeping file
- Location: `R/caching.R:144-153,167-188`
- Status: **proven**
- Optimization relevance: No — cleanup path only
- Evidence: `initialize()` stores the signature file at `file.path(cache_dir, paste0(prefix, ".", sig, ".signature.txt"))` (lines 145, 150) and sets `private$prefix <- paste0(prefix, ".", sig)` (line 153). For the object kind, `clear()` unlinks `paste0(file.path(cache_dir, private$prefix), ".qs")` (lines 179-180), and then computes `sig_file <- file.path(cache_dir, paste0(private$prefix, ".signature.txt"))` (line 184) and unlinks it (lines 185-187); the two paths coincide, so both files are removed. A probe confirmed the cache directory had 2 files before `clear()` and 0 after. Passing test `INV-6 cache clear removes payload and signature bookkeeping`.

### INV-7
- Invariant: `repr()` output for character vectors is parseable R text that evaluates back to the input
- Location: `R/repr.R:41-53`
- Status: **counterexample found**
- Optimization relevance: No — debugging/string rendering only
- Evidence: In `repr.character`, a scalar is rendered as `paste0("\"", x, "\"")` (line 43), and vector elements as `sQuote(y, q = FALSE)` inside `c(...)` (lines 45, 49); neither escapes quotes embedded in the string. `repr("a\"b")` yields `"a"b"` and `repr(c("a'b", "c"))` yields `c('a'b', 'c')`, both rejected by `parse()` (probe confirmed parse error). Reproducer: test `INV-7 repr output for character strings is parseable R`.

### INV-8
- Invariant: Repeated `Reporter$add()` calls with the same headings append content in call order and keep distinct `ui` channels separate
- Location: `R/reporting.R:33-53,184-186`
- Status: **proven**
- Optimization relevance: No — report assembly only
- Evidence: `add()` initializes each of `h1`, `h2`, `h3`, and `ui` only when `NULL` (lines 34-45), preserving existing lists across calls. It then iterates over `content <- list(...)` and replaces the `ui` slot with `c(slot, list(content[[i]]))` for each item (lines 46-52), so successive `add()` calls with identical headings append rather than overwrite, and different `ui` values are stored in distinct sublists. `clear()` resets `self$report <- list()` (lines 184-186). Passing test `INV-8 Reporter add appends and separates ui entries`.
