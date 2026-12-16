test_that("INV-1 character vector signature ignores names", {
    cache_dir <- tempfile("inv1-cache-")
    on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
    cache_a <- Cache$new(
        c(a = "x"),
        cache_dir = cache_dir, prefix = "inv1", kind = "object"
    )
    cache_b <- Cache$new(
        c(b = "x"),
        cache_dir = cache_dir, prefix = "inv1", kind = "object"
    )
    expect_failure(expect_false(
        identical(cache_a$get_path(), cache_b$get_path())
    ))
})

test_that("INV-2 prefix cache ignores signature bookkeeping file", {
    cache_dir <- tempfile("inv2-cache-")
    src <- tempfile("inv2-src-")
    src2 <- tempfile("inv2-src2-")
    dir.create(cache_dir)
    dir.create(src)
    dir.create(src2)
    on.exit(unlink(c(cache_dir, src, src2), recursive = TRUE), add = TRUE)

    writeLines("payload", file.path(src, "pre_a.txt"))
    cache <- Cache$new(
        "sig",
        cache_dir = cache_dir, prefix = "inv2", kind = "prefix",
        path = file.path(src, "pre_"), save_sig = TRUE
    )
    # The signature file alone makes is_cached() report TRUE before save().
    expect_failure(expect_false(cache$is_cached()))

    cache$save()
    cache2 <- Cache$new(
        "sig",
        cache_dir = cache_dir, prefix = "inv2", kind = "prefix",
        path = file.path(src2, "pre_"), save_sig = TRUE
    )
    cache2$restore()
    expect_true(file.exists(file.path(src2, "pre_a.txt")))
    # The signature bookkeeping file is restored as if it were payload.
    expect_failure(expect_false(
        file.exists(file.path(src2, "signature.txt"))
    ))
})

test_that("INV-3 directory cache preserves dotfiles", {
    cache_dir <- tempfile("inv3-cache-")
    src <- tempfile("inv3-src-")
    dir.create(cache_dir)
    dir.create(src)
    on.exit(unlink(c(cache_dir, src), recursive = TRUE), add = TRUE)

    writeLines("hidden", file.path(src, ".hidden"))
    writeLines("visible", file.path(src, "visible.txt"))

    cache <- Cache$new(
        "sig",
        cache_dir = cache_dir, prefix = "inv3", kind = "dir", path = src
    )
    cache$save()
    unlink(src, recursive = TRUE)
    cache$restore()

    expect_true(file.exists(file.path(src, "visible.txt")))
    expect_failure(expect_true(file.exists(file.path(src, ".hidden"))))
})

test_that("INV-4 do_call preserves arguments when an argument shares the function name", {
    f <- function(x) x
    result <- tryCatch(
        do_call(f, list(f = 5)),
        error = function(e) NA_real_
    )
    expect_failure(expect_equal(result, 5))
})

test_that("INV-5 table round-trip preserves factor levels containing separator", {
    file <- tempfile("inv5-", fileext = ".tsv")
    on.exit(unlink(file), add = TRUE)

    d <- data.frame(
        g = factor(c("a|b", "c"), levels = c("a|b", "c")),
        x = 1:2
    )
    write_table(d, file)
    out <- read_table(file)

    expect_failure(expect_equal(
        as.character(out$g),
        as.character(d$g)
    ))
})

test_that("INV-6 cache clear removes payload and signature bookkeeping", {
    cache_dir <- tempfile("inv6-cache-")
    dir.create(cache_dir)
    on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)

    obj <- list(a = 1)
    cache <- Cache$new(
        obj,
        cache_dir = cache_dir, prefix = "inv6", kind = "object",
        save_sig = TRUE
    )
    cache$save(obj)

    expect_true(cache$is_cached())
    expect_length(list.files(cache_dir), 2)

    cache$clear()

    expect_false(cache$is_cached())
    expect_length(list.files(cache_dir), 0)
})

test_that("INV-7 repr output for character strings is parseable R", {
    x <- "a\"b"
    roundtrip <- tryCatch(
        eval(parse(text = repr(x))),
        error = function(e) NULL
    )
    expect_failure(expect_identical(roundtrip, x))
})

test_that("INV-8 Reporter add appends and separates ui entries", {
    reporter <- Reporter$new()
    reporter$add("a", h1 = "H", h2 = "A", h3 = "B", ui = "flat")
    reporter$add("b", h1 = "H", h2 = "A", h3 = "B", ui = "flat")
    reporter$add("c", h1 = "H", h2 = "A", h3 = "B", ui = "other")

    expect_identical(reporter$report$H$A$B$flat, list("a", "b"))
    expect_identical(reporter$report$H$A$B$other, list("c"))

    reporter$clear()
    expect_identical(reporter$report, list())
})
