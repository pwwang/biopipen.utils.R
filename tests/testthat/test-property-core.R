test_that("Cache signatures are deterministic and injective and caches round-trip data", {
    set.seed(20261216)
    cache_dir <- tempfile("prop_cache_sig_")
    dir.create(cache_dir)
    on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
    for (i in seq_len(25)) {
        kind <- sample(
            c("unnamed_list", "named_list", "nested", "long_char", "empty_list"),
            1
        )
        obj <- switch(
            kind,
            unnamed_list = as.list(sample(1:1000, sample(3:20, 1))),
            named_list = {
                v <- as.list(sample(1:1000, sample(3:10, 1)))
                names(v) <- sample(
                    c("", prop_chr_alpha(length(v), 3)),
                    length(v),
                    replace = TRUE
                )
                v
            },
            nested = list(
                a = list(b = sample(seq(-50, 50) / 3, 5)),
                c = sample(letters, 3)
            ),
            long_char = list(s = paste0(strrep(sample(letters, 1), 1200), sample(1:1e6, 1))),
            empty_list = list()
        )
        obj2 <- obj
        obj2[[length(obj2) + 1L]] <- "different_tail"
        c1 <- Cache$new(obj, prefix = paste0("prop_", i), cache_dir = cache_dir, kind = "object")
        c1b <- Cache$new(obj, prefix = paste0("prop_", i), cache_dir = cache_dir, kind = "object")
        c2 <- Cache$new(obj2, prefix = paste0("prop_", i), cache_dir = cache_dir, kind = "object")
        expect_identical(c1$get_path(), c1b$get_path())
        expect_false(identical(c1$get_path(), c2$get_path()))

        s <- .sig_str(obj)
        expect_true(grepl(paste0("[", paste(class(obj), collapse = ","), "]"), s, fixed = TRUE))
        if (kind == "long_char") {
            expect_true(grepl(obj$s, s, fixed = TRUE))
        }
    }

    # save/restore round-trip, including creating a missing nested cache dir
    for (i in seq_len(10)) {
        base <- tempfile("prop_cache_rt_")
        nested_dir <- file.path(base, "nested", paste0("c", i))
        obj <- list(
            id = as.integer(i),
            x = sample(-100:100, sample(2:10, 1)) / 7,
            f = factor(sample(letters, sample(2:6, 1)), levels = letters[1:6]),
            txt = prop_rand_strings(1)
        )
        cache <- Cache$new(obj, prefix = "prop_obj", cache_dir = nested_dir, kind = "object")
        expect_false(cache$is_cached())
        cache$save(obj)
        expect_true(cache$is_cached())
        expect_identical(cache$restore(), obj)
        cache$clear()
        expect_false(cache$is_cached())
        unlink(base, recursive = TRUE)
    }
})

test_that("Reporter$image returns well-formed components for static and interactive plots", {
    set.seed(20261216)
    for (i in seq_len(12)) {
        prefix <- file.path(tempdir(), paste0("prop_img_", prop_chr_alpha(1), i))
        more <- sample(list(character(0), "pdf", c("pdf", "svg")), 1)[[1]]
        save_code <- sample(c(TRUE, FALSE), 1)
        rep <- Reporter$new()
        out <- rep$image(prefix, more_formats = more, save_code = save_code)
        expect_identical(out$kind, "image")
        expect_identical(out$src, paste0(prefix, ".png"))
        expected_downloads <- length(more) + as.integer(save_code)
        if (expected_downloads == 0) {
            expect_null(out$download)
        } else {
            expect_length(out$download, expected_downloads)
            expect_false(any(vapply(out$download, is.null, logical(1))))
        }
        if (save_code) {
            expect_true(any(vapply(out$download, function(d) {
                is.list(d) && identical(d$src, paste0(prefix, ".code.zip"))
            }, logical(1))))
        }
        html <- paste0(prefix, ".html")
        writeLines("<html></html>", html)
        rep2 <- Reporter$new()
        out2 <- expect_warning(
            rep2$image(prefix, more_formats = "pdf"),
            "more_formats is not supported"
        )
        expect_identical(out2$kind, "plotly")
        expect_identical(out2$src, html)
        unlink(html)
    }
})

test_that("write_table/read_table round-trip preserves data, factor levels and literal names", {
    set.seed(20261216)
    for (i in seq_len(15)) {
        nr <- sample(3:15, 1)
        df <- data.frame(
            `sample id` = paste0("s", seq_len(nr)),
            group = factor(
                sample(c("A", "B", "C"), nr, replace = TRUE),
                levels = sample(c("A", "B", "C"))
            ),
            value = round(runif(nr), 4),
            stringsAsFactors = FALSE,
            check.names = FALSE
        )
        file <- tempfile(fileext = ".tsv")
        write_table(df, file)
        out <- read_table(file)
        expect_equal(out, df, tolerance = 1e-12)
        expect_identical(levels(out$group), levels(df$group))
        expect_equal(load_table(file), out)
        unlink(file)

        plain <- data.frame(
            a = sample(1:100, nr, replace = TRUE),
            b = paste0("x", sample(1:9, nr, replace = TRUE)),
            stringsAsFactors = FALSE
        )
        file2 <- tempfile(fileext = ".tsv")
        save_table(plain, file2)
        expect_false(any(grepl("^# factor-levels:", readLines(file2))))
        expect_equal(load_table(file2), plain, tolerance = 1e-12)
        unlink(file2)
    }
})

test_that("case_info builds sectioned prefixes with hyphen slugs and creates targets", {
    set.seed(20261216)
    outdirs <- tempfile("prop_case_")
    for (i in seq_len(20)) {
        outdir <- file.path(outdirs, paste0("out", i))
        n_sec <- sample(0:3, 1)
        name <- paste0(sample(c("Case", "case", "A B", "x_1"), 1), " ", i)
        sections <- if (n_sec == 0) character(0) else paste0("Sec", seq_len(n_sec), " ", sample(c("a", "b"), n_sec, replace = TRUE))
        full_name <- if (n_sec == 0) name else paste(c(sections, name), collapse = "::")
        is_dir <- sample(c(TRUE, FALSE), 1)
        info <- case_info(full_name, outdir = outdir, is_dir = is_dir, create = TRUE)
        expect_identical(info$name, name)
        if (n_sec == 0) {
            expect_null(info$section)
            expect_identical(info$prefix, file.path(outdir, slugify(name)))
        } else {
            expect_identical(info$section, sections)
            expect_identical(
                info$prefix,
                do.call(file.path, as.list(c(outdir, slugify(sections), slugify(name))))
            )
            expect_false(grepl("::", info$prefix, fixed = TRUE))
        }
        expect_identical(info$slug, slugify(name))
        expect_true(startsWith(info$prefix, outdir))
        expect_false(grepl(" ", basename(info$prefix), fixed = TRUE))
        if (isTRUE(is_dir)) {
            expect_true(dir.exists(info$prefix))
        } else {
            expect_true(dir.exists(dirname(info$prefix)))
        }
    }
    unlink(outdirs, recursive = TRUE)
})

test_that("run_command exposes the original output when a command fails", {
    set.seed(20261216)
    rscript <- file.path(
        R.home("bin"),
        if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
    )
    for (i in seq_len(10)) {
        msg <- paste0("failure-", prop_chr_alpha(1), "-", i)
        extra <- paste0("ValueError: ", prop_chr_alpha(1), "-", i)
        code <- sample(1:7, 1)
        script <- tempfile(fileext = ".R")
        writeLines(c(
            sprintf('writeLines(c("%s", "%s"))', msg, extra),
            sprintf("quit(status = %d)", code)
        ), script)
        output <- capture.output(
            err <- tryCatch(
                expect_warning(
                    run_command(
                        c(rscript, script),
                        stdout = TRUE, stderr = TRUE, print_command = NULL
                    ),
                    sprintf("had status %d", code)
                ),
                error = function(e) conditionMessage(e)
            ),
            type = "message"
        )
        unlink(script)
        expect_true(msg %in% output)
        expect_true(extra %in% output)
        expect_equal(err, sprintf("Command failed with exit code %d", code))
    }
})

test_that("require_package uses Python distribution metadata for installed packages", {
    set.seed(20261216)
    py <- Sys.which("python3")
    skip_if(!nzchar(py), "python3 not available")
    # Build a temporary site dir with .dist-info metadata only (no importable
    # module) and a wrapper interpreter that exposes it through PYTHONPATH.
    base <- tempfile("prop_pyreq_")
    site <- file.path(base, "site")
    dir.create(site, recursive = TRUE)
    on.exit(unlink(base, recursive = TRUE), add = TRUE)
    wrapper <- file.path(base, "pywithsite")
    writeLines(c(
        "#!/bin/sh",
        sprintf("PYTHONPATH=%s exec %s \"$@\"", shQuote(site), shQuote(py))
    ), wrapper)
    Sys.chmod(wrapper, "0755")

    names <- prop_chr_alpha(12, 5)
    for (i in seq_along(names)) {
        pkg <- paste0("propdist_", names[i], i)
        ver <- paste(sample(0:3, 3, replace = TRUE), collapse = ".")
        info_dir <- file.path(site, paste0(pkg, "-", ver, ".dist-info"))
        dir.create(info_dir)
        writeLines(c(
            "Metadata-Version: 2.1",
            paste0("Name: ", pkg),
            paste0("Version: ", ver),
            ""
        ), file.path(info_dir, "METADATA"))
        expect_invisible(require_package(pkg, python = wrapper))
    }
    for (i in 1:8) {
        missing <- paste0("nonexistent_", prop_chr_alpha(1), "_", i)
        expect_error(
            require_package(missing, python = wrapper),
            paste0("Package '", missing, "' is required but not installed")
        )
    }
})
