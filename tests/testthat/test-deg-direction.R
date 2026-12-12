test_that("RunDEGAnalysis puts ident_1 last so log2FC is ident_1 / ident_2", {
    # Both engines report the LAST coefficient (DESeq2::results() with no contrast,
    # edgeR::glmLRT(coef = 2)). Under treatment coding that coefficient is
    # "second level vs first", so ident_1 must be the SECOND level for a positive
    # log2FC to mean "higher in ident_1". This test pins that invariant without
    # needing either engine installed.
    exprs <- matrix(
        c(10, 12, 11, 30, 31, 29,      # g_high_in_B
          40, 41, 39,  8,  9,  7),     # g_high_in_A
        nrow = 2, byrow = TRUE,
        dimnames = list(c("g_high_in_B", "g_high_in_A"), paste0("s", 1:6))
    )
    meta <- data.frame(
        Sample = paste0("s", 1:6),
        Group = c(rep("A", 3), rep("B", 3)),
        stringsAsFactors = FALSE
    )

    seen <- new.env(parent = emptyenv())
    local_mocked_bindings(
        .run_deseq2 = function(exprs, meta, group_by, ident_1, ident_2,
                               paired_by, log, ncores) {
            seen$levels <- levels(meta[[group_by]])
            seen$ident_1 <- ident_1
            data.frame(
                gene = rownames(exprs), log2FC = 0, p_val = 1, p_val_adj = 1,
                baseMean = 1, lfcSE = 1, stat = 0
            )
        },
        .package = "biopipen.utils"
    )

    RunDEGAnalysis(
        exprs, "Group", ident_1 = "A", ident_2 = "B",
        meta = meta, cache = tempfile()
    )

    expect_identical(seen$levels, c("B", "A"))
    expect_identical(tail(seen$levels, 1), seen$ident_1)
})

test_that("log2FC is positive for genes higher in ident_1 (DESeq2)", {
    skip_if_not_installed("DESeq2")
    exprs <- matrix(
        c(10, 12, 11, 30, 31, 29,
          40, 41, 39,  8,  9,  7),
        nrow = 2, byrow = TRUE,
        dimnames = list(c("g_high_in_B", "g_high_in_A"), paste0("s", 1:6))
    )
    meta <- data.frame(
        Sample = paste0("s", 1:6),
        Group = c(rep("A", 3), rep("B", 3)),
        stringsAsFactors = FALSE
    )
    res <- RunDEGAnalysis(
        exprs, "Group", ident_1 = "A", ident_2 = "B",
        meta = meta, cache = tempfile(), tool = "DESeq2"
    )
    expect_gt(res["g_high_in_A", "log2FC"], 0)
    expect_lt(res["g_high_in_B", "log2FC"], 0)
})

test_that("log2FC is positive for genes higher in ident_1 (edgeR)", {
    skip_if_not_installed("edgeR")
    exprs <- matrix(
        c(10, 12, 11, 30, 31, 29,
          40, 41, 39,  8,  9,  7),
        nrow = 2, byrow = TRUE,
        dimnames = list(c("g_high_in_B", "g_high_in_A"), paste0("s", 1:6))
    )
    meta <- data.frame(
        Sample = paste0("s", 1:6),
        Group = c(rep("A", 3), rep("B", 3)),
        stringsAsFactors = FALSE
    )
    res <- RunDEGAnalysis(
        exprs, "Group", ident_1 = "A", ident_2 = "B",
        meta = meta, cache = tempfile(), tool = "edgeR"
    )
    expect_gt(res["g_high_in_A", "log2FC"], 0)
    expect_lt(res["g_high_in_B", "log2FC"], 0)
})
