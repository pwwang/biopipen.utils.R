test_that("RunModuleScoring preserves existing metadata and names unnamed or repeated modules stably", {
    set.seed(20261216)
    # small synthetic object with enough human cc genes for CellCycleScoring
    genes <- c(
        "GNLY", "MS4A1", "CD79A", "GZMB", "CST3", "TCL1A",
        Seurat::cc.genes$s.genes[1:20], Seurat::cc.genes$g2m.genes[1:20]
    )
    counts <- Matrix::Matrix(
        matrix(
            rpois(100 * length(genes), 1),
            nrow = length(genes),
            dimnames = list(genes, paste0("cell", seq_len(100)))
        ),
        sparse = TRUE
    )
    syn <- Seurat::NormalizeData(SeuratObject::CreateSeuratObject(counts = counts))

    # repeated cell cycle modules: every module keeps its own columns and the
    # previous module's fixed-name columns are not overwritten
    for (i in seq_len(10)) {
        key2 <- paste0("CC", i)
        keys <- if (sample(c(TRUE, FALSE), 1)) c("_", key2) else c(key2, "_")
        mods <- setNames(lapply(keys, function(k) list(kind = "cc")), keys)
        mods[[key2]]$kind <- "cc"
        # key "_" is reserved; use an explicit non-reserved key when not testing it
        res <- suppressWarnings(suppressMessages(RunModuleScoring(
            syn, modules = mods, nbin = 4, ctrl = 2
        )))
        expected <- unlist(lapply(keys, function(k) {
            pre <- if (k == "_") "" else paste0(k, "_")
            paste0(pre, c("S.Score", "G2M.Score", "Phase"))
        }))
        expect_true(all(expected %in% colnames(res@meta.data)))
        for (k in keys) {
            pre <- if (k == "_") "" else paste0(k, "_")
            expect_true(all(is.finite(res@meta.data[[paste0(pre, "S.Score")]])))
            expect_true(all(res@meta.data[[paste0(pre, "Phase")]] %in% c("S", "G2M", "G1")))
        }
    }

    # mean method: naming of single, named-list and unnamed-list programs,
    # values equal the per-cell mean, existing metadata is untouched
    counts <- SeuratObject::GetAssayData(syn, layer = "counts")
    syn <- syn
    syn$keep_col <- seq_len(ncol(syn))
    for (i in seq_len(12)) {
        key <- paste0("Mod", i)
        feats <- sample(rownames(syn), sample(2:5, 1))
        res1 <- suppressMessages(RunModuleScoring(
            syn, modules = setNames(list(list(features = feats)), key), method = "mean"
        ))
        expect_equal(unname(res1@meta.data[[key]]), unname(Matrix::colMeans(counts[feats, , drop = FALSE])))
        expect_identical(res1$keep_col, syn$keep_col)
        expect_identical(colnames(res1@meta.data)[seq_len(ncol(syn@meta.data))], colnames(syn@meta.data))

        groups <- list(rownames(syn)[sample(nrow(syn), 2)], rownames(syn)[sample(nrow(syn), 2)])
        res2 <- suppressMessages(RunModuleScoring(
            syn, modules = setNames(list(list(features = groups)), key), method = "mean"
        ))
        expect_true(all(paste0(key, 1:2) %in% colnames(res2@meta.data)))
        expect_equal(
            unname(res2@meta.data[[paste0(key, "1")]]),
            unname(Matrix::colMeans(counts[groups[[1]], , drop = FALSE]))
        )
        expect_equal(
            unname(res2@meta.data[[paste0(key, "2")]]),
            unname(Matrix::colMeans(counts[groups[[2]], , drop = FALSE]))
        )
        # applying the same module again is idempotent in values and columns
        res2b <- suppressMessages(RunModuleScoring(
            res2, modules = setNames(list(list(features = groups)), key), method = "mean"
        ))
        expect_identical(colnames(res2b@meta.data), colnames(res2@meta.data))
        expect_equal(res2b@meta.data[[paste0(key, "1")]], res2@meta.data[[paste0(key, "1")]])
    }
})
