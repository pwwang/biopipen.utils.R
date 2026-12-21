test_that("marker converters preserve direction semantics and canonical columns", {
    set.seed(20261216)
    dir_aliases <- c("positive", "pos", "+", " POSITIVE ", "negative", "neg", "-", " NEG ")
    for (i in seq_len(20)) {
        nct <- sample(2:3, 1)
        cts <- c("T cell", "B", "NK")[seq_len(nct)]
        m <- sample(4:12, 1)
        genes <- paste0("G", seq_len(m))
        has_dir <- sample(c(TRUE, FALSE), 1)
        has_w <- sample(c(TRUE, FALSE), 1)
        df <- data.frame(
            cell_type = sample(cts, m, replace = TRUE),
            gene = genes,
            stringsAsFactors = FALSE
        )
        if (has_dir) df$direction <- sample(dir_aliases, m, replace = TRUE)
        if (has_w) df$weight <- round(runif(m, 0.1, 3), 2)
        norm <- if (has_dir) normalize_marker_direction(df$direction) else rep("positive", m)
        expect_identical(normalize_marker_direction(norm), norm)
        pos_of <- function(ct) sort(unique(df$gene[df$cell_type == ct & norm == "positive"]))
        neg_of <- function(ct) sort(unique(df$gene[df$cell_type == ct & norm == "negative"]))

        sc <- markers_to_sctype_df(df)
        expect_setequal(sc$cellName, unique(df$cell_type))
        for (ct in unique(df$cell_type)) {
            expect_identical(sc$geneSymbolmore1[sc$cellName == ct], paste(pos_of(ct), collapse = ","))
            expect_identical(sc$geneSymbolmore2[sc$cellName == ct], paste(neg_of(ct), collapse = ","))
        }

        keep_pos <- if (has_dir) norm == "positive" else rep(TRUE, m)
        filt <- df[keep_pos, , drop = FALSE]
        expect_equal(markers_to_named_list(df), split(as.character(filt$gene), filt$cell_type))
        expect_equal(markers_to_scsa_df(df), data.frame(cellName = filt$cell_type, gene = filt$gene, stringsAsFactors = FALSE))

        si <- markers_to_scinfer_df(df)
        expect_identical(si$celltype, filt$cell_type)
        expect_identical(si$marker, filt$gene)
        expect_identical(si$weight, if (has_w) as.numeric(filt$weight) else rep(1, nrow(filt)))

        scc <- markers_to_sccatch_df(df)
        expect_identical(scc$celltype, filt$cell_type)
        expect_identical(scc$gene, filt$gene)
        expect_true(all(c("pmid", "subtype1", "subtype2", "subtype3") %in% colnames(scc)))

        scs <- markers_to_scsorter_df(df)
        expect_identical(scs$Type, df$cell_type)
        expect_identical(scs$Marker, df$gene)
        if (has_dir || has_w) {
            w <- if (has_w) as.numeric(df$weight) else rep(1, m)
            expected_w <- if (has_dir) ifelse(norm == "negative", -abs(w), abs(w)) else w
            expect_equal(scs$Weight, expected_w)
        } else {
            expect_false("Weight" %in% colnames(scs))
        }

        uc <- markers_to_ucell_list(df)
        ss <- markers_to_singscore_list(df)
        expect_setequal(names(uc), unique(df$cell_type))
        for (ct in unique(df$cell_type)) {
            expect_identical(uc[[ct]], c(pos_of(ct), if (length(neg_of(ct)) > 0) paste0(neg_of(ct), "-")))
            expect_identical(ss[[ct]]$up, pos_of(ct))
            expect_identical(ss[[ct]]$down, neg_of(ct))
        }
    }

    # canonicalize_marker_cols is idempotent across alias spellings
    alias_sets <- list(
        cell_type = c("cell_type", "celltype", "type"),
        gene = c("gene", "marker", "gene_symbol"),
        direction = c("direction", "sign"),
        weight = c("weight"),
        species = c("species"),
        cancer = c("cancer"),
        tissue = c("tissue", "tissueType"),
        level = c("level")
    )
    for (i in seq_len(15)) {
        cols <- sample(names(alias_sets), 4)
        chosen <- vapply(cols, function(cl) sample(alias_sets[[cl]], 1), character(1))
        df <- as.data.frame(setNames(
            replicate(4, prop_rand_strings(4), simplify = FALSE),
            sample(chosen, 4, replace = TRUE)
        ), check.names = FALSE, stringsAsFactors = FALSE)
        cn <- canonicalize_marker_cols(df)
        expect_identical(canonicalize_marker_cols(cn), cn)
        expect_equal(unname(as.list(cn)), unname(as.list(df)))
    }
})

test_that("marker filters and majority_vote are sound and deterministic", {
    set.seed(20261216)
    for (i in seq_len(15)) {
        m <- sample(4:12, 1)
        df <- data.frame(
            cell_type = sample(c("A", "B"), m, replace = TRUE),
            gene = paste0("G", seq_len(m)),
            species = sample(c("human", "mouse"), m, replace = TRUE),
            stringsAsFactors = FALSE
        )
        sp <- sample(unique(df$species), 1)
        out <- apply_marker_filters(df, species = sp)
        expect_equal(out, df[df$species == sp, , drop = FALSE])
        expect_error(apply_marker_filters(df, tissue = "x"), "no `tissue` column")
        expect_error(apply_marker_filters(df, species = "zebrafish"), "No markers")

        # majority_vote: per-cluster mode ignoring unknown/NA, unknown fallback
        ncells <- sample(6:20, 1)
        clusters <- sample(paste0("cl", 1:3), ncells, replace = TRUE)
        labels <- sample(c("T", "B", "NK", "unknown"), ncells, replace = TRUE)
        if (sample(c(TRUE, FALSE), 1)) labels[sample(ncells, 1)] <- NA
        mv <- majority_vote(labels, clusters)
        expect_identical(names(mv), unique(as.character(clusters)))
        for (cl in unique(as.character(clusters))) {
            cl_labs <- labels[as.character(clusters) == cl]
            cl_labs <- cl_labs[!is.na(cl_labs)]
            known <- cl_labs[cl_labs != "unknown"]
            expected <- if (length(known) > 0) names(which.max(table(known))) else "unknown"
            expect_identical(mv[[cl]], expected)
        }

        # load_marker_table: file:// prefix and #column selection
        f <- tempfile(fileext = ".tsv")
        write_table(df, f)
        expect_equal(load_marker_table(f), df)
        sub <- load_marker_table(paste0("file://", f, "#cell_type,gene"))
        expect_identical(colnames(sub), c("cell_type", "gene"))
        expect_equal(sub, df[, c("cell_type", "gene"), drop = FALSE])
        unlink(f)
        missing_path <- tempfile("no_marker_")
        expect_error(load_marker_table(missing_path), "does not exist")
    }
})

test_that("sctype_score is finite with zero-variance marker genes and equivalent empty gs2", {
    set.seed(20261216)
    for (i in seq_len(12)) {
        ng <- sample(8:20, 1)
        nc <- sample(4:10, 1)
        genes <- paste0("G", seq_len(ng))
        mat <- matrix(
            abs(rnorm(ng * nc, 5, 2)),
            ng, nc,
            dimnames = list(genes, paste0("C", seq_len(nc)))
        )
        const_genes <- sample(genes, min(2, ng))
        mat[const_genes, ] <- sample(c(0, 5), 1)
        gs <- list(
            A = sample(genes, sample(2:min(5, ng), 1)),
            B = sample(genes, sample(2:min(5, ng), 1))
        )
        tmp <- capture.output(es <- sctype_score(mat, scaled = FALSE, gs = gs, gs2 = NULL))
        expect_true(is.data.frame(es))
        expect_true(all(is.finite(as.matrix(es))))
        expect_identical(rownames(es), names(gs))
        expect_identical(colnames(es), colnames(mat))

        empty2 <- list(A = character(0), B = character(0))
        tmp2 <- capture.output(es2 <- sctype_score(mat, scaled = FALSE, gs = gs, gs2 = empty2))
        expect_equal(as.matrix(es2), as.matrix(es), tolerance = 1e-12)
    }
})

test_that(".expand_number, .expand_findclusters_resolution and .recode_clusters preserve ordering", {
    set.seed(20261216)
    for (i in seq_len(20)) {
        k <- sample(1:50, 1)
        expect_identical(.expand_number(k), seq_len(k))
        v <- sample(1:50, sample(2:5, 1))
        expect_identical(.expand_number(v), v)

        r <- sample(c(0.1, 0.2, 0.5, 0.8, 1), 1)
        expect_equal(.expand_findclusters_resolution(r), r)
        a <- sample(0:3, 1)
        b <- a + sample(1:3, 1)
        st <- 0.5
        exp_range <- rev(unique(rev(round(seq(a, b, by = st), 2))))
        expect_equal(.expand_findclusters_resolution(sprintf("%s:%s:%s", a, b, st)), exp_range)
        r2 <- setdiff(sample(c(0.1, 0.2, 0.5, 0.8, 1), 2), r)
        if (length(r2) > 0) {
            expect_equal(
                .expand_findclusters_resolution(c(r, r2[1], r)),
                rev(unique(rev(c(r, r2[1], r))))
            )
        }

        lv <- sample(0:8, sample(2:6, 1))
        cl <- factor(sample(lv, sample(4:15, 1), replace = TRUE), levels = lv)
        prefix <- paste0("p", i)
        rec <- .recode_clusters(cl, prefix = prefix)
        expect_true(is.factor(rec))
        expect_identical(levels(rec), paste0(prefix, lv + 1L))
        expect_identical(as.character(rec), paste0(prefix, as.integer(as.character(cl)) + 1L))
    }
})

test_that(".load_expression_data reports the sample and missing path", {
    set.seed(20261216)
    for (i in seq_len(15)) {
        sam <- prop_chr_alpha(1)
        path <- file.path(tempdir(), paste0("missing_", prop_chr_alpha(1), "_", i))
        expect_error(
            .load_expression_data(path, sam, tempdir(), list(), get_logger()),
            paste0("Path not found: ", path)
        )
        expect_error(
            .load_expression_data(path, sam, tempdir(), list(), get_logger()),
            sam,
            fixed = TRUE
        )
    }
})

test_that("GetIdentityColumn picks the shortest/keyword candidate and return_all returns all matches", {
    set.seed(20261216)
    obj <- SeuratObject::pbmc_small
    base_cells <- colnames(obj)
    for (i in seq_len(15)) {
        obj2 <- obj
        nc <- length(base_cells)
        vals <- sample(c("u", "v", "w"), nc, replace = TRUE)
        md <- data.frame(row.names = base_cells)
        ncand <- sample(0:3, 1)
        cand <- unique(c(
            prop_chr_alpha(ncand, sample(c(3, 5, 7), 1)),
            if (sample(c(TRUE, FALSE), 1)) "cluster_annot" else character(0)
        ))
        if (length(cand) > 0) {
            for (nm in cand) {
                md[[nm]] <- if (sample(c(TRUE, FALSE), 1)) {
                    factor(vals)
                } else {
                    vals
                }
            }
        }
        # non candidates: numeric column and a differing character column
        md$num_col <- as.numeric(factor(vals))
        if (!"other_char" %in% cand) md$other_char <- paste0(vals, "x")
        obj2@meta.data <- md
        SeuratObject::Idents(obj2) <- factor(vals)
        cand_present <- intersect(cand, colnames(obj2@meta.data))
        if (length(cand_present) == 0) {
            expect_null(GetIdentityColumn(obj2))
        } else if (length(cand_present) == 1) {
            expect_identical(GetIdentityColumn(obj2), cand_present[1])
        } else {
            best <- NULL
            for (kw in c("cluster", "annotation", "type")) {
                kc <- cand_present[grepl(kw, tolower(cand_present))]
                if (length(kc) > 0) {
                    best <- kc[which.min(nchar(kc))]
                    break
                }
            }
            if (is.null(best)) best <- cand_present[which.min(nchar(cand_present))]
            expect_warning(res <- GetIdentityColumn(obj2), "Using")
            expect_identical(res, best)
            allres <- suppressWarnings(GetIdentityColumn(obj2, return_all = TRUE))
            expect_setequal(allres, cand_present)
            expect_true(all(allres %in% colnames(obj2@meta.data)))
        }
    }
})

test_that("EnsureSeuratScaleData merges missing rows without touching existing rows or metadata names", {
    set.seed(20261216)
    cnt <- prop_make_counts(24, 20, seed = 11)
    obj <- Seurat::CreateSeuratObject(cnt)
    obj <- Seurat::NormalizeData(obj, verbose = FALSE)
    ref <- suppressWarnings(Seurat::ScaleData(obj, features = rownames(obj), verbose = FALSE))
    ref_sd <- SeuratObject::GetAssayData(ref, assay = "RNA", layer = "scale.data")
    meta_names <- paste0("meta_", prop_chr_alpha(3, 4))
    for (nm in meta_names) obj@meta.data[[nm]] <- runif(ncol(obj))

    for (i in seq_len(10)) {
        k <- sample(5:15, 1)
        obj2 <- SeuratObject::SetAssayData(
            obj, assay = "RNA", layer = "scale.data",
            new.data = ref_sd[seq_len(k), , drop = FALSE]
        )
        candidates <- setdiff(rownames(ref_sd), rownames(ref_sd)[seq_len(k)])
        missing <- sample(candidates, min(sample(2:5, 1), length(candidates)))
        res <- EnsureSeuratScaleData(
            obj2, features = c(missing, meta_names), clip.range = NULL
        )
        got <- SeuratObject::GetAssayData(res, assay = "RNA", layer = "scale.data")
        expect_true(all(c(rownames(ref_sd)[seq_len(k)], missing) %in% rownames(got)))
        expect_false(any(meta_names %in% rownames(got)))
        expect_equal(
            as.matrix(got[rownames(ref_sd)[seq_len(k)], , drop = FALSE]),
            as.matrix(ref_sd[seq_len(k), , drop = FALSE]),
            tolerance = 1e-12
        )
        expect_equal(
            as.matrix(got[missing, , drop = FALSE]),
            as.matrix(ref_sd[missing, , drop = FALSE]),
            tolerance = 1e-8
        )
        # idempotent once all requested features are present
        expect_identical(
            EnsureSeuratScaleData(res, features = c(missing, meta_names), clip.range = NULL),
            res
        )
    }

    # all real features already scaled: metadata names alone change nothing
    full <- SeuratObject::SetAssayData(
        obj, assay = "RNA", layer = "scale.data", new.data = ref_sd
    )
    expect_identical(
        EnsureSeuratScaleData(full, features = c(rownames(ref_sd)[1:3], meta_names), clip.range = NULL),
        full
    )
})

test_that("RunSeuratUMAP forwards and records the resolved reduction and umap-learn metric", {
    set.seed(20261216)
    obj <- SeuratObject::pbmc_small
    emb <- SeuratObject::Embeddings(obj[["pca"]])
    for (nm in c("harmony", "integrated.rpca")) {
        obj[[nm]] <- Seurat::CreateDimReducObject(
            embeddings = emb,
            key = paste0(toupper(gsub("\\.", "", nm)), "_"),
            assay = SeuratObject::DefaultAssay(obj)
        )
    }
    captured <- new.env(parent = emptyenv())
    fake_runumap <- function(...) {
        args <- list(...)
        captured$reduction <- args$reduction
        captured$metric <- args$metric
        args$object
    }
    local_mocked_bindings(RunUMAP = fake_runumap, .package = "biopipen.utils")
    for (i in seq_len(12)) {
        explicit <- sample(c("pca", "harmony", "integrated.rpca"), 1)
        has_misc <- sample(c(TRUE, FALSE), 1)
        use_explicit <- sample(c(TRUE, FALSE), 1)
        obj2 <- obj
        obj2@misc$integrated_new_reduction <- if (has_misc) {
            sample(c("harmony", "integrated.rpca"), 1)
        } else {
            NULL
        }
        args <- list(dims = 1:5)
        if (use_explicit) args$reduction <- explicit
        method <- sample(c("uwot", "umap-learn"), 1)
        args$umap.method <- method
        metric <- if (sample(c(TRUE, FALSE), 1)) sample(c("cosine", "euclidean", "correlation"), 1) else NULL
        if (!is.null(metric)) args$metric <- metric
        expected_reduction <- if (use_explicit) {
            explicit
        } else if (has_misc) {
            obj2@misc$integrated_new_reduction
        } else {
            "pca"
        }
        out <- suppressWarnings(suppressMessages(
            RunSeuratUMAP(obj2, RunUMAPArgs = args, cache = FALSE)
        ))
        expect_identical(captured$reduction, expected_reduction)
        expect_identical(
            out@commands$RunSeuratUMAP@params$RunUMAPArgs$reduction,
            expected_reduction
        )
        expected_metric <- if (method == "umap-learn") metric %||% "correlation" else metric
        expect_identical(captured$metric, expected_metric)
    }
})

test_that("RunSeuratDEAnalysis missing identities warn and return an empty result or error", {
    set.seed(20261216)
    obj <- SeuratObject::pbmc_small
    obj$grp <- factor(rep(c("A", "B"), length.out = ncol(obj)))
    expected_cols <- c(
        "gene", "p_val", "avg_log2FC", "pct.1", "pct.2", "p_val_adj",
        "diff_pct", "grp"
    )
    for (i in seq_len(12)) {
        missing_id <- paste0("missing_", prop_chr_alpha(1), "_", i)
        res <- suppressMessages(expect_warning(
            RunSeuratDEAnalysis(
                obj, "grp", ident_1 = missing_id, ident_2 = "B",
                error = FALSE, cache = FALSE
            ),
            paste0("'", missing_id, "' \\(ident_1\\) is not found")
        ))
        expect_s3_class(res, "SeuratDEAnalysis")
        expect_equal(nrow(res), 0)
        expect_true(all(expected_cols %in% colnames(res)))
        expect_error(
            suppressMessages(RunSeuratDEAnalysis(
                obj, "grp", ident_1 = missing_id, ident_2 = "B",
                error = TRUE, cache = FALSE
            )),
            paste0("'", missing_id, "' \\(ident_1\\) is not found")
        )
    }
})

test_that("RunSeuratDEAnalysis replaces infinite avg_log2FC with finite sentinels", {
    set.seed(20261216)
    obj <- SeuratObject::pbmc_small
    obj$grp <- factor(rep(c("A", "B"), length.out = ncol(obj)))
    vals_env <- new.env(parent = emptyenv())
    local_mocked_bindings(
        FindMarkers = function(object, group.by, ident.1, ident.2 = NULL, ...) {
            vals <- vals_env$vals
            data.frame(
                p_val = 0.01,
                avg_log2FC = vals,
                pct.1 = 0.5, pct.2 = 0.5, p_val_adj = 0.1,
                row.names = paste0("G", seq_along(vals))
            )
        },
        .package = "biopipen.utils"
    )
    for (i in seq_len(12)) {
        ng <- sample(3:8, 1)
        vals <- round(runif(ng, -5, 5), 3)
        # sometimes force all values infinite to exercise the sentinel fallback
        n_inf <- if (sample(c(TRUE, FALSE), 1)) ng else sample(1:ng, 1)
        vals[sample(ng, n_inf)] <- sample(c(Inf, -Inf), n_inf, replace = TRUE)
        finite <- vals[is.finite(vals)]
        expected <- vals
        if (length(finite) > 0) {
            mx <- max(abs(finite))
            expected[expected == Inf] <- mx + 1
            expected[expected == -Inf] <- -mx - 1
        } else {
            expected[expected == Inf] <- 9
            expected[expected == -Inf] <- -9
        }
        vals_env$vals <- vals
        res <- suppressMessages(RunSeuratDEAnalysis(
            obj, "grp", ident_1 = "A", ident_2 = "B", cache = FALSE
        ))
        expect_true(all(is.finite(res$avg_log2FC)))
        expect_equal(as.numeric(res$avg_log2FC), as.numeric(expected), tolerance = 1e-12)
    }
})

test_that("RunSeuratDEAnalysis cache separates results computed on different assays", {
    set.seed(20261216)
    cnt <- prop_make_counts(10, 8, seed = 3)
    obj <- Seurat::CreateSeuratObject(cnt)
    obj$grp <- factor(rep(c("A", "B"), length.out = ncol(obj)))
    obj[["ALT"]] <- SeuratObject::CreateAssayObject(counts = cnt)
    seen_assays <- character(0)
    local_mocked_bindings(
        FindMarkers = function(object, group.by, ident.1, ident.2 = NULL, assay = NULL, ...) {
            seen_assays <<- c(seen_assays, assay)
            data.frame(
                p_val = 0.01,
                avg_log2FC = if (identical(assay, "RNA")) 7 else -7,
                pct.1 = 0.5, pct.2 = 0.5, p_val_adj = 0.1,
                row.names = "G1"
            )
        },
        .package = "biopipen.utils"
    )
    for (i in seq_len(10)) {
        cache_dir <- tempfile("prop_de_cache_")
        r1 <- suppressMessages(RunSeuratDEAnalysis(
            obj, "grp", ident_1 = "A", ident_2 = "B",
            assay = "RNA", cache = cache_dir
        ))
        r2 <- suppressMessages(RunSeuratDEAnalysis(
            obj, "grp", ident_1 = "A", ident_2 = "B",
            assay = "ALT", cache = cache_dir
        ))
        expect_equal(r1$avg_log2FC, 7)
        expect_equal(r2$avg_log2FC, -7)
        unlink(cache_dir, recursive = TRUE)
    }
})

test_that("ConvertAnnDataToSeurat accepts .Rds and other documented outfile extensions", {
    set.seed(20261216)
    for (i in seq_len(12)) {
        base <- file.path(tempdir(), paste0("prop_conv_", prop_chr_alpha(1), "_", i))
        bad_ext <- sample(c(".bad", ".xyz", ".Rdsx", ".txt"), 1)
        expect_error(
            suppressMessages(ConvertAnnDataToSeurat(
                infile = paste0(base, ".h5ad"),
                outfile = paste0(base, bad_ext)
            )),
            "'outfile' should be"
        )
        valid_ext <- sample(c(".rds", ".RDS", ".Rds", ".qs", ".qs2", ".h5seurat"), 1)
        err <- tryCatch(
            suppressMessages(ConvertAnnDataToSeurat(
                infile = paste0(base, "missing.h5ad"),
                outfile = paste0(base, valid_ext)
            )),
            error = function(e) conditionMessage(e)
        )
        expect_false(grepl("'outfile' should be", err, fixed = TRUE))
    }
})

test_that("AddSeuratCommand records the exact name, params, call string, assay and timestamp", {
    set.seed(20261216)
    obj <- SeuratObject::pbmc_small
    for (i in seq_len(12)) {
        nm <- paste0("PropCmd", prop_chr_alpha(1), i)
        ts <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC") + sample(0:100000, 1)
        params <- list(a = sample(1:100, 1), b = prop_chr_alpha(1))
        cs <- paste0(nm, "(object, x = ", i, ")")
        assay_used <- sample(c("RNA", "SCT"), 1)
        out <- AddSeuratCommand(
            obj, nm, call.string = cs, params = params,
            assay.used = assay_used, time.stamp = ts
        )
        cmd <- out@commands[[nm]]
        expect_identical(cmd@name, nm)
        expect_identical(cmd@time.stamp, ts)
        expect_identical(cmd@call.string, cs)
        expect_identical(cmd@params, params)
        expect_identical(cmd@assay.used, assay_used)
    }
})

test_that("RunDEGAnalysis puts ident_1 last so log2FC is ident_1 / ident_2", {
    set.seed(20261216)
    seen <- new.env(parent = emptyenv())
    local_mocked_bindings(
        .run_edger = function(exprs, meta, group_by, ident_1, ident_2, paired_by, log, ncores) {
            seen$levels <- levels(meta[[group_by]])
            seen$ident_1 <- ident_1
            seen$ident_2 <- ident_2
            data.frame(
                gene = rownames(exprs), log2FC = 0, p_val = 1, p_val_adj = 1,
                logCPM = 1, LR = 0
            )
        },
        .package = "biopipen.utils"
    )
    for (i in seq_len(10)) {
        pair <- sample(c("Control", "Treatment", "Drug", "Mock"), 2)
        ident_1 <- pair[1]
        ident_2 <- pair[2]
        ns <- sample(3:5, 1)
        samples <- paste0("s", seq_len(2 * ns))
        meta <- data.frame(
            Sample = samples,
            Group = rep(c(ident_1, ident_2), each = ns),
            stringsAsFactors = FALSE
        )
        genes <- paste0("G", seq_len(sample(3:8, 1)))
        exprs <- matrix(
            runif(length(genes) * 2 * ns, 1, 100),
            nrow = length(genes),
            dimnames = list(genes, samples)
        )
        res <- suppressMessages(RunDEGAnalysis(
            exprs, "Group", ident_1 = ident_1, ident_2 = ident_2,
            meta = meta, tool = "edgeR", cache = tempfile()
        ))
        expect_identical(seen$levels, c(ident_2, ident_1))
        expect_identical(attr(res, "ident_1"), ident_1)
        expect_identical(attr(res, "ident_2"), ident_2)
        expect_true(inherits(res, "BulkDEAnalysis"))
    }
})
