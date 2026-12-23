# RunSeuratClustering must resolve one `dims` for FindNeighbors and RunUMAP so
# the clusters and the drawn UMAP use the same subspace. Without it,
# FindNeighbors fell back to Seurat's default `dims = 1:10` while RunUMAP used
# `1:min(30, ceiling(ncells / 3), ncol(reduction))`.

cmd_dims <- function(object, pattern) {
  keys <- grep(pattern, names(object@commands), value = TRUE)
  expect_length(keys, 1L)
  object@commands[[keys]]@params$dims
}

test_that("RunSeuratClustering shares default dims between FindNeighbors and RunUMAP", {
  res <- RunSeuratClustering(
    SeuratObject::pbmc_small,
    FindClustersArgs = list(resolution = 0.8),
    cache = FALSE
  )

  fn_dims <- cmd_dims(res, "^FindNeighbors\\.")
  umap_dims <- cmd_dims(res, "^RunUMAP\\.")

  expect_equal(fn_dims, umap_dims)
  expect_equal(
    fn_dims,
    res@commands[["RunSeuratUMAP"]]@params$RunUMAPArgs$dims
  )
})

test_that("RunSeuratClustering warns when FindNeighbors and RunUMAP dims differ", {
  expect_output(
    res <- RunSeuratClustering(
      SeuratObject::pbmc_small,
      FindNeighborsArgs = list(dims = 1:5),
      RunUMAPArgs = list(dims = 1:8),
      FindClustersArgs = list(resolution = 0.8),
      cache = FALSE
    ),
    "FindNeighbors dims \\(1:5\\) differ from RunUMAP dims \\(1:8\\)"
  )

  expect_equal(cmd_dims(res, "^FindNeighbors\\."), 1:5)
  expect_equal(cmd_dims(res, "^RunUMAP\\."), 1:8)
})

test_that("RunSeuratSubClustering shares default dims between FindNeighbors and RunUMAP", {
  res <- RunSeuratSubClustering(
    SeuratObject::pbmc_small,
    subset = "groups == 'g1'",
    name = "g1sub",
    cache = FALSE
  )

  params <- res@commands[["RunSeuratSubClustering.g1sub"]]@params

  expect_false(is.null(params$FindNeighborsArgs$dims))
  expect_false(is.null(params$RunUMAPArgs$dims))
  expect_equal(
    params$FindNeighborsArgs$dims,
    params$RunUMAPArgs$dims
  )
})

test_that("RunSeuratSubClustering warns when FindNeighbors and RunUMAP dims differ", {
  expect_output(
    res <- RunSeuratSubClustering(
      SeuratObject::pbmc_small,
      subset = "groups == 'g1'",
      name = "g1sub",
      FindNeighborsArgs = list(dims = 1:5),
      RunUMAPArgs = list(dims = 1:8),
      cache = FALSE
    ),
    "FindNeighbors dims \\(1:5\\) differ from RunUMAP dims \\(1:8\\)"
  )

  params <- res@commands[["RunSeuratSubClustering.g1sub"]]@params

  expect_equal(params$FindNeighborsArgs$dims, 1:5)
  expect_equal(params$RunUMAPArgs$dims, 1:8)
})
