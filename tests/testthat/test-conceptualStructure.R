test_that("conceptualStructure analyses exactly the terms reaching minDegree", {
  skip_if_not_installed("bibliometrixData")
  skip_if_not_installed("FactoMineR")
  data(management, package = "bibliometrixData")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  res <- suppressWarnings(suppressMessages(
    conceptualStructure(management,
      field = "DE", method = "CA", minDegree = 4,
      clust = 3, graph = FALSE
    )
  ))

  W <- cocMatrix(management, Field = "DE", binary = FALSE)
  kept <- tolower(colnames(W)[Matrix::colSums(W) >= 4])
  docs <- Matrix::rowSums(W[, Matrix::colSums(W) >= 4, drop = FALSE]) > 0

  expect_setequal(rownames(res$km.res$data), kept)
  expect_equal(nrow(res$docCoord), sum(docs))
})
