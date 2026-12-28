test_that("each author gets its terms, repeated by frequency", {
  M <- data.frame(
    AU = c("SMITH J;DOE A", "SMITH J", "SMITH J", "DOE A", "ROE B"),
    DE = c("ALPHA;BETA", "ALPHA", "ALPHA", "BETA", NA),
    TI = paste("TITLE", 1:5), SO = "J", PY = 2001:2005, TC = 0,
    CR = NA_character_, DB = "ISI", SR = paste0("D", 1:5),
    stringsAsFactors = FALSE
  )
  df_lab <- data.frame(authors = c("SMITH J", "DOE A", "ROE B"), Cluster = 1:3)
  w <- labeling(M, df_lab, term = "DE", n = NULL, n.labels = 1, analysis = "authors", ngrams = 1)
  # ALPHA: 3 times for Smith, 1 for Doe; BETA: 1 for Smith, 2 for Doe. Roe has
  # no keyword (and a single document, so no row among the authors)
  expect_identical(w, c("alpha - conf 75%", "beta - conf 66.7%", "no_label"))
})

test_that("couplingMap() explains that a single unit cannot be coupled", {
  skip_if_not_installed("bibliometrixData")
  # scientometrics holds one source only
  data(scientometrics, package = "bibliometrixData", envir = environment())
  for (field in c("CR", "ID")) {
    expect_error(
      couplingMap(scientometrics, analysis = "sources", field = field, n = 50),
      "at least two sources are needed"
    )
  }
})

test_that("couplingMap() returns the map when no unit has a term for the labels", {
  skip_if_not_installed("bibliometrixData")
  data(management, package = "bibliometrixData", envir = environment())
  for (missing in list(NA, "")) {
    management$DE <- missing
    for (analysis in c("documents", "authors", "sources")) {
      expect_warning(
        res <- couplingMap(management, analysis = analysis, n = 50, minfreq = 1, label.term = "DE"),
        "no term in the field DE"
      )
      expect_gt(res$nclust, 0)
      expect_true(all(res$clusters$label == "no_label"))
    }
  }
})

test_that("labeling() handles terms that no labelled author carries", {
  M <- data.frame(
    AU = c("SMITH J", "SMITH J", "DOE A", "DOE A"), DE = c(NA, NA, "ALPHA", "BETA"),
    TI = paste("TITLE", 1:4), SO = "J", PY = 2001:2004, TC = 0,
    CR = NA_character_, DB = "ISI", SR = paste0("D", 1:4), stringsAsFactors = FALSE
  )
  df_lab <- data.frame(authors = "SMITH J", Cluster = 1)
  expect_warning(
    w <- labeling(M, df_lab, term = "DE", n = NULL, n.labels = 1, analysis = "authors", ngrams = 1),
    "no term in the field DE"
  )
  expect_identical(w, "no_label")
})

test_that("biblioNetwork() keeps a network of one item as a matrix", {
  skip_if_not_installed("bibliometrixData")
  data(scientometrics, package = "bibliometrixData", envir = environment())
  net <- biblioNetwork(scientometrics, analysis = "coupling", network = "sources")
  expect_identical(dim(net), c(1L, 1L))
})
