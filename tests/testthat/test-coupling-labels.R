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
