# Test per biblioAnalysis, summary e plot

test_that("biblioAnalysis restituisce oggetto bibliometrix", {
  M <- load_wos_fixture()
  res <- biblioAnalysis(M)
  expect_s3_class(res, "bibliometrix")
  expect_true(res$Articles > 0)
  expect_true(res$nAuthors > 0)
  expect_true(is.numeric(res$Years))
})

test_that("biblioAnalysis contiene tutti i componenti attesi", {
  M <- load_wos_fixture()
  res <- biblioAnalysis(M)
  expected <- c("Articles", "Authors", "AuthorsFrac", "FirstAuthors",
                "nAUperPaper", "Appearances", "nAuthors", "MostCitedPapers",
                "Years", "Sources", "DE", "ID")
  expect_true(all(expected %in% names(res)))
})

test_that("biblioAnalysis funziona con dati Scopus", {
  M <- load_scopus_fixture()
  res <- biblioAnalysis(M)
  expect_s3_class(res, "bibliometrix")
  expect_equal(res$Articles, nrow(M))
})

test_that("biblioAnalysis funziona con dati OpenAlex", {
  M <- load_openalex_fixture()
  res <- biblioAnalysis(M)
  expect_s3_class(res, "bibliometrix")
  expect_equal(res$Articles, nrow(M))
})

test_that("summary.bibliometrix funziona senza errori", {
  M <- load_wos_fixture()
  res <- biblioAnalysis(M)
  expect_no_error(
    capture.output(summary(res, k = 5, pause = FALSE, verbose = FALSE))
  )
})

test_that("plot.bibliometrix funziona senza errori", {
  M <- load_wos_fixture()
  res <- biblioAnalysis(M)
  expect_no_error(plot(res, k = 5, pause = FALSE))
})

# ---------------------------------------------------------------------------
# Collezioni degeneri o prive di un campo obbligatorio (da PR #661).
# biblioAnalysis e i suoi metodi summary/plot leggevano valori assegnati solo
# dentro un if, e calcolavano intervalli che collassano quando la collezione non
# ha estensione. Un test per ciascun modo di rottura misurato.
# ---------------------------------------------------------------------------

# Esegue analisi, summary e plot su una collezione, senza output a schermo.
expect_pipeline_runs <- function(M) {
  res <- suppressWarnings(suppressMessages(biblioAnalysis(M)))
  expect_s3_class(res, "bibliometrix")
  expect_no_error(
    capture.output(suppressWarnings(suppressMessages(
      summary(res, k = 5, pause = FALSE, verbose = FALSE)
    )))
  )
  pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(suppressWarnings(suppressMessages(plot(res, k = 5, pause = FALSE))))
  res
}

test_that("biblioAnalysis analizza una collezione senza autori", {
  M <- load_wos_fixture()
  M$AU <- NULL
  res <- expect_pipeline_runs(M)
  # NULL, come ogni altro campo che la collezione non sostiene: 0 direbbe
  # "documenti senza autori", che e' un'altra affermazione.
  expect_null(res$Authors)
  expect_null(res$nAUperPaper)
  expect_null(res$AuSingleAuthoredArt)
  expect_null(res$AuMultiAuthoredArt)
  expect_equal(res$Appearances, 0)
  expect_equal(res$Articles, nrow(M))
})

test_that("biblioAnalysis analizza una collezione senza anno di pubblicazione", {
  M <- load_wos_fixture()
  M$PY <- NULL
  res <- expect_pipeline_runs(M)
  expect_null(res$Years)
  # Le citazioni restano note anche quando la loro eta' non lo e'.
  expect_equal(length(res$TotalCitation), nrow(M))
  expect_equal(nrow(res$MostCitedPapers), nrow(M))
  expect_true(all(is.na(res$MostCitedPapers$TCperYear)))
})

test_that("biblioAnalysis analizza una collezione senza citazioni", {
  M <- load_wos_fixture()
  M$TC <- NULL
  res <- expect_pipeline_runs(M)
  expect_null(res$TotalCitation)
  expect_null(res$MostCitedPapers)
})

test_that("summary.bibliometrix funziona senza la rivista di pubblicazione", {
  M <- load_wos_fixture()
  M$SO <- NULL
  res <- expect_pipeline_runs(M)
  expect_null(res$Sources)
})

test_that("biblioAnalysis funziona su una collezione priva del campo DB", {
  # metaTagExtraction sceglie il ramo con if (M$DB[1] == ...): senza la colonna
  # la condizione ha lunghezza zero e if() non puo' valutarla.
  M <- load_wos_fixture()
  M$DB <- NULL
  expect_pipeline_runs(M)
})

test_that("biblioAnalysis rifiuta una collezione vuota con un messaggio chiaro", {
  M <- load_wos_fixture()
  expect_error(biblioAnalysis(M[0, ]), "at least one document")
})

test_that("plot.bibliometrix disegna una collezione di un solo documento", {
  # Con un solo documento ogni intervallo e' nullo: il riquadro del logo
  # collassa e grid si ferma su un raster di proporzioni indefinite.
  M <- load_wos_fixture()
  expect_pipeline_runs(M[1, ])
})

test_that("logoDelta non restituisce mai un'estensione nulla", {
  expect_equal(logoDelta(c(0, 100)), 15)
  expect_equal(logoDelta(c(7, 7)), 1)
  expect_equal(logoDelta(2020), 1)
  expect_equal(logoDelta(c(NA, NA)), 1)
})

# sourceGrowth() su una collezione di un solo anno. PYSO ha una riga sola, e
# PYSO[, colonne] la riduceva a un vettore che as.matrix() trasformava in una
# colonna: la tabella usciva trasposta e l'assegnazione dei nomi si fermava con
# "'names' attribute [4] must be the same length as the vector [2]".

test_that("sourceGrowth su un solo anno restituisce una riga, non una tabella trasposta", {
  skip_if_not_installed("bibliometrixData")
  data(management, package = "bibliometrixData")
  class(management) <- c("bibliometrixDB", "data.frame")
  SG <- sourceGrowth(management[management$PY == 2019, ], top = 3)
  expect_equal(nrow(SG), 1)
  expect_equal(names(SG)[1], "Year")
  expect_equal(SG$Year, 2019)
  expect_true(all(vapply(SG[, -1, drop = FALSE], is.numeric, logical(1))))
})

test_that("sourceGrowth su piu' anni non cambia", {
  skip_if_not_installed("bibliometrixData")
  data(management, package = "bibliometrixData")
  class(management) <- c("bibliometrixDB", "data.frame")
  SG <- sourceGrowth(management, top = 5)
  expect_equal(names(SG)[1], "Year")
  expect_equal(nrow(SG), length(min(management$PY):max(management$PY)))
  expect_true(ncol(SG) >= 6)
})

# dominance() escludeva i co-autori che non hanno mai pubblicato da primo
# autore in articoli a piu' autori (FAA = 0), e aggiungeva righe spurie di NA
# quando k superava il numero di autori disponibili (#694).

test_that("dominance include co-autori con zero primi autorati e delimita k", {
  M <- data.frame(
    SR = paste("Paper", 1:12),
    TI = paste("Paper", 1:12),
    AU = c(
      rep("ALICE; PROF_SILVA", 4),
      "BOB; PROF_SILVA",
      rep("OTHER; PROF_SILVA", 5),
      "BOB", "BOB"
    ),
    AU_CO = NA_character_,
    PY = 2024,
    SO = "TEST JOURNAL",
    TC = 1,
    stringsAsFactors = FALSE
  )
  class(M) <- c("bibliometrixDB", "data.frame")
  res <- biblioAnalysis(M)

  DF <- dominance(res, k = 5)
  expect_equal(nrow(DF), 4)
  expect_false(any(is.na(DF$Author)))
  expect_equal(row.names(DF), as.character(1:4))

  expect_true("PROF_SILVA" %in% DF$Author)
  ps <- DF[DF$Author == "PROF_SILVA", ]
  expect_equal(ps$"Dominance Factor", 0.0)
  expect_equal(ps$"Tot Articles", 10)
  expect_equal(ps$"Single-Authored", 0)
  expect_equal(ps$"Multi-Authored", 10)
  expect_equal(ps$"First-Authored", 0)
  expect_equal(ps$"Rank by Articles", 1)
  expect_equal(ps$"Rank by DF", 4)

  # Altri autori con FAA > 0 e k ridotto
  DF2 <- dominance(res, k = 2)
  expect_equal(nrow(DF2), 2)
  expect_equal(sort(DF2$Author), c("OTHER", "PROF_SILVA"))
  expect_equal(DF2$"Rank by Articles", c(2, 1))
  expect_equal(DF2$"Rank by DF", c(1, 2))
  expect_equal(row.names(DF2), as.character(1:2))
})

test_that("dominance gestisce casi limite di borda senza errori", {
  # Solo articoli a singolo autore
  M_solo <- data.frame(
    SR = c("P1", "P2"),
    TI = c("Paper 1", "Paper 2"),
    AU = c("SOLO_A", "SOLO_B"),
    AU_CO = NA_character_,
    PY = 2024,
    SO = "JOURNAL",
    TC = 1,
    stringsAsFactors = FALSE
  )
  class(M_solo) <- c("bibliometrixDB", "data.frame")
  res_solo <- biblioAnalysis(M_solo)
  DF_solo <- dominance(res_solo)
  expect_equal(nrow(DF_solo), 0)
  expect_equal(ncol(DF_solo), 8)

  # k = 0
  DF_zero <- dominance(res_solo, k = 0)
  expect_equal(nrow(DF_zero), 0)
  expect_equal(ncol(DF_zero), 8)

  # Oggetto vuoto o privo di autori
  res_empty <- structure(list(Authors = NULL), class = "bibliometrix")
  DF_empty <- dominance(res_empty)
  expect_equal(nrow(DF_empty), 0)
  expect_equal(ncol(DF_empty), 8)

  # Input che non e' un oggetto bibliometrix
  expect_true(is.na(dominance(data.frame())))
})


test_that("dominancePlot disegna i quadranti e unisce gli autori sovrapposti", {
  DF <- data.frame(
    Author = c("A", "B", "C", "D", "E"),
    "Dominance Factor" = c(1, 0.6, 0.2, 0, 0),
    "Tot Articles" = c(2, 8, 9, 3, 3),
    "Single-Authored" = 0,
    "Multi-Authored" = c(2, 8, 9, 3, 3),
    "First-Authored" = c(2, 5, 2, 0, 0),
    "Rank by Articles" = c(5, 2, 1, 3, 3),
    "Rank by DF" = 1:5,
    check.names = FALSE
  )
  g <- dominancePlot(DF)
  expect_s3_class(g, "ggplot")
  pts <- g$data
  # D ed E hanno le stesse coordinate: un solo punto con i due nomi
  expect_equal(nrow(pts), 4)
  expect_equal(pts$Label[pts$Articles == 3], "D\nE")
  expect_equal(
    as.character(pts$Quadrant),
    c("Leaders", "Prolific leaders", "Prolific co-authors", "Co-authors")
  )
  pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(print(g))
  expect_no_error(print(dominancePlot(DF[1, ], labels = FALSE)))
})

test_that("dominancePlot rifiuta un input che non viene da dominance()", {
  expect_error(dominancePlot(data.frame(x = 1)), "returned by dominance")
  DF_empty <- dominance(structure(list(Authors = NULL), class = "bibliometrix"))
  expect_error(dominancePlot(DF_empty), "no authors")
})

test_that("dominance su M da' lo stesso risultato che su biblioAnalysis(M)", {
  M <- data.frame(
    AU = c("A;B", NA, "", "C", " A ; C;D", "B", "B;A"),
    stringsAsFactors = FALSE
  )
  class(M) <- c("bibliometrixDB", "data.frame")
  res <- suppressWarnings(biblioAnalysis(M))
  for (k in c(2, 10)) expect_identical(dominance(M, k), dominance(res, k))
  skip_if_not_installed("bibliometrixData")
  data(scientometrics, package = "bibliometrixData")
  expect_identical(
    dominance(scientometrics, 20),
    dominance(biblioAnalysis(scientometrics), 20)
  )
})

test_that("dominancePlot nomina solo la bolla con DF maggiore tra due vicine", {
  DF <- data.frame(
    Author = c("HIGH", "LOW", "FAR"),
    "Dominance Factor" = c(0.52, 0.5, 0.1),
    "Tot Articles" = c(10, 10, 30),
    "Single-Authored" = 0,
    "Multi-Authored" = c(10, 10, 30),
    "First-Authored" = c(5, 5, 3),
    "Rank by Articles" = c(2, 2, 1),
    "Rank by DF" = 1:3,
    check.names = FALSE
  )
  g <- dominancePlot(DF)
  text_layer <- Filter(function(l) inherits(l$geom, "GeomText"), g$layers)
  shown <- unlist(lapply(text_layer, function(l) l$data$Label))
  expect_setequal(shown, c("HIGH", "FAR"))
  # Con labels = FALSE resta solo il testo dei quadranti
  expect_false(any(vapply(dominancePlot(DF, labels = FALSE)$layers,
    function(l) inherits(l$geom, "GeomText") && "Label" %in% names(l$data),
    logical(1))))
})

# #732: verbose = TRUE stampava nulla, e le tabelle di una collezione piccola
# avevano righe NA fino a k
summary_test_M <- function(DE = NULL, ID = NULL) {
  M <- data.frame(
    TI = c("PAPER 1", "PAPER 2", "PAPER 3"), AU = c("DOE J;SMITH A", "DOE J", "ROSSI M"),
    SO = c("JOURNAL A", "JOURNAL B", "JOURNAL A"), PY = c(2020L, 2021L, 2022L),
    TC = c(5, 10, 1), CR = "REF 1", DB = "ISI", stringsAsFactors = FALSE
  )
  if (!is.null(DE)) M$DE <- DE
  if (!is.null(ID)) M$ID <- ID
  M
}
# le colonne formattate da summary sono AsIs e con spazi
col_text <- function(x) as.character(trimws(unclass(x)))

test_that("summary stampa con verbose = TRUE e tace con verbose = FALSE (#732)", {
  res <- suppressWarnings(suppressMessages(biblioAnalysis(summary_test_M())))
  expect_gt(length(capture.output(summary(res, verbose = TRUE, pause = FALSE))), 0)
  expect_length(capture.output(summary(res, verbose = FALSE, pause = FALSE)), 0)
  expect_identical(capture.output(summary(res, verbose = TRUE, pause = FALSE)),
                   capture.output(summary(res, pause = FALSE)))
})

test_that("summary non aggiunge righe NA a una collezione piccola (#732)", {
  res <- suppressWarnings(suppressMessages(biblioAnalysis(summary_test_M())))
  s <- summary(res, verbose = FALSE)
  expect_equal(nrow(s$MostProdAuthors), 3)
  expect_equal(col_text(s$MostProdAuthors[[1]]), c("DOE J", "ROSSI M", "SMITH A"))
  expect_equal(nrow(s$MostCitedPapers), 3)
  expect_false(any(trimws(as.matrix(s$MostCitedPapers)) == "NA"))
})

test_that("le parole chiave seguono la lista piu' lunga, l'altra resta vuota (#732)", {
  M <- summary_test_M(DE = c("A;B;C;D", "E;F;G", "H;I;J;K;L"), ID = c("X", NA, NA))
  kw <- summary(suppressWarnings(suppressMessages(biblioAnalysis(M))), verbose = FALSE)$MostRelKeywords
  expect_equal(nrow(kw), 10)
  expect_equal(col_text(kw[[1]]), LETTERS[1:10])
  expect_equal(col_text(kw[[3]]), c("X", rep("", 9)))
  expect_equal(col_text(kw[[4]]), c("1", rep("", 9)))

  # Keywords Plus del tutto assenti: prima un errore con la correzione proposta
  M <- summary_test_M(DE = c("A;B", "C", "D"), ID = NA_character_)
  kw <- summary(suppressWarnings(suppressMessages(biblioAnalysis(M))), verbose = FALSE)$MostRelKeywords
  expect_equal(col_text(kw[[1]]), c("A", "B", "C", "D"))
  expect_true(all(col_text(kw[[3]]) == ""))

  # k = Inf mostra tutte le parole chiave di entrambe le liste
  kw <- summary(suppressWarnings(suppressMessages(biblioAnalysis(
    summary_test_M(DE = c("A;B;C;D", "E;F;G", "H;I;J;K;L"), ID = c("X", NA, NA))))),
    k = Inf, verbose = FALSE)$MostRelKeywords
  expect_equal(nrow(kw), 12)
})

test_that("summary di management resta uguale con k = 10", {
  skip_if_not_installed("bibliometrixData")
  data(management, package = "bibliometrixData")
  s <- summary(suppressWarnings(suppressMessages(biblioAnalysis(management))), verbose = FALSE)
  for (tab in c("MostProdAuthors", "MostCitedPapers", "MostProdCountries", "TCperCountries",
                "MostRelSources", "MostRelKeywords")) {
    expect_equal(nrow(s[[tab]]), 10, label = tab)
    # la prima colonna e' il nome: mai vuota o NA (altre colonne, come il DOI, possono mancare)
    expect_false(any(col_text(s[[tab]][[1]]) %in% c("NA", "")), label = tab)
  }
})

test_that("biblioAnalysis works when no institution is recognised in C1", {
  data(management, package = "bibliometrixData")
  M <- management[1:20, ]
  M$C1 <- "Somewhere, Brazil"
  M$RP <- NA
  M <- M[, setdiff(names(M), c("C3", "AU_UN", "AU1_UN", "AU_CO", "AU1_CO"))]
  res <- biblioAnalysis(M)
  expect_null(res$Affiliations)
  expect_null(res$Aff_frac)
  expect_equal(res$Articles, 20)
  expect_no_error(capture.output(summary(res, k = 5, pause = FALSE)))
})
