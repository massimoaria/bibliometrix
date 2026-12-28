# Test per citations, localCitations, Hindex

test_that("citations calcola distribuzione citazioni per articolo", {
  M <- load_wos_fixture()
  CR <- citations(M, field = "article", sep = ";")
  expect_type(CR, "list")
  expect_true("Cited" %in% names(CR))
  expect_true(length(CR$Cited) > 0)
})

test_that("citations calcola distribuzione per autore", {
  M <- load_wos_fixture()
  CR <- citations(M, field = "author", sep = ";")
  expect_type(CR, "list")
  expect_true("Cited" %in% names(CR))
  expect_true(length(CR$Cited) > 0)
})

test_that("citations funziona con dati Scopus", {
  M <- load_scopus_fixture()
  CR <- citations(M, field = "article", sep = ";")
  expect_type(CR, "list")
  expect_true(length(CR$Cited) > 0)
})

test_that("localCitations calcola citazioni locali", {
  M <- load_wos_fixture()
  LC <- expect_no_error(
    suppressWarnings(suppressMessages(localCitations(M, fast.search = TRUE, verbose = FALSE)))
  )
  expect_type(LC, "list")
  expect_true(all(c("Authors", "Papers", "M") %in% names(LC)))
  expect_true(is.data.frame(LC$Authors))
  expect_true(is.data.frame(LC$Papers))
})

test_that("Hindex calcola indici per autore", {
  M <- load_wos_fixture()
  first_au <- trimws(strsplit(M$AU[1], ";")[[1]][1])
  H <- Hindex(M, field = "author", elements = first_au, sep = ";")
  expect_type(H, "list")
  expect_true("H" %in% names(H))
  expect_true("CitationList" %in% names(H))
  expect_true(is.data.frame(H$H))
  expect_true(all(c("h_index", "g_index", "m_index") %in% names(H$H)))
})

test_that("Hindex calcola indici per source", {
  M <- load_wos_fixture()
  first_so <- M$SO[1]
  H <- Hindex(M, field = "source", elements = first_so, sep = ";")
  expect_true(is.data.frame(H$H))
})

test_that("Hindex include elementi con zero citazioni con h-index pari a zero", {
  M <- data.frame(
    AU = c("SMITH J", "DOE J", "DOE J"),
    TC = c(10, 0, 0),
    PY = c(2020L, 2021L, 2022L),
    SO = c("JOURNAL A", "JOURNAL B", "JOURNAL B"),
    stringsAsFactors = FALSE
  )
  H <- Hindex(M, field = "author")
  expect_equal(nrow(H$H), 2)
  expect_true("DOE J" %in% H$H$Element)
  doe <- H$H[H$H$Element == "DOE J", ]
  expect_equal(doe$h_index, 0L)
  expect_equal(doe$g_index, 0L)
  expect_equal(doe$m_index, 0)
  expect_equal(doe$TC, 0)
  expect_equal(doe$NP, 2)
  expect_equal(sort(names(H$CitationList)), sort(H$H$Element))
})

test_that("Hindex restituisce una riga quando elements seleziona un elemento a zero citazioni", {
  M <- data.frame(
    AU = "DOE J",
    TC = 0,
    PY = 2022L,
    SO = "JOURNAL B",
    stringsAsFactors = FALSE
  )
  H <- Hindex(M, field = "author", elements = "DOE J")
  expect_equal(nrow(H$H), 1)
  expect_equal(H$H$Element, "DOE J")
  expect_equal(H$H$h_index, 0L)
})

test_that("Hindex calcola indici per source con zero citazioni", {
  M <- data.frame(
    AU = c("SMITH J", "DOE J"),
    TC = c(10, 0),
    PY = c(2020L, 2022L),
    SO = c("NATURE", "NEW JOURNAL"),
    stringsAsFactors = FALSE
  )
  H <- Hindex(M, field = "source")
  expect_equal(nrow(H$H), 2)
  expect_true("NEW JOURNAL" %in% H$H$Element)
  so <- H$H[H$H$Element == "NEW JOURNAL", ]
  expect_equal(so$h_index, 0L)
  expect_equal(so$g_index, 0L)
})


test_that("Hindex calcola i10-index per autore e source", {
  M <- data.frame(
    AU = c("SMITH J", "SMITH J", "SMITH J", "SMITH J", "SMITH J", "DOE J"),
    TC = c(25, 10, 9, 10, 0, 3),
    PY = c(2020L, 2021L, 2022L, 2023L, 2024L, 2024L),
    SO = c("JOURNAL A", "JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL B", "JOURNAL B"),
    stringsAsFactors = FALSE
  )
  H <- Hindex(M, field = "author")
  smith <- H$H[H$H$Element == "SMITH J", ]
  expect_equal(smith$i10_index, 3)
  doe <- H$H[H$H$Element == "DOE J", ]
  expect_equal(doe$i10_index, 0)

  # existing indices and column order are unchanged; i10 is appended last
  expect_equal(smith$h_index, 4L)
  expect_equal(smith$g_index, 5L)
  today <- as.numeric(format(Sys.Date(), "%Y"))
  expect_equal(smith$m_index, 4 / (today - 2020 + 1))
  expect_equal(smith$TC, 54)
  expect_equal(smith$NP, 5)
  expect_equal(
    names(H$H),
    c("Element", "h_index", "g_index", "m_index", "TC", "NP", "PY_start", "i10_index")
  )

  Hs <- Hindex(M, field = "source")
  ja <- Hs$H[Hs$H$Element == "JOURNAL A", ]
  expect_equal(ja$i10_index, 2)
})

test_that("Hindex i10-index respects the years window and drops NA citations", {
  today <- as.integer(format(Sys.Date(), "%Y"))
  M <- data.frame(
    AU = c("SMITH J", "SMITH J", "SMITH J"),
    TC = c(20, 20, NA),
    PY = c(today, today - 10L, today),
    SO = c("JOURNAL A", "JOURNAL A", "JOURNAL A"),
    stringsAsFactors = FALSE
  )
  H <- Hindex(M, field = "author", years = 5)
  smith <- H$H[H$H$Element == "SMITH J", ]
  expect_equal(smith$i10_index, 1)
  expect_equal(smith$NP, 1)

  Hall <- Hindex(M, field = "author")
  smith_all <- Hall$H[Hall$H$Element == "SMITH J", ]
  expect_equal(smith_all$i10_index, 2)
  expect_equal(smith_all$NP, 2)
})

test_that("a doubled DOI tag no longer hides a local citation", {
  skip_if_not_installed("bibliometrixData")
  # WoS exports some references as "V0027, P00164, DOI DOI 10.1111/BEER.12177": the text
  # after the first tag is empty, and the local citation was lost (2092 on management)
  expect_identical(.cr_doi(c("KOSEOGLU MA, 2018, BUS ETHICS, V0027, P00164, DOI DOI 10.1111/BEER.12177",
                             "VOGEL R, 2017, RES POLICY, V46, P1707, DOI 10.1016/J.RESPOL.2017.07.001",
                             "SMITH J, 2001, BOOK", NA)),
                   c("10.1111/BEER.12177", "10.1016/J.RESPOL.2017.07.001", "", ""))
  data(management, package = "bibliometrixData", envir = environment())
  a <- localCitations(management)$M
  expect_equal(sum(a$LCS), 2098)
  expect_equal(a$LCS[a$SR == "KOSEOGLU MA, 2018, BUS ETHICS"], 1)
})

test_that("a collection without SR_FULL keeps its document names", {
  skip_if_not_installed("bibliometrixData")
  data(scientometrics, package = "bibliometrixData", envir = environment())
  expect_false("SR_FULL" %in% names(scientometrics))
  a <- localCitations(scientometrics)$M
  # SR was rebuilt from the authors (SANCHEZ RIOFRIO AM); the stored name stays
  expect_setequal(a$SR, scientometrics$SR)
  expect_equal(sum(a$LCS), 6)
})
