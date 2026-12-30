# Test per biblioNetwork, cocMatrix, networkStat, networkPlot, normalizeSimilarity

test_that("biblioNetwork crea matrice co-citation per references", {
  M <- load_wos_fixture()
  NetMatrix <- biblioNetwork(M, analysis = "co-citation", network = "references", sep = ";")
  expect_true(inherits(NetMatrix, "Matrix") || inherits(NetMatrix, "matrix"))
  expect_equal(nrow(NetMatrix), ncol(NetMatrix))
  expect_true(nrow(NetMatrix) > 0)
})

test_that("biblioNetwork crea matrice collaboration per autori", {
  M <- load_wos_fixture()
  NetMatrix <- biblioNetwork(M, analysis = "collaboration", network = "authors", sep = ";")
  expect_true(nrow(NetMatrix) > 0)
  expect_equal(nrow(NetMatrix), ncol(NetMatrix))
})

test_that("biblioNetwork crea matrice co-occurrences per keywords", {
  M <- load_wos_fixture()
  NetMatrix <- biblioNetwork(M, analysis = "co-occurrences", network = "keywords", sep = ";")
  expect_true(nrow(NetMatrix) > 0)
  expect_equal(nrow(NetMatrix), ncol(NetMatrix))
})

test_that("biblioNetwork crea matrice coupling per references", {
  M <- load_wos_fixture()
  NetMatrix <- biblioNetwork(M, analysis = "coupling", network = "references", sep = ";")
  expect_true(nrow(NetMatrix) > 0)
  expect_equal(nrow(NetMatrix), ncol(NetMatrix))
})

test_that("cocMatrix crea matrice bipartita sparsa", {
  M <- load_wos_fixture()
  WA <- cocMatrix(M, Field = "AU", type = "sparse", sep = ";")
  expect_true(inherits(WA, "dgCMatrix") || inherits(WA, "Matrix") || inherits(WA, "sparseMatrix"))
  expect_equal(nrow(WA), nrow(M))
})

test_that("cocMatrix mantiene due dimensioni con un solo termine distinto", {
  # Un solo termine distinto produceva un vettore invece di una matrice
  mk <- function(de) {
    M <- data.frame(
      AU = "A;B", SO = "S", PY = 2020, TC = 1, DE = de,
      SR = paste0("D", seq_along(de)), stringsAsFactors = FALSE
    )
    row.names(M) <- M$SR
    class(M) <- c("bibliometrixDB", "data.frame")
    M
  }

  WF <- cocMatrix(mk(c("X", "X", "X")), Field = "DE", type = "matrix", sep = ";")
  expect_equal(dim(WF), c(3L, 1L))

  WS <- cocMatrix(mk(c("X", "X", "X")), Field = "DE", type = "sparse", sep = ";")
  expect_equal(dim(WS), c(3L, 1L))

  # il caso multi-termine resta invariato
  expect_equal(dim(cocMatrix(mk(c("X", "Y", "X")), Field = "DE", type = "matrix", sep = ";")), c(3L, 2L))
})

# Con OpenAlex CR contiene gli id dei work citati (W + cifre). Il filtro che
# scarta le stringhe di riferimento con 10 caratteri o meno eliminava gli id
# piu' corti (7-10 caratteri): l'1,7% dei riferimenti di una raccolta reale,
# in tutte le analisi basate su CR.

test_that("cocMatrix mantiene gli id OpenAlex corti in CR", {
  M <- data.frame(
    SR = c("D1", "D2", "D3"), DB = "OPENALEX",
    CR = c("W1234567; W2741809807; W99887766", "W1234567; W99887766", "W2741809807"),
    stringsAsFactors = FALSE
  )
  row.names(M) <- M$SR
  WR <- cocMatrix(M, Field = "CR", sep = ";")
  expect_setequal(colnames(WR), c("W1234567", "W2741809807", "W99887766"))
  expect_equal(as.numeric(Matrix::rowSums(WR)), c(3, 2, 1))
})

test_that("cocMatrix scarta ancora le stringhe CR troppo corte che non sono id", {
  M <- data.frame(
    SR = c("D1", "D2"), DB = "ISI",
    CR = c("ANONYMOUS;SMITH J, 2001, J INFORMETR, V1, P1", "SMITH J, 2001, J INFORMETR, V1, P1;NO TITLE"),
    stringsAsFactors = FALSE
  )
  row.names(M) <- M$SR
  WR <- cocMatrix(M, Field = "CR", sep = ";")
  expect_equal(ncol(WR), 1L)
})

# Con short = TRUE cocMatrix() scarta gli elementi di frequenza < 2, ma contava
# le occorrenze: un riferimento ripetuto nello stesso CR (84 casi in
# management) aveva frequenza 2 pur essendo citato da un solo documento, e
# restava in una matrice che conta documenti.

test_that("cocMatrix short = TRUE conta i documenti, non le occorrenze", {
  M <- data.frame(
    SR = c("D1", "D2", "D3"), DB = "ISI",
    CR = c(
      "SMITH J, 2001, J INFORMETR, V1, P1;SMITH J, 2001, J INFORMETR, V1, P1;ROSSI A, 2005, SCIENTOMETRICS, V2, P3",
      "ROSSI A, 2005, SCIENTOMETRICS, V2, P3",
      "BIANCHI C, 2010, RES POLICY, V3, P4"
    ),
    stringsAsFactors = FALSE
  )
  row.names(M) <- M$SR
  WR <- cocMatrix(M, Field = "CR", sep = ";", short = TRUE)
  expect_equal(trimws(colnames(WR)), "ROSSI A 2005 SCIENTOMETRICS")
  # con conteggio pieno la matrice conta le occorrenze, e il filtro pure
  WF <- cocMatrix(M, Field = "CR", sep = ";", short = TRUE, binary = FALSE)
  expect_setequal(trimws(colnames(WF)), c("SMITH J 2001 J INFORMETR", "ROSSI A 2005 SCIENTOMETRICS"))
})

# Con OpenAlex (import da API) e Lens il campo CR contiene identificativi dei
# record, non stringhe di riferimento. CR_AU prendeva la parte prima della prima
# virgola, cioe' l'identificativo stesso, e la co-citazione degli "autori" era
# una rete di ID; con CR_AU vuoto biblioNetwork() si fermava con "requires
# numeric/complex matrix/vector arguments", come gia' accadeva per Lens.

test_that("metaTagExtraction CR_AU non tratta gli identificativi come autori citati", {
  M <- data.frame(
    SR = c("A", "B"), DB = "OPENALEX", stringsAsFactors = FALSE,
    CR = c("W1234567; W2741809807", "SMITH J, 2001, J INFORMETR, V1, P1;W2741809807")
  )
  M <- metaTagExtraction(M, Field = "CR_AU", sep = ";")
  expect_equal(M$CR_AU, c("", "SMITH J"))
  L <- data.frame(SR = "A", DB = "LENS", CR = "013-507-404-965-47X;112-233-445-566-77X", stringsAsFactors = FALSE)
  expect_equal(metaTagExtraction(L, Field = "CR_AU", sep = ";")$CR_AU, "")
})

test_that("biblioNetwork nomina il campo vuoto invece di fermarsi in crossprod()", {
  M <- data.frame(
    SR = c("A", "B", "C"), DB = "OPENALEX", stringsAsFactors = FALSE,
    CR = c("W1234567;W2741809807", "W1234567;W99887766", "W2741809807")
  )
  M <- metaTagExtraction(M, Field = "CR_AU", sep = ";")
  expect_error(biblioNetwork(M, analysis = "co-citation", network = "authors"), "record identifiers")
  expect_error(biblioNetwork(M[, c("SR", "DB", "CR")], analysis = "co-citation", network = "sources"),
               "not a column of M; create it with metaTagExtraction")
})

# fieldMatrixOrStop() controllava che il campo fosse una colonna di M prima di
# chiamare cocMatrix(), ma cocMatrix() costruisce KW_Merged da se': la rete di
# co-occorrenza di tutte le keyword si fermava sulle raccolte che non hanno
# ancora quella colonna, come i dataset di bibliometrixData.

test_that("biblioNetwork costruisce la co-occorrenza di all_keywords senza la colonna KW_Merged", {
  data(scientometrics, package = "bibliometrixData", envir = environment())
  expect_false("KW_Merged" %in% names(scientometrics))
  NetMatrix <- biblioNetwork(scientometrics, analysis = "co-occurrences", network = "all_keywords", n = 30)
  expect_equal(nrow(NetMatrix), ncol(NetMatrix))
  expect_gt(nrow(NetMatrix), 0)
})

test_that("networkStat calcola statistiche di rete", {
  M <- load_wos_fixture()
  NetMatrix <- biblioNetwork(M, analysis = "co-citation", network = "references", sep = ";")
  ns <- networkStat(NetMatrix)
  expect_type(ns, "list")
  expect_true("network" %in% names(ns))
})

test_that("normalizeSimilarity calcola indici di similarita", {
  M <- load_wos_fixture()
  NetMatrix <- biblioNetwork(M, analysis = "co-occurrences", network = "keywords", sep = ";")
  S <- normalizeSimilarity(NetMatrix, type = "association")
  expect_true(inherits(S, "Matrix") || is.matrix(S))
})

# normalizeSimilarity() costruiva matrici dense n x n con outer(): su una
# co-citazione di 10.000 riferimenti erano quasi 5 GB. Ora lavora solo sulle
# celle non nulle; i valori e la classe restituita devono restare quelli di
# prima, cioe' della formula applicata alla matrice densa.

test_that("normalizeSimilarity coincide con la formula densa per ogni indice", {
  C <- Matrix::Matrix(c(
    4, 2, 0, 1, 0,
    2, 3, 1, 0, 0,
    0, 1, 2, 0, 0,
    1, 0, 0, 1, 0,
    0, 0, 0, 0, 0
  ), 5, sparse = TRUE)
  dimnames(C) <- list(letters[1:5], letters[1:5])
  A <- as.matrix(C)
  D <- diag(A)
  ref <- list(
    association = A / outer(D, D),
    inclusion = A / outer(D, D, pmin),
    jaccard = A / (outer(D, D, "+") - A),
    salton = A / sqrt(outer(D, D)),
    equivalence = (A / sqrt(outer(D, D)))^2
  )
  for (ty in names(ref)) {
    r <- ref[[ty]]
    r[is.nan(r)] <- 0
    S <- normalizeSimilarity(C, type = ty)
    expect_s4_class(S, "dsCMatrix")
    expect_equal(as.matrix(S), r, info = ty)
    # la stessa matrice passata come matrix di base
    expect_equal(as.matrix(normalizeSimilarity(A, type = ty)), r, info = ty)
  }
})

test_that("normalizeSimilarity resta sparsa e simmetrica su una rete reale", {
  M <- load_wos_fixture()
  NetMatrix <- biblioNetwork(M, analysis = "co-citation", network = "references", sep = ";")
  S <- normalizeSimilarity(NetMatrix, type = "association")
  expect_s4_class(S, "dsCMatrix")
  expect_equal(Matrix::nnzero(S), Matrix::nnzero(NetMatrix))
  expect_equal(dimnames(S), dimnames(NetMatrix))
})

test_that("normalizeSimilarity rifiuta un tipo sconosciuto", {
  C <- Matrix::Matrix(diag(2), sparse = TRUE)
  expect_error(normalizeSimilarity(C, type = "cosine"), "type must be one of")
})

test_that("networkPlot genera output senza errori", {
  skip_on_cran()
  M <- load_wos_fixture()
  NetMatrix <- biblioNetwork(M, analysis = "co-citation", network = "references", sep = ";")
  net <- expect_no_error(
    suppressWarnings(networkPlot(NetMatrix, n = 10, type = "auto", verbose = FALSE))
  )
  expect_true("graph" %in% names(net))
  expect_true(inherits(net$graph, "igraph"))
})

# Una rete in cui nessuna coppia di elementi e' collegata resta senza nodi dopo
# la rimozione degli isolati. clusteringNetwork() confrontava allora una
# modularita' NaN e si fermava con "missing value where TRUE/FALSE needed";
# con walktrap, apply() su una lista di archi vuota dava "argument is of length
# zero". Basta una collezione filtrata su un solo anno (nessuna coppia di autori
# che scrive insieme) o su una sola rivista (nessuna coppia di keyword).

test_that("networkPlot rifiuta una rete in cui nessuna coppia e' collegata", {
  NM <- Matrix::Matrix(diag(c(3, 2, 1)), sparse = TRUE)
  dimnames(NM) <- list(c("A", "B", "C"), c("A", "B", "C"))
  expect_error(
    networkPlot(NM, n = 3, remove.isolates = TRUE, verbose = FALSE, cluster = "louvain", seed = 1),
    "no two items of this network are linked, so once"
  )
  # Un solo legame, ma sotto edges.min: stesso caso, e il messaggio lo dice.
  NM[1, 2] <- NM[2, 1] <- 1
  expect_error(
    networkPlot(NM, n = 3, remove.isolates = TRUE, edges.min = 2, verbose = FALSE, cluster = "louvain", seed = 1),
    "linked at least 2 times \\(edges.min\\)"
  )
})

test_that("clusteringNetwork accetta un grafo senza archi", {
  g <- igraph::make_empty_graph(3, directed = FALSE)
  igraph::V(g)$name <- c("a", "b", "c")
  for (cl in c("louvain", "leiden", "walktrap")) {
    expect_no_error(res <- suppressWarnings(clusteringNetwork(g, cl, seed = 1)))
    expect_equal(length(igraph::V(res$bsk.network)$community), 3)
  }
})

test_that("clusteringNetwork con seed resta invariato su un grafo con archi", {
  g <- igraph::make_graph(c(1, 2, 2, 3, 3, 1, 4, 5, 5, 6, 6, 4, 3, 4), directed = FALSE)
  a <- suppressWarnings(clusteringNetwork(g, "louvain", seed = 7))
  expect_equal(max(a$net_groups$membership), 2)
  expect_equal(igraph::modularity(g, a$net_groups$membership), 0.3571429, tolerance = 1e-6)
})

# La colorazione degli archi e i pesi di community.repulsion erano calcolati
# arco per arco (apply() e un ciclo con which() sui nomi): su una rete di
# 1000 riferimenti co-citati, 120.000 archi, erano i tre quarti del tempo di
# networkPlot(). Ora sono vettoriali; il risultato deve restare lo stesso.

test_that("clusteringNetwork colora gli archi interni e grigi quelli tra comunita'", {
  g <- igraph::make_graph(c(1, 2, 2, 3, 3, 1, 4, 5, 5, 6, 6, 4, 3, 4), directed = FALSE)
  igraph::V(g)$name <- letters[1:6]
  res <- suppressWarnings(clusteringNetwork(g, "louvain", seed = 7))
  comm <- igraph::V(res$bsk.network)$community
  el <- igraph::as_edgelist(res$bsk.network, names = FALSE)
  inside <- comm[el[, 1]] == comm[el[, 2]]
  expect_equal(igraph::E(res$bsk.network)$color[inside], colorlist()[comm[el[inside, 1]]])
  expect_equal(igraph::E(res$bsk.network)$color[!inside], "gray70")
  expect_equal(igraph::E(res$bsk.network)$lty, ifelse(inside, 1, 5))
})

test_that("switchLayout rafforza gli archi interni e indebolisce quelli tra comunita'", {
  g <- igraph::make_graph(c(1, 2, 2, 3, 3, 1, 4, 5, 5, 6, 6, 4, 3, 4), directed = FALSE)
  igraph::V(g)$name <- letters[1:6]
  igraph::V(g)$community <- c(1, 1, 1, 2, 2, 2)
  igraph::E(g)$weight <- 2
  w <- igraph::E(switchLayout(g, "circle", 0.5)$bsk.network)$weight
  inside <- c(rep(TRUE, 6), FALSE)
  expect_true(all(w[inside] > 2))
  expect_true(all(w[!inside] < 2))
  expect_equal(length(unique(w[inside])), 1L)
  # senza repulsione i pesi restano quelli di partenza
  expect_equal(igraph::E(switchLayout(g, "circle", 0)$bsk.network)$weight, rep(2, 7))
})

# reduceRefs() tagliava al primo "DOI " della stringa: per un autore di nome Doi
# ("DOI K, 2006, PHYS MED BIOL") era il cognome, e il riferimento diventava ""
# in cocMatrix(Field = "CR"), nelle reti di co-citazione e in rpys().

test_that("reduceRefs taglia al tag DOI, non al cognome Doi", {
  expect_equal(reduceRefs("DOI K 2006 PHYS MED BIOL V51 PR5 DOI 10.1088/X"), "DOI K 2006 PHYS MED BIOL ")
  expect_equal(reduceRefs("KANDOI S 2019 J CLEAN PROD DOI 10.1016/X"), "KANDOI S 2019 J CLEAN PROD ")
  # i riferimenti normali restano quelli di prima, spazio finale compreso
  expect_equal(reduceRefs("ARIA M 2017 J INFORMETR V11 P959 DOI 10.1016/J.JOI"), "ARIA M 2017 J INFORMETR ")
  expect_equal(reduceRefs("SMITH J 2001 BOOK TITLE DOI 10.1/X"), "SMITH J 2001 BOOK TITLE ")
})

test_that("cocMatrix tiene i riferimenti di un autore di nome Doi", {
  M <- data.frame(
    SR = c("D1", "D2"), DB = "ISI",
    CR = c("DOI K, 2006, PHYS MED BIOL, V51, PR5, DOI 10.1088/0031-9155/51/13/R02;ROSSI A, 2005, SCIENTOMETRICS, V2, P3",
           "DOI K, 2006, PHYS MED BIOL, V51, PR5"),
    stringsAsFactors = FALSE
  )
  row.names(M) <- M$SR
  WF <- cocMatrix(M, Field = "CR", sep = ";")
  expect_true("DOI K 2006 PHYS MED BIOL " %in% colnames(WF))
  expect_false("" %in% colnames(WF))
  expect_equal(sum(WF[, "DOI K 2006 PHYS MED BIOL "]), 2)
})

# cocMatrix(Field = "CR") scartava i riferimenti corti PRIMA di normalizzarli,
# quindi teneva i frammenti dei DOI SICI di Wiley spezzati sul loro ";"
# ("2-Q, DOI 10.1002/(SICI)..." diventa "2-Q "); e i nomi delle colonne e le
# celle erano normalizzati in due modi diversi per i riferimenti che iniziano
# con "(", che finivano in colonne vuote.

test_that("cocMatrix scarta i frammenti SICI e non lascia colonne vuote", {
  M <- data.frame(
    SR = c("D1", "D2"), DB = "ISI",
    CR = c(
      "SMITH J, 2001, BUS STRATEG ENVIRON, V5, P1, DOI 10.1002/(SICI)1099-0836(199603)5:1<1::AID-BSE38>3.0.CO;2-Q, DOI 10.1002/(SICI)1099-0836(199603)5:13.0.CO;ROSSI A, 2005, SCIENTOMETRICS, V2, P3",
      "(ANONYMOUS), 2010, REPORT OF THE WORKING GROUP (PART 2), P1;ROSSI A, 2005, SCIENTOMETRICS, V2, P3"
    ),
    stringsAsFactors = FALSE
  )
  row.names(M) <- M$SR
  WF <- cocMatrix(M, Field = "CR", sep = ";")
  expect_false(any(nchar(colnames(WF)) <= 10))
  expect_true(all(Matrix::colSums(WF) > 0))
  expect_equal(ncol(WF), 3L)
})

# networkPlot(degree =) sottraeva la diagonale al grado di igraph, che conta un
# self-loop due volte: Deg includeva la frequenza dell'item stesso, e un item
# con 3 co-occorrenze e frequenza 6 valeva 9 e superava degree = 8.

test_that("networkPlot degree counts off-diagonal co-occurrences, not the diagonal", {
  # "hub" occurs 20 times (diagonal) but co-occurs only once (with d): it must
  # not pass degree = 3.
  nm <- c("a", "b", "c", "d", "hub")
  X <- matrix(0, 5, 5, dimnames = list(nm, nm))
  X["a", "b"] <- 3; X["a", "c"] <- 2; X["a", "d"] <- 1
  X["b", "c"] <- 2; X["c", "d"] <- 1; X["d", "hub"] <- 1
  X <- X + t(X)
  diag(X) <- c(2, 2, 2, 1, 20)
  for (w in list(NULL, TRUE)) {
    np <- networkPlot(X, degree = 3, type = "fruchterman",
      cluster = "none", weighted = w, verbose = FALSE, seed = 1)
    v <- igraph::V(np$graph)$name
    expect_false("hub" %in% v)
    expect_setequal(v, c("a", "b", "c", "d"))
  }
  # d has exactly 3 co-occurrences: degree = 4 drops it, keeps a, b, c
  np4 <- networkPlot(X, degree = 4, type = "fruchterman",
    cluster = "none", verbose = FALSE, seed = 1)
  expect_setequal(igraph::V(np4$graph)$name, c("a", "b", "c"))
})

# igraph 3.0.0 legge la diagonale di una matrice non orientata come il doppio
# dei self-loop: errore se dispari, loop dimezzati (in silenzio) se pari (#759).

test_that("the diagonal is read as the number of loops with every igraph version", {
  nm <- c("a", "b", "c")
  A <- matrix(c(4, 1, 2, 1, 6, 0, 2, 0, 3), 3, dimnames = list(nm, nm))
  for (X in list(A, Matrix::Matrix(A, sparse = TRUE))) {
    g <- graphFromSymmetric(X)
    expect_equal(sum(igraph::which_loop(g)), 13)
    expect_equal(unname(igraph::degree(g)), unname(rowSums(A) + diag(A)))
    w <- graphFromSymmetric(X, weighted = TRUE)
    expect_equal(sort(igraph::E(w)$weight[igraph::which_loop(w)]), c(3, 4, 6))
  }
})
