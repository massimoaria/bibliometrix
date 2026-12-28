#' Creating Bibliographic networks
#'
#' \code{biblioNetwork} creates different bibliographic networks from a bibliographic data frame.
#'
#' The function \code{\link{biblioNetwork}} can create a collection of bibliographic networks
#' following the approach proposed by Batagelj & Cerinsek (2013) and Aria & cuccurullo (2017).\cr\cr
#' Typical networks output of \code{biblioNetwork} are:\cr\cr
#' #### Collaboration Networks ############\cr
#' -- Authors collaboration (analysis = "collaboration", network = "authors")\cr
#' -- University collaboration (analysis = "collaboration", network = universities")\cr
#' -- Country collaboration (analysis = "collaboration", network = "countries")\cr\cr
#' #### Co-citation Networks ##############\cr
#' -- Authors co-citation (analysis = "co-citation", network = "authors")\cr
#' -- Reference co-citation (analysis = "co-citation", network = "references")\cr
#' -- Source co-citation (analysis = "co-citation", network = "sources")\cr\cr
#' #### Coupling Networks ################\cr
#' -- Manuscript coupling (analysis = "coupling", network = "references")\cr
#' -- Authors coupling (analysis = "coupling", network = "authors")\cr
#' -- Source coupling (analysis = "coupling", network = "sources")\cr
#' -- Country coupling (analysis = "coupling", network = "countries")\cr\cr
#' #### Co-occurrences Networks ################\cr
#' -- Authors co-occurrences (analysis = "co-occurrences", network = "authors")\cr
#' -- Source co-occurrences (analysis = "co-occurrences", network = "sources")\cr
#' -- Keyword co-occurrences (analysis = "co-occurrences", network = "keywords")\cr
#' -- Author-Keyword co-occurrences (analysis = "co-occurrences", network = "author_keywords")\cr
#' -- Title content co-occurrences (analysis = "co-occurrences", network = "titles")\cr
#' -- Abstract content co-occurrences (analysis = "co-occurrences", network = "abstracts")\cr\cr
#'
#' References:\cr
#' Batagelj, V., & Cerinsek, M. (2013). On bibliographic networks. Scientometrics, 96(3), 845-864.\cr
#' Aria, M., & Cuccurullo, C. (2017). bibliometrix: An R-tool for comprehensive science mapping analysis. Journal of Informetrics, 11(4), 959-975.\cr
#'
#' @param M is a bibliographic data frame obtained by the converting function
#'   \code{\link{convert2df}}. It is a data matrix with cases corresponding to
#'   manuscripts and variables to Field Tag in the original SCOPUS and Clarivate Analytics WoS file.
#' @param analysis is a character object. It indicates the type of analysis can be performed.
#'   \code{analysis} argument can be \code{"collaboration"}, \code{"coupling"}, \code{"co-occurrences"}  or \code{"co-citation"}.
#'   Default is \code{analysis = "coupling"}.
#' @param network is a character object. It indicates the network typology. The \code{network} argument can be
#' \code{"authors"}, \code{"references"}, \code{"sources"}, \code{"countries"},\code{"keywords"}, \code{"author_keywords"},\code{"all_keywords"}, \code{"titles"}, or \code{"abstracts"}.
#' Default is \code{network = "authors"}.
#' @param n is an integer. It indicates the number of items to select. If \code{N = NULL}, all items are selected.
#' @param sep is the field separator character. This character separates strings in each column of the data frame. The default is \code{sep = ";"}.
#' @param short is a logical. If TRUE all items with frequency<2 are deleted to reduce the matrix size.
#' @param shortlabel is logical. IF TRUE, reference labels are stored in a short format. Default is \code{shortlabel=TRUE}.
#' @param remove.terms is a character vector. It contains a list of additional terms to delete from the documents before term extraction. The default is \code{remove.terms = NULL}.
#' @param synonyms is a character vector. Each element contains a list of synonyms, separated by ";",  that will be merged into a single term (the first word contained in the vector element). The default is \code{synonyms = NULL}.
#' @return It is a squared network matrix. It is an object of class \code{dgMatrix} of the package \code{Matrix}.
#' @examples
#' # EXAMPLE 1: Authors collaboration network
#'
#' # data(scientometrics, package = "bibliometrixData")
#'
#' # NetMatrix <- biblioNetwork(scientometrics, analysis = "collaboration",
#' # network = "authors", sep = ";")
#'
#' # net <- networkPlot(NetMatrix, n = 30, type = "kamada", Title = "Collaboration",labelsize=0.5)
#'
#'
#' # EXAMPLE 2: Co-citation network
#'
#' data(scientometrics, package = "bibliometrixData")
#'
#' NetMatrix <- biblioNetwork(scientometrics,
#'   analysis = "co-citation",
#'   network = "references", sep = ";"
#' )
#'
#' net <- networkPlot(NetMatrix, n = 30, type = "kamada", Title = "Co-Citation", labelsize = 0.5)
#'
#' @seealso \code{\link{convert2df}} to import and convert a SCOPUS and Thomson
#'   Reuters' ISI Web of Knowledge export file in a data frame.
#' @seealso \code{\link{cocMatrix}} to compute a co-occurrence matrix.
#' @seealso \code{\link{biblioAnalysis}} to perform a bibliometric analysis.
#'
#' @export

biblioNetwork <-
  function(M,
           analysis = "coupling",
           network = "authors",
           n = NULL,
           sep = ";",
           short = FALSE,
           shortlabel = TRUE,
           remove.terms = NULL,
           synonyms = NULL) {
    crossprod <- Matrix::crossprod
    NetMatrix <- NA
    if (analysis == "coupling") {
      switch(network,
        authors = {
          WA <- fieldMatrixOrStop(M, Field = "AU", type = "sparse", n, sep, short = short)
          WCR <- fieldMatrixOrStop(M, Field = "CR", type = "sparse", n, sep, short = short)
          CRA <- crossprod(WCR, WA)
          NetMatrix <- crossprod(CRA, CRA)
        },
        references = {
          WCR <- Matrix::t(fieldMatrixOrStop(M, Field = "CR", type = "sparse", n, sep, short = short))
          NetMatrix <- crossprod(WCR, WCR)
        },
        sources = {
          WSO <- fieldMatrixOrStop(M, Field = "SO", type = "sparse", n, sep, short = short)
          WCR <- fieldMatrixOrStop(M, Field = "CR", type = "sparse", n, sep, short = short)
          CRSO <- crossprod(WCR, WSO)
          NetMatrix <- crossprod(CRSO, CRSO)
        },
        countries = {
          WCO <- fieldMatrixOrStop(M, Field = "AU_CO", type = "sparse", n, sep, short = short)
          WCR <- fieldMatrixOrStop(M, Field = "CR", type = "sparse", n, sep, short = short)
          CRCO <- crossprod(WCR, WCO)
          NetMatrix <- crossprod(CRCO, CRCO)
        }
      )
    }

    if (analysis == "co-occurrences") {
      switch(network,
        authors = {
          WA <- fieldMatrixOrStop(M, Field = "AU", type = "sparse", n, sep, short = short)
        },
        keywords = {
          WA <- fieldMatrixOrStop(M, Field = "ID", type = "sparse", n, sep, short = short, remove.terms = remove.terms, synonyms = synonyms)
        },
        author_keywords = {
          WA <- fieldMatrixOrStop(M, Field = "DE", type = "sparse", n, sep, short = short, remove.terms = remove.terms, synonyms = synonyms)
        },
        all_keywords = {
          WA <- fieldMatrixOrStop(M, Field = "KW_Merged", type = "sparse", n, sep, short = short, remove.terms = remove.terms, synonyms = synonyms)
        },
        titles = {
          WA <- fieldMatrixOrStop(M, Field = "TI_TM", type = "sparse", n, sep, short = short, remove.terms = remove.terms, synonyms = synonyms)
        },
        abstracts = {
          WA <- fieldMatrixOrStop(M, Field = "AB_TM", type = "sparse", n, sep, short = short, remove.terms = remove.terms, synonyms = synonyms)
        },
        sources = {
          WA <- fieldMatrixOrStop(M, Field = "SO", type = "sparse", n, sep, short = short)
        }
      )
      NetMatrix <- crossprod(WA, WA)
    }



    if (analysis == "co-citation") {
      switch(network,
        authors = {
          WA <- fieldMatrixOrStop(M, Field = "CR_AU", type = "sparse", n, sep, short = short)
        },
        references = {
          WA <- fieldMatrixOrStop(M, Field = "CR", type = "sparse", n, sep, short = short)
        },
        sources = {
          WA <- fieldMatrixOrStop(M, Field = "CR_SO", type = "sparse", n, sep, short = short)
        }
      )
      NetMatrix <- crossprod(WA, WA)
    }

    if (analysis == "collaboration") {
      switch(network,
        authors = {
          WA <- fieldMatrixOrStop(M, Field = "AU", type = "sparse", n, sep, short = short)
        },
        universities = {
          WA <- fieldMatrixOrStop(M, Field = "AU_UN", type = "sparse", n, sep, short = short)
        },
        countries = {
          WA <- fieldMatrixOrStop(M, Field = "AU_CO", type = "sparse", n, sep, short = short)
        }
      )
      NetMatrix <- crossprod(WA, WA)
    }


    # delete empty vertices
    # drop = FALSE: a network of one item is still a matrix
    named <- nchar(colnames(NetMatrix)) != 0
    NetMatrix <- NetMatrix[named, named, drop = FALSE]

    # short label for scopus references
    if (network == "references" & M$DB[1] == "SCOPUS") {
      ind <- which(regexpr("[A-Za-z]", substr(colnames(NetMatrix), 1, 1)) == 1)
      NetMatrix <- NetMatrix[ind, ind, drop = FALSE]
    }
    if (network == "references" & isTRUE(shortlabel)) {
      LABEL <- labelShort(NetMatrix, db = tolower(M$DB[1]))
      LABEL <- removeDuplicatedlabels(LABEL)
      colnames(NetMatrix) <- rownames(NetMatrix) <- LABEL
    }
    # short label for scopus references
    # if (network == "references") {
    #   ind <- which(regexpr("[A-Za-z]", substr(colnames(NetMatrix), 1, 1)) == 1)
    #   NetMatrix <- NetMatrix[ind, ind]
    #   if (isTRUE(shortlabel)) {
    #     LABEL <- labelShort(NetMatrix, db = tolower(M$DB[1]))
    #     LABEL <- removeDuplicatedlabels(LABEL)
    #     colnames(NetMatrix) <- rownames(NetMatrix) <-  LABEL
    #   }
    #
    # }

    # if (analysis != "coupling") {
    #   attr(NetMatrix, "PY") <- attr(WA, "PY")
    # }
    return(NetMatrix)
  }

# cocMatrix() returns NA, or a message, when a field holds no item, and
# crossprod() then stopped with "requires numeric/complex matrix/vector
# arguments". Name the field instead.
fieldMatrixOrStop <- function(M, Field, ...) {
  # cocMatrix() builds KW_Merged itself (mergeKeywords()), so it need not be a column yet
  if (!(Field %in% names(M)) && Field != "KW_Merged") {
    stop("biblioNetwork(): the field ", Field, " is not a column of M",
         if (Field %in% c("CR_AU", "CR_SO", "AU_CO", "AU_UN")) paste0("; create it with metaTagExtraction(M, Field = \"", Field, "\")"),
         call. = FALSE)
  }
  W <- cocMatrix(M, Field = Field, ...)
  if (!inherits(W, "Matrix") && !is.matrix(W)) {
    why <- if (Field %in% c("CR_AU", "CR_SO") && "CR" %in% names(M) &&
      mean(isReferenceId(unlist(strsplit(M$CR[!is.na(M$CR)], ";"))), na.rm = TRUE) > 0.9) {
      paste0(": the cited references of this collection are record identifiers (OpenAlex, Lens), ",
             "which name no cited author or source")
    } else {
      ""
    }
    stop("biblioNetwork(): the field ", Field, " holds no item to build the network on", why, call. = FALSE)
  }
  W
}

### shortlabel
labelShort <- function(NET, db = "isi") {
  LABEL <- colnames(NET)
  YEAR <- suppressWarnings(as.numeric(sub(".*(\\d{4}).*", "\\1", LABEL)))
  YEAR[is.na(YEAR)] <- ""
  switch(db,
    isi = {
      AU <- strsplit(LABEL, " ")
      AU <- unlist(lapply(AU, function(l) {
        paste(l[1], " ", l[2], sep = "")
      }))
      LABEL <- paste0(AU, " ", YEAR, sep = "")
    },
    scopus = {
      AU <- strsplit(LABEL, "\\. ")
      AU <- unlist(lapply(AU, function(l) {
        l[1]
      }))
      LABEL <- paste0(AU, ". ", YEAR, sep = "")
    }
  )

  return(LABEL)
}

removeDuplicatedlabels <- function(LABEL) {
  ## assign an unique name to each label
  tab <- sort(table(LABEL), decreasing = T)
  dup <- names(tab[tab > 1])
  for (i in 1:length(dup)) {
    ind <- which(LABEL %in% dup[i])
    if (length(ind) > 0) {
      LABEL[ind] <- paste0(LABEL[ind], "-", as.character(1:length(ind)), sep = "")
    }
  }
  return(LABEL)
}
