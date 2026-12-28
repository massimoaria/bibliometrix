utils::globalVariables(c("X1", "X2", "tag", "orig"))

csvScopus2df <- function(file) {
  options(readr.num_columns = 0)

  ## import all files in a single data frame
  for (i in 1:length(file)) {
    D <- read_csv(file[i],
      na = character(), quote = '"', trim_ws = FALSE, progress = show_progress(),
      col_types = cols(.default = col_character())
    ) %>% # Introduced to remove cols parsing errors
      # mutate(across(!where(is.numeric), as.character)) %>%   # not yet necessary with the inclusion of previuos line
      mutate(across(where(is.character), function(x) tidyr::replace_na(x, ""))) %>% as.data.frame()

    if (i > 1) {
      l <- intersect(l, names(D))
      DATA <- rbind(DATA[l], D[l])
    } else {
      l <- names(D)
      DATA <- D
    }
  }

  if (nrow(DATA) == 0) noRecordsFound("Scopus CSV")

  ## Post-Processing

  # column re-labelling
  DATA <- labelling(DATA)

  # Authors' names cleaning (surname and initials)
  DATA$AU <- gsub("\\.", "", DATA$AU)
  #DATA$AU <- gsub(",", ";", DATA$AU)
  DATA$AU <- gsub(",", "", DATA$AU)

  # Scopus "Author full names" (AF) carries a trailing Scopus Author ID per author
  # — "REID, MONIQUE (34873313300); DU PLESSIS, STAN (6603911971)". Strip the IDs
  # (they break author-name matching/display, e.g. Author Profile, when AF is used
  # as the author field) and normalize the author separator to ";".
  if ("AF" %in% names(DATA)) {
    DATA$AF <- gsub("\\s*\\([0-9]+\\)", "", DATA$AF)
    DATA$AF <- trimws(gsub("\\s*;\\s*", ";", DATA$AF))
  }

  ### store raw affiliation format to extract link among authors and affiliations
  DATA$C1raw <- DATA$C1
  ###

  # Affiliation
  if (!("C1" %in% names(DATA))) {
    DATA$C1 <- NA
  } else {
    DATA$C1 <- unlist(lapply(strsplit(DATA$C1, ";"), function(l) {
      l <- paste(gsub(".*\\., ", "", l), collapse = ";", sep = "")
    }))
  }
  # Iso Source Titles
  if ("JI" %in% names(DATA)) {
    DATA$J9 <- gsub("\\.", "", DATA$JI)
  } else {
    DATA$J9 <- DATA$JI <- sapply(DATA$SO, AbbrevTitle, USE.NAMES = FALSE)
  }

  # Fix new Scopus CSV format: replace ";" between authors with ","
  # so that ";" remains only as separator between different references
  if ("CR" %in% names(DATA)) {
    DATA$CR <- fix_scopus_author_separator(DATA$CR)
  }

  DI <- DATA$DI
  URL <- DATA$URL
  AB <- DATA$AB
  TI <- DATA$TI
  DE <- DATA$DE
  DATA <- data.frame(lapply(DATA, toupper))
  DATA$AB_raw <- AB
  DATA$TI_raw <- TI
  DATA$DE_raw <- DE
  DATA$DI <- DI
  DATA$URL <- URL
  return(DATA)
}


#' Fix author separators in Scopus CSV references
#'
#' Scopus exports cited references in more than one layout. In the most recent
#' one the year closes the reference and ";" separates both the co-authors and
#' the references ("SMITH J.; DOE A., TITLE, JOURNAL, 12, (2015); ..."). In the
#' others ("SMITH, J., DOE, A., TITLE (2015) JOURNAL, 12; ...") ";" only
#' separates references. This function replaces ";" with "," inside a reference,
#' so that the remaining ";" always separate references.
#'
#' A piece made only of an author name always belongs to the next piece. Where
#' the year closes the references, a piece without a final year ends a reference
#' only if the next one starts with an author name: otherwise the ";" is taken
#' as part of a title.
#'
#' @param cr_vec Character vector of CR strings
#' @return Character vector with fixed separators
#' @noRd
fix_scopus_author_separator <- function(cr_vec) {
  todo <- which(!is.na(cr_vec) & grepl(";", cr_vec, fixed = TRUE))
  if (length(todo) == 0) return(cr_vec)

  pieces <- strsplit(cr_vec[todo], ";", fixed = TRUE)
  doc <- rep(seq_along(pieces), lengths(pieces))
  piece <- trimws(unlist(pieces))
  keep <- nzchar(piece)
  doc <- doc[keep]
  piece <- piece[keep]
  if (length(piece) == 0) return(cr_vec)

  # "SMITH J.", "VAN DER BERG J.-P.", "Et al."
  author <- paste0(
    "^(?:(?:(?:\\p{Lu}|d['\u2019])[\\p{L}'\u2019-]*|de|del|della|der|den|di|da|dos|du|la|le|van|von|ten|ter|el|al|bin|y)\\s+){1,5}",
    "(?:\\p{Lu}\\p{Ll}?\\.[ -]?)+"
  )
  is_author <- grepl(paste0(author, "$"), piece, perl = TRUE) |
    grepl("^et al\\.?$", piece, ignore.case = TRUE)
  starts_with_author <- is_author | grepl(paste0(author, ","), piece, perl = TRUE)
  has_year <- grepl("\\(\\d{4}\\)", piece)
  ends_with_year <- grepl("\\(\\d{4}\\)$", piece)

  # layout of each document: does the year close the references?
  n_doc <- length(pieces)
  year_last <- (tabulate(doc[ends_with_year], n_doc) * 2 > tabulate(doc[has_year], n_doc))[doc]

  n <- length(piece)
  next_starts <- c(starts_with_author[-1], FALSE)
  ends_ref <- ends_with_year | !year_last |
    (grepl(",", piece, fixed = TRUE) & next_starts)
  ends_ref <- ends_ref & !is_author

  last_of_doc <- c(doc[-1] != doc[-n], TRUE)
  glue <- ifelse(last_of_doc, "", ifelse(ends_ref, "; ", ", "))
  fixed <- vapply(split(paste0(piece, glue), doc), paste, character(1), collapse = "")
  cr_vec[todo[as.integer(names(fixed))]] <- unname(fixed)

  cr_vec
}


labelling <- function(DATA) {
  ## column re-labelling

  df_tag <- data.frame(
    rbind(
      c("Abbreviated Source Title", "JI"),
      c("Affiliations", "C1"),
      c("Authors with affiliations", "C1_raw"),
      c("Author Addresses", "C1_raw"),
      c("Authors", "AU"),
      c("Author Names", "AU"),
      c("Author full names", "AF"),
      c("Source title", "SO"),
      c("Titles", "TI"),
      c("Title", "TI"),
      c("Publication Year", "PY"),
      c("Year", "PY"),
      c("Volume", "VL"),
      c("Issue", "IS"),
      c("Page count", "PP"),
      c("Cited by", "TC"),
      c("DOI", "DI"),
      c("Link", "URL"),
      c("Abstract", "AB"),
      c("Author Keywords", "DE"),
      c("Indexed Keywords", "ID"),
      c("Index Keywords", "ID"),
      c("Funding Details", "FU"),
      c("Funding Texts", "FX"),
      c("Funding Text 1", "FX"),
      c("References", "CR"),
      c("Correspondence Address", "RP"),
      c("Publisher", "PU"),
      c("Open Access", "OA"),
      c("Language of Original Document", "LA"),
      c("Document Type", "DT"),
      c("Source", "DB"),
      c("EID", "UT")
    )
  ) %>%
    rename(
      orig = X1,
      tag = X2
    )

  label <- data.frame(orig = names(DATA)) %>%
    left_join(df_tag, by = "orig") %>%
    mutate(tag = ifelse(is.na(tag), orig, tag))

  names(DATA) <- label$tag
  
  if (!"C1" %in% names(DATA)) {
    if ("C1_raw" %in% names(DATA)) {
      DATA$C1 <- DATA$C1_raw
    } else {
      DATA$C1 <- NA
    }
  }

  return(DATA)
}
