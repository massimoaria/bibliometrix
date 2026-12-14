# Keywords with a decimal number split at the point.
#
# Web of Science exports some author keywords with the point of a version number
# replaced by the keyword separator: "Industry 4.0" arrives as "Industry 4; 0", in
# the same collection where other records carry "Industry 4.0". Read with ";" as the
# separator, that is two keywords, "INDUSTRY 4" and "0", and a thematic map shows
# "0" as a term of its own. The same happens to "Society 5.0", "Web 2.0",
# "Agriculture 4.0", ...
#
# The repair joins back a term of one or two digits to the term before it when that
# term ends with a word and a number of one or two digits: "INDUSTRY 4; 0" becomes
# "INDUSTRY 4.0". Narrow on purpose: "COVID-19; 2020" (a year after a hyphenated
# code) and JEL codes such as "Q01; 030" are keywords of their own and stay apart.

.SPLIT_NUMBER_RE <- "((?:^|;)[^;]*[ \t][0-9]{1,2})[ \t]*;[ \t]*([0-9]{1,2})[ \t]*(?=;|$)"

# Join back the numbers split from the keyword before them, in a vector of
# ";"-separated keyword lists. NA stays NA.
.rejoin_split_numbers <- function(x) {
  hit <- !is.na(x) & grepl(.SPLIT_NUMBER_RE, x, perl = TRUE)
  if (any(hit)) x[hit] <- gsub(.SPLIT_NUMBER_RE, "\\1.\\2", x[hit], perl = TRUE)
  x
}

# The same on the keyword columns of a collection. DE and ID only: DE_raw keeps the
# text of the file as it was exported, and KW_Merged is built from DE and ID after
# this (its de-duplication would already have dropped the second "0" of a record).
.rejoin_split_numbers_df <- function(M, fields = c("DE", "ID")) {
  for (f in intersect(fields, names(M))) {
    if (is.character(M[[f]])) M[[f]] <- .rejoin_split_numbers(M[[f]])
  }
  M
}
