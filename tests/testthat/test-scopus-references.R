# ";" separates only the references in the older Scopus layouts, both the
# co-authors and the references in the most recent one
split_refs <- function(x) trimws(strsplit(fix_scopus_author_separator(x), ";")[[1]])

test_that("references with the year before the journal stay separate", {
  cr <- paste0(
    "Smith, J., Doe, A., First title (2015) Journal A, 12, pp. 1-10; ",
    "Roe, B., Second title (2016) Journal B, 3; Poe, C., Third (2017) J C"
  )
  expect_identical(fix_scopus_author_separator(cr), cr)
})

test_that("co-authors separated by ';' stay in their reference", {
  refs <- split_refs(paste0(
    "Smith J.; Van der Berg J.-P.; Et al., First title, Journal A, 12, pp. 1-10, (2015); ",
    "Aron J.; Muellbauer J., (2006)"
  ))
  expect_identical(refs, c(
    "Smith J., Van der Berg J.-P., Et al., First title, Journal A, 12, pp. 1-10, (2015)",
    "Aron J., Muellbauer J., (2006)"
  ))
})

test_that("a reference without a year is not merged with the next one", {
  refs <- split_refs(paste0(
    "Smith J.; Doe A., First title, Journal A, (2015); Roe B., Unpublished manuscript; ",
    "Poe C.; Lee D., Third title, Journal C, (2017)"
  ))
  expect_identical(refs, c(
    "Smith J., Doe A., First title, Journal A, (2015)",
    "Roe B., Unpublished manuscript",
    "Poe C., Lee D., Third title, Journal C, (2017)"
  ))
})

test_that("a ';' inside a title does not split the reference", {
  refs <- split_refs("Poe C., Third title; a sequel, Journal C, (2017); Roe B., Fourth, (2018)")
  expect_identical(refs, c("Poe C., Third title, a sequel, Journal C, (2017)", "Roe B., Fourth, (2018)"))
})

test_that("missing, empty and single references are returned unchanged", {
  x <- c(NA, "", "Smith J., Title, (2001)")
  expect_identical(fix_scopus_author_separator(x), x)
  expect_identical(fix_scopus_author_separator(character(0)), character(0))
})
