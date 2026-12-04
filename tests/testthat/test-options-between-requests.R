context("options between requests")

# A wrapper passes only the arguments of its call (jasp-desktop#6394): the form gives the other options
# their default. The bridge keeps one form per qml file, so a request must start from the defaults of
# the form, not from the values that a previous request bound to it.

minimalQml <- function() testthat::test_path("fixtures", "minimalModule", "inst", "qml", "MinimalAnalysis.qml")

parseMinimal <- function(options) {
  json <- if (length(options)) jsonlite::toJSON(options, auto_unbox = TRUE) else "{}"
  result <- jaspSyntax::loadQmlAndParseOptions("jaspSyntaxTestModule", "MinimalAnalysis", minimalQml(),
                                               as.character(json), "", FALSE)
  jsonlite::fromJSON(as.character(result), simplifyVector = FALSE)
}

test_that("an option not given gets its default, not the value of a previous request", {
  jaspSyntax::cleanUp()
  jaspSyntax::setParameter("verbose", "none")
  on.exit(jaspSyntax::cleanUp(), add = TRUE)

  first <- parseMinimal(list(flag = FALSE, threshold = 3, choice = "one"))
  expect_false(first$flag)
  expect_equal(first$threshold, 3)
  expect_equal(first$choice, "one")

  second <- parseMinimal(list(threshold = 2))
  expect_equal(second$threshold, 2)
  expect_true(second$flag)              # the default of the form
  expect_equal(second$choice, "two")    # the default of the form

  third <- parseMinimal(list())
  expect_equal(third$threshold, 1.5)
  expect_true(third$flag)
  expect_equal(third$choice, "two")
})
