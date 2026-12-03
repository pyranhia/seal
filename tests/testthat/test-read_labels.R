# =============================================================================
# read_labels(): reading a VIAME labels.txt
# =============================================================================
# A VIAME labels.txt lists one category per line. Several names on a line are
# synonyms, separated by spaces; a name that contains a space is written
# between quotes (single or double). The first name of a line is the "output
# label". A # starts a comment, except between quotes.
#
# read_labels() returns one row per name, with three columns:
#   name  = the name as written in the file
#   label = the output label of its line (the first name of the line)
#   line  = the line number in the file
#
# We use "raw" strings r"(...)": what is between r"( and )" is taken as is,
# so quotes need no escaping.
# The number on the right of each line is its line number in the file.
e1 <- read_labels(write_tmp(
  ext = "txt",
  c(
    r"("sport glove" "athletic glove")", # 1 two names with spaces, quoted
    r"(glove)", # 2 a simple category
    r"(# comment only)", # 3 skipped
    r"()", # 4 skipped (blank line)
    r"(poisson 'raie pastenague' # end)", # 5 single quotes; comment at end of line
    r"(sport ball)", # 6 NO quotes: two names (sport and ball), not one
    r"("a\"b")", # 7 quote inside a name, escaped with \ (a"b)
    r"("x # y")" # 8 # between quotes: not a comment
  )
))

test_that("names are read in file order", {
  expect_equal(
    e1$name,
    c(
      "sport glove",
      "athletic glove",
      "glove",
      "poisson",
      "raie pastenague",
      "sport",
      "ball",
      "a\"b",
      "x # y"
    )
  )
})

test_that("the output label is the first name of the line", {
  expect_equal(
    e1$label,
    c(
      "sport glove",
      "sport glove",
      "glove",
      "poisson",
      "poisson",
      "sport",
      "sport",
      "a\"b",
      "x # y"
    )
  )
})

test_that("original line numbers are kept (comment and blank line skipped)", {
  expect_equal(e1$line, c(1, 1, 2, 5, 5, 6, 6, 7, 8))
})

test_that("a file with no name gives an empty table, names still as text", {
  e0 <- read_labels(write_tmp(c("# comment only", ""), ext = "txt"))
  expect_equal(nrow(e0), 0)
  expect_type(e0$name, "character")
})

test_that("an unclosed quote is an error", {
  expect_error(
    read_labels(write_tmp(r"(poisson "raie)", ext = "txt")),
    "line 1"
  )
})
