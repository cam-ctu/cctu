test_that("format_table assembles row_style tokens in the documented order", {
  df <- data.frame(label = c("Group A", "n", "mean"),
                   value = c("", "10", "3.4"),
                   stringsAsFactors = FALSE)

  out <- format_table(df, bold = 1, bgcol = 1, span = 1, indent = 2:3)

  expect_identical(
    attr(out, "row_style"),
    c("bold;bgcol;span", "indent", "indent")
  )
  # The data shape is preserved; class is widened to include "cttab" so
  # print() dispatches to print.cttab.
  expect_s3_class(out, "cttab")
  expect_equal(
    as.data.frame(unclass(out))[, c("label", "value")],
    df,
    ignore_attr = TRUE
  )
})

test_that("format_table accepts named and hex colours for bgcol/col", {
  df <- data.frame(label = c("a", "b"), value = c("1", "2"),
                   stringsAsFactors = FALSE)

  # Named colour via grDevices::col2rgb.
  out1 <- format_table(df, bgcol = 1, bgcol_color = "steelblue")
  expect_match(attr(out1, "row_style")[1], "bgcol:4682B4", fixed = TRUE)

  # Hex with leading "#" gets normalised to upper-case, no "#".
  out2 <- format_table(df, bgcol = 1, bgcol_color = "#ff0000")
  expect_match(attr(out2, "row_style")[1], "bgcol:FF0000", fixed = TRUE)

  # Bare 6-char hex also accepted.
  out3 <- format_table(df, bgcol = 1, bgcol_color = "00ff00")
  expect_match(attr(out3, "row_style")[1], "bgcol:00FF00", fixed = TRUE)

  # col_color follows the same rules.
  out4 <- format_table(df, col = 1:2, col_color = "red")
  expect_match(attr(out4, "row_style")[1], "col:FF0000", fixed = TRUE)
  expect_match(attr(out4, "row_style")[2], "col:FF0000", fixed = TRUE)
})

test_that("format_table warns and drops `col` when col_color is NULL", {
  df <- data.frame(label = c("a", "b"), value = c("1", "2"),
                   stringsAsFactors = FALSE)
  expect_warning(
    out <- format_table(df, col = 1:2),
    "col_color"
  )
  # No `col` token leaks into the output.
  expect_false(any(grepl("col:", attr(out, "row_style"))))
})

test_that("format_table validates row indices", {
  df <- data.frame(label = c("a", "b"), value = c("1", "2"),
                   stringsAsFactors = FALSE)

  expect_error(format_table(df, bold = 0L),    "outside")
  expect_error(format_table(df, bold = 3L),    "outside")
  expect_error(format_table(df, bold = NA_integer_), "NA")
  expect_error(format_table(df, bold = "a"),   "numeric")
})

test_that("format_table rejects non-scalar / non-character colours", {
  df <- data.frame(label = "a", value = "1", stringsAsFactors = FALSE)
  expect_error(
    format_table(df, bgcol = 1, bgcol_color = c("red", "blue")),
    "single character string"
  )
  expect_error(
    format_table(df, bgcol = 1, bgcol_color = "not-a-real-colour"),
    "not a valid color"
  )
})

test_that("format_table produces empty row_style strings for un-touched rows", {
  df <- data.frame(label = c("a", "b", "c"), value = c("1", "2", "3"),
                   stringsAsFactors = FALSE)
  out <- format_table(df, bold = 2)
  expect_identical(attr(out, "row_style"), c("", "bold", ""))
})

test_that("format_table works on matrix input", {
  m <- matrix(c("1", "2", "3", "4"), nrow = 2,
              dimnames = list(c("a", "b"), c("x", "y")))
  out <- format_table(m, bold = 1, bgcol = 1)
  expect_identical(attr(out, "row_style"), c("bold;bgcol", ""))
  expect_true(is.matrix(out))
})

test_that("format_table layers new styles on top of an existing row_style", {
  df <- data.frame(label = c("Group A", "n", "mean"),
                   value = c("", "10", "3.4"),
                   stringsAsFactors = FALSE)
  out <- format_table(df, bold = 1, span = 1, indent = 2:3)
  out <- format_table(out, bgcol = 1, col = 3, col_color = "red")

  # Old tokens survive, new ones slot in at their canonical position.
  expect_identical(
    attr(out, "row_style"),
    c("bold;bgcol;span", "indent", "indent;col:FF0000")
  )
})

test_that("format_table does not duplicate a token already on the row", {
  df <- data.frame(label = c("a", "b"), value = c("1", "2"),
                   stringsAsFactors = FALSE)
  out <- format_table(df, bold = 1:2)
  out <- format_table(out, bold = 1, indent = 1)
  expect_identical(attr(out, "row_style"), c("bold;indent", "bold"))
})

test_that("format_table replaces, not stacks, an existing colour token", {
  df <- data.frame(label = c("a", "b"), value = c("1", "2"),
                   stringsAsFactors = FALSE)
  # Default grey fill, then recolour: the XSLT reads the *first* bgcol token,
  # so a stacked "bgcol;bgcol:FF0000" would silently keep the grey.
  out <- format_table(df, bgcol = 1:2)
  out <- format_table(out, bgcol = 1, bgcol_color = "red")
  expect_identical(attr(out, "row_style"), c("bgcol:FF0000", "bgcol"))

  out <- format_table(out, col = 1, col_color = "blue")
  out <- format_table(out, col = 1, col_color = "#00FF00")
  expect_identical(attr(out, "row_style")[1], "bgcol:FF0000;col:00FF00")
})

test_that("format_table(append = FALSE) restyles from scratch", {
  df <- data.frame(label = c("a", "b"), value = c("1", "2"),
                   stringsAsFactors = FALSE)
  out <- format_table(df, bold = 1, bgcol = 1, span = 1)
  out <- format_table(out, indent = 2, append = FALSE)
  expect_identical(attr(out, "row_style"), c("", "indent"))
})

test_that("format_table keeps unrecognised tokens and tolerates NA styles", {
  df <- data.frame(label = c("a", "b", "c"), value = c("1", "2", "3"),
                   stringsAsFactors = FALSE)
  attr(df, "row_style") <- c("custom;bold", NA, "")
  out <- format_table(df, indent = 1:3)
  # Known tokens in canonical order first, unknown tokens kept after them.
  expect_identical(attr(out, "row_style"),
                   c("bold;indent;custom", "indent", "indent"))
})

test_that("format_table errors when the existing row_style does not fit x", {
  df <- data.frame(label = c("a", "b"), value = c("1", "2"),
                   stringsAsFactors = FALSE)
  attr(df, "row_style") <- c("bold", "", "indent")
  expect_error(format_table(df, bold = 1), "append = FALSE")
  # Opting out of the merge sidesteps the stale attribute.
  expect_identical(attr(format_table(df, bold = 1, append = FALSE),
                        "row_style"),
                   c("bold", ""))
})

test_that("format_table highlights a row of a formatted cttab without losing its layout", {
  df <- data.frame(arm = rep(c("A", "B"), each = 5),
                   age = c(30, 41, 52, 63, 74, 35, 46, 57, 68, 79))
  X   <- cttab(age ~ arm, data = df)
  fmt <- cttab_format(X)
  before <- attr(fmt, "row_style")

  hl <- length(before)
  out <- format_table(fmt, bgcol = hl, bgcol_color = "yellow")
  after <- attr(out, "row_style")

  expect_identical(after[-hl], before[-hl])
  tok <- strsplit(after[hl], ";", fixed = TRUE)[[1]]
  old_tok <- strsplit(before[hl], ";", fixed = TRUE)[[1]]
  expect_true("bgcol:FFFF00" %in% tok)
  expect_true(all(old_tok[!startsWith(old_tok, "bgcol")] %in% tok))
})
