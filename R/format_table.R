#' Stamp row-style metadata on a table for `write_table()`.
#'
#' Generic helper that attaches a `row_style` attribute to a data.frame
#' or matrix so it can be rendered as a styled Word table by
#' [write_table()] / [styled_table()]. Each argument takes integer row
#' indices for the rows that should carry the corresponding token; the
#' helper assembles them into the per-row `;`-joined character vector
#' that the renderer consumes.
#'
#' Tokens (the renderer's vocabulary): `"bold"` (bold text), `"bgcol"`
#' (grey background - typically a banner row), `"span"` (first cell
#' spans all columns - typically a header / banner row), `"indent"`
#' (visual indent - typically a stat row sitting under a header).
#' A row may carry any combination, e.g. a banner row appears in
#' `bold`, `bgcol`, and `span`. Token order in the assembled string is
#' fixed: `bold;bgcol;span;indent;col`.
#'
#' If `x` already carries a `row_style` (e.g. the output of [cttab_format()]
#' or an earlier `format_table()` call), the new styles are layered on top
#' of it by default: existing tokens are kept, a token already on a row is
#' not duplicated, and a new `bgcol` / `col` replaces that row's previous
#' fill / text colour. Set `append = FALSE` to discard the existing styling
#' and start from scratch.
#'
#' @param x A data.frame or matrix.
#' @param bold,bgcol,span,indent Integer vectors of row indices (1-based)
#'   that should carry the corresponding style. `NULL` (default) means
#'   no rows of that style. Indices outside `[1, nrow(x)]` or `NA` are
#'   rejected with an error.
#' @param bgcol_color A color for the background of rows in `bgcol`. Accepts
#'   any R color name (e.g. `"red"`) or a 6-digit hex string (e.g. `"FF0000"`).
#'   `NULL` (default) uses the document default grey (`d3d3d3`).
#' @param col Integer vector of row indices whose text should be coloured.
#' @param col_color A color for the text of rows in `col`. Same format as
#'   `bgcol_color`. Required when `col` is non-`NULL`.
#' @param append Logical. `TRUE` (default) merges the new styles into any
#'   existing `row_style` on `x`; `FALSE` replaces it. Appending requires
#'   the existing `row_style` to have one entry per row of `x`.
#'
#' @return `x`, unchanged in shape, with `attr(x, "row_style")` set to
#'   a character vector of length `nrow(x)`.
#' @seealso [styled_table()], [write_table()], [cttab_format()].
#' @export
#' @examples
#' df <- data.frame(label = c("Group A", "n", "mean"), value = c("", "10", "3.4"))
#' df <- format_table(df, bold = 1, bgcol = 1, span = 1, indent = 2:3)
#' attr(df, "row_style")
#' # [1] "bold;bgcol;span" "indent"          "indent"
#'
#' # Custom background and text colors
#' df2 <- format_table(df, bgcol = 1, bgcol_color = "steelblue", col = 2:3, col_color = "red")
#' attr(df2, "row_style")
#' # [1] "bold;bgcol:4682B4;span" "indent;col:FF0000"      "indent;col:FF0000"
#'
#' # Discard the existing styling instead of adding to it
#' df3 <- format_table(df2, bold = 2, append = FALSE)
#' attr(df3, "row_style")
#' # [1] ""     "bold" ""
format_table <- function(x,
                         bold        = NULL,
                         bgcol       = NULL,
                         bgcol_color = NULL,
                         span        = NULL,
                         indent      = NULL,
                         col         = NULL,
                         col_color   = NULL,
                         append      = TRUE) {
  if (!is.data.frame(x) && !is.matrix(x)) {
    stop("`x` must be a data.frame or matrix.")
  }
  if (!isTRUE(append) && !isFALSE(append)) {
    stop("`append` must be TRUE or FALSE.")
  }
  n <- nrow(x)

  validate <- function(idx, name) {
    if (is.null(idx)) return(integer(0))
    if (!is.numeric(idx)) {
      stop("`", name, "` must be a numeric vector of row indices.")
    }
    idx <- as.integer(idx)
    if (anyNA(idx)) {
      stop("`", name, "` contains NA.")
    }
    if (length(idx) > 0L && (min(idx) < 1L || max(idx) > n)) {
      stop("`", name, "` contains indices outside [1, ", n, "].")
    }
    unique(idx)
  }

  to_hex <- function(color, name) {
    if (is.null(color)) return(NULL)
    if (length(color) != 1L || !is.character(color)) {
      stop("`", name, "` must be a single character string.")
    }
    if (grepl("^#?[0-9A-Fa-f]{6}$", color)) {
      return(toupper(sub("^#", "", color)))
    }
    rgb_vals <- tryCatch(
      grDevices::col2rgb(color)[, 1],
      error = function(e) stop("`", name, "` is not a valid color: ", color)
    )
    toupper(sprintf("%02X%02X%02X", rgb_vals[1], rgb_vals[2], rgb_vals[3]))
  }

  bold_i   <- validate(bold,   "bold")
  bgcol_i  <- validate(bgcol,  "bgcol")
  span_i   <- validate(span,   "span")
  indent_i <- validate(indent, "indent")
  col_i    <- validate(col,    "col")

  bgcol_hex <- to_hex(bgcol_color, "bgcol_color")
  col_hex   <- to_hex(col_color,   "col_color")

  if (length(col_i) > 0L && is.null(col_hex)) {
    warning("`col` rows specified but `col_color` is NULL; text color not applied.")
    col_i <- integer(0)
  }

  bgcol_token <- if (!is.null(bgcol_hex)) paste0("bgcol:", bgcol_hex) else "bgcol"
  col_token   <- if (!is.null(col_hex))   paste0("col:",   col_hex)   else NULL

  # Per-row token vectors, seeded from the existing row_style when appending.
  toks <- rep(list(character(0)), n)
  old  <- attr(x, "row_style", exact = TRUE)
  if (append && !is.null(old)) {
    if (length(old) != n) {
      stop("`x` has ", n, " rows but its existing `row_style` has length ",
           length(old), " (was `x` subset after styling?). ",
           "Use `append = FALSE` to restyle from scratch.")
    }
    old <- as.character(unname(old))
    old[is.na(old)] <- ""
    toks <- lapply(strsplit(old, ";", fixed = TRUE), trimws)
  }

  # A token's kind is the part before any ":" payload (bgcol:FF0000 -> bgcol).
  # Setting a token drops any token of the same kind already on the row, so
  # re-applying is idempotent and a new colour replaces the old one (the XSLT
  # reads only the first bgcol / col token on a row).
  token_kind <- function(t) sub(":.*$", "", t)
  set_token <- function(toks, idx, token) {
    if (is.null(token)) return(toks)
    kind <- token_kind(token)
    for (i in idx) {
      toks[[i]] <- c(toks[[i]][token_kind(toks[[i]]) != kind], token)
    }
    toks
  }
  toks <- set_token(toks, bold_i,   "bold")
  toks <- set_token(toks, bgcol_i,  bgcol_token)
  toks <- set_token(toks, span_i,   "span")
  toks <- set_token(toks, indent_i, "indent")
  toks <- set_token(toks, col_i,    col_token)

  # Canonical order; unrecognised tokens are kept, after the known ones.
  canon <- c("bold", "bgcol", "span", "indent", "col")
  rs <- vapply(toks, function(t) {
    t <- t[nzchar(t)]
    paste(t[order(match(token_kind(t), canon), na.last = TRUE)], collapse = ";")
  }, character(1))

  attr(x, "row_style") <- rs
  if (!inherits(x, "cttab")) {
    class(x) <- c("cttab", class(x))
  }
  x
}
