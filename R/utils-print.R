################################################################################
# Shared console layout for print() / summary() of all voting methods.
#
# Every result is printed as one frame:
#
#   =================
#    Title
#   =================
#    Settings (name: value pairs, wrapped)
#   -----------------
#    [caption + -----]    one or more table sections
#    header
#   -----------------
#    rows
#   -----------------
#    footer rows (TOTAL, ...)
#    notes
#
#   Winner(s): ...
#
# Column widths follow the cell contents

.print_wrap_width <- 80L
################################################################################


################################################################################
# Display width of strings

.str_width <- function(x) {
  nchar(as.character(x), type = "width")
}
################################################################################


################################################################################
# Pad strings to a display width ("l" = left aligned, "r" = right aligned)

.str_pad <- function(x, width, align = "l") {
  x <- as.character(x)
  x[is.na(x)] <- "NA"
  pad <- strrep(" ", pmax(0L, width - .str_width(x)))
  if (identical(align, "r")) paste0(pad, x) else paste0(x, pad)
}
################################################################################


################################################################################
# Small cell formatters shared by the methods

.fmt_pct <- function(p, digits = 1) {
  if (!length(p)) return(character(0))
  out <- paste0(format(round(p, digits), nsmall = digits, trim = TRUE), "%")
  out[is.na(p)] <- "NA"
  out
}

.fmt_int <- function(v) {
  out <- as.character(as.integer(v))
  out[is.na(v)] <- "NA"
  out
}

.winner_mark <- function(flag, mark = "  X") {
  ifelse(flag, mark, "")
}

# Number of table rows to print: the candidate count when every column has one
# value per candidate, otherwise 0
.complete_rows <- function(candidate, ...) {
  n <- length(candidate)
  if (all(lengths(list(...)) == n)) n else 0L
}
################################################################################


################################################################################
# Column widths of a table

.table_widths <- function(header, ...) {
  widths <- .str_width(header)
  for (m in list(...)) {
    if (is.null(m) || !length(m)) next
    m <- matrix(as.character(m), ncol = length(header))
    widths <- pmax(widths, apply(matrix(.str_width(m), ncol = length(header)),
                                 2L, max))
  }
  as.integer(widths)
}
################################################################################


################################################################################
# Build a table section

# header : character vector of column titles
# body   : character matrix, one row per candidate (may have 0 rows)
# align  : "l" / "r" per column
# footer : optional character matrix of summary rows (e.g. TOTAL)
# widths : optional column widths (to align several tables)
# caption: optional caption printed above the table
# empty  : text printed instead of the table when `body` has no rows
#          (NULL keeps the empty table with its header)

table_section <- function(header, body, align, footer = NULL, widths = NULL,
                          caption = NULL, empty = NULL) {
  n_col <- length(header)
  body  <- matrix(as.character(body), ncol = n_col)
  if (!is.null(footer)) footer <- matrix(as.character(footer), ncol = n_col)
  if (is.null(widths)) widths <- .table_widths(header, body, footer)

  fmt_rows <- function(m) {
    if (is.null(m) || !nrow(m)) return(character(0))
    cells <- vapply(seq_len(n_col), function(j) {
      .str_pad(m[, j], widths[j], align[j])
    }, character(nrow(m)))
    cells <- matrix(cells, ncol = n_col)
    sub("\\s+$", "", paste0(" ", apply(cells, 1L, paste, collapse = "  ")))
  }

  header_line <- fmt_rows(matrix(header, nrow = 1L))
  # Right-aligned headers keep their padding inside the line
  width <- 1L + sum(widths) + 2L * (n_col - 1L)

  list(
    caption = caption,
    header  = header_line,
    body    = fmt_rows(body),
    footer  = fmt_rows(footer),
    empty   = if (!nrow(body)) empty else NULL,
    width   = width
  )
}
################################################################################


################################################################################
# Wrap "name: value" settings into lines of at most `width` characters

.wrap_settings <- function(settings, width) {
  if (!length(settings)) return(character(0))
  items <- paste0(names(settings), ": ",
                  vapply(settings, function(v) paste(v, collapse = ", "),
                         character(1L)))
  sep   <- "  \u2502  "
  lines <- character(0)
  cur   <- ""
  for (it in items) {
    cand <- if (nzchar(cur)) paste0(cur, sep, it) else it
    if (nzchar(cur) && 1L + .str_width(cand) > width) {
      lines <- c(lines, cur)
      cur   <- it
    } else {
      cur <- cand
    }
  }
  paste0(" ", c(lines, cur))
}
################################################################################


################################################################################
# Render a full result frame

# title   : frame title
# settings: named list of settings shown under the title
# sections: list of table_section() objects
# notes   : character vector printed after the tables (e.g. averages)
# closing : character vector printed at the end (e.g. "Winner(s): A")

print_result_frame <- function(title, settings, sections, notes = character(0),
                               closing = character(0)) {
  #-----------------------------------------------------------------------------
  # Widths: tables and title decide; settings are wrapped to fit
  content_width <- max(c(.str_width(title) + 1L,
                         vapply(sections, `[[`, integer(1L), "width")))
  wrap_width <- max(content_width,
                    min(.print_wrap_width, getOption("width", 80L)))
  settings_lines <- .wrap_settings(settings, wrap_width)
  frame_width <- max(c(content_width, .str_width(settings_lines)))

  header_line    <- strrep("\u2550", frame_width)
  separator_line <- strrep("\u2500", frame_width)
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Header
  out <- c("", header_line, paste0(" ", title), header_line)
  if (length(settings_lines)) out <- c(out, settings_lines, separator_line)
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Table sections
  open_footer <- FALSE
  for (s in sections) {
    if (open_footer) out <- c(out, separator_line)
    if (!is.null(s$caption)) out <- c(out, paste0(" ", s$caption), separator_line)
    if (!is.null(s$empty)) {
      out <- c(out, paste0(" ", s$empty))
      open_footer <- TRUE
      next
    }
    out <- c(out, s$header, separator_line, s$body, separator_line, s$footer)
    open_footer <- length(s$footer) > 0L
  }
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Notes and closing lines
  out <- c(out, notes)
  if (length(closing)) out <- c(out, "", closing)
  cat(out, "", "", sep = "\n")
  #-----------------------------------------------------------------------------
  invisible(NULL)
}
################################################################################


################################################################################
# Single-metric result table (fptp, borda, approval, d21)

print_results_table <- function(candidate, value, percentage, rank, winners,
                                title, settings, value_label,
                                digits = 1, notes = character(0)) {
  cand_chr <- as.character(candidate)
  idx      <- seq_len(.complete_rows(cand_chr, value, percentage, rank))

  body <- cbind(
    as.character(idx),
    cand_chr[idx],
    .fmt_int(value[idx]),
    .fmt_pct(percentage[idx], digits),
    .fmt_int(rank[idx]),
    .winner_mark(cand_chr[idx] %in% winners)
  )
  footer <- c("", "TOTAL", .fmt_int(sum(value)),
              .fmt_pct(sum(percentage), digits), "", "")

  section <- table_section(
    header = c("#", "Candidate", value_label, "%", "Rank", "Winner"),
    body   = body,
    align  = c("r", "l", "r", "r", "r", "l"),
    footer = matrix(footer, nrow = 1L)
  )

  print_result_frame(
    title    = title,
    settings = settings,
    sections = list(section),
    notes    = notes,
    closing  = paste0("Winner(s): ", paste(winners, collapse = ", "))
  )
}
################################################################################
