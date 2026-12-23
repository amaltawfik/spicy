# Helpers shared by every Excel (xlsx) export.
#
# openxlsx2 writes no `<cols>` element unless it is asked to, so a
# sheet opens with every column at Excel's default 8.43-character
# width. The row labels a spicy table carries ("  Lower secondary
# (ref.)", "WHO-5 wellbeing index (0-100)", "R2 (Nagelkerke)") are two
# to four times that, and because the next column is populated the
# label is clipped on open instead of overflowing. Excel's "AutoFit"
# is a viewer-side action that a written file cannot trigger, so the
# widths have to be computed here.

# Width, in Excel character units, for each column of an exported
# sheet. `cells` is a list of character vectors, one per column,
# holding the text actually written in that column (headers plus the
# DISPLAY strings of the body).
#
# Title and note lines are deliberately NOT measured: they are
# full-width paragraphs written in column A, and sizing the stub
# column to a note would push the table off the screen.
.spicy_xl_widths <- function(cells, min_width = 8.43, max_width = 60) {
  vapply(
    cells,
    function(x) {
      x <- x[!is.na(x)]
      w <- if (length(x) == 0L) 0 else max(nchar(x, type = "width"))
      # +2 for the cell padding Excel adds on both sides.
      min(max(w + 2, min_width), max_width)
    },
    numeric(1)
  )
}

# Set the computed widths on `sheet`. A merged cell does not overflow:
# a label of `spans` (each a list of `cols` and `text`) wider than its
# columns widens them together, by equal parts, just enough to hold it,
# as the console does (`ascii_spanner_widths()`). Returns the workbook,
# so it chains like the other openxlsx2 verbs.
.spicy_xl_set_widths <- function(wb, sheet, cells, spans = list(), ...) {
  widths <- .spicy_xl_widths(cells, ...)
  for (sp in spans) {
    short <- .spicy_xl_widths(list(sp$text), ...) - sum(widths[sp$cols])
    if (short > 0) {
      widths[sp$cols] <- widths[sp$cols] + short / length(sp$cols)
    }
  }
  openxlsx2::wb_set_col_widths(
    wb,
    sheet = sheet,
    cols = seq_along(widths),
    widths = widths
  )
}

# Write a table note below the body, one worksheet row per line --
# the placement every Excel export uses. `note` may be NULL / ""
# (nothing is written), and may hold several lines separated by "\n".
# The prefix that opens the first line is set in italics (APA Manual 7
# Section 7.14), as in Word: that cell is written as rich text, an
# italic run and a regular one; it reads back as the same plain text.
# Returns the workbook.
.spicy_xl_add_note <- function(
  wb,
  note,
  start_row,
  sheet = openxlsx2::current_sheet()
) {
  if (is.null(note) || !any(nzchar(note))) {
    return(wb)
  }
  # A spreadsheet has no markup: a raw note is written as typed.
  lines <- unlist(
    strsplit(.note_plain(note), "\n", fixed = TRUE),
    use.names = FALSE
  )
  wb <- .spicy_xl_add_data(
    wb,
    sheet = sheet,
    x = lines,
    start_row = start_row
  )
  split <- .note_prefix_split(lines[[1L]])
  if (is.null(split)) {
    return(wb)
  }
  rich <- openxlsx2::fmt_txt(split$marker, italic = TRUE)
  if (nzchar(split$rest)) {
    rich <- rich + openxlsx2::fmt_txt(split$rest)
  }
  openxlsx2::wb_add_data(wb, sheet = sheet, x = rich, start_row = start_row)
}

# Write `x` with an empty cell for every NA and every empty string. An NA
# is left unwritten (`na = NULL`, `.xl_na_null()`); an "" (the blank of a display
# grid: the gap of a spanner, a variable name on a continuation row, a
# p-value shown once per block) is turned into NA first. The default of
# openxlsx2 writes "#N/A" for an NA, and `na.strings = ""` an empty text
# cell, which Excel counts (COUNTA, filters) and refuses in arithmetic
# (#VALUE!). An unwritten cell reads back as NA, like the empty text did.
.spicy_xl_add_data <- function(wb, x, ...) {
  blank_to_na <- function(v) {
    if (is.character(v)) {
      v[!is.na(v) & !nzchar(v)] <- NA
    }
    v
  }
  if (is.data.frame(x)) {
    x[] <- lapply(x, blank_to_na)
  } else {
    x <- blank_to_na(x)
  }
  # In place: `wb_add_data()` copies the whole workbook at every call.
  do.call(wb$add_data, c(list(x = x), .xl_na_null(), list(...)))
}

# Tell Excel not to flag the cells of `dims` as numbers stored as text
# (the green triangle): a cell written as text on purpose, an SE between
# parentheses, a number in scientific notation, a model named "(1)", a
# level "2020" in a header or a label, would otherwise offer a conversion
# that changes it ("(29.19)" reads as -29.19). The cells stay text. NULL
# `dims` takes every cell written on `sheet`, the table with its title
# and note: each writer calls this once per sheet it writes, before it
# saves, and the other sheets of the workbook are left as they are.
# `wb_add_ignore_error()` is exported from openxlsx2 1.5; an older
# version writes the workbook as before.
.xl_ignore_text_numbers <- function(wb, sheet, dims = NULL) {
  if (!"wb_add_ignore_error" %in% getNamespaceExports("openxlsx2")) {
    return(wb) # nocov
  }
  if (is.null(dims)) {
    used <- openxlsx2::wb_to_df(
      wb,
      sheet = sheet,
      col_names = FALSE,
      skip_empty_rows = FALSE,
      skip_empty_cols = FALSE
    )
    if (nrow(used) == 0L || ncol(used) == 0L) {
      return(wb) # nocov
    }
    rows <- as.integer(rownames(used))
    dims <- paste0(
      names(used)[[1L]],
      min(rows),
      ":",
      names(used)[[ncol(used)]],
      max(rows)
    )
  }
  openxlsx2::wb_add_ignore_error(
    wb,
    sheet = sheet,
    dims = dims,
    number_stored_as_text = TRUE
  )
}

# openxlsx2 1.23 renamed `na.strings` to `na`; the old name now holds only
# by a compatibility line of openxlsx2, and were it dropped, an NA would be
# written as "#N/A" without any error. `.xl_na_null()` gives the argument
# that leaves an NA unwritten, under the name the installed version knows,
# as a list for `do.call()`.
.OPENXLSX2_NA_ARG_VERSION <- "1.23"

.xl_na_null <- function() {
  arg <- if (spicy_pkg_version("openxlsx2") >= .OPENXLSX2_NA_ARG_VERSION) {
    "na"
  } else {
    "na.strings"
  }
  stats::setNames(list(NULL), arg)
}

# Column-wise text of a data.frame plus its header row(s), in the
# shape `.spicy_xl_set_widths()` expects. `headers` is a list of
# character vectors, one per header row.
.spicy_xl_cells <- function(df, headers = list()) {
  lapply(seq_along(df), function(j) {
    c(
      vapply(headers, function(h) as.character(h[[j]]), character(1)),
      as.character(df[[j]])
    )
  })
}

# ---- The workbook a table is written into ----------------------------------

# The workbook an Excel route writes into, and the name of the sheet its
# table goes on, as `list(wb, sheet)`. One helper for every table function
# that writes Excel, as `.spicy_word_doc()` is for Word.
#
# Without `excel_append`, or with it and no file at `excel_path` yet: a
# new workbook holding one sheet, as before the argument existed (a file
# that is not there is created, silently, as `word_append` does). With
# `excel_append = TRUE` and a file there: that workbook, read back, with
# one sheet added after the others; the sheets already there are written
# back as openxlsx2 reads them. A name already taken gets " (2)",
# " (3)", ... (`.excel_free_sheet()`): silently for the default name of
# the table (`.excel_default_sheet()`), which is what appending the same
# table twice gives, and under a `spicy_renamed_sheet` warning that names
# the sheet written for a name the user typed.
#
# Two checks come first, whether the table is appended or not: the sheet
# name (`.check_excel_sheet()`) and a file that cannot be written
# (`.check_file_writable()`), so that neither reaches openxlsx2, which
# rewrites a sheet name under a warning and fails a locked file with
# "Failed to save workbook".
.spicy_excel_workbook <- function(
  excel_path,
  excel_sheet,
  excel_append = FALSE,
  call = rlang::caller_env()
) {
  default <- isTRUE(attr(excel_sheet, "spicy_default_sheet", exact = TRUE))
  excel_sheet <- as.vector(excel_sheet)
  .check_excel_sheet(excel_sheet, call = call)
  .check_file_writable(excel_path, call = call)
  if (isTRUE(excel_append) && file.exists(excel_path)) {
    wb <- tryCatch(
      openxlsx2::wb_load(excel_path),
      error = function(e) {
        spicy_abort(
          c(
            paste0(
              "`excel_append = TRUE` cannot add a sheet to ",
              .quote_val(excel_path),
              ": the file could not be read as an Excel workbook."
            ),
            "x" = conditionMessage(e),
            "i" = "Name another file, or use `excel_append = FALSE` to replace it."
          ),
          class = "spicy_invalid_input",
          call = call
        )
      }
    )
    free <- .excel_free_sheet(excel_sheet, openxlsx2::wb_get_sheet_names(wb))
    if (!default && !identical(free, excel_sheet)) {
      spicy_warn(
        c(
          paste0(
            "The workbook already has a sheet named ",
            .quote_val(excel_sheet),
            " (Excel compares names without case): the table is written on ",
            "sheet ",
            .quote_val(free),
            "."
          ),
          "i" = "Pass another `excel_sheet` to choose the name."
        ),
        class = "spicy_renamed_sheet",
        sheet = free
      )
    }
    excel_sheet <- free
  } else {
    wb <- openxlsx2::wb_workbook()
  }
  wb <- openxlsx2::wb_add_worksheet(wb, sheet = excel_sheet)
  list(wb = wb, sheet = excel_sheet)
}

# The default sheet name of a table, from the registry key `key`, marked
# as such so that `.spicy_excel_workbook()` renames it silently when the
# workbook already has it: a name the user typed is renamed under a
# warning.
.excel_default_sheet <- function(key) {
  structure(spicy_str(key), spicy_default_sheet = TRUE)
}

# The UTF-16 units of each character of a sheet name. Excel counts these
# against its limit of 31: an emoji takes two, and Excel does not open a
# workbook with a sheet name of 32 units.
.excel_char_units <- function(name) {
  1L + (utf8ToInt(enc2utf8(name)) > 0xFFFFL)
}

# A sheet name Excel accepts: 1 to 31 characters, not all blank, none of
# `[ ] : * ? / \`, no control character, no apostrophe at either end, not "History" (Excel
# keeps that name for the change history of a shared workbook). A tab or
# a line break is written by openxlsx2 as a space, so "tab\there" would
# land on a sheet "tab here" that `.excel_free_sheet()` does not see as
# taken: two sheets of one name, a workbook Excel repairs. openxlsx2 1.31
# writes any
# other name after changing it, under a warning that names neither the
# argument nor the name ("Fixing: shortening sheet name to 31
# characters.", "Fixing: removing illegal characters found in sheet
# name."); the sheet would not carry the name typed, so it is refused
# here, before anything is written.
.check_excel_sheet <- function(excel_sheet, call = rlang::caller_env()) {
  if (
    !is.character(excel_sheet) ||
      length(excel_sheet) != 1L ||
      is.na(excel_sheet)
  ) {
    spicy_abort(
      "`excel_sheet` must be a single string.",
      class = c("spicy_invalid_sheet_name", "spicy_invalid_input"),
      call = call
    )
  }
  n <- nchar(excel_sheet)
  units <- sum(.excel_char_units(excel_sheet))
  problem <- if (n == 0L) {
    "it is empty"
  } else if (!grepl("[^[:space:]\u00A0]", excel_sheet)) {
    "it is blank"
  } else if (n > 31L) {
    sprintf("it has %d characters", n)
  } else if (units > 31L) {
    sprintf(
      "it has %d characters as Excel counts them, an emoji for two",
      units
    )
  } else if (grepl("[\\[\\]:*?/\\\\]", excel_sheet, perl = TRUE)) {
    "it holds one of the characters `[ ] : * ? / \\`"
  } else if (grepl("[[:cntrl:]]", excel_sheet)) {
    "it holds a control character, such as a tab or a line break"
  } else if (grepl("^'|'$", excel_sheet)) {
    "it starts or ends with an apostrophe"
  } else if (identical(tolower(excel_sheet), "history")) {
    "Excel keeps the name \"History\""
  }
  if (!is.null(problem)) {
    spicy_abort(
      c(
        paste0(
          "`excel_sheet` is not a sheet name Excel accepts: ",
          problem,
          "."
        ),
        "x" = paste0("Got ", .quote_val(excel_sheet), "."),
        "i" = paste(
          "A sheet name has 1 to 31 characters, not all blank, none of `[ ] : * ? / \\`",
          "and no control character, does not start or end with an",
          "apostrophe and is not \"History\"."
        )
      ),
      class = c("spicy_invalid_sheet_name", "spicy_invalid_input"),
      call = call
    )
  }
  invisible(excel_sheet)
}

# A file already at `path` that cannot be opened for writing: open in
# Excel, which locks it on Windows, or read-only. Opening it with "r+b"
# writes nothing and fails in both cases; `file.access(path, 2)` reports a
# file Excel holds as writable. Used by the Excel and Word routes and by
# `file`, before the table is built (`validate_output_resources()`,
# `.check_output_file()`) and again when it is written.
.check_file_writable <- function(path, call = rlang::caller_env()) {
  if (!file.exists(path)) {
    return(invisible(path))
  }
  con <- tryCatch(
    suppressWarnings(file(path, open = "r+b")),
    error = function(e) NULL
  )
  if (is.null(con)) {
    # Excel is named for a workbook only: a document, a web page or a
    # LaTeX file is held by another program.
    holder <- if (identical(tolower(tools::file_ext(path)), "xlsx")) {
      "Close it in Excel or the program that holds it"
    } else {
      "Close it in the program that holds it"
    }
    spicy_abort(
      c(
        paste0(
          "Cannot write to ",
          .quote_val(path),
          ": the file is open in another program, or read-only."
        ),
        "i" = paste0(
          holder,
          ", or make it writable, and run the call again."
        )
      ),
      class = "spicy_file_locked",
      call = call
    )
  }
  close(con)
  invisible(path)
}

# The name a sheet appended to a workbook takes: `name` itself when no
# sheet of `taken` has it, Excel compares names without case; otherwise
# `name` followed by " (2)", " (3)", ..., the first one free, as Excel
# names a copied sheet. The name is cut first, by its last characters,
# so that the whole stays within 31.
.excel_free_sheet <- function(name, taken) {
  taken <- tolower(taken)
  if (!tolower(name) %in% taken) {
    return(name)
  }
  units <- cumsum(.excel_char_units(name))
  k <- 2L
  repeat {
    suffix <- sprintf(" (%d)", k)
    kept <- sum(units <= 31L - nchar(suffix))
    base <- trimws(substr(name, 1L, kept), which = "right")
    candidate <- paste0(base, suffix)
    if (!tolower(candidate) %in% taken) {
      return(candidate)
    }
    k <- k + 1L
  }
}

# ---- Number cells ----------------------------------------------------------
# One rule for every Excel export. A body cell that shows one number is a
# number, under a format that shows exactly the console's text; any other
# cell is the console's text. The decimal mark is the reader's: a number
# shows the decimal separator of the reader's Excel (Excel's own setting,
# which can differ from the system's), and only a text cell keeps the
# mark the table was asked for.

# A number format as the console's text shows it: `d` decimals, the
# leading zero (dropped below 1 in the APA style), an explicit sign (the
# difference of a nested comparison) and a literal suffix (the degrees of
# freedom of a test). `.excel_numfmt()` writes its code. A `neg` format
# (set by `.xl_cell()`) adds a section for the negative values, whose
# minus then survives a rounding to zero: "-0.00".
.xl_spec <- function(d, lead_zero = TRUE, signed = FALSE, suffix = NULL) {
  d <- suppressWarnings(as.integer(d))
  if (length(d) != 1L || is.na(d) || d < 0L) {
    d <- 0L
  }
  if (length(suffix) != 1L || !nzchar(suffix)) {
    suffix <- NULL
  }
  apa <- if (!isTRUE(lead_zero) && d > 0L) "apa"
  list(decimals = d, apa = apa, signed = isTRUE(signed), suffix = suffix)
}

.xl_numfmt <- function(s) {
  f <- .excel_numfmt(s$decimals, s$apa, s$signed, s$suffix, isTRUE(s$group))
  if (isTRUE(s$neg)) paste0(f, ";-", f) else f
}

# The text Excel shows for `x` under the format `spec`. Excel reads the
# value at 15 significant digits and rounds it half away from zero, where
# R rounds the binary value (2.675 shows "2.68" in Excel, "2.67" in R); a
# value that rounds to zero loses its minus sign, except under a format
# whose sections carry the sign. Checked against Excel 16.0 (build 20527)
# on 2026-11-14, cell by cell (`test-excel_helpers.R`).
.xl_shown <- function(x, spec) {
  d <- spec$decimals
  s <- sprintf("%.14e", abs(x))
  digits <- paste0(substr(s, 1L, 1L), substr(s, 3L, 16L))
  k <- as.integer(substring(s, 18L)) + 1L + d
  n <- if (x == 0 || k < 0L) {
    "0"
  } else if (k >= 15L) {
    paste0(digits, strrep("0", k - 15L))
  } else {
    up <- as.integer(substr(digits, k + 1L, k + 1L)) >= 5L
    sprintf("%.0f", as.numeric(paste0("0", substr(digits, 1L, k))) + up)
  }
  n <- paste0(strrep("0", max(0L, d + 1L - nchar(n))), n)
  int <- substr(n, 1L, nchar(n) - d)
  if (!is.null(spec$apa) && !spec$signed && int == "0") {
    int <- ""
  }
  out <- if (d > 0L) paste0(int, ".", substring(n, nchar(n) - d + 1L)) else int
  minus <- x < 0 && (spec$signed || isTRUE(spec$neg) || grepl("[1-9]", n))
  pre <- if (minus) {
    "-"
  } else if (spec$signed && x > 0) {
    "+"
  } else {
    ""
  }
  paste0(pre, out, spec$suffix)
}

# How one body cell is written: `NULL` for a blank cell (nothing is
# written), `list(value, numfmt)` for a number, `list(text)` otherwise.
# The number is the typed `value` when Excel shows it as the console does,
# else the value the console shows (half way between two displays: 6.25
# printed "6.2"). The format is the column's (`spec`) when it shows the
# console's text, else the one the text shows. "<.001", "3.40e+07",
# "12.3 (4.5)" or a dash are text.
.xl_cell <- function(text, value = NA_real_, spec = NULL, mark = ".") {
  if (is.na(text) || !nzchar(trimws(text))) {
    return(NULL)
  }
  core <- trimws(text)
  suffix <- NULL
  if (!is.null(spec$suffix) && endsWith(core, spec$suffix)) {
    core <- substr(core, 1L, nchar(core) - nchar(spec$suffix))
    suffix <- spec$suffix
  }
  # A count grouped by `spicy_style(big_mark = )` ("1,234") is read
  # without its separators and keeps them through its number format.
  group <- .big_marks_in(core, mark) > 0L
  if (group) {
    core <- gsub(.style_big_mark(), "", core, fixed = TRUE)
  }
  core <- gsub(mark, ".", core, fixed = TRUE)
  shown <- paste0(core, suffix)
  m <- regmatches(core, regexec("^([+-]?)([0-9]*)(\\.[0-9]+)?$", core))[[1L]]
  if (length(m) == 0L || !nzchar(paste0(m[[3L]], m[[4L]]))) {
    return(list(text = text))
  }
  d <- max(0L, nchar(m[[4L]]) - 1L)
  read <- .xl_spec(d, nzchar(m[[3L]]), m[[2L]] == "+", suffix)
  read$neg <- m[[2L]] == "-" && !grepl("[1-9]", core)
  for (v in c(value, as.numeric(core))) {
    for (s in list(spec, read)) {
      if (!is.null(s) && is.finite(v) && identical(.xl_shown(v, s), shown)) {
        s$group <- group
        return(list(value = v, numfmt = .xl_numfmt(s)))
      }
    }
  }
  list(text = text)
}

# Write the cells of a column that `.xl_cell()` makes numbers, from row
# `at[1]` of column `at[2]`; with `text_too`, its text cells as well.
# `value` holds the typed values (NA where none), `spec` one format or one
# per row. `old` is what the column of the sheet holds (by default
# `text`, written before) and `old_fmt` the formats its cells carry: a
# cell whose number and format are already right is left alone.
#
# Written in blocks, through the in-place methods of the workbook: each
# `wb_add_*()` call copies the whole workbook, which made a sheet of a
# few hundred cells take seconds. A block of values runs through the
# empty cells between two numbers (an NA written with `na = NULL` leaves
# an empty cell empty) and stops at a text cell; a format goes on all its
# cells of the column at once, or, given an environment `formats`, is
# kept there for one call per format over the whole body.
.xl_col <- function(
  wb,
  text,
  value,
  spec,
  at,
  mark = ".",
  text_too = FALSE,
  old = text,
  old_fmt = NULL,
  formats = NULL
) {
  n <- length(text)
  value <- rep_len(as.numeric(value %||% NA_real_), n)
  if (is.null(spec) || !is.null(spec$decimals)) {
    spec <- rep(list(spec), n)
  }
  cells <- lapply(seq_len(n), function(i) {
    .xl_cell(text[[i]], value[[i]], spec[[i]], mark)
  })
  fmt <- vapply(cells, function(x) x$numfmt %||% NA_character_, "")
  x <- vapply(cells, function(x) x$value %||% NA_real_, numeric(1))
  num <- !is.na(fmt)
  empty <- is.na(old) | (is.character(old) & !nzchar(old))
  same <- num & is.numeric(old) & !empty & x == old
  put <- num & !same
  # Rows a block may cover: the numbers, and the empty cells left empty.
  open <- num | (empty & vapply(cells, is.null, NA))
  block <- cumsum(!open)
  for (b in unique(block[put])) {
    rows <- which(block == b & open)
    rows <- seq.int(min(rows[put[rows]]), max(rows[put[rows]]))
    dims <- openxlsx2::wb_dims(rows = at[[1L]] + rows - 1L, cols = at[[2L]])
    wb$add_data(x = x[rows], dims = dims, na = NULL)
  }
  old_fmt <- rep_len(old_fmt %||% NA_character_, n)
  set <- num & (is.na(old_fmt) | fmt != old_fmt)
  for (code in unique(fmt[set])) {
    rows <- which(set & fmt == code)
    dims <- openxlsx2::wb_dims(rows = at[[1L]] + rows - 1L, cols = at[[2L]])
    if (is.environment(formats)) {
      formats[[code]] <- c(formats[[code]], dims)
    } else {
      wb$add_numfmt(dims = dims, numfmt = code)
    }
  }
  is_text <- !vapply(cells, function(x) is.null(x$text), NA)
  for (i in which(text_too & is_text)) {
    dims <- openxlsx2::wb_dims(rows = at[[1L]] + i - 1L, cols = at[[2L]])
    wb <- .spicy_xl_add_data(wb, x = cells[[i]]$text, dims = dims)
  }
  wb
}

# The number cells of a descriptive body already in the sheet as text,
# from row `row`: each column after the `stub` ones, its typed values and
# format from the structured view (`keys` the frozen keys of `text_df`).
# `old_df`, when given, is what the sheet holds instead of `text_df`.
.xl_body <- function(
  wb,
  text_df,
  keys,
  structured,
  row,
  stub,
  mark = ".",
  old_df = text_df
) {
  body <- structured$body
  formats <- new.env(parent = emptyenv())
  for (j in setdiff(seq_along(text_df), seq_len(stub))) {
    meta <- structured$col_meta[[keys[[j]]]]
    value <- if (NROW(body) == nrow(text_df)) body[[keys[[j]]]]
    spec <- if (!is.null(meta$precision)) {
      .xl_spec(meta$precision, !identical(meta$p_style, "apa"))
    }
    if (!is.numeric(value)) {
      value <- NULL
    }
    text <- as.character(text_df[[j]])
    old <- old_df[[j]]
    at <- c(row, j)
    wb <- .xl_col(wb, text, value, spec, at, mark, old = old, formats = formats)
  }
  for (code in names(formats)) {
    wb$add_numfmt(dims = paste(formats[[code]], collapse = ","), numfmt = code)
  }
  wb
}
