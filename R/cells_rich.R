# The cells of a regression table in the rich outputs (tinytable, gt,
# flextable and Word): the decimal alignment by phantoms, the letter
# markers of significance in superscript.
#
# `.pad_for_decimal_align()` pads each cell with figure spaces (U+2007),
# as the console does: in a fixed-width font every cell of a column then
# has the same width on each side of its decimal mark, and centering them
# lines the marks up. In a proportional font it does not: a parenthesis,
# a bracket, a comma or a star is narrower than a digit, a minus sign is
# often wider, and a figure space is a digit wide. And the blank inside a
# delimiter ("(  1.60)", "[   -4,    2]") reads as a hole.
#
# The rich outputs take instead, for each figure space, a phantom of the
# character it stands for: the character another cell of the group has
# at that place (`.reg_phantom_cells()`), set invisible but as wide as
# the glyph (`#hide[]` in Typst, `\phantom{}` in LaTeX, a hidden span in
# HTML). Every cell of a group then holds the same glyphs, visible or
# not, and has the same width; the decimal marks line up whatever the
# font, as long as the digits share one width (tabular figures, the
# default of nearly every text font). A phantom inside a delimiter moves
# out of it: the delimiter stays against its number, "(1.60)" and
# "[-4, 2]", the blank set before the opening one when it stood on the
# left of the number, after the closing one otherwise.
#
# Word has no phantom: the alignment there is Word's own decimal tab
# stop (`.spicy_ft_word_tabs()`). The flextable object, which every
# flextable output shares, keeps figure spaces in place of the phantoms.
#
# A cell carries its phantoms and superscripts as marks from the Private
# Use Area, which no escaper touches, until each engine writes them in
# its own markup (`.cell_marks_markup()`) or as figure spaces
# (`.cell_marks_flat()`). The console, Excel and the clipboard never see
# a mark: they do not go through `.pad_for_decimal_align(phantom = TRUE)`.

# The marks: 1 opens a phantom, 2 closes it, 3 opens a superscript, 4
# closes it.
.cell_mark <- function(k) intToUtf8(0xE000L + k - 1L)

# A character class of the marks, as text in UTF-8 (a `\\x{}` escape of
# PCRE fails on a string R holds in its native encoding).
.cell_marks_class <- function() {
  paste0("[", .cell_mark(1L), "-", .cell_mark(4L), "]")
}

# TRUE for each cell that carries a mark.
.cell_marks_has <- function(x) {
  !is.na(x) & grepl(.cell_marks_class(), x, perl = TRUE)
}

# The figure space, and the punctuation space that stands for a missing
# thousands separator (`.big_mark_pad()`): the padding characters.
.cell_pads <- function() intToUtf8(c(0x2007L, 0x2008L), multiple = TRUE)

# The delimiters a phantom moves out of: the parenthesis of a standard
# error, the brackets of an interval (`spicy_style(ci_brackets = )`),
# the square brackets, as single characters: the last character of the
# opening one and the first of the closing one, those that touch the
# number.
.reg_cell_delims <- function() {
  br <- .style_ci_brackets()
  open <- c("(", "[")
  close <- c(")", "]")
  if (length(br) == 2L && all(nzchar(br))) {
    o <- substring(br[[1L]], nchar(br[[1L]]))
    c <- substr(br[[2L]], 1L, 1L)
    if (!o %in% open) {
      open <- c(open, o)
      close <- c(close, c)
    }
  }
  list(open = open, close = close)
}

# The place of the significance marker `mark` in the cell `x`: the
# first run of it right after a digit and not followed by a sign and a
# digit (the exponent of "1.2e-05" is no marker). 0 when not found.
.reg_star_at <- function(x, mark) {
  pat <- paste0("(?<=[0-9])", .escape_regex(mark), "(?![-+0-9])")
  m <- regexpr(pat, x, perl = TRUE)
  if (m < 0L) 0L else as.integer(m)
}

# The cells of one group (cells padded together: a column, a panel of a
# column, the merged fit cells of a model) with each padding character
# turned into a phantom of the character the other cells have at its
# place. `sup` is the significance marker of each cell ("" for none,
# NULL when the column has none): a marker of letters is set as a
# superscript, and a phantom of it too, so that it takes the width the
# letters take. Cells of a different width than their neighbors are
# handled apart: the padding gives one width to the cells of a group.
#
# For each place (column of characters) of the cells:
#   * a place where every cell has a padding character and every place
#     before (or after) it too is dropped: it adds the same blank to
#     every cell, the margins of the column do that;
#   * a place where every cell has one but that lies inside the cells
#     separates two statistics of one cell (`se_layout = "inline"`): it
#     stays a figure space, a phantom when the cell shows nothing on one
#     side of it;
#   * otherwise the padding becomes a phantom of the character the other
#     cells have at that place, the most frequent one.
.reg_phantom_cells <- function(x, sup = NULL, delims = .reg_cell_delims()) {
  pads <- .cell_pads()
  fig <- pads[[1L]]
  ok <- !is.na(x) & nzchar(x)
  if (!any(ok)) {
    return(x)
  }
  w <- nchar(x)
  for (width in unique(w[ok])) {
    at <- which(ok & w == width)
    ch <- matrix(
      unlist(strsplit(x[at], "", fixed = TRUE), use.names = FALSE),
      nrow = length(at),
      byrow = TRUE
    )
    isp <- matrix(ch %in% pads, nrow(ch))
    # The thousands separator that stands in for a missing one, when the
    # style sets a space (`.big_mark_pad()`): a padding character where it
    # follows another one, an opening delimiter or nothing; a separator
    # between two digits otherwise.
    mark <- .big_mark_pad(fig)
    if (!mark %in% pads) {
      for (p in which(colSums(ch == mark) > 0L)) {
        after <- if (p == 1L) {
          TRUE
        } else {
          isp[, p - 1L] | ch[, p - 1L] %in% delims$open
        }
        isp[, p] <- isp[, p] | (ch[, p] == mark & after)
      }
    }
    if (!any(isp)) {
      next
    }
    moved <- .reg_phantom_dash(ch, isp)
    moved <- .reg_phantom_prefix(moved$ch, moved$isp)
    ch <- moved$ch
    isp <- moved$isp
    up <- matrix(FALSE, nrow(ch), ncol(ch))
    if (length(sup) == length(x)) {
      for (k in seq_along(at)) {
        m <- sup[[at[[k]]]]
        if (!is.na(m) && grepl("^[[:alpha:]]+$", m)) {
          p <- .reg_star_at(x[[at[[k]]]], m)
          if (p > 0L) {
            up[k, p + seq_len(nchar(m)) - 1L] <- TRUE
          }
        }
      }
    }
    real <- !isp
    allpad <- colSums(real) == 0L
    margin <- cumsum(!allpad) == 0L | rev(cumsum(rev(!allpad)) == 0L)
    ref <- rep(fig, width)
    ref_up <- logical(width)
    for (p in which(!allpad)) {
      have <- ch[real[, p], p]
      tab <- table(have)
      g <- names(tab)[which.max(tab)]
      ref[[p]] <- g
      ref_up[[p]] <- any(up[real[, p], p][have == g])
    }
    for (k in seq_along(at)) {
      vis <- which(real[k, ])
      # A cell of padding only (a row that has no number in this column)
      # is left empty, as an empty cell of the other rows is.
      if (length(vis) == 0L) {
        x[[at[[k]]]] <- ""
        next
      }
      glyph <- ch[k, ]
      u <- up[k, ]
      ty <- ifelse(real[k, ], "v", "p")
      glyph[isp[k, ]] <- ref[isp[k, ]]
      u[isp[k, ]] <- ref_up[isp[k, ]]
      places <- seq_len(width)
      sep <- allpad & !margin
      glyph[sep] <- fig
      u[sep] <- FALSE
      ty[sep & places > min(vis) & places < max(vis)] <- "v"
      keep <- !margin
      tok <- list(g = glyph[keep], t = ty[keep], u = u[keep])
      out <- .reg_phantom_encode(.reg_phantom_unbracket(tok, delims))
      x[[at[[k]]]] <- out
    }
  }
  x
}

# A cell that shows one character and no digit (the dash of a reference
# level or of an aliased coefficient) set at the place of the last digit
# before the first decimal mark of the other cells, where a column of
# single estimates sets it: in a cell that holds more than one statistic
# (`"inline"`) the padding leaves it at the left edge. `ch` is the matrix
# of the characters of the cells, `isp` flags their padding characters;
# both come back, the dash and the padding character swapped.
.reg_phantom_dash <- function(ch, isp) {
  out <- list(ch = ch, isp = isp)
  real <- !isp
  n_vis <- rowSums(real)
  lone <- which(n_vis == 1L)
  full <- n_vis > 1L
  if (length(lone) == 0L || !any(full)) {
    return(out)
  }
  top <- vapply(
    seq_len(ncol(ch)),
    function(p) {
      have <- ch[full & real[, p], p]
      if (length(have) == 0L) "" else names(which.max(table(have)))
    },
    character(1)
  )
  digit <- grepl("^[0-9]$", top)
  at <- which(
    top %in%
      c(".", ",") &
      c(FALSE, digit[-length(digit)]) &
      c(digit[-1L], FALSE)
  )
  if (length(at) == 0L) {
    return(out)
  }
  target <- at[[1L]] - 1L
  for (k in lone) {
    p <- which(real[k, ])
    if (p != target && !grepl("[0-9]", ch[k, p])) {
      ch[k, c(p, target)] <- ch[k, c(target, p)]
      isp[k, c(p, target)] <- isp[k, c(target, p)]
    }
  }
  list(ch = ch, isp = isp)
}

# A cell whose number follows a label ("g = 0.02", padded on the left to
# the width of "g = -0.14") takes its left padding after the label, where
# the characters it stands for are missing, when another cell of the
# group starts with the same label: the label then stands in the same
# place in every cell, and the phantom holds the sign of the other
# number rather than its label. `ch` and `isp` as in
# `.reg_phantom_dash()`.
.reg_phantom_prefix <- function(ch, isp) {
  w <- ncol(ch)
  lead <- apply(isp, 1L, function(r) sum(cumprod(r)))
  if (!any(lead > 0L & lead < w) || !any(lead == 0L)) {
    return(list(ch = ch, isp = isp))
  }
  # A label ends with a space and opens no delimiter: "g = ", not "t(".
  pat <- paste0("^[[:alpha:]][^0-9+.,", intToUtf8(0x2212L), "([-]* ")
  label <- function(k, from) {
    txt <- paste(ch[k, from:w], collapse = "")
    m <- regmatches(txt, regexpr(pat, txt))
    if (length(m) == 0L) "" else m
  }
  starts <- vapply(which(lead == 0L), label, character(1), from = 1L)
  for (k in which(lead > 0L & lead < w)) {
    lab <- label(k, lead[[k]] + 1L)
    n <- nchar(lab)
    if (n == 0L || !lab %in% starts || lead[[k]] + n >= w) {
      next
    }
    ord <- c(lead[[k]] + seq_len(n), seq_len(lead[[k]]))
    ord <- c(ord, setdiff(seq_len(w), ord))
    ch[k, ] <- ch[k, ord]
    isp[k, ] <- isp[k, ord]
  }
  list(ch = ch, isp = isp)
}

# Move the phantoms of a cell out of its delimiters. `tok` holds the
# characters of the cell (`g`), visible ("v") or phantom ("p") (`t`),
# superscript or not (`u`). For each visible opening delimiter and the
# next visible closing one of its kind, the phantoms right after the
# opening one go before it, the other phantoms between the two after the
# closing one: "(" + phantom + "1.60)" becomes phantom + "(1.60)".
.reg_phantom_unbracket <- function(tok, delims) {
  n <- length(tok$g)
  i <- 1L
  while (i <= n) {
    a <- which(tok$t == "v" & tok$g %in% delims$open & seq_len(n) >= i)
    if (length(a) == 0L) {
      break
    }
    a <- a[[1L]]
    close <- delims$close[[match(tok$g[[a]], delims$open)]]
    b <- which(tok$t == "v" & tok$g == close & seq_len(n) > a)
    if (length(b) == 0L) {
      i <- a + 1L
      next
    }
    b <- b[[1L]]
    inner <- if (b > a + 1L) seq.int(a + 1L, b - 1L) else integer(0)
    ph <- inner[tok$t[inner] == "p"]
    if (length(ph) == 0L) {
      i <- b + 1L
      next
    }
    run <- inner[cumsum(tok$t[inner] != "p") == 0L]
    rest <- setdiff(ph, run)
    ord <- c(
      seq_len(a - 1L),
      run,
      a,
      setdiff(inner, ph),
      b,
      rest,
      if (b < n) seq.int(b + 1L, n)
    )
    tok <- lapply(tok, function(v) v[ord])
    i <- b + 1L
  }
  tok
}

# The characters of a cell written with their marks: a run of phantoms
# between marks 1 and 2, a run of superscripts between marks 3 and 4
# (inside a phantom when it is one).
.reg_phantom_encode <- function(tok) {
  out <- character(0)
  ph <- FALSE
  up <- FALSE
  for (k in seq_along(tok$g)) {
    want_ph <- identical(tok$t[[k]], "p")
    want_up <- isTRUE(tok$u[[k]])
    if (up && (!want_up || want_ph != ph)) {
      out <- c(out, .cell_mark(4L))
      up <- FALSE
    }
    if (want_ph != ph) {
      out <- c(out, .cell_mark(if (want_ph) 1L else 2L))
      ph <- want_ph
    }
    if (want_up && !up) {
      out <- c(out, .cell_mark(3L))
      up <- TRUE
    }
    out <- c(out, tok$g[[k]])
  }
  if (up) {
    out <- c(out, .cell_mark(4L))
  }
  if (ph) {
    out <- c(out, .cell_mark(2L))
  }
  paste(out, collapse = "")
}

# The cells of a padded body (`.pad_for_decimal_align()`) with their
# phantoms and superscripts. `groups[[j]]` lists the groups of rows of
# column `j` padded together (a column, a panel of a column, the merged
# fit cells of a model), the rows the padding left alone already out of
# them; `stars[[j]]` is the significance marker of each cell of the
# column, NULL when it has none. Each cell of a group gets the number of
# its group in the attribute `spicy_cell_groups` (a matrix, 0 for a cell
# in none), which the Word tab stops read (`.spicy_ft_word_tabs()`):
# cells of one width within a group, as `.reg_phantom_cells()` reads
# them.
.reg_phantom_body <- function(body, groups, stars) {
  delims <- .reg_cell_delims()
  gid <- matrix(0L, nrow(body), ncol(body))
  id <- 0L
  for (j in seq_along(body)) {
    for (r in groups[[j]] %||% list()) {
      v <- body[[j]][r]
      r <- r[!is.na(v) & nzchar(v)]
      if (length(r) == 0L) {
        next
      }
      v <- body[[j]][r]
      st <- stars[[j]]
      body[[j]][r] <- .reg_phantom_cells(
        v,
        sup = if (length(st) == nrow(body)) st[r],
        delims = delims
      )
      for (w in unique(nchar(v))) {
        id <- id + 1L
        gid[r[nchar(v) == w], j] <- id
      }
      # A cell left empty (padding only) is in no group: Word has
      # nothing to set on a tab stop there.
      gid[r[!nzchar(body[[j]][r])], j] <- 0L
    }
  }
  attr(body, "spicy_cell_groups") <- gid
  body
}

# ---- Descriptive tables --------------------------------------------------

# The cells of a descriptive table padded for the rich engines
# (`decimal_align_strings()` with figure spaces) with their phantoms, each
# column of `cols` one group of all its rows, as a panel of a stacked
# table pads it: a table alone and the same table in a panel of
# `table_stack()` get the same cells. The groups, for the Word tab stops,
# are in the attribute `spicy_cell_groups` (`.reg_phantom_body()`); strip
# it before the frame reaches an engine.
.desc_cell_marks <- function(df, cols) {
  groups <- vector("list", ncol(df))
  for (j in cols) {
    groups[[j]] <- list(seq_len(nrow(df)))
  }
  .reg_phantom_body(df, groups, vector("list", ncol(df)))
}

# A tinytable whose cells carry marks: the step that writes them in the
# markup of its output (`.spicy_tt_cell_marks()`), added after the steps
# of `.spicy_tt_bare()` and `.spicy_tt_escape()`, which must come first.
.spicy_tt_add_cell_marks <- function(tt) {
  tt@lazy_prepare <- c(tt@lazy_prepare, list(.spicy_tt_cell_marks))
  tt
}

# ---- Writing the marks ---------------------------------------------------

# The cells `x` with each mark replaced by the markup given: `ph` opens
# and closes a phantom, `sup` a superscript. The marks are balanced, so a
# plain substitution writes well-formed markup.
.cell_marks_markup <- function(x, ph, sup) {
  marks <- c(ph, sup)
  for (k in 1:4) {
    x <- gsub(.cell_mark(k), marks[[k]], x, fixed = TRUE)
  }
  x
}

# The cells `x` with each phantom written as figure spaces, one for each
# character it holds (the console's padding, in its new place), and the
# superscript marks dropped (`sup = NULL`) or replaced. `count` gives the
# number of characters of a phantom's text: the text of an escaped cell
# counts its escapes otherwise.
.cell_marks_flat <- function(x, sup = c("", ""), count = nchar) {
  fig <- .cell_pads()[[1L]]
  hit <- .cell_marks_has(x)
  if (!any(hit)) {
    return(x)
  }
  pat <- paste0(.cell_mark(1L), "[^", .cell_mark(2L), "]*", .cell_mark(2L))
  m <- gregexpr(pat, x[hit], perl = TRUE)
  regmatches(x[hit], m) <- lapply(regmatches(x[hit], m), function(s) {
    inner <- gsub(.cell_marks_class(), "", s, perl = TRUE)
    vapply(inner, function(t) strrep(fig, count(t)), character(1))
  })
  x[hit] <- gsub(.cell_mark(3L), sup[[1L]], x[hit], fixed = TRUE)
  x[hit] <- gsub(.cell_mark(4L), sup[[2L]], x[hit], fixed = TRUE)
  x
}

# The hyphens (`hyphen`, a pattern) of the phantoms of `x` as minus
# signs: a phantom holds the characters of the other cells, whose
# hyphens were signs (`.spicy_minus_sign()`).
.cell_marks_minus <- function(x, hyphen = "-") {
  hit <- !is.na(x) & .cell_marks_has(x)
  if (!any(hit)) {
    return(x)
  }
  pat <- paste0(.cell_mark(1L), "[^", .cell_mark(2L), "]*", .cell_mark(2L))
  m <- gregexpr(pat, x[hit], perl = TRUE)
  regmatches(x[hit], m) <- lapply(regmatches(x[hit], m), function(s) {
    gsub(hyphen, intToUtf8(0x2212), s, perl = TRUE)
  })
  x
}

# The number of characters of a text escaped with backslashes (Typst,
# markdown): an escape counts as the character it escapes.
.cell_count_escaped <- function(t) nchar(gsub("\\\\(.)", "\\1", t, perl = TRUE))

# The spaces of the phantoms of `x` as no-break spaces (`nb`): a space
# at the end of a cell, or next to another, would be dropped by HTML and
# Typst, and the phantom would lose its width.
.cell_marks_nbsp <- function(x, nb) {
  pat <- paste0(.cell_mark(1L), "[^", .cell_mark(2L), "]*", .cell_mark(2L))
  m <- gregexpr(pat, x, perl = TRUE)
  regmatches(x, m) <- lapply(regmatches(x, m), function(s) {
    gsub(" ", nb, s, fixed = TRUE)
  })
  x
}

# The markup of the marks in each output of tinytable.
.cell_marks_tt <- function(x, output, pandoc = FALSE) {
  switch(
    output,
    typst = .cell_marks_markup(
      .cell_marks_nbsp(x, intToUtf8(0xA0L)),
      c("#hide[", "];"),
      c("#super[", "];")
    ),
    latex = .cell_marks_markup(
      .cell_marks_nbsp(x, "~"),
      c("\\phantom{", "}"),
      c("\\textsuperscript{", "}")
    ),
    html = .cell_marks_markup(
      .cell_marks_nbsp(x, "&nbsp;"),
      c("<span style=\"visibility:hidden\" aria-hidden=\"true\">", "</span>"),
      c("<sup>", "</sup>")
    ),
    .cell_marks_flat(
      x,
      sup = if (pandoc) c("^", "^") else c("", ""),
      count = .cell_count_escaped
    )
  )
}

# ---- tinytable -----------------------------------------------------------

# The preparation step that writes the marks of the cells of a tinytable
# in the markup of the output it is built for (`.cell_marks_tt()`), on
# the cells as tinytable is about to write them: escaped, the minus sign
# set. Markdown, the console print of a tinytable and the grid pandoc
# reads in a knit to Word, takes figure spaces, and the superscript of
# pandoc (`^a^`) in that knit.
.spicy_tt_cell_marks <- function(tbl) {
  for (j in seq_along(tbl@data_body)) {
    cells <- tbl@data_body[[j]]
    if (is.character(cells) && any(.cell_marks_has(cells))) {
      tbl@data_body[[j]] <- .cell_marks_tt(
        cells,
        tbl@output,
        pandoc = .spicy_md_for_pandoc()
      )
    }
  }
  tbl
}

# The letters that mark significance in the legend of a note set in
# superscript, as in the cells: the entries "a p < .001" of
# `build_stars_footer_block()`, found in the table string as each output
# wrote them (the no-break spaces of the entry, the less-than sign
# escaped or not). `letters` are the markers of the table that are made
# of letters; none, and the string comes back as it is. `output =
# "marks"` sets the marks of a superscript (3 and 4), for flextable.
.cell_legend_sup <- function(s, letters, output) {
  letters <- letters[grepl("^[[:alpha:]]+$", letters)]
  if (length(letters) == 0L || !nzchar(s)) {
    return(s)
  }
  nb <- paste0("(?:", intToUtf8(0xA0L), "|~|&nbsp;|&#160;)")
  lt <- "(?:<|\\\\<|&lt;|\\\\textless\\{\\}|\\$<\\$)"
  mark <- paste(vapply(letters, .escape_regex, ""), collapse = "|")
  pat <- paste0(
    "(?<![\\p{L}\\p{N}])(",
    mark,
    ")(?=(?: |",
    nb,
    ")p",
    nb,
    lt,
    ")"
  )
  rep <- switch(
    output,
    marks = paste0(.cell_mark(3L), "\\1", .cell_mark(4L)),
    typst = "#super[\\1];",
    latex = "\\\\textsuperscript{\\1}",
    html = "<sup>\\1</sup>",
    return(s)
  )
  gsub(pat, rep, s, perl = TRUE)
}

# The markers of a table made of letters (`struct$stars$thresholds`).
.cell_letter_marks <- function(struct) {
  m <- names(struct$stars$thresholds %||% NULL)
  m[!is.na(m) & grepl("^[[:alpha:]]+$", m)]
}

# ---- gt ------------------------------------------------------------------

# The marks of the cells of a gt table, written for each output gt
# renders by a formatter of the columns `cols` that hold some (gt runs it
# when it renders the table, `gt::fmt()`): a hidden span and `<sup>` in
# HTML, `\phantom{}` and `\textsuperscript{}` in LaTeX, `{\super }` and
# figure spaces in RTF, figure spaces elsewhere (Word, which has no
# phantom). The text is escaped as gt escapes a plain cell, and takes the
# minus sign of the style in force (`.apply_minus_sign()`), except in
# LaTeX, where `knit_print.spicy_gt()` sets it on the whole table. A cell
# with no mark gets NA, which leaves it to gt; the minus sign of the
# other cells is `.spicy_gt_minus_cells()`'s, which leaves the marked
# cells alone.
.spicy_gt_cell_marks <- function(tbl, decimal_mark = ".") {
  data <- tbl[["_data"]]
  cols <- names(data)[vapply(
    data,
    function(v) is.character(v) && any(.cell_marks_has(v)),
    logical(1)
  )]
  if (length(cols) == 0L) {
    return(tbl)
  }
  sign <- .style_minus_sign()
  minus <- function(x) {
    .apply_minus_sign(x, sign, "cell", decimal_mark)
  }
  each <- function(f) {
    function(x) {
      out <- rep(NA_character_, length(x))
      hit <- .cell_marks_has(x)
      out[hit] <- f(x[hit])
      out
    }
  }
  gt::fmt(
    tbl,
    columns = tidyselect::all_of(cols),
    fns = list(
      html = each(function(x) {
        if (.cell_knit_typst()) {
          return(.cell_marks_qmd_typst(minus(x)))
        }
        .cell_marks_tt(.spicy_html_escape(minus(x)), "html")
      }),
      # The minus sign, phantoms included, is set by
      # `knit_print.spicy_gt()` (`.spicy_gt_latex_minus()`).
      latex = each(function(x) {
        .cell_marks_tt(gt::escape_latex(x), "latex")
      }),
      rtf = each(function(x) {
        .cell_marks_markup(
          .spicy_rtf_escape(.cell_marks_flat(
            minus(x),
            sup = c(
              .cell_mark(3L),
              .cell_mark(4L)
            )
          )),
          c("", ""),
          c("{\\super ", "}")
        )
      }),
      word = each(function(x) .cell_marks_flat(minus(x))),
      default = each(function(x) .cell_marks_flat(minus(x)))
    )
  )
}

# TRUE while knitr writes a Typst document: gt writes HTML for it, and
# Quarto reads that HTML to write the Typst table.
.cell_knit_typst <- function() {
  isTRUE(getOption("knitr.in.progress")) &&
    identical(knitr::opts_knit$get("rmarkdown.pandoc.to"), "typst")
}

# The cells `x` of a gt table knitted to Typst, as HTML that Quarto turns
# into Typst markup: Quarto drops the style of a span, so a phantom in
# hidden text would show. Each cell becomes raw Typst (`#hide[]`,
# `#super[]`) in the markdown of a `data-qmd` attribute, which Quarto
# reads in a table cell. Its spaces do not break (`~`): a cell of
# figures stays on one line after its label ("g = 0.02") when its
# column is narrow.
.cell_marks_qmd_typst <- function(x) {
  raw <- gsub("([][\\\\*_#$@<>=`~])", "\\\\\\1", x, perl = TRUE)
  raw <- .cell_marks_tt(gsub(" ", "~", raw, fixed = TRUE), "typst")
  md <- paste0("`", raw, "`{=typst}")
  md <- gsub("&", "&amp;", md, fixed = TRUE)
  md <- gsub("\"", "&quot;", md, fixed = TRUE)
  md <- gsub("<", "&lt;", md, fixed = TRUE)
  paste0("<span data-qmd=\"", md, "\"></span>")
}

# The note of a gt table as its source notes, one per line
# (`.spicy_gt_add_source_notes()`), the letters that mark significance
# (`letters`) in superscript in the legend: a source note given for each
# output gt writes, `<sup>` in the markdown of HTML, `\textsuperscript{}`
# in LaTeX (escaped as gt escapes a cell), the plain line elsewhere (RTF,
# Word), where gt's markdown has no superscript. Knitted to Typst, gt
# hands Quarto the markdown of the note, where raw HTML is dropped: the
# superscript is raw Typst there.
.spicy_gt_add_source_notes_sup <- function(
  tbl,
  note,
  letters = character(0),
  lead = .note_lead()
) {
  letters <- letters[grepl("^[[:alpha:]]+$", letters)]
  for (line in .note_lines(note)) {
    plain <- .spicy_gt_note_md(line, lead)
    html <- .cell_legend_sup(as.character(plain), letters, "html")
    sn <- if (identical(html, as.character(plain))) {
      plain
    } else {
      # A no-break space as LaTeX's tie, as gt's markdown writer sets it.
      latex <- gsub(
        intToUtf8(0xA0L),
        "~",
        .note_markup(line, gt::escape_latex, .spicy_latex_emph, lead),
        fixed = TRUE
      )
      if (.cell_knit_typst()) {
        html <- .cell_legend_sup(as.character(plain), letters, "marks")
        html <- gsub(
          paste0(.cell_mark(3L), "([[:alpha:]]+)", .cell_mark(4L)),
          "`#super[\\1];`{=typst}",
          html,
          perl = TRUE
        )
      }
      list(
        html = gt::md(html),
        latex = I(.cell_legend_sup(latex, letters, "latex")),
        rtf = plain,
        word = plain,
        default = plain
      )
    }
    tbl <- gt::tab_source_note(tbl, source_note = sn)
  }
  tbl
}

# ---- flextable and Word --------------------------------------------------

# The flextable of a regression table, built from the cells `marked`
# (with their marks): the phantoms are figure spaces in the table itself
# (flextable writes the same text into every output), and a superscript
# is a chunk of its own (`flextable::as_sup()`). The marked cells and
# their groups are kept for the Word outputs (`.spicy_ft_word_tabs()`).
.spicy_ft_cell_marks <- function(ft, marked, decimal_mark = ".") {
  hit <- vapply(marked, function(v) any(.cell_marks_has(v)), logical(1))
  if (!any(hit)) {
    return(ft)
  }
  up <- paste0(.cell_mark(3L), "|", .cell_mark(4L))
  for (j in which(hit)) {
    v <- marked[[j]]
    for (i in which(grepl(.cell_mark(3L), v, fixed = TRUE))) {
      ft <- flextable::compose(
        ft,
        i = i,
        j = j,
        part = "body",
        value = .spicy_ft_sup_paragraph(.cell_marks_flat(
          v[[i]],
          sup = c(.cell_mark(3L), .cell_mark(4L))
        ))
      )
    }
  }
  attr(ft, "spicy_cells") <- list(
    marked = marked,
    groups = attr(marked, "spicy_cell_groups"),
    decimal_mark = decimal_mark
  )
  ft
}

# A paragraph of flextable from a text whose superscripts are marked (3
# and 4): a chunk for each run, the marked runs as superscripts; `props`
# the text properties of every chunk (`officer::fp_text()`), NULL for
# those of the cell.
.spicy_ft_sup_paragraph <- function(text, props = NULL) {
  up <- .cell_mark(3L)
  down <- .cell_mark(4L)
  pat <- paste0(up, "[^", down, "]*", down, "|[^", up, down, "]+")
  bits <- regmatches(text, gregexpr(pat, text, perl = TRUE))[[1L]]
  chunks <- lapply(bits, function(b) {
    if (startsWith(b, up)) {
      sup <- substr(b, 2L, nchar(b) - 1L)
      if (is.null(props)) {
        flextable::as_sup(sup)
      } else {
        flextable::as_chunk(
          sup,
          props = stats::update(props, vertical.align = "superscript")
        )
      }
    } else {
      flextable::as_chunk(b, props = props)
    }
  })
  do.call(flextable::as_paragraph, chunks)
}

# The Word outputs of a regression table (`output = "word"`, a knit to
# Word): each group of cells that holds one statistic per cell aligned on
# a decimal tab stop of Word. In a table cell, a paragraph with one
# decimal tab stop and no tab character sets the decimal mark of its
# number at the stop, the end of a number without one there (an integer,
# a dash): the marks line up exactly, in any font, which no padding
# gives. The cells lose their phantoms and are set flush left, the stop
# placed so that the widest cells are centered in the column, from the
# widths of their texts in the font of the cell
# (`flextable::dim_pretty()`); a column too narrow for them is widened.
#
# A cell that holds several statistics (`se_layout` or `ci_layout =
# "inline"`) would need a tab character before each, and Word does not
# hold a decimal stop reached by a tab character in a table cell the
# same way from one column width to the next: those groups keep the
# figure spaces of the flextable, set flush left, so that the estimates
# start together. A flextable built otherwise, or saved by
# `flextable::save_as_docx()`, keeps the figure spaces of
# `.spicy_ft_cell_marks()`, centered.
.spicy_ft_word_tabs <- function(ft) {
  cells <- attr(ft, "spicy_cells", exact = TRUE)
  gid <- cells$groups
  if (is.null(cells) || !is.matrix(gid) || !any(gid > 0L)) {
    return(ft)
  }
  marked <- cells$marked
  dm <- cells$decimal_mark %||% "."
  fig <- .cell_pads()[[1L]]
  pat <- paste0(.cell_mark(1L), "[^", .cell_mark(2L), "]*", .cell_mark(2L))
  second <- paste0(
    "^.+[",
    gsub(
      "([]\\\\^-])",
      "\\\\\\1",
      paste(.reg_cell_delims()$open, collapse = "")
    ),
    "]"
  )
  widths <- dim(ft)$widths
  style <- ft$body$styles
  span <- ft$body$spans$rows
  for (id in setdiff(unique(as.vector(gid)), 0L)) {
    at <- which(gid == id, arr.ind = TRUE)
    rows <- at[, 1L]
    j <- at[1L, 2L]
    i1 <- rows[[1L]]
    ft <- flextable::align(ft, i = rows, j = j, align = "left", part = "body")
    # The visible text of each cell; a figure space left in it, or an
    # opening delimiter after the first character, separates two
    # statistics. (The separator is a phantom where a fit statistic padded
    # with the column reaches its place.)
    text <- gsub(pat, "", marked[[j]][rows], perl = TRUE)
    if (
      any(grepl(fig, text, fixed = TRUE) | grepl(second, text, perl = TRUE))
    ) {
      for (i in rows) {
        ft <- flextable::compose(
          ft,
          i = i,
          j = j,
          part = "body",
          value = .spicy_ft_sup_paragraph(
            .spicy_ft_inline_text(marked[[j]][[i]], fig)
          )
        )
      }
      next
    }
    # The decimal tab sets what comes before the first decimal mark; a
    # phantom after it stays a figure space, so that the second bound of
    # an interval lines up as well.
    text <- vapply(
      marked[[j]][rows],
      .spicy_ft_tab_text,
      character(1),
      dm = dm,
      fig = fig,
      USE.NAMES = FALSE
    )
    pos <- regexpr(dm, text, fixed = TRUE)
    left <- ifelse(pos > 0L, substr(text, 1L, pos - 1L), text)
    right <- ifelse(pos > 0L, substring(text, pos), "")
    family <- style$text$font.family$data[i1, j]
    size <- style$text$font.size$data[i1, j]
    w <- .spicy_ft_text_widths(c(left, right), family, size)
    l <- max(w[seq_along(left)])
    r <- max(w[length(left) + seq_along(right)])
    n_span <- if (is.matrix(span) && span[i1, j] > 1L) span[i1, j] else 1L
    cols <- j + seq_len(n_span) - 1L
    pad <- (style$pars$padding.left$data[i1, j] +
      style$pars$padding.right$data[i1, j]) /
      72
    room <- sum(widths[cols]) - pad
    if (l + r > room) {
      last <- cols[[length(cols)]]
      widths[[last]] <- widths[[last]] + l + r - room + 0.01
      ft <- flextable::width(ft, j = last, width = widths[[last]])
      room <- l + r + 0.01
    }
    tab <- officer::fp_tabs(
      officer::fp_tab(pos = (room - l - r) / 2 + l, style = "decimal")
    )
    ft <- flextable::tab_settings(ft, i = rows, j = j, value = tab)
    for (r in seq_along(rows)) {
      ft <- flextable::compose(
        ft,
        i = rows[[r]],
        j = j,
        part = "body",
        value = .spicy_ft_sup_paragraph(text[[r]])
      )
    }
  }
  ft
}

# The text of a cell `x` under a decimal tab: its phantoms dropped up to
# the first decimal mark it shows, set as figure spaces after it.
.spicy_ft_tab_text <- function(x, dm, fig) {
  pat <- paste0(.cell_mark(1L), "[^", .cell_mark(2L), "]*", .cell_mark(2L))
  ph <- gregexpr(pat, x, perl = TRUE)[[1L]]
  if (ph[[1L]] < 0L) {
    return(x)
  }
  len <- attr(ph, "match.length")
  out <- character(0)
  at <- 1L
  seen <- FALSE
  for (k in seq_along(ph)) {
    vis <- substr(x, at, ph[[k]] - 1L)
    seen <- seen || grepl(dm, vis, fixed = TRUE)
    inner <- substr(x, ph[[k]] + 1L, ph[[k]] + len[[k]] - 2L)
    n <- nchar(gsub(.cell_marks_class(), "", inner, perl = TRUE))
    out <- c(out, vis, if (seen) strrep(fig, n) else "")
    at <- ph[[k]] + len[[k]]
  }
  paste0(c(out, substring(x, at)), collapse = "")
}

# The text of a cell `x` of several statistics in Word, set flush left:
# the phantoms before its first visible character stay figure spaces (the
# digits and separators the number lacks, so that the estimates line up
# on their units). A phantom after it holds what the other cells show
# there (a significance marker, "***", the digits of a wider standard
# error) and would leave a visible gap: it is dropped, all but the last
# space it holds, which separates the next statistic; at the end of the
# cell nothing is left.
.spicy_ft_inline_text <- function(x, fig) {
  pat <- paste0(.cell_mark(1L), "[^", .cell_mark(2L), "]*", .cell_mark(2L))
  m <- gregexpr(pat, x, perl = TRUE)[[1L]]
  if (m[[1L]] < 0L) {
    return(x)
  }
  len <- attr(m, "match.length")
  first <- regexpr(
    paste0("[^", .cell_mark(1L), "-", .cell_mark(4L), "]"),
    x,
    perl = TRUE
  )
  space <- intToUtf8(
    c(0x20L, 0xA0L, 0x2007L, 0x2008L, 0x2009L, 0x202FL),
    multiple = TRUE
  )
  out <- character(0)
  at <- 1L
  for (k in seq_along(m)) {
    inner <- substr(x, m[[k]] + 1L, m[[k]] + len[[k]] - 2L)
    inner <- strsplit(gsub(.cell_marks_class(), "", inner, perl = TRUE), "")[[
      1L
    ]]
    rep <- if (m[[k]] < first) {
      strrep(fig, length(inner))
    } else if (m[[k]] + len[[k]] > nchar(x)) {
      ""
    } else {
      sp <- inner[inner %in% space]
      if (length(sp) > 0L) sp[[length(sp)]] else ""
    }
    out <- c(out, substr(x, at, m[[k]] - 1L), rep)
    at <- m[[k]] + len[[k]]
  }
  paste0(c(out, substring(x, at)), collapse = "")
}

# The widths, in inches, of the texts `x` set in `family` at `size`
# points, as flextable measures them (`flextable::dim_pretty()`), the
# superscript marks dropped: a superscript counts at full size, which
# only widens the room.
.spicy_ft_text_widths <- function(x, family, size) {
  x <- gsub(.cell_marks_class(), "", x, perl = TRUE)
  out <- numeric(length(x))
  hit <- nzchar(x)
  if (!any(hit)) {
    return(out)
  }
  d <- stats::setNames(as.list(x[hit]), paste0("c", seq_len(sum(hit))))
  tmp <- flextable::flextable(as.data.frame(d, check.names = FALSE))
  tmp <- flextable::delete_part(tmp, part = "header")
  if (!is.na(family) && nzchar(family)) {
    tmp <- flextable::font(tmp, fontname = family, part = "all")
  }
  if (!is.na(size)) {
    tmp <- flextable::fontsize(tmp, size = size, part = "all")
  }
  tmp <- flextable::padding(tmp, padding = 0, part = "all")
  out[hit] <- unname(flextable::dim_pretty(tmp)$widths)
  out
}
