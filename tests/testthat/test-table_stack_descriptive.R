# Stacked descriptive tables: `table_stack()` over the tables of
# table_categorical(), table_continuous() and their survey twins.
#
# The oracle is the one of test-table_stack.R: each panel is, cell for
# cell, the table it came from, rendered by the same engine, the note
# apart. The notes are merged from the parts each table records, so a
# guard holds the parts against the note the table prints: a table alone
# keeps its note to the character.

# ---- helpers -----------------------------------------------------------------

.sd_fig <- intToUtf8(0x2007L)
.sd_nbsp <- intToUtf8(0x00A0L)
.sd_minus <- intToUtf8(0x2212L)

# The content of a cell, its padding set aside (see .st_norm()): the
# phantoms of a rich output flattened to the characters they stand for.
.sd_norm <- function(x) {
  x <- spicy:::.cell_marks_flat(as.character(x))
  x[is.na(x)] <- ""
  x <- gsub(.sd_minus, "-", x, fixed = TRUE)
  x <- gsub(.sd_fig, " ", x, fixed = TRUE)
  x <- gsub(.sd_nbsp, " ", x, fixed = TRUE)
  x <- gsub(" {2,}", " ", x)
  x <- gsub("[ ", "[", x, fixed = TRUE)
  x <- gsub(" ]", "]", x, fixed = TRUE)
  trimws(x)
}

.sd_cells <- function(df) {
  out <- as.data.frame(lapply(df, .sd_norm), stringsAsFactors = FALSE)
  names(out) <- paste0("V", seq_along(out))
  rownames(out) <- NULL
  out
}

.sd_readers <- list(
  tinytable = function(o) as.data.frame(o@data, stringsAsFactors = FALSE),
  gt = function(o) as.data.frame(o[["_data"]], stringsAsFactors = FALSE),
  flextable = function(o) {
    as.data.frame(o$body$dataset, stringsAsFactors = FALSE)
  }
)

# The cells of a stack as its console holds them (its data frame method
# returns the panels' own frames).
.sd_shown <- function(st) structure(st, class = "data.frame")

# The header lines that name the groups of `sex`, in either order (the
# note names them too, on a line of its own).
.sd_sex_headers <- function(out) {
  sum(grepl("(Female|Male) +(Female|Male)", out))
}

.sd_pkg <- c(tinytable = "tinytable", gt = "gt", flextable = "flextable")

.sd_data <- function() as.data.frame(sochealth)

.sd_design <- function() {
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = apistrat,
    fpc = ~fpc
  )
}

# The note a table's recorded parts compose, as the table prints it.
.sd_recompose <- function(x) {
  spicy:::.note_plain(spicy:::.table_note(
    spicy:::.compose_note_parts(attr(x, "spicy_note_parts", exact = TRUE))
  ))
}

# The builders of the batteries: each takes `output` and returns the
# table, so a stack and its panels are built by the same calls.
.sd_builders <- function() {
  d <- .sd_data()
  list(
    cat_by = function(o, ...) {
      table_categorical(
        d,
        c(smoking, education),
        by = sex,
        smd = TRUE,
        assoc_ci = TRUE,
        p_adjust = "holm",
        output = o,
        ...
      )
    },
    cat_one = function(o, ...) {
      table_categorical(d, c(smoking, education), output = o, ...)
    },
    cat_w = function(o, ...) {
      table_categorical(d, smoking, by = sex, weights = weight, output = o, ...)
    },
    con_by = function(o, ...) {
      table_continuous(
        d,
        c(age, bmi),
        by = sex,
        effect_size = "hedges_g",
        p_adjust = "holm",
        output = o,
        ...
      )
    },
    con_one = function(o, ...) table_continuous(d, c(age, bmi), output = o, ...)
  )
}

.sd_svy_builders <- function() {
  des <- .sd_design()
  list(
    csvy = function(o, ...) {
      table_categorical_svy(
        des,
        c(awards, yr.rnd),
        by = sch.wide,
        output = o,
        ...
      )
    },
    ksvy = function(o, ...) {
      table_continuous_svy(
        des,
        c(api00, api99),
        by = sch.wide,
        p_adjust = "holm",
        output = o,
        ...
      )
    },
    ksvy1 = function(o, ...) table_continuous_svy(des, api00, output = o, ...)
  )
}

# Panel k of a stack rendered by an engine is its table rendered alone.
.sd_expect_engines <- function(build_st, builds, st) {
  own <- attr(st, "panel_rows", exact = TRUE)
  for (eng in names(.sd_readers)) {
    if (!requireNamespace(.sd_pkg[[eng]], quietly = TRUE)) {
      next
    }
    whole <- .sd_cells(.sd_readers[[eng]](suppressWarnings(build_st(eng))))
    for (k in seq_along(builds)) {
      alone <- .sd_cells(.sd_readers[[eng]](suppressWarnings(builds[[k]](eng))))
      w <- ncol(alone)
      got <- whole[own[[k]], seq_len(w), drop = FALSE]
      rownames(got) <- NULL
      expect_equal(got, alone, info = sprintf("%s, panel %d", eng, k))
      if (ncol(whole) > w) {
        rest <- unlist(whole[own[[k]], -seq_len(w)], use.names = FALSE)
        expect_true(all(!nzchar(rest)), info = sprintf("%s, panel %d", eng, k))
      }
    }
  }
}

# ---- the parts of a note -----------------------------------------------------

test_that("the recorded parts of a descriptive table compose its note", {
  skip_on_cran()
  for (nm in names(b <- .sd_builders())) {
    x <- suppressWarnings(b[[nm]]("default"))
    expect_identical(.sd_recompose(x), attr(x, "note"), info = nm)
    expect_identical(attr(x, "language"), "en", info = nm)
  }
  for (nm in names(b <- .sd_svy_builders())) {
    x <- suppressWarnings(b[[nm]]("default"))
    expect_identical(.sd_recompose(x), attr(x, "note"), info = nm)
  }
})

test_that("the parts compose the note in French and with note_add and note_source", {
  skip_on_cran()
  withr::local_options(spicy.language = "fr")
  b <- .sd_builders()
  for (nm in c("cat_by", "con_by")) {
    x <- b[[nm]]("default", note_add = "Ajout.", note_source = "Source.")
    expect_identical(.sd_recompose(x), attr(x, "note"), info = nm)
    expect_identical(attr(x, "language"), "fr", info = nm)
  }
})

test_that("the long output of a panel is that of its table", {
  skip_on_cran()
  b <- c(.sd_builders(), .sd_svy_builders())
  for (nm in names(b)) {
    x <- suppressWarnings(b[[nm]]("default"))
    l <- suppressWarnings(b[[nm]]("long"))
    expect_equal(
      as.data.frame(spicy:::.stack_desc_long(x)),
      as.data.frame(l),
      ignore_attr = TRUE,
      info = nm
    )
  }
})

# ---- cells -------------------------------------------------------------------

test_that("a descriptive panel has the cells of its table in every engine", {
  skip_on_cran()
  b <- .sd_builders()
  build <- function(o) {
    table_stack(A = b$cat_by("default"), B = b$con_by("default"), output = o)
  }
  st <- build("default")
  .sd_expect_engines(build, list(b$cat_by, b$con_by), st)

  build3 <- function(o) {
    table_stack(
      b$cat_one("default"),
      b$con_one("default"),
      b$cat_w("default"),
      output = o
    )
  }
  .sd_expect_engines(
    build3,
    list(b$cat_one, b$con_one, b$cat_w),
    build3("default")
  )
})

test_that("a survey panel has the cells of its table in every engine", {
  skip_on_cran()
  b <- .sd_svy_builders()
  build <- function(o) {
    table_stack(A = b$csvy("default"), B = b$ksvy("default"), output = o)
  }
  .sd_expect_engines(build, list(b$csvy, b$ksvy), build("default"))
})

test_that("the console body of a panel is the body its table prints", {
  skip_on_cran()
  b <- .sd_builders()
  tabs <- list(b$cat_by("default"), b$con_one("default"))
  st <- table_stack(A = tabs[[1L]], B = tabs[[2L]])
  own <- attr(st, "panel_rows")
  for (k in seq_along(tabs)) {
    alone <- .sd_cells(as.data.frame(spicy:::.stack_desc_adapter(tabs[[k]])))
    got <- .sd_cells(.sd_shown(st))[own[[k]], seq_len(ncol(alone))]
    rownames(got) <- NULL
    expect_equal(got, alone, info = sprintf("panel %d", k))
  }
  # The adapter reads the cells the table prints.
  shown <- .sd_cells(attr(tabs[[1L]], "display_df"))
  expect_equal(
    .sd_cells(as.data.frame(spicy:::.stack_desc_adapter(tabs[[1L]]))),
    shown
  )
})

# An Excel sheet: its grid of values, and the type, number format and
# horizontal alignment of a cell as the file stores them.
.sd_xl_read <- function(path) {
  wb <- openxlsx2::wb_load(path)
  m <- as.matrix(openxlsx2::wb_to_df(wb, col_names = FALSE))
  storage.mode(m) <- "character"
  m[is.na(m)] <- ""
  cc <- wb$worksheets[[1L]]$sheet_data$cc
  xfs <- wb$styles_mgr$styles$cellXfs
  fmts <- wb$styles_mgr$styles$numFmts
  xf_of <- function(ref) {
    s <- cc$c_s[cc$r == ref]
    if (length(s) == 0L || is.na(s[1L]) || !nzchar(s[1L])) {
      return(NA_character_)
    }
    xfs[[as.integer(s[1L]) + 1L]]
  }
  type <- function(ref) {
    t <- cc$c_t[cc$r == ref]
    if (length(t) == 0L) {
      return(NA_character_)
    }
    if (is.na(t[1L]) || !nzchar(t[1L])) {
      return("number")
    }
    switch(
      t[1L],
      inlineStr = "text",
      e = "error",
      str = "text",
      s = "text",
      "number"
    )
  }
  numfmt <- function(ref) {
    xf <- xf_of(ref)
    if (is.na(xf) || !grepl("numFmtId", xf, fixed = TRUE)) {
      return(xf)
    }
    id <- sub(".*numFmtId=\"([0-9]+)\".*", "\\1", xf)
    hit <- grep(paste0("numFmtId=\"", id, "\""), fmts, value = TRUE)
    if (length(hit) == 0L) {
      return(paste0("builtin ", id))
    }
    sub(".*formatCode=\"([^\"]*)\".*", "\\1", hit[1L])
  }
  halign <- function(ref) {
    xf <- xf_of(ref)
    if (is.na(xf) || !grepl("horizontal=", xf, fixed = TRUE)) {
      return(NA_character_)
    }
    sub(".*horizontal=\"([a-z]+)\".*", "\\1", xf)
  }
  list(grid = m, type = type, numfmt = numfmt, halign = halign)
}

# The rows of a panel in the sheet of the stack, and those of its table
# in its own sheet: the panel opens on the row of its label, its table on
# the row of its first label.
.sd_xl_rows <- function(xs, st, k, xk, tab) {
  sec <- attr(st, "section_rows")[[k]]
  own <- attr(st, "panel_rows")[[k]]
  at <- which(trimws(xs$grid[, 1L]) == trimws(st[[1L]][sec]))
  first <- trimws(as.character(spicy:::.stack_desc_adapter(tab)[[1L]][1L]))
  at_k <- which(trimws(xk$grid[, 1L]) == first)[1L]
  list(
    st = as.integer(rownames(xs$grid)[at]) - sec + own,
    alone = as.integer(rownames(xk$grid)[at_k]) - 1L + seq_along(own)
  )
}

# Excel, cell for cell: the value, the type, the number format and the
# alignment of every cell of each panel against its table written alone.
.sd_expect_excel <- function(build_st, builds) {
  st <- suppressWarnings(build_st("default"))
  p <- withr::local_tempfile(fileext = ".xlsx")
  suppressWarnings(build_st("excel", excel_path = p))
  xs <- .sd_xl_read(p)
  for (k in seq_along(builds)) {
    info <- sprintf("excel, panel %d", k)
    tab <- suppressWarnings(builds[[k]]("default"))
    pk <- withr::local_tempfile(fileext = ".xlsx")
    suppressWarnings(builds[[k]]("excel", excel_path = pk))
    xk <- .sd_xl_read(pk)
    r <- .sd_xl_rows(xs, st, k, xk, tab)
    expect_length(r$st, length(r$alone))
    cols <- colnames(xk$grid)
    expect_true(ncol(xs$grid) >= length(cols), info = info)
    expect_identical(
      unname(xs$grid[as.character(r$st), seq_along(cols), drop = FALSE]),
      unname(xk$grid[as.character(r$alone), , drop = FALSE]),
      info = info
    )
    refs <- function(rows) {
      as.vector(t(outer(rows, cols, function(rw, cl) paste0(cl, rw))))
    }
    for (what in c("type", "numfmt", "halign")) {
      expect_identical(
        unname(vapply(refs(r$st), xs[[what]], character(1))),
        unname(vapply(refs(r$alone), xk[[what]], character(1))),
        info = paste(info, what)
      )
    }
  }
}

test_that("Excel writes the cells of each panel as its table writes them", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  b <- .sd_builders()
  # The interval of the association measure in bound columns, the levels
  # under the stronger indent of the sheet.
  .sd_expect_excel(
    function(o, ...) {
      table_stack(
        A = b$cat_by("default"),
        B = b$con_by("default"),
        output = o,
        ...
      )
    },
    list(b$cat_by, b$con_by)
  )
  .sd_expect_excel(
    function(o, ...) {
      table_stack(
        A = b$cat_one("default"),
        B = b$cat_w("default"),
        output = o,
        ...
      )
    },
    list(b$cat_one, b$cat_w)
  )
  s <- .sd_svy_builders()
  .sd_expect_excel(
    function(o, ...) {
      table_stack(A = s$csvy("default"), B = s$ksvy("default"), output = o, ...)
    },
    list(s$csvy, s$ksvy)
  )
})

# What a call with `output = "clipboard"` writes, through the mock the
# other tests use: never the real clipboard.
.sd_clip_rows <- function(f) {
  txt <- NULL
  testthat::with_mocked_bindings(
    suppressMessages(suppressWarnings(f("clipboard"))),
    clipr_available = function(...) TRUE,
    write_clip = function(x, ...) {
      txt <<- x
      invisible(NULL)
    },
    .package = "clipr"
  )
  txt <- paste(txt, collapse = "\n")
  strsplit(strsplit(txt, "\n", fixed = TRUE)[[1L]], "\t", fixed = TRUE)
}

test_that("the clipboard holds the cells each table copies alone", {
  skip_on_cran()
  skip_if_not_installed("clipr")
  b <- .sd_builders()
  build <- function(o, ...) {
    table_stack(
      A = b$cat_by("default"),
      B = b$con_by("default"),
      output = o,
      ...
    )
  }
  st <- build("default")
  rs <- .sd_clip_rows(build)
  first <- vapply(rs, function(r) if (length(r)) r[[1L]] else "", "")
  sec <- attr(st, "section_rows")
  own <- attr(st, "panel_rows")
  for (k in 1:2) {
    f <- list(b$cat_by, b$con_by)[[k]]
    rk <- .sd_clip_rows(f)
    first_k <- vapply(rk, function(r) if (length(r)) r[[1L]] else "", "")
    lab <- trimws(as.character(spicy:::.stack_desc_adapter(f("default"))[[1L]][
      1L
    ]))
    at <- which(trimws(first) == trimws(st[[1L]][sec[[k]]]))
    at_k <- which(trimws(first_k) == lab)[1L]
    expect_length(at, 1L)
    for (i in seq_along(own[[k]])) {
      want <- rk[[at_k + i - 1L]]
      got <- rs[[at + own[[k]][[i]] - sec[[k]]]]
      got <- c(got, rep("", max(0L, length(want) - length(got))))
      expect_identical(
        got[seq_along(want)],
        want,
        info = sprintf("panel %d, row %d", k, i)
      )
    }
  }
})

test_that("Word writes the cells of a descriptive panel", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable", "0.9.10")
  b <- .sd_builders()
  rows <- function(f) {
    p <- withr::local_tempfile(fileext = ".docx", .local_envir = parent.frame())
    f("word", word_path = p)
    s <- officer::docx_summary(officer::read_docx(p))
    cells <- s[s$content_type == "table cell", , drop = FALSE]
    lapply(split(cells, cells$row_id), function(r) {
      .sd_norm(r$text[order(r$cell_id)])
    })
  }
  build <- function(o, ...) {
    table_stack(
      A = b$cat_by("default"),
      B = b$con_by("default"),
      output = o,
      ...
    )
  }
  st <- build("default")
  rs <- rows(build)
  first <- vapply(rs, `[`, "", 1L)
  sec <- attr(st, "section_rows")
  own <- attr(st, "panel_rows")
  for (k in 1:2) {
    f <- list(b$cat_by, b$con_by)[[k]]
    rk <- rows(f)
    lab <- .sd_norm(spicy:::.stack_desc_adapter(f("default"))[[1L]][1L])
    at <- which(first == .sd_norm(st[[1L]][sec[[k]]]))
    at_k <- which(vapply(rk, `[`, "", 1L) == lab)[1L]
    expect_length(at, 1L)
    for (i in seq_along(own[[k]])) {
      want <- rk[[at_k + i - 1L]]
      got <- rs[[at + own[[k]][[i]] - sec[[k]]]]
      got <- c(got, rep("", max(0L, length(want) - length(got))))
      expect_identical(
        got[seq_along(want)],
        want,
        info = sprintf("panel %d", k)
      )
    }
  }
})

# ---- headers and stub --------------------------------------------------------

test_that("panels on one `by` share a header, others open with their own", {
  skip_on_cran()
  # Wide enough that no panel is split by width.
  withr::local_options(width = 200)
  d <- .sd_data()
  a <- table_categorical(d, smoking, by = sex)
  # Same columns under the same labels (the measure too: phi and phi).
  same <- table_stack(a, table_categorical(d, dentist_12m, by = sex))
  out <- capture.output(print(same))
  expect_identical(.sd_sex_headers(out), 1L)

  other <- table_stack(a, table_categorical(d, smoking, by = education))
  out <- capture.output(print(other))
  expect_true(any(grepl("Tertiary", out, fixed = TRUE)))
  expect_identical(.sd_sex_headers(out), 1L)

  d2 <- d
  d2$sex <- factor(d2$sex, levels = rev(levels(d2$sex)))
  reordered <- table_stack(a, table_categorical(d2, smoking, by = sex))
  out <- capture.output(print(reordered))
  expect_identical(.sd_sex_headers(out), 2L)
})

test_that("a panel without the p column opens with its own header", {
  skip_on_cran()
  # Wide enough that no panel is split by width.
  withr::local_options(width = 200)
  d <- .sd_data()
  st <- table_stack(
    table_categorical(d, smoking, by = sex),
    table_categorical(d, education, by = sex, p_value = FALSE)
  )
  out <- capture.output(print(st))
  expect_identical(.sd_sex_headers(out), 2L)
})

test_that("the Group column of continuous panels stays a stub", {
  skip_on_cran()
  b <- .sd_builders()
  st <- table_stack(A = b$con_by("default"), B = b$con_by("default"))
  expect_identical(as.integer(attr(st, "spicy_stub_cols")), 1:2)
  out <- capture.output(print(st))
  # Left-aligned: the group labels start in one column.
  at <- function(lab) {
    pattern <- paste0(" ", lab, " +[0-9]")
    unique(as.integer(regexpr(pattern, grep(pattern, out, value = TRUE))))
  }
  expect_identical(at("Female"), at("Male"))
  expect_false(any(grepl("p (%)", out, fixed = TRUE)))
  mixed <- table_stack(b$cat_by("default"), b$con_by("default"))
  expect_identical(as.integer(attr(mixed, "spicy_stub_cols")), 1L)
})

test_that("the groups are aligned as the table aligns them, engine by engine", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  d <- .sd_data()
  con <- function(o) table_continuous(d, c(age, bmi), by = sex, output = o)
  cat1 <- function(o) table_categorical(d, smoking, by = sex, output = o)
  same <- function(o) {
    table_stack(A = con("default"), B = con("default"), output = o)
  }
  mixed <- function(o) {
    table_stack(A = cat1("default"), B = con("default"), output = o)
  }

  # The table alone: its groups left, unpadded.
  expect_identical(con("gt")[["_boxhead"]]$column_align[[2L]], "left")
  expect_true(all(
    con("flextable")$body$styles$pars$text.align$data[, 2L] == "left"
  ))

  # Every panel holds the groups: the column is left, header included.
  st <- same("default")
  rows <- unlist(lapply(attr(st, "spicy_stub_cells"), `[[`, "rows"))
  body <- unlist(attr(st, "panel_rows"))
  g <- same("gt")
  expect_identical(g[["_boxhead"]]$column_align[[2L]], "left")
  expect_identical(
    g[["_data"]][[2L]][body],
    con("gt")[["_data"]][[2L]][c(1:4, 1:4)]
  )
  ft <- same("flextable")
  expect_true(all(ft$body$styles$pars$text.align$data[rows, 2L] == "left"))
  expect_true(all(ft$header$styles$pars$text.align$data[, 2L] == "left"))
  tt <- same("tinytable")
  expect_identical(
    tt@data[[2L]][body],
    c("Female", "Male", "Female", "Male")[c(1:4, 1:4)]
  )
  hit <- Filter(
    function(z) identical(z$align, "l") && 2L %in% z$j && !is.null(z$i),
    tt@lazy_style
  )
  expect_true(all(body %in% unlist(lapply(hit, `[[`, "i"))))

  # Under a categorical panel: only the cells of the continuous panel.
  st <- mixed("default")
  sc <- attr(st, "spicy_stub_cells")
  expect_length(sc, 1L)
  expect_identical(sc[[1L]]$cols, 2L)
  ft <- mixed("flextable")
  al <- ft$body$styles$pars$text.align$data[, 2L]
  expect_true(all(al[sc[[1L]]$rows] == "left"))
  expect_true(all(al[attr(st, "panel_rows")[[1L]]] == "center"))
  g <- mixed("gt")
  expect_identical(g[["_boxhead"]]$column_align[[2L]], "center")
  styled <- g[["_styles"]]
  styled <- styled[
    styled$locname == "data" &
      styled$colname %in% names(g[["_data"]])[2L] &
      vapply(
        styled$styles,
        function(z) grepl("left", paste(unlist(z), collapse = " ")),
        logical(1)
      ),
    ,
    drop = FALSE
  ]
  expect_setequal(intersect(styled$rownum, sc[[1L]]$rows), sc[[1L]]$rows)
})

test_that("the console keeps the groups left under a categorical panel", {
  skip_on_cran()
  withr::local_options(width = 200)
  d <- .sd_data()
  con <- table_continuous(d, c(age, bmi), by = sex)
  # The column where a group label starts, on the body lines that hold it
  # (the label followed by a number, not the header of a categorical).
  starts <- function(out, lab) {
    pattern <- paste0(" ", lab, " +[0-9]")
    unique(as.integer(regexpr(pattern, grep(pattern, out, value = TRUE))))
  }
  alone <- capture.output(print(con))
  expect_identical(starts(alone, "Female"), starts(alone, "Male"))
  for (st in list(
    table_stack(
      Categorical = table_categorical(d, smoking, by = sex),
      Continuous = con
    ),
    table_stack(A = con, B = con)
  )) {
    out <- capture.output(print(st))
    expect_length(starts(out, "Male"), 1L)
    expect_identical(starts(out, "Female"), starts(out, "Male"))
  }
  # A stack of regression tables has no such cells.
  f <- stats::lm(bmi ~ age, data = d)
  expect_length(
    attr(
      table_stack(table_regression(f), table_regression(f)),
      "spicy_stub_cells"
    ),
    0L
  )
})

# ---- notes -------------------------------------------------------------------

test_that("a weighted panel under an unweighted one says which is weighted", {
  skip_on_cran()
  d <- .sd_data()
  st <- table_stack(
    Unweighted = table_categorical(d, smoking, by = sex),
    Weighted = table_categorical(d, smoking, by = sex, weights = weight)
  )
  expect_identical(
    attr(st, "note"),
    nb(paste(
      "Note. Percentages are column percentages. P-value: Pearson chi-squared test.",
      "Unweighted: N = 1200: Female (n = 620), Male (n = 580).",
      paste(
        "Weighted: N = 1200 (unweighted): Female (n = 620), Male (n = 580).",
        "Statistics weighted by weight."
      ),
      sep = "\n"
    ))
  )
})

test_that("panels on different `by` keep their own sample sizes", {
  skip_on_cran()
  d <- .sd_data()
  st <- table_stack(
    Sex = table_categorical(d, smoking, by = sex),
    Education = table_categorical(d, smoking, by = education)
  )
  expect_identical(
    attr(st, "note"),
    nb(paste(
      paste(
        "Note. Percentages are column percentages.",
        "P-value: Pearson chi-squared test.",
        paste0("V = Cram", intToUtf8(0xE9L), "r's V.")
      ),
      "Sex: N = 1200: Female (n = 620), Male (n = 580).",
      paste(
        "Education: N = 1200: Lower secondary (n = 261), Upper secondary",
        "(n = 539), Tertiary (n = 400)."
      ),
      sep = "\n"
    ))
  )
})

test_that("each sentence of a panel carries its label", {
  skip_on_cran()
  d <- .sd_data()
  st <- table_stack(
    Categorical = table_categorical(
      d,
      c(smoking, education),
      by = sex,
      p_adjust = "holm"
    ),
    Continuous = table_continuous(d, c(age, bmi), by = sex)
  )
  note <- attr(st, "note")
  # Each panel writes its own sentences on one line, under its label
  # written once; the sentences both panels share open the note.
  lines <- strsplit(note, "\n", fixed = TRUE)[[1L]]
  expect_length(lines, 3L)
  expect_true(startsWith(lines[[2L]], "Categorical: "))
  expect_true(startsWith(lines[[3L]], "Continuous: "))
  expect_match(
    lines[[2L]],
    "P-values adjusted for 2 tests (Holm method).",
    fixed = TRUE
  )
  expect_match(lines[[1L]], nb("N = 1200"), fixed = TRUE)
  # The table alone keeps its sentence after that of its test.
  alone <- table_categorical(
    d,
    c(smoking, education),
    by = sex,
    p_adjust = "holm"
  )
  expect_match(
    attr(alone, "note"),
    "Pearson chi-squared test. Adjusted for 2 tests (Holm method).",
    fixed = TRUE
  )
  withr::with_options(list(spicy.language = "fr"), {
    fr <- table_stack(
      Categorical = table_categorical(
        d,
        c(smoking, education),
        by = sex,
        p_adjust = "holm"
      ),
      Continuous = table_continuous(d, c(age, bmi), by = sex)
    )
  })
  expect_match(
    attr(fr, "note"),
    nb(paste0(
      "Valeurs p ajust",
      intToUtf8(0xE9L),
      "es pour 2 tests (m",
      intToUtf8(0xE9L),
      "thode de Holm)."
    )),
    fixed = TRUE
  )
  expect_true(startsWith(
    strsplit(attr(fr, "note"), "\n", fixed = TRUE)[[1L]][[2L]],
    "Categorical\u00a0: "
  ))
  expect_match(
    lines[[2L]],
    paste0("Phi: smoking. Cram", intToUtf8(0xE9L), "r's V: education."),
    fixed = TRUE
  )
  expect_identical(
    lengths(regmatches(note, gregexpr("Categorical:", note, fixed = TRUE))),
    1L
  )
})

test_that("a sentence every panel carries is printed once", {
  skip_on_cran()
  d <- .sd_data()
  st <- table_stack(
    A = table_categorical(d, smoking, by = sex),
    B = table_continuous(d, age, by = sex)
  )
  note <- attr(st, "note")
  expect_identical(
    lengths(regmatches(note, gregexpr(nb("N = 1200"), note, fixed = TRUE))),
    1L
  )
  expect_match(note, "P-value: Pearson chi-squared test.", fixed = TRUE)
  expect_match(note, "\nA: ", fixed = TRUE)
  expect_match(note, "\nB: p-value: Welch t-test.", fixed = TRUE)
})

test_that("p-values adjusted by one method merge into one sentence", {
  skip_on_cran()
  d <- .sd_data()
  same <- table_stack(
    table_continuous(d, c(age, bmi), by = sex, p_adjust = "holm"),
    table_continuous(d, c(age, bmi), by = sex, p_adjust = "holm")
  )
  expect_match(
    attr(same, "note"),
    "P-values adjusted within each panel for 2 tests (Holm method).",
    fixed = TRUE
  )
  unequal <- table_stack(
    table_categorical(d, smoking, by = sex, p_adjust = "holm"),
    table_categorical(d, c(smoking, education), by = sex, p_adjust = "holm")
  )
  expect_match(
    attr(unequal, "note"),
    "P-values adjusted within each panel (Holm method), for 1 and 2 tests respectively.",
    fixed = TRUE
  )
  mixed <- table_stack(
    table_categorical(d, smoking, by = sex, p_adjust = "holm"),
    table_categorical(
      d,
      c(smoking, education),
      by = sex,
      p_adjust = "bonferroni"
    )
  )
  note <- attr(mixed, "note")
  expect_match(
    note,
    "Panel 1: p-value: Pearson chi-squared test. P-values adjusted for 1 test (Holm method).",
    fixed = TRUE
  )
  expect_match(
    note,
    "Panel 2: p-values: Pearson chi-squared test. P-values adjusted for 2 tests (Bonferroni method).",
    fixed = TRUE
  )
  expect_no_match(note, "within each panel", fixed = TRUE)

  one <- table_stack(
    table_categorical(d, c(smoking, education), by = sex, p_adjust = "holm"),
    table_continuous(d, age, by = sex)
  )
  expect_match(
    strsplit(attr(one, "note"), "\n", fixed = TRUE)[[1L]][[2L]],
    "^Panel 1: .*P-values adjusted for 2 tests \\(Holm method\\)\\."
  )
})

test_that("the per-panel adjustment is translated", {
  skip_on_cran()
  withr::local_options(spicy.language = "fr")
  d <- .sd_data()
  st <- table_stack(
    table_continuous(d, c(age, bmi), by = sex, p_adjust = "holm"),
    table_continuous(d, c(age, bmi), by = sex, p_adjust = "holm")
  )
  expect_match(
    attr(st, "note"),
    "dans chaque panneau pour 2 tests",
    fixed = TRUE
  )
})

test_that("note = FALSE, a typed note, note_add and note_source", {
  skip_on_cran()
  d <- .sd_data()
  st <- table_stack(
    table_categorical(d, smoking, by = sex),
    table_categorical(d, smoking, by = sex, note = FALSE),
    table_categorical(d, smoking, by = sex, note = "Typed.")
  )
  note <- attr(st, "note")
  expect_match(note, "Panel 3: Typed.", fixed = TRUE)
  expect_no_match(note, "Panel 2", fixed = TRUE)

  st <- table_stack(
    table_categorical(d, smoking, by = sex),
    note_add = "Added.",
    note_source = "Src."
  )
  expect_match(attr(st, "note"), "Added. Src.", fixed = TRUE)
})

# ---- refusals ----------------------------------------------------------------

test_that("a stack holds tables of one kind", {
  skip_on_cran()
  d <- .sd_data()
  expect_error(
    table_stack(
      table_categorical(d, smoking, by = sex),
      table_regression(stats::lm(bmi ~ age, data = d))
    ),
    "a stack holds tables of one kind",
    class = "spicy_stack_mismatch"
  )
})

test_that("descriptive panels built apart are refused", {
  skip_on_cran()
  d <- .sd_data()
  a <- table_categorical(d, smoking, by = sex)
  expect_error(
    table_stack(
      a,
      withr::with_options(
        list(spicy.language = "fr"),
        table_continuous(d, age, by = sex)
      )
    ),
    "language",
    class = "spicy_stack_mismatch"
  )
  expect_error(
    table_stack(a, table_continuous(d, age, by = sex, decimal_mark = ",")),
    "decimal mark",
    class = "spicy_stack_mismatch"
  )
  expect_error(
    table_stack(a, table_continuous(d, age, by = sex, align = "center")),
    "align",
    class = "spicy_stack_mismatch"
  )
  expect_error(
    table_stack(
      a,
      withr::with_options(
        list(spicy.style = spicy_style(abbreviations = "all")),
        table_continuous(d, age, by = sex)
      )
    ),
    "style",
    class = "spicy_stack_mismatch"
  )
})

test_that("the families that cannot be panels yet are refused", {
  skip_on_cran()
  d <- .sd_data()
  expect_error(
    table_stack(
      table_categorical(d, smoking, by = sex),
      table_outcome(d, bmi, select = sex)
    ),
    "not implemented yet",
    class = "spicy_not_implemented"
  )
})

test_that("a table that records no note parts is refused", {
  skip_on_cran()
  d <- .sd_data()
  a <- table_categorical(d, smoking, by = sex)
  b <- a
  attr(b, "spicy_note_parts") <- NULL
  expect_error(table_stack(a, b), "older spicy", class = "spicy_invalid_input")
  expect_error(
    table_stack(
      a,
      table_categorical(d, smoking, by = sex, output = "data.frame")
    ),
    "not a spicy table",
    class = "spicy_invalid_input"
  )
})

# ---- inputs and outputs ------------------------------------------------------

test_that("unusual inputs stack as their tables print", {
  skip_on_cran()
  d <- .sd_data()
  d$ord <- factor(d$education, ordered = TRUE)
  d$sex_empty <- factor(d$sex, levels = c(levels(d$sex), "Other"))
  tabs <- list(
    table_categorical(tibble::as_tibble(d), ord, by = sex),
    table_categorical(d, smoking, by = sex_empty),
    table_categorical(d, smoking, by = sex, drop_na = TRUE),
    table_continuous(d, age)
  )
  st <- do.call(table_stack, tabs)
  own <- attr(st, "panel_rows")
  for (k in seq_along(tabs)) {
    alone <- .sd_cells(as.data.frame(spicy:::.stack_desc_adapter(tabs[[k]])))
    got <- .sd_cells(.sd_shown(st))[own[[k]], seq_len(ncol(alone))]
    rownames(got) <- NULL
    expect_equal(got, alone, info = sprintf("panel %d", k))
  }
  one <- table_stack(Only = tabs[[1L]])
  expect_identical(names(attr(one, "panels")), "Only")
})

test_that("the data frame, long, tidy and glance outputs carry a panel column", {
  skip_on_cran()
  b <- .sd_builders()
  build <- function(o) {
    table_stack(A = b$cat_by("default"), B = b$con_by("default"), output = o)
  }
  for (o in c("data.frame", "long")) {
    out <- build(o)
    expect_identical(names(out)[1L], "panel", info = o)
    expect_setequal(unique(out$panel), c("A", "B"))
  }
  st <- build("default")
  expect_identical(names(as_structured(st)), c("A", "B"))
  skip_if_not_installed("broom")
  expect_identical(unique(broom::tidy(st)$panel), c("A", "B"))
  expect_identical(unique(broom::glance(st)$panel), c("A", "B"))
})

# ---- corrections after the audit ---------------------------------------------

test_that("a descriptive table whose rows were changed is refused", {
  skip_on_cran()
  d <- .sd_data()
  a <- table_categorical(d, c(smoking, education), by = sex)
  k <- table_continuous(d, c(age, bmi), by = sex)
  expect_error(
    table_stack(A = a, B = a[-(1:2), ]),
    "Table 2 was modified after it was built",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_stack(A = k, B = k[1:2, ]),
    "Rebuild it with `table_continuous()`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # The rows of a regression table are guarded by the same message.
  r <- table_regression(stats::lm(bmi ~ age + sex, data = d))
  expect_error(
    table_stack(A = r, B = r[-1L, ]),
    "Table 2 was modified after it was built",
    class = "spicy_invalid_input"
  )
})

test_that("NULL and spicy objects that are not tables are named", {
  skip_on_cran()
  d <- .sd_data()
  a <- table_categorical(d, smoking, by = sex)
  expect_error(
    table_stack(A = a, B = NULL),
    "Panel `B` (table 2) is `NULL`.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_stack(a, NULL),
    "Table 2 is `NULL`.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  others <- list(
    "a frequency table of `freq()`" = freq(d, smoking),
    "a cross-table of `cross_tab()`" = cross_tab(d, smoking, sex),
    "a codebook of `code_book()`" = code_book(d[1:3])
  )
  for (what in names(others)) {
    err <- expect_error(
      table_stack(a, others[[what]]),
      paste0("Table 2 is ", what, ", which cannot be a panel."),
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
    expect_match(conditionMessage(err), "table_categorical()", fixed = TRUE)
    expect_no_match(conditionMessage(err), "output = \"default\"", fixed = TRUE)
  }
  # The advice on `output` stays for a plain data frame.
  expect_error(
    table_stack(a, data.frame(x = 1)),
    "output = \"default\"",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("the console heads the groups in full under a header-n style", {
  skip_on_cran()
  d <- .sd_data()
  for (sty in c("jama", "lancet")) {
    a <- table_categorical(d, smoking, by = sex, style = sty)
    k <- table_continuous(d, bmi, by = sex, style = sty)
    # The n of a header is spaced by no-break spaces.
    alone <- gsub(.sd_nbsp, " ", capture.output(print(a)), fixed = TRUE)
    st <- table_stack(A = a, B = k)
    for (w in c(200L, 70L)) {
      withr::local_options(width = w)
      out <- gsub(.sd_nbsp, " ", capture.output(print(st)), fixed = TRUE)
      for (g in c("Female (n = 620)", "Male (n = 580)")) {
        expect_true(any(grepl(g, alone, fixed = TRUE)), info = sty)
        expect_true(
          any(grepl(g, out, fixed = TRUE)),
          info = sprintf("%s, width %d: %s", sty, w, g)
        )
      }
      expect_false(
        any(grepl(intToUtf8(0x2026L), out, fixed = TRUE)),
        info = sprintf("%s, width %d", sty, w)
      )
    }
  }
})

test_that("a descriptive stack writes its sheet under Descriptives", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  b <- .sd_builders()
  p <- withr::local_tempfile(fileext = ".xlsx")
  table_stack(
    A = b$cat_by("default"),
    B = b$con_by("default"),
    output = "excel",
    excel_path = p
  )
  expect_identical(openxlsx2::wb_load(p)$sheet_names, "Descriptives")
  # Appended next to the sheet of a table alone, under a name of its own.
  b$cat_one("excel", excel_path = p, excel_sheet = "Alone")
  table_stack(
    A = b$cat_by("default"),
    B = b$con_by("default"),
    output = "excel",
    excel_path = p,
    excel_sheet = "Stack",
    excel_append = TRUE
  )
  sheets <- openxlsx2::wb_load(p)$sheet_names
  expect_true("Stack" %in% sheets)
  expect_true("Alone" %in% sheets)
  got <- openxlsx2::read_xlsx(p, sheet = "Stack", col_names = FALSE)
  cells <- unlist(got, use.names = FALSE)
  expect_true(any(grepl("^A:?$", cells)))
  expect_true(any(grepl("^B:?$", cells)))
})

test_that("a stack written to a file holds one note and every panel", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  b <- .sd_builders()
  for (ext in c(".html", ".tex", ".typ")) {
    p <- withr::local_tempfile(fileext = ext)
    res <- table_stack(
      Alpha = b$cat_by("default"),
      Beta = b$con_by("default"),
      file = p
    )
    expect_identical(res, p)
    txt <- paste(
      readLines(p, warn = FALSE, encoding = "UTF-8"),
      collapse = "\n"
    )
    for (lab in c("Alpha", "Beta")) {
      expect_match(txt, lab, fixed = TRUE, info = ext)
    }
    expect_identical(
      lengths(gregexpr("column percentages", txt, fixed = TRUE)),
      1L,
      info = ext
    )
  }
})

test_that("tidy() and glance() hold each panel's own rows", {
  skip_on_cran()
  skip_if_not_installed("broom")
  b <- .sd_builders()
  tabs <- list(A = b$cat_by("default"), B = b$con_by("default"))
  st <- do.call(table_stack, tabs)
  for (f in c("tidy", "glance")) {
    fun <- getExportedValue("broom", f)
    got <- fun(st)
    for (p in names(tabs)) {
      alone <- as.data.frame(fun(tabs[[p]]))
      mine <- as.data.frame(got[got$panel == p, names(alone), drop = FALSE])
      rownames(mine) <- NULL
      rownames(alone) <- NULL
      # The note of the stack is that of the stack, compared elsewhere.
      attr(mine, "note") <- NULL
      expect_equal(mine, alone, info = paste(f, p))
    }
  }
})

test_that("a survey stack with unequal numbers of tests names them", {
  skip_on_cran()
  b <- .sd_svy_builders()
  des <- .sd_design()
  st <- table_stack(
    b$ksvy("default"),
    table_continuous_svy(des, api00, by = sch.wide, p_adjust = "holm")
  )
  expect_match(
    attr(st, "note"),
    "P-values adjusted within each panel (Holm method), for 2 and 1 tests respectively.",
    fixed = TRUE
  )
})

test_that("a label ending with a colon keeps one colon in the note", {
  skip_on_cran()
  d <- .sd_data()
  st <- table_stack(
    "Smoking:" = table_categorical(d, smoking, by = sex),
    "BMI: men and women :" = table_continuous(d, bmi, by = sex)
  )
  note <- attr(st, "note")
  expect_match(note, "Smoking: Percentages are column", fixed = TRUE)
  expect_match(note, "BMI: men and women: missing values", fixed = TRUE)
  expect_no_match(note, "::", fixed = TRUE)
  expect_no_match(note, " :", fixed = TRUE)
})
