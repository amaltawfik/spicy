# Parity of the flextable engine with the console, on the residuals
# the audit left once the structured contract was repaired:
#
#   * the header -- a table without a CI column emitted a wholly empty
#     row of column labels under its spanners, and the rules landed a
#     row below where the console draws them (HTML and .docx alike,
#     since `output_word()` builds on `output_flextable()`);
#   * the spanner runs -- neighboring models sharing a label were
#     merged into ONE header cell straddling the model boundary: two
#     CI pairs became a single 4-wide "95% CI", two "B" a single
#     2-wide "B";
#   * the separators -- only the first rule the console draws between
#     blocks reached the table, so a `Thresholds:` block opened
#     without one;
#   * the title of the descriptive families, which reached the .docx
#     but not the HTML;
#   * the indentation of a level row in the descriptive families,
#     which was applied twice (indent string + engine padding).
#
# Oracles are the console rendering / attributes of the same object;
# the evidence is the rendered HTML (what `print()` hands the viewer)
# and, for the Word cross-check, the file read back with
# `officer::docx_summary()`.

.pf_data <- function() {
  d <- as.data.frame(sochealth)
  d$educ <- factor(as.character(d$education), levels = levels(d$education))
  d$srh <- d$self_rated_health
  d
}

# The rendered HTML of a spicy flextable, before note post-processing.
.pf_html <- function(ft) {
  class(ft) <- setdiff(class(ft), "spicy_flextable")
  as.character(flextable::htmltools_value(x = ft))
}

# One string per <thead> row; each cell as "[label]", a spanning cell
# as "[label x<colspan>]".
.pf_thead <- function(html) {
  inner <- sub("</thead>.*$", "", sub("^.*<thead>", "", html))
  trs <- regmatches(inner, gregexpr("<tr[^>]*>.*?</tr>", inner))[[1L]]
  vapply(
    trs,
    function(tr) {
      cells <- regmatches(tr, gregexpr("<t[hd][^>]*>.*?</t[hd]>", tr))[[1L]]
      paste0(
        vapply(
          cells,
          function(cell) {
            cs <- regmatches(cell, regexpr("colspan=\"[0-9]+\"", cell))
            n <- if (length(cs)) as.integer(gsub("\\D", "", cs)) else 1L
            txt <- gsub("<[^>]*>", "", cell)
            txt <- gsub("&nbsp;|\u00A0|\u2007", " ", txt)
            paste0("[", trimws(txt), if (n > 1L) paste0(" x", n) else "", "]")
          },
          character(1),
          USE.NAMES = FALSE
        ),
        collapse = ""
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}

.pf_caption <- function(html) {
  m <- regmatches(html, regexpr("<caption[^>]*>.*?</caption>", html))
  if (!length(m)) NA_character_ else trimws(gsub("<[^>]*>", "", m))
}

# Bottom-border width of every body row, read on the first column.
.pf_body_rules <- function(ft) {
  as.numeric(ft$body$styles$cells$border.width.bottom$data[, 1L])
}


# ---- header structure -----------------------------------------------------

test_that("a table with no CI column rules its header like one with", {
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pf_data()
  m1 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  m2 <- stats::glm(
    dentist_12m ~ age + sex,
    data = d,
    family = stats::binomial()
  )
  rows <- .pf_thead(.pf_html(table_regression(
    list(OLS = m1, Logistic = m2),
    show_columns = c("b", "se", "p"),
    output = "flextable"
  )))
  # Two header rows, as in the console: model names, then column
  # labels. The third, wholly empty row is the defect this pins.
  expect_length(rows, 2L)
  expect_identical(rows[1L], "[][OLS x3][Logistic x3]")
  expect_identical(rows[2L], "[Variable][B][SE][p][B][SE][p]")
  expect_false(any(grepl("^(\\[\\])+$", rows)))
})

test_that("a single-model table with no CI has one header row", {
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pf_data()
  m1 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  rows <- .pf_thead(.pf_html(table_regression(
    m1,
    show_columns = c("b", "se", "p"),
    output = "flextable"
  )))
  expect_length(rows, 1L)
  expect_identical(rows[1L], "[Variable][B][SE][p]")
})

test_that("the CI header keeps its spanner row and its LL/UL row", {
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pf_data()
  m1 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  rows <- .pf_thead(.pf_html(table_regression(
    m1,
    show_columns = c("b", "ci", "p"),
    output = "flextable"
  )))
  expect_length(rows, 2L)
  # A label of one line sits on the bottom row, with "LL" and "UL".
  expect_identical(rows[1L], "[][][95% CI x2][]")
  expect_identical(rows[2L], "[Variable][B][LL][UL][p]")
  # Multi-model: the model row sits on top of those two.
  m2 <- stats::lm(wellbeing_score ~ age + educ, data = d)
  rows2 <- .pf_thead(.pf_html(table_regression(
    list(M1 = m1, M2 = m2),
    show_columns = c("b", "ci", "p"),
    output = "flextable"
  )))
  expect_length(rows2, 3L)
  expect_identical(rows2[1L], "[][M1 x4][M2 x4]")
  expect_identical(rows2[3L], "[Variable][B][LL][UL][p][B][LL][UL][p]")
})

test_that("the CI spanner is a real merge, in the object and the .docx", {
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  ft <- table_regression(
    stats::lm(mpg ~ wt + hp, data = mtcars),
    output = "flextable"
  )
  # "95% CI" spans LL and UL (2 then 0); every other cell is its own.
  expect_equal(ft$header$spans$rows[1L, ], c(1, 1, 1, 2, 0, 1))
  expect_equal(ft$header$spans$rows[2L, ], rep(1, 6L))
  # A fixed layout, so the .docx carries the column grid that LibreOffice
  # needs to place the spanner (Word reads the spans without it).
  expect_identical(ft$properties$layout, "fixed")
  path <- withr::local_tempfile(fileext = ".docx")
  flextable::save_as_docx(ft, path = path)
  xml <- paste(
    readLines(unz(path, "word/document.xml"), warn = FALSE, encoding = "UTF-8"),
    collapse = ""
  )
  head_row <- regmatches(xml, regexpr("<w:tr>.*?</w:tr>", xml))
  cells <- regmatches(head_row, gregexpr("<w:tc>.*?</w:tc>", head_row))[[1L]]
  expect_length(cells, 5L)
  expect_match(cells[[4L]], "<w:gridSpan w:val=\"2\"/>", fixed = TRUE)
  expect_match(cells[[4L]], "95% CI", fixed = TRUE)
  expect_false(any(grepl("gridSpan", cells[-4L], fixed = TRUE)))
  grid <- regmatches(xml, regexpr("<w:tblGrid>.*?</w:tblGrid>", xml))
  expect_length(grid, 1L)
  expect_length(gregexpr("<w:gridCol", grid, fixed = TRUE)[[1L]], 6L)
})

test_that("a header cell never straddles two models", {
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pf_data()
  m1 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  m2 <- stats::lm(wellbeing_score ~ age + educ, data = d)
  # Two CI pairs: one "95% CI" each, never a single 4-wide cell.
  rows <- .pf_thead(.pf_html(table_regression(
    list(M1 = m1, M2 = m2),
    show_columns = "ci",
    output = "flextable"
  )))
  expect_identical(rows[2L], "[][95% CI x2][95% CI x2]")
  expect_false(grepl("95% CI x4", rows[2L], fixed = TRUE))
  # Same for a shared 1-wide label.
  rows_b <- .pf_thead(.pf_html(table_regression(
    list(M1 = m1, M2 = m2),
    show_columns = "b",
    output = "flextable"
  )))
  expect_identical(rows_b[2L], "[Variable][B][B]")
})


# ---- separators -----------------------------------------------------------

test_that("every console separator is drawn, not only the first", {
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("MASS")
  d <- .pf_data()
  fit <- MASS::polr(srh ~ age + sex, data = d, Hess = TRUE)
  tbl <- table_regression(fit)
  group_sep <- as.integer(attr(tbl, "group_sep_rows"))
  section_sep <- as.integer(attr(tbl, "section_sep_rows"))
  expect_true(length(group_sep) == 1L && length(section_sep) == 1L)
  w <- .pf_body_rules(table_regression(fit, output = "flextable"))
  # A light rule closes the row ABOVE each separator: the one that
  # opens the Thresholds block and the one that opens the fit stats.
  expect_equal(w[section_sep - 1L], 0.5)
  expect_equal(w[group_sep - 1L], 0.5)
  expect_equal(sum(w == 0.5), 2L)
})

test_that("a one-way continuous table draws no inter-variable rule", {
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pf_data()
  # Decision 37: a one-way block is a single row, so the rule between
  # blocks carries no information and is drawn nowhere -- the engines
  # follow the console. A by-group table keeps it.
  w_ow <- .pf_body_rules(table_continuous(
    d,
    c(age, wellbeing_score),
    output = "flextable"
  ))
  expect_equal(sum(w_ow == 0.5), 0L)
  w_bg <- .pf_body_rules(table_continuous(
    d,
    c(age, wellbeing_score),
    by = sex,
    output = "flextable"
  ))
  expect_equal(sum(w_bg == 0.5), 1L)
})

test_that("the survey twin follows the same one-way rule policy", {
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  des <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = apiclus1,
    fpc = ~fpc
  )
  w_ow <- .pf_body_rules(table_continuous_svy(
    des,
    select = c(api00, api99),
    output = "flextable"
  ))
  expect_equal(sum(w_ow == 0.5), 0L)
  w_bg <- .pf_body_rules(table_continuous_svy(
    des,
    select = c(api00, api99),
    by = stype,
    output = "flextable"
  ))
  expect_true(sum(w_bg == 0.5) >= 1L)
})


# ---- captions -------------------------------------------------------------

test_that("the descriptive families carry their title as an HTML caption", {
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pf_data()
  expect_identical(
    .pf_caption(.pf_html(table_categorical(
      d,
      select = c("sex", "smoking"),
      output = "flextable"
    ))),
    "Categorical table"
  )
  expect_identical(
    .pf_caption(.pf_html(table_categorical(
      d,
      select = c("srh", "smoking"),
      by = "sex",
      output = "flextable"
    ))),
    "Categorical table by sex"
  )
  expect_identical(
    .pf_caption(.pf_html(table_continuous(
      d,
      select = c("age", "bmi"),
      by = "sex",
      output = "flextable"
    ))),
    # Decision 4 (2026-08-13): the by table states its grouping
    # variable, as `labels` names it.
    "Descriptive statistics by sex"
  )
  expect_identical(
    .pf_caption(.pf_html(table_continuous_lm(
      d,
      select = c("wellbeing_score", "bmi"),
      by = "education",
      labels = TRUE,
      output = "flextable"
    ))),
    "Continuous outcomes by Highest education level"
  )
  expect_identical(
    .pf_caption(.pf_html(table_battery(
      d,
      select = c("life_sat_health", "life_sat_work"),
      by = "sex",
      output = "flextable"
    ))),
    "Item battery by sex"
  )
})

test_that("every flextable scrolls within its frame in HTML", {
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pf_data()
  m1 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  m2 <- stats::lm(wellbeing_score ~ age + sex + bmi, data = d)
  fts <- list(
    table_regression(list(m1, m2), output = "flextable"),
    table_regression(list(m1, m2), note = FALSE, output = "flextable"),
    table_stack(
      A = table_regression(m1),
      B = table_regression(m2),
      output = "flextable"
    ),
    table_categorical(d, select = c("sex", "smoking"), output = "flextable"),
    table_categorical(d, select = "smoking", by = "sex", output = "flextable"),
    table_continuous(d, select = c("age", "bmi"), output = "flextable"),
    table_continuous(d, select = "age", by = "sex", output = "flextable"),
    table_continuous_lm(
      d,
      select = "bmi",
      by = "education",
      output = "flextable"
    ),
    table_battery(
      d,
      select = c("life_sat_health", "life_sat_work"),
      output = "flextable"
    )
  )
  for (ft in fts) {
    expect_identical(ft$properties$opts_html$scroll, list())
    # The box of the displayed table, after spicy's own HTML pass.
    html <- as.character(knitr::knit_print(ft))
    expect_match(
      html,
      "<div class=\"tabwid\" style=\"overflow-x:auto;width:100%;\">",
      fixed = TRUE
    )
  }
  # The layout the builders chose is kept.
  expect_identical(fts[[1L]]$properties$layout, "fixed")
})

test_that("a flextable without the scroll option is returned as built", {
  skip_if_not_installed("flextable", "0.9.10")
  ft <- flextable::flextable(head(datasets::cars))
  # A flextable older than 0.8.3 does not know `opts_html$scroll`.
  real <- flextable::set_table_properties
  local_mocked_bindings(
    set_table_properties = function(x, ..., opts_html = list()) {
      if (!is.null(opts_html$scroll)) {
        stop("unused argument (scroll)")
      }
      real(x, ..., opts_html = opts_html)
    },
    .package = "flextable"
  )
  expect_identical(.spicy_ft_html_frame(ft), ft)
  d <- .pf_data()
  out <- table_categorical(d, select = "smoking", output = "flextable")
  expect_s3_class(out, "spicy_flextable")
  expect_null(out$properties$opts_html$scroll)
})

test_that("the caption is the title the console prints, in the table font", {
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pf_data()
  m1 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  html <- .pf_html(table_regression(m1, output = "flextable"))
  expect_identical(.pf_caption(html), "Linear regression: wellbeing_score")
  # A table asked for no title carries no caption at all.
  expect_true(is.na(.pf_caption(.pf_html(table_regression(
    m1,
    title = FALSE,
    output = "flextable"
  )))))
})


# ---- indentation ----------------------------------------------------------

test_that("descriptive level rows are indented once, by the engine", {
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pf_data()
  for (ft in list(
    table_categorical(d, select = c("sex", "smoking"), output = "flextable"),
    table_categorical(
      d,
      select = c("srh", "smoking"),
      by = "sex",
      output = "flextable"
    )
  )) {
    labels <- ft$body$dataset[[1L]]
    pad <- as.numeric(ft$body$styles$pars$padding.left$data[, 1L])
    level <- pad > 5
    expect_true(any(level))
    # The engine's padding carries the indent; the cell text does not.
    expect_false(any(grepl("^[ \t]", labels)))
    # The padding of a level row of a regression or a stacked panel.
    expect_true(all(pad[level] == 20))
  }
})


# ---- HTML post-processing -------------------------------------------------

test_that("the letters of the legend are superscripts in the HTML note", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  fit <- stats::glm(am ~ wt + hp, data = mtcars, family = binomial)
  ft <- table_regression(
    fit,
    stars = c(a = 0.001, b = 0.01, c = 0.05),
    output = "flextable"
  )
  expect_identical(attr(ft, "spicy_letters"), c("a", "b", "c"))
  html <- .spicy_ft_html_postprocess(
    .pf_html(ft),
    attr(ft, "spicy_note"),
    attr(ft, "spicy_note_lead"),
    attr(ft, "spicy_letters")
  )
  note <- regmatches(html, regexpr("spicy-ft-note.*", html))
  expect_match(note, "<sup>a</sup> p", fixed = TRUE)
  expect_match(note, "<sup>c</sup> p", fixed = TRUE)
  # Without letters, the note is written as it comes.
  plain <- .spicy_ft_html_postprocess("<table></table>", "a p < .001.")
  expect_no_match(plain, "<sup>", fixed = TRUE)
})

test_that("the header CSS cannot erase the rule of a single header row", {
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pf_data()
  m1 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  ft <- table_regression(
    m1,
    show_columns = c("b", "se", "p"),
    output = "flextable"
  )
  html <- .spicy_ft_html_postprocess(.pf_html(ft), attr(ft, "spicy_note"))
  # This table's header IS a single row, so the rule that strips the
  # border under the first header row must not reach it.
  expect_length(.pf_thead(html), 1L)
  expect_false(grepl(
    "thead tr:first-child th { border-bottom: 0 none",
    html,
    fixed = TRUE
  ))
  expect_true(grepl(
    "thead tr:first-child:not(:last-child) th",
    html,
    fixed = TRUE
  ))
  expect_true(grepl(
    "thead tr:first-child:not(:last-child) th[colspan]",
    html,
    fixed = TRUE
  ))
})


# ---- the Word deliverable rides on the same builder -----------------------

test_that("no empty header row reaches the .docx either", {
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  d <- .pf_data()
  m1 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  m2 <- stats::glm(
    dentist_12m ~ age + sex,
    data = d,
    family = stats::binomial()
  )
  path <- tempfile(fileext = ".docx")
  table_regression(
    list(OLS = m1, Logistic = m2),
    show_columns = c("b", "se", "p"),
    output = "word",
    word_path = path
  )
  s <- officer::docx_summary(officer::read_docx(path))
  cells <- s[s$content_type == "table cell", ]
  rows <- lapply(
    split(cells, cells$row_id),
    function(r) trimws(r$text[order(r$cell_id)])
  )
  expect_false(any(vapply(rows, function(r) all(!nzchar(r)), logical(1))))
  # Word collapses the merged spanner cells, so the model row reads
  # as three cells: the empty one above "Variable", then one per model.
  expect_identical(rows[[1L]], c("", "OLS", "Logistic"))
  expect_identical(rows[[2L]], c("Variable", "B", "SE", "p", "B", "SE", "p"))
})
