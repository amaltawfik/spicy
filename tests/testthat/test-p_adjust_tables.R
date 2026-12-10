# p_adjust_tables(): one family of tests over several tables. The oracle
# is stats::p.adjust() on the raw p-values of the same tables built
# without adjustment, bound in the order of the calls.

.pat_data <- function() {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$am <- factor(d$am)
  d$vs <- factor(d$vs)
  d$gear <- factor(d$gear)
  d
}

# The one p-value of each test of a descriptive table's long output.
.pat_desc_p <- function(x, col = "p.value") {
  unname(tapply(x[[col]], x$variable, function(p) p[!is.na(p)][1])[
    unique(x$variable)
  ])
}

# The p-values of the coefficients' family of a regression table's long
# output: the B rows, intercept and reference levels out.
.pat_reg_p <- function(x, col = "p.value") {
  keep <- x$estimate_type == "B" & !x$is_intercept & !is.na(x$p.value)
  x[[col]][keep]
}

test_that("the family over the tables equals p.adjust() on the raw p-values", {
  skip_on_cran()
  d <- .pat_data()
  fit <- lm(mpg ~ wt + qsec + cyl, data = d)
  raw <- c(
    .pat_desc_p(table_continuous(
      d,
      c(mpg, hp, drat),
      by = am,
      output = "long"
    )),
    .pat_desc_p(table_categorical(d, c(cyl, gear), by = vs, output = "long")),
    .pat_reg_p(table_regression(fit, output = "long")),
    .pat_desc_p(table_continuous_lm(d, c(mpg, hp), by = vs, output = "long"))
  )
  expect_length(raw, 11L)
  for (method in setdiff(stats::p.adjust.methods, "none")) {
    res <- p_adjust_tables(
      a = table_continuous(d, c(mpg, hp, drat), by = am, output = "long"),
      b = table_categorical(d, c(cyl, gear), by = vs, output = "long"),
      c = table_regression(fit, output = "long"),
      e = table_continuous_lm(d, c(mpg, hp), by = vs, output = "long"),
      method = method
    )
    expect_named(res, c("a", "b", "c", "e"))
    got <- c(
      .pat_desc_p(res$a),
      .pat_desc_p(res$b),
      .pat_reg_p(res$c),
      .pat_desc_p(res$e)
    )
    expect_equal(got, stats::p.adjust(raw, method = method))
    # The raw values stay beside the adjusted ones.
    unadj <- c(
      .pat_desc_p(res$a, "p_unadjusted"),
      .pat_desc_p(res$b, "p_unadjusted"),
      .pat_reg_p(res$c, "p_unadjusted"),
      .pat_desc_p(res$e, "p_unadjusted")
    )
    expect_equal(unadj, raw)
  }
})

test_that("each note says the family, its tables and the method", {
  skip_on_cran()
  d <- .pat_data()
  fit <- lm(mpg ~ wt + qsec + cyl, data = d)
  res <- p_adjust_tables(
    ds = table_continuous(d, mpg, by = am),
    dc = table_categorical(d, c(cyl, gear), by = vs),
    rg = table_regression(fit, show_columns = c("b", "p", "p_adj"))
  )
  expect_match(
    attr(res$ds, "note"),
    "P-value: Welch t-test. Adjusted for 7 tests across 3 tables (Holm method).",
    fixed = TRUE
  )
  expect_match(
    attr(res$dc, "note"),
    "Adjusted for 7 tests across 3 tables (Holm method).",
    fixed = TRUE
  )
  expect_match(
    attr(res$rg, "note"),
    paste(
      "p adj.: p-values adjusted for 7 tests across 3 tables (Holm method).",
      "p: unadjusted p-values of the coefficients."
    ),
    fixed = TRUE
  )
  # The printed table carries the note it was built with.
  expect_true(any(grepl(
    "across 3 tables",
    capture.output(print(res$rg)),
    fixed = TRUE
  )))
  # The typed view gives the size of the whole family.
  expect_identical(as_structured(res$ds)$col_meta$p$p_adjust_m, 7L)
  meta <- as_structured(res$rg)$col_meta[["p adj."]]
  expect_identical(meta$p_adjust, "holm")
  expect_identical(meta$p_adjust_m, 7L)

  withr::local_options(spicy.language = "fr")
  fr <- p_adjust_tables(
    ds = table_continuous(d, mpg, by = am),
    dc = table_categorical(d, c(cyl, gear), by = vs, p_value = TRUE),
    rg = table_regression(lm(mpg ~ wt, data = d))
  )
  expect_match(
    attr(fr$ds, "note"),
    "Ajustée pour 4 tests sur 3 tableaux (méthode de Holm).",
    fixed = TRUE
  )
  expect_match(
    attr(fr$dc, "note"),
    "Ajustées pour 4 tests sur 3 tableaux (méthode de Holm).",
    fixed = TRUE
  )
  expect_match(
    attr(fr$rg, "note"),
    nb("Valeurs p ajustées pour 4 tests sur 3 tableaux (méthode de Holm)."),
    fixed = TRUE
  )
})

test_that("the AME p-values are a family of their own, a hidden one stays out", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- .pat_data()
  logit <- glm(vs ~ mpg + am, data = d, family = binomial)
  logit2 <- glm(vs ~ hp, data = d, family = binomial)
  plain <- function(fit) {
    broom::tidy(table_regression(
      fit,
      show_columns = c("b", "p", "ame", "ame_p")
    ))
  }
  t1 <- plain(logit)
  t2 <- plain(logit2)
  ame_p <- function(td) td$p.value[td$estimate_type == "ame"]
  # AME shown without their p-values (r3): they stay out of the AME
  # family. The warning that says so is given once, not at each of the
  # two evaluations.
  expect_warning(
    res <- p_adjust_tables(
      r1 = table_regression(logit, show_columns = c("b", "p", "ame", "ame_p")),
      r2 = table_regression(logit2, show_columns = c("b", "p", "ame", "ame_p")),
      r3 = table_regression(logit, show_columns = c("b", "p", "ame"))
    ),
    class = "spicy_warning"
  )
  ame_raw <- c(ame_p(t1), ame_p(t2))
  expect_length(ame_raw, 3L)
  expect_equal(
    c(ame_p(broom::tidy(res$r1)), ame_p(broom::tidy(res$r2))),
    stats::p.adjust(ame_raw, method = "holm")
  )
  # The coefficients of the three tables, 2 + 1 + 2.
  expect_match(
    attr(res$r1, "note"),
    paste(
      "P-values adjusted for 5 tests across 3 tables (Holm method).",
      "AME p-values adjusted for 3 tests across 2 tables (Holm method)."
    ),
    fixed = TRUE
  )
  expect_false(grepl("AME p-values adjusted", attr(res$r3, "note")))
  # The hidden AME p-values of r3 are adjusted within their table.
  expect_equal(
    ame_p(broom::tidy(res$r3)),
    stats::p.adjust(ame_p(t1), method = "holm")
  )
})

test_that("a table's own default adjustment gives way to the family", {
  skip_on_cran()
  d <- .pat_data()
  raw_oc <- table_regression_outcomes(
    d,
    outcomes = c(mpg, qsec),
    exposure = cyl,
    p_adjust = "none",
    output = "long"
  )
  raw_uv <- table_regression_uv(
    d,
    outcome = mpg,
    predictors = c(wt, hp),
    output = "long"
  )
  res <- p_adjust_tables(
    oc = table_regression_outcomes(
      d,
      outcomes = c(mpg, qsec),
      exposure = cyl,
      output = "long"
    ),
    uv = table_regression_uv(
      d,
      outcome = mpg,
      predictors = c(wt, hp),
      output = "long"
    ),
    bt = table_battery(d, c(vs, am), by = cyl, output = "long"),
    method = "BH"
  )
  raw_bt <- table_battery(
    d,
    c(vs, am),
    by = cyl,
    p_adjust = "none",
    output = "long"
  )
  raw <- c(.pat_reg_p(raw_oc), .pat_reg_p(raw_uv), .pat_desc_p(raw_bt))
  got <- c(.pat_reg_p(res$oc), .pat_reg_p(res$uv), .pat_desc_p(res$bt))
  # 4 exposure rows, 2 x 2 coefficients of the univariable and the
  # multivariable models, 2 items.
  expect_length(raw, 10L)
  expect_equal(got, stats::p.adjust(raw, method = "BH"))
})

test_that("survey tables join the family", {
  skip_on_cran()
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  des <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = apiclus1,
    fpc = ~fpc
  )
  raw <- c(
    .pat_desc_p(table_continuous_svy(
      des,
      c(api00, api99),
      by = sch.wide,
      output = "long"
    )),
    .pat_desc_p(table_categorical_svy(
      des,
      stype,
      by = sch.wide,
      output = "long"
    ))
  )
  res <- p_adjust_tables(
    s1 = table_continuous_svy(
      des,
      c(api00, api99),
      by = sch.wide,
      output = "long"
    ),
    s2 = table_categorical_svy(des, stype, by = sch.wide, output = "long")
  )
  expect_length(raw, 3L)
  expect_equal(
    c(.pat_desc_p(res$s1), .pat_desc_p(res$s2)),
    stats::p.adjust(raw, method = "holm")
  )
})

test_that("a stack of the tables says the family once", {
  skip_on_cran()
  d <- .pat_data()
  res <- p_adjust_tables(
    A = table_regression(lm(mpg ~ wt + qsec, data = d)),
    B = table_regression(lm(mpg ~ wt, data = d)),
    C = table_regression(lm(mpg ~ hp, data = d))
  )
  note <- attr(table_stack(!!!res), "note")
  expect_identical(
    lengths(regmatches(note, gregexpr("adjusted for", note, fixed = TRUE))),
    1L
  )
  expect_match(
    note,
    "P-values adjusted for 4 tests across 3 tables (Holm method).",
    fixed = TRUE
  )
  expect_false(grepl("within each model", note, fixed = TRUE))
})

test_that("a joined interval and an interaction header leave the family intact", {
  skip_on_cran()
  d <- .pat_data()
  # `cyl * am`: the interaction rows sit under a header of their own,
  # which is no test.
  fi <- lm(mpg ~ cyl * am + wt, data = d)
  fj <- lm(mpg ~ wt + qsec, data = d)
  raw <- c(
    .pat_reg_p(table_regression(fi, output = "long")),
    .pat_reg_p(table_regression(fj, output = "long"))
  )
  expect_length(raw, 8L)
  res <- p_adjust_tables(
    i = table_regression(fi, output = "long"),
    j = table_regression(fj, ci_layout = "joined", output = "long")
  )
  expect_equal(
    c(.pat_reg_p(res$i), .pat_reg_p(res$j)),
    stats::p.adjust(raw, method = "holm")
  )
  shown <- p_adjust_tables(
    i = table_regression(fi),
    j = table_regression(fj, ci_layout = "joined")
  )
  for (tb in shown) {
    expect_match(
      attr(tb, "note"),
      "P-values adjusted for 8 tests across 2 tables (Holm method).",
      fixed = TRUE
    )
  }
})

test_that("a stack of descriptive tables says their family, not one per panel", {
  skip_on_cran()
  d <- .pat_data()
  res <- p_adjust_tables(
    A = table_continuous(d, c(mpg, hp), by = am),
    B = table_continuous(d, qsec, by = am),
    C = table_regression(lm(mpg ~ wt, data = d))
  )
  note <- attr(table_stack(A = res$A, B = res$B), "note")
  expect_match(
    note,
    "P-values adjusted for 4 tests across 3 tables (Holm method).",
    fixed = TRUE
  )
  expect_identical(
    lengths(regmatches(note, gregexpr("adjusted", note, fixed = TRUE))),
    1L
  )
  expect_no_match(note, "within each panel", fixed = TRUE)
  # Beside a panel adjusted on its own, each panel says its family.
  mixed <- attr(
    table_stack(
      A = res$A,
      B = table_continuous(d, qsec, by = am, p_adjust = "holm")
    ),
    "note"
  )
  expect_match(
    mixed,
    paste(
      "A: P-values adjusted for 4 tests across 3 tables (Holm method).",
      "B: P-values adjusted for 1 test (Holm method)."
    ),
    fixed = TRUE
  )
})

test_that("calls written in every way are accepted", {
  skip_on_cran()
  d <- .pat_data()
  v <- "am"
  injected <- list(
    x = rlang::expr(table_continuous(d, c(mpg, hp), by = !!rlang::sym(v))),
    y = rlang::expr(spicy::table_categorical(d, cyl, by = am))
  )
  res <- p_adjust_tables(
    !!!injected,
    z = d |> table_continuous(drat, by = all_of(v))
  )
  expect_named(res, c("x", "y", "z"))
  expect_match(attr(res$z, "note"), "4 tests across 3 tables", fixed = TRUE)

  # Inside a function, with its own arguments, and in a loop.
  f <- function(dat, by_var, ...) {
    p_adjust_tables(
      one = table_continuous(dat, c(mpg, hp), by = all_of(by_var), ...),
      two = table_categorical(dat, cyl, by = all_of(by_var))
    )
  }
  out <- lapply(c("am", "vs"), function(b) f(d, b, digits = 1))
  expect_length(out, 2L)
  raw <- c(
    .pat_desc_p(table_continuous(d, c(mpg, hp), by = vs, output = "long")),
    .pat_desc_p(table_categorical(d, cyl, by = vs, output = "long"))
  )
  got <- as_structured(out[[2L]]$one)$col_meta$p$p_unadjusted
  expect_equal(got[!is.na(got)], raw[1:2])
})

test_that("each refusal has its class", {
  skip_on_cran()
  d <- .pat_data()
  ok <- quote(table_continuous(d, hp, by = am))
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am),
      b = !!ok,
      method = "none"
    ),
    class = "spicy_p_adjust_tables_method"
  )
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am),
      b = !!ok,
      method = c("holm", "BH")
    ),
    class = "spicy_p_adjust_tables_method"
  )
  expect_error(
    p_adjust_tables(a = table_continuous(d, mpg, by = am)),
    class = "spicy_p_adjust_tables_too_few"
  )
  expect_error(
    p_adjust_tables(a = table_continuous(d, mpg, by = am), !!ok),
    class = "spicy_p_adjust_tables_names"
  )
  expect_error(
    p_adjust_tables(a = table_continuous(d, mpg, by = am), a = !!ok),
    class = "spicy_p_adjust_tables_names"
  )
  built <- table_continuous(d, mpg, by = am)
  for (bad in list(quote(built), quote(print(built)), quote(freq(d$cyl)))) {
    err <- expect_error(
      p_adjust_tables(a = !!bad, b = !!ok),
      class = "spicy_p_adjust_tables_not_table"
    )
    expect_s3_class(err, "spicy_invalid_input")
  }
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, p_adjust = "BH"),
      b = !!ok
    ),
    class = "spicy_p_adjust_tables_has_p_adjust"
  )
  # Written through `...` and with a partial name.
  expect_error(
    p_adjust_tables(
      a = table_regression_uv(
        d,
        outcome = mpg,
        predictors = wt,
        p_adjust = "BH"
      ),
      b = !!ok
    ),
    class = "spicy_p_adjust_tables_has_p_adjust"
  )
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, p_adj = "BH"),
      b = !!ok
    ),
    class = "spicy_p_adjust_tables_has_p_adjust"
  )
  for (none in list(
    quote(table_continuous(d, mpg)),
    quote(table_continuous(d, mpg, by = am, p_value = FALSE)),
    quote(table_regression(
      lm(mpg ~ wt, data = d),
      show_columns = c("b", "ci")
    )),
    quote(table_regression(lm(mpg ~ wt, data = d), show_columns = "partial_f"))
  )) {
    expect_error(
      p_adjust_tables(a = !!none, b = !!ok),
      class = "spicy_p_adjust_tables_no_p"
    )
  }
  err <- expect_error(
    p_adjust_tables(a = table_continuous(d, nonexistent, by = am), b = !!ok),
    class = "spicy_p_adjust_tables_failed"
  )
  expect_s3_class(err$parent, "spicy_missing_column")
  expect_match(conditionMessage(err), "\"a\"", fixed = TRUE)
  # Nothing is left behind by a refusal.
  expect_null(spicy:::.p_family$state)
})

test_that("p-values that change between the two evaluations are refused", {
  skip_on_cran()
  d <- .pat_data()
  k <- 0
  drift <- function() {
    k <<- k + 1
    out <- d
    out$mpg <- out$mpg + c(rep(5 * k, 10), rep(0, 22))
    out
  }
  expect_error(
    p_adjust_tables(
      a = table_continuous(drift(), mpg, by = am),
      b = table_continuous(d, hp, by = am)
    ),
    class = "spicy_p_adjust_tables_mismatch"
  )
  expect_null(spicy:::.p_family$state)
})

test_that("however a call ends, a table adjusts within itself afterwards", {
  skip_on_cran()
  d <- .pat_data()
  fit <- lm(mpg ~ wt + qsec + cyl, data = d)
  raw <- .pat_reg_p(table_regression(fit, output = "long"))
  expect_length(raw, 4L)
  own_adjustment <- function() {
    expect_null(spicy:::.p_family$state)
    got <- .pat_reg_p(table_regression(fit, p_adjust = "holm", output = "long"))
    expect_equal(got, stats::p.adjust(raw, method = "holm"))
  }
  ok <- quote(table_continuous(d, hp, by = am))
  # An error at the first evaluation.
  expect_error(
    p_adjust_tables(a = table_continuous(d, nonexistent, by = am), b = !!ok),
    class = "spicy_p_adjust_tables_failed"
  )
  own_adjustment()
  # An error at the second.
  k <- 0
  drift <- function() {
    k <<- k + 1
    out <- d
    out$mpg <- out$mpg + c(rep(5 * k, 10), rep(0, 22))
    out
  }
  expect_error(
    p_adjust_tables(a = table_continuous(drift(), mpg, by = am), b = !!ok),
    class = "spicy_p_adjust_tables_mismatch"
  )
  own_adjustment()
  # An interrupt.
  stopped <- tryCatch(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, digits = rlang::interrupt()),
      b = !!ok
    ),
    interrupt = function(cnd) "interrupted"
  )
  expect_identical(stopped, "interrupted")
  own_adjustment()
})

test_that("a call inside another is refused", {
  skip_on_cran()
  d <- .pat_data()
  inner <- function() {
    p_adjust_tables(
      x = table_continuous(d, mpg, by = am),
      y = table_continuous(d, hp, by = am)
    )
    1
  }
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, qsec, by = am, digits = inner()),
      b = table_continuous(d, drat, by = am)
    ),
    class = "spicy_p_adjust_tables_nested"
  )
  expect_null(spicy:::.p_family$state)
})

test_that("a family that one table alone enters reads as its own", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- .pat_data()
  logit <- glm(vs ~ mpg + am, data = d, family = binomial)
  res <- p_adjust_tables(
    r1 = table_regression(logit, show_columns = c("b", "p", "ame", "ame_p")),
    r2 = table_regression(lm(mpg ~ wt, data = d))
  )
  note <- attr(res$r1, "note")
  expect_match(
    note,
    paste(
      "P-values adjusted for 3 tests across 2 tables (Holm method).",
      "AME p-values adjusted for 2 tests (Holm method)."
    ),
    fixed = TRUE
  )
  expect_no_match(note, "across 1", fixed = TRUE)
})

test_that("random draws repeat, and the generator ends where plain calls leave it", {
  skip_on_cran()
  d <- .pat_data()
  withr::local_seed(42)
  res <- p_adjust_tables(
    a = table_continuous_lm(
      d,
      c(mpg, hp),
      by = am,
      vcov = "bootstrap",
      boot_n = 50,
      output = "long"
    ),
    b = table_continuous(d, qsec, by = am, output = "long")
  )
  after <- .Random.seed
  set.seed(42)
  plain <- table_continuous_lm(
    d,
    c(mpg, hp),
    by = am,
    vcov = "bootstrap",
    boot_n = 50,
    output = "long"
  )
  invisible(table_continuous(d, qsec, by = am, output = "long"))
  expect_identical(after, .Random.seed)
  expect_equal(res$a$p_unadjusted, plain$p.value)

  # No seed yet and no draw: none is left behind.
  withr::local_preserve_seed()
  if (exists(".Random.seed", envir = globalenv())) {
    rm(".Random.seed", envir = globalenv())
  }
  p_adjust_tables(
    a = table_continuous(d, mpg, by = am),
    b = table_continuous(d, qsec, by = am)
  )
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

test_that("files are written once, at the second evaluation", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  skip_if_not_installed("flextable")
  skip_if_not_installed("officer")
  skip_if_not_installed("tinytable")
  d <- .pat_data()
  dir <- withr::local_tempdir()
  xl <- file.path(dir, "t.xlsx")
  wd <- file.path(dir, "t.docx")
  ht <- file.path(dir, "t.html")
  res <- p_adjust_tables(
    a = table_continuous(
      d,
      c(mpg, hp),
      by = am,
      output = "excel",
      excel_path = xl,
      excel_sheet = "A"
    ),
    b = table_regression(
      lm(mpg ~ wt, data = d),
      output = "excel",
      excel_path = xl,
      excel_sheet = "B",
      excel_append = TRUE
    ),
    c = table_categorical(d, cyl, by = am, output = "word", word_path = wd),
    e = table_continuous_lm(
      d,
      mpg,
      by = am,
      output = "word",
      word_path = wd,
      word_append = TRUE
    ),
    f = table_continuous(d, qsec, by = am, file = ht)
  )
  expect_identical(res$a, xl)
  expect_identical(res$f, ht)
  # Appended once each: two sheets, two tables.
  expect_identical(
    unname(openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(xl))),
    c("A", "B")
  )
  s <- officer::docx_summary(officer::read_docx(wd))
  expect_identical(
    sum(grepl("^Table", s$text[s$content_type == "paragraph"])),
    2L
  )
  expect_true(file.exists(ht))
  expect_true(any(grepl("across 5 tables", readLines(ht, warn = FALSE))))
})

test_that("a warning of a table is given once", {
  skip_on_cran()
  d <- .pat_data()
  n <- 0L
  withCallingHandlers(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, excel_path = "unused.xlsx"),
      b = table_continuous(d, qsec, by = am)
    ),
    warning = function(w) {
      n <<- n + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(n, 1L)
})

test_that("every file the tables write waits for the second evaluation", {
  skip_on_cran()
  # Each call that writes a file or the clipboard sits under
  # `if (.spicy_writes())`, on the line before it. code_book() and
  # copy_clipboard() are no table of p_adjust_tables().
  files <- list.files(
    test_path("..", "..", "R"),
    pattern = "[.]R$",
    full.names = TRUE
  )
  skip_if(length(files) == 0L, "sources not available")
  files <- files[
    !basename(files) %in% c("code_book-xlsx.R", "copy_clipboard.R")
  ]
  writer <- "wb_save\\(|write_clip\\(|save_as_docx\\(|save_tt\\(|print\\(doc, target"
  n <- 0L
  for (f in files) {
    src <- readLines(f, warn = FALSE)
    hit <- grep(writer, src)
    hit <- hit[!grepl("^\\s*#", src[hit]) & !grepl("`", src[hit])]
    for (i in hit) {
      n <- n + 1L
      expect_true(
        grepl("if (.spicy_writes())", src[i - 1L], fixed = TRUE),
        info = paste0(basename(f), ":", i)
      )
    }
  }
  expect_gt(n, 10L)
})
