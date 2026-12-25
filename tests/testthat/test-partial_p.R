# The p-value of the term-level test (`show_columns = "partial_p"`): the p
# of the test `partial_f` or `partial_chi2` prints, on the same rows, in a
# column headed by its test ("p (F)", "p (chi2)"). Oracles independent of
# spicy: car::Anova(type = 2) and type = 3, drop1(test = "Chisq").

.pp_data <- function() {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$gear <- factor(d$gear)
  d$am <- factor(d$am)
  d
}

# The term-test p column of a data.frame output, by the row of each term:
# the factor header of a factor, the row of a term of one row.
.pp_col <- function(df) {
  nm <- grep("^p( adj[.])? [(]", names(df), value = TRUE)
  expect_length(nm, 1L)
  df[[nm]]
}

.pp_at <- function(df, variable) {
  row <- df$variable == variable & df$.row_role %in% c("factor_header", "coef")
  expect_identical(sum(row), 1L)
  .pp_col(df)[row]
}

test_that("partial_p is the p-value of car::Anova() for an lm, Type II and III", {
  skip_on_cran()
  skip_if_not_installed("car")
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt + gear, data = d)
  df <- table_regression(
    fit,
    show_columns = c("b", "partial_p"),
    output = "data.frame"
  )
  a <- car::Anova(fit, type = 2)
  for (v in c("cyl", "wt", "gear")) {
    expect_equal(.pp_at(df, v), a[v, "Pr(>F)"], tolerance = 1e-10)
  }
  # The cells of the levels, the reference and the intercept are empty.
  pc <- .pp_col(df)
  expect_true(all(is.na(pc[df$.row_role %in% c("level", "reference")])))
  expect_true(is.na(pc[df$variable == "(Intercept)"]))

  fi <- lm(mpg ~ cyl * am, data = d)
  df3 <- table_regression(
    fi,
    show_columns = c("b", "partial_p"),
    partial_type = "III",
    output = "data.frame"
  )
  fs <- lm(
    mpg ~ cyl * am,
    data = d,
    contrasts = list(cyl = "contr.sum", am = "contr.sum")
  )
  a3 <- car::Anova(fs, type = 3)
  expect_equal(.pp_at(df3, "cyl"), a3["cyl", "Pr(>F)"], tolerance = 1e-10)
  expect_equal(.pp_at(df3, "am"), a3["am", "Pr(>F)"], tolerance = 1e-10)
})

test_that("partial_p is the p-value of the likelihood-ratio test of a glm", {
  skip_on_cran()
  d <- .pp_data()
  g <- glm(am ~ cyl + wt, data = d, family = binomial)
  df <- table_regression(
    g,
    show_columns = c("b", "partial_chi2", "partial_p"),
    output = "data.frame"
  )
  expect_true("p (\u03C7\u00B2)" %in% names(df))
  dr <- drop1(g, test = "Chisq")
  for (v in c("cyl", "wt")) {
    expect_equal(.pp_at(df, v), dr[v, "Pr(>Chi)"], tolerance = 1e-10)
  }
})

test_that("partial_p is the p-value of the term tests of coxph, polr and lmer", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("survival")
  skip_if_not_installed("MASS")
  skip_if_not_installed("lme4")
  d <- .pp_data()
  lung <- stats::na.omit(survival::lung[, c(
    "time",
    "status",
    "age",
    "ph.ecog"
  )])
  lung$ph.ecog <- factor(lung$ph.ecog)
  cx <- survival::coxph(
    survival::Surv(time, status) ~ age + ph.ecog,
    data = lung
  )
  df <- table_regression(cx, show_columns = "partial_p", output = "data.frame")
  dr <- drop1(cx, test = "Chisq")
  for (v in c("age", "ph.ecog")) {
    expect_equal(.pp_at(df, v), dr[v, "Pr(>Chi)"], tolerance = 1e-10)
  }

  po <- MASS::polr(gear ~ cyl + wt, data = d, Hess = TRUE)
  df <- table_regression(po, show_columns = "partial_p", output = "data.frame")
  a <- car::Anova(po, type = 2)
  for (v in c("cyl", "wt")) {
    expect_equal(.pp_at(df, v), a[v, "Pr(>Chisq)"], tolerance = 1e-10)
  }

  ss <- lme4::sleepstudy
  ss$late <- factor(ss$Days > 4)
  mm <- lme4::lmer(Reaction ~ Days + late + (1 | Subject), data = ss)
  df <- table_regression(mm, show_columns = "partial_p", output = "data.frame")
  a <- car::Anova(mm, type = 2)
  for (v in c("Days", "late")) {
    expect_equal(.pp_at(df, v), a[v, "Pr(>Chisq)"], tolerance = 1e-10)
  }
})

test_that("the header of partial_p names its test, model by model", {
  skip_on_cran()
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt, data = d)
  g <- glm(am ~ cyl + wt, data = d, family = binomial)
  df <- table_regression(
    list(fit, g),
    show_columns = c("b", "p", "partial_p"),
    output = "data.frame"
  )
  expect_true(all(
    c("mpg: p (F)", "am: p (\u03C7\u00B2)") %in% names(df)
  ))
  # Shown without its statistic, the column still has its test defined.
  out <- capture.output(print(table_regression(
    list(fit, g),
    show_columns = c("b", "partial_p")
  )))
  expect_true(any(grepl(
    nb("F = partial F statistic (Type II)"),
    out,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    nb("\u03C7\u00B2 = partial likelihood-ratio chi-squared (Type II)"),
    out,
    fixed = TRUE
  )))
})

test_that("the partial_p cell is the same in every output", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("gt")
  skip_if_not_installed("tinytable")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("openxlsx2")
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt + gear, data = d)
  build <- function(output, ...) {
    table_regression(
      fit,
      show_columns = c("b", "p", "partial_p"),
      output = output,
      ...
    )
  }
  raw <- stats::pf(
    car::Anova(fit, type = 2)["cyl", "F value"],
    2,
    fit$df.residual,
    lower.tail = FALSE
  )
  con <- structure(build("default"), class = "data.frame")
  hdr <- which(trimws(con$Variable) == "cyl:")
  cell <- trimws(con[["p (F)"]][hdr])
  expect_identical(cell, sub("^0", "", sprintf("%.3f", raw)))
  df <- build("data.frame")
  expect_equal(.pp_at(df, "cyl"), raw, tolerance = 1e-10)

  norm <- function(x) {
    x <- spicy:::.cell_marks_flat(as.character(x))
    trimws(gsub("\u2007", " ", x))
  }
  g <- as.data.frame(build("gt")[["_data"]], stringsAsFactors = FALSE)
  expect_identical(norm(g[hdr, ncol(g)]), cell)
  tt <- as.data.frame(build("tinytable")@data, stringsAsFactors = FALSE)
  expect_identical(norm(tt[hdr, ncol(tt)]), cell)
  ft <- build("flextable")$body$dataset
  expect_identical(norm(ft[hdr, ncol(ft)]), cell)

  path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(path), add = TRUE)
  suppressMessages(build("excel", excel_path = path))
  cc <- openxlsx2::wb_load(path)$worksheets[[1L]]$sheet_data$cc
  num <- suppressWarnings(as.numeric(cc$v))
  hit <- which(abs(num - raw) < 1e-10)
  expect_length(hit, 1L)
  # A number cell, not the text of one.
  expect_true(cc$c_t[hit] %in% c("", "n"))
})

test_that("the Excel cell of partial_p is not grouped under big_mark", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt, data = d)
  path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(path), add = TRUE)
  suppressMessages(table_regression(
    fit,
    show_columns = c("b", "p", "partial_f", "partial_p"),
    output = "excel",
    excel_path = path,
    style = spicy_style(big_mark = " ", p_style = "standard")
  ))
  fmts <- openxlsx2::wb_load(path)$styles_mgr$styles$numFmts
  expect_true(any(grepl("formatCode=\"0.000\"", fmts, fixed = TRUE)))
  expect_false(any(grepl("formatCode=\"#,##0.000\"", fmts, fixed = TRUE)))
})

test_that("p_adjust adjusts the term tests as their own family, and says so", {
  skip_on_cran()
  skip_if_not_installed("car")
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt + gear, data = d)
  tbl <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_p"),
    p_adjust = "holm"
  )
  df <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_p"),
    p_adjust = "holm",
    output = "data.frame"
  )
  raw <- car::Anova(fit, type = 2)[c("cyl", "wt", "gear"), "Pr(>F)"]
  shown <- vapply(c("cyl", "wt", "gear"), .pp_at, numeric(1), df = df)
  expect_equal(unname(shown), stats::p.adjust(raw, "holm"), tolerance = 1e-10)
  note <- paste(capture.output(print(tbl)), collapse = " ")
  expect_match(
    note,
    "p (F): p-values adjusted for 3 tests (Holm method).",
    fixed = TRUE
  )
  # The coefficients keep their own family.
  expect_match(
    note,
    "P-values adjusted for 5 tests (Holm method).",
    fixed = TRUE
  )

  # Without the column, nothing is said of the term tests.
  out <- paste(
    capture.output(print(table_regression(
      fit,
      show_columns = c("b", "p"),
      p_adjust = "holm"
    ))),
    collapse = " "
  )
  expect_false(grepl("(F):", out, fixed = TRUE))
})

test_that("beside p_adj, the term tests show their adjusted p-value so headed", {
  skip_on_cran()
  skip_if_not_installed("car")
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt + gear, data = d)
  df <- table_regression(
    fit,
    show_columns = c("b", "p", "p_adj", "partial_f", "partial_p"),
    p_adjust = "holm",
    output = "data.frame"
  )
  expect_true("p adj. (F)" %in% names(df))
  raw <- car::Anova(fit, type = 2)[c("cyl", "wt", "gear"), "Pr(>F)"]
  shown <- vapply(c("cyl", "wt", "gear"), .pp_at, numeric(1), df = df)
  expect_equal(unname(shown), stats::p.adjust(raw, "holm"), tolerance = 1e-10)
})

test_that("a renamed term-test column keeps its test in the note", {
  skip_on_cran()
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt, data = d)
  note_of <- function(...) {
    paste(capture.output(print(table_regression(fit, ...))), collapse = " ")
  }
  expect_match(
    note_of(
      show_columns = c("b", "partial_p"),
      column_labels = c(partial_p = "Global p")
    ),
    nb("Global p = p-value of the partial F statistic (Type II)"),
    fixed = TRUE
  )
  expect_match(
    note_of(
      show_columns = c("b", "partial_f"),
      column_labels = c(partial_f = "F test")
    ),
    nb("F test = partial F statistic (Type II)"),
    fixed = TRUE
  )
})

test_that("the p-value of a renamed test brackets its type in French", {
  # Decision 15 of 2026-12-18: "valeur p (%s [type %s])", one template
  # for the statistic and the type, since a French parenthesis holds no
  # second one (APA 7, 6.8-6.9). The English does not change; the
  # statistic alone keeps "(type II)" in both languages.
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- MASS::birthwt
  d$race <- factor(d$race, labels = c("white", "black", "other"))
  m_lm <- lm(bwt ~ age + race + smoke, data = d)
  m_glm <- glm(low ~ age + race + smoke, data = d, family = binomial)
  note_of <- function(...) {
    paste(
      capture.output(print(table_regression(
        ...,
        show_columns = c("b", "partial_p"),
        column_labels = c(partial_p = "Pg")
      ))),
      collapse = " "
    )
  }
  cases <- list(
    list(list(m_lm), "partial F statistic", "statistique F partielle"),
    list(
      list(m_lm, vcov = "HC3"),
      "partial Wald F statistic",
      "statistique F partielle de Wald"
    ),
    list(
      list(m_glm),
      "partial likelihood-ratio chi-squared",
      "khi-deux partiel du rapport de vraisemblance"
    ),
    list(
      list(m_glm, vcov = "HC3"),
      "partial Wald chi-squared",
      "khi-deux partiel de Wald"
    )
  )
  for (cs in cases) {
    withr::with_options(list(spicy.language = "en"), {
      expect_match(
        do.call(note_of, cs[[1L]]),
        nb(paste0("Pg = p-value of the ", cs[[2L]], " (Type II)")),
        fixed = TRUE
      )
    })
    withr::with_options(list(spicy.language = "fr"), {
      expect_match(
        do.call(note_of, cs[[1L]]),
        nb(paste0("Pg = valeur p (", cs[[3L]], " [type II])")),
        fixed = TRUE
      )
    })
  }
  # Two models, the symbol qualified by each.
  two <- list(list(m_glm, m_glm), vcov = list("classical", "HC3"))
  withr::with_options(list(spicy.language = "fr"), {
    out <- do.call(note_of, two)
    expect_match(
      out,
      nb(paste0(
        "Pg (Mod\u00E8le 1) = valeur p (khi-deux partiel du rapport de ",
        "vraisemblance [type II])"
      )),
      fixed = TRUE
    )
    expect_match(
      out,
      nb("Pg (Mod\u00E8le 2) = valeur p (khi-deux partiel de Wald [type II])"),
      fixed = TRUE
    )
  })
  withr::with_options(list(spicy.language = "en"), {
    expect_match(
      do.call(note_of, two),
      nb("Pg (Model 2) = p-value of the partial Wald chi-squared (Type II)"),
      fixed = TRUE
    )
  })
  # The statistic alone keeps its parenthesis.
  withr::with_options(list(spicy.language = "fr"), {
    out <- paste(
      capture.output(print(table_regression(
        m_lm,
        show_columns = c("b", "partial_f")
      ))),
      collapse = " "
    )
    expect_match(out, nb("F = statistique F partielle (type II)"), fixed = TRUE)
  })
  # The HTZ test of a clubSandwich matrix.
  skip_if_not_installed("clubSandwich")
  htz <- list(m_lm, vcov = "CR2", cluster = ~ftv)
  withr::with_options(list(spicy.language = "fr"), {
    expect_match(
      do.call(note_of, htz),
      "robustes aux grappes [type II])",
      fixed = TRUE
    )
  })
  withr::with_options(list(spicy.language = "en"), {
    expect_match(
      do.call(note_of, htz),
      "test with cluster-robust df (Type II)",
      fixed = TRUE
    )
  })
})

test_that("a table of outcomes adjusts the term tests across its outcomes", {
  skip_on_cran()
  tbl <- table_regression_outcomes(
    spicy::sochealth,
    outcomes = c(wellbeing_score, bmi),
    exposure = employment_status,
    show_columns = c("b", "p", "partial_p")
  )
  out <- paste(capture.output(print(tbl)), collapse = " ")
  expect_match(
    out,
    "p (F): p-values adjusted across the 2 outcomes for 2 tests (Holm method).",
    fixed = TRUE
  )
})

test_that("inline() cites the p-value of a term's test", {
  skip_on_cran()
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt + gear, data = d)
  tbl <- table_regression(fit, show_columns = c("b", "partial_f", "partial_p"))
  # p = .0204 (car::Anova(fit, type = 2)); asked of a level, the header's.
  expect_identical(inline(tbl, cyl, column = "partial_p"), ".020")
  expect_identical(inline(tbl, wt, column = "partial_p"), "<.001")
  expect_identical(
    inline(
      tbl,
      cyl,
      column = "F({partial_f_df_num}, {partial_f_df_den}) = {partial_f}, p = {partial_p}"
    ),
    "F(2, 26) = 4.54, p = .020"
  )
})

test_that("partial_p is refused for a class without a term-level test", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  fit <- MASS::rlm(mpg ~ wt + hp, data = mtcars)
  expect_error(
    table_regression(fit, show_columns = c("b", "partial_p")),
    class = "spicy_invalid_input"
  )
})

test_that("partial_p keeps its own column beside the composed cells", {
  skip_on_cran()
  skip_if_not_installed("car")
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt + gear, data = d)
  raw <- stats::pf(
    car::Anova(fit, type = 2)["cyl", "F value"],
    2,
    fit$df.residual,
    lower.tail = FALSE
  )
  layouts <- list(
    list(se_layout = "inline"),
    list(ci_layout = "inline"),
    list(ci_layout = "joined"),
    list(se_layout = "inline", ci_layout = "inline")
  )
  for (lay in layouts) {
    df <- do.call(
      table_regression,
      c(
        list(
          fit,
          show_columns = c("b", "se", "ci", "p", "partial_f", "partial_p"),
          output = "data.frame"
        ),
        lay
      )
    )
    expect_identical(utils::tail(names(df), 1L), "p (F)")
    expect_equal(.pp_at(df, "cyl"), raw, tolerance = 1e-10)
    con <- structure(
      do.call(
        table_regression,
        c(list(fit, show_columns = c("b", "se", "ci", "partial_p")), lay)
      ),
      class = "data.frame"
    )
    hdr <- which(trimws(con$Variable) == "cyl:")
    expect_identical(
      trimws(con[["p (F)"]][hdr]),
      sub("^0", "", sprintf("%.3f", raw))
    )
    # The composed cell of the factor header stays blank.
    expect_identical(trimws(con[hdr, 2L]), "")
  }
  out <- table_regression_outcomes(
    outcomes = list(
      mpg = lm(mpg ~ cyl + wt, data = d),
      qsec = lm(qsec ~ cyl + wt, data = d)
    ),
    exposure = cyl,
    show_columns = c("b", "se", "partial_f", "partial_p"),
    se_layout = "inline",
    output = "data.frame"
  )
  expect_true("p (F)" %in% names(out))
  expect_false(any(grepl("p (F)", names(out)[-ncol(out)], fixed = TRUE)))
})

# The raw p-values of the term tests, from car::Anova() (lm) and drop1()
# (glm), oracles independent of spicy.
.pp_raw_lm <- function(fit, terms) {
  car::Anova(fit, type = 2)[terms, "Pr(>F)"]
}
.pp_raw_glm <- function(fit, terms) {
  stats::drop1(fit, test = "Chisq")[terms, "Pr(>Chi)"]
}

test_that("p_adjust_tables() adjusts the shown term tests as one family", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt + gear, data = d)
  logit <- glm(am ~ cyl + wt, data = d, family = binomial)
  raw_f <- .pp_raw_lm(fit, c("cyl", "wt", "gear"))
  raw_c <- .pp_raw_glm(logit, c("cyl", "wt"))
  adj <- stats::p.adjust(c(raw_f, raw_c), method = "holm")

  # Two tables of term-level columns alone: they show p-values, so they
  # are not refused, and their term tests are one family of 5.
  res <- p_adjust_tables(
    f = table_regression(
      fit,
      show_columns = c("partial_f", "partial_p"),
      output = "data.frame"
    ),
    c = table_regression(
      logit,
      show_columns = c("partial_chi2", "partial_p"),
      output = "data.frame"
    )
  )
  got_f <- vapply(c("cyl", "wt", "gear"), .pp_at, numeric(1), df = res$f)
  got_c <- vapply(c("cyl", "wt"), .pp_at, numeric(1), df = res$c)
  expect_equal(unname(c(got_f, got_c)), adj, tolerance = 1e-10)

  res <- p_adjust_tables(
    f = table_regression(fit, show_columns = c("partial_f", "partial_p")),
    c = table_regression(logit, show_columns = c("partial_chi2", "partial_p"))
  )
  expect_match(
    attr(res$f, "note"),
    "p (F): p-values adjusted for 5 tests across 2 tables (Holm method).",
    fixed = TRUE
  )
  expect_match(
    attr(res$c, "note"),
    paste(
      "p (\u03C7\u00B2): p-values adjusted for 5 tests across 2 tables",
      "(Holm method)."
    ),
    fixed = TRUE
  )
  # No sentence of the coefficients, which the tables do not show.
  expect_no_match(attr(res$f, "note"), "P-values adjusted", fixed = TRUE)

  # tidy(): the adjusted value, and the raw one beside it.
  td <- broom::tidy(res$f)
  rows <- td$estimate_type == "partial_f" &
    td$term %in% c("cyl6", "wt", "gear4")
  expect_equal(td$p.value[rows], adj[1:3], tolerance = 1e-10)
  expect_equal(td$p_unadjusted[rows], raw_f, tolerance = 1e-10)
})

test_that("a term-test family that one table enters is that table's own", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt + gear, data = d)
  fit2 <- lm(mpg ~ cyl + hp, data = d)
  raw_f <- .pp_raw_lm(fit, c("cyl", "wt", "gear"))
  raw_2 <- .pp_raw_lm(fit2, c("cyl", "hp"))

  # With a descriptive table: the term tests of the one regression.
  res <- p_adjust_tables(
    r = table_regression(fit, show_columns = c("b", "partial_f", "partial_p")),
    t = table_continuous(d, c(hp, disp), by = vs)
  )
  td <- broom::tidy(res$r)
  rows <- td$estimate_type == "partial_f" &
    td$term %in% c("cyl6", "wt", "gear4")
  expect_equal(
    td$p.value[rows],
    stats::p.adjust(raw_f, method = "holm"),
    tolerance = 1e-10
  )
  expect_match(
    attr(res$r, "note"),
    "p (F): p-values adjusted for 3 tests (Holm method).",
    fixed = TRUE
  )

  # A table that prints the F without its p-value stays out of the
  # family: its term tests are adjusted within it.
  res <- p_adjust_tables(
    a = table_regression(
      fit,
      show_columns = c("b", "p", "partial_f", "partial_p")
    ),
    b = table_regression(fit2, show_columns = c("b", "p", "partial_f"))
  )
  td_b <- broom::tidy(res$b)
  rows_b <- td_b$estimate_type == "partial_f" & td_b$term %in% c("cyl6", "hp")
  expect_equal(
    td_b$p.value[rows_b],
    stats::p.adjust(raw_2, method = "holm"),
    tolerance = 1e-10
  )
  expect_no_match(attr(res$b, "note"), "(F):", fixed = TRUE)
  td_a <- broom::tidy(res$a)
  rows_a <- td_a$estimate_type == "partial_f" &
    td_a$term %in% c("cyl6", "wt", "gear4")
  expect_equal(
    td_a$p.value[rows_a],
    stats::p.adjust(raw_f, method = "holm"),
    tolerance = 1e-10
  )
  expect_match(
    attr(res$a, "note"),
    "p (F): p-values adjusted for 3 tests (Holm method).",
    fixed = TRUE
  )
})

test_that("beside p_adj, the term-test family heads its column p adj. (F)", {
  skip_on_cran()
  skip_if_not_installed("car")
  d <- .pp_data()
  fit <- lm(mpg ~ cyl + wt + gear, data = d)
  fit2 <- lm(mpg ~ cyl + hp, data = d)
  adj <- stats::p.adjust(
    c(
      .pp_raw_lm(fit, c("cyl", "wt", "gear")),
      .pp_raw_lm(fit2, c("cyl", "hp"))
    ),
    method = "holm"
  )
  sc <- c("b", "p", "p_adj", "partial_f", "partial_p")
  res <- p_adjust_tables(
    a = table_regression(fit, show_columns = sc, output = "data.frame"),
    b = table_regression(fit2, show_columns = sc, output = "data.frame")
  )
  expect_true("p adj. (F)" %in% names(res$a))
  got <- c(
    vapply(c("cyl", "wt", "gear"), .pp_at, numeric(1), df = res$a),
    vapply(c("cyl", "hp"), .pp_at, numeric(1), df = res$b)
  )
  expect_equal(unname(got), adj, tolerance = 1e-10)
  res <- p_adjust_tables(
    a = table_regression(fit, show_columns = sc),
    b = table_regression(fit2, show_columns = sc)
  )
  expect_match(
    attr(res$a, "note"),
    "p adj. (F): p-values adjusted for 5 tests across 2 tables (Holm method).",
    fixed = TRUE
  )
})

test_that("the Excel p cells of the survival estimands are not grouped", {
  skip_on_cran()
  withr::local_options(spicy.style = spicy_style(big_mark = " "))
  expect_true(.excel_regression_group("b"))
  expect_false(.excel_regression_group("rmst_p"))
  expect_false(.excel_regression_group("risk_diff_p"))
  expect_false(.excel_regression_group("partial_p"))
})

test_that("a term test stays on its row when statistics go below", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .pp_data()
  lung <- survival::lung
  lung <- lung[stats::complete.cases(lung[, c("age", "ph.ecog")]), ]
  lung$ecog <- factor(lung$ph.ecog)
  fits <- list(
    list(lm(mpg ~ wt + cyl, data = d), "partial_f", "partial F statistic"),
    list(
      glm(I(status == 2) ~ age + ecog, data = lung, family = binomial),
      "partial_chi2",
      "partial likelihood-ratio chi-squared"
    ),
    list(
      survival::coxph(survival::Surv(time, status) ~ age + ecog, data = lung),
      "partial_chi2",
      "partial likelihood-ratio chi-squared"
    )
  )
  layouts <- list(
    c("below", "split"),
    c("below", "joined"),
    c("below", "inline"),
    c("below", "below"),
    c("column", "below"),
    c("inline", "below")
  )
  below_roles <- c("below_se", "below_ci")
  for (f in fits) {
    cols <- c("b", "se", "ci", "p", f[[2L]], "partial_p")
    df0 <- table_regression(f[[1L]], show_columns = cols, output = "data.frame")
    # The columns of the test: its statistic, its df and its p-value.
    tcols <- names(df0)[seq(match("p", names(df0)) + 1L, ncol(df0))]
    for (lay in layouts) {
      info <- paste(f[[2L]], lay[[1L]], lay[[2L]])
      x <- table_regression(
        f[[1L]],
        show_columns = cols,
        se_layout = lay[[1L]],
        ci_layout = lay[[2L]]
      )
      df <- as.data.frame(x)
      bl <- df$.row_role %in% below_roles
      expect_true(any(bl), info = info)
      expect_identical(
        utils::tail(names(df), length(tcols)),
        tcols,
        info = info
      )
      # Nothing on a row below; the rows above as without the layout.
      expect_true(all(is.na(unlist(df[bl, tcols]))), info = info)
      expect_equal(
        df[!bl, tcols, drop = FALSE],
        df0[, tcols, drop = FALSE],
        ignore_attr = TRUE,
        info = info
      )
      # A row below sits under an estimate, never under a factor header.
      parent <- vapply(which(bl), function(i) max(which(!bl[seq_len(i)])), 1L)
      expect_true(
        all(df$.row_role[parent] %in% c("coef", "level")),
        info = info
      )
      note <- attr(x, "note")
      expect_match(note, f[[3L]], fixed = TRUE, info = info)
      expect_identical(
        grepl("Standard errors in parentheses.", note, fixed = TRUE),
        lay[[1L]] == "below",
        info = info
      )
      expect_identical(
        grepl("95% CIs in brackets.", note, fixed = TRUE),
        lay[[2L]] == "below",
        info = info
      )
    }
  }
  # The screening table of outcomes.
  oc <- function(...) {
    table_regression_outcomes(
      d,
      outcomes = c(mpg, qsec),
      exposure = cyl,
      covariates = wt,
      method = "lm",
      show_columns = c("n", "b", "se", "ci", "p", "partial_f", "partial_p"),
      output = "data.frame",
      ...
    )
  }
  o0 <- oc()
  o <- oc(se_layout = "below", ci_layout = "below")
  bl <- o$.row_role %in% below_roles
  expect_true(any(bl))
  expect_true(all(is.na(unlist(o[bl, c("F", "p (F)")]))))
  expect_equal(
    o[!bl, c("F", "p (F)")],
    o0[, c("F", "p (F)")],
    ignore_attr = TRUE
  )
})

test_that("a term test stays on its row below in tinytable and Excel", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("openxlsx2")
  fit <- lm(mpg ~ wt + cyl, data = .pp_data())
  mk <- function(...) {
    table_regression(
      fit,
      show_columns = c("b", "se", "ci", "p", "partial_f", "partial_p"),
      se_layout = "below",
      ci_layout = "below",
      ...
    )
  }
  role <- attr(mk(), "structured")$body$.row_role
  bl <- role %in% c("below_se", "below_ci")
  tt <- mk(output = "tinytable")@data
  cell <- function(z) {
    z <- spicy:::.cell_marks_flat(z)
    trimws(gsub("\u2007", " ", z, fixed = TRUE))
  }
  expect_identical(nrow(tt), length(role))
  expect_true(all(cell(tt[["F"]][bl]) == ""))
  expect_true(all(cell(tt[["p (F)"]][bl]) == ""))
  expect_identical(cell(tt[["p (F)"]][role == "factor_header"]), ".003")
  f <- withr::local_tempfile(fileext = ".xlsx")
  mk(output = "excel", excel_path = f)
  g <- as.matrix(openxlsx2::wb_to_df(openxlsx2::wb_load(f), col_names = FALSE))
  g[is.na(g)] <- ""
  head <- which(g == "p (F)", arr.ind = TRUE)
  expect_identical(nrow(head), 1L)
  se_row <- which(trimws(g) == "(0.75)", arr.ind = TRUE)
  expect_identical(nrow(se_row), 1L)
  # The row of wt carries the test, the two rows under it nothing.
  expect_true(nzchar(g[se_row[1L, 1L] - 1L, head[1L, 2L]]))
  expect_identical(unname(g[se_row[1L, 1L] + 0:1, head[1L, 2L]]), c("", ""))
  expect_identical(
    unname(g[se_row[1L, 1L] + 0:1, head[1L, 2L] - 1L]),
    c("", "")
  )
})

test_that("a column of partial_p that mixes tests names them in the note", {
  skip_on_cran()
  d <- .pp_data()
  tab <- function(show, ...) {
    table_regression_outcomes(
      outcomes = list(
        mpg = lm(mpg ~ cyl, data = d),
        am = glm(am ~ cyl, data = d, family = binomial)
      ),
      exposure = cyl,
      show_columns = show,
      ...
    )
  }
  last <- function(x) utils::tail(names(x), 1L)
  # One test per outcome: the header names neither, the note both.
  tbl <- tab(c("b", "partial_p"))
  expect_identical(last(tbl), "p")
  out <- capture.output(print(tbl))
  expect_match(out, "\u2502   B       p   $", all = FALSE)
  note <- paste(out, collapse = " ")
  expect_match(
    note,
    "). p: p-values adjusted across the 2 outcomes for 2 tests (Holm method).",
    fixed = TRUE
  )
  expect_match(note, nb("F = partial F statistic (Type II)"), fixed = TRUE)
  expect_match(
    note,
    nb("\u03C7\u00B2 = partial likelihood-ratio chi-squared (Type II)"),
    fixed = TRUE
  )
  # Beside the p-values of the coefficients, two columns never share "p".
  both <- "p (F, \u03C7\u00B2)"
  expect_identical(last(tab(c("b", "p", "partial_p"))), both)
  adj <- tab(c("b", "p_adj", "partial_p"))
  expect_identical(last(adj), "p adj. (F, \u03C7\u00B2)")
  expect_match(
    paste(capture.output(print(adj)), collapse = " "),
    "p adj. (F, \u03C7\u00B2): p-values adjusted across the 2 outcomes",
    fixed = TRUE
  )
  # A single test keeps its header.
  same <- table_regression_outcomes(
    outcomes = list(
      mpg = lm(mpg ~ cyl, data = d),
      qsec = lm(qsec ~ cyl, data = d)
    ),
    exposure = cyl,
    show_columns = c("b", "partial_p")
  )
  expect_identical(last(same), "p (F)")
})
