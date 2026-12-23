# table_regression_uv(): the univariable screening table -- the
# gtsummary::tbl_uvregression + tbl_merge layout (spec:
# dev/uvregression_spec.md, validated 2026-07-09).
#
# Oracle provenance (constants pinned 2026-07-09): gtsummary 2.5.1,
#   tbl_uvregression(sochealth[, c("smoking", "age", "bmi", "sex")],
#     method = glm, y = smoking, method.args = list(family = binomial()),
#     exponentiate = TRUE, hide_n = FALSE)
# estimate and p.value agree with spicy to 12 decimals; N_obs matches
# (age 1175, bmi 1163, sex 1175). CIs are NOT cross-compared: gtsummary
# profiles the likelihood while spicy reports Wald intervals (the
# documented convention) -- they differ in the 5th decimal here.

.uv_soc <- function() {
  sochealth[, c("smoking", "age", "bmi", "sex", "region", "wellbeing_score")]
}


# ---- 1. Numeric oracle: per-predictor fits + pinned gtsummary ------------

test_that("univariable rows reproduce the per-predictor glm fits exactly", {
  d <- .uv_soc()
  t_uv <- table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi, sex),
    exponentiate = TRUE,
    multivariable = FALSE
  )
  td <- broom::tidy(t_uv)

  for (v in c("age", "bmi")) {
    f <- stats::glm(
      stats::reformulate(v, "smoking"),
      family = stats::binomial(),
      data = d
    )
    sm <- summary(f)$coefficients
    expect_equal(
      td$estimate[td$term == v],
      exp(unname(stats::coef(f)[v])),
      tolerance = 1e-12
    )
    # Wald CI: exp of the link-scale interval.
    ci <- exp(stats::confint.default(f)[v, ])
    expect_equal(td$conf.low[td$term == v], unname(ci[1]), tolerance = 1e-9)
    expect_equal(td$conf.high[td$term == v], unname(ci[2]), tolerance = 1e-9)
    # SE on the exp scale is the delta-method OR-scale SE.
    expect_equal(
      td$std.error[td$term == v],
      exp(unname(stats::coef(f)[v])) * unname(sm[v, 2]),
      tolerance = 1e-9
    )
    expect_equal(td$p.value[td$term == v], unname(sm[v, 4]), tolerance = 1e-12)
  }
  f_sex <- stats::glm(smoking ~ sex, family = stats::binomial(), data = d)
  expect_equal(
    td$estimate[td$term == "sexMale"],
    exp(unname(stats::coef(f_sex)["sexMale"])),
    tolerance = 1e-12
  )

  # gtsummary 2.5.1 pinned constants (provenance in the file header).
  expect_equal(td$estimate[td$term == "age"], 1.005119471382, tolerance = 1e-9)
  expect_equal(td$p.value[td$term == "age"], 0.291844336359, tolerance = 1e-9)
  expect_equal(td$estimate[td$term == "bmi"], 0.997710907231, tolerance = 1e-9)
  expect_equal(td$p.value[td$term == "bmi"], 0.905265160667, tolerance = 1e-9)
  expect_equal(
    td$estimate[td$term == "sexMale"],
    0.948697550820,
    tolerance = 1e-9
  )
  expect_equal(
    td$p.value[td$term == "sexMale"],
    0.712535321339,
    tolerance = 1e-9
  )
})


test_that("the multivariable column equals the full fit exactly", {
  d <- .uv_soc()
  t_uv <- table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi, sex)
  )
  td <- broom::tidy(t_uv)
  expect_setequal(unique(td$model_id), c("Univariable", "Multivariable"))

  f <- stats::glm(
    smoking ~ age + bmi + sex,
    family = stats::binomial(),
    data = d
  )
  sm <- summary(f)$coefficients
  for (v in c("age", "bmi", "sexMale")) {
    row <- td$model_id == "Multivariable" & td$term == v
    expect_equal(td$estimate[row], unname(stats::coef(f)[v]), tolerance = 1e-12)
    expect_equal(td$p.value[row], unname(sm[v, 4]), tolerance = 1e-12)
  }
})


# ---- 2. N column + sample-size disclosure --------------------------------

test_that("per-predictor N is shown and the differing-N note fires", {
  skip_on_cran()
  d <- .uv_soc()
  out <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = smoking,
        method = "glm",
        predictors = c(age, bmi, sex)
      )
    )),
    collapse = "\n"
  )
  # bmi has 12 missing values -> its own complete cases differ.
  expect_match(out, "n varies by predictor (1163\u20131175)", fixed = TRUE)
  expect_match(out, "1175")
  expect_match(out, "1163")
})


test_that("equal Ns produce no disclosure note", {
  d <- .uv_soc()
  out <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = smoking,
        method = "glm",
        predictors = c(age, sex)
      )
    )),
    collapse = "\n"
  )
  expect_false(grepl("its own complete cases", out, fixed = TRUE))
  expect_false(grepl("common complete cases", out, fixed = TRUE))
})


test_that("complete_cases = TRUE forces the common sample and says so", {
  d <- .uv_soc()
  t_cc <- table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi),
    complete_cases = TRUE,
    multivariable = FALSE
  )
  out <- paste(capture.output(print(t_cc)), collapse = "\n")
  expect_match(
    out,
    "All models fit on the 1163 common complete cases.",
    fixed = TRUE
  )
  # Each univariable fit now runs on the common sample, not its own.
  dcc <- d[stats::complete.cases(d[, c("smoking", "age", "bmi")]), ]
  f <- stats::glm(smoking ~ age, family = stats::binomial(), data = dcc)
  td <- broom::tidy(t_cc)
  expect_equal(
    td$estimate[td$term == "age"],
    unname(stats::coef(f)["age"]),
    tolerance = 1e-12
  )
})


# ---- 3. Layout contract ---------------------------------------------------

test_that("screen-only tables carry no empty fit-stat rows", {
  skip_on_cran()
  d <- .uv_soc()
  out <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = smoking,
        method = "glm",
        predictors = c(age, bmi),
        multivariable = FALSE
      )
    )),
    collapse = "\n"
  )
  expect_false(grepl("AIC", out, fixed = TRUE))
  # With the multivariable merge the fit stats come back (its own n/AIC).
  out2 <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = smoking,
        method = "glm",
        predictors = c(age, bmi)
      )
    )),
    collapse = "\n"
  )
  expect_match(out2, "AIC", fixed = TRUE)
})


test_that("the structured body carries no empty fit-stat rows either", {
  skip_on_cran()
  d <- .uv_soc()
  df <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    method = "lm",
    predictors = c(age, bmi),
    multivariable = FALSE
  )
  st <- as_structured(df)
  expect_false(any(st$body$.row_role == "fit_stat"))
  # Positive control for the label half: `.row_role` is drift-proof, the
  # two typed-out stubs are not. Pin that both name real fit-stat rows
  # when the screen is asked for them.
  with_stats <- as_structured(
    table_regression_uv(
      d,
      outcome = wellbeing_score,
      method = "lm",
      predictors = c(age, bmi),
      show_fit_stats = c("nobs", "aic")
    )
  )
  expect_true(all(c("n", "AIC") %in% trimws(with_stats$body$Variable)))
  expect_false(any(st$body$Variable %in% c("n", "AIC")))

  skip_if_not_installed("tinytable")
  tt <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    method = "lm",
    predictors = c(age, bmi),
    multivariable = FALSE,
    output = "tinytable"
  )
  empty <- apply(tt@data[, -1L, drop = FALSE], 1L, function(r) {
    all(!nzchar(trimws(r)))
  })
  expect_false(any(empty))

  # The multivariable merge still fills (and keeps) its own fit stats.
  tt2 <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    method = "lm",
    predictors = c(age, bmi),
    output = "tinytable"
  )
  stubs <- trimws(tt2@data[[1L]])
  expect_true("n" %in% stubs)
  fit_row <- unlist(tt2@data[stubs == "n", -1L, drop = FALSE])
  expect_true(any(nzchar(trimws(fit_row))))
})


test_that("the N column is a count: no decimals whatever `digits`", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  d <- .uv_soc()
  n_cells <- function(digits) {
    tt <- table_regression_uv(
      d,
      outcome = wellbeing_score,
      method = "lm",
      predictors = c(age, bmi),
      multivariable = FALSE,
      digits = digits,
      show_columns = c("n", "b", "ci", "p"),
      output = "tinytable"
    )
    # Decimal-alignment padding uses figure spaces (U+2007), which the
    # default trimws() whitespace class does not cover.
    trimws(tt@data[[2L]], whitespace = "[\\h\\v]")
  }
  expect_identical(n_cells(2L), c("1200", "1188"))
  expect_identical(n_cells(3L), c("1200", "1188"))
})


# ---- 2b. The per-fit R^2 columns (spec: dev/uv_r2_colonne_spec.md) -------
#
# Oracle: `summary(lm(y ~ x))$r.squared` / `$adj.r.squared` on each
# predictor's own fit -- the quantity the column claims to report. The
# comparison runs on the UNROUNDED values of the structured body, so the
# 2-decimal display cannot hide a wrong number.

test_that("the r2 / adj_r2 tokens carry each predictor's own R-squared", {
  skip_on_cran()
  d <- .uv_soc()
  preds <- c("age", "bmi", "sex")
  df <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    method = "lm",
    predictors = c(age, bmi, sex),
    multivariable = FALSE,
    show_columns = c("b", "ci", "p", "r2", "adj_r2")
  )
  st <- as_structured(df)
  r2_col <- grep("(^|: )R²$", names(st$body), value = TRUE)
  adj_col <- grep("Adj\\. R²$", names(st$body), value = TRUE)
  expect_length(r2_col, 1L)
  expect_length(adj_col, 1L)

  oracle <- lapply(preds, function(p) {
    sm <- summary(stats::lm(
      stats::reformulate(p, response = "wellbeing_score"),
      data = d
    ))
    c(r2 = unname(sm$r.squared), adj_r2 = unname(sm$adj.r.squared))
  })
  # One value per predictor BLOCK, in block order (the factor `sex`
  # carries it on its first non-reference level row, exactly like N).
  got_r2 <- st$body[[r2_col]][!is.na(st$body[[r2_col]])]
  got_adj <- st$body[[adj_col]][!is.na(st$body[[adj_col]])]
  expect_equal(
    got_r2,
    vapply(oracle, `[[`, numeric(1), "r2"),
    tolerance = 1e-10
  )
  expect_equal(
    got_adj,
    vapply(oracle, `[[`, numeric(1), "adj_r2"),
    tolerance = 1e-10
  )

  # The workaround this token replaces: in a one-predictor model the
  # partial eta^2 IS the R^2 (spec demonstration), so the two columns
  # agree to machine precision -- but only the R^2 header is honest
  # about which quantity a univariable screen shows.
  eta <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    method = "lm",
    predictors = c(age, bmi, sex),
    multivariable = FALSE,
    show_columns = c("b", "partial_eta2")
  )
  eta_st <- as_structured(eta)
  eta_col <- grep("η²", names(eta_st$body), value = TRUE)[1L]
  eta_vals <- eta_st$body[[eta_col]][!is.na(eta_st$body[[eta_col]])]
  expect_equal(eta_vals, got_r2, tolerance = 1e-10)
})


test_that("the R-squared column is one value per block, blank elsewhere", {
  d <- .uv_soc()
  tbl <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    method = "lm",
    predictors = c(age, sex),
    multivariable = FALSE,
    show_columns = c("n", "b", "p", "r2")
  )
  # The printed table: its columns are the displayed cells.
  body <- structure(tbl, class = "data.frame")
  r2_col <- grep("(^|: )R²$", names(body), value = TRUE)
  expect_length(r2_col, 1L)
  cells <- trimws(body[[r2_col]], whitespace = "[\\h\\v]")
  # The age row and the "sex:" header row carry a value: the R-squared of
  # a factor's own model belongs to the whole factor, so it sits on its
  # header row, once.
  expect_identical(sum(nzchar(cells) & cells != "–"), 2L)
  expect_true(nzchar(cells[body$Variable == "sex:"]))
  # Blank, never an en-dash, on the level rows (the N convention).
  expect_identical(cells[trimws(body$Variable) == "Male"], "")
})


test_that("the multivariable side keeps R-squared as a fit-stat row", {
  d <- .uv_soc()
  tbl <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    method = "lm",
    predictors = c(age, bmi),
    show_columns = c("n", "b", "p", "r2")
  )
  # The printed table: its columns are the displayed cells.
  body <- structure(tbl, class = "data.frame")
  # One R^2 COLUMN only -- the univariable one; the multivariable group
  # reports a single model-level value, so it stays a row.
  expect_length(grep("(^|: )R²$", names(body), value = TRUE), 1L)
  expect_match(names(body)[grep("(^|: )R²$", names(body))], "^Univariable")
  stubs <- trimws(body$Variable)
  expect_true("R²" %in% stubs)
  m_full <- stats::lm(wellbeing_score ~ age + bmi, data = d)
  st <- as_structured(tbl)
  fit_row <- which(trimws(st$body$Variable) == "R²")
  multi_col <- grep("^Multivariable: B$", names(st$body))
  expect_equal(
    st$body[[multi_col]][fit_row],
    summary(m_full)$r.squared,
    tolerance = 1e-10
  )

  # A single model (no screen) has nothing to put in the column: the
  # call is refused, as for the N column, and points to the fit statistic.
  for (tk in c("r2", "adj_r2")) {
    err <- expect_error(
      table_regression(m_full, show_columns = c("b", tk)),
      class = "spicy_invalid_input"
    )
    expect_match(
      conditionMessage(err),
      sprintf("fit statistic `\"%s\"` of `show_fit_stats`", tk),
      fixed = TRUE
    )
  }
})


test_that("the R-squared column follows `fit_digits`, like the R2 row", {
  d <- .uv_soc()
  # The displayed cells of the R² column of the printed table.
  r2_cells <- function(...) {
    body <- table_regression_uv(
      d,
      outcome = wellbeing_score,
      method = "lm",
      predictors = c(age, bmi),
      multivariable = FALSE,
      show_columns = c("b", "r2"),
      ...
    )
    trimws(body[[grep("(^|: )R²$", names(body))]], whitespace = "[\\h\\v]")
  }
  expect_identical(r2_cells(), c("0.00", "0.02"))
  expect_identical(r2_cells(fit_digits = 4L), c("0.0015", "0.0202"))
  # `digits` governs the estimates, not the variance explained -- the
  # same split the fit-statistics rows already apply.
  expect_identical(r2_cells(digits = 4L), c("0.00", "0.02"))
})


test_that("the R-squared tokens are refused where the quantity is not defined", {
  d <- .uv_soc()
  expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = c(age, bmi),
      show_columns = c("b", "r2")
    ),
    "r2",
    class = "spicy_invalid_input"
  )
  # ... and the message names the reason (a pseudo-R^2 would be
  # ambiguous), with the way to ask for one by name.
  err <- tryCatch(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = c(age, bmi),
      show_columns = c("b", "adj_r2")
    ),
    error = function(e) e
  )
  expect_match(conditionMessage(err), "pseudo-R", fixed = TRUE)
  expect_match(conditionMessage(err), "pseudo_r2_mcfadden", fixed = TRUE)
})


test_that("intercepts are hidden by default; show_intercept shows both
           sides", {
  d <- .uv_soc()
  td <- broom::tidy(table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, sex)
  ))
  expect_false(any(td$is_intercept))
  td2 <- broom::tidy(table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, sex),
    show_intercept = TRUE
  ))
  ic <- td2[td2$is_intercept, ]
  # One intercept per univariable block (unique per-block terms) plus
  # the multivariable model's own.
  expect_identical(nrow(ic), 3L)
  expect_identical(sum(ic$model_id == "Univariable"), 2L)
  expect_identical(sum(ic$model_id == "Multivariable"), 1L)
})


test_that("show_intercept is an explicit formal and validates its input", {
  # The flipped default relative to table_regression() lives in the
  # signature, not buried in `...`.
  expect_identical(formals(table_regression_uv)$show_intercept, FALSE)
  d <- .uv_soc()
  expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = c(age, sex),
      show_intercept = NA
    ),
    class = "spicy_invalid_input"
  )
})


test_that("labels pass through to the row stubs", {
  d <- .uv_soc()
  out <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = smoking,
        method = "glm",
        predictors = c(age, sex),
        labels = c(age = "Age (years)"),
        multivariable = FALSE
      )
    )),
    collapse = "\n"
  )
  expect_match(out, "Age (years)", fixed = TRUE)
})


test_that("labels: names by default, the label attributes with TRUE (decision 54)", {
  skip_on_cran()
  d <- .uv_soc()
  out0 <- table_regression_uv(d, wellbeing_score, c(age, sex))
  expect_match(attr(out0, "title"), ": wellbeing_score$")
  expect_true(all(c("age", "sex:", "  Male") %in% out0$Variable))
  out1 <- table_regression_uv(d, wellbeing_score, c(age, sex), labels = TRUE)
  expect_match(
    attr(out1, "title"),
    ": WHO-5 wellbeing index (0-100)",
    fixed = TRUE
  )
  expect_true(all(c("Age (years)", "Sex:", "  Male") %in% out1$Variable))
  expect_false(any(c("age", "sex:") %in% out1$Variable))
  # The screen's own complete-case subset keeps the labels of a plain
  # data.frame, whose `[` drops them.
  out2 <- table_regression_uv(
    as.data.frame(d),
    wellbeing_score,
    c(age, sex),
    labels = TRUE,
    complete_cases = TRUE
  )
  expect_identical(out2$Variable, out1$Variable)
  # The title of a recoded binary outcome keeps the outcome's label.
  lpm <- table_regression_uv(d, smoking, age, method = "lm", labels = TRUE)
  expect_match(attr(lpm, "title"), ": Current smoker$")
  # A named vector: by column and by coefficient, the rest stays names.
  out3 <- table_regression_uv(
    d,
    wellbeing_score,
    c(age, sex),
    labels = c(age = "Age", sexMale = "Men")
  )
  expect_true(all(c("Age", "sex:", "  Men") %in% out3$Variable))
})


test_that("labels: NULL and unnamed vectors are errors", {
  d <- .uv_soc()
  expect_error(
    table_regression_uv(d, wellbeing_score, age, labels = NULL),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_uv(d, wellbeing_score, age, labels = "Age"),
    class = "spicy_invalid_input"
  )
})


test_that("rank-deficient predictors stay visible as dropped rows", {
  skip_on_cran()
  d <- .uv_soc()
  d$const <- 1
  out <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = smoking,
        method = "glm",
        predictors = c(age, const),
        multivariable = FALSE
      )
    )),
    collapse = "\n"
  )
  expect_match(out, "const")
  expect_match(out, "Rank-deficient")
})


# ---- 4. Multiplicity: the screen is ONE p-adjust family ------------------

test_that("p_adjust adjusts within the screen family and within the
           multivariable family separately", {
  skip_on_cran()
  d <- .uv_soc()
  raw <- broom::tidy(table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi, sex)
  ))
  adj <- broom::tidy(table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi, sex),
    p_adjust = "holm"
  ))
  for (g in c("Univariable", "Multivariable")) {
    p_r <- raw$p.value[raw$model_id == g]
    p_a <- adj$p.value[adj$model_id == g]
    expect_equal(p_a, stats::p.adjust(p_r, "holm"), tolerance = 1e-12)
  }
})


# ---- 5. Robust vcov passthrough ------------------------------------------

test_that("HC3 flows through to every univariable fit", {
  skip_on_cran()
  d <- .uv_soc()
  t_hc <- table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi),
    vcov = "HC3",
    multivariable = FALSE
  )
  td <- broom::tidy(t_hc)
  f <- stats::glm(smoking ~ age, family = stats::binomial(), data = d)
  se <- sqrt(diag(sandwich::vcovHC(f, type = "HC3")))["age"]
  expect_equal(td$std.error[td$term == "age"], unname(se), tolerance = 1e-9)
  out <- paste(capture.output(print(t_hc)), collapse = "\n")
  expect_match(out, "heteroskedasticity-robust (HC3)", fixed = TRUE)
})

test_that("an unknown vcov lists the values of the fits the screen wraps", {
  skip_on_cran()
  d <- .uv_soc()
  msg <- conditionMessage(expect_error(
    table_regression_uv(
      d,
      outcome = wellbeing_score,
      method = "lm",
      predictors = c(age, bmi),
      vcov = "foo"
    ),
    class = "spicy_invalid_input"
  ))
  expect_match(msg, "Unknown `vcov` type(s): \"foo\".", fixed = TRUE)
  expect_match(msg, "\"HC0\", \"HC1\"", fixed = TRUE)
  # CR1S is a value of lm() alone.
  expect_match(msg, "\"CR1S\"", fixed = TRUE)
  msg <- conditionMessage(expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = c(age, bmi),
      vcov = "foo"
    ),
    class = "spicy_invalid_input"
  ))
  expect_match(msg, "\"HC0\", \"HC1\"", fixed = TRUE)
  expect_no_match(msg, "CR1S", fixed = TRUE)
})

test_that("a screen asked for a dispersion row is refused, naming the families", {
  skip_on_cran()
  d <- .uv_soc()
  err <- expect_error(
    table_regression_uv(
      d,
      outcome = wellbeing_score,
      predictors = c(age, bmi),
      show_fit_stats = c("nobs", "theta")
    ),
    class = "spicy_invalid_input"
  )
  expect_match(
    conditionMessage(err),
    "defined only for NB2 negative-binomial fits",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err),
    "no model in the table is one",
    fixed = TRUE
  )
})


test_that("CR2 clusters align to each fit's own sample (differing Ns)", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  d <- .uv_soc()
  t_cr <- table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi),
    vcov = "CR2",
    cluster = d$region
  )
  td <- broom::tidy(t_cr)
  # Univariable bmi: its own complete cases (12 bmi values are missing).
  cc_bmi <- !is.na(d$bmi) & !is.na(d$smoking)
  f_bmi <- stats::glm(smoking ~ bmi, family = stats::binomial(), data = d)
  se_uv <- sqrt(diag(clubSandwich::vcovCR(
    f_bmi,
    cluster = d$region[cc_bmi],
    type = "CR2"
  )))["bmi"]
  expect_equal(
    td$std.error[td$term == "bmi" & td$model_id == "Univariable"],
    unname(se_uv),
    tolerance = 1e-9
  )
  # Multivariable: the full fit's complete cases.
  cc_m <- stats::complete.cases(d[, c("smoking", "age", "bmi")])
  f_m <- stats::glm(smoking ~ age + bmi, family = stats::binomial(), data = d)
  se_m <- sqrt(diag(clubSandwich::vcovCR(
    f_m,
    cluster = d$region[cc_m],
    type = "CR2"
  )))["bmi"]
  expect_equal(
    td$std.error[td$term == "bmi" & td$model_id == "Multivariable"],
    unname(se_m),
    tolerance = 1e-9
  )
})


test_that("cluster contract: one value per row of `data`", {
  d <- .uv_soc()
  expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = age,
      vcov = "CR2",
      cluster = d$region[1:100]
    ),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = age,
      vcov = "CR2",
      cluster = list(d$region)
    ),
    class = "spicy_invalid_input"
  )
  # complete_cases subsets the cluster vector alongside the data.
  skip_if_not_installed("clubSandwich")
  t_cc <- table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi),
    vcov = "CR2",
    cluster = d$region,
    complete_cases = TRUE,
    multivariable = FALSE
  )
  expect_s3_class(t_cc, "spicy_regression_table")
})


# ---- 6. method = "lm", titles ---------------------------------------------

test_that("method = 'lm' fits linear screens with the matching title", {
  d <- .uv_soc()
  t_lm <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    predictors = c(age, sex),
    method = "lm"
  )
  out <- paste(capture.output(print(t_lm)), collapse = "\n")
  expect_match(
    out,
    "Univariable and multivariable linear regression: wellbeing_score",
    fixed = TRUE
  )
  td <- broom::tidy(t_lm)
  f <- stats::lm(wellbeing_score ~ age, data = d)
  expect_equal(
    td$estimate[td$term == "age" & td$model_id == "Univariable"],
    unname(stats::coef(f)["age"]),
    tolerance = 1e-12
  )
})


test_that("default titles follow the family; custom title wins", {
  skip_on_cran()
  d <- .uv_soc()
  out1 <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = smoking,
        method = "glm",
        predictors = age,
        multivariable = FALSE
      )
    )),
    collapse = "\n"
  )
  expect_match(
    out1,
    "Univariable logistic regression screen: smoking",
    fixed = TRUE
  )
  out2 <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = smoking,
        method = "glm",
        predictors = age,
        family = stats::binomial("probit")
      )
    )),
    collapse = "\n"
  )
  expect_match(
    out2,
    "Univariable and multivariable probit regression: smoking",
    fixed = TRUE
  )
  out3 <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = smoking,
        method = "glm",
        predictors = age,
        title = "Table 2. Smoking correlates"
      )
    )),
    collapse = "\n"
  )
  expect_match(out3, "Table 2. Smoking correlates", fixed = TRUE)
  # Poisson gets its proper name; families off the switch fall back to
  # the family string.
  d$visits <- round(d$wellbeing_score / 10)
  out4 <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = visits,
        predictors = age,
        family = stats::poisson()
      )
    )),
    collapse = "\n"
  )
  expect_match(
    out4,
    "Univariable and multivariable Poisson regression: visits",
    fixed = TRUE
  )
  # gaussian/identity glm is lm by another name: the screen points at
  # its own argument instead of the generic "refit with lm()" caveat.
  expect_error(
    table_regression_uv(
      d,
      outcome = wellbeing_score,
      predictors = age,
      family = stats::gaussian()
    ),
    class = "spicy_invalid_input"
  )
  # Families off the title switch fall back to the family name.
  d$wb1 <- d$wellbeing_score + 1
  out5 <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = wb1,
        predictors = age,
        family = stats::Gamma(link = "log")
      )
    )),
    collapse = "\n"
  )
  expect_match(
    out5,
    "Univariable and multivariable gamma regression: wb1",
    fixed = TRUE
  )
})


# ---- 7. Input validation ---------------------------------------------------

test_that("invalid inputs are refused with clear errors", {
  d <- .uv_soc()
  expect_error(
    table_regression_uv(
      1:5,
      outcome = smoking,
      method = "glm",
      predictors = age
    ),
    class = "spicy_invalid_data"
  )
  expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = age,
      multivariable = NA
    ),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = age,
      complete_cases = "yes"
    ),
    class = "spicy_invalid_input"
  )
  # The outcome named in `predictors` is refused (it was dropped).
  err <- expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = smoking
    ),
    class = "spicy_invalid_input"
  )
  expect_false(inherits(err, "spicy_missing_column"))
  expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = age,
      nested = TRUE
    ),
    class = "spicy_invalid_input"
  )
})


test_that("a failing univariable fit is reported with the predictor name", {
  d <- .uv_soc()
  d$broken <- factor(rep("only-level", nrow(d)))
  expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = c(age, broken),
      multivariable = FALSE
    ),
    class = "spicy_invalid_data"
  )
})


test_that("a failing multivariable fit is reported as such", {
  d <- .uv_soc()
  n <- nrow(d)
  # Disjoint missingness: each univariable fit has ~n/2 complete cases,
  # the joint fit has zero.
  d$x1 <- d$age
  d$x2 <- d$age
  d$x1[seq_len(floor(n / 2))] <- NA
  d$x2[seq(floor(n / 2) + 1L, n)] <- NA
  expect_error(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = c(x1, x2)
    ),
    class = "spicy_invalid_data"
  )
})


test_that("`...` takes the arguments of table_regression(), by full name", {
  d <- .uv_soc()
  err <- expect_error(
    table_regression_uv(d, outcome = bmi, predictors = age, nope_arg = 1),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "`nope_arg`", fixed = TRUE)
  expect_identical(rlang::call_name(conditionCall(err)), "table_regression_uv")
  # The call is the screen's, not the deparse of table_regression().
  expect_lt(nchar(paste(deparse(conditionCall(err)), collapse = "")), 200L)
  # A partial name is refused with the full one, never matched to it.
  err <- expect_error(
    table_regression_uv(d, outcome = bmi, predictors = age, effect_size = TRUE),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "`effect_size_digits`", fixed = TRUE)
  expect_error(
    table_regression_uv(d, outcome = bmi, predictors = age, models = 1),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_uv(d, outcome = bmi, predictors = age, 3),
    class = "spicy_invalid_input"
  )
  # A full name passes through.
  expect_s3_class(
    table_regression_uv(d, outcome = bmi, predictors = age, digits = 3L),
    "spicy_regression_table"
  )
})

test_that("an error raised in table_regression() names table_regression_uv()", {
  skip_on_cran()
  d <- .uv_soc()
  for (cl in list(
    quote(table_regression_uv(d, bmi, predictors = age, align = "left")),
    quote(table_regression_uv(d, bmi, predictors = age, p_digits = 0)),
    quote(table_regression_uv(d, bmi, predictors = age, ci_level = 2)),
    quote(table_regression_uv(d, bmi, predictors = c(age, nope)))
  )) {
    err <- tryCatch(eval(cl), error = identity)
    expect_s3_class(err, "spicy_error")
    expect_identical(
      rlang::call_name(conditionCall(err)),
      "table_regression_uv",
      info = deparse(cl)
    )
  }
})

test_that("a survey design is refused with the design-based route", {
  skip_on_cran()
  skip_if_not_installed("survey")
  des <- survey::svydesign(ids = ~1, weights = ~weight, data = sochealth)
  err <- expect_error(
    table_regression_uv(des, outcome = bmi, predictors = age),
    class = "spicy_wrong_regime"
  )
  expect_s3_class(err, "spicy_invalid_data")
  expect_match(conditionMessage(err), "svyglm", fixed = TRUE)
})

test_that("the outcome is auto-dropped from tidyselect predictors", {
  skip_on_cran()
  d <- .uv_soc()[, c("smoking", "age", "sex")]
  td <- broom::tidy(table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = dplyr::everything(),
    multivariable = FALSE
  ))
  expect_false(any(grepl("smoking", td$term)))
  expect_setequal(td$term, c("age", "sexMale"))
})


# ---- 8. Snapshot: the flagship layout -------------------------------------

test_that("console snapshot: screen + multivariable merge", {
  skip_on_cran()
  d <- .uv_soc()
  # Wide enough for the two column groups on one panel (the default
  # test width of 80 splits a continuation panel; panel splitting has
  # its own tests in test-ascii_panel_polish.R).
  withr::local_options(width = 130)
  expect_snapshot(print(
    table_regression_uv(
      d,
      outcome = smoking,
      method = "glm",
      predictors = c(age, bmi, sex),
      exponentiate = TRUE
    )
  ))
})


test_that("the footer names the cluster column through the wrapper", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  d <- .uv_soc()
  out <- paste(
    capture.output(print(
      table_regression_uv(
        d,
        outcome = smoking,
        method = "glm",
        predictors = c(age, bmi),
        vcov = "CR2",
        cluster = d$region
      )
    )),
    collapse = "\n"
  )
  expect_match(out, "clusters by region", fixed = TRUE)
})

test_that("family with method = 'lm': non-gaussian refused, gaussian ignored with a warning", {
  skip_on_cran()
  set.seed(42)
  df <- data.frame(
    y = rnorm(40),
    age = rnorm(40, 50, 10),
    sex = factor(rep(c("F", "M"), 20))
  )
  expect_error(
    table_regression_uv(
      df,
      outcome = y,
      predictors = c(age, sex),
      method = "lm",
      family = binomial()
    ),
    "not meaningful",
    class = "spicy_invalid_input"
  )
  expect_warning(
    out <- table_regression_uv(
      df,
      outcome = y,
      predictors = c(age, sex),
      method = "lm",
      family = gaussian()
    ),
    class = "spicy_ignored_arg"
  )
  expect_s3_class(out, "spicy_regression_table")
})


# ---- 9. The 0.13 default: linear screen (Mood-aligned) --------------------

test_that("default method is the linear screen on a continuous outcome", {
  d <- sochealth[1:300, ]
  t_lin <- expect_no_warning(
    table_regression_uv(
      d,
      outcome = wellbeing_score,
      predictors = c(age, sex),
      multivariable = FALSE
    )
  )
  td <- broom::tidy(t_lin)
  f_age <- stats::lm(wellbeing_score ~ age, data = d)
  expect_equal(
    td$estimate[td$term == "age"][1],
    unname(stats::coef(f_age)[["age"]]),
    tolerance = 1e-10
  )
  expect_match(attr(t_lin, "title"), "linear regression screen", fixed = TRUE)
})

test_that("binary outcome under the default warns (LPM) and fits lm", {
  d <- sochealth[1:300, ]
  expect_warning(
    t_lpm <- table_regression_uv(
      d,
      outcome = smoking,
      predictors = age,
      multivariable = FALSE
    ),
    class = "spicy_model_choice"
  )
  td <- broom::tidy(t_lpm)
  f <- stats::lm(as.integer(smoking == "Yes") ~ age, data = d)
  expect_equal(
    abs(td$estimate[td$term == "age"][1]),
    abs(unname(stats::coef(f)[["age"]])),
    tolerance = 1e-10
  )
})

test_that("explicit method = 'lm' on a binary outcome stays silent", {
  d <- sochealth[1:300, ]
  expect_no_warning(
    table_regression_uv(
      d,
      outcome = smoking,
      predictors = age,
      method = "lm",
      multivariable = FALSE
    )
  )
})

test_that("family without method selects the glm screen (0.12 calls intact)", {
  skip_on_cran()
  d <- sochealth[1:300, ]
  t_fam <- expect_no_warning(
    table_regression_uv(
      d,
      outcome = smoking,
      predictors = age,
      family = stats::binomial(),
      multivariable = FALSE
    )
  )
  t_glm <- table_regression_uv(
    d,
    outcome = smoking,
    predictors = age,
    method = "glm",
    multivariable = FALSE
  )
  expect_equal(broom::tidy(t_fam)$estimate, broom::tidy(t_glm)$estimate)
  expect_match(attr(t_fam, "title"), "logistic", ignore.case = TRUE)
})

test_that("family is normalized like stats::glm(): object, name, constructor", {
  skip_on_cran()
  d <- sochealth[1:300, ]
  fit_with <- function(fam) {
    table_regression_uv(
      d,
      outcome = smoking,
      predictors = age,
      family = fam,
      multivariable = FALSE
    )
  }
  t_obj <- fit_with(stats::binomial())
  t_str <- fit_with("binomial")
  t_fun <- fit_with(stats::binomial)
  expect_equal(broom::tidy(t_str)$estimate, broom::tidy(t_obj)$estimate)
  expect_equal(broom::tidy(t_fun)$estimate, broom::tidy(t_obj)$estimate)
  # all three forms route the screen to glm, so the title is logistic
  expect_match(attr(t_str, "title"), "logistic", ignore.case = TRUE)
  expect_match(attr(t_fun, "title"), "logistic", ignore.case = TRUE)
})

test_that("an invalid family is refused up front with a classed error", {
  d <- sochealth[1:100, ]
  for (bad in list("not_a_family", 42, list(family = "binomial"), mean)) {
    expect_error(
      table_regression_uv(
        d,
        outcome = smoking,
        predictors = age,
        family = bad,
        multivariable = FALSE
      ),
      "must be a stats::family",
      class = "spicy_invalid_input"
    )
  }
})

test_that("a >2-level outcome under the default is refused with guidance", {
  expect_error(
    table_regression_uv(
      sochealth[1:200, ],
      outcome = education,
      predictors = age,
      multivariable = FALSE
    ),
    class = "spicy_invalid_data"
  )
})


# ============================================================================
# Phase 3 matrix – rd-uv-estimands: family gates, LPM coding, contract
# ============================================================================

test_that("gaussian identity is refused for the glm screen in all three forms", {
  skip_on_cran()
  # rd-uv-estimands:gaussian-identity-refused-glm
  d <- .uv_soc()
  for (ff in list(stats::gaussian(), "gaussian", stats::gaussian)) {
    expect_error(
      table_regression_uv(
        d,
        outcome = wellbeing_score,
        predictors = c(age, bmi),
        method = "glm",
        family = ff
      ),
      regexp = 'method = "lm"',
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
  # A non-identity gaussian link is NOT caught by this gate.
  set.seed(41)
  dpos <- data.frame(y = rexp(60) + 1, x = rnorm(60))
  out <- table_regression_uv(
    dpos,
    outcome = y,
    predictors = c(x),
    method = "glm",
    family = stats::gaussian("log"),
    output = "long"
  )
  expect_true("x" %in% out$term)
})

test_that("method = 'lm' + non-gaussian family points at the glm screen", {
  # rd-uv-estimands:lm-nongaussian-family-refused (message half; the
  # class half is pinned in "family with method = 'lm'" above)
  d <- .uv_soc()
  expect_error(
    table_regression_uv(
      d,
      outcome = wellbeing_score,
      predictors = c(age),
      method = "lm",
      family = stats::binomial()
    ),
    regexp = 'method = "glm"',
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a 3-level factor with two observed levels passes the linear screen", {
  skip_on_cran()
  # rd-uv-estimands:lm-multilevel-outcome-refused ('observed levels'
  # nuance; the >2-observed refusal is pinned above)
  set.seed(31)
  n <- 80
  d <- data.frame(
    y = factor(sample(c("a", "b"), n, TRUE), levels = c("a", "b", "c")),
    x = rnorm(n)
  )
  out <- NULL
  expect_warning(
    out <- table_regression_uv(
      d,
      outcome = y,
      predictors = c(x),
      output = "long"
    ),
    class = "spicy_model_choice"
  )
  # The screen fit an LPM on the second OBSERVED level ("b").
  expect_equal(
    out$estimate[out$term == "x" & out$model_id == "Univariable"],
    unname(coef(lm(as.integer(y == "b") ~ x, data = d))["x"]),
    tolerance = 1e-10
  )
})

test_that("LPM codes 0/1 on the second level and the warning names it", {
  skip_on_cran()
  # rd-uv-estimands:lpm-01-coding-second-level-named
  set.seed(32)
  n <- 100
  d <- data.frame(
    yn = factor(sample(c("no", "yes"), n, TRUE)),
    x = rnorm(n)
  )
  wmsg <- NULL
  out <- withCallingHandlers(
    table_regression_uv(d, outcome = yn, predictors = c(x), output = "long"),
    spicy_model_choice = function(w) {
      wmsg <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  )
  # The warning names the modeled probability (second factor level).
  expect_match(wmsg, "P(yn = yes)", fixed = TRUE)
  # SIGNED equality against the explicit 0/1 recode: the coding
  # direction (second level = 1), not just the magnitude.
  expect_equal(
    out$estimate[out$model_id == "Univariable" & out$term == "x"],
    unname(coef(lm(as.integer(yn == "yes") ~ x, data = d))["x"]),
    tolerance = 1e-10
  )
  # Logical outcome: TRUE is the modeled level.
  d$lg <- d$yn == "yes"
  wmsg2 <- NULL
  out2 <- withCallingHandlers(
    table_regression_uv(d, outcome = lg, predictors = c(x), output = "long"),
    spicy_model_choice = function(w) {
      wmsg2 <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  )
  expect_match(wmsg2, "P(lg = TRUE)", fixed = TRUE)
  expect_equal(
    out2$estimate[out2$model_id == "Univariable" & out2$term == "x"],
    unname(coef(lm(as.integer(lg) ~ x, data = d))["x"]),
    tolerance = 1e-10
  )
})

test_that("tidyselect helpers work and the outcome is dropped from them", {
  skip_on_cran()
  # rd-uv-estimands:predictors-outcome-autodropped (where() half; the
  # everything() half is pinned above, the Surv half in the coxph file)
  set.seed(33)
  n <- 90
  d <- data.frame(
    y = rbinom(n, 1, 0.4),
    a = rnorm(n),
    b = rnorm(n),
    f = factor(sample(c("u", "v"), n, TRUE))
  )
  out <- table_regression_uv(
    d,
    outcome = y,
    predictors = where(is.numeric),
    method = "glm",
    output = "long"
  )
  # The numeric outcome sat inside the helper selection: no
  # outcome-on-outcome fit, no row block for it, and the non-numeric
  # column stays outside the selection.
  expect_setequal(unique(out$term), c("a", "b"))
})

test_that("show_intercept = TRUE shows the univariable intercepts too", {
  skip_on_cran()
  # rd-uv-estimands:show-intercept-default-false – the Rd Intercepts
  # section promises both sides under show_intercept = TRUE: each
  # univariable block opens with its own fit's intercept, rendered
  # under the standard "(Intercept)" label.
  d <- .uv_soc()
  scr <- table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi),
    show_intercept = TRUE
  )
  # Body: one "(Intercept)" stub per univariable block + one for the
  # multivariable model.
  expect_identical(sum(trimws(scr$Variable) == "(Intercept)"), 3L)
  td <- broom::tidy(scr)
  ic <- td[td$is_intercept & td$model_id == "Univariable", ]
  expect_identical(nrow(ic), 2L)
  # Each univariable intercept equals its own fit's intercept, under
  # its per-block term.
  f_age <- stats::glm(
    smoking ~ age,
    data = d[stats::complete.cases(d[, c("smoking", "age")]), ],
    family = stats::binomial()
  )
  expect_equal(
    ic$estimate[ic$term == "age: (Intercept)"],
    unname(stats::coef(f_age)["(Intercept)"]),
    tolerance = 1e-10
  )
  # The default (FALSE) keeps the historical layout: no intercept row
  # anywhere.
  scr0 <- table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi)
  )
  expect_identical(sum(trimws(scr0$Variable) == "(Intercept)"), 0L)
})

test_that("keep on a predictor name spares BOTH intercepts (uv + multivariable)", {
  skip_on_cran()
  # Regression (delta review D7): the uv intercepts are keyed
  # "<pred>: (Intercept)", so `keep = "age"` used to retain the age
  # block's intercept while filtering the multivariable "(Intercept)"
  # -- an asymmetric, layout-dependent result. Intercept rows are now
  # exempt from keep/drop; `show_intercept` alone governs them.
  d <- .uv_soc()
  scr <- table_regression_uv(
    d,
    outcome = smoking,
    method = "glm",
    predictors = c(age, bmi),
    show_intercept = TRUE,
    keep = "age"
  )
  td <- broom::tidy(scr)
  ic <- td[td$is_intercept, ]
  # One uv intercept (the surviving age block) + the multivariable one.
  expect_identical(sort(unique(ic$model_id)), c("Multivariable", "Univariable"))
  expect_true("age: (Intercept)" %in% ic$term)
  expect_true("(Intercept)" %in% ic$term)
  # The bmi block is gone -- including its own intercept (no orphan).
  expect_false(any(td$term == "bmi"))
  expect_false("bmi: (Intercept)" %in% ic$term)
  expect_true(any(td$term == "age" | grepl("^age", td$term)))
})

test_that("the documented example runs and yields the OR screen", {
  skip_on_cran()
  # rd-uv-estimands:example-runs (the \donttest body, verbatim
  # arguments)
  out <- table_regression_uv(
    sochealth,
    outcome = smoking,
    predictors = c(age, sex, education),
    family = binomial(),
    exponentiate = TRUE
  )
  expect_s3_class(out, "spicy_regression_table")
  expect_true(all(
    c("Univariable: OR", "Multivariable: OR") %in% names(out)
  ))
  expect_match(
    attr(out, "title"),
    "Univariable and multivariable logistic regression: smoking",
    fixed = TRUE
  )
})

test_that("the screen honors the table_regression output contract", {
  # rd-uv-estimands:value-same-output-contract
  d <- .uv_soc()
  scr <- table_regression_uv(
    d,
    outcome = smoking,
    predictors = c(age, bmi),
    method = "glm"
  )
  expect_identical(
    class(scr),
    c("spicy_regression_table", "spicy_table", "data.frame")
  )
  s <- as_structured(scr)
  expect_true(is.data.frame(s$body))
  expect_true("Univariable: B" %in% names(s$body))
  dd <- as.data.frame(scr)
  expect_identical(class(dd), "data.frame")
  td <- broom::tidy(scr)
  expect_s3_class(td, "tbl_df")
  expect_true(all(c("Univariable", "Multivariable") %in% td$model_id))
  expect_no_error(invisible(capture.output(knitr::knit_print(scr))))
})

test_that("the screen renders through the rich engines", {
  skip_on_cran()
  # rd-uv-estimands:value-same-output-contract (engine half)
  skip_if_not_installed("tinytable")
  skip_if_not_installed("flextable", "0.9.10")
  d <- .uv_soc()
  tt <- table_regression_uv(
    d,
    outcome = smoking,
    predictors = c(age, bmi),
    method = "glm",
    output = "tinytable"
  )
  # tinytable mixes S3 and S4 across versions; inherits() works for both.
  expect_true(inherits(tt, "tinytable"))
  ft <- table_regression_uv(
    d,
    outcome = smoking,
    predictors = c(age, bmi),
    method = "glm",
    output = "flextable"
  )
  expect_s3_class(ft, "spicy_flextable")
  expect_s3_class(ft, "flextable")
})


# Phase 3 matrix – vignettes-news:uv-default-linear-screen (warning
# content half) (lot T4)

test_that("the LPM disclosure points at vcov = 'HC3' and method = 'glm'", {
  w <- NULL
  withCallingHandlers(
    table_regression_uv(
      sochealth,
      outcome = smoking,
      predictors = c(age, sex),
      multivariable = FALSE
    ),
    spicy_model_choice = function(c) {
      w <<- c
      invokeRestart("muffleWarning")
    }
  )
  expect_s3_class(w, "spicy_model_choice")
  msg <- conditionMessage(w)
  expect_match(msg, "linear probability model", fixed = TRUE)
  expect_match(msg, "HC3", fixed = TRUE)
  expect_match(msg, "method = \"glm\"", fixed = TRUE)
})


# Phase 3 matrix – critic:s3-undoc-terms-uv-screen (lot T4)

test_that("terms.spicy_uv_screen returns outcome ~ all predictors, backtick-safe", {
  scr <- structure(
    list(
      fits = list(),
      outcome = "well being",
      predictors = c("age years", "sex")
    ),
    class = "spicy_uv_screen"
  )
  tt <- stats::terms(scr)
  expect_s3_class(tt, "terms")
  expect_identical(
    deparse(formula(tt)),
    "`well being` ~ `age years` + sex"
  )
  expect_identical(attr(tt, "term.labels"), c("`age years`", "sex"))
})


test_that("uv titles use the glm family titles and reach the French bridge", {
  skip_on_cran()
  d <- mtcars
  ig <- suppressWarnings(table_regression_uv(
    d,
    outcome = mpg,
    predictors = c(wt, hp),
    method = "glm",
    family = stats::inverse.gaussian(link = "log")
  ))
  expect_identical(
    attr(ig, "title"),
    "Univariable and multivariable inverse-Gaussian regression: mpg"
  )
  qp <- table_regression_uv(
    d,
    outcome = carb,
    predictors = c(wt, hp),
    method = "glm",
    family = stats::quasipoisson(),
    multivariable = FALSE
  )
  expect_identical(
    attr(qp, "title"),
    "Univariable quasi-Poisson regression screen: carb"
  )
  withr::local_options(spicy.language = "fr")
  qp_fr <- table_regression_uv(
    d,
    outcome = carb,
    predictors = c(wt, hp),
    method = "glm",
    family = stats::quasipoisson(),
    multivariable = FALSE
  )
  expect_identical(
    attr(qp_fr, "title"),
    "Régression quasi-Poisson univariée (présélection)\u00A0: carb"
  )
})


test_that("a screen refuses `layout` and points to table_stack()", {
  skip_on_cran()
  e <- expect_error(
    table_regression_uv(
      airquality,
      outcome = "Ozone",
      predictors = c("Temp", "Wind"),
      method = "lm",
      layout = "stacked"
    ),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(e), "`table_stack()`", fixed = TRUE)
  expect_no_match(conditionMessage(e), "Unknown argument", fixed = TRUE)
})

test_that("a Gamma screen tests each fit as its summary() does", {
  skip_on_cran()
  # Oracle: the t p-value summary.glm() reports for each univariable fit.
  out <- table_regression_uv(
    mtcars,
    outcome = "mpg",
    predictors = c("wt", "hp"),
    method = "glm",
    family = stats::Gamma("log"),
    multivariable = FALSE,
    output = "data.frame"
  )
  p_oracle <- vapply(
    c("wt", "hp"),
    function(v) {
      fit <- glm(reformulate(v, "mpg"), data = mtcars, family = Gamma("log"))
      summary(fit)$coefficients[2L, "Pr(>|t|)"]
    },
    numeric(1)
  )
  expect_equal(
    out[["Univariable: p"]],
    unname(p_oracle),
    tolerance = 1e-12
  )
})

test_that("Tjur's R-squared of a univariable glm screen is checked on its fits", {
  skip_on_cran()
  # The gate compared flags of the unfolded fits with flags of the screen
  # object: a recycling warning on every default call, and a refusal of
  # an explicit request without the multivariable model.
  expect_no_warning(
    out <- table_regression_uv(
      sochealth,
      outcome = smoking,
      method = "glm",
      predictors = c(age, sex)
    )
  )
  expect_s3_class(out, "spicy_regression_table")
  expect_no_error(
    table_regression_uv(
      sochealth,
      outcome = smoking,
      method = "glm",
      predictors = c(age, sex),
      show_fit_stats = c("nobs", "pseudo_r2_tjur")
    )
  )
  # Without the multivariable model the gate lets the token through, and
  # the table, which has no row to show for it, refuses it.
  expect_error(
    table_regression_uv(
      sochealth,
      outcome = smoking,
      method = "glm",
      predictors = c(age, sex),
      multivariable = FALSE,
      show_fit_stats = c("nobs", "pseudo_r2_tjur")
    ),
    "univariable models of a screen show no fit statistic",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})


# ---- Weights ---------------------------------------------------------------

.uv_weighted <- function() {
  d <- .uv_soc()
  d$w <- rep(c(0.5, 1, 1.5, 2.5), length.out = nrow(d))
  d$wi <- rep(1:3, length.out = nrow(d))
  d
}

test_that("weighted lm rows equal lm() fitted with the same weights", {
  skip_on_cran()
  d <- .uv_weighted()
  tbl <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    predictors = c(age, sex),
    weights = w
  )
  td <- broom::tidy(tbl)
  ca <- attr(tbl, "spicy_long")
  for (g in c("Univariable", "Multivariable")) {
    for (v in c("age", "sexMale")) {
      rhs <- if (g == "Univariable") sub("Male$", "", v) else c("age", "sex")
      f <- stats::lm(
        stats::reformulate(rhs, "wellbeing_score"),
        data = d,
        weights = w
      )
      sm <- summary(f)$coefficients
      row <- td$model_id == g & td$term == v
      expect_identical(sum(row), 1L)
      expect_equal(td$estimate[row], unname(sm[v, 1]), tolerance = 1e-10)
      expect_equal(td$std.error[row], unname(sm[v, 2]), tolerance = 1e-10)
      expect_equal(td$p.value[row], unname(sm[v, 4]), tolerance = 1e-12)
      if (g == "Univariable") {
        n_row <- ca$model_id == g & ca$term == v & !is.na(ca$n_obs)
        expect_identical(ca$n_obs[n_row], as.numeric(stats::nobs(f)))
      }
    }
  }
  expect_match(attr(tbl, "note"), "Weights: w.", fixed = TRUE)
  # One sentence for the two column groups, which share the weights.
  expect_identical(
    lengths(regmatches(
      attr(tbl, "note"),
      gregexpr("Weights:", attr(tbl, "note"))
    )),
    1L
  )
})

test_that("weighted glm and coxph rows equal the fits with the same weights", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .uv_weighted()
  tbl <- table_regression_uv(
    d,
    outcome = smoking,
    predictors = c(age, bmi),
    method = "glm",
    weights = "wi",
    multivariable = FALSE
  )
  td <- broom::tidy(tbl)
  expect_gt(nrow(td), 0L)
  for (v in c("age", "bmi")) {
    f <- stats::glm(
      stats::reformulate(v, "smoking"),
      family = stats::binomial(),
      data = d,
      weights = wi
    )
    sm <- summary(f)$coefficients
    expect_equal(td$estimate[td$term == v], unname(sm[v, 1]), tolerance = 1e-10)
    expect_equal(td$std.error[td$term == v], unname(sm[v, 2]), tolerance = 1e-9)
    expect_equal(td$p.value[td$term == v], unname(sm[v, 4]), tolerance = 1e-12)
  }

  lu <- survival::lung
  lu$w <- rep(c(0.5, 1, 1.5, 2.5), length.out = nrow(lu))
  cx <- table_regression_uv(
    lu,
    outcome = Surv(time, status),
    predictors = c(age, ph.ecog),
    method = "coxph",
    weights = w,
    exponentiate = TRUE,
    multivariable = FALSE
  )
  tc <- broom::tidy(cx)
  expect_gt(nrow(tc), 0L)
  for (v in c("age", "ph.ecog")) {
    f <- survival::coxph(
      stats::as.formula(paste("survival::Surv(time, status) ~", v)),
      data = lu,
      weights = w
    )
    sm <- summary(f)$coefficients
    ci <- exp(stats::confint(f)[v, ])
    expect_equal(
      tc$estimate[tc$term == v],
      exp(unname(sm[v, 1])),
      tolerance = 1e-10
    )
    expect_equal(tc$conf.low[tc$term == v], unname(ci[1]), tolerance = 1e-9)
    expect_equal(tc$conf.high[tc$term == v], unname(ci[2]), tolerance = 1e-9)
    expect_equal(
      tc$p.value[tc$term == v],
      unname(sm[v, "Pr(>|z|)"]),
      tolerance = 1e-12
    )
  }
  expect_match(attr(cx, "note"), "Weights: w.", fixed = TRUE)
})

test_that("missing and zero weights leave n, and complete_cases counts the rows used", {
  skip_on_cran()
  d <- .uv_weighted()
  d$w[1:5] <- NA
  d$w[6:8] <- 0
  tbl <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    predictors = c(age),
    weights = w,
    multivariable = FALSE
  )
  f <- stats::lm(wellbeing_score ~ age, data = d, weights = w)
  ca <- attr(tbl, "spicy_long")
  expect_identical(ca$n_obs[!is.na(ca$n_obs)], as.numeric(stats::nobs(f)))
  cc <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    predictors = c(age, bmi),
    weights = w,
    complete_cases = TRUE,
    multivariable = FALSE
  )
  # The common N is the n of the models: rows of weight 0 are not used.
  keep <- stats::complete.cases(d[, c("wellbeing_score", "age", "bmi", "w")])
  n_used <- sum(keep & d$w > 0)
  expect_match(
    attr(cc, "note"),
    sprintf("%d common complete cases", n_used),
    fixed = TRUE
  )
  ca <- attr(cc, "spicy_long")
  expect_identical(unique(ca$n_obs[!is.na(ca$n_obs)]), as.numeric(n_used))
})

test_that("weights are refused when they are no column, negative, or a role", {
  skip_on_cran()
  d <- .uv_weighted()
  ww <- d$w
  expect_error(
    table_regression_uv(d, outcome = bmi, predictors = c(age), weights = ww),
    class = "spicy_invalid_input"
  )
  d$wneg <- d$w
  d$wneg[1] <- -1
  expect_error(
    table_regression_uv(d, outcome = bmi, predictors = c(age), weights = wneg),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_uv(d, outcome = w, predictors = c(age), weights = w),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_uv(d, outcome = bmi, predictors = c(age, w), weights = w),
    class = "spicy_invalid_input"
  )
  # A selection helper skips the weights column.
  ev <- table_regression_uv(
    d[, c("bmi", "age", "w")],
    outcome = bmi,
    predictors = everything(),
    weights = w,
    multivariable = FALSE
  )
  expect_identical(unique(broom::tidy(ev)$term), "age")
  # A weight of 0 under coxph is refused before any fit.
  skip_if_not_installed("survival")
  lu <- survival::lung
  lu$w <- rep(c(0, 1), length.out = nrow(lu))
  expect_error(
    table_regression_uv(
      lu,
      outcome = Surv(time, status),
      predictors = c(age),
      method = "coxph",
      weights = w
    ),
    class = "spicy_invalid_data"
  )
})

test_that("weights are selected as one column, in every form", {
  skip_on_cran()
  d <- .uv_weighted()
  uv <- function(...) {
    table_regression_uv(
      d,
      outcome = wellbeing_score,
      predictors = c(age, sex),
      output = "long",
      ...
    )
  }
  ref <- uv(weights = w)
  wn <- "w"
  for (tbl in list(
    uv(weights = "w"),
    uv(weights = wn),
    uv(weights = all_of(wn))
  )) {
    expect_identical(tbl$estimate, ref$estimate)
    expect_match(attr(tbl, "note"), "Weights: w.", fixed = TRUE)
  }
  w_null <- NULL
  expect_identical(uv(weights = w_null)$estimate, uv()$estimate)
  expect_error(uv(weights = ww), "\"ww\"", class = "spicy_missing_column")
  expect_error(uv(weights = "ww"), "\"ww\"", class = "spicy_missing_column")
  d$wchr <- as.character(d$w)
  expect_error(uv(weights = wchr), "`wchr` is a `character`", fixed = TRUE)
  expect_error(uv(weights = sex), "`sex` is a `factor`", fixed = TRUE)
  expect_error(
    uv(weights = c("w", "wi")),
    "must name one column",
    class = "spicy_invalid_input"
  )
  ww <- d$w
  expect_error(
    uv(weights = ww),
    "not hold values",
    class = "spicy_invalid_input"
  )
  expect_error(
    uv(weights = 2),
    "not hold values",
    class = "spicy_invalid_input"
  )
  expect_error(
    uv(weights = w * 2),
    "must name one column",
    class = "spicy_invalid_input"
  )
})

test_that("the note names the weights column of every model, whatever its values", {
  skip_on_cran()
  d <- .uv_weighted()
  d$w1 <- 1
  tbl <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    predictors = c(age, sex),
    weights = w1
  )
  note <- attr(tbl, "note")
  expect_match(note, "Linear regression models. Weights: w1.", fixed = TRUE)
  expect_no_match(note, "Univariable: Weights", fixed = TRUE)
})

test_that("a weight of 0 under coxph is refused before any fit, with its count", {
  skip_on_cran()
  skip_if_not_installed("survival")
  lu <- survival::lung
  lu$w <- 1
  lu$w[c(2, 5)] <- 0
  expect_error(
    table_regression_uv(
      lu,
      outcome = Surv(time, status),
      predictors = c(age, sex),
      method = "coxph",
      weights = w
    ),
    "`w` has 2 rows of weight 0",
    fixed = TRUE,
    class = "spicy_invalid_data"
  )
})

test_that("a fitting warning is said once, with the models that raised it", {
  skip_on_cran()
  d <- .uv_weighted()
  ws <- list()
  withCallingHandlers(
    table_regression_uv(
      d,
      outcome = smoking,
      predictors = c(age, sex),
      method = "glm",
      weights = w
    ),
    warning = function(w) {
      ws[[length(ws) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  fw <- Filter(function(w) inherits(w, "spicy_fit_warning"), ws)
  expect_length(fw, 1L)
  expect_match(
    conditionMessage(fw[[1L]]),
    "Raised by the univariable models of `age` and `sex`, and by the multivariable model.",
    fixed = TRUE
  )
  expect_identical(
    .uv_warning_models(c("age", NA)),
    "Raised by the univariable model of `age`, and by the multivariable model."
  )
  expect_identical(
    .uv_warning_models(NA_character_),
    "Raised by the multivariable model."
  )
})

test_that("a refused vcov names the models and the function, not the bundle", {
  skip_on_cran()
  skip_if_not_installed("survival")
  lu <- survival::lung[!is.na(survival::lung$inst), ]
  expect_error(
    table_regression_uv(
      lu,
      outcome = Surv(time, status),
      predictors = c(age, sex),
      method = "coxph",
      cluster = lu$inst,
      vcov = "CR1"
    ),
    "the `coxph` models of `table_regression_uv()`",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
})

test_that("a misspelled column of `Surv()` is named", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- survival::lung
  screen <- function(outcome) {
    table_regression_uv(
      d,
      outcome = !!outcome,
      predictors = age,
      method = "coxph"
    )
  }
  expect_error(
    screen(quote(survival::Surv(tim, status))),
    "The `Surv()` outcome names `tim`, which `data` does not have.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    screen(quote(survival::Surv(time, statu == 2))),
    "names `statu`, which `data` does not have.",
    fixed = TRUE
  )
  # `time` is a function of stats, not the column that is missing.
  d$time <- NULL
  expect_error(
    screen(quote(survival::Surv(time, status))),
    "names `time`, which `data` does not have.",
    fixed = TRUE
  )
})

# ---- The label of the weights column in the note --------------------------

test_that("the note names the weights by the label of their column", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- MASS::birthwt
  d$w <- rep(1:3, 63)
  attr(d$w, "label") <- "Survey weight"
  # A dropped row, which strips the attribute from the model frame.
  d$age[3] <- NA
  note <- function(x) attr(x, "note")
  fit <- lm(bwt ~ lwt + age, data = d, weights = w)
  tab <- function(...) note(table_regression(fit, ...))
  uv <- function(...) {
    note(table_regression_uv(
      d,
      outcome = bwt,
      predictors = c(lwt, age),
      weights = w,
      ...
    ))
  }
  out <- function(...) {
    note(table_regression_outcomes(
      d,
      outcomes = c(bwt, age),
      exposure = lwt,
      weights = w,
      ...
    ))
  }
  for (f in list(tab, uv, out)) {
    expect_match(f(labels = FALSE), "Weights: w.", fixed = TRUE)
    expect_match(f(labels = TRUE), "Weights: Survey weight.", fixed = TRUE)
    expect_no_warning_except_deprecated(
      named <- f(labels = c(w = "Raking weight"))
    )
    expect_match(named, "Weights: Raking weight.", fixed = TRUE)
    expect_no_warning_except_deprecated(
      noted <- f(labels = TRUE, note_labels = c(w = "weight"))
    )
    expect_match(noted, "Weights: weight.", fixed = TRUE)
  }
  # An expression is no column, and a column without a label keeps its name.
  expect_match(
    note(table_regression(
      lm(bwt ~ lwt, data = d, weights = sqrt(w)),
      labels = TRUE
    )),
    "Weights: sqrt(w).",
    fixed = TRUE
  )
  attr(d$w, "label") <- NULL
  expect_match(
    note(table_regression(
      lm(bwt ~ lwt, data = d, weights = w),
      labels = TRUE
    )),
    "Weights: w.",
    fixed = TRUE
  )
})
