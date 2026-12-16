# ---- structure ----

test_that("table_continuous_lm returns expected raw structure", {
  skip_on_cran()
  out <- table_continuous_lm(
    iris,
    select = c(Sepal.Length, Petal.Width),
    by = Species,
    output = "long"
  )

  expect_s3_class(out, "data.frame")
  expect_named(
    out,
    c(
      "variable",
      "label",
      "predictor_type",
      "predictor_label",
      "level",
      "reference",
      "estimate_type",
      "emmean",
      "emmean_se",
      "emmean_ci_lower",
      "emmean_ci_upper",
      "estimate",
      "estimate_se",
      "estimate_ci_lower",
      "estimate_ci_upper",
      "test_type",
      "statistic",
      "df",
      "df.residual",
      "p.value",
      "es_type",
      "es_value",
      "es_ci_lower",
      "es_ci_upper",
      "r.squared",
      "adj.r.squared",
      "nobs",
      "weighted_nobs",
      "boot_n_valid"
    )
  )
  expect_equal(nrow(out), 6L)
  # No rendering attribute: the note is the only one a long frame can
  # carry, and with nothing missing in iris it names the test alone.
  expect_identical(
    setdiff(names(attributes(out)), c("names", "row.names", "class")),
    "note"
  )
  expect_identical(
    attr(out, "note"),
    paste(
      nb("Note. N = 150: setosa (n = 50), versicolor (n = 50),"),
      nb("virginica (n = 50). P-values: F-test from the linear model.")
    )
  )
})

test_that("table_continuous_lm default output returns a spicy table", {
  out <- table_continuous_lm(
    iris,
    select = c(Sepal.Length, Petal.Width),
    by = Species
  )

  expect_s3_class(out, "spicy_continuous_lm_table")
  expect_s3_class(out, "spicy_table")
  # The family's names for the `by` column and its label.
  expect_equal(attr(out, "group_var"), "Species")
  expect_equal(attr(out, "group_label"), "Species")
  expect_null(attr(out, "by_var"))
  expect_equal(attr(out, "vcov_type"), "classical")
})

test_that("table_continuous_lm returns visibly and is silent when assigned", {
  skip_on_cran()
  # Decision 47: a bare call renders (capture.output() evaluates as at
  # top level, so the visible return auto-prints); an assignment
  # writes nothing.
  expect_visible(table_continuous_lm(iris, select = Sepal.Length, by = Species))
  bare <- capture.output(
    table_continuous_lm(iris, select = Sepal.Length, by = Species)
  )
  expect_true(length(bare) > 0)

  assigned <- capture.output(
    tl <- table_continuous_lm(iris, select = Sepal.Length, by = Species)
  )
  expect_identical(assigned, character(0))
  expect_s3_class(tl, "spicy_continuous_lm_table")
  expect_identical(capture.output(print(tl)), bare)
})

# ---- computation ----

test_that("table_continuous_lm numeric predictor slope matches lm", {
  skip_on_cran()
  out <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Petal.Width,
    output = "long"
  )
  fit <- lm(Sepal.Length ~ Petal.Width, data = iris)

  expect_equal(out$predictor_type, "continuous")
  expect_equal(out$estimate, unname(coef(fit)[["Petal.Width"]]))
  expect_equal(out$r.squared, unname(summary(fit)$r.squared))
  expect_equal(out$adj.r.squared, unname(summary(fit)$adj.r.squared))
})

test_that("table_continuous_lm binary factor stores means and auto contrast", {
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)

  out <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    output = "long"
  )

  expect_equal(nrow(out), 2L)
  expect_equal(out$level, c("setosa", "versicolor"))
  expect_true(is.na(out$estimate[1]))
  expect_equal(
    out$estimate[2],
    mean(df$Sepal.Length[df$Species == "versicolor"]) -
      mean(df$Sepal.Length[df$Species == "setosa"])
  )
  expect_false(is.na(out$p.value[1]))
  expect_true(is.na(out$es_type[1]))
  expect_true(is.na(out$es_value[1]))
})

test_that("table_continuous_lm 3+ level factor reports estimated means", {
  skip_on_cran()
  out <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "long"
  )

  expect_equal(nrow(out), 3L)
  expect_true(all(is.na(out$estimate)))
  expect_equal(
    out$emmean,
    as.vector(tapply(iris$Sepal.Length, iris$Species, mean))
  )
  expect_false(is.na(out$statistic[1]))
  expect_true(all(is.na(out$statistic[-1])))
})

test_that("table_continuous_lm contrast none suppresses binary contrasts", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)

  out <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    contrast = "none",
    output = "long"
  )

  expect_true(is.na(out$estimate[1]))
  expect_true(is.na(out$estimate[2]))
  expect_true(all(is.na(out$estimate_type)))
})

test_that("contrast = \"none\" leaves the contrast and its interval out of every output", {
  skip_on_cran()
  # The table printed the contrast column and its two bounds, empty.
  tb <- table_continuous_lm(
    sochealth,
    select = bmi,
    by = sex,
    contrast = "none",
    statistic = TRUE
  )
  txt <- paste(capture.output(print(tb)), collapse = "\n")
  # No contrast column, and no sentence of the note gives its order.
  expect_no_match(txt, "Δ", fixed = TRUE)
  expect_no_match(txt, "95% CI", fixed = TRUE)
  # The means keep their decked heads: the groups under M.
  expect_match(txt, " Female ", fixed = TRUE)
  expect_no_match(txt, "M (Female)", fixed = TRUE)
  expect_match(txt, "F(1, 1186)", fixed = TRUE)
  df <- table_continuous_lm(
    sochealth,
    select = bmi,
    by = sex,
    contrast = "none",
    statistic = TRUE,
    output = "data.frame"
  )
  expect_identical(df, as.data.frame(tb))
  expect_false(any(startsWith(names(df), "Δ")))
  expect_false(any(grepl("CI", names(df), fixed = TRUE)))
  expect_true(all(c("M (Female)", "M (Male)", "p", "n") %in% names(df)))
  tokens <- vapply(
    as_structured(tb)$col_meta,
    function(m) if (is.null(m$token)) "" else m$token,
    character(1)
  )
  expect_true("emmean" %in% tokens)
  expect_false(any(c("delta", "ci") %in% tokens))
  # With the contrast, the columns are there.
  df_auto <- table_continuous_lm(
    sochealth,
    select = bmi,
    by = sex,
    output = "data.frame"
  )
  expect_true(any(startsWith(names(df_auto), "Δ")))
  expect_true(any(grepl("CI", names(df_auto), fixed = TRUE)))
})

test_that("table_continuous_lm weights accept column names", {
  df <- data.frame(
    y = c(1, 2, 3, 10),
    g = factor(c("A", "A", "B", "B")),
    w = c(1, 1, 1, 5)
  )

  out <- table_continuous_lm(
    df,
    select = y,
    by = g,
    weights = w,
    output = "long"
  )

  expect_equal(out$weighted_nobs[1], sum(df$w))
  expect_equal(
    out$emmean[2],
    weighted.mean(df$y[df$g == "B"], df$w[df$g == "B"])
  )
})

test_that("table_continuous_lm can display weighted n separately from n", {
  skip_on_cran()
  df <- data.frame(
    y = c(1, 2, 3, 10),
    g = factor(c("A", "A", "B", "B")),
    w = c(1, 1, 1, 5)
  )

  out <- table_continuous_lm(
    df,
    select = y,
    by = g,
    weights = w,
    show_weighted_n = TRUE,
    output = "data.frame"
  )

  expect_true(all(c("n", "Weighted n") %in% names(out)))
  expect_equal(out$n[1], 4)
  expect_equal(out$`Weighted n`[1], sum(df$w))
  expect_lt(match("n", names(out)), match("Weighted n", names(out)))
})

test_that("table_continuous_lm ignores weighted n when weights are absent", {
  skip_on_cran()
  expect_warning(
    out <- table_continuous_lm(
      iris,
      select = Sepal.Length,
      by = Species,
      show_weighted_n = TRUE,
      output = "data.frame"
    ),
    "show_weighted_n"
  )

  # Positive control: "Weighted n" IS a column name when weights are
  # present, so the negative below is about the missing weights and not
  # about a header that has quietly been renamed.
  wd <- iris
  wd$w <- seq_len(nrow(wd)) / 10
  expect_true(
    "Weighted n" %in%
      names(table_continuous_lm(
        wd,
        select = Sepal.Length,
        by = Species,
        weights = w,
        show_weighted_n = TRUE,
        output = "data.frame"
      ))
  )
  expect_false("Weighted n" %in% names(out))
})

test_that("table_continuous_lm HC3 changes standard errors on heteroskedastic data", {
  skip_on_cran()
  df <- data.frame(
    y = c(1.0, 1.2, 1.1, 5.0, 7.5, 10.0),
    x = c(0, 0, 0, 1, 1, 1)
  )

  classical <- table_continuous_lm(
    df,
    select = y,
    by = x,
    vcov = "classical",
    output = "long"
  )
  robust <- table_continuous_lm(
    df,
    select = y,
    by = x,
    vcov = "HC3",
    output = "long"
  )

  expect_false(isTRUE(all.equal(classical$estimate_se, robust$estimate_se)))
})

test_that("table_continuous_lm HC4, HC4m, and HC5 use leverage-adjusted SE", {
  skip_on_cran()
  df <- data.frame(
    y = c(2, 2.2, 2.1, 2.4, 3.1, 8.5),
    x = c(0, 1, 2, 3, 4, 20)
  )

  manual_se <- function(type) {
    fit <- lm(y ~ x, data = df)
    xmat <- model.matrix(fit)
    e <- residuals(fit)
    xtx_inv <- solve(crossprod(xmat))
    hat <- rowSums((xmat %*% xtx_inv) * xmat)
    n <- nrow(xmat)
    p <- max(1L, as.integer(round(sum(hat))))
    h_adj <- pmax(1 - hat, .Machine$double.eps)
    nh_over_p <- n * hat / p

    scale <- switch(
      type,
      HC4 = {
        delta <- pmin(4, nh_over_p)
        1 / h_adj^delta
      },
      HC4m = {
        delta <- pmin(1, nh_over_p) + pmin(1.5, nh_over_p)
        1 / h_adj^delta
      },
      HC5 = {
        delta <- pmin(
          nh_over_p,
          pmax(4, n * 0.7 * max(hat) / p)
        )
        1 / sqrt(h_adj^delta)
      }
    )

    vc <- xtx_inv %*% crossprod(xmat, (e^2 * scale) * xmat) %*% xtx_inv
    sqrt(diag(vc))[2]
  }

  out_hc4 <- table_continuous_lm(
    df,
    select = y,
    by = x,
    vcov = "HC4",
    output = "long"
  )
  out_hc4m <- table_continuous_lm(
    df,
    select = y,
    by = x,
    vcov = "HC4m",
    output = "long"
  )
  out_hc5 <- table_continuous_lm(
    df,
    select = y,
    by = x,
    vcov = "HC5",
    output = "long"
  )

  expect_equal(out_hc4$estimate_se, unname(manual_se("HC4")))
  expect_equal(out_hc4m$estimate_se, unname(manual_se("HC4m")))
  expect_equal(out_hc5$estimate_se, unname(manual_se("HC5")))
})

# ---- display ----

test_that("table_continuous_lm uses dedicated digits for fit and effect size", {
  skip_on_cran()
  out <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "f2",
    digits = 1,
    fit_digits = 4,
    effect_size_digits = 3
  )

  display <- spicy:::build_wide_display_df_continuous_lm(
    out,
    digits = 1L,
    decimal_mark = ".",
    ci_level = 0.95,
    show_statistic = FALSE,
    show_p_value = TRUE,
    show_n = TRUE,
    effect_size = "f2",
    r2_type = "r2",
    ci = TRUE,
    fit_digits = 4L,
    effect_size_digits = 3L
  )

  expect_equal(attr(out, "fit_digits"), 4L)
  expect_equal(attr(out, "effect_size_digits"), 3L)
  expect_match(display$`R²`[1], "^0\\.[0-9]{4}$")
  expect_match(display$`f²`[1], "^[0-9]+\\.[0-9]{3}$")
})

test_that("table_continuous_lm rejects deprecated contrast value", {
  skip_on_cran()
  expect_error(
    table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = education,
      contrast = "reference",
      output = "long"
    ),
    "`contrast` must be one of",
    class = "spicy_invalid_input"
  )
})

test_that("table_continuous_lm data.frame output puts >2 categorical levels in columns", {
  out <- table_continuous_lm(
    iris,
    select = c(Sepal.Length, Petal.Width),
    by = Species,
    statistic = TRUE,
    output = "data.frame"
  )

  expect_s3_class(out, "data.frame")
  expect_true("M (setosa)" %in% names(out))
  expect_true("M (versicolor)" %in% names(out))
  expect_true("M (virginica)" %in% names(out))
  expect_false(any(grepl("^Δ", names(out))))
  expect_false(any(grepl("CI", names(out))))
  expect_true("F(2, 147)" %in% names(out))
  expect_true("p" %in% names(out))
  # Positive control: "f²" IS a column name when the effect size is
  # asked for, so its absence here is the default at work and not a
  # renamed header quietly disarming the assertion.
  expect_true(
    "f²" %in%
      names(table_continuous_lm(
        iris,
        select = Sepal.Length,
        by = Species,
        statistic = TRUE,
        effect_size = "f2",
        output = "data.frame"
      ))
  )
  expect_false("f²" %in% names(out))
  expect_true("R²" %in% names(out))
  # The key columns of the family lead, with no display `Variable`.
  expect_identical(names(out)[1:2], c("variable", "label"))
  expect_false("Variable" %in% names(out))
  expect_equal(out$variable[1], "Sepal.Length")
  expect_true(is.numeric(out$p))
})

test_that("table_continuous_lm data.frame output names the binary contrast, its note the order", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)

  out <- table_continuous_lm(
    df,
    select = c(Sepal.Length, Petal.Width),
    by = Species,
    statistic = TRUE,
    output = "data.frame"
  )

  expect_true("M (setosa)" %in% names(out))
  expect_true("M (versicolor)" %in% names(out))
  expect_true("\u0394" %in% names(out))
  expect_true("95% CI LL" %in% names(out))
  expect_true("95% CI UL" %in% names(out))
  expect_true(any(grepl("^t\\([0-9]+\\)$", names(out))))
  expect_true("R²" %in% names(out))
  expect_true(is.numeric(out[["\u0394"]]))
  # The order of the subtraction travels with the frame, in its note.
  expect_match(
    attr(out, "note"),
    nb("\u0394 = versicolor \u2212 setosa."),
    fixed = TRUE
  )
})

test_that("table_continuous_lm data.frame output honors optional columns", {
  skip_on_cran()
  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    statistic = FALSE,
    p_value = FALSE,
    show_n = FALSE,
    effect_size = "none",
    output = "data.frame"
  )

  # Positive control: all four ARE column names when every optional
  # column is switched on. Four negative memberships on typed-out
  # headers assert nothing the day any of them is renamed.
  all_on <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    statistic = TRUE,
    p_value = TRUE,
    show_n = TRUE,
    effect_size = "f2",
    output = "data.frame"
  )
  expect_true(all(c("t", "p", "n", "f²") %in% names(all_on)))

  expect_false("t" %in% names(out))
  expect_false("p" %in% names(out))
  expect_false("n" %in% names(out))
  expect_false("f²" %in% names(out))
  expect_true("R²" %in% names(out))
})

test_that("p_value = FALSE leaves no p-value in the machine outputs", {
  skip_on_cran()
  test_cols <- c("test_type", "statistic", "df", "df.residual", "p.value")
  build <- function(...) {
    table_continuous_lm(sochealth, select = bmi, by = sex, ...)
  }
  on <- build(output = "long")
  off <- build(p_value = FALSE, output = "long")
  # The test columns go, as in the rest of the family; the means and the
  # contrast stay.
  expect_identical(names(off), setdiff(names(on), test_cols))
  expect_false(anyNA(on$p.value))
  expect_identical(off$emmean, on$emmean)
  expect_identical(off$estimate, on$estimate)
  # A statistic the table shows keeps its test; only the p-value goes.
  shown <- build(p_value = FALSE, statistic = TRUE, output = "long")
  expect_identical(names(shown), setdiff(names(on), "p.value"))
  expect_identical(shown$statistic, on$statistic)
  expect_identical(shown$test_type, on$test_type)
  # tidy() and glance() keep their columns, NA.
  gl <- broom::glance(build(p_value = FALSE))
  expect_identical(names(gl), names(broom::glance(build())))
  for (nm in test_cols) {
    expect_true(is.na(gl[[nm]]), info = nm)
  }
  td <- broom::tidy(build(p_value = FALSE))
  expect_true(all(is.na(td$p.value)) && all(is.na(td$statistic)))
})

test_that("table_continuous_lm data.frame can hide CI columns", {
  skip_on_cran()
  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    ci = FALSE,
    output = "data.frame"
  )

  expect_false(any(grepl("CI", names(out))))
})

test_that("table_continuous_lm data.frame uses R2 by default and can show adjusted R2", {
  skip_on_cran()
  out_r2 <- table_continuous_lm(
    iris,
    select = c(Sepal.Length, Petal.Width),
    by = Species,
    output = "data.frame"
  )
  out <- table_continuous_lm(
    iris,
    select = c(Sepal.Length, Petal.Width),
    by = Species,
    r2 = "adj_r2",
    output = "data.frame"
  )

  expect_true("R²" %in% names(out_r2))
  expect_false("Adj. R²" %in% names(out_r2))
  expect_true("Adj. R²" %in% names(out))
  expect_false("R²" %in% names(out))
  expect_true(is.numeric(out$`Adj. R²`))
})

test_that("table_continuous_lm rejects deprecated wide output", {
  skip_on_cran()
  expect_error(
    table_continuous_lm(
      sochealth,
      select = c(wellbeing_score, bmi),
      by = sex,
      output = "wide"
    ),
    "`output` must be one of",
    class = "spicy_invalid_input"
  )
})

# ---- validation ----

test_that("table_continuous_lm validates select and weights", {
  skip_on_cran()
  df <- data.frame(y = letters[1:3], x = 1:3, w = c(1, -1, 1))

  # No numeric outcome: an error, as in the rest of the family (it warned
  # and returned an empty data frame).
  expect_error(
    table_continuous_lm(df, select = y, by = x, output = "long"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_continuous_lm(
      transform(df, y = 1:3),
      select = y,
      by = x,
      weights = w
    ),
    "weights"
  )
})

test_that("table_continuous_lm validates core user arguments", {
  df <- data.frame(y = 1:3, x = 1:3)

  expect_error(
    table_continuous_lm(list(y = 1:3), select = y, by = x, output = "long"),
    "data.frame"
  )
  expect_error(
    table_continuous_lm(df, select = y, by = x, ci_level = 1, output = "long"),
    "ci_level"
  )
  expect_error(
    table_continuous_lm(df, select = y, by = x, digits = -1, output = "long"),
    "digits"
  )
  expect_error(
    table_continuous_lm(
      df,
      select = y,
      by = x,
      fit_digits = -1,
      output = "long"
    ),
    "fit_digits"
  )
  expect_error(
    table_continuous_lm(
      df,
      select = y,
      by = x,
      effect_size_digits = -1,
      output = "long"
    ),
    "effect_size_digits"
  )
  expect_error(
    table_continuous_lm(
      df,
      select = y,
      by = x,
      decimal_mark = "--",
      output = "long"
    ),
    "decimal_mark"
  )
  expect_error(
    table_continuous_lm(
      df,
      select = y,
      by = x,
      labels = c("Y label"),
      output = "long"
    ),
    "named character vector"
  )
  expect_error(
    table_continuous_lm(
      df,
      select = y,
      by = x,
      statistic = NA,
      output = "long"
    ),
    "must be TRUE or FALSE"
  )
})

test_that("table_continuous_lm validates predictor and regex selection", {
  skip_on_cran()
  df <- data.frame(
    y = 1:3,
    z = 4:6,
    bad = I(list(1, 2, 3))
  )

  expect_error(
    table_continuous_lm(df, select = y, by = bad, output = "long"),
    "must be numeric, logical, character, or factor"
  )
  expect_error(
    table_continuous_lm(df, select = c("y", "z"), by = y, regex = TRUE),
    "single regex pattern"
  )
  expect_error(
    table_continuous_lm(df, select = unknown, by = y, output = "long"),
    "select"
  )
})

test_that("table_continuous_lm validates weight edge cases", {
  skip_on_cran()
  df <- data.frame(y = 1:3, x = 1:3, w = c(1, Inf, 1), z = c(0, 0, 0))

  err1 <- tryCatch(
    {
      table_continuous_lm(df, select = y, by = x, weights = w, output = "long")
      NULL
    },
    error = identity
  )
  err2 <- tryCatch(
    {
      table_continuous_lm(df, select = y, by = x, weights = z, output = "long")
      NULL
    },
    error = identity
  )

  expect_match(conditionMessage(err1), "finite")
  expect_match(conditionMessage(err2), "at least one positive value")
})

test_that("table_continuous_lm uses labels, exclude, regex, and character by", {
  skip_on_cran()
  df <- sochealth
  attr(df$wellbeing_score, "label") <- "Wellbeing attr"

  out <- table_continuous_lm(
    df,
    select = "^well|^bmi$",
    by = "sex",
    regex = TRUE,
    exclude = bmi,
    labels = TRUE,
    output = "data.frame"
  )

  # `label` is the displayed label, `variable` the column it describes.
  expect_equal(out$label, "Wellbeing attr")
  expect_equal(out$variable, "wellbeing_score")
})

test_that("table_continuous_lm reports ignored non-numeric outcomes in verbose mode", {
  skip_on_cran()
  msg <- NULL
  out <- withCallingHandlers(
    table_continuous_lm(
      sochealth,
      select = c(wellbeing_score, sex),
      by = age,
      verbose = TRUE,
      output = "data.frame"
    ),
    message = function(m) {
      msg <<- m
      invokeRestart("muffleMessage")
    }
  )
  # The family's one wording, classed.
  expect_s3_class(msg, "spicy_info")
  expect_identical(
    conditionMessage(msg),
    "table_continuous_lm(): Ignored non-numeric columns: sex."
  )
  expect_equal(out$variable, "wellbeing_score")
})

test_that("table_continuous_lm helper functions cover empty-model cases", {
  skip_on_cran()
  expect_warning(
    num_empty <- spicy:::fit_numeric_predictor_lm_rows(
      y = c(1, 2),
      x = c(1, 1),
      weights = NULL,
      outcome_name = "y",
      outcome_label = "Y",
      predictor_label = "X",
      vcov_type = "classical",
      ci_level = 0.95
    ),
    class = "spicy_undefined_stat"
  )
  expect_warning(
    cat_empty <- spicy:::fit_categorical_predictor_lm_rows(
      y = c(1, 2),
      x = factor(c("A", "A")),
      weights = NULL,
      outcome_name = "y",
      outcome_label = "Y",
      predictor_label = "G",
      vcov_type = "classical",
      contrast = "auto",
      ci_level = 0.95
    ),
    class = "spicy_undefined_stat"
  )
  # Zero observations: the level template falls back to one NA row.
  expect_warning(
    cat_zero <- spicy:::fit_categorical_predictor_lm_rows(
      y = numeric(0),
      x = factor(character(0)),
      weights = NULL,
      outcome_name = "y",
      outcome_label = "Y",
      predictor_label = "G",
      vcov_type = "classical",
      contrast = "auto",
      ci_level = 0.95
    ),
    class = "spicy_undefined_stat"
  )

  expect_true(all(is.na(num_empty$estimate)))
  expect_equal(num_empty$predictor_type, "continuous")
  expect_true(all(is.na(cat_empty$emmean)))
  expect_equal(cat_empty$predictor_type, "categorical")
  expect_identical(cat_empty$level, "A")
  expect_identical(nrow(cat_zero), 1L)
  expect_true(is.na(cat_zero$level))
})

test_that("table_continuous_lm helper functions handle coercion and weights detection", {
  skip_on_cran()
  expect_true(is.factor(spicy:::coerce_lm_factor(c("a", "b"))))
  expect_true(is.factor(spicy:::coerce_lm_factor(factor("a"))))
  expect_true(spicy:::is_supported_lm_predictor(TRUE))
  expect_false(spicy:::is_supported_lm_predictor(list(1, 2)))

  df <- data.frame(y = 1:3, w = c(1, 2, 3))
  expect_equal(
    spicy:::detect_weights_column_name(rlang::quo(w), df),
    "w"
  )
  expect_equal(
    spicy:::detect_weights_column_name(rlang::quo("w"), df),
    "w"
  )
  expect_null(spicy:::detect_weights_column_name(rlang::quo(c(1, 2, 3)), df))
})

test_that("table_continuous_lm internal builders cover numeric displays", {
  skip_on_cran()
  # The builders read the compute frame of the printed object, under its
  # internal names.
  out <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = age,
    statistic = TRUE,
    effect_size = "f2"
  )

  wide_raw <- spicy:::build_wide_raw_continuous_lm(
    out,
    show_statistic = TRUE,
    show_p_value = TRUE,
    show_n = TRUE,
    effect_size = "f2",
    r2_type = "adj_r2",
    ci = TRUE
  )
  wide_display <- spicy:::build_wide_display_df_continuous_lm(
    out,
    digits = 2L,
    decimal_mark = ".",
    ci_level = 0.95,
    show_statistic = TRUE,
    show_p_value = TRUE,
    show_n = TRUE,
    effect_size = "f2",
    r2_type = "adj_r2",
    ci = TRUE
  )

  expect_true(all(
    c("B", "95% CI LL", "95% CI UL", "p", "Adj. R²", "f²", "n") %in%
      names(wide_raw)
  ))
  expect_lt(match("Adj. R²", names(wide_raw)), match("f²", names(wide_raw)))
  expect_true(any(grepl("^t", names(wide_raw))))
  expect_true(all(
    c("Variable", "B", "95% CI LL", "95% CI UL", "p", "Adj. R²", "f²", "n") %in%
      names(wide_display)
  ))
  expect_lt(
    match("Adj. R²", names(wide_display)),
    match("f²", names(wide_display))
  )
  expect_true(any(grepl("^t", names(wide_display))))
})

test_that("table_continuous_lm internal builders cover binary categorical variants", {
  skip_on_cran()
  df <- sochealth
  out <- table_continuous_lm(
    df,
    select = c(wellbeing_score, bmi),
    by = sex,
    statistic = FALSE,
    p_value = FALSE,
    show_n = FALSE,
    effect_size = "none",
    r2 = "none",
    ci = FALSE
  )

  wide_raw <- spicy:::build_wide_raw_continuous_lm(
    out,
    show_statistic = FALSE,
    show_p_value = FALSE,
    show_n = FALSE,
    effect_size = "none",
    r2_type = "none",
    ci = FALSE
  )
  wide_display <- spicy:::build_wide_display_df_continuous_lm(
    out,
    digits = 2L,
    decimal_mark = ",",
    ci_level = 0.95,
    show_statistic = FALSE,
    show_p_value = FALSE,
    show_n = FALSE,
    effect_size = "none",
    r2_type = "none",
    ci = FALSE
  )

  expect_true(all(
    c("M (Female)", "M (Male)", "\u0394") %in% names(wide_raw)
  ))
  expect_false(any(
    c("p", "n", "f²", "R²", "Adj. R²", "95% CI LL") %in% names(wide_raw)
  ))
  expect_true(all(
    c("Variable", "M (Female)", "M (Male)", "\u0394") %in%
      names(wide_display)
  ))
  expect_false(any(
    c("p", "n", "f²", "R²", "Adj. R²", "95% CI LL") %in% names(wide_display)
  ))
})

test_that("table_continuous_lm low-level formatting helpers behave as expected", {
  skip_on_cran()
  # The printed object: the helpers read its internal names.
  block <- table_continuous_lm(
    iris[iris$Species != "virginica", ],
    select = Sepal.Length,
    by = Species
  )

  expect_equal(
    spicy:::rename_ci_cols_lm(
      setNames(
        data.frame(1, 2, check.names = FALSE),
        c("95% CI LL", "95% CI UL")
      ),
      "95% CI LL",
      "95% CI UL"
    ),
    setNames(data.frame(1, 2, check.names = FALSE), c("LL", "UL"))
  )
  # Neither bound present: legitimate (`ci = FALSE`), so the frame comes
  # back untouched.
  expect_named(
    spicy:::rename_ci_cols_lm(
      setNames(data.frame(1, 2, check.names = FALSE), c("Variable", "p")),
      "95% CI LL",
      "95% CI UL"
    ),
    c("Variable", "p")
  )
  # Exactly one bound present: the frame and the coverage disagree, and
  # every consumer downstream is guarded by a `has_ci` that would read
  # FALSE and hide the mismatch. It must fail here instead.
  expect_error(
    spicy:::rename_ci_cols_lm(
      setNames(
        data.frame(1, 2, check.names = FALSE),
        c("Variable", "95% CI LL")
      ),
      "95% CI LL",
      "95% CI UL"
    ),
    class = "spicy_internal_invariant"
  )
  hdr <- spicy:::build_header_rows_lm(c("Variable", "LL", "UL"), "95% CI")
  # A label of one line sits at the bottom of the header.
  expect_equal(hdr$top, c("", "95% CI", "95% CI"))
  expect_equal(hdr$bottom, c("Variable", "LL", "UL"))
  # The headers of the means come under one spanner, and the order of the
  # contrast is a sentence of the note.
  hdr <- spicy:::build_header_rows_lm(
    c("Variable", "M (a)", "M (b)", "LL", "UL"),
    "95% CI",
    labels = c(`M (a)` = "a", `M (b)` = "b"),
    mean_keys = c("M (a)", "M (b)")
  )
  expect_equal(hdr$top, c("", "M", "M", "95% CI", "95% CI"))
  expect_equal(hdr$bottom, c("Variable", "a", "b", "LL", "UL"))
  expect_identical(
    spicy:::.tclm_delta_note(spicy:::.lm_column_spec(block)),
    nb("\u0394 = versicolor \u2212 setosa.")
  )
  expect_equal(spicy:::get_test_row_index_lm(block), 2L)
  expect_equal(spicy:::get_test_header_lm(block, TRUE, FALSE), "t")
  expect_null(spicy:::get_test_header_lm(block, FALSE, TRUE))
  expect_equal(spicy:::format_effect_size_header_lm("f2"), "f²")
  expect_equal(spicy:::format_r2_header_lm("adj_r2"), "Adj. R²")
  expect_true(is.numeric(spicy:::get_r2_value_lm(block, "r2")))
  expect_equal(spicy:::format_number(c(1.2, NA), 1L, ","), c("1,2", ""))
  expect_equal(spicy:::format_p_value(NA_real_), "")
  expect_equal(spicy:::format_p_value(0.045, ","), "0,045")
})

test_that("a wide-character label does not split the console into panels", {
  skip_on_cran()
  # `nchar()` counts CHARACTERS, the renderer lays out COLUMNS. A CJK
  # label is twice as wide as it is long, so the padding decision used
  # to over-estimate what the compact layout needed, keep the 2-char
  # padding, and hand `spicy_print_table()` a table too wide for the
  # console -- which then split it into panels the console had room
  # for. Non-monotonic on top of it: the same table printed on ONE
  # panel at width 92, on TWO at width 100, and on one again at 106.
  d <- data.frame(
    yy = c(1, 2, 3, 10, 11, 12),
    g = factor(c("a", "a", "a", "b", "b", "b"))
  )
  attr(d$yy, "label") <- strrep("身", 10L)
  render <- function(w) {
    withr::with_options(list(width = w), {
      invisible(capture.output(
        out <- table_continuous_lm(d, select = yy, by = g, labels = TRUE)
      ))
      capture.output(print(out))
    })
  }
  for (w in c(92L, 95L, 100L, 103L)) {
    txt <- render(w)
    # Exactly one header rule: one panel, not two.
    expect_length(which(grepl("┼", txt, fixed = TRUE)), 1L)
    # The note prints unwrapped: the width measured is the table's, the
    # lines above the note.
    note_at <- which(startsWith(txt, "Note."))
    tbl <- if (length(note_at)) txt[seq_len(note_at[[1L]] - 1L)] else txt
    expect_lte(max(crayon::col_nchar(tbl, type = "width")), w)
  }
})

test_that("the console and every engine print the registry header, not the key", {
  skip_on_cran()
  # At the English default a label and its frozen key are the SAME
  # string, so nothing else in the suite can tell whether this family
  # reads the label layer at all -- the console goldens and the
  # byte-identity corpus stay green with the whole wiring severed.
  # Repainting the labels makes the difference visible.
  #
  # `.lm_spec_labels()` is mocked rather than `.lm_labels()` on purpose:
  # it is the value `table_continuous_lm()` hands to the exporter as
  # `labels =`, so the mock also dies if that argument is dropped, while
  # a mock of the resolver would keep decorating a NULL carrier.
  orig <- spicy:::.lm_spec_labels
  local_mocked_bindings(
    .lm_spec_labels = function(spec) {
      out <- orig(spec)
      stats::setNames(paste0("<", out, ">"), names(out))
    },
    .package = "spicy"
  )
  d <- data.frame(
    y = c(1, 2, 3, 10, 11, 12),
    g = factor(c("a", "a", "a", "b", "b", "b"))
  )

  # 1. Console (`display_labels` reaches spicy_print_table()).
  txt <- withr::with_options(list(width = 200L), {
    invisible(capture.output(out <- table_continuous_lm(d, select = y, by = g)))
    capture.output(print(out))
  })
  expect_true(any(grepl("<Variable>", txt, fixed = TRUE)))
  # The head of a mean and the spanner over the means.
  expect_true(any(grepl("<a>", txt, fixed = TRUE)))
  expect_true(any(grepl("<M>", txt, fixed = TRUE)))
  # The frozen key no longer stands alone in the header row.
  expect_false(any(grepl(" Variable ", txt, fixed = TRUE)))

  # 2. The two-row header builder: flextable / Word, Excel and the
  #    clipboard all print `hdrs$top` and `hdrs$bottom`.
  skip_if_not_installed("flextable", "0.9.10")
  ft <- table_continuous_lm(d, select = y, by = g, output = "flextable")
  hdr <- unlist(ft$header$dataset, use.names = FALSE)
  expect_true(any(grepl("<Variable>", hdr, fixed = TRUE)))
  expect_true(any(grepl("<M>", hdr, fixed = TRUE)))
  expect_true(any(grepl("<a>", hdr, fixed = TRUE)))

  skip_if_not_installed("clipr")
  cap <- new.env(parent = emptyenv())
  with_mocked_bindings(
    table_continuous_lm(d, select = y, by = g, output = "clipboard"),
    clipr_available = function(...) TRUE,
    write_clip = function(content, ...) {
      cap$text <- content
      invisible(content)
    },
    .package = "clipr"
  )
  expect_true(any(grepl("<M>", cap$text, fixed = TRUE)))
  expect_true(any(grepl("<a>", cap$text, fixed = TRUE)))

  # 3. The two engines that resolve column by column through `lab()`.
  skip_if_not_installed("gt")
  g_tbl <- table_continuous_lm(d, select = y, by = g, output = "gt")
  spanners <- vapply(
    as.data.frame(g_tbl[["_spanners"]])$spanner_label,
    function(z) as.character(z)[[1L]],
    character(1)
  )
  # A label of one line is a column label, at the bottom of the header.
  expect_false("<Variable>" %in% spanners)
  expect_true("<M>" %in% spanners)
  heads <- vapply(
    g_tbl[["_boxhead"]]$column_label,
    function(z) as.character(z)[[1L]],
    character(1)
  )
  expect_true("<a>" %in% heads)
  expect_true("<Variable>" %in% heads)
  # The gt column ids stay on the frozen keys: only the labels moved.
  expect_true("Variable" %in% as.data.frame(g_tbl[["_boxhead"]])$var)

  skip_if_not_installed("tinytable")
  tt <- table_continuous_lm(d, select = y, by = g, output = "tinytable")
  # `group_tt()` stores the spanner texts as the row of `group_data_j`;
  # the names it keeps are the heads under the spanners.
  spans <- unlist(tt@group_data_j, use.names = FALSE)
  expect_false(any(grepl("<Variable>", spans, fixed = TRUE)))
  expect_true(any(grepl("<M>", spans, fixed = TRUE)))
  expect_true("<a>" %in% tt@names)
  expect_true("<Variable>" %in% tt@names)
})

# ---- decked heads -----------------------------------------------------------

# Two groups labelled with 12 and 14 characters, two outcomes.
.lm_decked_data <- function() {
  set.seed(20261024)
  g <- factor(
    rep(c("Never smoker", "Current smoker"), each = 20L),
    levels = c("Never smoker", "Current smoker")
  )
  data.frame(
    g = g,
    y = round(60 + 5 * (g == "Current smoker") + stats::rnorm(40L, 0, 12), 1),
    z = round(18 - 2 * (g == "Current smoker") + stats::rnorm(40L, 0, 6), 1)
  )
}

# The headers of a console header row, right of the stub's bar.
.lm_console_heads <- function(line) {
  strsplit(trimws(sub("^.*\u2502", "", line)), " {2,}")[[1L]]
}

test_that("a categorical by decks its headers in the console, Typst, Word and the typed view", {
  skip_on_cran()
  d <- .lm_decked_data()
  tbl <- table_continuous_lm(d, select = c(y, z), by = g)

  # Console: the spanner row, M over the two groups and 95% CI over the
  # bounds, a rule under each, then the header row: each mean headed by
  # its group, the difference by its glyph, the bounds by their role.
  txt <- withr::with_options(list(width = 200L), capture.output(print(tbl)))
  at <- grep("Variable", txt, fixed = TRUE)
  expect_match(txt[[at - 2L]], "^ +M +95% CI +$")
  expect_match(txt[[at - 1L]], "^ +\u2500+ +\u2500+ *$")
  expect_identical(
    .lm_console_heads(txt[[at]]),
    c(
      "Never smoker",
      "Current smoker",
      "\u0394",
      "LL",
      "UL",
      "p",
      "R\u00b2",
      "n"
    )
  )
  m_at <- regexpr("M", txt[[at - 2L]], fixed = TRUE)
  expect_gt(m_at, regexpr("Never smoker", txt[[at]], fixed = TRUE))
  expect_lt(m_at, regexpr("Current smoker", txt[[at]], fixed = TRUE) + 14L)

  # Typst: the spanners on the first row, the heads under them, a label
  # of one line on the bottom row.
  skip_if_not_installed("tinytable")
  typ <- tinytable::save_tt(
    table_continuous_lm(d, select = c(y, z), by = g, output = "tinytable"),
    output = "typst"
  )
  expect_match(
    typ,
    paste0(
      "\n[ ], table.cell(colspan: 2, align: center)[M], [ ], ",
      "table.cell(colspan: 2, align: center)[95% CI], [ ], [ ], [ ],\n",
      "[Variable], [Never smoker], [Current smoker], [\u0394], [LL], [UL], ",
      "[p], [R\u00b2], [n],\n"
    ),
    fixed = TRUE
  )

  # Word: the same two rows, each spanner merged over its columns.
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  docx <- withr::local_tempfile(fileext = ".docx")
  table_continuous_lm(
    d,
    select = c(y, z),
    by = g,
    output = "word",
    word_path = docx
  )
  cells <- officer::docx_summary(officer::read_docx(docx))
  cells <- cells[cells$content_type %in% "table cell", ]
  expect_identical(
    cells$text[cells$row_id == 1L],
    c("", "M", "", "95% CI", "", "", "")
  )
  # The blank cells of the top row stay apart: an empty cell is not a
  # spanner. The labels of one line are on the bottom row.
  expect_identical(
    cells$text[cells$row_id == 2L],
    c(
      "Variable",
      "Never smoker",
      "Current smoker",
      "\u0394",
      "LL",
      "UL",
      "p",
      "R\u00b2",
      "n"
    )
  )

  # The typed view: each mean headed by its group (its `level` too), the
  # contrast by its glyph, the pair of the interval intact. `spanners`
  # stays empty: the mean's spanner groups no level of `by`.
  s <- as_structured(tbl)
  expect_identical(
    s$col_meta[["M (Never smoker)"]]$display_label,
    "Never smoker"
  )
  expect_identical(s$col_meta[["M (Current smoker)"]]$level, "Current smoker")
  expect_identical(s$col_meta[["\u0394"]]$display_label, "\u0394")
  expect_identical(s$ci_pairs[[1L]]$label, "95% CI")
  expect_null(s$spanners)
})

test_that("the note gives the order of the difference after the test, in English and French", {
  skip_on_cran()
  d <- .lm_decked_data()
  delta <- nb("\u0394 = Current smoker \u2212 Never smoker.")
  for (lang in c("en", "fr")) {
    withr::with_options(list(spicy.language = lang), {
      note <- attr(table_continuous_lm(d, select = y, by = g), "note")
      expect_match(
        note,
        paste0(spicy_str("test_lm_t"), ". ", delta),
        fixed = TRUE,
        info = lang
      )
    })
  }
  # The definitions follow the whole inference, the standard errors of a
  # `vcov` included, and stay without a p-value to name a test for.
  hc3 <- attr(table_continuous_lm(d, select = y, by = g, vcov = "HC3"), "note")
  expect_match(hc3, paste0("(HC3). ", delta), fixed = TRUE)
  no_p <- table_continuous_lm(d, select = y, by = g, p_value = FALSE)
  expect_match(
    attr(no_p, "note"),
    paste0(nb("(n = 20). "), delta),
    fixed = TRUE
  )
  # The sentence defines the glyph under every rule, so no list defines it
  # again: neither "all", which defines every other header (M still reads
  # as the mean), nor the Lancet's, which exempts no glyph.
  n_delta <- function(x) sum(gregexpr("\u0394", x, fixed = TRUE)[[1L]] > 0L)
  note_in <- function(style) {
    attr(table_continuous_lm(d, select = y, by = g, style = style), "note")
  }
  all_abbr <- note_in(spicy_style(abbreviations = "all"))
  expect_match(
    all_abbr,
    paste0(delta, nb(" M = mean; CI = confidence interval")),
    fixed = TRUE
  )
  expect_no_match(all_abbr, nb("\u0394 = difference"), fixed = TRUE)
  lancet <- note_in("lancet")
  expect_match(lancet, paste0(delta, " LL=lower limit."), fixed = TRUE)
  expect_no_match(lancet, "\u0394=difference.", fixed = TRUE)
  # One glyph in the note of every theme: the sentence's.
  themes <- list(
    NULL,
    "apa",
    "jama",
    "lancet",
    spicy_style(abbreviations = "none")
  )
  for (style in themes) {
    expect_identical(n_delta(note_in(style)), 1L)
  }
  expect_identical(n_delta(all_abbr), 1L)
  # No contrast shown, no order to give, and the definitions as they were.
  none <- table_continuous_lm(d, select = y, by = g, contrast = "none")
  expect_no_match(attr(none, "note"), "\u0394", fixed = TRUE)
  none_all <- table_continuous_lm(
    d,
    select = y,
    by = g,
    contrast = "none",
    style = spicy_style(abbreviations = "all")
  )
  expect_true(endsWith(
    attr(none_all, "note"),
    nb(" M = mean; R\u00b2 = coefficient of determination.")
  ))
})

test_that("a numeric by has no mean spanner and states no subtraction", {
  skip_on_cran()
  set.seed(3)
  d <- data.frame(x = stats::rnorm(30L), y = stats::rnorm(30L))
  tbl <- table_continuous_lm(d, select = y, by = x)
  txt <- capture.output(print(tbl))
  at <- grep("Variable", txt, fixed = TRUE)
  # The title, a blank line, the interval's spanner and its rule, the
  # header: no mean spanner, the slope having no levels.
  expect_identical(at, 5L)
  expect_match(txt[[at - 2L]], "^ +95% CI +$")
  expect_identical(
    .lm_console_heads(txt[[at]]),
    c("B", "LL", "UL", "p", "R\u00b2", "n")
  )
  expect_no_match(attr(tbl, "note"), "\u0394", fixed = TRUE)
  # No glyph to leave out of the definitions: a slope keeps them all, the
  # coefficient's and the interval's, under "all" and the Lancet's list.
  note_in <- function(style) {
    attr(table_continuous_lm(d, select = y, by = x, style = style), "note")
  }
  all_abbr <- note_in(spicy_style(abbreviations = "all"))
  expect_true(endsWith(
    all_abbr,
    paste(
      nb(
        " B = unstandardized regression coefficient; CI = confidence interval;"
      ),
      nb(
        "LL = lower limit; UL = upper limit; R\u00b2 = coefficient of determination."
      )
    )
  ))
  lancet <- note_in("lancet")
  expect_true(endsWith(
    lancet,
    paste(
      " B=unstandardized regression coefficient. LL=lower limit.",
      "R\u00b2=coefficient of determination. UL=upper limit."
    )
  ))
  expect_no_match(paste(all_abbr, lancet), "\u0394", fixed = TRUE)
  expect_identical(
    names(as.data.frame(tbl)),
    c("variable", "label", "B", "95% CI LL", "95% CI UL", "p", "R\u00b2", "n")
  )
  skip_if_not_installed("tinytable")
  typ <- tinytable::save_tt(
    table_continuous_lm(d, select = y, by = x, output = "tinytable"),
    output = "typst"
  )
  expect_match(
    typ,
    paste0(
      "\n[ ], [ ], table.cell(colspan: 2, align: center)[95% CI], ",
      "[ ], [ ], [ ],\n[Variable], [B], [LL], [UL], [p], [R\u00b2], [n],\n"
    ),
    fixed = TRUE
  )
})

test_that("labels = TRUE with long group labels: each heads its own mean", {
  skip_on_cran()
  set.seed(5)
  a <- "Assigned female at birth (self-report)"
  b <- "Assigned male at birth (self-report)"
  d <- data.frame(
    g = factor(rep(c(a, b), each = 15L), levels = c(a, b)),
    y = round(stats::rnorm(30L, 50, 10), 1)
  )
  attr(d$y, "label") <- "Well-being score (WHO-5 index)"
  attr(d$g, "label") <- "Sex assigned at birth"
  tbl <- table_continuous_lm(d, select = y, by = g, labels = TRUE)
  txt <- withr::with_options(list(width = 250L), capture.output(print(tbl)))
  expect_identical(txt[[1L]], "Continuous outcomes by Sex assigned at birth")
  at <- grep("Variable", txt, fixed = TRUE)
  expect_identical(.lm_console_heads(txt[[at]])[1:3], c(a, b, "\u0394"))
  expect_true(any(grepl("Well-being score (WHO-5 index)", txt, fixed = TRUE)))
  expect_match(
    attr(tbl, "note"),
    paste0(nb("\u0394 = "), b, " \u2212 ", a, "."),
    fixed = TRUE
  )
  # The data frame keeps both levels of the header in each name.
  expect_true(all(paste0("M (", c(a, b), ")") %in% names(as.data.frame(tbl))))
  skip_if_not_installed("flextable", "0.9.10")
  ft <- table_continuous_lm(
    d,
    select = y,
    by = g,
    labels = TRUE,
    output = "flextable"
  )
  expect_identical(unname(unlist(ft$header$dataset[1L, 2:3])), c("M", "M"))
  expect_identical(unname(unlist(ft$header$dataset[2L, 2:3])), c(a, b))
})

test_that("a mean glyph emptied through spicy.labels sets no spanner", {
  skip_on_cran()
  withr::local_options(spicy.labels = list(header_mean = ""), width = 200L)
  d <- .lm_decked_data()
  txt <- capture.output(print(table_continuous_lm(d, select = y, by = g)))
  # The groups head their means, with no spanner over them: the spanner
  # row holds the interval's coverage alone.
  at <- grep("Variable", txt, fixed = TRUE)
  expect_identical(at, 5L)
  expect_match(txt[[at - 2L]], "^ +95% CI +$")
  expect_identical(
    .lm_console_heads(txt[[at]])[1:3],
    c("Never smoker", "Current smoker", "\u0394")
  )
  skip_if_not_installed("tinytable")
  typ <- tinytable::save_tt(
    table_continuous_lm(d, select = y, by = g, output = "tinytable"),
    output = "typst"
  )
  expect_match(
    typ,
    "\n[Variable], [Never smoker], [Current smoker], ",
    fixed = TRUE
  )
})

test_that("table_continuous_lm internal covariance helper covers fallback branches", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mtcars)
  fit_singular <- lm(mpg ~ wt + I(2 * wt), data = mtcars)

  expect_error(
    spicy:::compute_model_vcov(fit, "bogus"),
    "Unknown `vcov` type"
  )

  # sandwich::vcovHC handles rank-deficient fits gracefully by
  # returning the (rank x rank) matrix for the identifiable
  # coefficients, without raising a warning.
  vc <- spicy:::compute_model_vcov(fit_singular, "HC3")
  expect_true(is.matrix(vc))
  expect_equal(dim(vc), c(fit_singular$rank, fit_singular$rank))
  expect_false(anyNA(vc))
})

.export_lm_display_df <- function() {
  data.frame(
    Variable = "x",
    `M (A)` = "1.00",
    p = ".050",
    check.names = FALSE
  )
}

test_that("table_continuous_lm export helper validates excel_path", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  expect_error(
    spicy:::export_continuous_lm_table(
      .export_lm_display_df(),
      output = "excel",
      ci_level = 0.95,
      excel_path = NULL,
      excel_sheet = "Sheet1",
      clipboard_delim = "\t",
      word_path = NULL
    ),
    "excel_path"
  )
})

test_that("table_continuous_lm export helper validates word_path", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable", "0.9.10")
  expect_error(
    spicy:::export_continuous_lm_table(
      .export_lm_display_df(),
      output = "word",
      ci_level = 0.95,
      excel_path = NULL,
      excel_sheet = "Sheet1",
      clipboard_delim = "\t",
      word_path = NULL
    ),
    "word_path"
  )
})

test_that("table_continuous_lm export helper rejects unknown output format", {
  skip_on_cran()
  expect_error(
    spicy:::export_continuous_lm_table(
      .export_lm_display_df(),
      output = "bogus",
      ci_level = 0.95,
      excel_path = NULL,
      excel_sheet = "Sheet1",
      clipboard_delim = "\t",
      word_path = NULL
    ),
    "Unknown output format"
  )
})

# ---- optional outputs ----

test_that("table_continuous_lm tinytable output works", {
  skip_on_cran()
  skip_if_not_installed("tinytable")

  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    output = "tinytable"
  )

  expect_true(inherits(out, "tinytable"))
})

test_that("table_continuous_lm gt output works", {
  skip_on_cran()
  skip_if_not_installed("gt")

  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    output = "gt"
  )

  expect_s3_class(out, "gt_tbl")
})

test_that("table_continuous_lm gt output includes a CI spanner", {
  skip_on_cran()
  skip_if_not_installed("gt")

  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    statistic = TRUE,
    output = "gt"
  )

  spanners <- out[["_spanners"]]
  labels <- unlist(spanners$spanner_label)
  expect_true(any(grepl("CI", labels)))
})

test_that("table_continuous_lm flextable output works", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")

  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    output = "flextable"
  )

  expect_s3_class(out, "flextable")
})

test_that("table_continuous_lm flextable has 2-row header with CI spanner", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")

  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    statistic = TRUE,
    output = "flextable"
  )

  hdr <- out$header$dataset
  expect_equal(nrow(hdr), 2L)
  expect_true(any(grepl("CI", hdr[1, ])))
})

test_that("table_continuous_lm excel output works", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")

  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)

  local_mocked_bindings(
    wb_save = function(wb, file, overwrite = TRUE, ...) {
      invisible(wb)
    },
    .package = "openxlsx2"
  )

  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    output = "excel",
    excel_path = tmp
  )

  expect_equal(out, tmp)
})

test_that("table_continuous_lm word output works", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")

  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)

  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    output = "word",
    word_path = tmp
  )

  expect_equal(out, tmp)
  expect_true(file.exists(tmp))
})

# ---- effect sizes ----

test_that("effect_size = 'cohens_d' matches beta / sigma from lm for binary by", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  fit <- lm(Sepal.Length ~ Species, data = df)
  expected_d <- unname(coef(fit)[2]) / summary(fit)$sigma

  out <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "cohens_d",
    output = "long"
  )

  expect_equal(out$es_type[1], "cohens_d")
  expect_equal(out$es_value[1], expected_d)
})

test_that("effect_size = 'hedges_g' applies the Hedges small-sample correction", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  fit <- lm(Sepal.Length ~ Species, data = df)
  d <- unname(coef(fit)[2]) / summary(fit)$sigma
  df_resid <- df.residual(fit)
  expected_g <- (1 - 3 / (4 * df_resid - 1)) * d

  out <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "hedges_g",
    output = "long"
  )

  expect_equal(out$es_type[1], "hedges_g")
  expect_equal(out$es_value[1], expected_g)
})

test_that("effect_size = 'cohens_d' / 'hedges_g' work with weights via the WLS fit", {
  skip_on_cran()
  df <- data.frame(
    y = c(1, 2, 3, 5, 6, 8, 10, 12),
    g = factor(c("A", "A", "A", "A", "B", "B", "B", "B")),
    w = c(1, 2, 1, 2, 1, 2, 1, 2)
  )
  fit <- lm(y ~ g, data = df, weights = w)
  expected_d <- unname(coef(fit)[2]) / summary(fit)$sigma
  expected_g <- (1 - 3 / (4 * df.residual(fit) - 1)) * expected_d

  out_d <- table_continuous_lm(
    df,
    select = y,
    by = g,
    weights = w,
    effect_size = "cohens_d",
    output = "long"
  )
  out_g <- table_continuous_lm(
    df,
    select = y,
    by = g,
    weights = w,
    effect_size = "hedges_g",
    output = "long"
  )

  expect_equal(out_d$es_value[1], expected_d)
  expect_equal(out_g$es_value[1], expected_g)
})

test_that("effect_size = 'cohens_d' / 'hedges_g' error when by is not a 2-level categorical", {
  skip_on_cran()
  expect_error(
    table_continuous_lm(
      iris,
      select = Sepal.Length,
      by = Species,
      effect_size = "cohens_d",
      output = "long"
    ),
    "exactly two non-empty levels"
  )
  expect_error(
    table_continuous_lm(
      iris,
      select = Sepal.Length,
      by = Species,
      effect_size = "hedges_g",
      output = "long"
    ),
    "exactly two non-empty levels"
  )
  expect_error(
    table_continuous_lm(
      iris,
      select = Sepal.Length,
      by = Petal.Width,
      effect_size = "cohens_d",
      output = "long"
    ),
    "exactly two non-empty levels"
  )
})

test_that("effect_size = 'omega2' matches Hays' formula and is truncated at 0", {
  skip_on_cran()
  fit <- lm(Sepal.Length ~ Species, data = iris)
  ss_total <- sum((iris$Sepal.Length - mean(iris$Sepal.Length))^2)
  ss_resid <- sum(residuals(fit)^2)
  ss_effect <- ss_total - ss_resid
  df_effect <- length(coef(fit)) - 1L
  df_resid <- df.residual(fit)
  mse <- ss_resid / df_resid
  expected <- max(0, (ss_effect - df_effect * mse) / (ss_total + mse))

  out <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "omega2",
    output = "long"
  )

  expect_equal(out$es_type[1], "omega2")
  expect_equal(out$es_value[1], expected)

  null_df <- data.frame(
    y = c(1, 2, 3, 1, 2, 3),
    g = factor(c("A", "A", "A", "B", "B", "B"))
  )
  out_null <- table_continuous_lm(
    null_df,
    select = y,
    by = g,
    effect_size = "omega2",
    output = "long"
  )
  expect_equal(out_null$es_value[1], 0)
})

test_that("effect sizes are invariant to the choice of vcov", {
  skip_on_cran()
  df <- data.frame(
    y = c(1, 1.2, 1.1, 5, 7.5, 10),
    x = factor(c("A", "A", "A", "B", "B", "B"))
  )

  for (es in c("f2", "cohens_d", "hedges_g", "omega2")) {
    classical <- table_continuous_lm(
      df,
      select = y,
      by = x,
      vcov = "classical",
      effect_size = es,
      output = "long"
    )
    robust <- table_continuous_lm(
      df,
      select = y,
      by = x,
      vcov = "HC3",
      effect_size = es,
      output = "long"
    )
    expect_equal(classical$es_value[1], robust$es_value[1])
  }
})

test_that("effect_size column header reflects the chosen metric in wide outputs", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)

  out_d <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "cohens_d",
    output = "data.frame"
  )
  out_g <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "hedges_g",
    output = "data.frame"
  )
  out_omega <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "omega2",
    output = "data.frame"
  )

  expect_true("d" %in% names(out_d))
  expect_true("g" %in% names(out_g))
  expect_true("ω²" %in% names(out_omega))
})

test_that("effect_size_ci computes valid noncentral CIs containing the point estimate", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)

  for (es in c("cohens_d", "hedges_g")) {
    out <- table_continuous_lm(
      df,
      select = Sepal.Length,
      by = Species,
      effect_size = es,
      effect_size_ci = TRUE,
      output = "long"
    )
    expect_true(is.finite(out$es_ci_lower[1]))
    expect_true(is.finite(out$es_ci_upper[1]))
    expect_lt(out$es_ci_lower[1], out$es_value[1])
    expect_gt(out$es_ci_upper[1], out$es_value[1])
  }

  for (es in c("f2", "omega2")) {
    out <- table_continuous_lm(
      iris,
      select = Sepal.Length,
      by = Species,
      effect_size = es,
      effect_size_ci = TRUE,
      output = "long"
    )
    expect_true(is.finite(out$es_ci_lower[1]))
    expect_true(is.finite(out$es_ci_upper[1]))
    expect_lte(out$es_ci_lower[1], out$es_value[1])
    expect_gte(out$es_ci_upper[1], out$es_value[1])
  }
})

test_that("effect_size_ci CIs match effectsize package for d and g (nct)", {
  skip_on_cran()
  skip_if_not_installed("effectsize")
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)

  out_d <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "cohens_d",
    effect_size_ci = TRUE,
    output = "long"
  )
  ed <- effectsize::cohens_d(
    Sepal.Length ~ Species,
    data = df,
    ci_method = "nct"
  )
  expect_equal(abs(out_d$es_value[1]), abs(ed$Cohens_d), tolerance = 1e-6)
  expect_equal(
    sort(c(out_d$es_ci_lower[1], out_d$es_ci_upper[1])),
    sort(abs(c(ed$CI_low, ed$CI_high))),
    tolerance = 1e-4
  )

  out_g <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    output = "long"
  )
  eg <- effectsize::hedges_g(
    Sepal.Length ~ Species,
    data = df,
    ci_method = "nct"
  )
  expect_equal(abs(out_g$es_value[1]), abs(eg$Hedges_g), tolerance = 1e-4)
  expect_equal(
    sort(c(out_g$es_ci_lower[1], out_g$es_ci_upper[1])),
    sort(abs(c(eg$CI_low, eg$CI_high))),
    tolerance = 1e-4
  )
})

test_that("effect_size_ci is invariant to vcov choice", {
  skip_on_cran()
  df <- data.frame(
    y = c(1, 1.2, 1.1, 5, 7.5, 10),
    x = factor(c("A", "A", "A", "B", "B", "B"))
  )
  for (es in c("f2", "cohens_d", "hedges_g", "omega2")) {
    classical <- table_continuous_lm(
      df,
      select = y,
      by = x,
      vcov = "classical",
      effect_size = es,
      effect_size_ci = TRUE,
      output = "long"
    )
    robust <- table_continuous_lm(
      df,
      select = y,
      by = x,
      vcov = "HC3",
      effect_size = es,
      effect_size_ci = TRUE,
      output = "long"
    )
    expect_equal(classical$es_ci_lower[1], robust$es_ci_lower[1])
    expect_equal(classical$es_ci_upper[1], robust$es_ci_upper[1])
  }
})

test_that("effect_size_ci = TRUE adds bracket notation in wide display", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  out <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    digits = 2L,
    effect_size_digits = 2L
  )
  display <- spicy:::build_wide_display_df_continuous_lm(
    out,
    digits = 2L,
    effect_size_digits = 2L,
    decimal_mark = ".",
    ci_level = 0.95,
    show_statistic = FALSE,
    show_p_value = TRUE,
    show_n = TRUE,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    r2_type = "r2",
    ci = TRUE
  )

  expect_match(display$g[1], "^[0-9.]+ \\[[0-9.]+, [0-9.]+\\]$")
})

test_that("effect_size_ci = TRUE adds numeric LL/UL columns in wide raw", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  out <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "cohens_d",
    effect_size_ci = TRUE,
    output = "data.frame"
  )

  # Decision 26: the wide raw bounds carry the LONG output's names,
  # derived from the frozen `es_ci` token. The 0.12.x names are gone.
  expect_true(all(
    c("d", "es_ci_lower", "es_ci_upper") %in% names(out)
  ))
  expect_false(any(
    c("effect_size_ci_lower", "effect_size_ci_upper") %in% names(out)
  ))
  expect_type(out$es_ci_lower, "double")
  expect_type(out$es_ci_upper, "double")
  expect_lt(out$es_ci_lower[1], out$d[1])
  expect_gt(out$es_ci_upper[1], out$d[1])
  # One quantity, one name: the wide bounds equal the long bounds.
  lng <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "cohens_d",
    effect_size_ci = TRUE,
    output = "long"
  )
  expect_identical(out$es_ci_lower[1], lng$es_ci_lower[1])
  expect_identical(out$es_ci_upper[1], lng$es_ci_upper[1])
})

test_that("effect_size_ci = TRUE warns and resets when effect_size is none", {
  skip_on_cran()
  expect_warning(
    out <- table_continuous_lm(
      iris,
      select = Sepal.Length,
      by = Species,
      effect_size_ci = TRUE,
      output = "long"
    ),
    "effect_size_ci.*is ignored"
  )
  expect_true(all(is.na(out$es_ci_lower)))
  expect_true(all(is.na(out$es_ci_upper)))
})

test_that("effect_size_ci validates as logical scalar", {
  skip_on_cran()
  expect_error(
    table_continuous_lm(
      iris,
      select = Sepal.Length,
      by = Species,
      effect_size_ci = NA,
      output = "long"
    ),
    "effect_size_ci.*TRUE or FALSE"
  )
})

test_that("ci_level controls effect-size CI width", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  out_95 <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "cohens_d",
    effect_size_ci = TRUE,
    ci_level = 0.95,
    output = "long"
  )
  out_99 <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "cohens_d",
    effect_size_ci = TRUE,
    ci_level = 0.99,
    output = "long"
  )

  width_95 <- out_95$es_ci_upper[1] - out_95$es_ci_lower[1]
  width_99 <- out_99$es_ci_upper[1] - out_99$es_ci_lower[1]
  expect_gt(width_99, width_95)
})

test_that("degenerate models still preserve the predictor label", {
  skip_on_cran()
  df <- data.frame(
    y_ok = c(1, 2, 3, 4, 5, 6),
    y_bad = c(NA, NA, NA, NA, NA, 1),
    g = factor(c("A", "A", "A", "B", "B", "B"))
  )
  attr(df$g, "label") <- "Group label"

  # y_bad has no data in A: no model, and the note says why.
  out <- table_continuous_lm(
    df,
    select = c(y_ok, y_bad),
    by = g,
    labels = TRUE,
    output = "long"
  )

  expect_true(all(out$predictor_label == "Group label"))
})

test_that("long output uses an integer nobs and double degrees of freedom", {
  skip_on_cran()
  out_num <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Petal.Width,
    output = "long"
  )
  out_cat <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "long"
  )
  # The empty-row template is internal: it carries the compute frame's
  # names (`n`, `df1`, `df2`), which the long output renames.
  out_empty <- spicy:::make_empty_lm_rows("y", "Y", "continuous")

  # nobs is a count -> integer. The degrees of freedom follow the
  # statistic: a t carries its own in `df`, fractional under the
  # Satterthwaite df of cluster-robust inference (CR2), so `df` is double
  # like `df.residual`. Whole-number values still equal their integer
  # value (e.g., 147.0).
  expect_type(out_num$nobs, "integer")
  expect_type(out_num$df, "double")
  expect_type(out_num$df.residual, "double")
  expect_type(out_cat$nobs, "integer")
  expect_type(out_cat$df, "double")
  expect_type(out_cat$df.residual, "double")
  # The slope's t: the residual df of the model in `df`, no `df.residual`.
  expect_identical(out_num$test_type, "t")
  expect_identical(c(out_num$df, out_num$df.residual), c(148, NA))
  # The F of the factor: both.
  expect_identical(c(out_cat$df[[1L]], out_cat$df.residual[[1L]]), c(2, 147))
  expect_type(out_empty$n, "integer")
  expect_type(out_empty$df1, "integer")
  expect_type(out_empty$df2, "double")
})

test_that("effect_size = 'none' yields NA es_type and es_value in long output", {
  skip_on_cran()
  out <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "long"
  )

  expect_true(all(is.na(out$es_type)))
  expect_true(all(is.na(out$es_value)))
})

# ---- coercion + broom integration ----

test_that("as.data.frame.spicy_continuous_lm_table returns the displayed table", {
  skip_on_cran()
  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex
  )
  df <- as.data.frame(out)

  expect_identical(class(df), "data.frame")
  # The displayed table with its numbers, exactly `output = "data.frame"`
  # (decision 5 of the ADR of 2026-10-20).
  expect_identical(
    df,
    table_continuous_lm(
      sochealth,
      select = c(wellbeing_score, bmi),
      by = sex,
      output = "data.frame"
    )
  )
  # The note is the one attribute that travels: no `by_var` /
  # `group_var` provenance on the coerced frame.
  expect_identical(
    setdiff(names(attributes(df)), c("names", "row.names", "class")),
    "note"
  )
  expect_identical(attr(df, "note"), attr(out, "note"))
  # One row per outcome, the key columns then the printed columns.
  expect_identical(
    names(df),
    c(
      "variable",
      "label",
      "M (Female)",
      "M (Male)",
      "\u0394",
      "95% CI LL",
      "95% CI UL",
      "p",
      "R²",
      "n"
    )
  )
  expect_identical(df$variable, c("wellbeing_score", "bmi"))
  expect_equal(nrow(df), nrow(as_structured(out)$body))
  expect_identical(rownames(df), c("1", "2"))
  expect_type(df$n, "double")
  # Original object is unchanged.
  expect_true(inherits(out, "spicy_continuous_lm_table"))
  expect_true(!is.null(attr(out, "ci_level")))
})

test_that("as_tibble.spicy_continuous_lm_table returns a tbl_df", {
  skip_on_cran()
  skip_if_not_installed("tibble")
  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex
  )
  tib <- tibble::as_tibble(out)
  expect_s3_class(tib, "tbl_df")
  # The same displayed table as as.data.frame().
  df <- as.data.frame(out)
  expect_identical(names(tib), names(df))
  expect_equal(nrow(tib), nrow(df))
  expect_equal(tib$p, df$p)
  expect_true(inherits(out, "spicy_continuous_lm_table"))
})

test_that("tidy() returns one row per parameter for binary categorical by", {
  skip_on_cran()
  skip_if_not_installed("broom")
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  out <- table_continuous_lm(
    df,
    select = c(Sepal.Length, Petal.Width),
    by = Species
  )
  tidy_out <- broom::tidy(out)

  # Two outcomes x (2 emmeans + 1 contrast) = 6 rows.
  expect_equal(nrow(tidy_out), 6L)
  expect_setequal(
    unique(tidy_out$estimate_type),
    c("emmean", "difference")
  )
  # The difference rows have non-NA p.value; emmeans do not.
  diffs <- tidy_out[tidy_out$estimate_type == "difference", ]
  emmeans <- tidy_out[tidy_out$estimate_type == "emmean", ]
  expect_true(all(!is.na(diffs$p.value)))
  expect_true(all(is.na(emmeans$p.value)))
  # Standard broom columns present.
  expect_true(all(
    c(
      "variable",
      "label",
      "term",
      "estimate_type",
      "estimate",
      "std.error",
      "conf.low",
      "conf.high",
      "statistic",
      "p.value"
    ) %in%
      names(tidy_out)
  ))
})

test_that("tidy() handles 3-level categorical by (no contrast row)", {
  skip_on_cran()
  skip_if_not_installed("broom")
  out <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species
  )
  tidy_out <- broom::tidy(out)

  # 3 emmeans, no difference / slope rows.
  expect_equal(nrow(tidy_out), 3L)
  expect_true(all(tidy_out$estimate_type == "emmean"))
  expect_true(all(is.na(tidy_out$p.value)))
})

test_that("tidy() handles numeric predictor (slope row)", {
  skip_on_cran()
  skip_if_not_installed("broom")
  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = age
  )
  tidy_out <- broom::tidy(out)

  expect_equal(nrow(tidy_out), 2L)
  expect_true(all(tidy_out$estimate_type == "slope"))
  expect_true(all(!is.na(tidy_out$p.value)))
  expect_true(all(!is.na(tidy_out$conf.low)))
})

test_that("glance() returns one row per outcome with model-level stats", {
  skip_on_cran()
  skip_if_not_installed("broom")
  out <- table_continuous_lm(
    iris,
    select = c(Sepal.Length, Petal.Width),
    by = Species,
    effect_size = "omega2",
    effect_size_ci = TRUE
  )
  glance_out <- broom::glance(out)

  expect_equal(nrow(glance_out), 2L)
  expect_true(all(
    c(
      "variable",
      "label",
      "predictor_type",
      "test_type",
      "statistic",
      "df",
      "df.residual",
      "p.value",
      "r.squared",
      "adj.r.squared",
      "es_type",
      "es_value",
      "es_ci_lower",
      "es_ci_upper",
      "nobs"
    ) %in%
      names(glance_out)
  ))
  expect_true(all(glance_out$test_type == "F"))
  expect_true(all(!is.na(glance_out$r.squared)))
  expect_true(all(!is.na(glance_out$es_value)))
})

test_that("glance() exposes test_type 't' for numeric predictors", {
  skip_on_cran()
  skip_if_not_installed("broom")
  out <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = age
  )
  glance_out <- broom::glance(out)
  expect_equal(glance_out$test_type[1], "t")
})

test_that("glance() reports the displayed test: the t of a two-level contrast", {
  skip_on_cran()
  skip_if_not_installed("broom")
  out <- table_continuous_lm(
    sochealth,
    select = bmi,
    by = sex,
    statistic = TRUE
  )
  g <- broom::glance(out)
  expect_identical(g$test_type, "t")
  expect_equal(g$statistic, 2.373843, tolerance = 1e-6)
  expect_identical(g$df, 1186)
  expect_true(is.na(g$df.residual))
  expect_match(
    paste(capture.output(print(out)), collapse = "\n"),
    "t(1186)",
    fixed = TRUE
  )
  # The long output keeps both rows: the F of the model, the square of
  # the t, and the t of the contrast.
  lg <- table_continuous_lm(sochealth, select = bmi, by = sex, output = "long")
  expect_identical(lg$test_type, c("F", "t"))
  expect_equal(lg$statistic[[1L]], g$statistic^2, tolerance = 1e-8)
  # Without the contrast, the table displays the F, and so does glance().
  g0 <- broom::glance(table_continuous_lm(
    sochealth,
    select = bmi,
    by = sex,
    contrast = "none"
  ))
  expect_identical(g0$test_type, "F")
  expect_identical(c(g0$df, g0$df.residual), c(1, 1186))
})

test_that("coercion is a no-op on the original object", {
  skip_on_cran()
  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex
  )
  attr_pre <- names(attributes(out))
  cls_pre <- class(out)
  invisible(as.data.frame(out))
  if (requireNamespace("tibble", quietly = TRUE)) {
    invisible(tibble::as_tibble(out))
  }
  if (requireNamespace("broom", quietly = TRUE)) {
    invisible(broom::tidy(out))
    invisible(broom::glance(out))
  }
  expect_identical(class(out), cls_pre)
  expect_identical(names(attributes(out)), attr_pre)
})

# ---- p_digits ----

test_that("format_p_value derives threshold from digits", {
  skip_on_cran()
  expect_equal(spicy:::format_p_value(0.045, ".", 3L), ".045")
  expect_equal(spicy:::format_p_value(0.0008, ".", 3L), "<.001")
  expect_equal(spicy:::format_p_value(0.0451, ".", 4L), ".0451")
  expect_equal(spicy:::format_p_value(0.00008, ".", 4L), "<.0001")
  expect_equal(spicy:::format_p_value(0.05, ".", 2L), ".05")
  expect_equal(spicy:::format_p_value(0.005, ".", 2L), "<.01")
})

test_that("format_p_value respects European decimal mark across digits", {
  skip_on_cran()
  # A comma keeps the leading zero at every precision: ",045" is not a
  # number (BIPM, SI brochure 9th ed., 5.4.4).
  expect_equal(spicy:::format_p_value(0.045, ",", 3L), "0,045")
  expect_equal(spicy:::format_p_value(0.0008, ",", 3L), "<0,001")
  expect_equal(spicy:::format_p_value(0.00008, ",", 4L), "<0,0001")
  expect_equal(spicy:::format_p_value(0.005, ",", 2L), "<0,01")
})

test_that("an explicit leading_zero still outranks the mark", {
  skip_on_cran()
  # The pair's lever (`cross_tab()` has no style layer): it can force
  # the drop back under a comma, and force the zero under a point.
  expect_equal(
    spicy:::format_p_value(0.045, ",", 3L, leading_zero = FALSE),
    ",045"
  )
  expect_equal(
    spicy:::format_p_value(0.045, ".", 3L, leading_zero = TRUE),
    "0.045"
  )
})

test_that("options(OutDec) cannot override a typed decimal_mark", {
  skip_on_cran()
  # Beside the shared formatters because that is where the leak was:
  # `formatC()` and `as.character()` both read the session option, so a
  # user with `OutDec = ","` got commas out of a table that asked for a
  # point -- the substitution that owns the mark looks for a dot and
  # found none. The whole rendered surface is compared, not a sample.
  d <- mtcars
  d$am <- factor(d$am, labels = c("auto", "manual"))
  d$cyl <- factor(d$cyl)
  fit <- stats::lm(mpg ~ wt, data = d)
  render <- function() {
    c(
      spicy:::format_number(37.226, 2L, "."),
      spicy:::format_number(1.75e11, 2L, "."),
      spicy:::format_p_value(0.045, "."),
      spicy:::format_p_value(0.0004, "."),
      spicy:::format_p_threshold(0.05, "."),
      spicy:::.mark_decimal(2.84, "."),
      spicy:::.ci_pct_str(0.975),
      capture.output(print(
        table_categorical(d, cyl, by = am, decimal_mark = ".")
      )),
      capture.output(print(
        table_continuous(d, mpg, by = am, decimal_mark = ".")
      )),
      capture.output(print(
        table_continuous_lm(d, mpg, by = am, decimal_mark = ".")
      )),
      capture.output(print(
        table_outcome(d, outcome = mpg, select = am, decimal_mark = ".")
      )),
      capture.output(print(
        table_regression(fit, stars = TRUE, decimal_mark = ".")
      )),
      capture.output(print(cross_tab(d, cyl, am, decimal_mark = "."))),
      capture.output(print(freq(d, cyl, decimal_mark = ".")))
    )
  }
  dot <- render()
  expect_false(any(grepl("[0-9],[0-9]", dot)))
  expect_identical(withr::with_options(list(OutDec = ","), render()), dot)

  # And the comma the user DID ask for is unaffected by the option too.
  comma <- function() {
    c(
      spicy:::format_number(37.226, 2L, ","),
      spicy:::format_p_value(0.0004, ","),
      spicy:::format_p_threshold(0.05, ","),
      spicy:::.mark_decimal(2.84, ","),
      capture.output(print(
        table_regression(fit, stars = TRUE, decimal_mark = ",")
      ))
    )
  }
  expect_identical(withr::with_options(list(OutDec = ","), comma()), comma())
})

test_that("options(OutDec) cannot reach the renderers outside the shared formatters", {
  skip_on_cran()
  # The witness above covers the five families, the pair and the shared
  # formatters. Several renderers write their own `formatC()` and never
  # pass through `format_number()`; a mutation reverting THEIR pins left
  # the whole suite green, so they get a witness of their own here.
  #
  # One entry per pinned site:
  #   the survey twin's cell formatter  R/table_categorical_svy_render.R
  #   print.spicy_assoc_detail          R/assoc.R
  #   print.spicy_assoc_table           R/assoc.R
  #   format_signed(), change tokens    R/regression_nested.R
  #   the fractional Satterthwaite df   R/table_continuous_lm_render.R
  #   the GEE working-correlation alpha R/regression_titlefooter.R
  #   the R-hat and MCSE cells          R/regression_render.R
  skip_if_not_installed("survey")
  d <- mtcars
  d$am <- factor(d$am, labels = c("auto", "manual"))
  d$cyl <- factor(d$cyl)
  des <- survey::svydesign(ids = ~1, data = d, weights = ~1)
  tbl <- table(d$cyl, d$am)
  m1 <- stats::lm(mpg ~ wt, data = d)
  m2 <- stats::lm(mpg ~ wt + hp, data = d)
  # A fractional df2 is what sends `format_df()` down its `formatC()`
  # branch; an integer one returns early through `as.character()`.
  df_block <- data.frame(
    test_type = "t",
    df1 = 1,
    df2 = 45.3,
    statistic = 2,
    predictor_type = "categorical",
    estimate = c(NA, 1),
    level = c("A", "B"),
    stringsAsFactors = FALSE
  )
  cell <- function(field, value) {
    spicy:::format_cell_value(
      long_row = stats::setNames(list(value), field),
      cs = list(token = field, fields = field),
      stars_map = NULL,
      digits = 2L,
      p_digits = 3L,
      effect_size_digits = 2L,
      decimal_mark = ".",
      show_columns = field
    )
  }
  render <- function() {
    c(
      capture.output(print(
        table_categorical_svy(des, select = cyl, by = am, decimal_mark = ".")
      )),
      capture.output(print(cramer_v(tbl, detail = TRUE))),
      capture.output(print(assoc_measures(tbl))),
      capture.output(print(
        table_regression(list(m1, m2), nested = TRUE, decimal_mark = ".")
      )),
      spicy:::get_test_header_lm(df_block, TRUE, TRUE),
      spicy:::.format_gee_for_frame(
        list(
          info = list(
            class = "geeglm",
            extras = list(gee_corstr = "exchangeable", gee_alpha = 0.077)
          )
        ),
        "."
      ),
      cell("rhat", 1.0125),
      cell("mcse", 0.0995)
    )
  }
  dot <- render()
  # Sentinel: an empty or all-blank render() would make the identity
  # below vacuous.
  expect_true(sum(nzchar(dot)) > 20L)
  expect_false(any(grepl("[0-9],[0-9]", dot)))
  expect_identical(withr::with_options(list(OutDec = ","), render()), dot)

  # Every site that has a mark to follow follows the argument, not the
  # session: same call, comma asked for, comma out under either option.
  comma <- function() {
    c(
      capture.output(print(
        table_categorical_svy(des, select = cyl, by = am, decimal_mark = ",")
      )),
      capture.output(print(
        table_regression(list(m1, m2), nested = TRUE, decimal_mark = ",")
      )),
      spicy:::.format_gee_for_frame(
        list(
          info = list(
            class = "geeglm",
            extras = list(gee_corstr = "exchangeable", gee_alpha = 0.077)
          )
        ),
        ","
      )
    )
  }
  com <- comma()
  expect_identical(withr::with_options(list(OutDec = "."), comma()), com)
  expect_identical(withr::with_options(list(OutDec = ","), comma()), com)
  # The two sites this branch taught the mark, asserted by value: the
  # change tokens used to read "+0.07" over cells reading "0,75".
  expect_true(any(grepl("+0,07", com, fixed = TRUE)))
  # F-change is a test statistic: the mark, and no sign.
  expect_true(any(grepl(" 12,38", com, fixed = TRUE)))
  expect_false(any(grepl("+12,38", com, fixed = TRUE)))
  expect_false(any(grepl("+0.07", com, fixed = TRUE)))
  expect_true(any(grepl(nb("alpha = 0,08"), com, fixed = TRUE)))
})

test_that("format_p_value handles NA and falls back to default for bad digits", {
  skip_on_cran()
  expect_equal(spicy:::format_p_value(NA_real_, ".", 3L), "")
  # Non-finite or < 1 digits silently fall back to digits=3.
  expect_equal(spicy:::format_p_value(0.045, ".", 0L), ".045")
  expect_equal(spicy:::format_p_value(0.045, ".", -1L), ".045")
})

test_that("p_digits argument propagates through table_continuous_lm()", {
  skip_on_cran()
  out_3 <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    output = "default"
  )
  out_4 <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    p_digits = 4,
    output = "default"
  )
  out_2 <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    p_digits = 2,
    output = "default"
  )

  expect_equal(attr(out_3, "p_digits"), 3L)
  expect_equal(attr(out_4, "p_digits"), 4L)
  expect_equal(attr(out_2, "p_digits"), 2L)
})

test_that("p_digits changes the rendered p value in wide display", {
  skip_on_cran()
  # The printed object: the builder reads its internal names.
  tbl <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex
  )
  display_3 <- spicy:::build_wide_display_df_continuous_lm(
    tbl,
    digits = 2L,
    fit_digits = 2L,
    effect_size_digits = 2L,
    p_digits = 3L,
    decimal_mark = ".",
    ci_level = 0.95,
    show_statistic = FALSE,
    show_p_value = TRUE,
    show_n = TRUE,
    effect_size = "none",
    effect_size_ci = FALSE,
    r2_type = "r2",
    ci = TRUE
  )
  display_4 <- spicy:::build_wide_display_df_continuous_lm(
    tbl,
    digits = 2L,
    fit_digits = 2L,
    effect_size_digits = 2L,
    p_digits = 4L,
    decimal_mark = ".",
    ci_level = 0.95,
    show_statistic = FALSE,
    show_p_value = TRUE,
    show_n = TRUE,
    effect_size = "none",
    effect_size_ci = FALSE,
    r2_type = "r2",
    ci = TRUE
  )

  # The p column is named "p". With p_digits = 3, format is X.XXX or
  # <.001; with p_digits = 4 it is X.XXXX or <.0001.
  expect_match(display_3$p[1], "^[<.0-9]+$")
  expect_match(display_4$p[1], "^[<.0-9]+$")
  # Number of fractional digits in the rendered string should match
  # p_digits, except for "<.0..1" which has digits chars after the dot.
  count_after_dot <- function(s) nchar(sub("^.*\\.", "", s))
  expect_equal(count_after_dot(display_3$p[1]), 3L)
  expect_equal(count_after_dot(display_4$p[1]), 4L)
})

test_that("p_digits validates as a single positive integer", {
  skip_on_cran()
  expect_error(
    table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      p_digits = 0
    ),
    "positive whole number"
  )
  expect_error(
    table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      p_digits = -1
    ),
    "positive whole number"
  )
  expect_error(
    table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      p_digits = c(2, 3)
    ),
    "positive whole number"
  )
  expect_error(
    table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      p_digits = NA
    ),
    "positive whole number"
  )
})

# ---- decimal alignment ----

test_that("decimal_align_strings aligns dots in heterogeneous-magnitude column", {
  skip_on_cran()
  out <- spicy:::decimal_align_strings(
    c("1234.56", "0.05", "42.30"),
    decimal_mark = "."
  )
  # All values padded to identical width.
  expect_equal(length(unique(nchar(out))), 1L)
  # Decimal-point positions identical across rows.
  dot_pos <- vapply(
    out,
    function(s) regexpr(".", s, fixed = TRUE),
    integer(1)
  )
  expect_equal(length(unique(dot_pos)), 1L)
})

test_that("decimal_align_strings handles integers (no dot) as if dotted at end", {
  skip_on_cran()
  out <- spicy:::decimal_align_strings(
    c("1.23", "100", "12.5"),
    decimal_mark = "."
  )
  expect_equal(length(unique(nchar(out))), 1L)
})

test_that("decimal_align_strings handles blanks and NA as full-width spaces", {
  skip_on_cran()
  out <- spicy:::decimal_align_strings(
    c("1.23", "", NA_character_, "42.5"),
    decimal_mark = "."
  )
  expect_equal(length(unique(nchar(out))), 1L)
  # Blank/NA become whitespace-only of the right width.
  expect_true(!nzchar(trimws(out[2])))
  expect_true(!nzchar(trimws(out[3])))
})

test_that("decimal_align_strings respects European decimal mark", {
  skip_on_cran()
  out <- spicy:::decimal_align_strings(
    c("1,23", "0,05", "42,30"),
    decimal_mark = ","
  )
  expect_equal(length(unique(nchar(out))), 1L)
  comma_pos <- vapply(
    out,
    function(s) regexpr(",", s, fixed = TRUE),
    integer(1)
  )
  expect_equal(length(unique(comma_pos)), 1L)
})

test_that("decimal_align_strings handles bracket notation like '0.18 [0.07, 0.30]'", {
  skip_on_cran()
  out <- spicy:::decimal_align_strings(
    c("0.18 [0.07, 0.30]", "12.34 [10.0, 14.7]"),
    decimal_mark = "."
  )
  expect_equal(length(unique(nchar(out))), 1L)
  # First-dot positions aligned across rows.
  first_dot <- vapply(
    out,
    function(s) regexpr(".", s, fixed = TRUE),
    integer(1)
  )
  expect_equal(length(unique(first_dot)), 1L)
})

test_that("align='decimal' is the default and pads ASCII display values", {
  skip_on_cran()
  # A rendering attribute: it lives on the printed object only.
  out <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex
  )
  expect_equal(attr(out, "align"), "decimal")
})

test_that("align='decimal' produces dot-aligned numeric columns", {
  skip_on_cran()
  # Test the pre-padding pipeline that the ASCII print method applies:
  # build the display df, then pre-pad numeric columns. All values in
  # each numeric column must end up with identical nchar (and therefore
  # identically-positioned decimal marks). The builder reads the printed
  # object.
  tbl <- table_continuous_lm(
    sochealth,
    select = c(wellbeing_score, bmi),
    by = sex,
    statistic = TRUE,
    effect_size = "hedges_g",
    effect_size_ci = TRUE
  )
  display <- spicy:::build_wide_display_df_continuous_lm(
    tbl,
    digits = 2L,
    fit_digits = 2L,
    effect_size_digits = 2L,
    decimal_mark = ".",
    ci_level = 0.95,
    show_statistic = TRUE,
    show_p_value = TRUE,
    show_n = TRUE,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    r2_type = "r2",
    ci = TRUE
  )
  numeric_cols <- setdiff(seq_along(display), 1L)
  for (j in numeric_cols) {
    display[[j]] <- spicy:::decimal_align_strings(
      display[[j]],
      decimal_mark = "."
    )
  }
  for (j in numeric_cols) {
    vals <- display[[j]]
    if (all(!nzchar(trimws(vals)))) {
      next
    }
    expect_equal(
      length(unique(nchar(vals))),
      1L,
      info = sprintf(
        "Column '%s' has heterogeneous widths after decimal padding.",
        names(display)[j]
      )
    )
  }
})

test_that("align='center' restores the legacy column-by-column rendering", {
  skip_on_cran()
  out_decimal <- capture.output(
    table_continuous_lm(
      sochealth,
      select = c(wellbeing_score, bmi),
      by = sex
    )
  )
  out_center <- capture.output(
    table_continuous_lm(
      sochealth,
      select = c(wellbeing_score, bmi),
      by = sex,
      align = "center"
    )
  )
  # Different alignment strategies should produce different output.
  expect_false(identical(out_decimal, out_center))
})

test_that("align argument validates", {
  skip_on_cran()
  expect_error(
    table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      align = "bogus"
    ),
    "`align` must be one of",
    class = "spicy_invalid_input"
  )
})

test_that("align='decimal' on gt and tinytable returns valid styled objects", {
  skip_on_cran()
  skip_if_not_installed("gt")
  skip_if_not_installed("tinytable")
  expect_s3_class(
    table_continuous_lm(
      sochealth,
      select = c(wellbeing_score, bmi),
      by = sex,
      output = "gt"
    ),
    "gt_tbl"
  )
  expect_true(inherits(
    table_continuous_lm(
      sochealth,
      select = c(wellbeing_score, bmi),
      by = sex,
      output = "tinytable"
    ),
    "tinytable"
  ))
})

# ---- wide raw respects ci_level for contrast CI columns ----

test_that("wide raw uses ci_level-derived names for contrast CI columns", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)

  out_95 <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    ci_level = 0.95,
    output = "data.frame"
  )
  out_99 <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    ci_level = 0.99,
    output = "data.frame"
  )

  expect_true(all(c("95% CI LL", "95% CI UL") %in% names(out_95)))
  expect_false(any(c("99% CI LL", "99% CI UL") %in% names(out_95)))
  expect_true(all(c("99% CI LL", "99% CI UL") %in% names(out_99)))
  expect_false(any(c("95% CI LL", "95% CI UL") %in% names(out_99)))

  width_95 <- out_95[["95% CI UL"]][1] - out_95[["95% CI LL"]][1]
  width_99 <- out_99[["99% CI UL"]][1] - out_99[["99% CI LL"]][1]
  expect_gt(width_99, width_95)
})

test_that("wide raw column names match wide display when ci_level is custom", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)

  raw_99 <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    ci_level = 0.99,
    output = "data.frame"
  )
  # The builder reads the printed object.
  tbl <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    ci_level = 0.99
  )
  display_99 <- spicy:::build_wide_display_df_continuous_lm(
    tbl,
    digits = 2L,
    fit_digits = 2L,
    effect_size_digits = 2L,
    decimal_mark = ".",
    ci_level = 0.99,
    show_statistic = FALSE,
    show_p_value = TRUE,
    show_n = TRUE,
    effect_size = "none",
    effect_size_ci = FALSE,
    r2_type = "r2",
    ci = TRUE
  )

  raw_ci_cols <- grep("CI", names(raw_99), value = TRUE)
  display_ci_cols <- grep("CI", names(display_99), value = TRUE)
  expect_setequal(raw_ci_cols, display_ci_cols)
})

# ---- categorical Wald F: tryCatch around solve(vc_sub, beta_sub) ----

test_that("compute_wald_test degrades to NA on a singular submatrix", {
  skip_on_cran()
  fit <- stats::lm(Sepal.Length ~ Species, data = iris)
  vc <- stats::vcov(fit)
  vc[,] <- 0
  result <- spicy:::compute_wald_test(
    fit,
    coef_idx_set = 2:3,
    vc = vc,
    vcov_type = "classical"
  )
  expect_true(is.na(result$statistic))
  expect_true(is.na(result$p.value))
  expect_equal(result$test_type, "F")
})

# ---- bracket separator for European decimal mark ----

test_that("ci_bracket_separator returns ', ' for '.' and '; ' for ','", {
  skip_on_cran()
  expect_equal(spicy:::ci_bracket_separator("."), ", ")
  expect_equal(spicy:::ci_bracket_separator(","), "; ")
})

test_that("effect-size CI bracket separator switches with decimal_mark", {
  skip_on_cran()
  out_dot <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    decimal_mark = ".",
    output = "default"
  )
  out_comma <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    decimal_mark = ",",
    output = "default"
  )

  display_dot <- spicy:::build_wide_display_df_continuous_lm(
    out_dot,
    digits = 2L,
    fit_digits = 2L,
    effect_size_digits = 2L,
    decimal_mark = ".",
    ci_level = 0.95,
    show_statistic = FALSE,
    show_p_value = TRUE,
    show_n = TRUE,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    r2_type = "r2",
    ci = TRUE
  )
  display_comma <- spicy:::build_wide_display_df_continuous_lm(
    out_comma,
    digits = 2L,
    fit_digits = 2L,
    effect_size_digits = 2L,
    decimal_mark = ",",
    ci_level = 0.95,
    show_statistic = FALSE,
    show_p_value = TRUE,
    show_n = TRUE,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    r2_type = "r2",
    ci = TRUE
  )

  expect_match(display_dot$g[1], "^[0-9.]+ \\[[0-9.]+, [0-9.]+\\]$")
  expect_match(display_comma$g[1], "^[0-9,]+ \\[[0-9,]+; [0-9,]+\\]$")
  expect_false(grepl(";", display_dot$g[1], fixed = TRUE))
  expect_false(grepl(", ", display_comma$g[1], fixed = TRUE))
})

# ---- cluster-robust SE ----

test_that("cluster-robust vcov requires cluster + clubSandwich", {
  skip_on_cran()
  expect_error(
    table_continuous_lm(
      sleep,
      select = extra,
      by = group,
      vcov = "CR2"
    ),
    "requires `cluster`"
  )
  expect_error(
    table_continuous_lm(
      sleep,
      select = extra,
      by = group,
      vcov = "HC3",
      cluster = ID
    ),
    "cluster.*only used.*CR"
  )
})

test_that("cluster argument resolves columns and vectors consistently", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")

  # Column form via NSE.
  out_nse <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    cluster = ID,
    vcov = "CR2",
    output = "long"
  )
  # Character form.
  out_chr <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    cluster = "ID",
    vcov = "CR2",
    output = "long"
  )
  # Vector form.
  out_vec <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    cluster = sleep$ID,
    vcov = "CR2",
    output = "long"
  )

  expect_equal(out_nse$statistic, out_chr$statistic)
  expect_equal(out_nse$statistic, out_vec$statistic)
  expect_equal(out_nse$p.value, out_chr$p.value)
  # The F carries both degrees of freedom, the contrast's t its own.
  expect_false(anyNA(out_nse$df))
  expect_identical(is.na(out_nse$df.residual), out_nse$test_type == "t")
  expect_equal(out_nse$df, out_chr$df)
  expect_equal(out_nse$df, out_vec$df)
  expect_equal(out_nse$df.residual, out_chr$df.residual)
  expect_equal(out_nse$df.residual, out_vec$df.residual)
})

test_that("CR2 matches clubSandwich::coef_test() for binary contrast", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")

  out <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    cluster = ID,
    vcov = "CR2",
    output = "long"
  )
  contrast_row <- out[!is.na(out$estimate), ]

  fit <- stats::lm(extra ~ group, data = sleep)
  ct <- clubSandwich::coef_test(
    fit,
    vcov = "CR2",
    cluster = sleep$ID,
    test = "Satterthwaite"
  )

  expect_equal(contrast_row$estimate, unname(coef(fit)[2]), tolerance = 1e-8)
  expect_equal(contrast_row$estimate_se[1], ct$SE[2], tolerance = 1e-8)
  expect_equal(contrast_row$statistic[1], ct$tstat[2], tolerance = 1e-8)
  # The t carries its Satterthwaite df in `df`, and no `df.residual`.
  expect_equal(contrast_row$df[1], ct$df_Satt[2], tolerance = 1e-6)
  expect_true(is.na(contrast_row$df.residual[1]))
  expect_equal(contrast_row$p.value[1], ct$p_Satt[2], tolerance = 1e-8)
})

test_that("CR2 matches clubSandwich::Wald_test() for k>2 categorical", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")

  # Use a synthetic clustering structure independent of the predictor
  # so the cluster-robust variance estimator is well-defined.
  set.seed(20260418)
  df <- iris
  df$cluster_id <- rep(seq_len(15), each = 10)

  out <- table_continuous_lm(
    df,
    select = Sepal.Length,
    by = Species,
    cluster = cluster_id,
    vcov = "CR2",
    statistic = TRUE,
    output = "long"
  )
  test_row <- out[1L, ]

  fit <- stats::lm(Sepal.Length ~ Species, data = df)
  wt <- clubSandwich::Wald_test(
    fit,
    constraints = clubSandwich::constrain_zero(2:3),
    vcov = "CR2",
    cluster = df$cluster_id,
    test = "HTZ"
  )

  expect_equal(test_row$statistic, wt$Fstat[1], tolerance = 1e-6)
  expect_equal(test_row$df, as.integer(wt$df_num[1]))
  expect_equal(test_row$df.residual, wt$df_denom[1], tolerance = 1e-6)
  expect_equal(test_row$p.value, wt$p_val[1], tolerance = 1e-8)
})

test_that("effect sizes are invariant to vcov = 'CR2'", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  fit_classical <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    vcov = "classical",
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    output = "long"
  )
  fit_cr2 <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    vcov = "CR2",
    cluster = ID,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    output = "long"
  )
  # ES point estimate identical (depends only on OLS fit).
  expect_equal(
    fit_classical$es_value[!is.na(fit_classical$es_value)],
    fit_cr2$es_value[!is.na(fit_cr2$es_value)]
  )
  # ES CI also identical (does not depend on vcov).
  expect_equal(
    fit_classical$es_ci_lower[!is.na(fit_classical$es_ci_lower)],
    fit_cr2$es_ci_lower[!is.na(fit_cr2$es_ci_lower)]
  )
})

test_that("glance() preserves a fractional df without integer truncation", {
  skip_on_cran()
  # Regression: glance() previously coerced df2 -> integer, which
  # truncated both genuinely-fractional Satterthwaite df (e.g. 45.32)
  # and FP-noisy near-integer values (47.999999... -> 47). The
  # broom convention for Satterthwaite-corrected models keeps df as
  # numeric, so spicy now mirrors that. With a two-level `by`, glance()
  # reports the t of the contrast, which carries that df in `df`.
  skip_if_not_installed("clubSandwich")
  set.seed(1)
  n <- 200
  d <- data.frame(
    outcome = rnorm(n),
    predictor = factor(rep(c("A", "B"), n / 2)),
    cluster_id = rep(1:50, 4)
  )
  res <- table_continuous_lm(
    d,
    outcome,
    by = predictor,
    vcov = "CR2",
    cluster = cluster_id
  )
  # The compute frame of the printed object, under its internal name: the
  # second row carries the contrast.
  raw_df2 <- res$df2[2]
  expect_false(is.na(raw_df2))
  g <- broom::glance(res)
  expect_identical(g$test_type, "t")
  expect_type(g$df, "double")
  expect_equal(g$df, raw_df2)
  expect_true(is.na(g$df.residual))
  # Also verify a synthetic genuinely-fractional value is preserved.
  res2 <- res
  res2$df2 <- 45.32
  g2 <- broom::glance(res2)
  expect_equal(g2$df, 45.32)
})

test_that("CR2 df.residual differs from the classical one (cluster-aware df)", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  long_classical <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    output = "long"
  )
  long_cr2 <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    cluster = ID,
    vcov = "CR2",
    output = "long"
  )
  classical_df2 <- long_classical$df.residual[
    !is.na(long_classical$df.residual)
  ]
  cr2_df2 <- long_cr2$df.residual[!is.na(long_cr2$df.residual)]
  # Not vacuous: both frames carry a residual df.
  expect_gt(length(classical_df2), 0L)
  expect_identical(length(cr2_df2), length(classical_df2))
  # CR2 SW-df is generally smaller than the classical n - p df, since
  # it reflects cluster-level rather than observation-level
  # information.
  expect_true(all(cr2_df2 < classical_df2))
})

test_that("get_test_header_lm formats fractional df with one decimal", {
  skip_on_cran()
  # The printed object: the helper reads its internal `df1` / `df2`.
  tbl <- table_continuous_lm(
    sleep,
    select = extra,
    by = group
  )
  tbl$df2 <- 45.32
  tbl$df1 <- 1L
  hdr <- spicy:::get_test_header_lm(tbl, show_statistic = TRUE, exact = TRUE)
  expect_equal(hdr, "t(45.3)")

  tbl$df2 <- 45.0
  hdr_int <- spicy:::get_test_header_lm(
    tbl,
    show_statistic = TRUE,
    exact = TRUE
  )
  expect_equal(hdr_int, "t(45)")
})

test_that("cluster validation: must have nrow(data) length, no all-NA, etc.", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  expect_error(
    table_continuous_lm(
      sleep,
      select = extra,
      by = group,
      cluster = c(1, 2, 3),
      vcov = "CR2"
    ),
    "Cluster `cluster` must have length"
  )
  # Single distinct cluster value -> error.
  expect_error(
    table_continuous_lm(
      sleep,
      select = extra,
      by = group,
      cluster = rep(1, nrow(sleep)),
      vcov = "CR2"
    ),
    "at least two distinct"
  )
})

# ---- end cluster-robust ----

# ---- bootstrap and jackknife SE ----

test_that("bootstrap produces a finite vcov on a binary predictor", {
  skip_on_cran()
  set.seed(20260418)
  out <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    vcov = "bootstrap",
    boot_n = 200,
    output = "long"
  )
  contrast_row <- out[!is.na(out$estimate), ]
  expect_true(is.finite(contrast_row$estimate_se[1]))
  expect_true(is.finite(contrast_row$statistic[1]))
  expect_true(is.finite(contrast_row$p.value[1]))
  expect_equal(contrast_row$test_type[1], "z")
  # A z: `df = Inf`, as in table_regression(), and no `df.residual`.
  expect_equal(contrast_row$df[1], Inf)
  expect_true(is.na(contrast_row$df.residual[1]))
})

test_that("cluster bootstrap differs from obs bootstrap on paired data", {
  skip_on_cran()
  set.seed(20260418)
  obs_boot <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    vcov = "bootstrap",
    boot_n = 200,
    output = "long"
  )
  set.seed(20260418)
  cl_boot <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    cluster = ID,
    vcov = "bootstrap",
    boot_n = 200,
    output = "long"
  )
  obs_se <- obs_boot$estimate_se[!is.na(obs_boot$estimate_se)]
  cl_se <- cl_boot$estimate_se[!is.na(cl_boot$estimate_se)]
  # Cluster bootstrap accounts for within-subject correlation; on
  # the paired sleep data this typically tightens the contrast SE.
  expect_lt(cl_se, obs_se)
})

test_that("jackknife matches the closed-form formula on a binary predictor", {
  skip_on_cran()
  out <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    vcov = "jackknife",
    output = "long"
  )
  contrast_row <- out[!is.na(out$estimate), ]

  # Closed-form jackknife: ((n - 1) / n) * sum((beta_i - beta_bar)^2)
  fit <- stats::lm(extra ~ group, data = sleep)
  beta_jack <- vapply(
    seq_len(nrow(sleep)),
    function(i) {
      stats::coef(stats::lm(extra ~ group, data = sleep[-i, ]))[2]
    },
    numeric(1)
  )
  beta_bar <- mean(beta_jack)
  n <- length(beta_jack)
  jack_var <- ((n - 1) / n) * sum((beta_jack - beta_bar)^2)
  expect_equal(contrast_row$estimate_se[1], sqrt(jack_var), tolerance = 1e-8)
})

test_that("cluster jackknife is leave-one-cluster-out on the paired data", {
  skip_on_cran()
  out <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    cluster = ID,
    vcov = "jackknife",
    output = "long"
  )
  contrast_row <- out[!is.na(out$estimate), ]

  unique_ids <- unique(sleep$ID)
  beta_jack <- vapply(
    unique_ids,
    function(g) {
      keep <- sleep$ID != g
      stats::coef(stats::lm(extra ~ group, data = sleep[keep, ]))[2]
    },
    numeric(1)
  )
  beta_bar <- mean(beta_jack)
  G <- length(beta_jack)
  jack_var <- ((G - 1) / G) * sum((beta_jack - beta_bar)^2)
  expect_equal(contrast_row$estimate_se[1], sqrt(jack_var), tolerance = 1e-8)
})

test_that("bootstrap on 3-level categorical produces chi2 header", {
  skip_on_cran()
  set.seed(20260418)
  out <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species,
    vcov = "bootstrap",
    boot_n = 200,
    statistic = TRUE,
    output = "long"
  )
  test_row <- out[1L, ]
  expect_equal(test_row$test_type, "chi2")
  # A chi-squared carries its one df.
  expect_identical(test_row$df, 2)
  expect_true(is.na(test_row$df.residual))

  # The header helper reads the printed object (internal names).
  set.seed(20260418)
  tbl <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species,
    vcov = "bootstrap",
    boot_n = 200,
    statistic = TRUE
  )
  hdr <- spicy:::get_test_header_lm(tbl, show_statistic = TRUE, exact = TRUE)
  expect_match(hdr, "^χ²\\(2\\)$")
})

test_that("bootstrap and jackknife leave the effect sizes unchanged", {
  skip_on_cran()
  set.seed(20260418)
  out_class <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    output = "long"
  )
  set.seed(20260418)
  out_boot <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    vcov = "bootstrap",
    boot_n = 200,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    output = "long"
  )
  out_jack <- table_continuous_lm(
    sleep,
    select = extra,
    by = group,
    vcov = "jackknife",
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    output = "long"
  )
  expect_equal(out_class$es_value, out_boot$es_value)
  expect_equal(out_class$es_value, out_jack$es_value)
  expect_equal(out_class$es_ci_lower, out_boot$es_ci_lower)
  expect_equal(out_class$es_ci_lower, out_jack$es_ci_lower)
})

test_that("multi-way clustering errors with a clear message", {
  skip_on_cran()
  expect_error(
    table_continuous_lm(
      iris,
      select = Sepal.Length,
      by = Species,
      cluster = list(rep(1:3, 50), rep(1:5, 30)),
      vcov = "CR2"
    ),
    "Multi-way clustering"
  )
  expect_error(
    table_continuous_lm(
      iris,
      select = Sepal.Length,
      by = Species,
      cluster = data.frame(c1 = rep(1:3, 50), c2 = rep(1:5, 30)),
      vcov = "CR2"
    ),
    "Multi-way clustering"
  )
})

test_that("boot_n validates as a positive whole number", {
  skip_on_cran()
  # One validator for the three tables that bootstrap: no floor of 50,
  # and a fraction refused rather than truncated.
  expect_error(
    table_continuous_lm(
      sleep,
      select = extra,
      by = group,
      vcov = "bootstrap",
      boot_n = 10.5
    ),
    class = "spicy_invalid_input"
  )
  # A bootstrap variance needs 10 replicates: below, the request is
  # refused before any refit.
  expect_error(
    table_continuous_lm(
      sleep,
      select = extra,
      by = group,
      vcov = "bootstrap",
      boot_n = 9
    ),
    "at least 10 replicates"
  )
  expect_error(
    table_continuous_lm(
      sleep,
      select = extra,
      by = group,
      vcov = "bootstrap",
      boot_n = NA
    ),
    "boot_n"
  )
  expect_error(
    table_continuous_lm(
      sleep,
      select = extra,
      by = group,
      vcov = "bootstrap",
      boot_n = c(100, 200)
    ),
    "boot_n"
  )
})

# ---- end bootstrap and jackknife ----

# ---- additional coverage: SE helpers and edge cases ----

test_that("compute_resample_vcov_bootstrap reproducibility and weighted refit", {
  skip_on_cran()
  set.seed(20260418)
  fit <- stats::lm(extra ~ group, data = sleep)
  set.seed(20260418)
  vc1 <- spicy:::compute_resample_vcov_bootstrap(fit, boot_n = 100)
  set.seed(20260418)
  vc2 <- spicy:::compute_resample_vcov_bootstrap(fit, boot_n = 100)
  expect_equal(vc1, vc2)
  expect_true(is.matrix(vc1))
  expect_equal(dim(vc1), c(2L, 2L))

  # Weighted bootstrap path
  w <- stats::runif(nrow(sleep), 0.5, 1.5)
  fit_w <- stats::lm(extra ~ group, data = sleep, weights = w)
  set.seed(20260418)
  vc_w <- spicy:::compute_resample_vcov_bootstrap(
    fit_w,
    boot_n = 100,
    weights = w
  )
  expect_true(is.matrix(vc_w))
  expect_equal(dim(vc_w), c(2L, 2L))
})

test_that("compute_resample_vcov_jackknife reproduces the leave-one-out variance", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  vc <- spicy:::compute_resample_vcov_jackknife(fit)
  expect_true(is.matrix(vc))
  expect_equal(dim(vc), c(2L, 2L))
  # Closed-form jackknife for the slope
  jacks <- vapply(
    seq_len(nrow(sleep)),
    function(i) {
      stats::coef(stats::lm(extra ~ group, data = sleep[-i, ]))[2]
    },
    numeric(1)
  )
  jack_var <- ((length(jacks) - 1) / length(jacks)) *
    sum((jacks - mean(jacks))^2)
  expect_equal(vc[2, 2], jack_var, tolerance = 1e-8)
})

test_that("compute_model_vcov dispatches by type and validates unknowns", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  expect_equal(
    spicy:::compute_model_vcov(fit, "classical"),
    stats::vcov(fit)
  )
  vc_boot <- spicy:::compute_model_vcov(fit, "bootstrap", boot_n = 100)
  expect_true(is.matrix(vc_boot))
  vc_jack <- spicy:::compute_model_vcov(fit, "jackknife")
  expect_true(is.matrix(vc_jack))
  expect_error(
    spicy:::compute_model_vcov(fit, "BOGUS"),
    "Unknown `vcov` type"
  )
  expect_error(
    spicy:::compute_model_vcov(fit, "CR2"),
    "requires `cluster`"
  )
})

test_that("resolve_cluster_argument rejects malformed input with clear errors", {
  skip_on_cran()
  data <- data.frame(y = 1:10, x = 1:10)

  # Multi-way (list / data.frame) rejected.
  expect_error(
    spicy:::resolve_cluster_argument(
      rlang::quo(list(a = 1:10, b = 1:10)),
      data,
      "cluster"
    ),
    "Multi-way clustering"
  )
  # Wrong length.
  expect_error(
    spicy:::resolve_cluster_argument(
      rlang::quo(c(1, 2, 3)),
      data,
      "cluster"
    ),
    "must have length"
  )
  # Non-atomic non-list.
  expect_error(
    spicy:::resolve_cluster_argument(
      rlang::quo(stats::lm(y ~ x, data)),
      data,
      "cluster"
    ),
    "Multi-way clustering|atomic"
  )
})

test_that("get_test_header_lm covers all test_type branches", {
  skip_on_cran()
  # The helper reads the printed objects (internal `df1` / `df2`).
  # numeric predictor with classical vcov -> "t(df)"
  out_num <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = age,
    statistic = TRUE
  )
  expect_match(
    spicy:::get_test_header_lm(out_num, TRUE, TRUE),
    "^t\\("
  )
  # numeric predictor with jackknife -> "z"
  out_num_z <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = age,
    vcov = "jackknife",
    statistic = TRUE
  )
  expect_equal(spicy:::get_test_header_lm(out_num_z, TRUE, TRUE), "z")

  # k>2 categorical with classical -> "F(df1, df2)"
  out_kgt2 <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species,
    statistic = TRUE
  )
  expect_match(
    spicy:::get_test_header_lm(out_kgt2, TRUE, TRUE),
    "^F\\("
  )

  # k>2 categorical with bootstrap -> "χ²(df1)"
  set.seed(20260418)
  out_kgt2_chi2 <- table_continuous_lm(
    iris,
    select = Sepal.Length,
    by = Species,
    vcov = "bootstrap",
    boot_n = 100,
    statistic = TRUE
  )
  expect_match(
    spicy:::get_test_header_lm(out_kgt2_chi2, TRUE, TRUE),
    "^χ²\\("
  )

  # show_statistic = FALSE -> NULL
  expect_null(spicy:::get_test_header_lm(out_kgt2, FALSE, TRUE))
})

test_that("compute_resample_vcov_bootstrap errors on too few valid replicates", {
  skip_on_cran()
  # Fit before mocking so the original fit succeeds; the mock then
  # blocks every refit inside compute_resample_vcov_bootstrap.
  # Pre-1.0: hard error (was a classical fallback under a "bootstrap"
  # footer -- the footer lied about the estimator actually applied).
  fit <- stats::lm(extra ~ group, data = sleep)
  testthat::local_mocked_bindings(
    lm.wfit = function(...) stop("synthetic refit failure"),
    .package = "stats"
  )
  expect_error(
    spicy:::compute_resample_vcov_bootstrap(fit, boot_n = 100),
    class = "spicy_resampling_failed"
  )
})

# ---- end additional coverage ----

# ---- coverage: more SE error paths and helper branches ----

test_that("compute_resample_vcov_bootstrap cluster path produces a finite vcov", {
  skip_on_cran()
  set.seed(20260418)
  fit <- stats::lm(extra ~ group, data = sleep)
  vc <- spicy:::compute_resample_vcov_bootstrap(
    fit,
    cluster = sleep$ID,
    boot_n = 100
  )
  expect_true(is.matrix(vc))
  expect_equal(dim(vc), c(2L, 2L))
  expect_true(all(is.finite(vc)))
})

test_that("compute_resample_vcov_jackknife cluster path matches leave-one-out", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  vc_obs <- spicy:::compute_resample_vcov_jackknife(fit)
  vc_cl <- spicy:::compute_resample_vcov_jackknife(fit, cluster = sleep$ID)
  expect_true(is.matrix(vc_obs))
  expect_true(is.matrix(vc_cl))
  expect_false(isTRUE(all.equal(vc_obs, vc_cl)))
})

test_that("compute_resample_vcov_jackknife errors when too few replicates", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  testthat::local_mocked_bindings(
    lm.wfit = function(...) stop("synthetic refit failure"),
    .package = "stats"
  )
  expect_error(
    spicy:::compute_resample_vcov_jackknife(fit),
    class = "spicy_resampling_failed"
  )
})

test_that("compute_model_vcov errors for CR* without cluster and clubSandwich", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  expect_error(
    spicy:::compute_model_vcov(fit, type = "CR2"),
    "requires `cluster`"
  )
})

test_that("compute_model_vcov refuses when clubSandwich errors", {
  skip_on_cran()
  # Was a spicy_fallback warning plus the classical matrix, which the
  # caller then labeled cluster-robust (register n. 229).
  fit <- stats::lm(extra ~ group, data = sleep)
  testthat::local_mocked_bindings(
    vcovCR = function(...) stop("synthetic CR failure"),
    .package = "clubSandwich"
  )
  msg <- tryCatch(
    spicy:::compute_model_vcov(fit, type = "CR2", cluster = sleep$ID),
    error = function(e) conditionMessage(e)
  )
  expect_true(is.character(msg))
  expect_match(msg, "CR2")
  expect_match(msg, "synthetic CR failure")
  expect_match(msg, "clubSandwich::vcovCR()", fixed = TRUE)
})

test_that("compute_coef_inference falls back when clubSandwich coef_test errors", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  vc <- clubSandwich::vcovCR(fit, type = "CR2", cluster = sleep$ID)
  testthat::local_mocked_bindings(
    coef_test = function(...) stop("synthetic coef_test failure"),
    .package = "clubSandwich"
  )
  out <- spicy:::compute_coef_inference(
    fit,
    coef_idx = 2L,
    vc = vc,
    vcov_type = "CR2",
    cluster = sleep$ID
  )
  # Falls back to df.residual + supplied vcov; test_type stays "t".
  expect_equal(out$test_type, "t")
  expect_true(is.finite(out$estimate))
  expect_true(is.finite(out$se))
})

test_that("compute_wald_test falls back when clubSandwich Wald_test errors", {
  skip_on_cran()
  fit <- stats::lm(Sepal.Length ~ Species, data = iris)
  vc <- clubSandwich::vcovCR(fit, type = "CR2", cluster = iris$Species)
  testthat::local_mocked_bindings(
    Wald_test = function(...) stop("synthetic Wald_test failure"),
    .package = "clubSandwich"
  )
  out <- spicy:::compute_wald_test(
    fit,
    coef_idx_set = 2:3,
    vc = vc,
    vcov_type = "CR2",
    cluster = iris$Species
  )
  expect_equal(out$test_type, "F")
  expect_true(is.finite(out$statistic))
})

test_that("compute_wald_test handles q == 0", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  out <- spicy:::compute_wald_test(
    fit,
    coef_idx_set = integer(0),
    vc = stats::vcov(fit),
    vcov_type = "classical"
  )
  expect_true(is.na(out$statistic))
  expect_true(is.na(out$df1))
})

test_that("resolve_cluster_argument NULL roundtrip", {
  skip_on_cran()
  data <- data.frame(y = 1:5, x = 1:5)
  expect_null(
    spicy:::resolve_cluster_argument(rlang::quo(NULL), data, "cluster")
  )
})

test_that("decimal_align_strings handles empty input and single value", {
  skip_on_cran()
  expect_equal(spicy:::decimal_align_strings(character(0)), character(0))
  out <- spicy:::decimal_align_strings("3.14", decimal_mark = ".")
  expect_equal(out, "3.14")
  # All blank
  out_blank <- spicy:::decimal_align_strings(c("", NA, " "))
  expect_equal(length(out_blank), 3L)
})

test_that("table_continuous_lm errors clearly on bad cluster + vcov combinations", {
  skip_on_cran()
  expect_error(
    table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      cluster = sex,
      vcov = "HC3"
    ),
    "cluster.*only used"
  )
  skip_if_not_installed("clubSandwich")
  expect_error(
    table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      cluster = rep(1, nrow(sochealth)),
      vcov = "CR2"
    ),
    "at least two distinct"
  )
})

# ---- end coverage extras ----

# ---- coverage: noncentral inversion edge cases and small helpers ----

test_that("find_ncp_t_lm expands the bracket on extreme statistics", {
  skip_on_cran()
  # Initial bracket [-50, 50] doesn't contain the root for very large
  # |t|; the helper widens up to 6 times. With t = 200 the root is
  # near 200, so bracket expansion is required.
  ncp <- spicy:::find_ncp_t_lm(t_obs = 200, df = 10000, p = 0.5)
  expect_true(is.finite(ncp))
  # pt is monotonically decreasing in ncp at fixed t_obs, so this
  # inversion converges; verify the relation.
  expect_equal(stats::pt(200, df = 10000, ncp = ncp), 0.5, tolerance = 1e-3)
})

test_that("find_ncp_f_lm returns 0 when ncp = 0 already attains the target tail", {
  skip_on_cran()
  # F = 0 -> pf(0, df1, df2, 0) = 0 < p, so the helper returns 0.
  expect_equal(spicy:::find_ncp_f_lm(0, df1 = 2, df2 = 30, p = 0.025), 0)
})

test_that("find_ncp_f_lm widens the bracket on huge F statistics", {
  skip_on_cran()
  ncp <- spicy:::find_ncp_f_lm(f_obs = 5000, df1 = 1, df2 = 100, p = 0.5)
  expect_true(is.finite(ncp))
  expect_gte(ncp, 0)
})

test_that("format_p_value covers blanks, NAs, and edge digits", {
  skip_on_cran()
  expect_equal(spicy:::format_p_value(NA_real_), "")
  # digits = 1L is admissible
  expect_match(spicy:::format_p_value(0.05, ".", 1L), "^[<.0-9]+$")
})

test_that("get_test_header_lm: show_statistic = FALSE returns NULL early", {
  skip_on_cran()
  block <- data.frame(
    test_type = "t",
    df1 = 1L,
    df2 = 30,
    predictor_type = "continuous",
    level = NA_character_,
    estimate = 1
  )
  expect_null(spicy:::get_test_header_lm(block, show_statistic = FALSE))
})

test_that("compute_es_ci_lm fast-paths to NA on effect_size = 'none'", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  out <- spicy:::compute_es_ci_lm(fit, "none", 0.95)
  expect_equal(out, c(NA_real_, NA_real_))
})

test_that("compute_lm_omega2 returns NA when sums of squares are degenerate", {
  skip_on_cran()
  # Constant outcome -> SS_total = 0 -> omega2 not defined.
  df <- data.frame(y = rep(5, 10), x = factor(rep(c("A", "B"), each = 5)))
  fit <- stats::lm(y ~ x, data = df)
  expect_equal(
    spicy:::compute_lm_omega2(fit, df_effect = 1L, df_resid = 8L),
    NA_real_
  )
  # Negative df_effect rejected.
  expect_equal(
    spicy:::compute_lm_omega2(fit, df_effect = 0L, df_resid = 8L),
    NA_real_
  )
  # Negative df_resid rejected.
  expect_equal(
    spicy:::compute_lm_omega2(fit, df_effect = 1L, df_resid = 0L),
    NA_real_
  )
})

# ---- end coverage edge cases ----

# ---- internal CI helpers ----

test_that("find_ncp_t_lm inverts pt() correctly", {
  skip_on_cran()
  ncp <- spicy:::find_ncp_t_lm(t_obs = 2.5, df = 30, p = 0.5)
  expect_equal(stats::pt(2.5, df = 30, ncp = ncp), 0.5, tolerance = 1e-6)

  ncp_lo <- spicy:::find_ncp_t_lm(t_obs = 2.5, df = 30, p = 0.975)
  expect_equal(
    stats::pt(2.5, df = 30, ncp = ncp_lo),
    0.975,
    tolerance = 1e-6
  )

  ncp_hi <- spicy:::find_ncp_t_lm(t_obs = 2.5, df = 30, p = 0.025)
  expect_equal(
    stats::pt(2.5, df = 30, ncp = ncp_hi),
    0.025,
    tolerance = 1e-6
  )
  expect_lt(ncp_lo, ncp_hi)
})

test_that("find_ncp_t_lm returns NA for invalid inputs", {
  skip_on_cran()
  expect_true(is.na(spicy:::find_ncp_t_lm(NA_real_, 10, 0.5)))
  expect_true(is.na(spicy:::find_ncp_t_lm(2, NA_real_, 0.5)))
  expect_true(is.na(spicy:::find_ncp_t_lm(2, 0, 0.5)))
  expect_true(is.na(spicy:::find_ncp_t_lm(2, 10, 0)))
  expect_true(is.na(spicy:::find_ncp_t_lm(2, 10, 1)))
})

test_that("find_ncp_f_lm inverts pf() correctly and respects ncp >= 0", {
  skip_on_cran()
  ncp <- spicy:::find_ncp_f_lm(f_obs = 5, df1 = 2, df2 = 30, p = 0.5)
  expect_gte(ncp, 0)
  expect_equal(
    stats::pf(5, df1 = 2, df2 = 30, ncp = ncp),
    0.5,
    tolerance = 1e-6
  )

  ncp_hi <- spicy:::find_ncp_f_lm(f_obs = 5, df1 = 2, df2 = 30, p = 0.025)
  expect_gte(ncp_hi, 0)
  expect_equal(
    stats::pf(5, df1 = 2, df2 = 30, ncp = ncp_hi),
    0.025,
    tolerance = 1e-6
  )

  expect_equal(
    spicy:::find_ncp_f_lm(f_obs = 0.001, df1 = 2, df2 = 30, p = 0.975),
    0
  )
})

test_that("find_ncp_f_lm returns NA for invalid inputs", {
  skip_on_cran()
  expect_true(is.na(spicy:::find_ncp_f_lm(NA_real_, 2, 30, 0.5)))
  expect_true(is.na(spicy:::find_ncp_f_lm(-1, 2, 30, 0.5)))
  expect_true(is.na(spicy:::find_ncp_f_lm(5, 0, 30, 0.5)))
  expect_true(is.na(spicy:::find_ncp_f_lm(5, 2, 0, 0.5)))
  expect_true(is.na(spicy:::find_ncp_f_lm(5, 2, 30, 0)))
})

test_that("compute_es_ci_lm dispatches and the strict fallback rejects unknown effect_size", {
  skip_on_cran()
  fit <- stats::lm(Sepal.Length ~ Species, data = iris)

  expect_equal(
    spicy:::compute_es_ci_lm(fit, "none", 0.95),
    c(NA_real_, NA_real_)
  )
  expect_equal(
    length(spicy:::compute_es_ci_lm(fit, "f2", 0.95)),
    2L
  )
  expect_equal(
    length(spicy:::compute_es_ci_lm(fit, "omega2", 0.95)),
    2L
  )
  expect_error(
    spicy:::compute_es_ci_lm(fit, "bogus", 0.95),
    "Unknown `effect_size`"
  )
})

test_that("pick_es_value_lm fails fast on unknown effect_size", {
  skip_on_cran()
  ms <- list(f2 = 1, d = 0.5, g = 0.45, omega2 = 0.2)
  expect_error(
    spicy:::pick_es_value_lm(ms, "bogus"),
    "Unknown `effect_size`"
  )
  expect_equal(spicy:::pick_es_value_lm(ms, "none"), NA_real_)
  expect_equal(spicy:::pick_es_value_lm(ms, "f2"), 1)
  expect_equal(spicy:::pick_es_value_lm(ms, "hedges_g"), 0.45)
})

test_that("compute_model_vcov refuses when sandwich errors", {
  skip_on_cran()
  # The branch is reached only when sandwich::vcovHC() itself errors. It
  # used to warn and return the classical matrix, which the caller then
  # labeled robust (register n. 229); it now refuses and says why.
  testthat::local_mocked_bindings(
    vcovHC = function(x, type, ...) stop("synthetic test failure"),
    .package = "sandwich"
  )

  fit <- stats::lm(mpg ~ wt, data = mtcars)
  msg <- tryCatch(
    spicy:::compute_model_vcov(fit, "HC4m"),
    error = function(e) conditionMessage(e)
  )

  expect_true(is.character(msg))
  expect_match(msg, "`vcov = \"HC4m\"`", fixed = TRUE)
  expect_match(msg, "synthetic test failure")
  expect_match(msg, "sandwich::vcovHC()", fixed = TRUE)
  expect_false(grepl("Falling back", msg, fixed = TRUE))
})

test_that("compute_model_vcov matches sandwich::vcovHC numerically", {
  skip_on_cran()
  fit <- stats::lm(mpg ~ wt + cyl, data = mtcars)
  for (type in c("HC0", "HC1", "HC2", "HC3", "HC4", "HC4m", "HC5")) {
    expect_equal(
      spicy:::compute_model_vcov(fit, type),
      sandwich::vcovHC(fit, type = type),
      info = paste0("vcov type = ", type)
    )
  }
})

# ---- end internal CI helpers ----

# ---- end effect sizes ----

test_that("table_continuous_lm clipboard output can be exercised with a mocked writer", {
  skip_on_cran()
  skip_if_not_installed("clipr")

  captured <- NULL

  local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(text, ...) {
      captured <<- text
      invisible(text)
    },
    .package = "clipr"
  )

  expect_message(
    out <- table_continuous_lm(
      sochealth,
      select = c(wellbeing_score, bmi),
      by = sex,
      statistic = TRUE,
      output = "clipboard",
      clipboard_delim = ";"
    ),
    "copied to clipboard"
  )

  expect_s3_class(out, "data.frame")
  expect_true(is.character(captured))
  # The spanners on the first row, the labels of one line on the second.
  expect_match(captured, ";M;M;;95% CI;95% CI;;;;", fixed = TRUE)
  expect_match(
    captured,
    "Variable;Female;Male;\u0394;LL;UL;t;p;R²;n"
  )
  expect_match(
    captured,
    nb("\u0394 = Male \u2212 Female."),
    fixed = TRUE
  )
  expect_match(captured, "95% CI;95% CI")
  expect_match(captured, "LL;UL")
  expect_match(captured, "<\\.001|<,001")
})

# ---- coverage: resolve_cluster_argument error paths ----

test_that("resolve_cluster_argument rejects unevaluable expressions", {
  skip_on_cran()
  data <- data.frame(y = 1:5, x = 1:5)
  q <- rlang::quo(this_object_does_not_exist_anywhere)
  expect_error(
    spicy:::resolve_cluster_argument(q, data, "cluster"),
    "must be NULL"
  )
})

test_that("resolve_cluster_argument rejects multi-way list / data.frame", {
  skip_on_cran()
  data <- data.frame(y = 1:5, x = 1:5, g1 = 1:5, g2 = letters[1:5])
  q <- rlang::quo(list(g1, g2))
  expect_error(
    spicy:::resolve_cluster_argument(q, data, "cluster"),
    "Multi-way clustering"
  )
  q2 <- rlang::quo(data.frame(g1 = 1:5, g2 = 1:5))
  expect_error(
    spicy:::resolve_cluster_argument(q2, data, "cluster"),
    "Multi-way clustering"
  )
})

test_that("resolve_cluster_argument rejects non-atomic resolved value", {
  skip_on_cran()
  data <- data.frame(y = 1:5, x = 1:5)
  # An S4 / non-atomic non-list value is unusual, but a function or
  # environment is non-atomic and not a list.
  q <- rlang::quo(stats::median)
  expect_error(
    spicy:::resolve_cluster_argument(q, data, "cluster"),
    "must be NULL|atomic"
  )
})

# ---- coverage: compute_model_vcov dispatch ----

test_that("compute_model_vcov errors clearly on unknown vcov type", {
  skip_on_cran()
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  expect_error(
    spicy:::compute_model_vcov(fit, type = "BOGUS"),
    "Unknown `vcov` type"
  )
})

test_that("compute_model_vcov simulates clubSandwich missing for CR types", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) {
      if (identical(package, "clubSandwich")) FALSE else TRUE
    },
    .package = "base"
  )
  expect_error(
    spicy:::compute_model_vcov(
      fit,
      type = "CR2",
      cluster = sleep$ID
    ),
    "clubSandwich"
  )
})

# ---- coverage: bootstrap warnings ----

test_that("compute_resample_vcov_bootstrap errors when fewer than 10 valid replicates", {
  skip_on_cran()
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  # Force every refit to fail by mocking lm.wfit so 0 replicates succeed.
  testthat::local_mocked_bindings(
    lm.wfit = function(...) stop("synthetic lm failure"),
    .package = "stats"
  )
  err <- tryCatch(
    spicy:::compute_resample_vcov_bootstrap(fit, boot_n = 20L),
    spicy_resampling_failed = function(e) e
  )
  expect_s3_class(err, "spicy_resampling_failed")
  expect_match(conditionMessage(err), "only 0 of 20 replicates")
})

test_that("compute_resample_vcov_bootstrap warns when over half of replicates fail", {
  skip_on_cran()
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  real_lm_wfit <- stats::lm.wfit
  call_count <- 0L
  # Make ~75% of bootstrap refits fail (still leave > 10 valid so we
  # exercise the n_valid < boot_n/2 warning branch, not the < 10 branch).
  testthat::local_mocked_bindings(
    lm.wfit = function(...) {
      call_count <<- call_count + 1L
      if (call_count %% 4L == 0L) {
        return(real_lm_wfit(...))
      }
      stop("synthetic lm failure")
    },
    .package = "stats"
  )
  withr::with_seed(123, {
    msg <- tryCatch(
      spicy:::compute_resample_vcov_bootstrap(fit, boot_n = 60L),
      warning = function(w) conditionMessage(w)
    )
  })
  expect_match(msg, "replicates failed")
  expect_match(msg, "60")
})

# ---- coverage: get_test_header_lm edge cases ----

test_that("get_test_header_lm returns NULL when test_type column is all NA", {
  skip_on_cran()
  block <- data.frame(
    test_type = NA_character_,
    df1 = NA_integer_,
    df2 = NA_real_,
    predictor_type = "continuous",
    level = NA_character_,
    estimate = NA_real_
  )
  expect_null(spicy:::get_test_header_lm(block))
})

test_that("get_test_header_lm returns plain z / chi^2 / t / F when df not available", {
  skip_on_cran()
  # z asymptotic
  block_z <- data.frame(
    test_type = "z",
    df1 = 1L,
    df2 = NA_real_,
    predictor_type = "continuous",
    level = NA_character_,
    estimate = 1
  )
  expect_equal(spicy:::get_test_header_lm(block_z), "z")

  # chi^2 with no df1
  block_c <- data.frame(
    test_type = "chi2",
    df1 = NA_integer_,
    df2 = NA_real_,
    predictor_type = "categorical",
    level = c("a", "b"),
    estimate = c(NA, 1)
  )
  expect_equal(spicy:::get_test_header_lm(block_c), "χ²")

  # chi^2 with exact = FALSE -> bare "χ²"
  block_c2 <- data.frame(
    test_type = "chi2",
    df1 = 2L,
    df2 = NA_real_,
    predictor_type = "categorical",
    level = c("a", "b"),
    estimate = c(NA, 1)
  )
  expect_equal(
    spicy:::get_test_header_lm(block_c2, exact = FALSE),
    "χ²"
  )

  # t with no df2
  block_t <- data.frame(
    test_type = "t",
    df1 = 1L,
    df2 = NA_real_,
    predictor_type = "continuous",
    level = NA_character_,
    estimate = 1
  )
  expect_equal(spicy:::get_test_header_lm(block_t), "t")

  # F with no df1/df2
  block_f <- data.frame(
    test_type = "F",
    df1 = NA_integer_,
    df2 = NA_real_,
    predictor_type = "categorical",
    level = c("a", "b"),
    estimate = c(NA, 1)
  )
  expect_equal(spicy:::get_test_header_lm(block_f), "F")
})

test_that("get_test_header_lm returns the raw test_type for unknown labels", {
  skip_on_cran()
  block <- data.frame(
    test_type = "weirdo",
    df1 = NA_integer_,
    df2 = NA_real_,
    predictor_type = "continuous",
    level = NA_character_,
    estimate = 1
  )
  out <- spicy:::get_test_header_lm(block)
  expect_equal(out, "weirdo")
})

test_that("format_effect_size_header_lm passes through unknown labels", {
  skip_on_cran()
  expect_equal(spicy:::format_effect_size_header_lm("custom"), "custom")
  expect_equal(spicy:::format_effect_size_header_lm("cohens_d"), "d")
  expect_equal(spicy:::format_effect_size_header_lm("hedges_g"), "g")
})

# ---- coverage: omega2 / smd CI degenerate paths ----

test_that("compute_lm_omega2 returns NA when y is non-numeric", {
  skip_on_cran()
  # Inject a fake fit where model.response is non-numeric. We do this
  # by mocking model.response.
  fit <- stats::lm(extra ~ group, data = sleep)
  testthat::local_mocked_bindings(
    model.response = function(...) c("a", "b", "c"),
    .package = "stats"
  )
  expect_equal(
    spicy:::compute_lm_omega2(fit, df_effect = 1L, df_resid = 18L),
    NA_real_
  )
})

test_that("compute_smd_ci_lm returns NA when slope is not finite or x not factor", {
  skip_on_cran()
  # Numeric predictor (not a factor) -> NA
  fit_num <- stats::lm(mpg ~ wt, data = mtcars)
  out <- spicy:::compute_smd_ci_lm(
    fit_num,
    ci_level = 0.95,
    hedges_correct = FALSE
  )
  expect_equal(out, c(NA_real_, NA_real_))

  # Factor predictor with > 2 levels -> NA
  fit_multi <- stats::lm(Sepal.Length ~ Species, data = iris)
  out_multi <- spicy:::compute_smd_ci_lm(
    fit_multi,
    ci_level = 0.95,
    hedges_correct = FALSE
  )
  expect_equal(out_multi, c(NA_real_, NA_real_))
})

test_that("extract_lm_f_stat returns NULL for an intercept-only fit", {
  skip_on_cran()
  df <- data.frame(y = c(1, 2, 3, 4, 5))
  fit <- stats::lm(y ~ 1, data = df)
  expect_null(spicy:::extract_lm_f_stat(fit))
})

test_that("compute_omega2_ci_lm and compute_f2_ci_lm return NA when F-stat is missing", {
  skip_on_cran()
  df <- data.frame(y = c(1, 2, 3, 4, 5))
  fit <- stats::lm(y ~ 1, data = df)
  expect_equal(
    spicy:::compute_omega2_ci_lm(fit, ci_level = 0.95),
    c(NA_real_, NA_real_)
  )
  expect_equal(
    spicy:::compute_f2_ci_lm(fit, ci_level = 0.95),
    c(NA_real_, NA_real_)
  )
})

# ---- coverage: build_wide_display_df NA branches ----

test_that("table_continuous_lm renders empty cells when n / weighted_n are NA", {
  skip_on_cran()
  # Trigger empty-row path: an outcome with no observed value at all, no
  # data in a nor in b, which the note says: no warning. (An outcome with
  # data in one level keeps the mean and the n of that level.)
  df <- data.frame(
    y_ok = c(1, 2, 3, 4, 5, 6),
    y_short = rep(NA_real_, 6),
    g = factor(rep(c("a", "b"), 3))
  )
  expect_no_warning(
    out <- table_continuous_lm(
      df,
      select = c(y_ok, y_short),
      by = g,
      output = "data.frame",
      show_weighted_n = FALSE
    ),
    class = "spicy_undefined_stat"
  )
  expect_s3_class(out, "data.frame")
  # The n of the empty row: a blank cell, NA in the numeric frame.
  expect_true("n" %in% names(out))
  expect_identical(is.na(out$n), c(FALSE, TRUE))
})

test_that("table_continuous_lm with show_weighted_n = TRUE renders blank weighted_n on empty rows", {
  skip_on_cran()
  df <- data.frame(
    y_ok = c(1, 2, 3, 4, 5, 6),
    y_short = rep(NA_real_, 6),
    g = factor(rep(c("a", "b"), 3)),
    w = c(1, 1, 1, 1, 1, 1)
  )
  expect_no_warning(
    out <- table_continuous_lm(
      df,
      select = c(y_ok, y_short),
      by = g,
      weights = w,
      output = "data.frame",
      show_weighted_n = TRUE
    ),
    class = "spicy_undefined_stat"
  )
  expect_s3_class(out, "data.frame")
  expect_true("Weighted n" %in% names(out))
  expect_identical(is.na(out[["Weighted n"]]), c(FALSE, TRUE))
})

# ---- coverage: export engines (skip if Suggests not installed) ----

test_that("table_continuous_lm gt output is rendered (decimal align default)", {
  skip_on_cran()
  skip_if_not_installed("gt")
  out <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    output = "gt"
  )
  expect_s3_class(out, "gt_tbl")
})

test_that("table_continuous_lm gt output respects align = 'center' / 'right'", {
  skip_on_cran()
  skip_if_not_installed("gt")
  for (al in c("center", "right")) {
    out <- table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      output = "gt",
      align = al
    )
    expect_s3_class(out, "gt_tbl")
  }
})

test_that("table_continuous_lm tinytable output respects align = 'center' / 'right'", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  for (al in c("center", "right")) {
    out <- table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      output = "tinytable",
      align = al
    )
    expect_true(inherits(out, "tinytable"))
  }
})

test_that("table_continuous_lm flextable output is rendered (decimal default)", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  out <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    output = "flextable"
  )
  expect_s3_class(out, "flextable")
})

test_that("table_continuous_lm flextable output respects align = 'center' / 'right'", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  for (al in c("center", "right")) {
    out <- table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      output = "flextable",
      align = al
    )
    expect_s3_class(out, "flextable")
  }
})

test_that("table_continuous_lm word output writes a docx file", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)
  out <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    output = "word",
    word_path = tmp
  )
  expect_equal(out, tmp)
  expect_true(file.exists(tmp))
})

test_that("table_continuous_lm word output errors when word_path is missing", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  expect_error(
    table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      output = "word"
    ),
    "word_path"
  )
})

test_that("table_continuous_lm excel output writes an xlsx file", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  out <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    output = "excel",
    excel_path = tmp
  )
  expect_equal(out, tmp)
  expect_true(file.exists(tmp))
})

test_that("table_continuous_lm excel output errors when excel_path is missing", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  expect_error(
    table_continuous_lm(
      sochealth,
      select = wellbeing_score,
      by = sex,
      output = "excel"
    ),
    "excel_path"
  )
})

test_that("resolve_cluster_argument: non-null quo that evaluates to NULL returns NULL", {
  skip_on_cran()
  data <- data.frame(y = 1:5, x = 1:5)
  null_fn <- function() NULL
  q <- rlang::new_quosure(rlang::expr(null_fn()), env = environment())
  expect_null(spicy:::resolve_cluster_argument(q, data, "cluster"))
})

test_that("table_continuous_lm: labels argument overrides default outcome label", {
  out <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    labels = c(wellbeing_score = "Custom WB"),
    output = "data.frame"
  )
  expect_identical(out$label, "Custom WB")
  expect_identical(out$variable, "wellbeing_score")
})

test_that("table_continuous_lm: numeric predictor + weights exercises weighted lm path", {
  skip_on_cran()
  df <- sochealth
  df$wt <- runif(nrow(df), 0.5, 1.5)
  out <- table_continuous_lm(
    df,
    select = wellbeing_score,
    by = age,
    weights = wt,
    output = "data.frame"
  )
  expect_s3_class(out, "data.frame")
  # B should be a finite number for the slope of age.
  expect_type(out$B, "double")
  expect_true(all(is.finite(out$B)))
})

test_that("fit_categorical_predictor_lm_rows handles df_resid <= 0 (perfect fit)", {
  skip_on_cran()
  # Perfect fit: 3 observations, 3 levels => df.residual = 0. The
  # saturated-fit degradation (audit phase 2, finding 32) warns with a
  # classed condition and blanks the inferential columns to NA; the
  # function still returns rows without erroring.
  expect_warning(
    out <- spicy:::fit_categorical_predictor_lm_rows(
      y = c(1, 2, 3),
      x = factor(c("a", "b", "c")),
      weights = NULL,
      outcome_name = "y",
      outcome_label = "y",
      predictor_label = "g",
      vcov_type = "classical",
      contrast = "treatment",
      ci_level = 0.95,
      effect_size = "none"
    ),
    class = "spicy_undefined_stat"
  )
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 3L)
  expect_true(all(is.na(out$emmean_se)))
})

test_that("a failed HC computation yields no matrix at all", {
  skip_on_cran()
  testthat::local_mocked_bindings(
    vcovHC = function(x, type, ...) stop("synthetic test failure"),
    .package = "sandwich"
  )
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  expect_error(
    spicy:::compute_model_vcov(fit, "HC4m"),
    class = "spicy_unsupported_vcov"
  )
  got <- tryCatch(
    spicy:::compute_model_vcov(fit, "HC4m"),
    error = function(e) e
  )
  expect_false(is.matrix(got))
})

test_that("a failed CR computation yields no matrix at all", {
  skip_on_cran()
  testthat::local_mocked_bindings(
    vcovCR = function(...) stop("synthetic CR failure"),
    .package = "clubSandwich"
  )
  fit <- stats::lm(extra ~ group, data = sleep)
  expect_error(
    spicy:::compute_model_vcov(fit, type = "CR2", cluster = sleep$ID),
    class = "spicy_unsupported_vcov"
  )
  got <- tryCatch(
    spicy:::compute_model_vcov(fit, type = "CR2", cluster = sleep$ID),
    error = function(e) e
  )
  expect_false(is.matrix(got))
})

test_that("compute_resample_vcov_bootstrap errors when 0 valid replicates", {
  skip_on_cran()
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  testthat::local_mocked_bindings(
    lm.wfit = function(...) stop("synthetic lm failure"),
    .package = "stats"
  )
  expect_error(
    spicy:::compute_resample_vcov_bootstrap(fit, boot_n = 20L),
    class = "spicy_resampling_failed"
  )
})

test_that("compute_resample_vcov_bootstrap refuses fewer than 10 replicates", {
  skip_on_cran()
  # Below 10 valid replicates the covariance is refused, so a `boot_n`
  # under 10 is refused before any refit, with that reason.
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  expect_error(
    spicy:::compute_resample_vcov_bootstrap(fit, boot_n = 5L),
    "at least 10 replicates",
    class = "spicy_invalid_input"
  )
})

test_that("compute_resample_vcov_jackknife errors when 0 valid replicates", {
  skip_on_cran()
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  testthat::local_mocked_bindings(
    lm.wfit = function(...) stop("synthetic lm failure"),
    .package = "stats"
  )
  expect_error(
    spicy:::compute_resample_vcov_jackknife(fit),
    class = "spicy_resampling_failed"
  )
})

test_that("compute_lm_omega2 returns NA when weights length mismatches y / when sum(w) = 0", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  # Weights with mismatched length
  testthat::local_mocked_bindings(
    weights = function(x, ...) c(1, 1, 1),
    .package = "stats"
  )
  expect_equal(
    spicy:::compute_lm_omega2(fit, df_effect = 1L, df_resid = 18L),
    NA_real_
  )
})

test_that("compute_lm_omega2 returns NA when sum of weights is non-positive", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  testthat::local_mocked_bindings(
    weights = function(x, ...) rep(0, 20L),
    .package = "stats"
  )
  expect_equal(
    spicy:::compute_lm_omega2(fit, df_effect = 1L, df_resid = 18L),
    NA_real_
  )
})

test_that("compute_coef_inference uses qnorm CI when df is not finite (CR path)", {
  skip_on_cran()
  fit <- stats::lm(extra ~ group, data = sleep)
  vc <- clubSandwich::vcovCR(fit, type = "CR2", cluster = sleep$ID)
  testthat::local_mocked_bindings(
    coef_test = function(...) {
      # Return Satterthwaite df = Inf so the qnorm branch fires.
      data.frame(
        Coef = c("(Intercept)", "groupB"),
        SE = c(0.5, 0.85),
        tstat = c(2.5, 1.86),
        df_Satt = c(Inf, Inf),
        p_Satt = c(0.02, 0.06),
        stringsAsFactors = FALSE
      )
    },
    .package = "clubSandwich"
  )
  out <- spicy:::compute_coef_inference(
    fit,
    coef_idx = 2L,
    vc = vc,
    vcov_type = "CR2",
    cluster = sleep$ID
  )
  expect_equal(out$df, Inf)
  expect_true(is.finite(out$ci_lower))
})

test_that("compute_coef_inference uses qnorm CI when df.residual <= 0 (classical fallback)", {
  skip_on_cran()
  # Perfect-fit lm: df.residual = 0 -> qnorm critical value branch
  fit <- stats::lm(c(1, 2, 3) ~ factor(c("a", "b", "c")))
  out <- spicy:::compute_coef_inference(
    fit,
    coef_idx = 2L,
    vc = stats::vcov(fit),
    vcov_type = "classical"
  )
  expect_equal(out$df, 0)
})

test_that("compute_wald_test: clubSandwich constrain_zero failure falls through to classical Wald", {
  skip_on_cran()
  fit <- stats::lm(Sepal.Length ~ Species, data = iris)
  vc <- clubSandwich::vcovCR(fit, type = "CR2", cluster = iris$Species)
  testthat::local_mocked_bindings(
    constrain_zero = function(...) stop("synthetic constrain_zero failure"),
    .package = "clubSandwich"
  )
  out <- spicy:::compute_wald_test(
    fit,
    coef_idx_set = 2:3,
    vc = vc,
    vcov_type = "CR2",
    cluster = iris$Species
  )
  # Falls back to classical Wald F (test_type = "F", df2 = df.residual)
  expect_equal(out$test_type, "F")
  expect_true(is.finite(out$statistic))
})

test_that("export_continuous_lm_table errors when required Suggests packages are missing", {
  skip_on_cran()
  display_df <- data.frame(
    Variable = "x",
    M = "1",
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) FALSE,
    .package = "base"
  )
  for (out in c("tinytable", "gt", "flextable", "excel", "clipboard")) {
    args <- list(
      display_df = display_df,
      output = out,
      ci_level = 0.95,
      excel_path = if (identical(out, "excel")) {
        tempfile(fileext = ".xlsx")
      } else {
        NULL
      },
      excel_sheet = "Sheet1",
      clipboard_delim = "\t",
      word_path = NULL
    )
    expect_error(
      do.call(spicy:::export_continuous_lm_table, args),
      "requires the '",
      class = "spicy_missing_pkg"
    )
  }
})

# ---- ordered and labelled by (audit phase 2: findings 11/19/20/21/25/26) ----

test_that("ordered by: emmeans are the group means and match an unordered-fit oracle", {
  skip_on_cran()
  # sochealth$education / $age_group are ordered factors. The fit used
  # to keep contr.poly while the prediction grid was rebuilt as a plain
  # factor, silently multiplying treatment-coded columns against
  # .L / .Q coefficients (findings 11 / 19).
  cc <- !is.na(sochealth$bmi) & !is.na(sochealth$education)
  out <- table_continuous_lm(
    sochealth,
    select = bmi,
    by = education,
    output = "long"
  )
  expect_identical(out$level, levels(sochealth$education))
  # Without covariates the emmean at each level IS the group mean.
  expect_equal(
    out$emmean,
    as.vector(tapply(sochealth$bmi[cc], sochealth$education[cc], mean)),
    tolerance = 1e-12
  )
  # SE, CI, and omnibus F match the same model fitted on an unordered
  # factor (the documented treatment-contrast convention).
  d_or <- data.frame(
    y = sochealth$bmi[cc],
    g = factor(
      as.character(sochealth$education[cc]),
      levels = levels(sochealth$education)
    )
  )
  fit <- stats::lm(y ~ g, data = d_or)
  pr <- stats::predict(
    fit,
    newdata = data.frame(g = factor(levels(d_or$g), levels = levels(d_or$g))),
    se.fit = TRUE
  )
  expect_equal(out$emmean, unname(pr$fit), tolerance = 1e-12)
  expect_equal(out$emmean_se, unname(pr$se.fit), tolerance = 1e-12)
  expect_equal(
    out$p.value[1],
    stats::anova(fit)[["Pr(>F)"]][1],
    tolerance = 1e-12
  )

  # Second real ordered predictor: age_group.
  cc2 <- !is.na(sochealth$bmi) & !is.na(sochealth$age_group)
  out2 <- table_continuous_lm(
    sochealth,
    select = bmi,
    by = age_group,
    output = "long"
  )
  expect_equal(
    out2$emmean,
    as.vector(tapply(sochealth$bmi[cc2], sochealth$age_group[cc2], mean)),
    tolerance = 1e-12
  )
})

test_that("ordered by with weights: emmeans are the weighted group means (vignette oracle)", {
  skip_on_cran()
  cc <- !is.na(sochealth$bmi) &
    !is.na(sochealth$education) &
    !is.na(sochealth$weight)
  out <- table_continuous_lm(
    sochealth,
    select = bmi,
    by = education,
    weights = weight,
    output = "long"
  )
  w <- sochealth$weight[cc]
  y <- sochealth$bmi[cc]
  g <- sochealth$education[cc]
  oracle <- vapply(
    levels(g),
    function(l) sum(w[g == l] * y[g == l]) / sum(w[g == l]),
    numeric(1)
  )
  expect_equal(out$emmean, unname(oracle), tolerance = 1e-12)
  # The values published by the vignette and the Rd example.
  expect_equal(round(out$emmean, 3), c(27.852, 25.791, 24.225))
})

test_that("2-level ordered by: displayed difference is the full mean difference (lm oracle)", {
  skip_on_cran()
  # A 2-level ordered factor used to display the contr.poly .L
  # coefficient as the difference: exactly Delta_true / sqrt(2), with
  # the CI shrunk by the same factor but an exact p (finding 20).
  sh <- sochealth
  sh$edu2 <- factor(
    ifelse(sh$education == "Tertiary", "Tertiary", "Below"),
    levels = c("Below", "Tertiary"),
    ordered = TRUE
  )
  out <- table_continuous_lm(sh, select = bmi, by = edu2, output = "long")
  cc <- !is.na(sh$bmi) & !is.na(sh$edu2)
  d_un <- data.frame(
    y = sh$bmi[cc],
    g = factor(as.character(sh$edu2[cc]), levels = c("Below", "Tertiary"))
  )
  fit <- stats::lm(y ~ g, data = d_un)
  expect_equal(out$estimate[2], unname(stats::coef(fit)[2]), tolerance = 1e-12)
  expect_equal(
    out$estimate_se[2],
    summary(fit)$coefficients[2, 2],
    tolerance = 1e-12
  )
  expect_equal(
    c(out$estimate_ci_lower[2], out$estimate_ci_upper[2]),
    unname(stats::confint(fit)[2, ]),
    tolerance = 1e-12
  )
  expect_equal(
    out$p.value[2],
    summary(fit)$coefficients[2, 4],
    tolerance = 1e-12
  )

  # Covariate-adjusted variant: same contract on the adjusted fit.
  out_adj <- table_continuous_lm(
    sh,
    select = bmi,
    by = edu2,
    covariates = age,
    output = "long"
  )
  cc2 <- cc & !is.na(sh$age)
  d_adj <- data.frame(
    y = sh$bmi[cc2],
    g = factor(as.character(sh$edu2[cc2]), levels = c("Below", "Tertiary")),
    age = sh$age[cc2]
  )
  fit2 <- stats::lm(y ~ g + age, data = d_adj)
  expect_equal(
    out_adj$estimate[2],
    unname(stats::coef(fit2)[2]),
    tolerance = 1e-12
  )
  expect_equal(
    c(out_adj$estimate_ci_lower[2], out_adj$estimate_ci_upper[2]),
    unname(stats::confint(fit2)[2, ]),
    tolerance = 1e-12
  )
})

test_that("ordered by with covariates: proportional emmeans match the G-computation oracle", {
  skip_on_cran()
  cc <- stats::complete.cases(
    sochealth[, c("bmi", "education", "age", "sex")]
  )
  out <- table_continuous_lm(
    sochealth,
    select = bmi,
    by = education,
    covariates = c(age, sex),
    output = "long"
  )
  d_cc <- data.frame(
    y = sochealth$bmi[cc],
    x = factor(
      as.character(sochealth$education[cc]),
      levels = levels(sochealth$education)
    ),
    age = sochealth$age[cc],
    sex = sochealth$sex[cc]
  )
  fit <- stats::lm(y ~ x + age + sex, data = d_cc)
  oracle <- vapply(
    levels(d_cc$x),
    function(l) {
      nd <- d_cc
      nd$x <- factor(l, levels = levels(d_cc$x))
      mean(stats::predict(fit, nd))
    },
    numeric(1)
  )
  expect_equal(out$emmean, unname(oracle), tolerance = 1e-10)
})

test_that("balanced adjustment with an ordered factor covariate matches emmeans exactly", {
  skip_on_cran()
  # The balanced grid used to rebuild the ordered covariate as a plain
  # factor: treatment columns against contr.poly coefficients
  # (finding 21). emmeans::emmeans() is the external oracle for the
  # equal-weight estimand.
  skip_if_not_installed("emmeans")
  out <- table_continuous_lm(
    sochealth,
    select = wellbeing_score,
    by = sex,
    covariates = c(age, education),
    adjustment = "balanced",
    output = "long"
  )
  cc <- stats::complete.cases(
    sochealth[, c("wellbeing_score", "sex", "age", "education")]
  )
  fit <- stats::lm(
    wellbeing_score ~ sex + age + education,
    data = sochealth[cc, ]
  )
  emm <- as.data.frame(emmeans::emmeans(fit, "sex"))
  expect_equal(out$emmean, emm$emmean, tolerance = 1e-10)
  expect_equal(out$emmean_se, emm$SE, tolerance = 1e-10)
  expect_equal(out$emmean_ci_lower, emm$lower.CL, tolerance = 1e-10)
  expect_equal(out$emmean_ci_upper, emm$upper.CL, tolerance = 1e-10)
})

test_that("labelled by with value labels dispatches to the categorical path", {
  skip_on_cran()
  # A haven labelled numeric with value labels used to pass
  # is.numeric() and silently produce a slope on the codes
  # (findings 25 / 26): non-significant slope vs a highly significant
  # 3-group ANOVA on the same data.
  skip_if_not_installed("haven")
  d <- data.frame(y = c(10, 12, 11, 13, 20, 22, 21, 23, 12, 14, 13, 15))
  d$gl3 <- haven::labelled(
    rep(c(1, 2, 3), each = 4),
    labels = c(Low = 1, Mid = 2, High = 3)
  )
  out <- table_continuous_lm(d, select = y, by = gl3, output = "long")
  expect_identical(out$predictor_type, rep("categorical", 3L))
  # Named by the value labels, in the order of the codes.
  expect_identical(out$level, c("[1] Low", "[2] Mid", "[3] High"))
  expect_equal(out$emmean, c(11.5, 21.5, 13.5), tolerance = 1e-12)
  fit <- stats::lm(d$y ~ factor(rep(c(1, 2, 3), each = 4)))
  expect_equal(
    out$p.value[1],
    stats::anova(fit)[["Pr(>F)"]][1],
    tolerance = 1e-10
  )
})

test_that("labelled_spss by with value labels forms groups and honors user_na", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- data.frame(y = c(5, 6, 7, 10, 11, 12, 100, 200))
  d$grp <- haven::labelled_spss(
    c(1, 1, 1, 2, 2, 2, 9, 9),
    na_values = 9,
    labels = c(Low = 1, High = 2, Refused = 9)
  )
  out <- table_continuous_lm(d, select = y, by = grp, output = "long")
  expect_identical(out$predictor_type, rep("categorical", 2L))
  expect_identical(out$level, c("[1] Low", "[2] High"))
  expect_equal(out$emmean, c(6, 11), tolerance = 1e-12)
  expect_equal(out$estimate[2], 5, tolerance = 1e-12)
  expect_identical(out$nobs, rep(6L, 2L))
  # user_na = FALSE keeps the declared 9s as a third group.
  out_keep <- table_continuous_lm(
    d,
    select = y,
    by = grp,
    user_na = FALSE,
    output = "long"
  )
  expect_identical(out_keep$level, c("[1] Low", "[2] High", "[9] Refused"))
  expect_identical(out_keep$nobs, rep(8L, 3L))
})

test_that("labelled by without value labels stays a continuous regressor", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- data.frame(y = c(10, 12, 11, 13, 20, 22, 21, 23, 12, 14, 13, 15))
  d$gn <- haven::labelled(rep(c(1, 2, 3), each = 4))
  out <- table_continuous_lm(d, select = y, by = gn, output = "long")
  expect_identical(out$predictor_type, "continuous")
  expect_identical(out$estimate_type, "slope")
  fit <- stats::lm(d$y ~ rep(c(1, 2, 3), each = 4))
  expect_equal(out$estimate, unname(stats::coef(fit)[2]), tolerance = 1e-12)
})

test_that("a factor covariate with a declared-but-empty level fits cleanly", {
  skip_on_cran()
  # Audit phase 2, finding 22 (real fix): empty declared covariate
  # levels are dropped at fit entry, so the table comes out correct
  # with no error. Oracle: the same lm() on droplevels()-ed data.
  # The align_design_to_coef() guard stays as a last resort (unit
  # test in test-cov-lm_compute.R).
  sh <- sochealth
  sh$edu_empty <- factor(
    as.character(sh$education),
    levels = c(levels(sh$education), "PhD")
  )
  out <- table_continuous_lm(
    sh,
    select = wellbeing_score,
    by = sex,
    covariates = edu_empty,
    output = "long"
  )
  fit <- stats::lm(
    wellbeing_score ~ sex + droplevels(edu_empty),
    data = sh
  )
  d_f <- sh
  d_f$sex <- factor("Female", levels = levels(sh$sex))
  d_m <- sh
  d_m$sex <- factor("Male", levels = levels(sh$sex))
  oracle <- c(
    mean(stats::predict(fit, d_f)),
    mean(stats::predict(fit, d_m))
  )
  expect_equal(out$emmean, oracle, tolerance = 1e-10)
  expect_equal(
    out$estimate[2],
    unname(stats::coef(fit)[["sexMale"]]),
    tolerance = 1e-12
  )

  # Balanced adjustment: oracle emmeans on the droplevels()-ed fit.
  skip_if_not_installed("emmeans")
  out_bal <- table_continuous_lm(
    sh,
    select = wellbeing_score,
    by = sex,
    covariates = edu_empty,
    adjustment = "balanced",
    output = "long"
  )
  sh2 <- sh
  sh2$edu_empty <- droplevels(sh2$edu_empty)
  fit2 <- stats::lm(wellbeing_score ~ sex + edu_empty, data = sh2)
  emm <- as.data.frame(emmeans::emmeans(fit2, "sex"))
  expect_equal(out_bal$emmean, emm$emmean, tolerance = 1e-8)
})

test_that("NA weights are excluded from the analytic sample as documented", {
  skip_on_cran()
  # Audit phase 2, finding 14: `weights` with NA used to hit the
  # finiteness gate (`!is.finite(NA)` is TRUE) and raise a hard error,
  # making the documented row-exclusion contract unreachable.
  d <- data.frame(
    y = c(1, 2, 3, NA, 5, 6, 7, 8),
    grp = factor(c("a", "a", NA, "b", "b", "b", "a", "b")),
    w = c(1, 2, 1, 1, NA, 2, 1, 3)
  )
  out <- table_continuous_lm(
    d,
    select = y,
    by = grp,
    weights = w,
    output = "long"
  )
  cc <- stats::complete.cases(d$y, d$grp, d$w)
  fit <- stats::lm(y ~ grp, data = d[cc, ], weights = d$w[cc])
  expect_equal(out$nobs, rep(sum(cc), 2L))
  expect_equal(out$weighted_nobs, rep(sum(d$w[cc]), 2L))
  expect_equal(
    out$emmean,
    unname(c(coef(fit)[1], coef(fit)[1] + coef(fit)[2])),
    tolerance = 1e-10
  )
  expect_equal(
    out$estimate[2],
    unname(coef(fit)[2]),
    tolerance = 1e-12
  )
  # Truly non-finite weights still error.
  d_inf <- d
  d_inf$w[5] <- Inf
  expect_error(
    table_continuous_lm(d_inf, select = y, by = grp, weights = w),
    class = "spicy_invalid_input"
  )
})

test_that("a row of zero weight is in no n and not in N, as in nobs()", {
  skip_on_cran()
  d <- data.frame(
    y = c(3, 5, 2, 8, 6, 7, 4, 9, 1, 10),
    grp = factor(rep(c("a", "b"), 5)),
    x = c(1, 4, 2, 5, 3, 7, 2, 6, 1, 8),
    w = c(1, 2, 0, 1, 0, 2, 1, NA, 1, 1)
  )
  fit <- stats::lm(y ~ grp, data = d, weights = w)
  out <- table_continuous_lm(d, select = y, by = grp, weights = w)
  expect_equal(as.data.frame(out)$n, stats::nobs(fit))
  expect_equal(broom::glance(out)$nobs, stats::nobs(fit))
  expect_true(startsWith(
    attr(out, "note"),
    nb("Note. N = 7 (unweighted): a (n = 3), b (n = 4). ")
  ))
  # A numeric `by`, and a weighted n that does not move.
  num <- table_continuous_lm(
    d,
    select = y,
    by = x,
    weights = w,
    show_weighted_n = TRUE
  )
  expect_equal(as.data.frame(num)$n, 7)
  expect_equal(as.data.frame(num)[["Weighted n"]], sum(d$w, na.rm = TRUE))
})

test_that("rows dropped for missing by / weights are disclosed in the note", {
  skip_on_cran()
  # Audit phase 2, findings 14 + 32: the family ledger convention.
  d <- data.frame(
    y = c(1, 2, 3, 4, 5, 6, 7, 8),
    grp = factor(c("a", "a", NA, "b", "b", "b", "a", "b")),
    w = c(1, 2, 1, 1, NA, 2, 1, 3)
  )
  out <- table_continuous_lm(d, select = y, by = grp, weights = w)
  # The sample size and the weights first, then the rows removed, then the
  # test, then the order of the difference and the abbreviations of the
  # headers: one paragraph.
  expect_equal(
    attr(out, "note"),
    paste(
      nb("Note. N = 6 (unweighted): a (n = 3), b (n = 3)."),
      "Statistics weighted by w.",
      "Missing values removed: 1 for grp. Rows with missing w removed: 1.",
      "P-value: t-test from the linear model.",
      nb("\u0394 = b \u2212 a."),
      nb("CI = confidence interval; LL = lower limit; UL = upper limit.")
    )
  )
  printed <- paste(utils::capture.output(print(out)), collapse = "\n")
  expect_match(printed, "Missing values removed: 1 for grp.", fixed = TRUE)
  expect_match(printed, "Rows with missing w removed: 1.", fixed = TRUE)
  # No missing by / weights -> no ledger line: the note names the test
  # and defines the headers.
  clean <- table_continuous_lm(
    data.frame(y = rnorm(10), g = factor(rep(c("a", "b"), 5))),
    select = y,
    by = g
  )
  expect_identical(
    attr(clean, "note"),
    paste(
      nb("Note. N = 10: a (n = 5), b (n = 5)."),
      "P-value: t-test from the linear model.",
      nb("\u0394 = b \u2212 a."),
      nb("CI = confidence interval; LL = lower limit; UL = upper limit.")
    )
  )
})

test_that("proportional emmeans use the case weights (Stata margins)", {
  skip_on_cran()
  # Audit phase 2, finding 23: the G-computation aggregation now
  # weights the averaged predictions by the fit weights. Oracle:
  # manual weighted mean of predictions, pinned at 1e-8.
  set.seed(11)
  n <- 80
  d <- data.frame(
    y = rnorm(n),
    g = factor(rep(c("A", "B"), n / 2)),
    age = rnorm(n, 50, 8),
    edu = factor(sample(c("lo", "hi"), n, TRUE, prob = c(0.7, 0.3))),
    w = runif(n, 0.2, 3)
  )
  d$y <- d$y + 0.5 * (d$g == "B") + 0.03 * d$age + 0.4 * (d$edu == "hi")
  out <- table_continuous_lm(
    d,
    select = y,
    by = g,
    covariates = c(age, edu),
    weights = w,
    output = "long"
  )
  fit <- stats::lm(y ~ g + age + edu, data = d, weights = d$w)
  d_a <- transform(d, g = factor("A", levels = c("A", "B")))
  d_b <- transform(d, g = factor("B", levels = c("A", "B")))
  oracle <- c(
    stats::weighted.mean(stats::predict(fit, d_a), d$w),
    stats::weighted.mean(stats::predict(fit, d_b), d$w)
  )
  expect_equal(out$emmean, oracle, tolerance = 1e-8)
  # Unweighted proportional is unchanged (plain mean of predictions).
  out_uw <- table_continuous_lm(
    d,
    select = y,
    by = g,
    covariates = c(age, edu),
    output = "long"
  )
  fit_uw <- stats::lm(y ~ g + age + edu, data = d)
  oracle_uw <- c(
    mean(stats::predict(fit_uw, d_a)),
    mean(stats::predict(fit_uw, d_b))
  )
  expect_equal(out_uw$emmean, oracle_uw, tolerance = 1e-10)
})

test_that("adjusted omega2 CI matches effectsize's partial omega2 CI", {
  skip_on_cran()
  # Audit phase 2, finding 24: the partial omega^2 CI used to be the
  # partial eta^2 CI (inversion at the raw F). Oracle: the
  # effectsize::omega_squared(partial = TRUE) recipe -- inversion at
  # the F-equivalent of the omega^2 point estimate, bounds mapped
  # through ncp / (ncp + df2) via effectsize::F_to_eta2.
  skip_if_not_installed("effectsize")
  set.seed(7)
  n <- 200
  d <- data.frame(
    y = rnorm(n),
    x = factor(rep(c("A", "B"), n / 2)),
    age = rnorm(n, 50, 10),
    edu = factor(sample(c("lo", "mid", "hi"), n, TRUE))
  )
  d$y <- d$y + 0.4 * (d$x == "B") + 0.02 * d$age
  out <- table_continuous_lm(
    d,
    select = y,
    by = x,
    covariates = c(age, edu),
    effect_size = "omega2",
    effect_size_ci = TRUE,
    output = "long"
  )
  fit <- stats::lm(y ~ x + age + edu, data = d)
  d1 <- stats::drop1(fit, scope = ~x, test = "F")
  f_obs <- d1[["F value"]][2]
  df1 <- d1[["Df"]][2]
  df2 <- stats::df.residual(fit)
  mse <- stats::deviance(fit) / df2
  ss_focal <- f_obs * df1 * mse
  om_p <- max(
    0,
    (ss_focal - df1 * mse) / (ss_focal + (stats::nobs(fit) - df1) * mse)
  )
  f_om <- (om_p / df1) / ((1 - om_p) / df2)
  oracle_ci <- effectsize::F_to_eta2(
    f_om,
    df1,
    df2,
    ci = 0.95,
    alternative = "two.sided"
  )
  expect_equal(out$es_value[1], om_p, tolerance = 1e-10)
  # The two implementations solve the same noncentrality inversion
  # with different root-finders (uniroot tol 1e-8 vs optim abstol
  # 1e-9), so the bounds agree to ~1e-8 absolute, not machine
  # precision.
  expect_equal(out$es_ci_lower[1], oracle_ci$CI_low, tolerance = 1e-4)
  expect_equal(out$es_ci_upper[1], oracle_ci$CI_high, tolerance = 1e-4)
  # Pinned values (seed 7): guard against silent oracle drift.
  expect_equal(out$es_value[1], 0.04367544, tolerance = 1e-6)
  expect_equal(out$es_ci_lower[1], 0.00507754, tolerance = 1e-5)
  expect_equal(out$es_ci_upper[1], 0.11213591, tolerance = 1e-5)
})

test_that("non-syntactic covariate names survive formula construction", {
  skip_on_cran()
  # Audit phase 2, finding 28: covariate names like "co var" used to
  # raise a raw parse error from reformulate().
  set.seed(3)
  d <- data.frame(
    a = rnorm(20),
    b = factor(rep(c("x", "y"), 10)),
    cv = rnorm(20)
  )
  names(d) <- c("out come", "grp!", "co var")
  out <- table_continuous_lm(
    d,
    select = `out come`,
    by = `grp!`,
    covariates = "co var",
    output = "long"
  )
  d2 <- d
  names(d2) <- c("y", "g", "cv")
  fit <- stats::lm(y ~ g + cv, data = d2)
  expect_equal(out$estimate[2], unname(coef(fit)[2]), tolerance = 1e-12)
})

test_that("a single-level by raises a classed, actionable error", {
  skip_on_cran()
  # Audit phase 2, finding 32: an all-NA row used to be printed
  # silently.
  expect_error(
    table_continuous_lm(
      data.frame(y = rnorm(8), g = factor(rep("only", 8))),
      select = y,
      by = g,
      output = "long"
    ),
    class = "spicy_invalid_data"
  )
  # One observed level after NA removal counts as single-level too.
  expect_error(
    table_continuous_lm(
      data.frame(y = rnorm(4), g = factor(c("a", "a", NA, NA))),
      select = y,
      by = g,
      output = "long"
    ),
    class = "spicy_invalid_data"
  )
})

test_that("global options(contrasts=) does not alter categorical-by results", {
  skip_on_cran()
  # Audit phase 2 delta, R1/R10: afex-style sessions set
  # options(contrasts = c("contr.sum", "contr.poly")), which used to
  # rename the lm() dummies ("x1" instead of "xb") and abort a binary
  # `by` with a misleading internal-invariant error. The fit now pins
  # explicit treatment contrasts on the focal factor.
  d2 <- data.frame(
    y = c(1, 2, 3, 10, 11, 12),
    g = factor(rep(c("a", "b"), each = 3))
  )
  d3 <- data.frame(
    y = c(1, 2, 3, 10, 11, 12, 20, 21, 22),
    g = factor(rep(c("a", "b", "c"), each = 3))
  )
  withr::with_options(
    list(contrasts = c("contr.sum", "contr.poly")),
    {
      out2 <- table_continuous_lm(d2, select = y, by = g, output = "long")
      out3 <- table_continuous_lm(d3, select = y, by = g, output = "long")
    }
  )
  expect_equal(
    out2$emmean,
    as.vector(tapply(d2$y, d2$g, mean)),
    tolerance = 1e-12
  )
  expect_equal(
    out2$estimate[2],
    as.vector(diff(tapply(d2$y, d2$g, mean))),
    tolerance = 1e-12
  )
  expect_equal(
    out3$emmean,
    as.vector(tapply(d3$y, d3$g, mean)),
    tolerance = 1e-12
  )
})

test_that("an outcome left with one observed group keeps the levels of the table", {
  skip_on_cran()
  # Audit phase 2 delta, R4: per-outcome complete-case filtering that
  # leaves a single observed group used to emit a silent all-NA row
  # whose `level = NA` grew a spurious `M (NA)` column in the wide
  # header of ALL outcomes. Here y2 has no data in b: the note says so,
  # and no warning repeats it (the other causes warn, see below).
  d <- data.frame(
    y1 = 1:5,
    y2 = c(1, 2, 3, NA, NA),
    g = factor(c("a", "a", "a", "b", "b"))
  )
  expect_no_warning(
    out <- table_continuous_lm(d, select = c(y1, y2), by = g, output = "long"),
    class = "spicy_undefined_stat"
  )
  expect_match(
    attr(table_continuous_lm(d, select = c(y1, y2), by = g), "note"),
    "No data for y2 in b.",
    fixed = TRUE
  )
  y2_rows <- out[out$variable == "y2", ]
  expect_identical(y2_rows$level, c("a", "b"))
  # The level with data keeps its mean and the outcome its n.
  expect_equal(y2_rows$emmean, c(2, NA))
  expect_identical(y2_rows$nobs, c(3L, 3L))
  expect_false(anyNA(out$level))
  expect_equal(out$emmean[out$variable == "y1"], c(2, 4.5))
  wide <- suppressWarnings(
    table_continuous_lm(d, select = c(y1, y2), by = g, output = "data.frame")
  )
  expect_true(all(c("M (a)", "M (b)") %in% names(wide)))
  expect_false("M (NA)" %in% names(wide))
})

test_that("an outcome a missing weight leaves with one group degrades loudly", {
  skip_on_cran()
  # y2 has data in b, on row 4 only, whose weight is missing: the model
  # cannot reach b, and the cause is not a group with no data, so a
  # classed warning names the outcome. The table keeps both levels (b
  # has rows complete for y1).
  d <- data.frame(
    y1 = 1:6,
    y2 = c(1, 2, 3, 4, NA, NA),
    w = c(1, 1, 1, NA, 1, 1),
    g = factor(c("a", "a", "a", "b", "b", "b"))
  )
  expect_warning(
    x <- table_continuous_lm(d, select = c(y1, y2), by = g, weights = w),
    regexp = "y2",
    class = "spicy_undefined_stat"
  )
  long <- suppressWarnings(table_continuous_lm(
    d,
    select = c(y1, y2),
    by = g,
    weights = w,
    output = "long"
  ))
  expect_identical(long$level[long$variable == "y2"], c("a", "b"))
  expect_true(all(is.na(long$emmean[long$variable == "y2"])))
  expect_equal(long$emmean[long$variable == "y1"], c(2, 5.5))
  # Not a no-data group: the note says nothing of the kind.
  expect_false(grepl("No data", attr(x, "note"), fixed = TRUE))
})

test_that("a degenerate numeric by degrades loudly per outcome", {
  skip_on_cran()
  # Companion to the categorical branch of R4: a slope needs variance
  # in `by` and at least two complete observations.
  d <- data.frame(y = c(1.2, 3.4, 2.8, 4.1), x = rep(2, 4))
  expect_warning(
    out <- table_continuous_lm(d, select = y, by = x, output = "long"),
    class = "spicy_undefined_stat"
  )
  expect_true(all(is.na(out$estimate)))
  d2 <- data.frame(
    y1 = c(1.2, 3.4, 2.8, 4.1),
    y2 = c(1.5, NA, NA, NA),
    x = c(1, 2, 3, 4)
  )
  expect_warning(
    out2 <- table_continuous_lm(
      d2,
      select = c(y1, y2),
      by = x,
      output = "long"
    ),
    regexp = "y2",
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(out2$estimate[out2$variable == "y2"]))
  expect_false(is.na(out2$estimate[out2$variable == "y1"]))
})

test_that("a saturated fit reports NA inference with a classed warning", {
  skip_on_cran()
  # Audit phase 2, finding 32: one observation per group used to
  # display NaN SEs and a misleading "z" test label.
  d <- data.frame(y = c(3.1, 7.2), g = factor(c("m", "f")))
  expect_warning(
    out <- table_continuous_lm(d, select = y, by = g, output = "long"),
    class = "spicy_undefined_stat"
  )
  expect_equal(out$emmean, c(7.2, 3.1))
  expect_equal(out$estimate[2], -4.1, tolerance = 1e-12)
  expect_true(all(is.na(out$emmean_se)))
  expect_true(all(is.na(out$statistic)))
  expect_true(all(is.na(out$p.value)))
  expect_true(all(is.na(out$test_type)))
  expect_false(any(vapply(out, function(col) any(is.nan(col)), logical(1))))
})

test_that("an outcome with no variance has no test, interval, effect size or R2", {
  skip_on_cran()
  # lm() fits a constant exactly, and the inference it returned was
  # rounding noise: for y = 5 a p of .331 and an R2 of 0.49, other numbers
  # for y = 3.7, NaN for y = 0.1, with base R's "essentially perfect fit"
  # warning. Every constant now gets the same table.
  grp <- factor(rep(c("auto", "manual"), each = 10))
  mark <- spicy_str("cell_undefined")
  shape <- function(k) {
    d <- data.frame(y = rep(k, 20), grp = grp)
    warned <- list()
    tl <- withCallingHandlers(
      table_continuous_lm(d, y, by = grp, effect_size = "hedges_g"),
      warning = function(w) {
        warned[[length(warned) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    # One warning, which names the outcome and the reason: base R's never
    # reaches the user.
    expect_length(warned, 1L)
    expect_s3_class(warned[[1L]], "spicy_undefined_stat")
    expect_match(
      conditionMessage(warned[[1L]]),
      "`y` has no variance",
      fixed = TRUE
    )
    s <- as_structured(tl)
    shown <- spicy:::.format_structured_to_string_body(s)
    tok <- vapply(s$col_meta, `[[`, character(1), "token")
    cell <- function(token) unname(unlist(shown[1L, names(tok)[tok == token]]))
    # The means are printed, and the contrast of two equal means, 0.
    expect_identical(
      cell("emmean"),
      rep(formatC(k, format = "f", digits = 2L), 2L)
    )
    expect_identical(cell("delta"), "0.00")
    expect_identical(cell("n"), "20")
    # The interval, the p, R2 and the effect size are undefined cells.
    expect_setequal(
      names(s$cell_status),
      names(tok)[tok %in% c("ci", "p", "r2", "es")]
    )
    for (token in c("ci", "p", "r2", "es")) {
      expect_identical(unique(cell(token)), mark)
      expect_error(
        inline(tl, y, column = token),
        "cell of this row is undefined in the table (not estimable).",
        fixed = TRUE,
        class = "spicy_invalid_input"
      )
    }
    expect_identical(inline(tl, y), "0.00")
    # No test ran, so the note names none.
    expect_false(grepl(
      spicy_str("test_lm_t"),
      paste(attr(tl, "note"), collapse = ""),
      fixed = TRUE
    ))
    long <- suppressWarnings(
      table_continuous_lm(
        d,
        y,
        by = grp,
        effect_size = "hedges_g",
        output = "long"
      )
    )
    expect_identical(long$emmean, c(k, k))
    expect_identical(long$estimate[[2L]], 0)
    for (col in c(
      "statistic",
      "p.value",
      "r.squared",
      "adj.r.squared",
      "es_value"
    )) {
      expect_true(all(is.na(long[[col]])))
    }
    expect_true(all(is.na(long$estimate_ci_lower)))
    list(status = s$cell_status, cells = shown[, names(tok)[tok != "emmean"]])
  }
  five <- shape(5)
  expect_identical(shape(3.7), five)
  expect_identical(shape(0.1), five)

  # glance() gives NA there too.
  skip_if_not_installed("broom")
  for (k in c(5, 3.7, 0.1)) {
    gl <- broom::glance(suppressWarnings(table_continuous_lm(
      data.frame(y = rep(k, 20), grp = grp),
      y,
      by = grp,
      effect_size = "hedges_g"
    )))
    for (col in c(
      "statistic",
      "p.value",
      "r.squared",
      "adj.r.squared",
      "es_value"
    )) {
      expect_true(is.na(gl[[col]]))
    }
    expect_equal(gl$nobs, 20)
  }
})

test_that("a slope on an outcome with no variance is 0, with no inference", {
  skip_on_cran()
  d <- data.frame(
    y = rep(3.7, 20),
    z = 1:20,
    w = c(1:19, 30),
    wt = rep(c(0.5, 1.5), 10)
  )
  expect_warning(
    tl <- table_continuous_lm(d, select = c(y, w), by = z, weights = wt),
    "`y` has no variance",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  long <- suppressWarnings(table_continuous_lm(
    d,
    select = c(y, w),
    by = z,
    weights = wt,
    output = "long"
  ))
  expect_identical(long$estimate[long$variable == "y"], 0)
  expect_true(is.na(long$p.value[long$variable == "y"]))
  expect_true(is.na(long$test_type[long$variable == "y"]))
  # Its sample is still reported, the weighted one too.
  expect_equal(long$weighted_nobs[long$variable == "y"], sum(d$wt))
  # The other outcome is unaffected, and the note names its test.
  expect_false(is.na(long$p.value[long$variable == "w"]))
  expect_match(attr(tl, "note"), spicy_str("test_lm_t"), fixed = TRUE)
  expect_identical(inline(tl, y), "0.00")
  expect_error(
    inline(tl, y, column = "p"),
    "undefined in the table",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a saturated or unfitted model leaves no cell blank", {
  skip_on_cran()
  mark <- spicy_str("cell_undefined")
  first_row <- function(tl) {
    s <- as_structured(tl)
    tok <- vapply(s$col_meta, `[[`, character(1), "token")
    shown <- spicy:::.format_structured_to_string_body(s)
    list(
      tok = unname(tok),
      shown = unname(unlist(shown[1L, names(tok)])),
      status = unname(vapply(
        names(tok),
        function(nm) spicy:::.struct_cell_status(s, nm)[[1L]],
        character(1)
      ))
    )
  }
  # One observation per group: the means and the contrast are exact; the
  # interval, the test, the effect size and the adjusted R2 are undefined.
  # One warning, as before.
  expect_warning(
    sat <- table_continuous_lm(
      data.frame(y = c(1, 3), g = factor(c("a", "b"))),
      y,
      by = g,
      effect_size = "hedges_g",
      r2 = "adj_r2"
    ),
    "zero residual degrees of freedom",
    class = "spicy_undefined_stat"
  )
  row <- first_row(sat)
  undefined <- row$tok %in% c("ci", "p", "r2", "es")
  expect_identical(row$shown[undefined], rep(mark, sum(undefined)))
  expect_identical(row$status[undefined], rep("undefined", sum(undefined)))
  expect_identical(row$status[!undefined], rep("", sum(!undefined)))
  expect_identical(inline(sat, y), "2.00")
  expect_error(
    inline(sat, y, column = "ci"),
    "undefined in the table (not estimable)",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # No model at all (the covariate leaves one group): every cell of the
  # outcome is undefined, its mean and its n included.
  expect_warning(
    nofit <- table_continuous_lm(
      data.frame(
        y = 1:8,
        g = factor(rep(c("a", "b"), each = 4)),
        cv = c(1, 2, 3, 4, NA, NA, NA, NA)
      ),
      y,
      by = g,
      covariates = cv
    ),
    "could not be fit",
    class = "spicy_undefined_stat"
  )
  row <- first_row(nofit)
  expect_identical(row$shown, rep(mark, length(row$tok)))
  expect_identical(row$status, rep("undefined", length(row$tok)))
})

test_that("a residual variance of zero draws no inference, with one warning", {
  skip_on_cran()
  # Each group constant on its own value: lm() fits it exactly, the t of
  # the contrast was 3.32e+15 and base R warned of an "essentially perfect
  # fit". Decided on the data, with or without weights and covariates.
  mark <- spicy_str("cell_undefined")
  d <- data.frame(
    v = c(4, 4, 4, 4, 6, 6, 6, 6),
    g = factor(rep(c("a", "b"), each = 4)),
    w = c(1, 2, 1, 2, 1, 2, 1, 2),
    age = c(30, 41, 25, 52, 33, 47, 29, 60)
  )
  fits <- list(
    plain = function() {
      table_continuous_lm(d, v, by = g, effect_size = "hedges_g")
    },
    adjusted = function() {
      table_continuous_lm(d, v, by = g, weights = w, covariates = age)
    }
  )
  for (fit in names(fits)) {
    warned <- list()
    tl <- withCallingHandlers(
      fits[[fit]](),
      warning = function(w) {
        warned[[length(warned) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    expect_length(warned, 1L)
    expect_s3_class(warned[[1L]], "spicy_undefined_stat")
    expect_match(
      conditionMessage(warned[[1L]]),
      "(the residual variance is zero",
      fixed = TRUE
    )
    s <- as_structured(tl)
    shown <- spicy:::.format_structured_to_string_body(s)
    tok <- vapply(s$col_meta, `[[`, character(1), "token")
    cell <- function(token) unname(unlist(shown[1L, names(tok)[tok == token]]))
    # The means, the contrast and R2 = 1 stay; the interval, the p and the
    # effect size are undefined.
    expect_identical(cell("emmean"), c("4.00", "6.00"), info = fit)
    expect_identical(cell("delta"), "2.00", info = fit)
    expect_identical(cell("r2"), "1.00", info = fit)
    for (token in intersect(c("ci", "p", "es"), tok)) {
      expect_identical(unique(cell(token)), mark, info = fit)
    }
    expect_error(
      inline(tl, v, column = "p"),
      "undefined in the table (not estimable)",
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
  # Three groups: no contrast, and the adjusted R2 is 1 too.
  three <- data.frame(
    v = c(4, 4, 4, 6, 6, 6, 9, 9, 9),
    g = factor(rep(c("a", "b", "c"), each = 3))
  )
  expect_warning(
    tl <- table_continuous_lm(three, v, by = g, r2 = "adj_r2"),
    "(the residual variance is zero",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(inline(tl, v, column = "r2"), "1.00")
  expect_identical(inline(tl, v, column = "emmean", model = "c"), "9.00")
})

test_that("an exact linear function of a numeric `by` draws no inference", {
  skip_on_cran()
  # y = 2 + 3x: lm() fits it exactly, the t of the slope was 5.20e+16 and
  # base R warned of an "essentially perfect fit". Decided on the design
  # (y in the column space of the model matrix), with or without weights
  # and covariates.
  mark <- spicy_str("cell_undefined")
  d <- data.frame(
    x = 1:8,
    z = c(3, 1, 4, 1, 5, 9, 2, 6),
    w = c(1, 2, 1, 2, 1, 2, 1, 2)
  )
  d$y <- 2 + 3 * d$x
  d$yz <- 2 + 3 * d$x - 0.5 * d$z
  fits <- list(
    plain = function() {
      table_continuous_lm(d, y, by = x, statistic = TRUE, effect_size = "f2")
    },
    weighted = function() {
      table_continuous_lm(d, y, by = x, weights = w, statistic = TRUE)
    },
    adjusted = function() {
      table_continuous_lm(d, yz, by = x, covariates = z, effect_size = "omega2")
    }
  )
  for (fit in names(fits)) {
    warned <- list()
    tl <- withCallingHandlers(
      fits[[fit]](),
      warning = function(w) {
        warned[[length(warned) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    expect_length(warned, 1L)
    expect_s3_class(warned[[1L]], "spicy_undefined_stat")
    expect_match(
      conditionMessage(warned[[1L]]),
      "(the residual variance is zero: the outcome is an exact linear function",
      fixed = TRUE
    )
    s <- as_structured(tl)
    shown <- spicy:::.format_structured_to_string_body(s)
    tok <- vapply(s$col_meta, `[[`, character(1), "token")
    cell <- function(token) unname(unlist(shown[1L, names(tok)[tok == token]]))
    # The slope and R2 = 1 stay; the interval, the test, the p and the
    # effect size are undefined.
    expect_identical(cell("b"), "3.00", info = fit)
    expect_identical(cell("r2"), "1.00", info = fit)
    for (token in intersect(c("ci", "statistic", "p", "es"), tok)) {
      expect_identical(unique(cell(token)), mark, info = fit)
    }
  }
  long <- suppressWarnings(
    table_continuous_lm(d, y, by = x, weights = w, output = "long")
  )
  expect_equal(long$estimate, 3)
  expect_identical(long$r.squared, 1)
  expect_true(is.na(long$p.value))
  expect_true(is.na(long$test_type))
  expect_equal(long$weighted_nobs, sum(d$w))

  # Beside an outcome with a residual variance, the test column shows the
  # undefined mark; that outcome keeps its inference, unchanged.
  set.seed(1)
  d$yn <- d$y + stats::rnorm(8)
  expect_no_warning(
    tn <- table_continuous_lm(d, yn, by = x, output = "long")
  )
  ref <- summary(stats::lm(yn ~ x, data = d))$coefficients["x", ]
  expect_equal(tn$statistic, unname(ref[["t value"]]))
  expect_equal(tn$p.value, unname(ref[["Pr(>|t|)"]]))
  both <- suppressWarnings(
    table_continuous_lm(d, c(y, yn), by = x, statistic = TRUE)
  )
  s <- as_structured(both)
  shown <- spicy:::.format_structured_to_string_body(s)
  tok <- vapply(s$col_meta, `[[`, character(1), "token")
  t_col <- names(tok)[tok == "statistic"]
  expect_identical(shown[[t_col]][[1L]], mark)
  expect_false(identical(shown[[t_col]][[2L]], mark))

  # The rank test reads the outcome centered: its tolerance is relative to
  # the variation of the outcome, not to its level. Uncentered, 1000 + 3x
  # with noise of SD 1e-4 read as exact.
  d$y1000 <- 1000 + 3 * d$x
  expect_warning(
    l1 <- table_continuous_lm(d, y1000, by = x, output = "long"),
    "the outcome is an exact linear function of `by`",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(l1$p.value))
  set.seed(2)
  d$y1000n <- d$y1000 + stats::rnorm(8, sd = 1e-4)
  expect_no_warning(
    ln <- table_continuous_lm(d, y1000n, by = x, output = "long")
  )
  ref <- summary(stats::lm(y1000n ~ x, data = d))$coefficients["x", ]
  expect_equal(ln$statistic, unname(ref[["t value"]]))
  expect_equal(ln$p.value, unname(ref[["Pr(>|t|)"]]))
})

test_that("an exact fit on a categorical `by` and a covariate keeps the adjusted means", {
  skip_on_cran()
  # y = group constant + 2z: lm() fits it exactly although no group is
  # constant, so only the rank of the design shows it. The t of the
  # contrast was 1.31e+15, with base R's "essentially perfect fit" warning.
  mark <- spicy_str("cell_undefined")
  d <- data.frame(
    z = c(3, 1, 4, 1, 5, 9, 2, 6),
    w = c(1, 2, 1, 2, 1, 2, 1, 2),
    g = factor(rep(c("a", "b"), 4))
  )
  d$y <- ifelse(d$g == "a", 1, 4) + 2 * d$z
  fits <- list(
    plain = function() {
      table_continuous_lm(
        d,
        y,
        by = g,
        covariates = z,
        statistic = TRUE,
        effect_size = "f2"
      )
    },
    weighted = function() {
      table_continuous_lm(
        d,
        y,
        by = g,
        covariates = z,
        weights = w,
        statistic = TRUE
      )
    }
  )
  # The model's adjusted means at the (weighted) mean of z: 3.875, or 4.
  means <- list(plain = c("8.75", "11.75"), weighted = c("9.00", "12.00"))
  for (fit in names(fits)) {
    warned <- list()
    tl <- withCallingHandlers(
      fits[[fit]](),
      warning = function(w) {
        warned[[length(warned) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    expect_length(warned, 1L)
    expect_s3_class(warned[[1L]], "spicy_undefined_stat")
    expect_match(
      conditionMessage(warned[[1L]]),
      "exact linear function of `by` and the covariates",
      fixed = TRUE
    )
    s <- as_structured(tl)
    shown <- spicy:::.format_structured_to_string_body(s)
    tok <- vapply(s$col_meta, `[[`, character(1), "token")
    cell <- function(token) unname(unlist(shown[1L, names(tok)[tok == token]]))
    expect_identical(cell("emmean"), means[[fit]], info = fit)
    expect_identical(cell("delta"), "3.00", info = fit)
    expect_identical(cell("r2"), "1.00", info = fit)
    for (token in intersect(c("ci", "statistic", "p", "es"), tok)) {
      expect_identical(unique(cell(token)), mark, info = fit)
    }
  }
  # With a residual variance, the inference is the model's, unchanged.
  set.seed(1)
  d$yn <- d$y + stats::rnorm(8)
  expect_no_warning(
    ln <- table_continuous_lm(d, yn, by = g, covariates = z, output = "long")
  )
  ref <- summary(stats::lm(yn ~ g + z, data = d))$coefficients["gb", ]
  row <- ln[ln$estimate_type %in% "difference", ]
  expect_equal(row$statistic, unname(ref[["t value"]]))
  expect_equal(row$p.value, unname(ref[["Pr(>|t|)"]]))
})

test_that("table_continuous_lm() rejects bit64::integer64 columns", {
  skip_on_cran()
  i64 <- structure(
    rep(c(4.94e-324, 9.88e-324), 10),
    class = "integer64"
  )
  set.seed(7)
  d <- data.frame(
    y = rnorm(20),
    g = factor(rep(c("a", "b"), 10)),
    x = rnorm(20)
  )
  d$code <- i64
  expect_error(
    table_continuous_lm(d, y, by = code),
    "integer64",
    class = "spicy_invalid_data"
  )
  expect_error(
    table_continuous_lm(d, code, by = g),
    class = "spicy_invalid_data"
  )
  expect_error(
    table_continuous_lm(d, y, by = g, covariates = code),
    class = "spicy_invalid_data"
  )
  expect_error(
    table_continuous_lm(d, y, by = g, weights = code),
    class = "spicy_invalid_data"
  )
})


# Phase 3 matrix – vignettes-news:align-auto-removed and
# critic:pkgrd-broom-columns-stabilising (lot T4)

test_that("align = 'auto' is removed from table_continuous_lm", {
  skip_on_cran()
  expect_error(
    table_continuous_lm(mtcars, select = "mpg", by = "am", align = "auto"),
    class = "spicy_invalid_input"
  )
})

test_that("tidy/glance column sets are frozen (stabilizing contract)", {
  skip_if_not_installed("broom")
  out <- table_continuous_lm(mtcars, select = "mpg", by = "am")
  expect_identical(
    names(broom::tidy(out)),
    c(
      "variable",
      "label",
      "term",
      "estimate_type",
      "estimate",
      "std.error",
      "conf.low",
      "conf.high",
      "statistic",
      "p.value"
    )
  )
  expect_identical(
    names(broom::glance(out)),
    c(
      "variable",
      "label",
      "predictor_type",
      "test_type",
      "statistic",
      "df",
      "df.residual",
      "p.value",
      "r.squared",
      "adj.r.squared",
      "es_type",
      "es_value",
      "es_ci_lower",
      "es_ci_upper",
      "nobs",
      "weighted_nobs"
    )
  )
})

test_that("balanced adjustment expands logical covariates like factors (no crash)", {
  skip_on_cran()
  # Wave-2 review: a logical covariate under adjustment = "balanced"
  # crashed with base R's "contrasts can be applied only to factors" --
  # the column was frozen at its numeric mean while lm() had encoded it
  # as a two-level factor (a `<name>TRUE` dummy in fit$contrasts).
  # Balanced now expands FALSE/TRUE with equal weight, the emmeans
  # convention.
  skip_if_not_installed("emmeans")
  d <- sochealth
  d$active <- d$physical_activity == "Yes"
  out <- table_continuous_lm(
    d,
    select = wellbeing_score,
    by = education,
    covariates = c(age, active),
    adjustment = "balanced",
    output = "data.frame"
  )
  expect_s3_class(out, "data.frame")
  fit <- stats::lm(wellbeing_score ~ education + age + active, d)
  em <- summary(emmeans::emmeans(fit, ~education))
  got <- as.numeric(out[
    1L,
    c("M (Lower secondary)", "M (Upper secondary)", "M (Tertiary)")
  ])
  expect_equal(got, em$emmean, tolerance = 1e-6)
})


test_that("missing values are disclosed in the table note (decision 14)", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  d$bmi[1:57] <- NA
  d$age[5:16] <- NA
  d$sex[1:3] <- NA
  # Counted among the rows of N: the three rows missing `sex` are not. A
  # row missing several values counts once: `by`, then the covariates,
  # then the outcome.
  n_age <- sum(is.na(d$age) & !is.na(d$sex))
  n_bmi <- sum(is.na(d$bmi) & !is.na(d$sex) & !is.na(d$age))
  # Per-variable counts for outcomes AND covariates, then `by` -- the
  # same ledger wording as table_continuous(). The n column shows the
  # effect of the exclusions; the note shows the cause.
  txt <- paste(
    capture.output(print(suppressMessages(
      table_continuous_lm(
        d,
        select = bmi,
        by = sex,
        covariates = "age",
        labels = TRUE
      )
    ))),
    collapse = "\n"
  )
  # The outcome is named by its row label, and the covariate by its label
  # too, as in the "Adjusted for" line.
  expect_match(
    txt,
    sprintf(
      "Missing values removed: %d for Body mass index, %d for Age (years), 3 for Sex.",
      n_bmi,
      n_age
    ),
    fixed = TRUE
  )
  # Without the covariate, the outcome counts every row it takes out.
  relabelled <- suppressMessages(
    table_continuous_lm(d, select = bmi, by = sex, labels = c(bmi = "BMI"))
  )
  expect_match(
    attr(relabelled, "note"),
    sprintf(
      "Missing values removed: %d for BMI, 3 for sex.",
      sum(is.na(d$bmi) & !is.na(d$sex))
    ),
    fixed = TRUE
  )
  # One note, at the bottom -- not repeated.
  expect_length(
    gregexpr("Missing values removed", txt, fixed = TRUE)[[1L]],
    1L
  )

  # The disclosure travels to the rich engines with the rest of the note.
  skip_if_not_installed("tinytable")
  tt <- suppressMessages(table_continuous_lm(
    d,
    select = bmi,
    by = sex,
    covariates = "age",
    output = "tinytable"
  ))
  expect_true(any(grepl(
    "Missing values removed",
    unlist(tt@notes),
    fixed = TRUE
  )))
})

test_that("labels names the outcomes and the by variable (title, note)", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  d$sex[1:3] <- NA
  d$plain <- as.numeric(d$age)
  d$na_lab <- structure(as.numeric(d$age), label = NA_character_)
  d$empty <- structure(as.numeric(d$age), label = "")
  # The printed object: the label of `by` is a rendering attribute.
  build <- function(...) {
    suppressMessages(table_continuous_lm(
      d,
      select = c(bmi, plain, na_lab, empty),
      by = sex,
      ...
    ))
  }
  check <- function(out, by, rows) {
    expect_identical(attr(out, "group_label"), by)
    expect_identical(unique(out$label), c(rows, "plain", "na_lab", "empty"))
    # `by` closes the list of the missing values removed.
    expect_match(attr(out, "note"), sprintf("3 for %s.", by), fixed = TRUE)
  }
  check(build(), "sex", "bmi")
  # No attribute, an NA one and an empty one fall back to the name.
  check(build(labels = TRUE), "Sex", "Body mass index")
  # A name that is no variable of the table warns and is left out.
  expect_warning(
    relabeled <- build(labels = c(bmi = "BMI", sex = "Gender", nope = "X")),
    class = "spicy_unknown_name"
  )
  check(relabeled, "Gender", "BMI")
  withr::local_options(spicy.var_labels = TRUE)
  check(build(labels = c(bmi = "BMI")), "Sex", "BMI")
  check(build(labels = FALSE), "sex", "bmi")
  for (b in list(NULL, NA, c("a", "b"), list(bmi = "BMI"))) {
    expect_error(build(labels = b), class = "spicy_invalid_input")
  }
  withr::local_options(spicy.var_labels = "yes")
  expect_error(build(), class = "spicy_invalid_input")
})

test_that("var_labels() renames on the attribute base, whatever the option", {
  skip_on_cran()
  build <- function() {
    table_continuous_lm(
      sochealth,
      select = c(bmi, age),
      by = sex,
      labels = var_labels(bmi = "IMC")
    )
  }
  check <- function(out) {
    expect_identical(attr(out, "group_label"), "Sex")
    expect_identical(unique(out$label), c("IMC", "Age (years)"))
  }
  check(build())
  withr::local_options(spicy.var_labels = FALSE)
  check(build())
})

test_that("declared missing values are disclosed separately (decision 14)", {
  skip_on_cran()
  d <- data.frame(y = c(5, 6, 7, 10, 11, 12, 99, NA))
  d$y <- structure(
    d$y,
    na_values = 99,
    class = c("haven_labelled_spss", "haven_labelled", "vctrs_vctr", "double")
  )
  d$grp <- rep(c("a", "b"), 4L)
  txt <- paste(
    capture.output(print(suppressMessages(
      table_continuous_lm(d, select = y, by = grp)
    ))),
    collapse = "\n"
  )
  expect_match(txt, "Missing values removed: 1 for y.", fixed = TRUE)
  expect_match(txt, "1 for y", fixed = TRUE)
  expect_match(
    txt,
    "Declared missing values removed: 1 for y.",
    fixed = TRUE
  )
})


test_that("a table with no spanner renders one header row in tinytable / gt / flextable", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  # A numeric `by` without its interval: no spanner over any column.
  render <- function(output, ci = FALSE) {
    table_continuous_lm(sochealth, bmi, by = age, ci = ci, output = output)
  }
  tt <- render("tinytable")
  expect_equal(tt@nhead, 1)
  expect_true(all(nzchar(tt@names)))
  gt_tbl <- render("gt")
  expect_equal(nrow(gt_tbl[["_spanners"]]), 0)
  expect_true(all(nzchar(unlist(gt_tbl[["_boxhead"]]$column_label))))
  expect_equal(flextable::nrow_part(render("flextable"), "header"), 1)
  # The CI spanner still takes the second row.
  expect_equal(render("tinytable", ci = TRUE)@nhead, 2)
  expect_equal(flextable::nrow_part(render("flextable", TRUE), "header"), 2)
  # So does the mean's spanner of a categorical `by`, interval or not.
  by_sex <- function(output) {
    table_continuous_lm(sochealth, bmi, by = sex, ci = FALSE, output = output)
  }
  expect_equal(by_sex("tinytable")@nhead, 2)
  expect_equal(flextable::nrow_part(by_sex("flextable"), "header"), 2)
})

# ---- gt spanner ids survive a make.names() collision ----------------------

test_that("two `by` levels that differ only in punctuation still render", {
  skip_on_cran()
  skip_if_not_installed("gt")
  set.seed(1)
  d <- data.frame(
    y = rnorm(40),
    g = factor(rep(c("a b", "a.b"), each = 20)),
    stringsAsFactors = FALSE
  )
  # The marginal-mean columns are keyed "M (a b)" / "M (a.b)", and
  # make.names() maps BOTH to "M..a.b.". gt aborts on a duplicate
  # spanner id, so the whole table used to be unrenderable while each
  # mean was a spanner of its own; under the decked heads they share the
  # mean's spanner, and the two column ids must still part.
  g1 <- suppressWarnings(table_continuous_lm(
    d,
    select = y,
    by = g,
    output = "gt"
  ))
  html <- expect_no_error(as.character(gt::as_raw_html(g1)))
  # Both groups head their mean, each with its own label, under M.
  expect_true(grepl(">a b</th>", html, fixed = TRUE))
  expect_true(grepl(">a.b</th>", html, fixed = TRUE))

  # Same collision through a non-ASCII level.
  d2 <- d
  d2$g <- factor(rep(c("R\u00B2", "R\u00B3"), each = 20))
  expect_no_error(as.character(gt::as_raw_html(suppressWarnings(
    table_continuous_lm(d2, select = y, by = g, output = "gt")
  ))))
})

test_that("every gt spanner id in the family comes from a key", {
  skip_on_cran()
  skip_if_not_installed("gt")
  set.seed(2)
  d <- data.frame(y = rnorm(40), g = rep(c("A", "B"), 20))
  ids_at <- function(lv) {
    h <- as.character(gt::as_raw_html(
      table_continuous_lm(d, select = y, by = g, ci_level = lv, output = "gt"),
      inline_css = FALSE
    ))
    ids <- unique(unlist(regmatches(
      h,
      gregexpr('(?<=id=")[^"]*', h, perl = TRUE)
    )))
    # The id of the table itself carries the name of the session's
    # temporary folder ("spicy-gt-RtmpUrCIhz-12"), which can hold "CI".
    grep("^spn_|CI", ids[!startsWith(ids, "spicy-gt-")], value = TRUE)
  }
  # The interval spanner used to be the one id gt derived from a LABEL,
  # so it read "95% CI" and moved with `ci_level`. Every id is `spn_<key>`
  # now, and the same set comes back at a fractional coverage.
  expect_true("spn_CI" %in% ids_at(0.95))
  expect_identical(ids_at(0.975), ids_at(0.95))
  expect_false(any(grepl("%", ids_at(0.975), fixed = TRUE)))
  # The displayed label still follows the coverage.
  h <- as.character(gt::as_raw_html(
    table_continuous_lm(d, select = y, by = g, ci_level = 0.975, output = "gt")
  ))
  expect_true(grepl(">97.5% CI<", h, fixed = TRUE))
})

test_that("the lm coverage percentage follows decimal_mark (decision 27)", {
  skip_on_cran()
  set.seed(2)
  d <- data.frame(y = rnorm(40), g = rep(c("A", "B"), 20))
  tl <- table_continuous_lm(
    d,
    select = y,
    by = g,
    ci_level = 0.975,
    decimal_mark = ","
  )
  out <- paste(capture.output(print(tl)), collapse = "\n")
  # The coverage heads the bounds in the console, with the comma.
  expect_match(out, "97,5% CI ", fixed = TRUE)
  expect_false(grepl("97.5%", out, fixed = TRUE))
  s <- as_structured(tl)
  # Labels carry the comma; the frozen keys keep the period.
  labs <- unique(unlist(lapply(s$col_meta, function(m) m$ci_label)))
  expect_identical(labs, "97,5% CI")
  expect_true("97.5% CI LL" %in% names(s$col_meta))
  expect_false(any(grepl("97,5", names(s$col_meta), fixed = TRUE)))
  # The gt spanner shows the comma over the same frozen ids.
  skip_if_not_installed("gt")
  h <- as.character(gt::as_raw_html(
    table_continuous_lm(
      d,
      select = y,
      by = g,
      ci_level = 0.975,
      decimal_mark = ",",
      output = "gt"
    )
  ))
  expect_true(grepl(">97,5% CI<", h, fixed = TRUE))
  expect_false(grepl(">97.5% CI<", h, fixed = TRUE))
})

test_that(".lm_spanner_ids is stable where nothing collides", {
  skip_on_cran()
  keys <- c("Variable", "M (Female)", "M (Male)", "p", "n")
  ids <- spicy:::.lm_spanner_ids(keys)
  # Named by key: the producer and the styling site read one object.
  expect_identical(names(ids), keys)
  # Unchanged from the plain make.names() form when there is no tie.
  expect_identical(unname(ids), paste0("spn_", make.names(keys)))
  # And unique when there is one.
  tied <- spicy:::.lm_spanner_ids(c("M (a b)", "M (a.b)"))
  expect_identical(length(unique(tied)), 2L)
  expect_identical(unname(tied[1]), "spn_M..a.b.")
})

test_that(".lm_spanner_ids refuses keys that already repeat", {
  skip_on_cran()
  # `make.unique()` breaks a tie between DERIVED ids, not between the
  # keys themselves: repeated keys would name two entries the same, and
  # the by-name lookup at the styling site would hand gt one id twice --
  # the abort this helper exists to prevent. Unreachable through the
  # public surface (the keys are unique factor levels), so the guard is
  # asserted on the helper directly.
  expect_error(
    spicy:::.lm_spanner_ids(c("M (x)", "M (x)")),
    class = "spicy_internal_invariant"
  )
  expect_error(
    spicy:::.lm_spanner_ids(c("M (x)", "M (x)")),
    "M (x)",
    fixed = TRUE
  )
})

test_that("`p_value = NULL`, the family default, shows the p-value", {
  skip_on_cran()
  expect_null(formals(table_continuous_lm)$p_value)
  a <- table_continuous_lm(sochealth, select = bmi, by = sex, output = "long")
  b <- table_continuous_lm(
    sochealth,
    select = bmi,
    by = sex,
    p_value = NULL,
    output = "long"
  )
  expect_identical(a, b)
  expect_true(attr(
    table_continuous_lm(sochealth, select = bmi, by = sex, p_value = NULL),
    "show_p_value"
  ))
  expect_error(
    table_continuous_lm(sochealth, select = bmi, by = sex, p_value = NA),
    class = "spicy_invalid_input"
  )
})

test_that("`by` and the covariates named in `select` are refused; helpers skip them", {
  skip_on_cran()
  err <- expect_error(
    table_continuous_lm(sochealth, select = c(bmi, age), by = age),
    class = "spicy_invalid_input"
  )
  expect_false(inherits(err, "spicy_missing_column"))
  expect_error(
    table_continuous_lm(
      sochealth,
      select = c(bmi, wellbeing_score),
      by = sex,
      covariates = wellbeing_score
    ),
    class = "spicy_invalid_input"
  )
  out <- table_continuous_lm(
    sochealth,
    select = c(bmi, wellbeing_score, age),
    by = sex,
    covariates = income,
    output = "long"
  )
  expect_setequal(unique(out$variable), c("bmi", "wellbeing_score", "age"))
  out <- table_continuous_lm(
    sochealth,
    select = tidyselect::where(is.numeric),
    by = age,
    covariates = income,
    output = "long"
  )
  expect_false(any(c("age", "income") %in% out$variable))
})

test_that("a logical `effect_size` is refused with the measures to use", {
  skip_on_cran()
  err <- expect_error(
    table_continuous_lm(sochealth, select = bmi, by = sex, effect_size = TRUE),
    class = "spicy_defunct"
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "\"f2\"", fixed = TRUE)
})

# ---- no data in a level of `by` (lot N, R1) ----------------------------------

# wellbeing_score not asked in Tertiary, and missing for three other rows.
.tclm_nodata <- function() {
  d <- as.data.frame(sochealth)
  d$wellbeing_score[d$education == "Tertiary"] <- NA
  d$wellbeing_score[which(d$education != "Tertiary")[1:3]] <- NA
  d
}

test_that("an outcome with no data in a level is fit on the other levels", {
  skip_on_cran()
  d <- .tclm_nodata()
  # Before lot N this call failed in the wide frame ("attempt to select
  # less than one element"): the outcome's rows lacked the level.
  x <- table_continuous_lm(d, select = c(bmi, wellbeing_score), by = education)
  mark <- spicy:::spicy_str("cell_undefined")
  df <- as.data.frame(x)
  well <- df$variable == "wellbeing_score"
  expect_true(is.na(df[well, "M (Tertiary)"]))
  expect_false(is.na(df[!well, "M (Tertiary)"]))
  # The test compares the two levels with data: the lm on that subset.
  sub <- d[d$education != "Tertiary", ]
  sub$education <- droplevels(sub$education)
  ref <- stats::anova(stats::lm(wellbeing_score ~ education, data = sub))
  expect_equal(df$p[well], ref[["Pr(>F)"]][[1L]], tolerance = 1e-10)
  expect_equal(df$n[well], sum(!is.na(sub$wellbeing_score)))
  # The long output keeps the level, with no estimate, and the outcome's
  # test on its first row.
  long <- table_continuous_lm(
    d,
    select = c(bmi, wellbeing_score),
    by = education,
    output = "long"
  )
  w <- long[long$variable == "wellbeing_score", ]
  expect_identical(
    w$level,
    c("Lower secondary", "Upper secondary", "Tertiary")
  )
  expect_true(is.na(w$emmean[[3L]]))
  expect_identical(w$test_type[[1L]], "F")
  expect_equal(w$df[[1L]], 1)
  # The console and the typed view show the undefined mark in that cell.
  st <- as_structured(x)
  expect_identical(st$cell_status[["M (Tertiary)"]], c("", "undefined"))
  expect_identical(st$col_meta[["M (Tertiary)"]]$display_cells[[2L]], mark)
  withr::local_options(width = 200)
  printed <- capture.output(print(x))
  well_line <- printed[startsWith(trimws(printed), "wellbeing_score")]
  expect_match(well_line, mark, fixed = TRUE)
  # The rows of that level are not missing values; the note says why the
  # cell is empty, then names the test.
  expect_identical(
    attr(x, "note"),
    paste(
      nb(
        "Note. N = 1200: Lower secondary (n = 261), Upper secondary (n = 539),"
      ),
      nb("Tertiary (n = 400)."),
      "Missing values removed: 12 for bmi, 3 for wellbeing_score.",
      "No data for wellbeing_score in Tertiary.",
      "P-values: F-test from the linear model."
    )
  )
  withr::local_options(spicy.language = "fr")
  fr <- attr(
    table_continuous_lm(d, select = c(bmi, wellbeing_score), by = education),
    "note"
  )
  expect_match(fr, "Aucune donn", fixed = TRUE)
  expect_match(fr, "pour wellbeing_score dans Tertiary.", fixed = TRUE)
})

test_that("an outcome with data in one level only keeps the mean of that level", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  d$wellbeing_score[d$sex == "Male"] <- NA
  # A question not asked in a group is ordinary data: the note says why
  # nothing is compared, and no warning repeats it.
  expect_no_warning(
    x <- table_continuous_lm(d, select = c(bmi, wellbeing_score), by = sex),
    class = "spicy_undefined_stat"
  )
  fem <- d$wellbeing_score[d$sex == "Female"]
  fem <- fem[!is.na(fem)]
  df <- as.data.frame(x)
  well <- df$variable == "wellbeing_score"
  # The level with data keeps its mean and the outcome its n. Before, the
  # whole row was undefined, the mean of Female included.
  expect_equal(df[well, "M (Female)"], mean(fem), tolerance = 1e-12)
  expect_equal(df$n[well], length(fem))
  # Undefined: the level without data, the contrast that involves it, the
  # test that did not run and the fit of a comparison.
  st <- as_structured(x)
  defined <- c("M (Female)", "n")
  for (nm in names(st$col_meta)) {
    # A column with no status at all carries none.
    status <- st$cell_status[[nm]] %||% c("", "")
    expect_identical(
      status,
      c("", if (nm %in% defined) "" else "undefined"),
      info = nm
    )
  }
  expect_true(is.na(st$body$p[[2L]]))
  # The mean is the model's: an intercept-only lm on the level, its
  # standard error and interval with it.
  long <- table_continuous_lm(
    d,
    select = wellbeing_score,
    by = sex,
    output = "long"
  )
  ref <- summary(stats::lm(fem ~ 1))$coefficients
  expect_equal(long$emmean[[1L]], ref[1L, "Estimate"], tolerance = 1e-12)
  expect_equal(long$emmean_se[[1L]], ref[1L, "Std. Error"], tolerance = 1e-12)
  expect_true(is.na(long$emmean[[2L]]))
  expect_true(all(is.na(long$estimate)) && all(is.na(long$p.value)))
  expect_identical(long$nobs, rep(length(fem), 2L))
  # Under covariates the mean is adjusted as that of any level: the
  # prediction averaged over the covariates of the level (proportional).
  adj <- table_continuous_lm(
    d,
    select = wellbeing_score,
    by = sex,
    covariates = age,
    output = "long"
  )
  sub <- d[d$sex == "Female" & !is.na(d$wellbeing_score) & !is.na(d$age), ]
  fit <- stats::lm(wellbeing_score ~ age, data = sub)
  pr <- stats::predict(
    fit,
    newdata = data.frame(age = mean(sub$age)),
    se.fit = TRUE
  )
  expect_equal(adj$emmean[[1L]], unname(pr$fit), tolerance = 1e-10)
  expect_equal(adj$emmean_se[[1L]], unname(pr$se.fit), tolerance = 1e-10)
  # Only the test that ran is named, after its one p-value.
  expect_identical(
    attr(x, "note"),
    paste(
      nb("Note. N = 1200: Female (n = 620), Male (n = 580)."),
      "Missing values removed: 12 for bmi.",
      "No data for wellbeing_score in Male.",
      "P-value: t-test from the linear model.",
      nb("\u0394 = Male \u2212 Female."),
      nb("CI = confidence interval; LL = lower limit; UL = upper limit.")
    )
  )
  glanced <- broom::glance(x)
  expect_true(is.na(glanced$p.value[glanced$variable == "wellbeing_score"]))
})

test_that("tidy() keeps a level with no data as a row with NA", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .tclm_nodata()
  x <- table_continuous_lm(d, select = c(bmi, wellbeing_score), by = education)
  well <- broom::tidy(x)
  well <- well[well$variable == "wellbeing_score", ]
  # One row per level, as the long output and the typed view have them.
  expect_identical(
    well$term,
    c("Lower secondary", "Upper secondary", "Tertiary")
  )
  expect_identical(well$estimate_type, rep("emmean", 3L))
  expect_false(anyNA(well$estimate[1:2]))
  expect_true(is.na(well$estimate[[3L]]))
  expect_true(is.na(well$std.error[[3L]]))
  expect_true(is.na(well$conf.low[[3L]]))
  # An outcome with data in one level only: both levels stay, the one
  # with no data NA, and no contrast row.
  d2 <- as.data.frame(sochealth)
  d2$wellbeing_score[d2$sex == "Male"] <- NA
  td2 <- broom::tidy(
    table_continuous_lm(d2, select = c(bmi, wellbeing_score), by = sex)
  )
  w2 <- td2[td2$variable == "wellbeing_score", ]
  expect_identical(w2$term, c("Female", "Male"))
  expect_identical(is.na(w2$estimate), c(FALSE, TRUE))
  expect_identical(
    td2$estimate_type[td2$variable == "bmi"],
    c("emmean", "emmean", "difference")
  )
  # A numeric `by` has no level rows: its slope only.
  td3 <- broom::tidy(table_continuous_lm(d2, select = bmi, by = age))
  expect_identical(td3$estimate_type, "slope")
})

test_that("the outcomes with no data in the same levels share one sentence", {
  skip_on_cran()
  d <- .tclm_nodata()
  d$wb2 <- d$wellbeing_score
  note <- attr(
    table_continuous_lm(
      d,
      select = c(wellbeing_score, bmi, wb2),
      by = education
    ),
    "note"
  )
  expect_match(
    note,
    "No data for wellbeing_score and wb2 in Tertiary.",
    fixed = TRUE
  )
  expect_identical(lengths(gregexpr("No data for", note, fixed = TRUE)), 1L)
})

test_that("a first level without data hands the reference to the next one", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  d$wellbeing_score[d$education == "Lower secondary"] <- NA
  long <- table_continuous_lm(
    d,
    select = wellbeing_score,
    by = education,
    output = "long"
  )
  expect_identical(
    long$level,
    c("Lower secondary", "Upper secondary", "Tertiary")
  )
  expect_identical(unique(long$reference), "Upper secondary")
  expect_true(is.na(long$emmean[[1L]]))
  # The outcome's statistics stay on the first row of its block.
  expect_identical(long$test_type[[1L]], "F")
  expect_false(is.na(long$r.squared[[1L]]))
  expect_equal(
    broom::glance(table_continuous_lm(
      d,
      select = wellbeing_score,
      by = education
    ))$p.value,
    long$p.value[[1L]]
  )
})

test_that("a level a covariate empties for one outcome keeps the blocks aligned", {
  skip_on_cran()
  # wellbeing_score is observed in Tertiary only where age is missing: its
  # model cannot reach the level, which still has data, so the cell is
  # undefined (the mark, with no no-data sentence) and the columns stay
  # aligned.
  d <- as.data.frame(sochealth)
  tert <- which(d$education == "Tertiary")
  d$age[tert[1:5]] <- NA
  d$wellbeing_score[tert[-(1:5)]] <- NA
  x <- table_continuous_lm(
    d,
    select = c(bmi, wellbeing_score),
    by = education,
    covariates = age
  )
  df <- as.data.frame(x)
  expect_true(is.na(df[df$variable == "wellbeing_score", "M (Tertiary)"]))
  expect_identical(
    as_structured(x)$cell_status[["M (Tertiary)"]],
    c("", "undefined")
  )
  expect_false(grepl("No data", attr(x, "note"), fixed = TRUE))
})

# ---- the note: one paragraph, the test named, the weights (lot N) ---------

test_that("the note names the test behind the p-values", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  note_of <- function(...) {
    attr(table_continuous_lm(d, select = c(bmi, wellbeing_score), ...), "note")
  }
  # A contrast or a slope shows its interval, which the note defines last.
  # A contrast is headed by its glyph alone: the order of its subtraction
  # follows the test.
  ci_defs <- nb("CI = confidence interval; LL = lower limit; UL = upper limit.")
  delta <- nb("\u0394 = Male \u2212 Female.")
  n_sex <- nb("Note. N = 1200: Female (n = 620), Male (n = 580).")
  n_edu <- nb(paste(
    "Note. N = 1200: Lower secondary (n = 261), Upper secondary (n = 539),",
    "Tertiary (n = 400)."
  ))
  expect_identical(
    note_of(by = sex),
    paste(
      n_sex,
      "Missing values removed: 12 for bmi.",
      "P-values: t-test from the linear model.",
      delta,
      ci_defs
    )
  )
  expect_identical(
    note_of(by = education),
    paste(
      n_edu,
      "Missing values removed: 12 for bmi.",
      "P-values: F-test from the linear model."
    )
  )
  # The slope of a numeric `by` takes the same lead: the p column is the
  # product of its test too.
  expect_identical(
    note_of(by = age),
    paste(
      nb("Note. N = 1200."),
      "Missing values removed: 12 for bmi.",
      "P-values: t-test from the linear model.",
      ci_defs
    )
  )
  # One outcome, one p-value: the singular.
  expect_identical(
    attr(table_continuous_lm(d, select = wellbeing_score, by = age), "note"),
    paste(nb("Note. N = 1200. P-value: t-test from the linear model."), ci_defs)
  )
  # The asymptotic test of a resampling variance, before the estimator.
  small <- d[1:120, ]
  expect_match(
    attr(
      table_continuous_lm(
        small,
        select = wellbeing_score,
        by = education,
        vcov = "jackknife"
      ),
      "note"
    ),
    paste(
      "P-value: Wald chi-squared test from the linear model.",
      "Std. errors: jackknife."
    ),
    fixed = TRUE
  )
  # No p-value, no test named; the order of the difference stays.
  expect_identical(
    note_of(by = sex, p_value = FALSE),
    paste(n_sex, "Missing values removed: 12 for bmi.", delta, ci_defs)
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    note_of(by = education),
    nb("(n = 400). Valeurs manquantes retir"),
    fixed = TRUE
  )
  expect_match(note_of(by = education), nb(". Valeurs p"), fixed = TRUE)
  expect_match(note_of(by = education), "test F issu du mod", fixed = TRUE)
  expect_true(startsWith(
    attr(table_continuous_lm(d, select = wellbeing_score, by = age), "note"),
    nb("Note. N = 1200. Valeur p")
  ))
})

test_that("a statistic shown without its p-value names its test: group comparison or slope test", {
  skip_on_cran()
  set.seed(11)
  d <- data.frame(
    y = rnorm(90),
    g2 = factor(rep(c("a", "b"), 45)),
    g3 = factor(rep(c("a", "b", "c"), 30)),
    x = rnorm(90)
  )
  note_of <- function(...) {
    attr(table_continuous_lm(d, select = y, ci = FALSE, ...), "note")
  }
  # The sample size opens every note (decision (c) of the ADR of
  # 2026-10-28); the sentence under test follows it.
  n3 <- nb("Note. N = 90: a (n = 30), b (n = 30), c (n = 30).")
  n2 <- nb("Note. N = 90: a (n = 45), b (n = 45).")
  nx <- nb("Note. N = 90.")
  expect_identical(
    note_of(by = g3, p_value = FALSE, statistic = TRUE),
    paste(n3, "Group comparison: F-test from the linear model.")
  )
  expect_identical(
    note_of(by = g2, p_value = FALSE, statistic = TRUE),
    paste(
      n2,
      nb("Group comparison: t-test from the linear model. \u0394 = b \u2212 a.")
    )
  )
  # The slope of a numeric `by` compares no groups.
  expect_identical(
    note_of(by = x, p_value = FALSE, statistic = TRUE),
    paste(nx, "Slope test: t-test from the linear model.")
  )
  # The p-value shown leads the sentence, for a slope too; neither shown,
  # no test named.
  expect_identical(
    note_of(by = g3, statistic = TRUE),
    paste(n3, "P-value: F-test from the linear model.")
  )
  expect_identical(
    note_of(by = x, statistic = TRUE),
    paste(nx, "P-value: t-test from the linear model.")
  )
  expect_identical(note_of(by = g3, p_value = FALSE), n3)
  expect_identical(note_of(by = x, p_value = FALSE), nx)
  withr::local_options(spicy.language = "fr")
  expect_identical(
    note_of(by = x, p_value = FALSE, statistic = TRUE),
    paste(
      nx,
      "Test de la pente\u00A0: test t issu du mod\u00E8le lin\u00E9aire."
    )
  )
  n3_fr <- nb("Note. N = 90\u00A0: a (n = 30), b (n = 30), c (n = 30).")
  expect_identical(
    note_of(by = g3, p_value = FALSE, statistic = TRUE),
    paste(
      n3_fr,
      "Comparaison des groupes\u00A0: test F issu du mod\u00E8le lin\u00E9aire."
    )
  )
  expect_identical(
    note_of(by = g3, statistic = TRUE),
    paste(
      n3_fr,
      nb("Valeur p\u00A0: test F issu du mod\u00E8le lin\u00E9aire.")
    )
  )
  expect_identical(note_of(by = g3, p_value = FALSE), n3_fr)
})

test_that("outcomes tested differently are each named with their test", {
  skip_on_cran()
  x <- data.frame(
    variable = c("a", "a", "b", "b"),
    label = c("Alpha", "Alpha", "Beta", "Beta"),
    predictor_type = "categorical",
    level = c("l1", "l2", "l1", "l2"),
    estimate = c(NA, 1, NA, NA),
    test_type = c("F", "t", "F", NA),
    p.value = c(NA, 0.01, 0.2, NA)
  )
  expect_identical(
    spicy:::.tclm_test_note(x),
    paste(
      "P-values: t-test from the linear model (Alpha);",
      "F-test from the linear model (Beta)."
    )
  )
  # The statistics shown without their p-values: the group comparison.
  expect_identical(
    spicy:::.tclm_test_note(x, p_shown = FALSE),
    paste(
      "Group comparison: t-test from the linear model (Alpha);",
      "F-test from the linear model (Beta)."
    )
  )
  # The lead counts the p-values shown, read on the row each outcome is
  # tested on: one left, the singular.
  x$p.value[[3L]] <- NA
  expect_match(spicy:::.tclm_test_note(x), "^P-value: ")
  x$test_type <- NA_character_
  expect_null(spicy:::.tclm_test_note(x))
})

test_that("the weights are named, and the note is one paragraph", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  x <- table_continuous_lm(
    d,
    select = c(bmi, wellbeing_score),
    by = sex,
    covariates = age,
    weights = weight,
    vcov = "HC3"
  )
  note <- attr(x, "note")
  expect_false(grepl("\n", note, fixed = TRUE))
  expect_identical(
    note,
    paste(
      nb("Note. N = 1200 (unweighted): Female (n = 620), Male (n = 580)."),
      "Statistics weighted by weight.",
      "Adjusted for age (proportional).",
      "Missing values removed: 12 for bmi.",
      "P-values: t-test from the linear model.",
      "Std. errors: heteroskedasticity-robust (HC3).",
      nb("\u0394 = Male \u2212 Female."),
      nb("CI = confidence interval; LL = lower limit; UL = upper limit.")
    )
  )
  # Printed as built, on one line.
  printed <- capture.output(print(x))
  expect_true(note %in% printed)
  # Weights given as a vector have no name to give.
  w <- d$weight
  expect_match(
    attr(
      suppressWarnings(
        table_continuous_lm(d, select = bmi, by = sex, weights = w)
      ),
      "note"
    ),
    nb("(n = 580). Statistics weighted by"),
    fixed = TRUE
  )
})

test_that("the default object stores the title it prints", {
  x <- table_continuous_lm(sochealth, select = bmi, by = sex, labels = TRUE)
  expect_identical(attr(x, "title"), "Continuous outcomes by Sex")
  expect_identical(capture.output(print(x))[[1L]], attr(x, "title"))
  # Stored when built, like the note: a later language does not move it.
  withr::local_options(spicy.language = "fr")
  fr <- table_continuous_lm(sochealth, select = bmi, by = sex)
  expect_identical(
    attr(fr, "title"),
    spicy:::spicy_fmt("title_continuous_lm_by", "sex")
  )
  expect_identical(capture.output(print(fr))[[1L]], attr(fr, "title"))
})

test_that("the Word header merges the spanners and no empty cell", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  table_continuous_lm(
    sochealth,
    select = c(bmi, wellbeing_score),
    by = sex,
    covariates = age,
    output = "word",
    word_path = path
  )
  s <- officer::docx_summary(officer::read_docx(path))
  hd <- s[s$content_type == "table cell" & s$is_header, ]
  # The mean spans its two groups, the CI its two limits.
  top <- hd[hd$row_id == 1L, ]
  expect_identical(as.integer(top$col_span[top$text == "M"]), 2L)
  expect_identical(as.integer(top$col_span[top$text == "95% CI"]), 2L)
  # The empty cells of the second row never span (no `gridSpan`).
  bot <- hd[hd$row_id == 2L, ]
  expect_identical(nrow(bot), 9L)
  expect_true(all(bot$col_span[bot$text == ""] == 1L))
})

test_that("the missing values removed of an outcome are counted among the rows of N", {
  skip_on_cran()
  # A row missing `by` leaves N before the outcome's own missing values
  # are counted, and is not counted again: N less the count is the n.
  set.seed(101)
  d <- data.frame(g = sample(c("a", "b"), 60, TRUE), y = rnorm(60))
  d$g[1:3] <- NA
  d$y[c(1, 2, 10, 11)] <- NA
  x <- table_continuous_lm(d, y, by = g)
  note <- attr(x, "note")
  n_all <- as.integer(sub("^Note\\. N.=.([0-9]+):.*$", "\\1", note))
  n_out <- as.integer(sub("^.*removed: ([0-9]+) for y.*$", "\\1", note))
  expect_identical(n_out, 2L)
  expect_equal(n_all - n_out, as.data.frame(x)$n)
  expect_match(note, "2 for y, 3 for g.", fixed = TRUE)
})

test_that("a row is counted once, for the first variable that takes it out", {
  skip_on_cran()
  # A missing or zero weight, then `by`, then each covariate in the order
  # of the call, then each outcome among the rows complete on all of
  # them: N less the counts of the covariates and of an outcome is the n
  # of its model.
  set.seed(5)
  d <- data.frame(
    y1 = rnorm(60),
    y2 = rnorm(60),
    c1 = rnorm(60),
    c2 = rnorm(60),
    g = factor(sample(c("a", "b"), 60, TRUE)),
    w = runif(60, 0.5, 2)
  )
  d$y1[1:4] <- NA
  d$y2[c(5, 6, 7, 30)] <- NA
  d$c1[c(3, 4, 10, 11)] <- NA
  d$c2[c(5, 10, 12)] <- NA
  d$g[c(20, 21)] <- NA
  count_of <- function(note, v) {
    as.integer(sub(paste0("^.* ([0-9]+) for ", v, "[,.].*$"), "\\1", note))
  }
  check <- function(x, n_all, removed) {
    note <- attr(x, "note")
    expect_match(
      note,
      paste0("Missing values removed: ", removed, "."),
      fixed = TRUE
    )
    df <- as.data.frame(x)
    n_model <- stats::setNames(df$n, df$variable)
    covs <- count_of(note, "c1") + count_of(note, "c2")
    for (y in c("y1", "y2")) {
      expect_equal(n_all - covs - count_of(note, y), n_model[[y]])
    }
  }
  x <- table_continuous_lm(d, c(y1, y2), by = g, covariates = c(c1, c2))
  expect_match(attr(x, "note"), nb("N = 58:"), fixed = TRUE)
  check(x, 58L, "2 for y1, 3 for y2, 4 for c1, 2 for c2, 2 for g")
  # A missing weight (rows 3 and 21) and a zero weight (row 50) take their
  # rows out first: row 3 is no longer counted for c1, row 21 for g.
  d$w[c(3, 21)] <- NA
  d$w[50] <- 0
  x <- table_continuous_lm(
    d,
    c(y1, y2),
    by = g,
    covariates = c(c1, c2),
    weights = w
  )
  expect_match(attr(x, "note"), nb("N = 56 (unweighted):"), fixed = TRUE)
  check(x, 56L, "2 for y1, 3 for y2, 3 for c1, 2 for c2, 1 for g")
})

# ---- p_adjust ---------------------------------------------------------------

test_that("p_adjust adjusts the one test of each outcome, together", {
  skip_on_cran()
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$am <- factor(d$am)
  one_p <- function(x) {
    c(tapply(x$p.value, x$variable, function(p) p[!is.na(p)][1])[
      unique(x$variable)
    ])
  }
  # A factor of three levels (one global test per outcome) and of two
  # (the test repeated on the row of the difference).
  for (by in c("cyl", "am")) {
    raw <- table_continuous_lm(
      d,
      c(mpg, hp, qsec),
      by = all_of(by),
      output = "long"
    )
    expect_length(one_p(raw), 3L)
    for (method in c("holm", "BH", "bonferroni")) {
      adj <- table_continuous_lm(
        d,
        c(mpg, hp, qsec),
        by = all_of(by),
        p_adjust = method,
        output = "long"
      )
      expect_equal(
        unname(one_p(adj)),
        stats::p.adjust(unname(one_p(raw)), method = method)
      )
      expect_equal(adj$p_unadjusted, raw$p.value)
      expect_identical(
        names(adj)[match("p.value", names(adj)) + 1L],
        "p_unadjusted"
      )
    }
  }
})

test_that("p_adjust: the displayed p, the object, tidy() and the note agree", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- mtcars
  d$am <- factor(d$am)
  raw <- table_continuous_lm(d, c(mpg, hp, qsec), by = am, output = "long")
  raw_p <- raw$p.value[!is.na(raw$p.value) & raw$level == "0"]
  tbl <- table_continuous_lm(d, c(mpg, hp, qsec), by = am, p_adjust = "holm")

  s <- as_structured(tbl)
  meta <- s$col_meta$p
  tested <- !is.na(s$body$p)
  expect_gt(sum(tested), 0L)
  expect_equal(s$body$p[tested], stats::p.adjust(raw_p, method = "holm"))
  expect_equal(meta$p_unadjusted[tested], raw_p)
  expect_identical(meta$p_adjust, "holm")
  expect_identical(meta$p_adjust_m, 3L)

  td <- broom::tidy(tbl)
  diffs <- td[td$estimate_type == "difference", ]
  expect_gt(nrow(diffs), 0L)
  expect_equal(diffs$p_unadjusted, raw_p)
  expect_equal(diffs$p.value, stats::p.adjust(raw_p, method = "holm"))
  expect_true(all(is.na(td$p_unadjusted[td$estimate_type == "emmean"])))
  # Without p_adjust, tidy() keeps its schema.
  plain <- broom::tidy(table_continuous_lm(d, mpg, by = am))
  expect_false("p_unadjusted" %in% names(plain))

  expect_match(
    attr(tbl, "note"),
    "P-values: t-test from the linear model. Adjusted for 3 tests (Holm method).",
    fixed = TRUE
  )
  one <- table_continuous_lm(d, mpg, by = am, p_adjust = "BH")
  expect_match(
    attr(one, "note"),
    "Adjusted for 1 test (Benjamini-Hochberg method).",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  fr <- table_continuous_lm(d, c(mpg, hp), by = am, p_adjust = "holm")
  expect_match(
    attr(fr, "note"),
    "Ajustées pour 2 tests (méthode de Holm).",
    fixed = TRUE
  )
})

test_that("p_adjust: glance() gives the raw p, tidy() only on a tested row", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  raw <- broom::glance(table_continuous_lm(d, c(mpg, hp), by = cyl))$p.value
  expect_length(raw, 2L)
  tbl <- table_continuous_lm(d, c(mpg, hp), by = cyl, p_adjust = "holm")
  gl <- broom::glance(tbl)
  expect_equal(gl$p_unadjusted, raw)
  expect_equal(gl$p.value, stats::p.adjust(raw, method = "holm"))
  expect_identical(
    names(gl)[match("p.value", names(gl)) + 1L],
    "p_unadjusted"
  )
  # A `by` of three levels: the global test has no row in tidy(), which
  # gains no empty column.
  expect_false("p_unadjusted" %in% names(broom::tidy(tbl)))
  # Without p_adjust, glance() keeps its schema.
  expect_false(
    "p_unadjusted" %in%
      names(broom::glance(table_continuous_lm(d, mpg, by = cyl)))
  )
})

test_that("p_adjust needs the p-value column and a known method", {
  skip_on_cran()
  d <- mtcars
  d$am <- factor(d$am)
  expect_error(
    table_continuous_lm(d, mpg, by = am, p_value = FALSE, p_adjust = "holm"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_continuous_lm(d, mpg, by = am, p_adjust = "tukey"),
    class = "spicy_invalid_input"
  )
  # p_value = FALSE without an adjustment stays valid.
  expect_no_error(table_continuous_lm(d, mpg, by = am, p_value = FALSE))
})
