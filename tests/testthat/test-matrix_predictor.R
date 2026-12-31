# A predictor the data hold as a matrix. The reference is a twin model: on the
# vector that a matrix of one column holds, as that of scale(), or on the
# columns as variables, named as their coefficients. Same coefficients, so the
# same rows, standard errors included.

mp_rows <- function(fit, show = c("b", "se", "ame", "ame_se"), ...) {
  tab <- as.data.frame(table_regression(
    fit,
    show_columns = show,
    output = "long",
    ...
  ))
  # On the row of the coefficient: the same block, and the same place in it.
  block <- paste(tab$factor_term, tab$factor_level)
  tab$on_row <- block == block[match(tab$term, tab$term)]
  keep <- c(
    "term",
    "outcome_level",
    "estimate_type",
    "on_row",
    "estimate",
    "std.error",
    "df"
  )
  # A long table has the coefficients whatever is shown.
  shown <- "b" %in% show | tab$estimate_type != "B"
  rows <- tab[
    shown & !tab$is_reference %in% TRUE,
    intersect(keep, names(tab))
  ]
  rownames(rows) <- NULL
  rows
}

# The rows of `fit` are those of `twin`, those of `type` included and none
# empty. The table of `fit` gives no warning. `se`: the tolerance on the
# standard errors.
mp_expect_twin <- function(fit, twin, type = "ame", se = 1e-6, ...) {
  force(fit)
  want <- mp_rows(twin, ...)
  expect_gt(sum(want$estimate_type == type), 0L)
  expect_true(all(is.finite(want$estimate)))
  got <- expect_no_warning_except_deprecated(mp_rows(fit, ...))
  expect_equal(got$std.error, want$std.error, tolerance = se)
  got$std.error <- want$std.error <- NULL
  expect_equal(got, want, tolerance = 1e-6)
}

# `d` with its column `x` as scale() gives it, and as a vector.
mp_scaled <- function(d, ...) {
  matrix <- vector <- d
  matrix$x <- scale(d$x, ...)
  vector$x <- as.numeric(matrix$x)
  list(matrix = matrix, vector = vector)
}

for (id in c(
  "lm",
  "glm_logit",
  "polr",
  "clm",
  "multinom",
  "svyolr",
  "vglm_ordinal",
  "lmrob",
  "glmrob",
  "lm_robust",
  "feols_nofe",
  "glmmTMB",
  "ols",
  "lrm_ordinal",
  "rms_Glm_logit"
)) {
  local({
    id <- id
    test_that(paste("a scale() column is read as its vector:", id), {
      skip_on_cran()
      skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
      # Skips a class whose package is missing.
      .class_fixture(id)
      d <- mp_scaled(.class_fixture_data())
      fit <- .CLASS_FIXTURES[[id]]$fit
      mp_expect_twin(fit(d$matrix), fit(d$vector))
    })
  })
}

test_that("a scale() column is read as its vector: gam and bam", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("mgcv")
  # The data of a gam are found where its table is called.
  d <- mp_scaled(.class_fixture_data())
  dm <- d$matrix
  dv <- d$vector
  mp_expect_twin(
    mgcv::gam(y ~ x + s(z) + g, data = dm),
    mgcv::gam(y ~ x + s(z) + g, data = dv)
  )
  mp_expect_twin(
    mgcv::bam(cnt ~ x + s(z), family = poisson, data = dm),
    mgcv::bam(cnt ~ x + s(z), family = poisson, data = dv)
  )
  # The offset becomes a term of the formula, after the predictors.
  mp_expect_twin(
    mgcv::gam(cnt ~ x + g, family = poisson, data = dm, offset = log(w)),
    mgcv::gam(cnt ~ x + g, family = poisson, data = dv, offset = log(w))
  )
})

test_that("the slope of a transformed scale() column has the step of its vector", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("MASS")
  # log() bends within the default step at the small values of `x`.
  d <- .class_fixture_data()
  d$x <- exp(2.5 * d$x)
  d <- mp_scaled(d, center = FALSE)
  mp_expect_twin(lm(y ~ log(x) + g, d$matrix), lm(y ~ log(x) + g, d$vector))
  mp_expect_twin(
    MASS::polr(ord ~ log(x) + g, d$matrix, Hess = TRUE),
    MASS::polr(ord ~ log(x) + g, d$vector, Hess = TRUE)
  )
})

test_that("a term read off all the rows of a scale() column is held", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  # The first row and one row in two have the minimum of the whole column.
  d <- .class_fixture_data()
  d <- mp_scaled(d[order(d$x), ])
  f <- yb ~ I((x - min(x))^2) + z
  mp_expect_twin(glm(f, binomial, d$matrix), glm(f, binomial, d$vector))
})

test_that("the standardized coefficient of a scale() column is that of its vector", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  # Centered alone: its standard deviation is not 1.
  d <- .class_fixture_data()
  d$x <- 8 * d$x
  d <- mp_scaled(d, scale = FALSE)
  beta <- function(fit, twin) {
    mp_expect_twin(
      fit,
      twin,
      type = "beta",
      show = c("b", "beta"),
      standardized = "refit"
    )
  }
  beta(lm(y ~ x + g, d$matrix), lm(y ~ x + g, d$vector))
  beta(glm(yb ~ x + g, binomial, d$matrix), glm(yb ~ x + g, binomial, d$vector))
  beta(
    lme4::lmer(y ~ x + (1 | g), d$matrix),
    lme4::lmer(y ~ x + (1 | g), d$vector)
  )
})

test_that("the survival estimands of a scale() column are those of its vector", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- mp_scaled(.class_fixture_data())
  f <- survival::Surv(time, status) ~ x + g
  rmst <- function(fit) {
    withr::with_seed(
      1,
      mp_rows(fit, show = c("b", "rmst", "rmst_se"), tau = 1, boot_n = 20)
    )
  }
  want <- rmst(survival::coxph(f, d$vector))
  expect_gt(sum(want$estimate_type == "rmst"), 0L)
  expect_equal(rmst(survival::coxph(f, d$matrix)), want, tolerance = 1e-6)
})

# ---- Several columns -------------------------------------------------------

# The data of the fixtures with a slope of `x` and of `inst` for each group:
# no random slope has a variance of 0.
mp_slopes <- function() {
  d <- .class_fixture_data()
  d$y <- d$y +
    c(-1, 1, 0, 1, -1, 0)[d$g] * d$x +
    c(1, 1, -1, -1, 0, 0)[d$g] * d$inst
  d
}

# `d` with the matrix `x` of columns `a` and `b`, and with the variables `xa`
# and `xb`.
mp_two <- function(d) {
  matrix <- vector <- d
  matrix$x <- cbind(a = d$x, b = d$inst)
  vector$x <- NULL
  vector$xa <- d$x
  vector$xb <- d$inst
  list(matrix = matrix, vector = vector)
}

# The function `fit` with `xa + xb` in place of `x`.
mp_by_columns <- function(fit) {
  body(fit) <- do.call(substitute, list(body(fit), list(x = quote(xa + xb))))
  fit
}

# marginaleffects takes the standard error of an lm or a glm from its
# derivatives, and that of a model with a matrix from finite differences: 9e-5
# apart at most.
MP_SE <- 3e-3

for (id in c(
  "lm",
  "glm_logit",
  "polr",
  "clm",
  "multinom",
  "mblogit",
  "svyolr",
  "svyglm_quasibinomial",
  "vglm_ordinal",
  "lmrob",
  "lm_robust",
  "feols_nofe",
  "lmer",
  "glmmTMB",
  "ols",
  "lrm",
  "rms_Glm"
)) {
  local({
    id <- id
    test_that(
      paste("the columns of a matrix have the rows of variables:", id),
      {
        skip_on_cran()
        skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
        .class_fixture(id)
        d <- mp_two(.class_fixture_data())
        fit <- .CLASS_FIXTURES[[id]]$fit
        mp_expect_twin(fit(d$matrix), mp_by_columns(fit)(d$vector), se = MP_SE)
      }
    )
  })
}

test_that("the columns of a matrix have the rows of variables: gam", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("mgcv")
  d <- mp_two(.class_fixture_data())
  dm <- d$matrix
  dv <- d$vector
  mp_expect_twin(
    mgcv::gam(yb ~ x + s(z) + g, binomial, dm),
    mgcv::gam(yb ~ xa + xb + s(z) + g, binomial, dv),
    se = MP_SE
  )
})

test_that("a matrix is read in both equations of a selection model", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("sampleSelection")
  fit <- function(d) {
    sampleSelection::selection(sel ~ z + x, ysel ~ x, data = d)
  }
  one <- mp_scaled(.class_fixture_data())
  mp_expect_twin(fit(one$matrix), fit(one$vector))
  two <- mp_two(.class_fixture_data())
  mp_expect_twin(fit(two$matrix), mp_by_columns(fit)(two$vector), se = MP_SE)
  rows <- mp_rows(fit(two$matrix))
  expect_setequal(
    rows$term[rows$estimate_type == "ame"],
    c(paste("selection:", c("z", "xa", "xb")), paste("outcome:", c("xa", "xb")))
  )
})

test_that("a matrix has the AME of its columns in any formula", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("lme4")
  skip_if_not_installed("MASS")
  d <- mp_slopes()
  d$above <- as.numeric(d$y > 2)
  d <- mp_two(d)
  m <- d$matrix
  v <- d$vector
  same <- function(...) mp_expect_twin(..., se = MP_SE)
  same(glm(yb ~ x * z, binomial, m), glm(yb ~ (xa + xb) * z, binomial, v))
  same(lm(y ~ z:x + g, m), lm(y ~ z:(xa + xb) + g, v))
  # The coefficients of exp(x) have other names than those of the twin.
  same(
    lm(y ~ x + exp(x), m),
    lm(y ~ xa + xb + exp(xa) + exp(xb), v),
    show = c("ame", "ame_se")
  )
  same(
    lme4::lmer(y ~ x + (0 + x | g), m),
    lme4::lmer(y ~ xa + xb + (0 + xa + xb | g), v)
  )
  same(
    lme4::glmer(above ~ x + (1 | g), m, binomial),
    lme4::glmer(above ~ xa + xb + (1 | g), v, binomial)
  )
  # A term read off all the rows, and an offset.
  same(
    glm(yb ~ x + I((w - mean(w))^2), binomial, m),
    glm(yb ~ xa + xb + I((w - mean(w))^2), binomial, v)
  )
  same(
    MASS::polr(ord ~ x + g + offset(w), m, Hess = TRUE),
    MASS::polr(ord ~ xa + xb + g + offset(w), v, Hess = TRUE)
  )
  same(
    glm(cnt ~ g + offset(x[, 1]), poisson, m),
    glm(cnt ~ g + offset(xa), poisson, v)
  )
  same(
    glm(cnt ~ x + g, poisson, m, offset = x[, 1]),
    glm(cnt ~ xa + xb + g, poisson, v, offset = xa)
  )
  # A value far from the others in a column: its slope takes another step.
  # glm() warns of the probability of its row, which is 1.
  i <- which(m$yb == 1)[1L]
  m$x[i, "a"] <- v$xa[i] <- 1e6
  same(
    suppressWarnings(glm(yb ~ x + g, binomial, m)),
    suppressWarnings(glm(yb ~ xa + xb + g, binomial, v))
  )
})

test_that("a matrix has the AME of its columns under any request", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("estimatr")
  d <- mp_two(.class_fixture_data())
  m <- d$matrix
  v <- d$vector
  for (type in c("unit", "sd")) {
    mp_expect_twin(
      glm(yb ~ x + g, binomial, m),
      glm(yb ~ xa + xb + g, binomial, v),
      se = MP_SE,
      ame_type = type
    )
  }
  # The closed form of the AME of an lm, weights included.
  cr2 <- function(...) mp_expect_twin(..., vcov = "CR2", cluster = ~id)
  # Where the coefficients have other names or another order.
  ame <- c("ame", "ame_se")
  cr2(
    lm(y ~ x * g, m, weights = w),
    lm(y ~ (xa + xb) * g, v, weights = w),
    show = ame
  )
  cr2(
    lm(y ~ x + exp(x), m),
    lm(y ~ xa + xb + exp(xa) + exp(xb), v),
    show = ame,
    ame_type = "sd"
  )
  # An offset in the call moves the predictions with the column it reads.
  cr2(
    lm(y ~ x + g, m, offset = x[, 1]),
    lm(y ~ xa + xb + g, v, offset = xa)
  )
  # Its df go by coefficient.
  mp_expect_twin(
    estimatr::lm_robust(y ~ x + g, m, clusters = id, se_type = "CR2"),
    estimatr::lm_robust(y ~ xa + xb + g, v, clusters = id, se_type = "CR2"),
    se = MP_SE
  )
})

test_that("the AME of a column stands on the row of its coefficient", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- .class_fixture_data()
  # In an lm without a product, the AME is the coefficient.
  same_rows <- function(fit, terms) {
    rows <- expect_no_warning_except_deprecated(mp_rows(fit))
    b <- rows[rows$estimate_type == "B" & rows$term != "(Intercept)", ]
    ame <- rows[rows$estimate_type == "ame", ]
    expect_identical(ame$term, terms)
    expect_equal(
      ame[c("term", "estimate")],
      b[c("term", "estimate")],
      ignore_attr = "row.names"
    )
  }
  # A name that is not syntactic, no names, and more than nine columns.
  d$`my x` <- cbind(`col 1` = d$x, b = d$inst)
  same_rows(lm(y ~ `my x` + w, d), c("`my x`col 1", "`my x`b", "w"))
  d$m <- withr::with_seed(1, matrix(rnorm(240 * 11), 240))
  same_rows(lm(y ~ w + m, d), c("w", paste0("m", 1:11)))
  # A column that is the sum of two others.
  d$k <- cbind(a = d$x, b = d$inst, c = d$x + d$inst)
  same_rows(lm(y ~ k + w, d), c("ka", "kb", "kc", "w"))
  # Two rows of one name could not be told apart.
  d$ka <- d$z
  w <- expect_warning(
    rows <- mp_rows(lm(y ~ k + I(ka^2), d)),
    class = "spicy_fallback"
  )
  expect_match(
    conditionMessage(w),
    "two of its predictors are named `ka`, one of them a matrix column.",
    fixed = TRUE
  )
  expect_gt(sum(rows$estimate_type == "B"), 0L)
  expect_false(any(rows$estimate_type == "ame"))
})

test_that("the columns of a matrix have no reference level", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("MASS")
  d <- mp_two(.class_fixture_data())$matrix
  d$v <- d$x[, "a"]
  fits <- list(
    lm(y ~ x + g, d),
    lm(y ~ cbind(v, inst) + g, d),
    glm(yb ~ x + g, binomial, d),
    MASS::rlm(y ~ cbind(v, inst) + g, d)
  )
  for (fit in fits) {
    rows <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    ))
    marked <- rows[rows$is_reference %in% TRUE, ]
    expect_identical(marked$term, c("ga", "ga"))
    expect_setequal(marked$estimate_type, c("B", "ame"))
    # The two columns, and the five other levels of `g`.
    ame <- rows$estimate[rows$estimate_type == "ame" & rows$term != "ga"]
    expect_length(ame, 7L)
    expect_true(all(is.finite(ame)))
  }
})

test_that("a fit whose data are gone has the AME of its model frame", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- mp_two(.class_fixture_data())$matrix
  # Fitted on data local to a function, by a formula written outside it.
  local_fit <- function(form, d_local) glm(form, binomial, d_local)
  want <- mp_rows(glm(yb ~ x + g, binomial, d))
  expect_true(all(c("xa", "xb") %in% want$term[want$estimate_type == "ame"]))
  expect_warning(
    got <- mp_rows(local_fit(yb ~ x + g, d)),
    "computed on the model frame",
    class = "spicy_fallback"
  )
  expect_equal(got, want, tolerance = 1e-6)
})

test_that("a matrix that a call alone reads has no AME, and a reason", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- mp_two(.class_fixture_data())$matrix
  called <- list(
    "exp(x)" = glm(yb ~ exp(x) + g, binomial, d),
    "x[, 1]" = glm(yb ~ x[, 1] + g, binomial, d)
  )
  for (call in names(called)) {
    w <- expect_warning(
      rows <- mp_rows(called[[call]]),
      class = "spicy_undefined_stat"
    )
    expect_match(
      conditionMessage(w),
      paste0("No AME for `", call, "`: `x` is a matrix, and the AME moves one"),
      fixed = TRUE
    )
    expect_match(conditionMessage(w), "Put its columns in the", fixed = TRUE)
    ame <- rows[rows$estimate_type == "ame", ]
    expect_identical(ame$term, paste0("g", letters[2:6]))
    expect_true(all(is.finite(ame$estimate)))
  }
  # Beside another model, the warning says whose matrix it is.
  w <- expect_warning(
    table_regression(
      list(lm(y ~ g, d[c("y", "g")]), called[["x[, 1]"]]),
      show_columns = "ame"
    ),
    class = "spicy_undefined_stat"
  )
  expect_match(
    conditionMessage(w),
    "No AME for `x[, 1]` (Model 2): `x` is a matrix",
    fixed = TRUE
  )
  note <- function() {
    expect_warning(
      tab <- table_regression(called[[1L]], show_columns = c("b", "ame")),
      class = "spicy_undefined_stat"
    )
    attr(tab, "note")
  }
  expect_match(
    note(),
    paste0(
      "AME not shown for a matrix that a function of the formula reads: the ",
      "AME moves one variable at a time."
    ),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    note(),
    "AME non rapport\u00e9 pour une matrice que lit une fonction de la formule",
    fixed = TRUE
  )
  # No other predictor.
  expect_warning(
    rows <- mp_rows(lm(y ~ exp(x), d)),
    class = "spicy_undefined_stat"
  )
  expect_identical(unique(rows$estimate_type), "B")
})

test_that("a smooth of a matrix has no AME, and no advice to split the matrix", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("mgcv")
  # One smooth for all the columns: with variables, the model is another one.
  d <- mp_two(.class_fixture_data())$matrix
  w <- expect_warning(
    rows <- mp_rows(mgcv::gam(y ~ s(x) + z, data = d)),
    class = "spicy_undefined_stat"
  )
  expect_match(
    conditionMessage(w),
    "No AME for `s(x)`: `x` is a matrix, and the AME moves one",
    fixed = TRUE
  )
  expect_no_match(conditionMessage(w), "Put its columns", fixed = TRUE)
  expect_identical(rows$term[rows$estimate_type == "ame"], "z")
})

test_that("the standardized coefficients of a matrix are those of its columns", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  # Its columns have two standard deviations, neither of them 1.
  d <- mp_slopes()
  d$x <- 8 * d$x
  d <- mp_two(d)
  m <- d$matrix
  v <- d$vector
  beta <- function(fit, twin) {
    mp_expect_twin(
      fit,
      twin,
      type = "beta",
      show = c("b", "beta"),
      standardized = "refit"
    )
  }
  beta(lm(y ~ x + g, m), lm(y ~ xa + xb + g, v))
  beta(lm(y ~ x + g, m, weights = w), lm(y ~ xa + xb + g, v, weights = w))
  beta(glm(yb ~ x + g, binomial, m), glm(yb ~ xa + xb + g, binomial, v))
  # A random slope reads a copy that is scaled without being centred.
  beta(
    lme4::lmer(y ~ x + (0 + x | g), m),
    lme4::lmer(y ~ xa + xb + (0 + xa + xb | g), v)
  )
  beta(nlme::lme(y ~ x, m, ~ 1 | g), nlme::lme(y ~ xa + xb, v, ~ 1 | g))
})

test_that("the survival estimands of a matrix move one column at a time", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- mp_two(.class_fixture_data())
  Surv <- survival::Surv
  rows <- function(fit) {
    withr::with_seed(
      1,
      mp_rows(fit, show = c("b", "rmst", "rmst_se"), tau = 1, boot_n = 20)
    )
  }
  want <- rows(survival::coxph(Surv(time, status) ~ xa + xb + g, d$vector))
  expect_true(all(c("xa", "xb") %in% want$term[want$estimate_type == "rmst"]))
  expect_equal(
    rows(survival::coxph(Surv(time, status) ~ x + g, d$matrix)),
    want,
    tolerance = 1e-6
  )
  # No difference for a matrix that a call alone reads.
  tab <- table_regression(
    survival::coxph(Surv(time, status) ~ exp(x) + g, d$matrix),
    show_columns = c("b", "rmst"),
    tau = 1,
    boot_n = 2
  )
  expect_match(attr(tab, "note"), "No difference for exp(x):", fixed = TRUE)
})

test_that("rms names the rows of a matrix as lm does", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  one <- mp_scaled(.class_fixture_data())
  two <- mp_two(.class_fixture_data())
  Surv <- survival::Surv
  b <- function(fit, twin) {
    mp_expect_twin(fit, twin, type = "B", show = c("b", "se"))
  }
  b(
    rms::cph(Surv(time, status) ~ x + g, one$matrix),
    rms::cph(Surv(time, status) ~ x + g, one$vector)
  )
  b(
    rms::cph(Surv(time, status) ~ x + g, two$matrix),
    rms::cph(Surv(time, status) ~ xa + xb + g, two$vector)
  )
  b(rms::ols(y ~ x * z, one$matrix), rms::ols(y ~ x * z, one$vector))
  # The function rms has for a matrix.
  matrx <- rms::matrx
  b(
    rms::ols(y ~ matrx(x) + g, two$matrix),
    rms::ols(y ~ xa + xb + g, two$vector)
  )
  # The label given to the matrix heads its columns.
  body <- as_structured(table_regression(
    rms::ols(y ~ x + g, two$matrix),
    show_columns = "b",
    labels = c(x = "Two scores")
  ))$body
  expect_match(paste(body$Variable, collapse = "\n"), "Two scores:\n *a\n *b")
})
