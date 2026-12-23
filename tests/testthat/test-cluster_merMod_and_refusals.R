# A cluster column outside the model of an lmer is read in the data of the
# call, on the rows of the fit (R/abort.R, cluster_lookup_data()): the call
# of an S4 fit is read by getCall(), where `fit$call` failed and the column
# was refused as an unknown variable. Then the refusals of a cluster-robust
# variance that stopped on the words of another package, or blamed the
# data: a multinom on a matrix of counts, a weighted multinom, an lme
# without its data, a multinom with grouped rows (`summ`), a data frame
# given as cluster to table_regression_uv().
# dev/decisions/2026-12-18-grappe-lmer-ame-vide.md

cm_sleep <- function() {
  d <- lme4::sleepstudy
  # Pairs of subjects: a cluster that is not a variable of the model.
  d$cl <- as.integer(factor(d$Subject)) %/% 2
  d
}

cm_se <- function(fit, ...) {
  x <- as.data.frame(table_regression(fit, ..., output = "long"))
  x$std.error[x$estimate_type == "B" & !is.na(x$std.error)]
}

cm_cs <- function(fit, cluster, type = "CR2") {
  unname(sqrt(diag(as.matrix(
    clubSandwich::vcovCR(fit, cluster = cluster, type = type)
  ))))
}

test_that("lmer: a cluster column outside the model is read in the data of the call", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("clubSandwich")
  d <- cm_sleep()
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = d)
  # clubSandwich::vcovCR() on the fit and the column, called apart:
  # CR2 7.979665, 1.658640; CR1 7.934026, 1.656203 (2026-12-18).
  expect_equal(
    cm_se(fit, vcov = "CR2", cluster = ~cl),
    c(7.979665, 1.658640),
    tolerance = 1e-3
  )
  expect_equal(
    cm_se(fit, vcov = "CR2", cluster = ~cl),
    cm_cs(fit, d$cl),
    tolerance = 1e-10
  )
  expect_equal(
    cm_se(fit, vcov = "CR2", cluster = ~cl),
    cm_se(fit, vcov = "CR2", cluster = d$cl),
    tolerance = 1e-10
  )
  expect_equal(
    cm_se(fit, vcov = "CR1", cluster = "cl"),
    c(7.934026, 1.656203),
    tolerance = 1e-3
  )
  expect_equal(
    cm_se(fit, vcov = "CR1", cluster = "cl"),
    cm_cs(fit, d$cl, "CR1"),
    tolerance = 1e-10
  )
})

test_that("lmer: subset, missing values, na.exclude, a tibble and a fit inside a function read the rows of the fit", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("tibble")
  d <- cm_sleep()
  dn <- d
  dn$Days[c(3, 50, 101)] <- NA
  ok <- !is.na(dn$Days)
  # A vector is passed as a call: a bare name is refused (`cluster = vec`).
  check <- function(fit, vec) {
    expect_equal(
      cm_se(fit, vcov = "CR2", cluster = ~cl),
      cm_se(fit, vcov = "CR2", cluster = as.vector(vec)),
      tolerance = 1e-10
    )
    expect_equal(
      cm_se(fit, vcov = "CR2", cluster = ~cl),
      cm_cs(fit, vec),
      tolerance = 1e-10
    )
  }
  check(
    lme4::lmer(Reaction ~ Days + (1 | Subject), data = d, subset = Days > 1),
    d$cl[d$Days > 1]
  )
  check(lme4::lmer(Reaction ~ Days + (1 | Subject), data = dn), dn$cl[ok])
  check(
    lme4::lmer(
      Reaction ~ Days + (1 | Subject),
      data = dn,
      na.action = na.exclude
    ),
    dn$cl[ok]
  )
  check(
    lme4::lmer(Reaction ~ Days + (1 | Subject), data = dn, subset = Days != 5),
    dn$cl[ok & dn$Days != 5]
  )
  tb <- tibble::as_tibble(dn)
  check(
    lme4::lmer(Reaction ~ Days + (1 | Subject), data = tb, subset = Days != 5),
    dn$cl[ok & dn$Days != 5]
  )
  fitter <- function(data) {
    loc <- data
    lme4::lmer(Reaction ~ Days + (1 | Subject), data = loc)
  }
  check(fitter(dn), dn$cl[ok])
})

test_that("lmer: data sorted after the fit are read by their names, and refused once renamed", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("clubSandwich")
  d <- cm_sleep()
  ref <- d$cl
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = d)
  want <- cm_cs(fit, ref)
  set.seed(3)
  d <- d[sample(nrow(d)), ]
  expect_equal(cm_se(fit, vcov = "CR2", cluster = ~cl), want, tolerance = 1e-10)
  rownames(d) <- NULL
  err <- tryCatch(cm_se(fit, vcov = "CR2", cluster = ~cl), error = function(e) {
    e
  })
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(
    conditionMessage(err),
    "are not those the model was fitted on",
    fixed = TRUE
  )
  # The remedy the refusal gives: the vector in the order of the fit.
  expect_equal(
    cm_se(fit, vcov = "CR2", cluster = as.vector(ref)),
    want,
    tolerance = 1e-10
  )
})

test_that("lmer: a formula built outside the function of the fit says why its data are not found", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("clubSandwich")
  d <- cm_sleep()
  fo <- Reaction ~ Days + (1 | Subject)
  fitter <- function(data, f) {
    loc <- data
    lme4::lmer(f, data = loc)
  }
  fit <- fitter(d, fo)
  expect_error(
    table_regression(fit, vcov = "CR2", cluster = ~cl),
    "cannot be found from where its formula was created",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_equal(
    cm_se(fit, vcov = "CR2", cluster = d$cl),
    cm_cs(fit, d$cl),
    tolerance = 1e-10
  )
})

test_that("glmer: a cluster column outside the model reaches the warning of the classical variance", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  cb <- lme4::cbpp
  cb$cl <- as.integer(cb$herd) %% 5
  fit <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cb,
    family = binomial
  )
  # Before: "`cluster` formula references unknown variable(s)".
  expect_warning(
    table_regression(fit, cluster = ~cl),
    "the cluster vector is ignored",
    class = "spicy_ignored_arg"
  )
})

# ---- multinom ---------------------------------------------------------------

cm_counts <- function() {
  set.seed(1)
  n <- 120
  d <- data.frame(x = stats::rnorm(n), g = rep(1:20, each = 6))
  d$a <- stats::rpois(n, 3)
  d$b <- stats::rpois(n, 2)
  d$c <- stats::rpois(n, 4)
  d
}

# The standard errors of a multinom, category after category, terms
# within: the order of coef() and of its variance.
cm_mn_se <- function(fit, ...) {
  x <- table_regression(fit, ..., output = "data.frame")
  unname(unlist(x[x$.row_role == "coef", grep(": SE$", names(x))]))
}

test_that("multinom on a matrix of counts: CR1 is refused with its cause, and the remedy is the variance of the counts", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("sandwich")
  d <- cm_counts()
  fit <- nnet::multinom(cbind(a, b, c) ~ x, data = d, trace = FALSE)
  # Before: "sandwich::vcovCL() failed: invalid 'ncol' value (< 0)".
  err <- tryCatch(
    table_regression(fit, vcov = "CR1", cluster = ~g),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_unsupported_vcov")
  expect_match(
    conditionMessage(err),
    "Its response is a matrix of counts",
    fixed = TRUE
  )
  expect_match(conditionMessage(err), "the count as weights", fixed = TRUE)
  # The remedy: one row per observation and category of positive count.
  long <- do.call(
    rbind,
    lapply(c("a", "b", "c"), function(k) {
      data.frame(x = d$x, g = d$g, cat = k, n = d[[k]])
    })
  )
  long$cat <- factor(long$cat, levels = c("a", "b", "c"))
  long <- long[long$n > 0, ]
  fl <- nnet::multinom(cat ~ x, data = long, weights = n, trace = FALSE)
  # Two fits by optimizer: gap measured 2e-15 (Windows, 2026-12-19).
  expect_equal(unname(coef(fl)), unname(coef(fit)), tolerance = 1e-6)
  # The variance of the counts, by hand: the score of a row of counts is
  # sum_j (y_j - n p_j) x, summed by cluster, between two model variances,
  # times G / (G - 1). 0.09707556 0.08906437 0.08160167 0.07960814.
  x <- cbind(1, d$x)
  y <- as.matrix(d[c("a", "b", "c")])
  p <- stats::fitted(fit)
  n <- rowSums(y)
  s <- cbind((y[, 2] - n * p[, 2]) * x, (y[, 3] - n * p[, 3]) * x)
  u <- rowsum(s, d$g)
  g <- nrow(u)
  v <- stats::vcov(fit)
  by_hand <- sqrt(diag(v %*% crossprod(u) %*% v * g / (g - 1)))
  got <- cm_mn_se(fl, vcov = "CR1", cluster = ~g)
  # Long fit against the counts fit: gap measured 3e-15.
  expect_equal(got, unname(by_hand), tolerance = 1e-3)
  expect_equal(
    got,
    c(0.09707556, 0.08906437, 0.08160167, 0.07960814),
    tolerance = 1e-3
  )
})

test_that("a weighted multinom: CR1 is the variance of the expanded data", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  skip_if_not_installed("sandwich")
  bw <- MASS::birthwt
  bw$race <- factor(bw$race)
  bw$cl <- rep(1:21, length.out = nrow(bw))
  set.seed(4)
  bw$fw <- sample(1:3, nrow(bw), TRUE)
  fit <- nnet::multinom(
    race ~ smoke + ht,
    data = bw,
    weights = fw,
    trace = FALSE
  )
  bx <- bw[rep(seq_len(nrow(bw)), bw$fw), ]
  fx <- nnet::multinom(race ~ smoke + ht, data = bx, trace = FALSE)
  # sandwich::vcovCL() on the expanded data, called apart: 0.3318565
  # 0.4585452 0.9215674 0.1730454 0.4613194 0.9218655. The weighted fit
  # gave 0.1544554 0.2167499 0.3952253 0.0921506 0.2332775 0.4327121
  # before (unweighted scores, sandwich 3.1-3 and nnet 7.3-20).
  gold <- unname(sqrt(diag(sandwich::vcovCL(
    fx,
    cluster = bx$cl,
    type = "HC0",
    cadjust = TRUE
  ))))
  got <- cm_mn_se(fit, vcov = "CR1", cluster = ~cl)
  # Weighted fit against the expanded fit: gap measured 1e-14.
  expect_equal(got, gold, tolerance = 1e-3)
  expect_equal(
    got,
    c(0.3318565, 0.4585452, 0.9215674, 0.1730454, 0.4613194, 0.9218655),
    tolerance = 1e-3
  )
  # Unit weights take sandwich::vcovCL() as before.
  bw$one <- 1
  f1 <- nnet::multinom(
    race ~ smoke + ht,
    data = bw,
    weights = one,
    trace = FALSE
  )
  f0 <- nnet::multinom(race ~ smoke + ht, data = bw, trace = FALSE)
  # Two fits by optimizer: gap measured 0 (Windows), inference at 1e-3.
  expect_equal(
    cm_mn_se(f1, vcov = "CR1", cluster = ~cl),
    cm_mn_se(f0, vcov = "CR1", cluster = ~cl),
    tolerance = 1e-3
  )
})

test_that("a multinom with weights that are not integers: CR1 is D M D of the weighted scores, by hand", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  skip_if_not_installed("sandwich")
  bw <- MASS::birthwt
  bw$race <- factor(bw$race)
  bw$cl <- rep(1:21, length.out = nrow(bw))
  set.seed(7)
  bw$w <- stats::runif(nrow(bw), 0.5, 2.5)
  fit <- nnet::multinom(
    race ~ smoke + ht,
    data = bw,
    weights = w,
    trace = FALSE
  )
  # By hand, without spicy: the score of row i for category j > 1 is
  # w_i (y_ij - p_ij) x_i, summed by cluster; V = D (G / (G - 1) U'U) D,
  # D the model variance. Categories in the order of coef(), terms within.
  x <- stats::model.matrix(~ smoke + ht, bw)
  p <- stats::fitted(fit)
  y <- outer(as.character(bw$race), colnames(p), "==") * 1
  s <- do.call(cbind, lapply(2:3, function(j) bw$w * (y[, j] - p[, j]) * x))
  u <- rowsum(s, bw$cl)
  g <- nrow(u)
  d <- stats::vcov(fit)
  by_hand <- unname(sqrt(diag(d %*% (g / (g - 1) * crossprod(u)) %*% d)))
  expect_equal(
    cm_mn_se(fit, vcov = "CR1", cluster = ~cl),
    by_hand,
    tolerance = 1e-8
  )
})

test_that("multinom with grouped rows (summ): refused before the cluster is read, and the remedy works", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  skip_if_not_installed("sandwich")
  bw <- MASS::birthwt
  bw$race <- factor(bw$race)
  bw$cl <- rep(1:21, length.out = nrow(bw))
  fit <- nnet::multinom(race ~ smoke + ht, data = bw, summ = 2, trace = FALSE)
  # The fit has 11 rows for 189 observations. The refusal names `summ`,
  # whatever the form of `cluster`: the length of the cluster, which
  # blamed the data, is not looked at.
  for (cl in list(~cl, "cl", bw$cl)) {
    err <- tryCatch(
      table_regression(fit, vcov = "CR1", cluster = cl),
      error = function(e) e
    )
    expect_s3_class(err, "spicy_unsupported")
    expect_match(
      conditionMessage(err),
      "`summ` other than 0 is not supported",
      fixed = TRUE
    )
    expect_match(conditionMessage(err), "into 11 rows", fixed = TRUE)
    expect_no_match(
      conditionMessage(err),
      "changed since the model was fitted",
      fixed = TRUE
    )
    expect_no_match(conditionMessage(err), "has length", fixed = TRUE)
  }
  # The remedy: without `summ`, the same coefficients and the clusters of
  # the observations.
  f0 <- nnet::multinom(race ~ smoke + ht, data = bw, trace = FALSE)
  # Two fits by optimizer: gap measured 4e-15.
  expect_equal(unname(coef(f0)), unname(coef(fit)), tolerance = 1e-6)
  # sandwich::vcovCL() alone: 0.2841619 0.4052542 0.8164059 0.1811309
  # 0.4327893 0.8862526.
  gold <- unname(sqrt(diag(sandwich::vcovCL(
    f0,
    cluster = bw$cl,
    type = "HC0",
    cadjust = TRUE
  ))))
  expect_equal(
    cm_mn_se(f0, vcov = "CR1", cluster = ~cl),
    gold,
    tolerance = 1e-8
  )
  # `summ` given by a name is read where the formula was written. Holding
  # 0, the rows are not grouped and the cluster is read; holding 2, the
  # fit is refused as above.
  s <- 0
  fs0 <- nnet::multinom(race ~ smoke + ht, data = bw, summ = s, trace = FALSE)
  expect_equal(
    cm_mn_se(fs0, vcov = "CR1", cluster = ~cl),
    unname(sqrt(diag(sandwich::vcovCL(
      fs0,
      cluster = bw$cl,
      type = "HC0",
      cadjust = TRUE
    )))),
    tolerance = 1e-8
  )
  s <- 2
  fs2 <- nnet::multinom(race ~ smoke + ht, data = bw, summ = s, trace = FALSE)
  expect_error(
    table_regression(fs2, vcov = "CR1", cluster = bw$cl),
    "`summ` other than 0 is not supported",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
})

test_that("lme without its data: CR2 is refused with the cause, and the remedy gives clubSandwich's matrix", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("clubSandwich")
  o <- nlme::Orthodont
  fit <- nlme::lme(
    distance ~ age,
    random = ~ 1 | Subject,
    data = o,
    keep.data = FALSE
  )
  # Before: "clubSandwich::vcovCR() failed: no applicable method for
  # 'droplevels' applied to an object of class \"NULL\"".
  for (cl in list(~Subject, o$Subject)) {
    err <- tryCatch(
      table_regression(fit, vcov = "CR2", cluster = cl),
      error = function(e) e
    )
    expect_s3_class(err, "spicy_unsupported_vcov")
    expect_match(
      conditionMessage(err),
      "keeps no copy of its data",
      fixed = TRUE
    )
    expect_match(conditionMessage(err), "keep.data = TRUE", fixed = TRUE)
  }
  f1 <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = o)
  # clubSandwich::vcovCR() alone: 0.7752462, 0.07125327.
  got <- cm_se(f1, vcov = "CR2", cluster = ~Subject)
  expect_equal(
    got,
    unname(sqrt(diag(as.matrix(clubSandwich::vcovCR(f1, type = "CR2"))))),
    tolerance = 1e-10
  )
  expect_equal(got, c(0.7752462, 0.07125327), tolerance = 1e-3)
})

test_that("table_regression_uv(): a data frame or a formula as cluster is refused as by table_regression()", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  bw <- MASS::birthwt
  bw$cl <- rep(1:21, length.out = nrow(bw))
  uv <- function(cl) {
    table_regression_uv(
      bw,
      outcome = "low",
      predictors = c("age", "lwt"),
      family = binomial,
      vcov = "CR1",
      cluster = cl
    )
  }
  err <- tryCatch(uv(bw["cl"]), error = function(e) e)
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(
    conditionMessage(err),
    "must be a vector with one value per row of `data`",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err),
    "It is a data frame with 1 column.",
    fixed = TRUE
  )
  expect_no_match(conditionMessage(err), "per-model", fixed = TRUE)
  expect_error(
    uv(~cl),
    "It is an object of class \"formula\".",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # A list is a list of clusters per model.
  expect_error(
    uv(list(bw$cl)),
    "per-model cluster lists",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # The remedy the refusal gives.
  expect_s3_class(uv(bw$cl), "spicy_table")
})

# ---- refusals with their cause -----------------------------------------

test_that("zeroinfl and hurdle fitted with model = FALSE are refused with the cause, and the remedy works", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  data("bioChemists", package = "pscl", envir = environment())
  for (fun in c("zeroinfl", "hurdle")) {
    f <- getExportedValue("pscl", fun)
    fit <- f(art ~ fem + ment | 1, data = bioChemists, model = FALSE)
    # Before (0.14.1 and the base): pscl's "predicted probabilities cannot
    # be computed with missing newdata", under any variance.
    for (vc in c("classical", "CR1")) {
      cl <- if (vc == "CR1") rep(1:30, length.out = nrow(bioChemists))
      err <- tryCatch(
        table_regression(fit, vcov = vc, cluster = cl),
        error = function(e) e
      )
      expect_s3_class(err, "spicy_unsupported")
      expect_match(
        conditionMessage(err),
        "keeps no model frame (`model = FALSE`)",
        fixed = TRUE
      )
      expect_match(conditionMessage(err), "`model = TRUE`", fixed = TRUE)
    }
    fit1 <- f(art ~ fem + ment | 1, data = bioChemists, model = TRUE)
    long <- as.data.frame(table_regression(fit1, output = "long"))
    b <- long$estimate[long$estimate_type == "B" & long$term == "ment"]
    expect_equal(
      b,
      unname(stats::coef(fit1)[["count_ment"]]),
      tolerance = 1e-10
    )
  }
})

test_that("a glm with zero weights and an estimated dispersion: R's warning is given once per table", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects")
  bw <- MASS::birthwt
  bw$w <- 1
  bw$w[1:12] <- 0
  g2 <- glm(ftv ~ age + lwt, data = bw, family = quasipoisson, weights = w)
  g1 <- glm(ftv ~ age, data = bw, family = quasipoisson, weights = w)
  count <- function(expr) {
    ws <- list()
    withCallingHandlers(
      expr,
      warning = function(w) {
        if (!inherits(w, "deprecatedWarning")) {
          ws[[length(ws) + 1L]] <<- w
        }
        invokeRestart("muffleWarning")
      }
    )
    ws
  }
  r_text <- gettext(
    "observations with zero weight not used for calculating dispersion",
    domain = "R-stats"
  )
  # The warning is recognized by its text: if this version of R words it
  # otherwise, it is given once per call again and the counts below do
  # not hold.
  w_r <- tryCatch(summary(g2), warning = function(w) w)
  if (!inherits(w_r, "warning") || !spicy:::.is_zero_weight_dispersion(w_r)) {
    skip("summary.glm() does not give the zero-weight warning spicy knows.")
  }
  # Before: two warnings for one model, four for a pair (0.14.1); three,
  # four and twelve in the base.
  ws <- count(table_regression(g2, output = "data.frame"))
  expect_length(ws, 1L)
  expect_identical(conditionMessage(ws[[1]]), r_text)
  ws <- count(table_regression(
    g2,
    show_columns = c("b", "se", "ame"),
    output = "data.frame"
  ))
  expect_length(ws, 1L)
  ws <- count(table_regression(
    list(g1, g2),
    nested = TRUE,
    output = "data.frame"
  ))
  expect_length(ws, 1L)
  expect_s3_class(ws[[1]], "spicy_fallback")
  expect_match(
    conditionMessage(ws[[1]]),
    "zero weight are not used to calculate the dispersion for Model 1, Model 2",
    fixed = TRUE
  )
})

test_that("an HC variance that is not finite (leverage of 1) is refused on every output, HC0 and HC1 computed", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  skip_if_not_installed("MASS")
  d <- MASS::birthwt
  d$only <- 0
  d$only[5] <- 1
  fl <- lm(bwt ~ age + only, data = d)
  gl <- glm(low ~ age + only, data = d, family = binomial)
  # sandwich::vcovHC() alone returns NaN for every coefficient. 0.14.1
  # showed dashes; the base dropped the SE, CI and p columns of the
  # console and of the data frame.
  refused <- function(expr, type = "HC3") {
    err <- tryCatch(expr, error = function(e) e)
    expect_s3_class(err, "spicy_unsupported_vcov")
    expect_match(
      conditionMessage(err),
      "1 observation (row 89) has a leverage of 1",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(err),
      sprintf("`vcov = \"%s\"`", type),
      fixed = TRUE
    )
  }
  refused(print(table_regression(fl, vcov = "HC3")))
  refused(table_regression(fl, vcov = "HC3", output = "data.frame"))
  refused(table_regression(fl, vcov = "HC3", output = "long"))
  for (ty in c("HC2", "HC4", "HC5")) {
    refused(table_regression(fl, vcov = ty, output = "data.frame"), ty)
  }
  refused(table_regression(gl, vcov = "HC3", output = "data.frame"))
  d$other <- 0
  d$other[9] <- 1
  f2 <- lm(bwt ~ age + only + other, data = d)
  err <- tryCatch(
    table_regression(f2, vcov = "HC3", output = "data.frame"),
    error = function(e) e
  )
  expect_match(
    conditionMessage(err),
    "2 observations (rows 89, 94) have a leverage of 1",
    fixed = TRUE
  )
  # Five rows are named, the others counted.
  many <- d
  for (i in 1:7) {
    many[[paste0("only", i)]] <- as.numeric(seq_len(nrow(d)) == 10 + i)
  }
  err <- tryCatch(
    table_regression(
      lm(
        bwt ~ age + only1 + only2 + only3 + only4 + only5 + only6 + only7,
        data = many
      ),
      vcov = "HC3"
    ),
    error = function(e) e
  )
  expect_match(
    conditionMessage(err),
    sprintf(
      "7 observations (rows %s, ",
      paste(rownames(d)[11:15], collapse = ", ")
    ),
    fixed = TRUE
  )
  expect_no_match(conditionMessage(err), rownames(d)[16L], fixed = TRUE)
  # The remedies of the message, which spicy warns about in place of
  # sandwich: the residual of the observation counts as 0.
  warned <- expect_warning(
    table_regression(fl, vcov = "HC1"),
    class = "spicy_caveat"
  )
  expect_match(
    conditionMessage(warned),
    "1 observation (row 89) has a leverage of 1 and a residual of 0",
    fixed = TRUE
  )
  quiet_hat <- function(expr) {
    withCallingHandlers(
      expr,
      warning = function(w) {
        if (
          inherits(w, "spicy_caveat") ||
            grepl("hat values", conditionMessage(w), fixed = TRUE)
        ) {
          invokeRestart("muffleWarning")
        }
      }
    )
  }
  for (ty in c("HC0", "HC1")) {
    long <- quiet_hat(as.data.frame(table_regression(
      fl,
      vcov = ty,
      output = "long"
    )))
    want <- quiet_hat(unname(sqrt(diag(sandwich::vcovHC(fl, type = ty)))))
    expect_equal(
      long$std.error[long$estimate_type == "B"],
      want,
      tolerance = 1e-10
    )
  }
  f0 <- lm(bwt ~ age, data = d[-5, ])
  long <- as.data.frame(table_regression(f0, vcov = "HC3", output = "long"))
  expect_true(all(is.finite(long$std.error[long$estimate_type == "B"])))
})
