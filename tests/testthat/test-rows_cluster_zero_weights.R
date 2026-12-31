# Rows of zero prior weight under a robust variance (R/vcov.R). Such a row
# stays in the data of the fit without being an observation: the reference
# of every number is the same model fitted without those rows. A type is
# computed only where the whole table (SE, df, CI, p) equals that of the
# reference; it is refused otherwise, with the reason, before any length
# check. Measured on MASS::birthwt, 5 zero weights of 189, 40 clusters
# (dev/decisions/2026-12-17-lignes-grappes-poids-nuls.md).

zw_data <- function() {
  d <- MASS::birthwt
  d$id <- factor(rep(1:40, length.out = nrow(d)))
  d$w <- rep(c(1, 2, 3), length.out = nrow(d))
  d$w[c(4, 17, 50, 51, 120)] <- 0
  d$race <- factor(d$race)
  d$prop <- pmin(pmax(d$bwt / 5000, 0.02), 0.98)
  d$ord <- cut(
    d$bwt,
    c(0, 2500, 3200, 6000),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  # A cluster level carried by rows of zero weight only, and an id missing
  # on those rows: neither is a cluster of the observations.
  d$id_extra <- as.character(d$id)
  d$id_extra[d$w == 0] <- "zero"
  d$id_na <- as.character(d$id)
  d$id_na[d$w == 0] <- NA
  d
}

# The numeric columns of the long table.
zw_long <- function(fit, ...) {
  x <- as.data.frame(table_regression(fit, ..., output = "long"))
  x[vapply(x, is.numeric, logical(1))]
}

zw_se <- function(fit, ...) {
  x <- as.data.frame(table_regression(fit, ..., output = "long"))
  x$std.error[x$estimate_type == "B"]
}

test_that("an lm with zero weights takes CR0-CR3 and CR1S, equal to the fit without those rows", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  d <- zw_data()
  dd <- d[d$w > 0, ]
  f0 <- lm(bwt ~ age + lwt, data = d, weights = w)
  f1 <- lm(bwt ~ age + lwt, data = dd, weights = w)
  for (ty in c("CR0", "CR1", "CR2", "CR3", "CR1S")) {
    ref <- zw_long(f1, vcov = ty, cluster = dd$id)
    expect_equal(zw_long(f0, vcov = ty, cluster = "id"), ref, tolerance = 1e-8)
    expect_equal(zw_long(f0, vcov = ty, cluster = ~id), ref, tolerance = 1e-8)
    # One value per row of the fit, or per row of positive weight.
    expect_equal(zw_long(f0, vcov = ty, cluster = d$id), ref, tolerance = 1e-8)
    expect_equal(zw_long(f0, vcov = ty, cluster = dd$id), ref, tolerance = 1e-8)
  }
  # The value computed apart: clubSandwich on the fit without the rows.
  expect_equal(
    zw_se(f0, vcov = "CR2", cluster = ~id),
    unname(sqrt(diag(clubSandwich::vcovCR(f1, cluster = dd$id, type = "CR2")))),
    tolerance = 1e-10
  )
  # The clusters are counted on the rows of positive weight: a level of
  # zero-weight rows alone, or a missing id there, changes nothing.
  ref <- zw_long(f1, vcov = "CR1S", cluster = dd$id)
  expect_equal(
    zw_long(f0, vcov = "CR1S", cluster = d$id_extra),
    ref,
    tolerance = 1e-8
  )
  expect_equal(
    zw_long(f0, vcov = "CR1S", cluster = d$id_na),
    ref,
    tolerance = 1e-8
  )
  expect_equal(
    zw_long(f0, vcov = "CR1", cluster = d$id_extra, df = "clusters"),
    zw_long(f1, vcov = "CR1", cluster = dd$id, df = "clusters"),
    tolerance = 1e-8
  )
  long_cr1s <- as.data.frame(
    table_regression(f0, vcov = "CR1S", cluster = d$id_extra, output = "long")
  )
  expect_true(all(long_cr1s$df[long_cr1s$estimate_type == "B"] == 39))
})

test_that("an ivreg with zero weights takes CR0-CR3 and CR1S, equal to the fit without those rows", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("clubSandwich")
  d <- zw_data()
  dd <- d[d$w > 0, ]
  f0 <- AER::ivreg(bwt ~ lwt + smoke | age + smoke + ht, data = d, weights = w)
  f1 <- AER::ivreg(bwt ~ lwt + smoke | age + smoke + ht, data = dd, weights = w)
  for (ty in c("CR0", "CR1", "CR2", "CR3", "CR1S")) {
    expect_equal(
      zw_long(f0, vcov = ty, cluster = ~id),
      zw_long(f1, vcov = ty, cluster = dd$id),
      tolerance = 1e-8
    )
  }
})

# Zero weights and rows lost to missing values at once. clubSandwich takes
# a cluster vector as it is when it has one value per row of its design
# (the rows of positive weight) and reads any other length as a vector
# of the data of the call. A vector on the rows of the fit stopped on
# missing values it does not have ("scattered") or, with the rows of
# zero weight at the end of the data, went through on shifted clusters
# ("last_rows": standard errors off by as much as 55 % on other data,
# without a message).
zw_na_layouts <- function() {
  list(
    scattered = list(zero = c(4, 17, 50, 51, 120), na = c(9, 60, 130)),
    last_rows = list(zero = 186:189, na = c(2, 7))
  )
}

zw_na_data <- function(layout) {
  d <- zw_data()
  d$w <- rep(c(1, 2, 3), length.out = nrow(d))
  d$w[layout$zero] <- 0
  d$lwt[layout$na] <- NA
  d
}

test_that("an lm with zero weights that also lost rows to missing values equals the fit without those rows", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("sandwich")
  layouts <- zw_na_layouts()
  for (nm in names(layouts)) {
    d <- zw_na_data(layouts[[nm]])
    used <- !is.na(d$lwt)
    dd <- d[used & d$w > 0, ]
    f0 <- lm(bwt ~ age + lwt, data = d, weights = w)
    f1 <- lm(bwt ~ age + lwt, data = dd, weights = w)
    for (ty in c("CR0", "CR1", "CR2", "CR3", "CR1S")) {
      ref <- zw_long(f1, vcov = ty, cluster = dd$id)
      lab <- paste(nm, ty)
      expect_equal(
        zw_long(f0, vcov = ty, cluster = "id"),
        ref,
        tolerance = 1e-8,
        info = lab
      )
      expect_equal(
        zw_long(f0, vcov = ty, cluster = ~id),
        ref,
        tolerance = 1e-8,
        info = lab
      )
      # One value per row of the fit, or per row of positive weight.
      expect_equal(
        zw_long(f0, vcov = ty, cluster = d$id[used]),
        ref,
        tolerance = 1e-8,
        info = lab
      )
      expect_equal(
        zw_long(f0, vcov = ty, cluster = dd$id),
        ref,
        tolerance = 1e-8,
        info = lab
      )
    }
    expect_equal(
      zw_long(f0, vcov = "CR2", cluster = ~id, df = "clusters"),
      zw_long(f1, vcov = "CR2", cluster = dd$id, df = "clusters"),
      tolerance = 1e-8,
      info = nm
    )
    # The values computed apart on the fit without the rows: clubSandwich
    # for CR2, sandwich for CR1 (HC0 times G / (G - 1)).
    expect_equal(
      zw_se(f0, vcov = "CR2", cluster = ~id),
      unname(sqrt(diag(clubSandwich::vcovCR(
        f1,
        cluster = dd$id,
        type = "CR2"
      )))),
      tolerance = 1e-10,
      info = nm
    )
    expect_equal(
      zw_se(f0, vcov = "CR1", cluster = ~id),
      unname(sqrt(diag(sandwich::vcovCL(
        f1,
        cluster = dd$id,
        type = "HC0",
        cadjust = TRUE
      )))),
      tolerance = 1e-10,
      info = nm
    )
  }
  # "last_rows", pinned: computed without spicy on the 183 rows that
  # count (40 clusters); CR1 by hand, clubSandwich and sandwich agree.
  d <- zw_na_data(layouts$last_rows)
  f0 <- lm(bwt ~ age + lwt, data = d, weights = w)
  expect_equal(
    zw_se(f0, vcov = "CR2", cluster = ~id),
    c(268.503356000, 11.705093451, 1.682138435),
    tolerance = 1e-8
  )
  expect_equal(
    zw_se(f0, vcov = "CR1", cluster = ~id),
    c(265.645479723, 11.662922452, 1.654799349),
    tolerance = 1e-8
  )
  long <- as.data.frame(
    table_regression(f0, vcov = "CR2", cluster = ~id, output = "long")
  )
  expect_equal(
    long$df[long$estimate_type == "B"],
    c(27.44804543, 28.16794796, 17.05882934),
    tolerance = 1e-8
  )
})

test_that("the AME of such an lm takes the same clusters as its coefficients", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  layouts <- zw_na_layouts()
  cols <- c("b", "se", "p", "ame", "ame_p")
  for (nm in names(layouts)) {
    d <- zw_na_data(layouts[[nm]])
    dd <- d[!is.na(d$lwt) & d$w > 0, ]
    f0 <- lm(bwt ~ age * lwt, data = d, weights = w)
    f1 <- lm(bwt ~ age * lwt, data = dd, weights = w)
    for (ty in c("CR2", "CR1S")) {
      expect_equal(
        zw_long(f0, vcov = ty, cluster = ~id, show_columns = cols),
        zw_long(f1, vcov = ty, cluster = dd$id, show_columns = cols),
        tolerance = 1e-8,
        info = paste(nm, ty)
      )
    }
  }
  # "last_rows", pinned: the contrast of each AME under CR2, computed
  # without spicy on the 183 rows that count. AME(age) = b_age +
  # b_age:lwt * weighted mean of lwt, and the same for lwt.
  d <- zw_na_data(layouts$last_rows)
  f0 <- lm(bwt ~ age * lwt, data = d, weights = w)
  long <- as.data.frame(table_regression(
    f0,
    vcov = "CR2",
    cluster = ~id,
    show_columns = cols,
    output = "long"
  ))
  ame <- long[long$estimate_type == "ame", ]
  expect_equal(nrow(ame), 2L)
  expect_equal(ame$estimate, c(3.95387163, 4.031043374), tolerance = 1e-8)
  expect_equal(ame$std.error, c(11.79371391, 1.691454633), tolerance = 1e-8)
  expect_equal(ame$df, c(26.18633941, 15.584209008), tolerance = 1e-8)
})

test_that("an ivreg with zero weights that also lost rows to missing values equals the fit without those rows", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("clubSandwich")
  layouts <- zw_na_layouts()
  for (nm in names(layouts)) {
    d <- zw_na_data(layouts[[nm]])
    dd <- d[!is.na(d$lwt) & d$w > 0, ]
    f0 <- AER::ivreg(
      bwt ~ lwt + smoke | age + smoke + ht,
      data = d,
      weights = w
    )
    f1 <- AER::ivreg(
      bwt ~ lwt + smoke | age + smoke + ht,
      data = dd,
      weights = w
    )
    for (ty in c("CR0", "CR1", "CR2", "CR3", "CR1S")) {
      expect_equal(
        zw_long(f0, vcov = ty, cluster = ~id),
        zw_long(f1, vcov = ty, cluster = dd$id),
        tolerance = 1e-8,
        info = paste(nm, ty)
      )
    }
    expect_equal(
      zw_long(f0, vcov = "CR2", cluster = ~id, df = "clusters"),
      zw_long(f1, vcov = "CR2", cluster = dd$id, df = "clusters"),
      tolerance = 1e-8,
      info = nm
    )
    expect_equal(
      zw_se(f0, vcov = "CR2", cluster = ~id),
      unname(sqrt(diag(clubSandwich::vcovCR(
        f1,
        cluster = dd$id,
        type = "CR2"
      )))),
      tolerance = 1e-10,
      info = nm
    )
  }
  # "last_rows", pinned: clubSandwich on the 183 rows that count.
  d <- zw_na_data(layouts$last_rows)
  f0 <- AER::ivreg(bwt ~ lwt + smoke | age + smoke + ht, data = d, weights = w)
  expect_equal(
    zw_se(f0, vcov = "CR2", cluster = ~id),
    c(882.048013652, 6.970697382, 125.265401080),
    tolerance = 1e-8
  )
})

test_that("a screen whose predictor has missing values keeps its clusters under zero weights", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  layouts <- zw_na_layouts()
  uv <- function(x, ty) {
    out <- as.data.frame(table_regression_uv(
      x,
      outcome = "bwt",
      predictors = c("age", "lwt"),
      method = "lm",
      weights = "w",
      vcov = ty,
      cluster = x$id,
      output = "long"
    ))
    out[vapply(out, is.numeric, logical(1))]
  }
  for (nm in names(layouts)) {
    d <- zw_na_data(layouts[[nm]])
    dd <- d[d$w > 0, ]
    for (ty in c("CR1", "CR2")) {
      expect_equal(
        uv(d, ty),
        uv(dd, ty),
        tolerance = 1e-8,
        info = paste(nm, ty)
      )
    }
  }
})

test_that("polr, multinom, betareg, zeroinfl and hurdle take CR0 and CR1 by D M D on the rows of positive weight", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  skip_if_not_installed("betareg")
  skip_if_not_installed("pscl")
  skip_if_not_installed("nnet")
  d <- zw_data()
  dd <- d[d$w > 0, ]
  pairs <- list(
    polr = function(x) {
      MASS::polr(ord ~ age + lwt, data = x, weights = w, Hess = TRUE)
    },
    multinom = function(x) {
      nnet::multinom(
        race ~ age + lwt,
        data = x,
        weights = w,
        trace = FALSE,
        Hess = TRUE
      )
    },
    betareg = function(x) {
      betareg::betareg(prop ~ age + lwt, data = x, weights = w)
    },
    zeroinfl = function(x) {
      pscl::zeroinfl(ftv ~ age + lwt | age, data = x, weights = w)
    },
    hurdle = function(x) {
      pscl::hurdle(ftv ~ age + lwt | age, data = x, weights = w)
    }
  )
  for (nm in names(pairs)) {
    f0 <- pairs[[nm]](d)
    f1 <- pairs[[nm]](dd)
    for (v in c("CR0", "CR1")) {
      ref <- zw_long(f1, vcov = v, cluster = dd$id)
      # The rows of zero weight in the clusters, out of them, or in more.
      cl <- list(~id, d$id, dd$id, d$id_extra)
      for (i in seq_along(cl)) {
        expect_equal(
          zw_long(f0, vcov = v, cluster = cl[[i]]),
          ref,
          tolerance = 1e-8
        )
      }
    }
  }
  # The value computed apart: sandwich::vcovCL() on the rows of positive
  # weight repeated w times, each copy in the cluster of its row. vcovCL()
  # on the weighted multinom itself ignores the weights (its estfun()
  # reads them in a model frame where nnet keeps none) and gave 0.6751
  # for the first SE; the expanded data give 1.4656
  # (dev/decisions/2026-12-18-grappe-lmer-ame-vide.md, section 4).
  f0 <- pairs$multinom(d)
  vc <- compute_model_vcov(f0, type = "CR1", cluster = d$id)
  dx <- dd[rep(seq_len(nrow(dd)), dd$w), ]
  fx <- nnet::multinom(race ~ age + lwt, data = dx, trace = FALSE, Hess = TRUE)
  oracle <- sandwich::vcovCL(fx, cluster = dx$id, type = "HC0", cadjust = TRUE)
  # Two fits by optimizer: gap measured 1e-12 (Windows, 2026-12-19).
  expect_equal(
    unname(sqrt(diag(vc))),
    unname(sqrt(diag(oracle))),
    tolerance = 1e-3
  )
  expect_equal(unname(sqrt(diag(vc)))[1], 1.4656, tolerance = 1e-3)
  # With weights of 1 and no zero weight, D M D is the matrix of vcovCL().
  d1 <- dd
  d1$w <- 1
  f1 <- pairs$multinom(d1)
  expect_equal(
    compute_model_vcov(f1, type = "CR1", cluster = d1$id),
    sandwich::vcovCL(f1, cluster = d1$id, type = "HC0", cadjust = TRUE),
    tolerance = 1e-8
  )
})

test_that("glmmTMB and an rms Glm keep their robust variance under zero weights", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("rms")
  d <- zw_data()
  dd <- d[d$w > 0, ]
  t0 <- glmmTMB::glmmTMB(
    ftv ~ age + lwt + (1 | id),
    data = d,
    weights = w,
    family = poisson
  )
  t1 <- glmmTMB::glmmTMB(
    ftv ~ age + lwt + (1 | id),
    data = dd,
    weights = w,
    family = poisson
  )
  # The two fits stop at optimizer points ~1e-12 apart.
  expect_equal(
    zw_long(t0, vcov = "CR1"),
    zw_long(t1, vcov = "CR1"),
    tolerance = 1e-8
  )
  g0 <- rms::Glm(
    ftv ~ age + lwt,
    data = d,
    weights = w,
    family = poisson,
    x = TRUE,
    y = TRUE
  )
  g1 <- rms::Glm(
    ftv ~ age + lwt,
    data = dd,
    weights = w,
    family = poisson,
    x = TRUE,
    y = TRUE
  )
  expect_equal(
    zw_long(g0, vcov = "CR0", cluster = ~id),
    zw_long(g1, vcov = "CR0", cluster = dd$id),
    tolerance = 1e-8
  )
  expect_equal(
    zw_se(g0, vcov = "CR0", cluster = ~id),
    unname(sqrt(diag(rms::robcov(g1, cluster = dd$id)$var))),
    tolerance = 1e-10
  )
})

test_that("the robust types that would be wrong under zero weights are refused with the reason", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("rms")
  d <- zw_data()
  refused <- function(fit, vcov, cluster = NULL, n0 = 5) {
    err <- if (is.null(cluster)) {
      tryCatch(table_regression(fit, vcov = vcov), error = function(e) e)
    } else {
      tryCatch(
        table_regression(fit, vcov = vcov, cluster = cluster),
        error = function(e) e
      )
    }
    expect_s3_class(err, "spicy_unsupported_vcov")
    msg <- conditionMessage(err)
    expect_match(
      msg,
      sprintf(
        "`vcov = \"%s\"` is not available for a `%s` fit with zero weights.",
        vcov,
        class(fit)[1L]
      ),
      fixed = TRUE
    )
    expect_match(
      msg,
      sprintf("%d row(s) have a prior weight of 0.", n0),
      fixed = TRUE
    )
    expect_false(grepl("has length", msg, fixed = TRUE))
    msg
  }
  for (ty in c("HC0", "HC3")) {
    msg <- refused(lm(bwt ~ age + lwt, data = d, weights = w), ty)
    expect_match(
      msg,
      "the HC estimator of this class does not leave them out",
      fixed = TRUE
    )
    expect_match(msg, "the estimates are the same", fixed = TRUE)
  }
  iv <- AER::ivreg(bwt ~ lwt + smoke | age + smoke + ht, data = d, weights = w)
  refused(iv, "HC0")
  refused(iv, "HC1")
  msg <- refused(
    glm(ftv ~ age + lwt, data = d, weights = w, family = poisson),
    "CR1",
    "id"
  )
  expect_match(
    msg,
    "the cluster-robust estimator of this class does not leave them out",
    fixed = TRUE
  )
  refused(
    suppressWarnings(MASS::glm.nb(ftv ~ age + lwt, data = d, weights = w)),
    "CR2",
    ~id
  )
  refused(ordinal::clm(ord ~ age + lwt, data = d, weights = w), "CR1", ~id)
  msg <- refused(
    mgcv::gam(bwt ~ s(age) + lwt, data = d, weights = w),
    "CR1",
    ~id
  )
  expect_match(msg, "the fit differs from the fit without them", fixed = TRUE)
  expect_false(grepl("the estimates are the same", msg, fixed = TRUE))
  refused(
    rms::ols(bwt ~ age + lwt, data = d, weights = w, x = TRUE, y = TRUE),
    "CR0",
    ~id
  )
  refused(
    suppressWarnings(rms::lrm(
      low ~ age + lwt,
      data = d,
      weights = w,
      x = TRUE,
      y = TRUE
    )),
    "CR0",
    ~id
  )
  # The internal route refuses before its length check too.
  err <- tryCatch(
    compute_model_vcov(
      glm(ftv ~ age + lwt, data = d, weights = w, family = poisson),
      "CR1",
      d$id[1:10]
    ),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_unsupported_vcov")
  expect_match(conditionMessage(err), "with zero weights", fixed = TRUE)
})

test_that("an mlogit with zero weights counts its choice situations and is refused", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  data("Fishing", package = "mlogit", envir = environment())
  Fi <- Fishing
  Fi$w <- rep(c(1, 2, 3), length.out = nrow(Fi))
  Fi$w[c(3, 10, 40)] <- 0
  Fi$id <- factor(rep(1:30, length.out = nrow(Fi)))
  Fd <- mlogit::dfidx(Fi, varying = 2:9, shape = "wide", choice = "mode")
  fit <- mlogit::mlogit(mode ~ price + catch, data = Fd, weights = w)
  expect_equal(sum(spicy:::.zero_weight_rows(fit)), 3L)
  err <- tryCatch(
    table_regression(fit, vcov = "CR1", cluster = Fi$id),
    error = function(e) e
  )
  # The fit is refused, not its variance (.refuse_mlogit_zero_weights(),
  # dev/decisions/2026-12-18-lignes-grappes-suite.md).
  expect_s3_class(err, "spicy_unsupported")
  expect_match(
    conditionMessage(err),
    "3 choice situation(s) have a weight of 0",
    fixed = TRUE
  )
})

test_that("a wrong length says where the cluster came from", {
  skip_on_cran()
  d <- zw_data()
  f0 <- lm(bwt ~ age + lwt, data = d, weights = w)
  # A vector: the two lengths a zero-weight fit takes.
  err <- tryCatch(
    table_regression(f0, vcov = "CR1", cluster = d$id[1:150]),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(
    conditionMessage(err),
    "`cluster` has length 150 but the model requires length 189.",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err),
    "per row of the fit (189, the 5 rows of zero weight included) or per row of positive weight (184)",
    fixed = TRUE
  )
  # A column read in the data of the model: the length differs only when
  # those data have changed since the fit.
  dm <- d
  f2 <- lm(bwt ~ age + lwt, data = dm, subset = age > 18)
  dm <- dm[-(1:30), ]
  err <- tryCatch(
    table_regression(f2, vcov = "CR1", cluster = ~id),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  msg <- conditionMessage(err)
  expect_match(
    msg,
    "`cluster = ~id` gives 159 values, read in the data of the model, but the model used 154 rows.",
    fixed = TRUE
  )
  expect_match(
    msg,
    "they have probably changed since the model was fitted",
    fixed = TRUE
  )
  expect_false(grepl("give the column name instead", msg, fixed = TRUE))
  err <- tryCatch(
    table_regression(f2, vcov = "CR1", cluster = "id"),
    error = function(e) e
  )
  expect_match(
    conditionMessage(err),
    "`cluster = \"id\"` gives 159 values",
    fixed = TRUE
  )
})

# A cluster whose rows all have a weight of zero holds no observation: it
# is not counted in G (G/(G-1), df = "clusters"), for any class.
zw_data_v2 <- function() {
  d <- zw_data()
  d$w[d$id == "40"] <- 0
  d
}

test_that("a cluster of zero-weight rows alone is not a cluster", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("betareg")
  skip_if_not_installed("pscl")
  skip_if_not_installed("nnet")
  skip_if_not_installed("AER")
  d <- zw_data_v2()
  dd <- d[d$w > 0, ]
  expect_equal(length(unique(dd$id)), 39L)
  f0 <- lm(bwt ~ age + lwt, data = d, weights = w)
  f1 <- lm(bwt ~ age + lwt, data = dd, weights = w)
  for (ty in c("CR0", "CR1", "CR2", "CR1S")) {
    expect_equal(
      zw_long(f0, vcov = ty, cluster = d$id, df = "clusters"),
      zw_long(f1, vcov = ty, cluster = dd$id, df = "clusters"),
      tolerance = 1e-8
    )
  }
  pairs <- list(
    function(x) MASS::polr(ord ~ age + lwt, data = x, weights = w, Hess = TRUE),
    function(x) {
      nnet::multinom(
        race ~ age + lwt,
        data = x,
        weights = w,
        trace = FALSE,
        Hess = TRUE
      )
    },
    function(x) betareg::betareg(prop ~ age + lwt, data = x, weights = w),
    function(x) pscl::zeroinfl(ftv ~ age + lwt | age, data = x, weights = w),
    function(x) pscl::hurdle(ftv ~ age + lwt | age, data = x, weights = w),
    function(x) {
      AER::ivreg(bwt ~ lwt + smoke | age + smoke + ht, data = x, weights = w)
    }
  )
  for (fitter in pairs) {
    f0 <- fitter(d)
    f1 <- fitter(dd)
    expect_equal(
      zw_long(f0, vcov = "CR1", cluster = ~id),
      zw_long(f1, vcov = "CR1", cluster = dd$id),
      tolerance = 1e-8
    )
    expect_equal(
      zw_long(f0, vcov = "CR1", cluster = ~id, df = "clusters"),
      zw_long(f1, vcov = "CR1", cluster = dd$id, df = "clusters"),
      tolerance = 1e-8
    )
  }
})

test_that("glmmTMB counts the clusters that hold an observation", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- zw_data_v2()
  dd <- d[d$w > 0, ]
  t0 <- glmmTMB::glmmTMB(
    ftv ~ age + lwt + (1 | id),
    data = d,
    weights = w,
    family = poisson
  )
  t1 <- glmmTMB::glmmTMB(
    ftv ~ age + lwt + (1 | id),
    data = dd,
    weights = w,
    family = poisson
  )
  # The default cluster (the grouping factor, 40 levels, one of them
  # without an observation) and the column: G = 39 as for the fit without
  # those rows. The two fits stop ~1e-12 apart.
  for (ty in c("CR0", "CR1")) {
    expect_equal(
      zw_long(t0, vcov = ty),
      zw_long(t1, vcov = ty),
      tolerance = 1e-8
    )
  }
  expect_equal(
    zw_long(t0, vcov = "CR1", cluster = ~id, df = "clusters"),
    zw_long(t1, vcov = "CR1", cluster = ~id, df = "clusters"),
    tolerance = 1e-8
  )
})

test_that("the jackknife and the bootstrap use the rows of positive weight", {
  skip_on_cran()
  d <- zw_data_v2()
  dd <- d[d$w > 0, ]
  pairs <- list(
    function(x) lm(bwt ~ age + lwt, data = x, weights = w),
    function(x) glm(low ~ age + lwt, data = x, weights = w, family = binomial)
  )
  for (fitter in pairs) {
    f0 <- fitter(d)
    f1 <- fitter(dd)
    expect_equal(
      zw_long(f0, vcov = "jackknife"),
      zw_long(f1, vcov = "jackknife"),
      tolerance = 1e-8
    )
    expect_equal(
      zw_long(f0, vcov = "jackknife", cluster = ~id),
      zw_long(f1, vcov = "jackknife", cluster = dd$id),
      tolerance = 1e-8
    )
    # At equal seed both draw the same rows, or the same clusters.
    set.seed(11)
    b0 <- zw_long(f0, vcov = "bootstrap", boot_n = 50)
    set.seed(11)
    b1 <- zw_long(f1, vcov = "bootstrap", boot_n = 50)
    expect_equal(b0, b1, tolerance = 1e-8)
    set.seed(12)
    b0 <- zw_long(f0, vcov = "bootstrap", boot_n = 50, cluster = ~id)
    set.seed(12)
    b1 <- zw_long(f1, vcov = "bootstrap", boot_n = 50, cluster = dd$id)
    expect_equal(b0, b1, tolerance = 1e-8)
  }
  # An offset is cut like the rows.
  expect_equal(
    zw_long(
      lm(bwt ~ age + offset(lwt), data = d, weights = w),
      vcov = "jackknife"
    ),
    zw_long(
      lm(bwt ~ age + offset(lwt), data = dd, weights = w),
      vcov = "jackknife"
    ),
    tolerance = 1e-8
  )
  # The value computed apart: the leave-one-out by hand on the rows of
  # positive weight.
  f0 <- lm(bwt ~ age + lwt, data = d, weights = w)
  th <- t(vapply(
    seq_len(nrow(dd)),
    function(i) coef(lm(bwt ~ age + lwt, data = dd[-i, ], weights = w)),
    numeric(3)
  ))
  n <- nrow(dd)
  se_lwt <- sqrt((n - 1) / n * sum((th[, "lwt"] - mean(th[, "lwt"]))^2))
  x <- as.data.frame(table_regression(f0, vcov = "jackknife", output = "long"))
  expect_equal(x$std.error[x$term == "lwt"], se_lwt, tolerance = 1e-10)
})

test_that("the screens take the cluster vector of their data under zero weights", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  d <- zw_data()
  dd <- d[d$w > 0, ]
  uv <- function(x) {
    as.data.frame(table_regression_uv(
      x,
      outcome = "bwt",
      predictors = c("age", "lwt"),
      method = "lm",
      weights = "w",
      vcov = "CR1",
      cluster = x$id,
      output = "long"
    ))
  }
  a <- uv(d)
  b <- uv(dd)
  num <- vapply(a, is.numeric, logical(1))
  expect_equal(a[num], b[num], tolerance = 1e-8)
  # A class whose estimator would be wrong says why, not a length.
  err <- tryCatch(
    table_regression_uv(
      d,
      outcome = "low",
      predictors = c("age", "lwt"),
      method = "glm",
      weights = "w",
      vcov = "CR1",
      cluster = d$id
    ),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_unsupported_vcov")
  expect_match(conditionMessage(err), "with zero weights", fixed = TRUE)
  expect_false(grepl("has length", conditionMessage(err), fixed = TRUE))
})

test_that("a cluster given to a resampler is used, and no warning says it is ignored", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mtcars)
  se <- function(...) {
    x <- as.data.frame(table_regression(fit, ..., output = "long"))
    x$std.error
  }
  expect_no_warning(j1 <- se(vcov = "jackknife", cluster = ~cyl))
  # Leave-one-cluster-out over the three cylinder groups, not over rows.
  expect_false(isTRUE(all.equal(j1, se(vcov = "jackknife"))))
  th <- t(vapply(
    unique(mtcars$cyl),
    function(g) coef(lm(mpg ~ wt, data = mtcars[mtcars$cyl != g, ])),
    numeric(2)
  ))
  expect_equal(
    j1[2],
    sqrt(2 / 3 * sum((th[, 2] - mean(th[, 2]))^2)),
    tolerance = 1e-10
  )
  set.seed(1)
  expect_no_warning(se(vcov = "bootstrap", boot_n = 20, cluster = ~cyl))
})

test_that("a cluster read from two columns is their crossing on the rows of positive weight", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  d <- zw_data()
  dd <- d[d$w > 0, ]
  f0 <- lm(bwt ~ age + lwt, data = d, weights = w)
  f1 <- lm(bwt ~ age + lwt, data = dd, weights = w)
  expect_equal(
    zw_long(f0, vcov = "CR2", cluster = ~ id:smoke),
    zw_long(f1, vcov = "CR2", cluster = interaction(dd$id, dd$smoke)),
    tolerance = 1e-8
  )
  # No cluster, or one that is not a vector, is passed through unchanged.
  expect_null(.cluster_on_weighted_rows(NULL, f0))
  expect_identical(.cluster_on_weighted_rows(list(1), f0), list(1))
})
