# ---------------------------------------------------------------------------
# The rows of an lme or gls (.nlme_get_data()).
#
# nlme::getData() drops the positions of `na.action` from the whole data
# before it applies `subset`, while those positions count in the frame
# that `subset` has already restricted. With `subset` and a dropped row it
# returns rows the model did not use (nlme 3.1-173), and with na.exclude it
# drops nothing. .nlme_get_data() reads the rows by the names the fit
# keeps, and every number computed from the data is checked here
# against the same model fitted on the rows cleaned by hand (no `subset`,
# no NA): the two fits must give the same frame.
# ---------------------------------------------------------------------------

.rows_data <- function() {
  d <- as.data.frame(nlme::Orthodont)
  d$Subject <- factor(as.character(d$Subject))
  d$Sex <- factor(as.character(d$Sex), levels = c("Male", "Female"))
  rownames(d) <- paste0("r", seq_len(nrow(d)))
  set.seed(11)
  d$site <- factor(sample(c("A", "B"), nrow(d), TRUE, prob = c(0.7, 0.3)))
  d$distance[c(3, 10, 41, 77, 100)] <- NA
  d
}

# The rows the model uses, cleaned by hand.
.rows_clean <- function(d, keep) {
  keep <- keep &
    stats::complete.cases(d[, c("distance", "age", "Sex", "Subject")])
  out <- d[keep, ]
  out$Subject <- factor(as.character(out$Subject))
  out
}

# Every number of two frames, coefficient rows and fit statistics.
.expect_same_frame <- function(a, b) {
  ca <- a$coefs
  cb <- b$coefs
  expect_identical(
    paste(ca$term, ca$estimate_type),
    paste(cb$term, cb$estimate_type)
  )
  for (col in names(ca)[vapply(ca, is.numeric, logical(1))]) {
    expect_equal(ca[[col]], cb[[col]], tolerance = 1e-6, info = col)
  }
  fa <- unlist(a$info$fit_stats)
  fb <- unlist(b$info$fit_stats)
  expect_equal(fa[names(fb)], fb, tolerance = 1e-6)
  expect_identical(a$info$n_obs, b$info$n_obs)
  expect_identical(a$info$n_groups, b$info$n_groups)
}

.rows_frame <- function(fit, ...) {
  as_regression_frame(
    fit,
    show_columns = c("b", "se", "p", "ame", "ame_se", "ame_p", "partial_chi2"),
    ...
  )
}

test_that("an lme with subset and dropped rows reads the rows of its model", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- .rows_data()
  fit <- nlme::lme(
    distance ~ age * Sex,
    random = ~ 1 | Subject,
    data = d,
    subset = age > 8,
    na.action = na.omit
  )
  dc <- .rows_clean(d, d$age > 8)
  got <- .nlme_get_data(fit)
  expect_identical(rownames(got), rownames(dc))
  expect_false(anyNA(got$distance))
  ref <- nlme::lme(distance ~ age * Sex, random = ~ 1 | Subject, data = dc)
  a <- .rows_frame(fit, standardized = "refit")
  b <- .rows_frame(ref, standardized = "refit")
  expect_true(any(a$coefs$estimate_type == "beta"))
  .expect_same_frame(a, b)
  # The test of the random effects, a refit on the rows of the model.
  lr <- function(f) {
    t <- as.data.frame(table_regression(
      f,
      show_columns = c("b", "se"),
      re_test = "lrt",
      output = "long"
    ))
    t[t$estimate_type == "vc", c("statistic", "p.value")]
  }
  expect_false(anyNA(lr(fit)$statistic[1L]))
  # Values computed outside spicy: the SE of age in summary(ref)$tTable,
  # and the beta of age of the same model refitted by hand with distance
  # and age z-scored on the rows of the model.
  b_age <- a$coefs[a$coefs$term == "age", ]
  expect_equal(
    b_age$std_error[b_age$estimate_type == "B"],
    0.1192241775,
    tolerance = 1e-8
  )
  expect_equal(
    b_age$estimate[b_age$estimate_type == "beta"],
    0.5279223424,
    tolerance = 1e-6
  )
  expect_equal(lr(fit), lr(ref), tolerance = 1e-6)
})

test_that("a subset on a factor, na.exclude, and NA in a predictor and the group", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- .rows_data()
  dc <- .rows_clean(d, d$site == "A")
  ref <- nlme::lme(distance ~ age * Sex, random = ~ 1 | Subject, data = dc)
  b <- .rows_frame(ref, standardized = "refit")
  for (na_fun in list(na.omit, na.exclude)) {
    fit <- nlme::lme(
      distance ~ age * Sex,
      random = ~ 1 | Subject,
      data = d,
      subset = site == "A",
      na.action = na_fun
    )
    expect_identical(rownames(.nlme_get_data(fit)), rownames(dc))
    .expect_same_frame(.rows_frame(fit, standardized = "refit"), b)
  }
  # na.exclude without subset: getData() keeps the NA rows.
  fit <- nlme::lme(
    distance ~ age,
    random = ~ 1 | Subject,
    data = d,
    na.action = na.exclude
  )
  expect_identical(
    rownames(.nlme_get_data(fit)),
    rownames(d)[!is.na(d$distance)]
  )
  # NA in a predictor and in the grouping factor.
  d2 <- d
  d2$age[c(6, 50, 90)] <- NA
  d2$Subject[c(20, 61)] <- NA
  dc2 <- .rows_clean(d2, d2$site == "A")
  fit2 <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 1 | Subject,
    data = d2,
    subset = site == "A",
    na.action = na.omit
  )
  ref2 <- nlme::lme(distance ~ age + Sex, random = ~ 1 | Subject, data = dc2)
  expect_identical(rownames(.nlme_get_data(fit2)), rownames(dc2))
  .expect_same_frame(
    .rows_frame(fit2, standardized = "refit"),
    .rows_frame(ref2, standardized = "refit")
  )
  # `subset` written as a one-sided formula, as nlme takes it too.
  fit3 <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 1 | Subject,
    data = d2,
    subset = ~ site == "A",
    na.action = na.omit
  )
  expect_identical(rownames(.nlme_get_data(fit3)), rownames(dc2))
})

test_that("a cluster-robust variance takes its cluster on the rows of the model", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("clubSandwich")
  d <- .rows_data()
  d$Sex[c(15, 70)] <- NA
  fit <- nlme::lme(
    distance ~ age * Sex,
    random = ~ 1 | Subject,
    data = d,
    na.action = na.omit
  )
  ref <- nlme::lme(
    distance ~ age * Sex,
    random = ~ 1 | Subject,
    data = .rows_clean(d, TRUE)
  )
  # The column name of the cluster, read from the data of the call: one
  # value per row of the model.
  se <- function(f) {
    t <- as.data.frame(table_regression(
      f,
      vcov = "CR2",
      cluster = "Subject",
      show_columns = c("b", "se", "p"),
      output = "long"
    ))
    t[t$estimate_type == "B", c("term", "std.error", "df", "p.value")]
  }
  expect_equal(se(fit), se(ref), tolerance = 1e-6)
})

test_that("a gls with subset and dropped rows reads the rows of its model", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- .rows_data()
  dc <- .rows_clean(d, d$site == "A")
  fit <- nlme::gls(
    distance ~ age * Sex,
    data = d,
    subset = site == "A",
    na.action = na.omit,
    correlation = nlme::corCompSymm(form = ~ 1 | Subject)
  )
  ref <- nlme::gls(
    distance ~ age * Sex,
    data = dc,
    correlation = nlme::corCompSymm(form = ~ 1 | Subject)
  )
  expect_identical(rownames(.nlme_get_data(fit)), rownames(dc))
  sc <- c("b", "se", "p", "ame", "ame_se", "ame_p")
  .expect_same_frame(
    as_regression_frame(fit, show_columns = sc),
    as_regression_frame(ref, show_columns = sc)
  )
})

# A gls fitted on local data, the data changed after the fit by `change`.
.rows_after <- function(change, subset = FALSE) {
  local({
    dd <- .rows_data()
    fit <- if (subset) {
      nlme::gls(
        distance ~ age + Sex,
        data = dd,
        subset = site == "A",
        na.action = na.omit
      )
    } else {
      nlme::gls(distance ~ age + Sex, data = dd, na.action = na.omit)
    }
    dd <- change(dd)
    fit
  })
}

.data_warning <- function(fit) {
  w <- NULL
  withCallingHandlers(
    table_regression(fit),
    spicy_fallback = function(cnd) {
      w <<- c(w, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  w
}

test_that("data changed since the fit are data not found", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  msg <- "that object has changed or no longer exists"
  # Rows the model used are gone.
  fit <- .rows_after(function(dd) dd[-(1:4), ])
  expect_null(.nlme_get_data(fit))
  expect_match(.data_warning(fit), msg, fixed = TRUE)
  # The response changed, same rows.
  fit <- .rows_after(function(dd) {
    dd$distance[5] <- dd$distance[5] + 1
    dd
  })
  expect_null(.nlme_get_data(fit))
  expect_match(.data_warning(fit), msg, fixed = TRUE)
  # A predictor changed in place.
  fit <- .rows_after(function(dd) {
    dd$age <- log(dd$age)
    dd
  })
  expect_null(.nlme_get_data(fit))
  expect_match(.data_warning(fit), msg, fixed = TRUE)
  # A predictor is gone: the prediction cannot be computed, and a
  # variable of the formula is no longer a column.
  fit <- .rows_after(function(dd) {
    dd$Sex <- NULL
    dd
  })
  expect_null(.nlme_get_data(fit))
  expect_match(.data_warning(fit), msg, fixed = TRUE)
  # The name of the data now holds something else than a data frame.
  expect_null(.nlme_get_data(.rows_after(function(dd) 1)))
  # A call without `data`: the variables are vectors where the model was
  # fitted, read as long as they are those of the fit.
  yv <- c(5.1, 4.2, 6.3, 5.8, 7.0, 6.1, 5.5, 6.9)
  xv <- c(1, 2, 3, 4, 5, 6, 7, 8)
  g_nodata <- nlme::gls(yv ~ xv)
  expect_equal(.nlme_get_data(g_nodata), data.frame(yv = yv, xv = xv))
  yv <- yv + 1
  expect_null(.nlme_get_data(g_nodata))
})

test_that("rows read by name survive a sort, a dropped unused row, a dropped column", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- .rows_data()
  used <- rownames(d)[d$site == "A" & !is.na(d$distance)]
  # Sorted otherwise after the fit: the rows of the model, in its order.
  fit <- .rows_after(function(dd) dd[order(dd$age, dd$distance), ], TRUE)
  got <- .nlme_get_data(fit)
  expect_identical(rownames(got), used)
  expect_equal(got$distance, d[used, "distance"])
  # A row the model did not use, removed after the fit.
  unused <- which(d$site == "B")[1L]
  fit <- .rows_after(function(dd) dd[-unused, ], TRUE)
  expect_identical(rownames(.nlme_get_data(fit)), used)
  # The column of `subset` removed after the fit.
  fit <- .rows_after(
    function(dd) {
      dd$site <- NULL
      dd
    },
    TRUE
  )
  expect_identical(rownames(.nlme_get_data(fit)), used)
})

test_that("a fit on every row of its data reads the data as they are", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- as.data.frame(nlme::Orthodont)
  attr(d$age, "units") <- "years"
  attr(d, "source") <- "nlme"
  g <- nlme::gls(distance ~ age + Sex, data = d)
  expect_identical(.nlme_get_data(g), d)
  m <- nlme::lme(distance ~ age + Sex, random = ~ 1 | Subject, data = d)
  expect_identical(.nlme_get_data(m), d)
})

test_that("a global object of the same name and size is not read", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  nm <- "d_rows_shadow"
  skip_if(exists(nm, envir = globalenv(), inherits = FALSE))
  # The global object: Orthodont as it is.
  assign(nm, as.data.frame(nlme::Orthodont), envir = globalenv())
  withr::defer(rm(list = nm, envir = globalenv()))
  # The local data: the same rows in another order, another response.
  loc <- as.data.frame(nlme::Orthodont)
  set.seed(2)
  loc <- loc[sample(nrow(loc)), ]
  loc$distance <- loc$distance + stats::rnorm(nrow(loc), 0, 2)
  rownames(loc) <- NULL
  inside <- function(d_rows_shadow, kind) {
    if (kind == "gls") {
      nlme::gls(
        distance ~ age + Sex,
        data = d_rows_shadow,
        correlation = nlme::corCompSymm(form = ~ 1 | Subject)
      )
    } else {
      nlme::lme(
        distance ~ age + Sex,
        random = ~ 1 | Subject,
        data = d_rows_shadow,
        keep.data = FALSE
      )
    }
  }
  g_in <- inside(loc, "gls")
  m_in <- inside(loc, "lme")
  expect_equal(.nlme_get_data(g_in)$distance, loc$distance)
  expect_equal(.nlme_get_data(m_in)$distance, loc$distance)
  g_top <- nlme::gls(
    distance ~ age + Sex,
    data = loc,
    correlation = nlme::corCompSymm(form = ~ 1 | Subject)
  )
  m_top <- nlme::lme(distance ~ age + Sex, random = ~ 1 | Subject, data = loc)
  sc <- c("b", "se", "p", "ame", "ame_se", "ame_p")
  .expect_same_frame(
    as_regression_frame(g_in, show_columns = sc),
    as_regression_frame(g_top, show_columns = sc)
  )
  a <- .rows_frame(m_in, standardized = "refit")
  .expect_same_frame(a, .rows_frame(m_top, standardized = "refit"))
  # Oracle computed outside spicy, additive model: B * sd(age) / sd(y) on
  # the local data, B = 0.6223018148 (nlme::fixef(m_top)).
  beta_age <- a$coefs$estimate[
    a$coefs$estimate_type == "beta" & a$coefs$term == "age"
  ]
  expect_equal(beta_age, 0.360603, tolerance = 1e-5)
})

test_that("a predictor kept outside the data is read with their rows", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("marginaleffects")
  nm <- "x_rows_outside"
  skip_if(exists(nm, envir = globalenv(), inherits = FALSE))
  d <- .rows_data()
  set.seed(5)
  d[[nm]] <- round(stats::rnorm(nrow(d)), 2)
  assign(nm, d[[nm]], envir = globalenv())
  withr::defer(rm(list = nm, envir = globalenv()))
  fits <- function(dd) {
    list(
      nlme::gls(distance ~ age + x_rows_outside, dd, na.action = na.omit),
      nlme::lme(
        distance ~ age + x_rows_outside,
        data = dd,
        random = ~ 1 | Subject,
        na.action = na.omit
      )
    )
  }
  # Every row used, then five dropped: the variable, which nlme finds in the
  # workspace, is longer than the rows of the fit.
  for (dd in list(d[!is.na(d$distance), ], d)) {
    assign(nm, dd[[nm]], envir = globalenv())
    outside <- fits(dd[setdiff(names(dd), nm)])
    twins <- fits(dd)
    for (k in 1:2) {
      expect_no_warning(got <- .rows_frame(outside[[k]]))
      ame <- got$coefs$estimate_type == "ame"
      expect_setequal(got$coefs$term[ame], c("age", nm))
      .expect_same_frame(got, .rows_frame(twins[[k]]))
    }
  }
})

test_that("a tibble with subset and NA gives the rows of the model", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("tibble")
  d <- .rows_data()
  dc <- .rows_clean(d, d$site == "A")
  tb <- tibble::as_tibble(d)
  m <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 1 | Subject,
    data = tb,
    subset = site == "A",
    na.action = na.omit
  )
  g <- nlme::gls(
    distance ~ age + Sex,
    data = tb,
    subset = site == "A",
    na.action = na.omit
  )
  # A tibble numbers its rows, and numbers them again once indexed: the
  # rows are compared by their values.
  for (f in list(m, g)) {
    got <- .nlme_get_data(f)
    expect_equal(got$distance, dc$distance)
    expect_equal(got$age, dc$age)
    expect_identical(as.character(got$Subject), as.character(dc$Subject))
  }
  m_ref <- nlme::lme(distance ~ age + Sex, random = ~ 1 | Subject, data = dc)
  .expect_same_frame(
    .rows_frame(m, standardized = "refit"),
    .rows_frame(m_ref, standardized = "refit")
  )
})

test_that("the data of a gls with a logical response are found", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("nlme")
  d <- transform(mtcars, l = am == 1, g = factor(gear))
  rows <- function(fit) {
    expect_no_warning(tab <- table_regression(fit))
    td <- as.data.frame(broom::tidy(tab))
    td[setdiff(names(td), "outcome")]
  }
  td <- rows(nlme::gls(l ~ wt + g, data = d))
  expect_true("g" %in% td$factor_term)
  expect_equal(td, rows(nlme::gls(am ~ wt + g, data = d)))
})

# Their model frame is built from their data: a term of several columns, a
# matrix, and the random slope of a factor take the rows and the labels they
# have in lm() and lmer().
test_that("gls and lme name the rows of their terms as lm and lmer do", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  set.seed(8)
  n <- 200L
  d <- data.frame(g = gl(20, 10), x = rnorm(n), z = rnorm(n))
  d$k <- factor(rep(c("lo", "hi"), n / 2))
  d$m <- cbind(a = rnorm(n), b = rnorm(n))
  # A factor of the random part alone.
  d$r <- factor(rep(c("in", "in", "out", "out"), n / 4))
  slope <- rnorm(20)[d$g] * (d$r == "out")
  d$y <- d$x + rnorm(20)[d$g] + slope + rnorm(n)
  labels <- c(x = "Age", k = "Kind", m = "Mark")
  rows <- function(fits, ...) {
    expect_no_warning(tab <- table_regression(fits, labels = labels, ...))
    tab$Variable
  }
  f <- y ~ poly(x, 2) + m + k + poly(z, 2):k
  lm_fit <- stats::lm(f, data = d)
  gls_fit <- nlme::gls(f, data = d)
  want <- rows(lm_fit, show_fit_stats = FALSE)
  expect_true(all(c("Age:", "Mark:", "Kind:") %in% want))
  expect_identical(rows(gls_fit, show_fit_stats = FALSE), want)
  # Side by side, each term has one set of rows.
  expect_identical(rows(list(lm_fit, gls_fit), show_fit_stats = FALSE), want)

  labels <- c(labels, r = "Ring")
  lme_fit <- nlme::lme(f, data = d, random = ~ r | g)
  lmer_fit <- lme4::lmer(update(f, . ~ . + (r | g)), data = d)
  want <- suppressMessages(rows(lmer_fit))
  expect_true(all(c("Age:", "\u03C3 g Ring: out") %in% trimws(want)))
  expect_identical(rows(lme_fit), want)
})
