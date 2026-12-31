# RMST-difference and risk-difference rows of a variable the formula
# transforms: the effect of one more unit of the variable of the data, on
# the row where its AME stands.

tf_lung <- function() {
  d <- survival::lung[!is.na(survival::lung$ph.ecog), ]
  d$sex <- factor(d$sex, labels = c("m", "f"))
  d$ecog <- pmin(d$ph.ecog, 2)
  d$old <- d$age > 60
  d$w <- rep(c(0.5, 2, 1.5), length.out = nrow(d))
  d$one <- 1
  d
}

# The bases of the terms, built once on `d` as the fit builds them.
tf_designs <- function(d) {
  P <- stats::poly(d$age, 2)
  N <- splines::ns(d$age, 3)
  list(
    `log(age)` = function(a) log(a),
    `I(age/10)` = function(a) a / 10,
    `poly(age, 2)` = function(a) unclass(stats::predict(P, a)),
    `splines::ns(age, 3)` = function(a) unclass(stats::predict(N, a)),
    `age + log(age)` = function(a) cbind(a, log(a))
  )
}

# The restricted mean and the risk at 365 days of a Cox model, by hand, as a
# function of the values of the variable that moves, `x` in the data: the
# baseline hazard from the event times, the weights and the linear
# predictors `lp()` (Efron), then the curves averaged with the weights.
tf_cox_curve <- function(lp, x, d, w, horizon = 365) {
  risk <- w * exp(lp(x))
  times <- sort(unique(d$time[d$status == 2 & d$time <= horizon]))
  cumhaz <- cumsum(vapply(
    times,
    function(s) {
      dead <- d$time == s & d$status == 2
      n <- sum(dead)
      part <- (seq_len(n) - 1) / n
      sum(mean(w[dead]) / (sum(risk[d$time >= s]) - part * sum(risk[dead])))
    },
    numeric(1)
  ))
  function(a) {
    s <- colSums(w * exp(-exp(lp(a)) %o% cumhaz)) / sum(w)
    c(sum(diff(c(0, times, horizon)) * c(1, s)), 1 - s[[length(s)]])
  }
}

# The effect of one more year.
tf_cox_by_hand <- function(b, design, d, w, horizon = 365) {
  lp <- function(a) drop(cbind(design(a), d$sex == "f") %*% b)
  at <- tf_cox_curve(lp, d$age, d, w, horizon)
  at(d$age + 1) - at(d$age)
}

# The same for a Weibull model, of location `mu` and scale `sigma`.
tf_weibull_by_hand <- function(b, sigma, design, d, horizon = 365) {
  mu <- function(a) drop(cbind(1, design(a), d$sex == "f") %*% b)
  at <- function(a) {
    S <- function(t) {
      vapply(t, function(u) mean(exp(-(u * exp(-mu(a)))^(1 / sigma))), 0)
    }
    c(stats::integrate(S, 0, horizon, rel.tol = 1e-10)$value, 1 - S(horizon))
  }
  at(d$age + 1) - at(d$age)
}

# The rows of the variable `age` for one estimate type.
tf_rows <- function(fit, type = c("rmst", "risk_diff"), ...) {
  set.seed(1)
  cf <- as_regression_frame(
    fit,
    show_columns = c("b", "ame", "rmst", "risk_diff"),
    tau = 365,
    at_time = 365,
    ...
  )$coefs
  cf[cf$estimate_type %in% type, ]
}
tf_age <- function(fit, ...) {
  r <- tf_rows(fit, ...)
  r[grepl("age", r$term), ]
}

test_that("a transformed predictor has the effect of one more unit: coxph, survreg, flexsurvreg", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- tf_lung()
  Surv <- survival::Surv
  designs <- tf_designs(d)
  expect_gt(length(designs), 4L)
  for (rhs in names(designs)) {
    f <- stats::as.formula(paste("Surv(time, status) ~", rhs, "+ sex"))
    cox <- survival::coxph(f, d, weights = w)
    got <- expect_no_warning(tf_age(cox, boot_n = 3))
    expect_identical(nrow(got), 2L, info = rhs)
    expect_equal(
      got$estimate,
      tf_cox_by_hand(stats::coef(cox), designs[[rhs]], d, d$w),
      tolerance = 1e-8,
      info = rhs
    )
    expect_true(all(got$std_error > 0), info = rhs)
    aft <- survival::survreg(f, d)
    expect_equal(
      suppressWarnings(tf_age(aft, boot_n = 3))$estimate,
      tf_weibull_by_hand(stats::coef(aft), aft$scale, designs[[rhs]], d),
      tolerance = 1e-6,
      info = rhs
    )
    if (requireNamespace("flexsurv", quietly = TRUE)) {
      flex <- flexsurv::flexsurvreg(f, data = d, dist = "weibull")
      est <- flex$res.t[, "est"]
      expect_equal(
        tf_age(flex, boot_n = 2)$estimate,
        tf_weibull_by_hand(est[-1L], exp(-est[[1L]]), designs[[rhs]], d),
        tolerance = 1e-6,
        info = rhs
      )
    }
  }
})

test_that("a transformed predictor has the effect of one more unit: cph", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- tf_lung()
  Surv <- survival::Surv
  cph <- rms::cph
  rcs <- rms::rcs
  designs <- tf_designs(d)
  # rms does not fit a variable entered twice.
  designs$`age + log(age)` <- NULL
  # The basis is that of rms on the knots of the data: this test checks
  # the effect computed on it, not its values.
  knots <- attr(rcs(d$age, 4), "parms")
  designs$`rcs(age, 4)` <- function(a) {
    matrix(as.numeric(rcs(a, knots)), nrow = length(a))
  }
  for (rhs in names(designs)) {
    f <- stats::as.formula(paste("Surv(time, status) ~", rhs, "+ sex"))
    fit <- cph(f, data = d, x = TRUE, y = TRUE)
    got <- tf_age(fit, boot_n = 2)
    expect_identical(nrow(got), 2L, info = rhs)
    expect_equal(
      got$estimate,
      tf_cox_by_hand(unname(stats::coef(fit)), designs[[rhs]], d, d$one),
      tolerance = 1e-7,
      info = rhs
    )
  }
  # The option the table is made under does not code the coxph() behind.
  want <- tf_rows(fit, boot_n = 2)
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  expect_equal(tf_rows(fit, boot_n = 2), want, tolerance = 1e-6)
})

test_that("a transformed predictor has the effect of one more unit: svycoxph", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  d <- tf_lung()
  d$psu <- rep(1:12, length.out = nrow(d))
  d$g <- factor(d$ecog, labels = c("a", "b", "c"))
  Surv <- survival::Surv
  des <- survey::svydesign(~psu, weights = ~w, data = d)
  designs <- tf_designs(d)
  for (rhs in names(designs)) {
    f <- stats::as.formula(paste("Surv(time, status) ~", rhs, "+ sex"))
    fit <- survey::svycoxph(f, des)
    got <- tf_age(fit, boot_n = 12)
    expect_equal(
      got$estimate,
      tf_cox_by_hand(stats::coef(fit), designs[[rhs]], d, d$w),
      tolerance = 1e-8,
      info = rhs
    )
    expect_true(all(got$std_error > 0), info = rhs)
  }
  # A fit made under other contrasts: the same differences, no refusal.
  f <- Surv(time, status) ~ age + g
  want <- tf_rows(survey::svycoxph(f, des), boot_n = 12)
  sums <- withr::with_options(
    list(contrasts = c("contr.sum", "contr.poly")),
    survey::svycoxph(f, des)
  )
  expect_identical(names(stats::coef(sums)), c("age", "g1", "g2"))
  got <- expect_no_warning(tf_rows(sums, boot_n = 12))
  expect_gt(nrow(want), 5L)
  expect_equal(got, want, tolerance = 1e-6)
})

test_that("a difference stands on the row of the AME, term for term", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("marginaleffects")
  d <- tf_lung()
  k <- 50
  Surv <- survival::Surv
  bs <- splines::bs
  rhs <- c(
    "log(age) + sex",
    "poly(age, 2)",
    "bs(age)",
    "bs(age, df = 4)",
    "age + I(age^2)",
    "sex * log(age)",
    "log(age + 1) * wt.loss",
    "log(age * (ph.ecog + 1))",
    "factor(ecog)",
    "factor(sex)",
    "I(age - k)",
    "old",
    "scale(age)"
  )
  at <- c("term", "parent_var", "label", "factor_level_pos", "is_ref")
  for (r in rhs) {
    fit <- survival::survreg(
      stats::as.formula(paste("Surv(time, status) ~", r)),
      d
    )
    rows <- suppressWarnings(tf_rows(fit, c("ame", "rmst"), boot_n = 2))
    where <- function(type) {
      x <- rows[rows$estimate_type == type, at]
      x <- x[order(x$term, x$is_ref), ]
      rownames(x) <- NULL
      x
    }
    expect_gt(nrow(where("ame")), 0L)
    expect_equal(where("rmst"), where("ame"), info = r)
  }
  # In the table: on the header of a term of several columns.
  for (term in c("poly(age, 2)", "bs(age)")) {
    set.seed(1)
    shown <- capture.output(print(table_regression(
      survival::coxph(
        stats::as.formula(paste("Surv(time, status) ~", term)),
        d
      ),
      show_columns = c("b", "rmst", "risk_diff"),
      tau = 365,
      at_time = 365,
      boot_n = 2
    )))
    head <- startsWith(trimws(shown), paste0(term, ":"))
    expect_identical(sum(head), 1L, info = term)
    expect_length(gregexpr("[0-9][.][0-9]", shown[head])[[1L]], 2L)
    expect_length(grep("^ *(age|bs\\(age\\)) ", shown), 0L)
  }
})

test_that("the note says what the difference of a transformed predictor is", {
  skip_if_not_installed("survival")
  d <- tf_lung()
  Surv <- survival::Surv
  note <- function(f, ...) {
    set.seed(1)
    tab <- table_regression(
      survival::coxph(f, d),
      show_columns = c("b", "rmst"),
      tau = 365,
      boot_n = 2,
      ...
    )
    paste(attr(tab, "note"), collapse = " ")
  }
  said <- "Difference for a transformed predictor: per one-unit increase"
  expect_match(note(Surv(time, status) ~ log(age)), said, fixed = TRUE)
  expect_no_match(note(Surv(time, status) ~ age), said, fixed = TRUE)
  expect_no_match(note(Surv(time, status) ~ poly(age, 2)), said, fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(
    note(Surv(time, status) ~ log(age)),
    "pour une unit\u00E9 de plus de la variable elle-m\u00EAme",
    fixed = TRUE
  )
})

test_that("a term one more unit does not move has no row, and the note names it", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- tf_lung()
  Surv <- survival::Surv
  # Computed on all the rows, or without a value past the last break.
  undefined <- c("cut(age, 3)", "rank(age)", "cut(age, c(0, 60, 82))")
  for (r in undefined) {
    f <- stats::as.formula(paste("Surv(time, status) ~ sex +", r))
    fit <- survival::coxph(f, d)
    rows <- expect_no_warning(tf_rows(fit, boot_n = 2))
    expect_setequal(rows$term, c("sexm", "sexf"))
    set.seed(1)
    tab <- table_regression(
      fit,
      show_columns = c("b", "rmst"),
      tau = 365,
      boot_n = 2
    )
    expect_match(
      paste(attr(tab, "note"), collapse = " "),
      paste0("No difference for ", r, ":"),
      fixed = TRUE
    )
    alone <- survival::coxph(update(f, . ~ . - sex), d)
    expect_warning(
      tab <- table_regression(
        alone,
        show_columns = c("b", "rmst"),
        tau = 365,
        boot_n = 2
      ),
      "no predictor to contrast",
      class = "spicy_caveat"
    )
    expect_match(attr(tab, "note"), "No difference for", fixed = TRUE)
  }
})

test_that("a model without a contrast is named in a table of several", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- tf_lung()
  Surv <- survival::Surv
  ranked <- survival::coxph(Surv(time, status) ~ rank(age), d)
  bare <- survival::coxph(Surv(time, status) ~ sex, d)
  said <- function(models, where) {
    expect_warning(
      table_regression(
        models,
        show_columns = c("b", "rmst"),
        tau = 365,
        boot_n = 2
      ),
      paste0("risk-difference columns", where, ": no predictor to contrast."),
      fixed = TRUE,
      class = "spicy_caveat"
    )
  }
  said(list(bare = bare, ranked = ranked), " (ranked)")
  said(ranked, "")
})

test_that("each level of factor(x) is contrasted, and tau = 'minmax' reads its levels", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- tf_lung()
  d$g <- factor(d$ecog)
  Surv <- survival::Surv
  inline <- survival::coxph(Surv(time, status) ~ age + factor(ecog), d)
  column <- survival::coxph(Surv(time, status) ~ age + g, d)
  got <- tf_rows(inline, boot_n = 3)
  want <- tf_rows(column, boot_n = 3)
  expect_identical(got$term, sub("^g", "factor(ecog)", want$term))
  num <- c("estimate", "std_error")
  expect_gt(nrow(want), 7L)
  expect_equal(got[num], want[num], tolerance = 1e-8)
  tau <- function(fit) {
    fr <- as_regression_frame(
      fit,
      show_columns = "rmst",
      tau = "minmax",
      boot_n = 2
    )
    fr$info$extras$survival_estimands$tau
  }
  expect_equal(tau(inline), tau(column))
  expect_equal(tau(inline), min(tapply(d$time, d$g, max)))
  # A constant of the formula stands outside the data.
  k <- 50
  shifted <- survival::coxph(Surv(time, status) ~ I(age - k), d)
  plain <- survival::coxph(Surv(time, status) ~ age, d)
  expect_equal(
    tf_rows(shifted, boot_n = 2)$estimate,
    tf_rows(plain, boot_n = 2)$estimate,
    tolerance = 1e-8
  )
  # A logical.
  both <- list(
    survival::coxph(Surv(time, status) ~ old, d),
    survival::coxph(Surv(time, status) ~ factor(old), d)
  )
  est <- lapply(both, function(m) {
    r <- tf_rows(m, boot_n = 2)
    r$estimate[!r$is_ref]
  })
  expect_length(est[[1L]], 2L)
  expect_lt(est[[1L]][[1L]], 0)
  expect_equal(est[[1L]], est[[2L]], tolerance = 1e-10)
})

test_that("a number read by factor() and by another term has the levels", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- tf_lung()
  Surv <- survival::Surv
  # The mean survival with everyone at the level `j`.
  cox <- survival::coxph(Surv(time, status) ~ factor(ecog) + ecog:age, d)
  lp <- function(j) drop(cbind(j == 1, j == 2, j * d$age) %*% stats::coef(cox))
  cox_at <- tf_cox_curve(lp, d$ecog, d, rep(1, nrow(d)))
  aft <- survival::survreg(Surv(time, status) ~ factor(ecog) + ecog:age, d)
  aft_at <- function(j) {
    mu <- stats::predict(aft, transform(d, ecog = j), type = "lp")
    S <- function(t) {
      vapply(t, function(u) mean(exp(-(u * exp(-mu))^(1 / aft$scale))), 0)
    }
    c(stats::integrate(S, 0, 365, rel.tol = 1e-10)$value, 1 - S(365))
  }
  for (m in list(list(cox, cox_at), list(aft, aft_at))) {
    got <- tf_rows(m[[1L]], boot_n = 2)
    for (j in 1:2) {
      row <- got[got$term == paste0("factor(ecog)", j), ]
      expect_identical(row$estimate_type, c("rmst", "risk_diff"))
      expect_equal(row$estimate, m[[2L]](j) - m[[2L]](0), tolerance = 1e-6)
    }
    expect_identical(got$is_ref[got$term == "factor(ecog)0"], c(TRUE, TRUE))
    expect_false(any(got$term == "ecog"))
  }
})

test_that("a replicate that lost the reference level is not counted", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- tf_lung()
  # Two subjects of the first level: one replicate in seven has none.
  d$arm <- ifelse(d$sex == "m", "b", "c")
  d$arm[order(-d$time)[1:2]] <- "a"
  d$arm[d$time < 60 & d$status == 2][1L] <- "a"
  fit <- survival::coxph(survival::Surv(time, status) ~ arm, d)
  set.seed(3)
  out <- .coxph_estimand_rows(
    fit,
    model_id = "M1",
    outcome = NA_character_,
    show_columns = "rmst",
    tau = 365,
    boot_n = 60
  )
  expect_lt(out$boot_valid, 60L)
  expect_gt(out$boot_valid, 40L)
})

test_that("the reference of a factor coded against another level has one row", {
  skip_if_not_installed("survival")
  d <- tf_lung()
  stats::contrasts(d$sex) <- stats::contr.treatment(2, base = 2)
  set.seed(1)
  shown <- capture.output(print(table_regression(
    survival::coxph(survival::Surv(time, status) ~ sex, d),
    show_columns = c("b", "rmst"),
    tau = 365,
    boot_n = 2
  )))
  expect_length(grep("^ +m ", shown), 1L)
  expect_length(grep("^ +f ", shown), 1L)
})
