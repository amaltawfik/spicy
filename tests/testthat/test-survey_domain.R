# ---------------------------------------------------------------------------
# A svyglm or a svyolr fitted on a domain of its design. subset() drops the
# rows outside the domain or, on a calibrated, post-stratified or raked
# design, keeps them with a weight of 0. The AME are averaged over the rows of
# the domain, for the levels it holds.
#
# The reference is written by hand: the effect of each row of the domain,
# averaged with the weights of the design, and the delta method on the
# variance survey gives the coefficients.
# ---------------------------------------------------------------------------

dom_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("marginaleffects")
}

dom_api <- function() {
  data(api, package = "survey", envir = environment())
  transform(
    apiclus1,
    award = as.integer(awards == "Yes"),
    grade = cut(
      api00,
      c(0, 600, 700, 1000),
      labels = c("low", "mid", "high"),
      ordered_result = TRUE
    )
  )
}

dom_design <- function(d = dom_api()) {
  survey::svydesign(ids = ~dnum, weights = ~pw, data = d, fpc = ~fpc)
}

# The same weights within each type of school.
dom_poststratified <- function(design = dom_design()) {
  types <- data.frame(stype = c("E", "H", "M"), Freq = c(4421, 755, 1018))
  survey::postStratify(design, ~stype, types)
}

# Weights that vary within each type of school.
dom_raked <- function(design = dom_design()) {
  survey::rake(
    design,
    list(~stype, ~sch.wide),
    list(
      data.frame(stype = c("E", "H", "M"), Freq = c(4421, 755, 1018)),
      data.frame(sch.wide = c("No", "Yes"), Freq = c(1072, 5122))
    )
  )
}

# survey warns that a gaussian or quasi-likelihood fit leaves the rows of zero
# weight out of its dispersion.
dom_glm <- function(..., family = stats::quasibinomial()) {
  suppressWarnings(survey::svyglm(..., family = family))
}

# The AME of the table, a row each.
dom_ame <- function(fit, ...) {
  rows <- as.data.frame(
    table_regression(
      fit,
      show_columns = c("b", "ame", "ame_se"),
      output = "long",
      ...
    )
  )
  rows <- rows[rows$estimate_type == "ame" & !rows$is_reference %in% TRUE, ]
  data.frame(
    term = rows$term,
    level = as.character(rows[["outcome_level"]] %||% rep(NA, nrow(rows))),
    est = rows$estimate,
    se = rows$std.error
  )
}

# The AME by hand on the rows `d` of the domain, of weights `w`. `cdf` is that
# of a svyolr.
dom_by_hand <- function(fit, d, w, cdf = stats::plogis) {
  d <- droplevels(d)
  tt <- stats::delete.response(stats::terms(fit))
  ordinal <- inherits(fit, "svyolr")
  # No coefficient of a level the domain leaves out.
  slopes <- fit$coefficients[!is.na(fit$coefficients)]
  b <- c(slopes, fit$zeta)
  # The mean of each row: E(Y), or the probability of each category.
  mean_of <- function(nd, b) {
    mf <- stats::model.frame(tt, nd, xlev = fit$xlevels)
    X <- stats::model.matrix(tt, mf, fit$contrasts)
    X <- X[, names(slopes), drop = FALSE]
    eta <- drop(X %*% b[seq_along(slopes)])
    if (!ordinal) {
      return(cbind(fit$family$linkinv(eta + (stats::model.offset(mf) %||% 0))))
    }
    p <- cdf(outer(-eta, b[-seq_along(slopes)], "+"))
    cbind(p, 1) - cbind(0, p)
  }
  effect <- function(term, hi, lo, h = 1) {
    ame <- function(b) {
      colSums(w * (mean_of(hi, b) - mean_of(lo, b))) / (h * sum(w))
    }
    J <- vapply(
      seq_along(b),
      function(j) {
        e <- replace(numeric(length(b)), j, 1e-5 * max(1, abs(b[[j]])))
        (ame(b + e) - ame(b - e)) / (2 * e[[j]])
      },
      ame(b)
    )
    J <- matrix(J, ncol = length(b))
    V <- as.matrix(stats::vcov(fit))[names(b), names(b)]
    data.frame(
      term = term,
      level = if (ordinal) fit$lev else NA_character_,
      est = ame(b),
      se = sqrt(rowSums((J %*% V) * J))
    )
  }
  out <- lapply(all.vars(tt), function(v) {
    x <- d[[v]]
    if (is.numeric(x)) {
      h <- 1e-4 * diff(range(x))
      hi <- lo <- d
      hi[[v]] <- x + h / 2
      lo[[v]] <- x - h / 2
      return(effect(v, hi, lo, h))
    }
    at <- function(l) replace(d, v, factor(l, levels(x)))
    base <- at(levels(x)[1L])
    do.call(
      rbind,
      lapply(levels(x)[-1L], function(l) {
        effect(paste0(v, l), at(l), base)
      })
    )
  })
  do.call(rbind, out)
}

# The AME of the table are those of the rows `d`, of weights `w`.
expect_domain <- function(fit, d, w, label, se = 1e-3) {
  got <- dom_ame(fit)
  hand <- dom_by_hand(fit, d, w)
  expect_gt(nrow(hand), 0L)
  key <- function(a) paste(a$term, a$level)
  expect_setequal(key(got), key(hand))
  hand <- hand[match(key(got), key(hand)), ]
  expect_equal(got$est, hand$est, tolerance = 1e-5, info = label)
  expect_equal(got$se, hand$se, tolerance = se, info = label)
}

test_that("the AME of a domain of a calibrated design are those of its rows", {
  dom_skip()
  d <- dom_api()
  # Equal weights in the domain, and rows outside it far from its own.
  ps <- dom_poststratified()
  high <- d$stype == "H"
  fit <- dom_glm(award ~ meals, subset(ps, stype == "H"))
  expect_identical(sum(fit$prior.weights != 0), sum(high))
  expect_length(fit$prior.weights, nrow(d))
  expect_domain(fit, d[high, ], stats::weights(ps)[high], "post-stratified")
  # Unequal ones, by subset() or in the call.
  raked <- dom_raked()
  primary <- d$stype == "E"
  w <- stats::weights(raked)[primary]
  expect_gt(stats::sd(w), 0)
  expect_domain(
    dom_glm(award ~ ell + meals, subset(raked, stype == "E")),
    d[primary, ],
    w,
    "raked, logistic"
  )
  expect_domain(
    suppressWarnings(
      survey::svyglm(api00 ~ ell * meals, raked, subset = stype == "E")
    ),
    d[primary, ],
    w,
    "raked, subset = "
  )
  # Rows without a value, in the domain and out of it.
  d$ell[c(which(primary)[c(1, 60)], which(!primary)[c(1, 20)])] <- NA
  raked <- dom_raked(dom_design(d))
  kept <- primary & !is.na(d$ell)
  expect_domain(
    dom_glm(award ~ ell + meals, subset(raked, stype == "E")),
    d[kept, ],
    stats::weights(raked)[kept],
    "raked, missing values"
  )
})

test_that("the weights 0 / 1 of a design leave out the rows of weight 0", {
  dom_skip()
  withr::local_seed(1)
  n <- 400L
  d <- data.frame(zone = rep(c("in", "out"), each = n / 2))
  d$x <- stats::rnorm(n) + 4 * (d$zone == "out")
  d$y <- stats::rbinom(n, 1, stats::plogis(d$x - 1))
  d$inside <- as.numeric(d$zone == "in")
  fit <- dom_glm(y ~ x, survey::svydesign(~1, weights = ~inside, data = d))
  own <- d[d$inside == 1, ]
  expect_domain(fit, own, rep(1, nrow(own)), "0 / 1")
  # Far from the average over every row.
  p <- stats::fitted(fit)
  every <- stats::coef(fit)[["x"]] * mean(p * (1 - p))
  expect_gt(dom_ame(fit)$est / every, 1.2)
})

test_that("a level the domain leaves out has no AME, and the others have theirs", {
  dom_skip()
  d <- dom_api()
  design <- dom_design(d)
  kept <- d$stype != "M"
  own <- d[kept, ]
  logistic <- function(design) dom_glm(award ~ stype + ell, design)
  part <- subset(design, stype != "M")
  expect_domain(logistic(part), own, own$pw, "subset()")
  expect_domain(
    survey::svyglm(api00 ~ stype + ell, part),
    own,
    own$pw,
    "gaussian"
  )
  expect_domain(
    survey::svyglm(
      award ~ stype + ell,
      design,
      subset = stype != "M",
      family = stats::quasibinomial()
    ),
    own,
    own$pw,
    "subset = "
  )
  # The reference level, the first of the domain.
  expect_identical(
    dom_ame(survey::svyglm(
      api00 ~ stype + ell,
      subset(design, stype != "E")
    ))$term,
    c("stypeM", "ell")
  )
  replicates <- survey::as.svrepdesign(design)
  expect_domain(
    logistic(subset(replicates, stype != "M")),
    own,
    own$pw,
    "replicate weights"
  )
  # A level of no row of the design.
  d$stype <- factor(d$stype, c("E", "H", "M", "none"))
  expect_domain(logistic(dom_design(d)), d, d$pw, "no row")
})

test_that("the rows of weight 0 may hold a level the domain leaves out", {
  dom_skip()
  d <- dom_api()
  kept <- d$stype != "M"
  raked <- dom_raked()
  fit <- dom_glm(award ~ stype + ell, subset(raked, stype != "M"))
  # No warning of predict() for these rows.
  expect_no_warning(expect_domain(
    fit,
    d[kept, ],
    stats::weights(raked)[kept],
    "raked"
  ))
})

test_that("a svyolr on a domain without a level has the AME of the others", {
  dom_skip()
  d <- dom_api()
  own <- d[d$stype != "M", ]
  # survey warns that it drops the column of the level.
  fit <- suppressWarnings(survey::svyolr(
    grade ~ stype + ell,
    subset(dom_design(d), stype != "M")
  ))
  expect_true("M" %in% fit$xlevels$stype)
  expect_domain(fit, own, own$pw, "svyolr", se = 5e-3)
})

test_that("the rows of a domain are found in every kind of design", {
  dom_skip()
  # The replicates of a tibble number their rows again.
  d <- dom_api()
  d$ell[c(3, 50, 120)] <- NA
  kept <- d$stype != "M" & !is.na(d$ell)
  replicates <- survey::as.svrepdesign(dom_design(tibble::as_tibble(d)))
  expect_domain(
    dom_glm(award ~ stype + ell, subset(replicates, stype != "M")),
    d[kept, ],
    d$pw[kept],
    "tibble"
  )
  # A two-phase design holds its data elsewhere.
  data(api, package = "survey", envir = environment())
  strat <- transform(
    apistrat,
    award = as.integer(awards == "Yes"),
    second = stype == "H" | seq_along(stype) %% 5 < 3
  )
  phases <- survey::twophase(
    id = list(~1, ~1),
    subset = ~second,
    data = strat,
    strata = list(NULL, ~stype)
  )
  own <- strat[strat$second, ]
  kept <- own$stype != "M"
  expect_domain(
    dom_glm(award ~ ell + meals, subset(phases, stype != "M")),
    own[kept, ],
    stats::weights(phases)[kept],
    "two phases"
  )
})

test_that("a standard deviation is that of the domain", {
  dom_skip()
  d <- dom_api()
  raked <- dom_raked()
  own <- d[d$stype == "E", ]
  w <- stats::weights(raked)[d$stype == "E"]
  fit <- dom_glm(
    api00 ~ ell + meals,
    subset(raked, stype == "E"),
    family = stats::gaussian()
  )
  m <- stats::weighted.mean(own$ell, w)
  s <- sqrt(sum(w * (own$ell - m)^2) / sum(w) * length(w) / (length(w) - 1))
  ame <- dom_ame(fit, ame_type = "sd")
  expect_equal(
    ame$est[ame$term == "ell"],
    stats::coef(fit)[["ell"]] * s,
    tolerance = 1e-6
  )
})

test_that("a cloglog svyolr has the AME of the link of its probabilities", {
  dom_skip()
  d <- dom_api()
  d$meals <- d$meals / 25
  design <- dom_design(d)
  kept <- d$stype != "M"
  raked <- dom_raked(design)
  replicates <- survey::as.svrepdesign(design)
  cases <- list(
    domain = list(subset(design, stype != "M"), d[kept, ], d$pw[kept]),
    calibrated = list(raked, d, stats::weights(raked)),
    replicates = list(replicates, d, d$pw),
    "domain, replicates" = list(
      subset(replicates, stype != "M"),
      d[kept, ],
      d$pw[kept]
    )
  )
  cdfs <- list(
    cloglog = function(u) -expm1(-exp(u)),
    loglog = function(u) exp(-exp(-u))
  )
  for (how in names(cases)) {
    case <- cases[[how]]
    fit <- suppressWarnings(survey::svyolr(
      grade ~ meals,
      case[[1L]],
      method = "cloglog",
      start = c(0, -1, 1)
    ))
    eta <- outer(-case[[2L]]$meals * fit$coefficients, fit$zeta, "+")
    cumulated <- fit$fitted.values[, "low"] + fit$fitted.values[, "mid"]
    gap <- vapply(cdfs, function(f) max(abs(f(eta)[, 2L] - cumulated)), 1)
    expect_lt(min(gap), 1e-8)
    expect_gt(max(gap), 1e-2)
    link <- names(which.min(gap))
    # survey (4.5) fits the loglog link without replicate weights.
    if (link == "loglog") {
      expect_warning(
        got <- dom_ame(fit),
        "did not apply",
        class = "spicy_caveat"
      )
    } else {
      got <- dom_ame(fit)
    }
    hand <- dom_by_hand(fit, case[[2L]], case[[3L]], cdfs[[link]])
    hand <- hand[match(got$level, hand$level), ]
    expect_length(got$est, 3L)
    expect_equal(got$est, hand$est, tolerance = 1e-5, info = how)
    # The variance over the replicates is not that of survey.
    if (!grepl("replicates", how)) {
      expect_equal(got$se, hand$se, tolerance = 5e-3, info = how)
    }
  }
})

# A fit whose design was taken off: a svyglm keeps the data and the weights
# the design gave it.
without_design <- function(fit) {
  fit$survey.design <- NULL
  fit
}

test_that("a svyglm without its design has the AME of its own weights", {
  dom_skip()
  d <- dom_api()
  d$meals[c(3, 50)] <- NA
  d$tried <- rep_len(3:6, nrow(d))
  d$passed <- 3L * d$award
  design <- dom_raked(dom_design(d))
  kept <- !is.na(d$meals)
  w <- stats::weights(design)
  fit <- dom_glm(award ~ ell + meals + stype, design)
  equal <- dom_by_hand(fit, d[kept, ], rep(1, sum(kept)))
  weighted <- dom_by_hand(fit, d[kept, ], w[kept])
  expect_gt(max(abs(equal$est / weighted$est - 1)), 0.01)
  replicates <- dom_raked(survey::as.svrepdesign(dom_design(d)))
  expect_equal(unname(stats::weights(replicates, "sampling")), unname(w))
  primary <- kept & d$stype == "E"
  # survey multiplies the weights of the design by those of the call.
  shares <- suppressWarnings(survey::svyglm(
    I(passed / tried) ~ ell + meals,
    design,
    weights = tried,
    family = stats::quasibinomial()
  ))
  fits <- list(
    "linearized" = fit,
    "replicate weights" = dom_glm(award ~ ell + meals + stype, replicates),
    "counts" = dom_glm(cbind(passed, tried - passed) ~ ell + meals, design),
    "weights of the call" = shares,
    "offset" = dom_glm(award ~ ell + meals + offset(meals / 100), design)
  )
  for (label in names(fits)) {
    expect_domain(without_design(fits[[label]]), d[kept, ], w[kept], label)
  }
  expect_domain(
    without_design(dom_glm(award ~ ell + meals, subset(design, stype == "E"))),
    d[primary, ],
    w[primary],
    "domain"
  )
  # A design that holds one of the two alone.
  for (part in c("variables", "prob")) {
    left <- fit
    left$survey.design[[part]] <- NULL
    expect_domain(left, d[kept, ], w[kept], part)
  }
})

test_that("a design fit without its weights has no AME, and says why", {
  dom_skip()
  d <- dom_api()
  whole <- dom_glm(award ~ ell + meals, dom_raked(dom_design(d)))
  fit <- without_design(whole)
  fit$data <- NULL
  said <- testthat::capture_warnings(
    rows <- as.data.frame(
      table_regression(fit, show_columns = c("b", "se", "ame"), output = "long")
    )
  )
  expect_length(said, 1L)
  expect_match(said, "no longer holds its survey design", fixed = TRUE)
  expect_warning(dom_ame(fit), class = "spicy_undefined_stat")
  expect_false("ame" %in% rows$estimate_type[!is.na(rows$estimate)])
  # The coefficients are those of the fit.
  b <- rows[rows$estimate_type == "B", ]
  b <- b[match(names(whole$coefficients), b$term), ]
  expect_equal(b$estimate, unname(whole$coefficients))
  expect_equal(b$std.error, unname(sqrt(diag(stats::vcov(whole)))))
})

test_that("a svyolr without its design is refused, and says why", {
  dom_skip()
  design <- dom_design(dom_api())
  # survey keeps in the fit neither its data nor its weights.
  for (des in list(design, survey::as.svrepdesign(design))) {
    fit <- suppressWarnings(survey::svyolr(grade ~ ell + meals, des))
    expect_error(
      table_regression(without_design(fit)),
      "needs its survey design",
      class = "spicy_unsupported"
    )
  }
})
