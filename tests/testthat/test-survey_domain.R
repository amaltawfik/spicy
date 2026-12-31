# ---------------------------------------------------------------------------
# A svyglm or a svyolr fitted on a domain of its design. subset() drops the
# rows outside the domain or, on a calibrated, post-stratified or raked
# design, keeps them with a weight of 0. The AME are averaged over the rows of
# the domain.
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

# The AME by hand on the rows `d` of the domain, of weights `w`.
dom_by_hand <- function(fit, d, w) {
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
    p <- stats::plogis(outer(-eta, b[-seq_along(slopes)], "+"))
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
