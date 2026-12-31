# ---------------------------------------------------------------------------
# The average marginal effects of a VGAM::vglm() fit
# (.vglm_ame_envelope(), R/regression_frame_vgam.R).
#
# Two references. The hand oracle of helper-vglm-oracle.R, from the formula
# of the family and the coefficients: estimates to 1e-6, standard errors to
# 1e-3, as they rest on a numerical derivative whose noise depends on the
# platform (no p-value is compared: it amplifies that noise). And the engine that fits the same model: the estimates to the
# tolerance of the optimizers, the standard errors to the gap between the
# expected information (VGAM) and the observed one (the other engine).
# ---------------------------------------------------------------------------

va_data <- function(n = 500L) {
  set.seed(26)
  d <- data.frame(
    x = rnorm(n),
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    z = runif(n, 0, 3),
    ex = runif(n, 0.5, 3),
    w = sample(1:3, n, TRUE),
    nt = sample(3:8, n, TRUE)
  )
  lin <- 0.5 * d$x + c(a = 0, b = 0.5, c = -0.4)[as.character(d$g)]
  first <- function(m) apply(matrix(m, n), 1L, function(v) v[v > 0][1L])
  d$o <- cut(
    lin + rlogis(n),
    c(-Inf, -0.7, 0.8, Inf),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d$nom <- factor(d$o, ordered = FALSE)
  d$pois <- rpois(n, exp(0.3 + lin))
  d$nb <- rnbinom(n, size = 1.5, mu = exp(0.5 + lin))
  d$ppos <- first(rpois(30 * n, exp(0.2 + lin)))
  d$pnb <- first(rnbinom(40 * n, size = 2, mu = exp(0.5 + lin)))
  d$bin <- rbinom(n, 1, plogis(lin))
  d$s <- rbinom(n, d$nt, plogis(lin + rnorm(n, 0, 0.6)))
  d$f <- d$nt - d$s
  d$tob <- pmax(0, 0.3 + lin + rnorm(n))
  d
}
va_d <- va_data()
va_mean <- list(
  poissonff = pois ~ x + g,
  negbinomial = nb ~ x + g,
  pospoisson = ppos ~ x + g,
  posnegbinomial = pnb ~ x + g,
  binomialff = cbind(s, f) ~ x + g,
  betabinomial = cbind(s, f) ~ x + g,
  tobit = tob ~ x + g
)

va_cats <- c("lo", "mid", "hi")

skip_if_no_va <- function(...) {
  skip_on_cran()
  skip_if_not_installed("VGAM", minimum_version = "1.1-15")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  for (p in c(...)) {
    skip_if_not_installed(p)
  }
}

# VGAM::vglm(), the family given by its name and arguments. The call is
# evaluated where it is written, as a user's: the AME read the data again.
va_fit <- function(formula, family, ..., .fam = list(), data = va_d) {
  cl <- as.call(c(
    quote(VGAM::vglm),
    formula,
    as.call(c(call("::", quote(VGAM), as.name(family)), .fam)),
    substitute(data),
    eval(substitute(alist(...)))
  ))
  eval(cl, parent.frame())
}

# A fit iterated to 1e-12, to compare with another engine: the half-steps
# VGAM announces at that precision are not of interest here.
va_tight <- function(...) {
  cl <- match.call()
  cl[[1L]] <- quote(va_fit)
  cl$control <- quote(VGAM::vglm.control(epsilon = 1e-12, maxit = 100))
  suppressWarnings(eval(cl, parent.frame()))
}

# Two sets of AME rows, spicy's or the oracle's. The widest gap of a row,
# not the mean one of expect_equal(), which the other rows dilute: that of
# the estimates relative to the largest of them (one can be near 0), that
# of the standard errors relative to its own.
va_expect_same <- function(a, b, est = 1e-6, se = 1e-3, label = "AME") {
  expect_gt(nrow(a), 0L)
  expect_setequal(a$key, b$key)
  i <- match(b$key, a$key)
  expect_lt(
    max(abs(a$est[i] - b$est)) / max(abs(b$est)),
    est,
    label = paste(label, "estimate")
  )
  expect_lt(max(abs(a$se[i] / b$se - 1)), se, label = paste(label, "SE"))
}

va_text <- function(...) {
  paste(
    capture.output(print(table_regression(...))),
    collapse = " "
  )
}
va_squash <- function(x) gsub("[\\s\u00a0\u202f]+", " ", x, perl = TRUE)

# ---- Against the oracle -----------------------------------------------------

va_ordinal <- expand.grid(
  family = c("cumulative", "acat", "sratio", "cratio"),
  reverse = c(FALSE, TRUE),
  parallel = 1:3,
  stringsAsFactors = FALSE
)
for (i in seq_len(nrow(va_ordinal))) {
  local({
    k <- va_ordinal[i, ]
    parallel <- list(TRUE, FALSE ~ x, FALSE)[[k$parallel]]
    id <- paste(k$family, "reverse", k$reverse, "parallel", deparse1(parallel))
    test_that(paste("the AME of an ordinal fit meet the oracle:", id), {
      skip_if_no_va()
      # A non-parallel fit can take a half-step, which VGAM announces.
      fit <- suppressWarnings(va_fit(
        o ~ x + g,
        k$family,
        .fam = list(parallel = parallel, reverse = k$reverse)
      ))
      sp <- ame_spicy(fit)
      va_expect_same(
        sp,
        vglm_ame_oracle(
          fit,
          va_d,
          ~ x + g,
          c("x", "g"),
          va_cats,
          reverse = k$reverse
        )
      )
      # The effects on the probabilities of all the categories cancel out.
      sums <- tapply(sp$est, sub("[|].*", "", sp$key), sum)
      expect_length(sums, 3L)
      expect_lt(max(abs(sums)), 1e-8)
    })
  })
}

test_that("the AME follow the link of a cumulative fit, and propodds()", {
  skip_if_no_va()
  for (l in c("probit", "cloglog", "cauchit")) {
    fit <- va_fit(
      o ~ x + g,
      "cumulative",
      .fam = list(parallel = TRUE, link = paste0(l, "link"))
    )
    va_expect_same(
      ame_spicy(fit),
      vglm_ame_oracle(
        fit,
        va_d,
        ~ x + g,
        c("x", "g"),
        va_cats,
        cdf = stats::make.link(l)$linkinv
      )
    )
  }
  fit <- va_fit(o ~ x + g, "propodds")
  va_expect_same(
    ame_spicy(fit),
    vglm_ame_oracle(
      fit,
      va_d,
      ~ x + g,
      c("x", "g"),
      va_cats,
      reverse = TRUE
    )
  )
})

test_that("the AME of a multinomial fit do not depend on its reference", {
  skip_if_no_va()
  all <- lapply(1:3, function(r) {
    fit <- va_fit(nom ~ x + g, "multinomial", .fam = list(refLevel = r))
    sp <- ame_spicy(fit)
    va_expect_same(
      sp,
      vglm_ame_oracle(fit, va_d, ~ x + g, c("x", "g"), va_cats, ref = r)
    )
    sp
  })
  va_expect_same(all[[1]], all[[3]])
  va_expect_same(all[[2]], all[[3]])
})

for (fam in names(va_mean)) {
  local({
    fam <- fam
    test_that(paste("the AME of a mean meet the oracle:", fam), {
      skip_if_no_va()
      fit <- va_fit(va_mean[[fam]], fam)
      # A cbind(successes, failures) row counts for its trials.
      w <- if (fam %in% c("binomialff", "betabinomial")) va_d$nt
      va_expect_same(
        ame_spicy(fit),
        vglm_ame_oracle(fit, va_d, ~ x + g, c("x", "g"), w = w)
      )
    })
  })
}

test_that("offsets and weights enter the AME", {
  skip_if_no_va()
  # Two offsets, that of the formula and that of the argument: the case
  # predictvglm() gets wrong (VGAM 1.1-15).
  fit <- va_fit(
    pois ~ x + g + offset(log(ex)),
    "poissonff",
    offset = z / 5,
    weights = w
  )
  va_expect_same(
    ame_spicy(fit),
    vglm_ame_oracle(
      fit,
      va_d,
      ~ x + g + offset(log(ex) + z / 5),
      c("x", "g"),
      w = va_d$w
    )
  )
})

test_that("an offset kept outside the data stays on its rows", {
  skip_if_no_va()
  # The vector has a value for every row of the data, the fit has fewer.
  off <- log(va_d$ex)
  inside <- ame_spicy(va_fit(
    pois ~ x + g,
    "poissonff",
    offset = log(ex),
    subset = z > 1
  ))
  outside <- ame_spicy(va_fit(
    pois ~ x + g,
    "poissonff",
    offset = off,
    subset = z > 1
  ))
  va_expect_same(outside, inside, 1e-10, 1e-3, "outside vector")
  expect_gt(
    abs(
      inside$est[1] /
        ame_spicy(va_fit(pois ~ x + g, "poissonff", subset = z > 1))$est[1] -
        1
    ),
    0.01
  )
})

# ---- Against the engine of the same model -----------------------------------

test_that("a predictor kept outside the data has its AME", {
  skip_if_no_va()
  d <- va_d
  d$x[c(3, 50)] <- NA
  d$inside <- out <- d$z
  fam <- list(parallel = TRUE)
  fit <- va_fit(o ~ x + out, "cumulative", .fam = fam, data = d)
  twin <- va_fit(o ~ x + inside, "cumulative", .fam = fam, data = d)
  expect_no_warning(got <- ame_spicy(fit))
  got$key <- sub("out", "inside", got$key, fixed = TRUE)
  va_expect_same(got, ame_spicy(twin), 1e-9, 1e-6)
})

test_that("a matrix response kept outside the data has its AME", {
  skip_if_no_va()
  trials <- as.matrix(va_d[c("s", "f")])
  answers <- sapply(va_cats, function(k) as.numeric(va_d$nom == k))
  pairs <- list(
    list(
      va_fit(trials ~ x + g, "binomialff"),
      va_fit(cbind(s, f) ~ x + g, "binomialff")
    ),
    list(
      va_fit(answers ~ x + g, "multinomial"),
      va_fit(nom ~ x + g, "multinomial")
    )
  )
  for (p in pairs) {
    expect_no_warning(got <- ame_spicy(p[[1L]]))
    va_expect_same(got, ame_spicy(p[[2L]]), 1e-9, 1e-6)
  }
})

test_that("the AME of an ordinal fit are those of clm(), polr() and multinom()", {
  skip_if_no_va("ordinal", "MASS", "nnet")
  par <- list(parallel = TRUE)
  tight <- ordinal::clm.control(gradTol = 1e-10)
  for (l in c("logit", "probit")) {
    va_expect_same(
      ame_spicy(va_tight(
        o ~ x + g,
        "cumulative",
        .fam = c(par, link = paste0(l, "link"))
      )),
      ame_spicy(ordinal::clm(
        o ~ x + g,
        data = va_d,
        link = l,
        control = tight
      )),
      1e-5,
      0.03,
      l
    )
  }
  va_expect_same(
    ame_spicy(va_tight(o ~ x + g, "cumulative", weights = w, .fam = par)),
    ame_spicy(MASS::polr(
      o ~ x + g,
      va_d,
      weights = w,
      Hess = TRUE,
      control = list(reltol = 1e-14)
    )),
    1e-4,
    0.05,
    "polr, weights"
  )
  # The effect of x on each threshold: clm(nominal = ).
  va_expect_same(
    ame_spicy(va_tight(
      o ~ x + g,
      "cumulative",
      .fam = list(parallel = FALSE ~ x)
    )),
    ame_spicy(ordinal::clm(
      o ~ g,
      nominal = ~x,
      data = va_d,
      control = tight
    )),
    1e-4,
    0.08,
    "clm, nominal"
  )
  # The adjacent-category logits of every category are the multinomial model.
  mn <- ame_spicy(nnet::multinom(
    nom ~ x + g,
    va_d,
    trace = FALSE,
    reltol = 1e-14,
    abstol = 1e-12,
    maxit = 2000
  ))
  va_expect_same(
    ame_spicy(va_tight(nom ~ x + g, "multinomial")),
    mn,
    1e-5,
    1e-3,
    "multinom"
  )
  va_expect_same(ame_spicy(va_tight(o ~ x + g, "acat")), mn, 1e-5, 1e-3, "acat")
})

test_that("the AME of an adjacent-category fit are on the model of bracl()", {
  skip_if_no_va("brglm2")
  # The AME of a bracl fit are not in spicy: its coefficients go through the
  # oracle. bracl() models log P(j) / P(j + 1), acat() the inverse.
  br <- brglm2::bracl(
    o ~ x + g,
    data = va_d,
    parallel = TRUE,
    control = list(type = "ML", epsilon = 1e-12, maxit = 500)
  )
  b <- -stats::coef(br)
  names(b)[1:2] <- c("(Intercept):1", "(Intercept):2")
  V <- stats::vcov(br)
  dimnames(V) <- list(names(b), names(b))
  or <- ame_oracle(
    ame_prep_rhs(~ x + g, va_d),
    function(b, D) {
      P <- vglm_oracle_probs("acat", vglm_oracle_eta(b, D, 2L), NULL, FALSE, 3L)
      colnames(P) <- va_cats
      P
    },
    b,
    V,
    va_d,
    c("x", "g")
  )
  va_expect_same(
    ame_spicy(va_tight(o ~ x + g, "acat", .fam = list(parallel = TRUE))),
    or,
    1e-6,
    1e-3,
    "bracl"
  )
})

test_that("the AME of a mean are those of glm(), glm.nb() and tobit()", {
  skip_if_no_va("MASS", "AER")
  ctrl <- glm.control(1e-14, 100)
  va_expect_same(
    ame_spicy(va_tight(pois ~ x + g, "poissonff")),
    ame_spicy(glm(pois ~ x + g, poisson, va_d, control = ctrl)),
    1e-9,
    1e-3,
    "poisson"
  )
  gl <- glm(cbind(s, f) ~ x + g, binomial, va_d, control = ctrl)
  vg <- va_tight(cbind(s, f) ~ x + g, "binomialff")
  seen <- vapply(
    c("slope", "unit", "sd"),
    function(a) {
      sp <- ame_spicy(vg, ame_type = a)
      va_expect_same(sp, ame_spicy(gl, ame_type = a), 1e-9, 1e-3, a)
      sp$est[sp$key == "x|NA"]
    },
    numeric(1)
  )
  # Three quantities, not one.
  expect_gt(min(abs(diff(seen))), 1e-5)
  va_expect_same(
    ame_spicy(va_tight(nb ~ x + g, "negbinomial")),
    ame_spicy(MASS::glm.nb(
      nb ~ x + g,
      va_d,
      control = glm.control(1e-12, 100)
    )),
    1e-5,
    1e-3,
    "negative binomial"
  )
  va_expect_same(
    ame_spicy(va_tight(tob ~ x + g, "tobit", .fam = list(Lower = 0))),
    ame_spicy(AER::tobit(tob ~ x + g, data = va_d)),
    1e-6,
    0.02,
    "tobit"
  )
})

test_that("the AME of glmmTMB and vglm() agree, truncated counts included", {
  skip_if_no_va("glmmTMB")
  cases <- list(
    pospoisson = glmmTMB::truncated_poisson(),
    posnegbinomial = glmmTMB::truncated_nbinom2(),
    betabinomial = glmmTMB::betabinomial()
  )
  for (fam in names(cases)) {
    va_expect_same(
      ame_spicy(va_tight(va_mean[[fam]], fam)),
      ame_spicy(glmmTMB::glmmTMB(
        va_mean[[fam]],
        va_d,
        family = cases[[fam]]
      )),
      1e-4,
      0.05,
      fam
    )
  }
})

test_that("a matrix of category counts weights its rows by their answers", {
  skip_if_no_va()
  # Each row of `wide` gathers the answers of the rows with the same x.
  long <- va_d
  long$x <- round(long$x)
  wide <- as.data.frame.matrix(table(long$x, long$nom))
  wide$x <- as.numeric(rownames(wide))
  n <- wide$lo + wide$mid + wide$hi
  expect_gt(length(unique(n)), 2L)
  fit <- VGAM::vglm(
    cbind(lo, mid, hi) ~ x,
    VGAM::multinomial,
    wide,
    epsilon = 1e-12
  )
  va_expect_same(
    ame_spicy(fit),
    ame_spicy(va_tight(nom ~ x, "multinomial", data = long)),
    1e-6,
    1e-3,
    "counts"
  )
})

# ---- Smooth terms -----------------------------------------------------------

# VGAM::vgam() with one penalized smooth, called `sm` as VGAM reads it.
va_smooth <- function(response, family, sm = "sm.os", .fam = list()) {
  sm.os <- VGAM::sm.os
  sm.ps <- VGAM::sm.ps
  f <- stats::as.formula(sprintf("%s ~ %s(x) + g", response, sm))
  VGAM::vgam(f, do.call(getExportedValue("VGAM", family), .fam), data = va_d)
}
va_par <- list(parallel = TRUE)
va_smooths <- list(
  list("pois", "poissonff"),
  list("pois", "poissonff", "sm.ps"),
  list("nb", "negbinomial"),
  list("ppos", "pospoisson"),
  list("pnb", "posnegbinomial"),
  list("cbind(s, f)", "binomialff"),
  list("cbind(s, f)", "betabinomial"),
  list("tob", "tobit"),
  list("o", "propodds"),
  list("o", "propodds", "sm.ps"),
  list("o", "cumulative", "sm.os", va_par),
  list("o", "acat", "sm.os", va_par),
  list("o", "sratio", "sm.os", va_par),
  list("o", "cratio", "sm.os", va_par),
  list("nom", "multinomial")
)

for (k in va_smooths) {
  local({
    k <- k
    id <- paste(k[[2]], if (length(k) > 2L) k[[3]] else "sm.os")
    test_that(paste("the AME of a penalized smooth meet the oracle:", id), {
      skip_if_no_va()
      fit <- do.call(va_smooth, unname(k))
      expect_s4_class(fit, "pvgam")
      w <- if (startsWith(k[[1]], "cbind")) va_d$nt
      sp <- ame_spicy(fit)
      va_expect_same(sp, pvgam_ame_oracle(fit, va_d, c("x", "g"), w))
      # The smooth has a slope to find: not a row of zeros.
      expect_gt(max(abs(sp$est[startsWith(sp$key, "x|")])), 0.01)
    })
  })
}

test_that("the AME of a smooth has the row of its variable, as in a gam()", {
  skip_if_no_va("mgcv")
  fit <- va_smooth("pois", "poissonff", "sm.ps")
  s <- mgcv::s
  gam <- mgcv::gam(
    pois ~ s(x, bs = "ps") + g,
    poisson,
    data = va_d,
    method = "REML"
  )
  gam <- marginaleffects::set_modeldata(gam, va_d)
  a <- ame_spicy(fit)
  b <- ame_spicy(gam)
  expect_setequal(a$key, c("x|NA", "gb|NA", "gc|NA"))
  expect_setequal(b$key, a$key)
  # The two choose their knots and their penalty each in their own way: the
  # estimates stay well within the sampling error of each other.
  i <- match(a$key, b$key)
  expect_lt(max(abs(a$est - b$est[i]) / b$se[i]), 0.5)
  for (m in list(fit, gam)) {
    out <- va_squash(va_text(m, show_columns = c("b", "ame")))
    expect_match(out, "AME of a continuous predictor: average slope")
    expect_no_match(out, "transformed predictor", fixed = TRUE)
  }
})

# ---- What the AME are taken on ----------------------------------------------

test_that("the `type.fitted` of the family leaves the AME as they are", {
  skip_if_no_va()
  cases <- list(
    list(ppos ~ x + g, "pospoisson", list(type.fitted = "lambda")),
    list(pnb ~ x + g, "posnegbinomial", list(type.fitted = "munb")),
    list(nb ~ x + g, "negbinomial", list(type.fitted = "quantiles")),
    list(tob ~ x + g, "tobit", list(type.fitted = "censored"))
  )
  for (k in cases) {
    plain <- va_fit(k[[1]], k[[2]])
    other <- va_fit(
      k[[1]],
      k[[2]],
      .fam = c(k[[3]], if (k[[2]] == "negbinomial") list(percentiles = 50))
    )
    # The option changes what fitted() gives.
    expect_gt(
      max(abs(VGAM::fitted(other) - VGAM::fitted(plain))),
      0.01,
      label = k[[2]]
    )
    va_expect_same(ame_spicy(other), ame_spicy(plain), 1e-10, 1e-3, k[[2]])
  }
})

test_that("the AME read a formula with transformations as the fit does", {
  skip_if_no_va()
  # Rows left out, a factor level without a row, terms whose basis depends
  # on the data.
  d <- va_d
  d$x[c(3, 9, 50)] <- NA
  d$g <- factor(d$g, levels = c("a", "none", "b", "c"))
  rhs <- list(
    pois ~ poly(z, 2) + g,
    pois ~ x * g,
    pois ~ I((x - 1)^2) + scale(z),
    pois ~ log(ex) + x
  )
  for (f in rhs) {
    va_expect_same(
      ame_spicy(va_tight(f, "poissonff", data = d)),
      ame_spicy(glm(f, poisson, d, control = glm.control(1e-14, 100))),
      1e-9,
      1e-3,
      deparse1(f)
    )
  }
  va_expect_same(
    ame_spicy(va_tight(pois ~ VGAM::sm.poly(z, 2) + g, "poissonff", data = d)),
    ame_spicy(glm(
      pois ~ poly(z, 2) + g,
      poisson,
      d,
      control = glm.control(1e-14, 100)
    )),
    1e-9,
    1e-3,
    "sm.poly, VGAM's own basis, kept by its smart prediction"
  )
})

test_that("a term keeps what the functions of VGAM read off the data", {
  skip_if_no_va()
  sm.os <- VGAM::sm.os
  sm.scale <- VGAM::sm.scale
  # Alone, inside another call, and beside a mean of the data, against the
  # functions of R in a glm.
  for (rhs in c(
    "sm.scale(x) + z",
    "I(sm.scale(x)^2) + z",
    "I(sm.scale(x) - mean(x)) + g",
    "VGAM::sm.poly(x, 2) + I(z - mean(z))"
  )) {
    twin <- ame_spicy(glm(
      reformulate(sub("(VGAM::)?sm[.]", "", rhs), "pois"),
      poisson,
      va_d,
      control = glm.control(1e-14, 100)
    ))
    twin$key <- sub("scale", "sm.scale", twin$key, fixed = TRUE)
    va_expect_same(
      ame_spicy(va_tight(reformulate(rhs, "pois"), "poissonff")),
      twin,
      1e-9,
      1e-3,
      rhs
    )
  }
  # Beside a term that no value can hold, whose variable alone has no AME.
  fit <- VGAM::vgam(pois ~ sm.os(x) + rank(z), VGAM::poissonff, va_d)
  expect_warning(
    rows <- ame_spicy(fit),
    "No AME for `z`: the value of `rank(z)` depends on the other rows",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  va_expect_same(rows, pvgam_ame_oracle(fit, va_d, "x"))
})

# The envelope of a fit, and its prediction on a data set.
va_env <- function(fit) .vglm_ame_envelope(.as_vglm_view(fit))

test_that("the envelope gives the fitted values back, whatever the terms", {
  skip_if_no_va()
  rhs <- list(
    quote(x * g),
    quote(poly(x, 2) + z),
    quote(splines::ns(x, 3) + z),
    quote(splines::bs(z, 4)),
    quote(scale(x) + z),
    quote(x + I(x^2) + z),
    quote(log(ex) + g + z),
    quote(VGAM::sm.poly(x, 2) + z)
  )
  fams <- list(
    list("o", "cumulative", list(parallel = TRUE)),
    list("o", "acat", list(parallel = FALSE ~ z)),
    list("nb", "negbinomial", list(zero = "size")),
    list("nom", "multinomial", list())
  )
  for (r in rhs) {
    for (k in fams) {
      if (k[[2]] == "acat" && !"z" %in% all.vars(r)) {
        next
      }
      f <- eval(call("~", as.name(k[[1]]), r))
      lab <- paste(deparse1(f), k[[2]])
      fit <- va_fit(f, k[[2]], .fam = k[[3]])
      e <- va_env(fit)
      # A term of H has one coefficient per column of its constraint matrix,
      # in the order of coef().
      H <- VGAM::constraints(fit, type = "lm")
      expect_identical(
        sub(":[0-9]+$", "", names(e$coef)),
        rep(names(H), vapply(H, ncol, integer(1))),
        label = lab
      )
      expect_identical(names(e$coef), colnames(VGAM::vcov(fit)), label = lab)
      fv <- VGAM::fitted(fit)
      expect_equal(
        unname(.vglm_ame_predict(e, va_d)),
        unname(as.matrix(fv)),
        tolerance = 1e-8,
        label = lab
      )
      # A few rows alone: the basis is that of the fit.
      expect_equal(
        unname(.vglm_ame_predict(e, va_d[50:60, ])),
        unname(as.matrix(fv)[50:60, , drop = FALSE]),
        tolerance = 1e-8,
        label = lab
      )
    }
  }
})

test_that("the envelope predicts on shifted data as glm() does", {
  skip_if_no_va()
  moved <- va_d
  moved$x <- pmin(moved$x + 0.4, max(va_d$x))
  moved$z <- moved$z * 0.9 + 0.1
  for (f in list(
    pois ~ poly(x, 2) + g,
    pois ~ splines::ns(x, 3),
    pois ~ splines::bs(z, 4),
    pois ~ scale(x)
  )) {
    gl <- glm(f, poisson, va_d, control = glm.control(1e-14, 100))
    expect_equal(
      drop(.vglm_ame_predict(va_env(va_tight(f, "poissonff")), moved)),
      unname(stats::predict(gl, moved, type = "response")),
      tolerance = 1e-9,
      ignore_attr = TRUE,
      label = deparse1(f)
    )
  }
})

test_that("the categories keep their names, on one row too", {
  skip_if_no_va()
  fits <- c(
    unlist(
      lapply(c("cumulative", "acat", "cratio", "sratio"), function(k) {
        lapply(c(FALSE, TRUE), function(r) {
          va_fit(o ~ x + g, k, .fam = list(parallel = TRUE, reverse = r))
        })
      }),
      recursive = FALSE
    ),
    lapply(c("1", "2", "3"), function(r) {
      va_fit(nom ~ x + g, "multinomial", .fam = list(refLevel = as.numeric(r)))
    })
  )
  expect_length(fits, 11L)
  for (fit in fits) {
    P <- .vglm_ame_predict(va_env(fit), va_d[7, ])
    expect_identical(colnames(P), va_cats)
    fv <- VGAM::fitted(fit)[7, ]
    expect_equal(unname(P[1, ]), unname(fv), tolerance = 1e-8)
  }
})

test_that("a prediction that misses the fitted values gives no AME", {
  skip_if_no_va()
  fit <- va_fit(pois ~ x + g, "poissonff")
  ok <- .vglm_ame_predict
  local_mocked_bindings(
    .vglm_ame_predict = function(e, newdata = NULL) {
      P <- ok(e, newdata)
      if (is.null(newdata)) P else P * 1.01
    }
  )
  w <- expect_warning(
    lo <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    )),
    class = "spicy_warning"
  )
  expect_match(conditionMessage(w), "AME of this `vglm` fit", fixed = TRUE)
  expect_false(any(is.finite(lo$estimate[lo$estimate_type == "ame"])))
})

test_that("a fit without predictor has no AME row", {
  skip_if_no_va()
  expect_null(.vglm_ame_variables(.as_vglm_view(va_fit(pois ~ 1, "poissonff"))))
  # A variable that enters through the offset only has none either.
  v <- .as_vglm_view(va_fit(pois ~ x + offset(log(ex)), "poissonff"))
  expect_identical(.vglm_ame_variables(v), "x")
})

test_that("data changed since the fit leave the AME cells empty", {
  skip_if_no_va()
  dat <- va_d
  fit <- VGAM::vglm(pois ~ x + g, VGAM::poissonff, dat)
  dat$x <- rev(dat$x)
  w <- expect_warning(
    lo <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    )),
    class = "spicy_warning"
  )
  expect_match(conditionMessage(w), "AME of this `vglm` fit", fixed = TRUE)
  ame <- lo[lo$estimate_type == "ame", ]
  expect_false(any(is.finite(ame$estimate)))
  # And a formula that takes its columns out of the data by `$`.
  fit <- VGAM::vglm(pois ~ va_d$x, VGAM::poissonff, va_d)
  expect_warning(
    lo <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    )),
    class = "spicy_warning"
  )
  expect_false(any(is.finite(lo$estimate[lo$estimate_type == "ame"])))
})

# ---- Refusals ---------------------------------------------------------------

va_refused <- list(
  "another family" = list(
    fit = function(d) VGAM::vglm(tob ~ x, VGAM::uninormal, d),
    says = c(
      "The fitted values of a family are not always a mean or a probability",
      "and `uninormal()` is not one of them."
    )
  ),
  "one group per linear predictor" = list(
    fit = function(d) VGAM::vglm(nb ~ x, VGAM::negbinomial(zero = NULL), d),
    says = c(
      "The rows of this `negbinomial()` fit are grouped by linear predictor",
      "when the fit has the table of its model"
    )
  ),
  "several responses" = list(
    fit = function(d) VGAM::vglm(cbind(pois, nb) ~ x, VGAM::poissonff, d),
    says = "The fit has several responses. Fit one model per response."
  ),
  "smooth terms of another family" = list(
    fit = function(d) {
      sm.os <- VGAM::sm.os
      VGAM::vgam(tob ~ sm.os(x) + g, VGAM::uninormal, d)
    },
    says = "and `uninormal()` is not one of them."
  ),
  xij = list(
    fit = function(d) {
      d$x1 <- d$x
      d$x2 <- d$z
      VGAM::vglm(
        nom ~ x1 + g,
        VGAM::multinomial(parallel = TRUE ~ x1 - 1),
        d,
        xij = list(x1 ~ x1 + x2 - 1),
        form2 = ~ x1 + x2 + g
      )
    },
    says = "With `xij`, a predictor is another variable in each linear predictor"
  ),
  form2 = list(
    fit = function(d) {
      VGAM::vglm(
        o ~ x + g,
        VGAM::cumulative(parallel = TRUE),
        d,
        form2 = ~z
      )
    },
    says = "With `form2`, the variables of a second formula can enter the model"
  )
)
for (id in names(va_refused)) {
  local({
    k <- va_refused[[id]]
    test_that(paste("the AME are refused with their reason:", id), {
      skip_if_no_va()
      fit <- k$fit(va_d)
      e <- expect_error(
        table_regression(fit, show_columns = c("b", "ame")),
        class = "spicy_invalid_input"
      )
      m <- va_squash(conditionMessage(e))
      expect_match(m, "AME columns are not available for", fixed = TRUE)
      for (s in k$says) {
        expect_match(m, s, fixed = TRUE)
      }
      # Beside a fit that has them, its cells are empty and the warning
      # gives the same reason.
      ok <- glm(pois ~ x + g, poisson, va_d)
      w <- expect_warning(
        lo <- as.data.frame(table_regression(
          list(ok, fit),
          show_columns = c("b", "ame"),
          output = "long"
        )),
        class = "spicy_warning"
      )
      s <- sub("^.", "", k$says[length(k$says)])
      expect_match(va_squash(conditionMessage(w)), s, fixed = TRUE)
      ame <- lo[lo$estimate_type == "ame" & is.finite(lo$estimate), ]
      expect_identical(unique(ame$model_id), "M1")
    })
  })
}

test_that("two refused fits are named with their own reason", {
  skip_if_no_va()
  e <- expect_error(
    table_regression(
      list(va_refused[[1]]$fit(va_d), va_refused[[2]]$fit(va_d)),
      show_columns = c("b", "ame")
    ),
    class = "spicy_invalid_input"
  )
  m <- va_squash(conditionMessage(e))
  expect_match(m, "Model 1: The fitted values of a family", fixed = TRUE)
  expect_match(m, "Model 2: The rows of this `negbinomial()`", fixed = TRUE)
})

# ---- The table ---------------------------------------------------------------

test_that("the note names the mean of the positive counts, in both languages", {
  skip_if_no_va("glmmTMB")
  en <- "computed on the mean of the positive counts, E(Y | Y > 0)."
  fr <- "calcul\u00e9 sur la moyenne des comptages positifs, E(Y | Y > 0)."
  cols <- c("b", "ame")
  fits <- list(
    va_fit(ppos ~ x + g, "pospoisson"),
    va_fit(pnb ~ x + g, "posnegbinomial"),
    glmmTMB::glmmTMB(
      ppos ~ x + g,
      va_d,
      family = glmmTMB::truncated_poisson()
    )
  )
  for (f in fits) {
    expect_match(va_squash(va_text(f, show_columns = cols)), en, fixed = TRUE)
    # No AME column, no note.
    expect_no_match(va_squash(va_text(f)), en, fixed = TRUE)
  }
  # A hurdle model predicts the mean of all the counts.
  hu <- glmmTMB::glmmTMB(
    pois ~ x + g,
    ziformula = ~1,
    data = va_d,
    family = glmmTMB::truncated_poisson()
  )
  expect_no_match(va_squash(va_text(hu, show_columns = cols)), en, fixed = TRUE)
  tb <- va_fit(tob ~ x + g, "tobit")
  expect_match(
    va_squash(va_text(tb, show_columns = cols)),
    va_squash(spicy_str("note_ame_tobit")),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    va_squash(va_text(fits[[1]], show_columns = cols)),
    fr,
    fixed = TRUE
  )
})

test_that("the AME of a vglm fit stand beside those of polr() and a ratio", {
  skip_if_no_va("MASS", "broom")
  vg <- va_fit(o ~ x + g, "cumulative", .fam = list(parallel = TRUE))
  po <- MASS::polr(o ~ x + g, va_d, Hess = TRUE)
  tab <- table_regression(
    list(po, vg),
    show_columns = c("b", "ame", "ame_se", "ame_ci", "ame_p"),
    exponentiate = TRUE
  )
  td <- broom::tidy(tab)
  ame <- td[td$estimate_type == "ame" & is.finite(td$estimate), ]
  # Three categories, x and two levels of g, two models.
  expect_equal(nrow(ame), 18L)
  a <- ame[ame$model_id == "M1", ]
  b <- ame[ame$model_id == "M2", ]
  expect_identical(b$term, a$term)
  expect_lt(max(abs(b$estimate - a$estimate)), 1e-3)
  expect_lt(max(abs(b$std.error / a$std.error - 1)), 0.05)
  # The AME stay on the scale of the probabilities, the ratios are inverse.
  or <- td[td$estimate_type != "ame" & td$term == "x", ]
  expect_equal(prod(or$estimate[is.finite(or$estimate)]), 1, tolerance = 1e-3)
  expect_s3_class(plot(tab), "ggplot")
})

test_that("a hierarchy of vglm fits is compared with their AME shown", {
  skip_if_no_va()
  small <- va_fit(o ~ x, "cumulative", .fam = list(parallel = TRUE))
  large <- va_fit(o ~ x + g, "cumulative", .fam = list(parallel = TRUE))
  cols <- c("b", "ame")
  lo <- as.data.frame(table_regression(
    list(small, large),
    nested = TRUE,
    show_columns = cols,
    output = "long"
  ))
  ame <- lo[lo$estimate_type == "ame" & is.finite(lo$estimate), ]
  expect_equal(as.vector(table(ame$model_id)), c(3L, 9L))
  txt <- va_text(list(small, large), nested = TRUE, show_columns = cols)
  expect_match(txt, "\u0394", fixed = TRUE)
})

test_that("a matrix of ordered counts has the AME of its rows one by one", {
  skip_if_no_va()
  long <- va_d
  long$x <- round(long$x)
  wide <- as.data.frame.matrix(table(long$x, long$o))
  wide$x <- as.numeric(rownames(wide))
  par <- list(parallel = TRUE)
  a <- va_tight(cbind(lo, mid, hi) ~ x, "cumulative", .fam = par, data = wide)
  b <- va_tight(o ~ x, "cumulative", .fam = par, data = long)
  va_expect_same(ame_spicy(a), ame_spicy(b), 1e-3, 0.05, "ordered counts")
})
