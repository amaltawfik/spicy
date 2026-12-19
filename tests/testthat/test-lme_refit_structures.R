# ---------------------------------------------------------------------------
# The standardized refit of an lme is the same model in standardized
# units: the variables of its fixed and random formulas are z-scored on
# the rows of the model, and what describes the variance, the correlation
# or the choice of the rows keeps its raw values.
#
# Oracle (exact for a fixed part with no interaction and no polynomial):
# B * sd(x) / sd(y) of the original fit, the SDs taken on the rows of the
# model, B / sd(y) for a dummy. ML and REML are equivariant under an
# affine change of y and of the columns of X when the covariance structure
# is the same on the raw scale. For an interaction, the oracle is the
# refit by hand: y and x z-scored, a raw copy of x for the structure.
# Measured on the probe of 2026-12-17 (cases numbered as there): the
# refit by hand meets B * sd(x) / sd(y) within 3e-8.
# ---------------------------------------------------------------------------

.ortho <- function() {
  O <- data.frame(
    distance = nlme::Orthodont$distance,
    age = nlme::Orthodont$age,
    Subject = factor(as.character(nlme::Orthodont$Subject)),
    Sex = factor(
      as.character(nlme::Orthodont$Sex),
      levels = c("Male", "Female")
    )
  )
  O$visit <- as.integer((O$age - 8) / 2 + 1)
  set.seed(20261217)
  O$w <- round(stats::runif(nrow(O), 0.5, 2), 3)
  O$id <- as.integer(O$Subject)
  O$cx2 <- O$age
  set.seed(7)
  O$cy2 <- round(stats::runif(nrow(O), 0, 3), 2)
  O
}

.bw <- function() {
  BW <- data.frame(
    weight = nlme::BodyWeight$weight,
    Time = nlme::BodyWeight$Time,
    Diet = factor(as.character(nlme::BodyWeight$Diet)),
    Rat = factor(as.character(nlme::BodyWeight$Rat))
  )
  BW$visit <- match(BW$Time, sort(unique(BW$Time)))
  BW
}

# The slopes of the beta rows of the frame.
.beta_slopes <- function(fit) {
  cf <- as_regression_frame(fit, standardized = "refit")$coefs
  cf <- cf[cf$estimate_type == "beta" & cf$term != "(Intercept)", ]
  stats::setNames(cf$estimate, cf$term)
}

# B * sd(x) / sd(y) on the rows `rows` of the model (dummies: B / sd(y)).
.oracle <- function(fit, rows, y, x) {
  b <- nlme::fixef(fit)[-1L]
  out <- b / stats::sd(rows[[y]])
  out[x] <- b[x] * stats::sd(rows[[x]]) / stats::sd(rows[[y]])
  out
}

test_that("a variance or correlation covariate keeps its raw values", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  O <- .ortho()
  fits <- list(
    # Cases 4, 7, 9, 10, 12b of the probe: another model before the fix.
    c4 = nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      weights = nlme::varPower(form = ~age)
    ),
    c7 = nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      weights = nlme::varFixed(~w)
    ),
    c9 = nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      correlation = nlme::corAR1(form = ~ visit | Subject)
    ),
    c12b = nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      correlation = nlme::corExp(form = ~ cx2 + cy2 | Subject)
    ),
    # One-sided formula given to `weights` (varFixed).
    fw = nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      weights = ~age
    ),
    # varComb() of a varIdent() and a varPower() of a z-scored covariate.
    comb = nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      weights = nlme::varComb(
        nlme::varIdent(form = ~ 1 | Sex),
        nlme::varPower(form = ~age)
      )
    )
  )
  for (nm in names(fits)) {
    expect_equal(
      .beta_slopes(fits[[nm]]),
      .oracle(fits[[nm]], O, "distance", "age"),
      tolerance = 1e-6,
      info = nm
    )
  }
  # Case 10: the covariate of the correlation is the predictor itself.
  c10 <- nlme::lme(
    distance ~ visit + Sex,
    random = ~ 1 | Subject,
    data = O,
    correlation = nlme::corAR1(form = ~ visit | Subject)
  )
  expect_equal(
    .beta_slopes(c10),
    .oracle(c10, O, "distance", "visit"),
    tolerance = 1e-6
  )
  # Case 4 against the value printed by the probe (oracle A, 0.51050).
  expect_equal(unname(.beta_slopes(fits$c4)["age"]), 0.51050, tolerance = 1e-4)
  # Case 6-optim: varConstPower(), which needs optim to converge.
  ctl <- nlme::lmeControl(opt = "optim", maxIter = 500, msMaxIter = 500)
  c6 <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 1 | Subject,
    data = O,
    weights = nlme::varConstPower(form = ~age),
    control = ctl
  )
  expect_equal(
    .beta_slopes(c6),
    .oracle(c6, O, "distance", "age"),
    tolerance = 1e-6
  )
})

test_that("BodyWeight: varPower, varConstPower and corAR1 of a covariate", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  BW <- .bw()
  fits <- list(
    bw4 = nlme::lme(
      weight ~ Time + Diet,
      random = ~ 1 | Rat,
      data = BW,
      weights = nlme::varPower(form = ~Time)
    ),
    bw6 = nlme::lme(
      weight ~ Time + Diet,
      random = ~ 1 | Rat,
      data = BW,
      weights = nlme::varConstPower(form = ~Time)
    ),
    bw9 = nlme::lme(
      weight ~ Time + Diet,
      random = ~ 1 | Rat,
      data = BW,
      correlation = nlme::corAR1(form = ~ visit | Rat)
    )
  )
  for (nm in names(fits)) {
    expect_equal(
      .beta_slopes(fits[[nm]]),
      .oracle(fits[[nm]], BW, "weight", "Time"),
      tolerance = 1e-6,
      info = nm
    )
  }
  # BW4 against the value of the probe (oracle A 0.0906, 0.0834 before).
  expect_equal(
    unname(.beta_slopes(fits$bw4)["Time"]),
    0.09060,
    tolerance = 1e-3
  )
})

test_that("an object made inside a function and a numeric subset are found", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  O <- .ortho()
  # Case 16a: `weights = vf`, vf local to the function that fits.
  f16 <- function(d) {
    vf <- nlme::varPower(form = ~age)
    nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = d,
      weights = vf
    )
  }
  c16 <- f16(O)
  expect_equal(
    .beta_slopes(c16),
    .oracle(c16, O, "distance", "age"),
    tolerance = 1e-6
  )
  # Case 13a: a numeric subset, applied once.
  c13 <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 1 | Subject,
    data = O,
    subset = age > 8
  )
  expect_equal(
    .beta_slopes(c13),
    .oracle(c13, O[O$age > 8, ], "distance", "age"),
    tolerance = 1e-6
  )
  # A subset with NA in the response and in the covariate of the
  # variance function, and a na.action held in a local object.
  On <- O
  On$distance[c(3, 17, 40, 66, 90, 101)] <- NA
  f_na <- function(d) {
    act <- na.omit
    nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = d,
      subset = Sex == "Male" | age > 9,
      na.action = act,
      weights = nlme::varPower(form = ~age)
    )
  }
  cna <- f_na(On)
  rows <- On[(On$Sex == "Male" | On$age > 9) & !is.na(On$distance), ]
  expect_equal(cna$dims$N, nrow(rows))
  expect_equal(
    .beta_slopes(cna),
    .oracle(cna, rows, "distance", "age"),
    tolerance = 1e-6
  )
})

test_that("an interaction under a variance function meets the refit by hand", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  O <- .ortho()
  # Case 14.
  fit <- nlme::lme(
    distance ~ age * Sex,
    random = ~ 1 | Subject,
    data = O,
    weights = nlme::varPower(form = ~age)
  )
  Z <- O
  Z$age_raw <- Z$age
  Z$age <- as.numeric(scale(Z$age))
  Z$distance <- as.numeric(scale(Z$distance))
  hand <- nlme::lme(
    distance ~ age * Sex,
    random = ~ 1 | Subject,
    data = Z,
    weights = nlme::varPower(form = ~age_raw)
  )
  expect_equal(
    .beta_slopes(fit),
    nlme::fixef(hand)[-1L],
    tolerance = 1e-6
  )
})

test_that("the refits that were right do not move", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  O <- .ortho()
  BW <- .bw()
  On <- O
  On$distance[c(3, 17, 40, 66, 90, 101)] <- NA
  ortho <- list(
    c1 = nlme::lme(distance ~ age + Sex, random = ~ 1 | Subject, data = O),
    c2 = nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      weights = nlme::varIdent(form = ~ 1 | Sex)
    ),
    c3 = nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      weights = nlme::varExp(form = ~age)
    ),
    c8 = nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      correlation = nlme::corAR1(form = ~ 1 | Subject)
    ),
    c11 = nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      correlation = nlme::corCAR1(form = ~ age | Subject)
    ),
    c15 = nlme::lme(distance ~ age + Sex, random = ~ 1 | id, data = O)
  )
  for (nm in names(ortho)) {
    expect_equal(
      .beta_slopes(ortho[[nm]]),
      .oracle(ortho[[nm]], O, "distance", "age"),
      tolerance = 1e-6,
      info = nm
    )
  }
  # Case 13b: a subset on a factor. Case 13c: NA dropped.
  c13b <- nlme::lme(
    distance ~ age,
    random = ~ 1 | Subject,
    data = O,
    subset = Sex == "Male"
  )
  m <- O[O$Sex == "Male", ]
  expect_equal(
    unname(.beta_slopes(c13b)),
    unname(nlme::fixef(c13b)[2L] * stats::sd(m$age) / stats::sd(m$distance)),
    tolerance = 1e-6
  )
  c13c <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 1 | Subject,
    data = On,
    na.action = na.omit
  )
  expect_equal(
    .beta_slopes(c13c),
    .oracle(c13c, On[!is.na(On$distance), ], "distance", "age"),
    tolerance = 1e-6
  )
  bw <- list(
    bw1 = nlme::lme(weight ~ Time + Diet, random = ~ 1 | Rat, data = BW),
    bw3 = nlme::lme(
      weight ~ Time + Diet,
      random = ~ 1 | Rat,
      data = BW,
      weights = nlme::varExp(form = ~Time)
    ),
    bw8 = nlme::lme(
      weight ~ Time + Diet,
      random = ~ 1 | Rat,
      data = BW,
      correlation = nlme::corAR1(form = ~ 1 | Rat)
    ),
    bw11 = nlme::lme(
      weight ~ Time + Diet,
      random = ~ 1 | Rat,
      data = BW,
      correlation = nlme::corCAR1(form = ~ Time | Rat)
    )
  )
  for (nm in names(bw)) {
    expect_equal(
      .beta_slopes(bw[[nm]]),
      .oracle(bw[[nm]], BW, "weight", "Time"),
      tolerance = 1e-6,
      info = nm
    )
  }
  # A random slope under pdDiag reads a copy divided by its SD, without
  # centring (decision 13c of 2026-12-18): centring it would change the
  # model. The refit by hand does the same.
  rs <- nlme::lme(
    distance ~ age + Sex,
    random = list(Subject = nlme::pdDiag(~age)),
    data = O
  )
  Z <- O
  Z$ages <- Z$age / sd(Z$age)
  Z$age <- as.numeric(scale(Z$age))
  Z$distance <- as.numeric(scale(Z$distance))
  hand <- nlme::lme(
    distance ~ age + Sex,
    random = list(Subject = nlme::pdDiag(~ages)),
    data = Z
  )
  expect_equal(.beta_slopes(rs), nlme::fixef(hand)[-1L], tolerance = 1e-6)
})

test_that("a variance function of the fitted values has no betas, and says why", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  BW <- .bw()
  # Case BW5: varPower() without `form`.
  fit <- nlme::lme(
    weight ~ Time + Diet,
    random = ~ 1 | Rat,
    data = BW,
    weights = nlme::varPower()
  )
  expect_warning(
    fr <- as_regression_frame(fit, standardized = "refit"),
    "depends on the fitted values",
    class = "spicy_fallback"
  )
  expect_false(any(fr$coefs$estimate_type == "beta"))
  # The same in a component of a varComb().
  fit2 <- nlme::lme(
    weight ~ Time + Diet,
    random = ~ 1 | Rat,
    data = BW,
    weights = nlme::varComb(nlme::varIdent(form = ~ 1 | Diet), nlme::varPower())
  )
  expect_warning(
    as_regression_frame(fit2, standardized = "refit"),
    "depends on the fitted values",
    class = "spicy_fallback"
  )
})

test_that("the warning names the cause of a refit that cannot be built", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  O <- .ortho()
  # An object of the call that no longer exists.
  fit <- local({
    vf <- nlme::varPower(form = ~age)
    nlme::lme(
      distance ~ age + Sex,
      random = ~ 1 | Subject,
      data = O,
      weights = vf
    )
  })
  rm("vf", envir = environment(stats::formula(fit)))
  w <- NULL
  withCallingHandlers(
    as_regression_frame(fit, standardized = "refit"),
    spicy_fallback = function(cnd) {
      w <<- conditionMessage(cnd)
      invokeRestart("muffleWarning")
    }
  )
  expect_match(
    w,
    "The `weights` argument of the call cannot be evaluated",
    fixed = TRUE
  )
  expect_false(grepl("inline function calls", w, fixed = TRUE))
  # A structure whose formula cannot be read declines.
  odd <- structure(numeric(0), class = c("varOdd", "varFunc"))
  got <- .nlme_struct_raw(odd, "age", character(0), "age")
  expect_identical(got$reason, "structure")
  lines <- .refit_declined_lines(
    list(reason = "structure", detail = c("weights", "varOdd"))
  )
  expect_match(lines, "class `varOdd`", fixed = TRUE)
  # The message of the engine, when nothing else explains the failure.
  lines <- .refit_declined_lines(
    list(reason = "engine", detail = "singular convergence (7)")
  )
  expect_identical(
    unname(lines),
    "The refit stopped with: singular convergence (7)"
  )
  # Data not found; no reason signalled.
  expect_identical(
    unname(.refit_declined_lines(list(reason = "data"))),
    "The data of the fit cannot be found."
  )
  expect_null(.refit_declined_lines(NULL))
  # Inline calls are named only when the formula has some.
  expect_false(.mixed_formula_has_call(fit))
  fit_log <- nlme::lme(
    distance ~ age + Sex,
    random = ~ log(age) | Subject,
    data = O
  )
  expect_true(.mixed_formula_has_call(fit_log))
})

test_that("a refit that fails without an inline call cites the engine", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  O <- .ortho()
  fit <- nlme::lme(distance ~ age + Sex, random = ~ 1 | Subject, data = O)
  # Any error of the refit stands for one of the engine.
  local_mocked_bindings(strip_formula_env = function(formula) {
    stop("no convergence")
  })
  expect_warning(
    fr <- as_regression_frame(fit, standardized = "refit"),
    "The refit stopped with: no convergence",
    class = "spicy_fallback"
  )
  expect_false(any(fr$coefs$estimate_type == "beta"))
})
