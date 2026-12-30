# The AME of a survival::survreg() fit is on its median: the median survival
# time for a distribution fitted on log T, the median of the latent outcome
# for one that models the response itself. ame_survreg_oracle() (helper)
# writes that median from the coefficients and the logarithm of the scale, and
# takes its standard error from the Jacobian in both.

sm_skip <- function(...) {
  skip_on_cran()
  for (p in c("survival", "marginaleffects", "numDeriv", ...)) {
    skip_if_not_installed(p)
  }
}

sm_lung <- function() {
  d <- survival::lung[, c("time", "status", "age", "sex", "ph.ecog", "inst")]
  d <- d[stats::complete.cases(d), ]
  d$ev <- d$status - 1
  d$sexf <- factor(d$sex, labels = c("Male", "Female"))
  d$ecog <- factor(pmin(d$ph.ecog, 2))
  d$w <- 1 + (seq_len(nrow(d)) %% 3) / 2
  d$lo <- (d$age - 60) / 100
  d
}

# The AME rows of `fit`, one per effect.
sm_ame <- function(fit, ...) {
  l <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_se"),
    output = "long",
    ...
  ))
  l[l$estimate_type == "ame" & !(l$is_reference %in% TRUE), ]
}

# A survreg fit of the right-hand side `rhs` on `d`.
sm_fit <- function(rhs, d, ...) {
  survival::survreg(stats::update(survival::Surv(time, ev) ~ ., rhs), d, ...)
}

# spicy's rows against the oracle. The standard errors rest on numerical
# derivatives on both sides: 1e-3 leaves the margin of the other platforms.
sm_expect <- function(sp, or) {
  expect_gt(nrow(or), 0L)
  expect_setequal(paste0(sp$term, "|NA"), or$key)
  i <- match(or$key, paste0(sp$term, "|NA"))
  for (k in seq_along(i)) {
    expect_equal(sp$estimate[i[k]], or$est[k], tolerance = 1e-6)
    expect_equal(sp$std.error[i[k]], or$se[k], tolerance = 1e-3)
  }
}

test_that("the AME of every survreg distribution is on its median", {
  sm_skip()
  d <- sm_lung()
  dists <- c(
    "weibull",
    "exponential",
    "rayleigh",
    "lognormal",
    "loglogistic",
    "gaussian",
    "logistic",
    "t",
    "extreme"
  )
  for (dist in dists) {
    fit <- sm_fit(~ age + sexf, d, dist = dist)
    sp <- sm_ame(fit)
    sm_expect(sp, ame_survreg_oracle(fit, ~ age + sexf, d, c("age", "sexf")))
    # The median as survival gives it. The slope of a linear term is its
    # coefficient, times the mean of the medians on the log scale.
    m <- stats::predict(fit, type = "quantile", p = 0.5)
    raw <- is.null(survival::survreg.distributions[[dist]]$trans)
    slope <- stats::coef(fit)[["age"]] * if (raw) 1 else mean(m)
    expect_equal(sp$estimate[sp$term == "age"], slope, tolerance = 1e-6)
    at <- function(l) {
      nd <- transform(d, sexf = factor(l, levels = levels(d$sexf)))
      mean(stats::predict(fit, nd, type = "quantile", p = 0.5))
    }
    expect_equal(
      sp$estimate[sp$term == "sexfFemale"],
      at("Female") - at("Male"),
      tolerance = 1e-8
    )
  }
})

test_that("a median that is exp(lp) keeps the AME of predict()", {
  sm_skip()
  d <- sm_lung()
  for (dist in c("lognormal", "loglogistic")) {
    fit <- sm_fit(~ age + sexf, d, dist = dist)
    me <- as.data.frame(marginaleffects::avg_slopes(fit))
    sp <- sm_ame(fit)
    i <- match(c("age", "sexfFemale"), sp$term)
    j <- match(c("age", "sexf"), me$term)
    expect_equal(sp$estimate[i], me$estimate[j], tolerance = 1e-8)
    expect_equal(sp$std.error[i], me$std.error[j], tolerance = 1e-3)
  }
})

test_that("the standard error counts the scale of a Weibull", {
  sm_skip()
  d <- sm_lung()
  fit <- sm_fit(~ age + sexf, d)
  sp <- sm_ame(fit)
  V <- stats::vcov(fit)
  V["Log(scale)", ] <- V[, "Log(scale)"] <- 0
  without <- ame_survreg_oracle(fit, ~ age + sexf, d, c("age", "sexf"), V = V)
  female <- sp$std.error[sp$term == "sexfFemale"]
  expect_gt(
    abs(without$se[without$key == "sexfFemale|NA"] / female - 1),
    0.005
  )
  # A fixed scale has no variance.
  fixed <- sm_fit(~ age + sexf, d, scale = 0.8)
  expect_false("Log(scale)" %in% rownames(stats::vcov(fixed)))
  sm_expect(
    sm_ame(fixed),
    ame_survreg_oracle(fixed, ~ age + sexf, d, c("age", "sexf"))
  )
})

test_that("each observation has the scale of its stratum", {
  sm_skip()
  d <- sm_lung()
  Surv <- survival::Surv
  strata <- survival::strata
  # A predictor that strata() holds too moves the location and the scale.
  both <- survival::survreg(Surv(time, ev) ~ age + sexf + strata(sexf), d)
  sm_expect(
    sm_ame(both),
    ame_survreg_oracle(
      both,
      ~ age + sexf,
      d,
      c("age", "sexf"),
      stratum = function(nd) as.integer(nd$sexf)
    )
  )
  # Without a log, the median is lp + scale * log(log(2)): the contrast of the
  # stratum is its coefficient plus the change of that term.
  raw <- survival::survreg(
    Surv(time, ev) ~ age + sexf + strata(sexf),
    d,
    dist = "extreme"
  )
  sp <- sm_ame(raw)
  expect_equal(
    sp$estimate[sp$term == "sexfFemale"],
    stats::coef(raw)[["sexfFemale"]] +
      log(log(2)) * unname(raw$scale["Female"] - raw$scale["Male"]),
    tolerance = 1e-8
  )
  sm_expect(
    sp,
    ame_survreg_oracle(
      raw,
      ~ age + sexf,
      d,
      c("age", "sexf"),
      stratum = function(nd) as.integer(nd$sexf)
    )
  )
  # Two variables that strata() alone holds, one of them a number: no row.
  two <- survival::survreg(Surv(time, ev) ~ age + strata(sex, ecog), d)
  cells <- interaction(d$ecog, d$sex)
  expect_length(two$scale, nlevels(cells))
  expect_no_warning(sp <- sm_ame(two))
  sm_expect(
    sp,
    ame_survreg_oracle(two, ~age, d, "age", stratum = function(nd) {
      as.integer(interaction(nd$ecog, nd$sex))
    })
  )
})

test_that("a number in strata() has no AME, and a warning says why", {
  sm_skip()
  d <- sm_lung()
  Surv <- survival::Surv
  strata <- survival::strata
  fit <- survival::survreg(Surv(time, ev) ~ age + sex + strata(sex), d)
  for (type in c("slope", "unit")) {
    expect_warning(
      sp <- sm_ame(fit, ame_type = type),
      "No AME for `sex`: a number in `strata()` has no stratum",
      fixed = TRUE,
      class = "spicy_undefined_stat"
    )
    expect_false(is.na(sp$estimate[match("age", sp$term)]))
    expect_identical(sum(sp$term == "sex"), 1L)
    expect_true(is.na(sp$estimate[sp$term == "sex"]))
  }
  # In a call of strata() that keeps its values.
  for (f in c(
    Surv(time, ev) ~ age + sex + strata(factor(sex)),
    Surv(time, ev) ~ age + sex + strata(as.character(sex), ecog)
  )) {
    expect_warning(
      sp <- sm_ame(survival::survreg(f, d)),
      "Write it as `factor(sex)` in the formula",
      fixed = TRUE,
      class = "spicy_undefined_stat"
    )
    expect_identical(is.na(sp$estimate[sp$term == "sex"]), TRUE)
  }
  # With three values: one empty row, not one per contrast.
  three <- survival::survreg(
    Surv(time, ev) ~ age + e + strata(e),
    transform(d, e = pmin(ph.ecog, 2) + 1)
  )
  expect_warning(
    sp <- sm_ame(three),
    "No AME for `e`",
    class = "spicy_undefined_stat"
  )
  expect_identical(is.na(sp$estimate[sp$term == "e"]), TRUE)
  # The two values of a 0/1 number are its strata: its AME is their contrast.
  d$female <- d$sex - 1
  named <- sm_ame(survival::survreg(
    Surv(time, ev) ~ age + sexf + strata(sexf),
    d
  ))
  for (f in c(
    Surv(time, ev) ~ age + female + strata(female),
    Surv(time, ev) ~ age + female + strata(factor(female))
  )) {
    expect_no_warning(sp <- sm_ame(survival::survreg(f, d)))
    expect_equal(
      sp$estimate[sp$term == "female"],
      named$estimate[named$term == "sexfFemale"],
      tolerance = 1e-6
    )
  }
  # strata() alone: nothing has an AME, and the warning says so.
  alone <- survival::survreg(Surv(time, ev) ~ strata(sex), d)
  expect_warning(
    sp <- sm_ame(alone),
    "the model has no predictor of its outcome",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_identical(nrow(sp), 0L)
  # What the warning asks for.
  factored <- survival::survreg(
    Surv(time, ev) ~ age + factor(sex) + strata(sex),
    d
  )
  expect_no_warning(sp <- sm_ame(factored))
  expect_identical(nrow(sp), 2L)
  expect_false(anyNA(sp$estimate))
  # A stratum on a threshold: the median jumps there, exp(lp) does not.
  cut <- survival::survreg(Surv(time, ev) ~ age + sexf + strata(age > 60), d)
  expect_warning(
    sp <- sm_ame(cut),
    "the prediction of the model jumps",
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(sp$estimate[match("age", sp$term)]))
  expect_false(is.na(sp$estimate[match("sexfFemale", sp$term)]))
})

# survreg() gives a scale to the combinations of `strata(a, b)` it has seen.
# marginaleffects left the observations moved to another one out of the
# average of the contrast, and said nothing.
test_that("a contrast that leaves the strata of the data has no AME", {
  sm_skip()
  Surv <- survival::Surv
  strata <- survival::strata
  d <- sm_lung()
  d <- d[!(d$sexf == "Female" & d$ecog == "2"), ]
  fit <- survival::survreg(
    Surv(time, ev) ~ age + sexf + strata(sexf, ecog),
    d
  )
  expect_length(fit$scale, 5L)
  expect_warning(
    x <- table_regression(fit, show_columns = c("b", "ame")),
    sprintf(
      "No AME for `sexf`: moved to one of the levels compared, %d of the %d",
      sum(d$ecog == "2"),
      nrow(d)
    ),
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_match(
    gsub("\\s+", " ", paste(attr(x, "note"), collapse = " ")),
    spicy:::spicy_str("note_ame_stratum"),
    fixed = TRUE
  )
  expect_warning(sp <- sm_ame(fit), class = "spicy_undefined_stat")
  expect_identical(is.na(sp$estimate[sp$term == "sexfFemale"]), TRUE)
  expect_identical(is.na(sp$std.error[sp$term == "sexfFemale"]), TRUE)
  sm_expect(
    sp[sp$term == "age", ],
    ame_survreg_oracle(fit, ~ age + sexf, d, "age", stratum = function(nd) {
      as.integer(interaction(nd$ecog, nd$sexf))
    })
  )
  # The contrasts between the levels every observation can take stay.
  v <- survival::veteran
  v$old <- v$age > 60
  v <- v[!(v$celltype == "large" & v$old), ]
  fit <- survival::survreg(
    Surv(time, status) ~ karno + celltype + strata(celltype, old),
    v
  )
  expect_warning(
    sp <- sm_ame(fit),
    "No AME for `celltype` (large)",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(sp$term[is.na(sp$estimate)], "celltypelarge")
  expect_length(grep("^celltype", sp$term), 3L)
  # In a table of several models, after the name of the model.
  one <- survival::survreg(Surv(time, status) ~ karno + celltype, v)
  expect_warning(
    table_regression(list(one = one, six = fit), show_columns = c("b", "ame")),
    "No AME for `celltype` (six, large): moved",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
})

test_that("transformed terms and interactions are on the median", {
  sm_skip("splines")
  d <- sm_lung()
  for (rhs in list(
    ~ log(age) + sexf,
    ~ poly(age, 2) + sexf,
    ~ splines::bs(age, 4, Boundary.knots = c(30, 90)) + sexf,
    ~ age * sexf
  )) {
    fit <- sm_fit(rhs, d)
    or <- ame_survreg_oracle(fit, rhs, d, c("age", "sexf"))
    sp <- sm_ame(fit)
    sp <- sp[!is.na(sp$estimate), ]
    expect_identical(nrow(sp), 2L)
    # The row of `age` has the name of its term.
    sp$term[sp$term != "sexfFemale"] <- "age"
    sm_expect(sp, or)
  }
})

test_that("weights, subset, missing values and offset are counted", {
  sm_skip()
  d <- sm_lung()
  Surv <- survival::Surv
  vars <- c("age", "sexf")
  weighted <- survival::survreg(Surv(time, ev) ~ age + sexf, d, weights = w)
  sm_expect(
    sm_ame(weighted),
    ame_survreg_oracle(weighted, ~ age + sexf, d, vars, w = d$w)
  )
  part <- survival::survreg(Surv(time, ev) ~ age + sexf, d, subset = age > 50)
  sm_expect(
    sm_ame(part),
    ame_survreg_oracle(part, ~ age + sexf, d[d$age > 50, ], vars)
  )
  gaps <- d
  gaps$age[c(3, 40, 77)] <- NA
  full <- gaps[!is.na(gaps$age), ]
  for (action in list(stats::na.omit, stats::na.exclude)) {
    missed <- survival::survreg(
      Surv(time, ev) ~ age + sexf,
      gaps,
      na.action = action
    )
    sm_expect(
      sm_ame(missed),
      ame_survreg_oracle(missed, ~ age + sexf, full, vars)
    )
  }
  # predict() of survival leaves the offset out of new data.
  shifted <- survival::survreg(Surv(time, ev) ~ age + sexf + offset(lo), d)
  sm_expect(
    sm_ame(shifted),
    ame_survreg_oracle(shifted, ~ age + sexf + offset(lo), d, vars)
  )
})

test_that("the standard error is that of the variance of the table", {
  sm_skip()
  d <- sm_lung()
  Surv <- survival::Surv
  cluster <- survival::cluster
  vars <- c("age", "sexf")
  fit <- survival::survreg(Surv(time, ev) ~ age + sexf, d)
  model <- sm_ame(fit)
  # The fit's own robust variance, which vcov() returns.
  own <- list(
    survival::survreg(Surv(time, ev) ~ age + sexf, d, robust = TRUE),
    survival::survreg(Surv(time, ev) ~ age + sexf + cluster(inst), d)
  )
  for (robust in own) {
    sp <- sm_ame(robust)
    sm_expect(sp, ame_survreg_oracle(robust, ~ age + sexf, d, vars))
    expect_gt(max(abs(sp$std.error / model$std.error - 1)), 0.01)
  }
  V <- sandwich::vcovCL(fit, cluster = d$inst, type = "HC0", cadjust = TRUE)
  sp <- sm_ame(fit, vcov = "CR1", cluster = d$inst)
  sm_expect(sp, ame_survreg_oracle(fit, ~ age + sexf, d, vars, V = V))
  expect_gt(max(abs(sp$std.error / model$std.error - 1)), 0.01)
})

test_that("a discrete change moves the median", {
  sm_skip()
  d <- sm_lung()
  fit <- sm_fit(~ age + sexf, d)
  m <- stats::predict(fit, type = "quantile", p = 0.5)
  for (type in c("unit", "sd")) {
    h <- if (type == "unit") 1 else stats::sd(d$age)
    sp <- sm_ame(fit, ame_type = type)
    expect_equal(
      sp$estimate[sp$term == "age"],
      mean(m) * expm1(h * stats::coef(fit)[["age"]]),
      tolerance = 1e-8
    )
  }
})

test_that("left and interval censoring take the same median", {
  sm_skip()
  d <- sm_lung()
  Surv <- survival::Surv
  vars <- c("age", "sexf")
  d$low <- pmax(d$time, 100)
  d$seen <- d$time > 100
  left <- survival::survreg(Surv(low, seen, type = "left") ~ age + sexf, d)
  sm_expect(sm_ame(left), ame_survreg_oracle(left, ~ age + sexf, d, vars))
  d$from <- pmax(floor(d$time / 90) * 90, 1)
  d$to <- ifelse(d$ev == 1, d$from + 90, NA)
  between <- survival::survreg(
    Surv(from, to, type = "interval2") ~ age + sexf,
    d
  )
  sm_expect(
    sm_ame(between),
    ame_survreg_oracle(between, ~ age + sexf, d, vars)
  )
})

test_that("a distribution given as a list has the AME of its median", {
  sm_skip()
  d <- sm_lung()
  named <- sm_ame(sm_fit(~ age + sexf, d))
  listed <- sm_ame(sm_fit(
    ~ age + sexf,
    d,
    dist = survival::survreg.distributions$weibull
  ))
  expect_gt(nrow(listed), 0L)
  expect_equal(listed$estimate, named$estimate, tolerance = 1e-8)
  expect_equal(listed$std.error, named$std.error, tolerance = 1e-3)
})

test_that("the median of a Weibull is that of flexsurv", {
  sm_skip("flexsurv")
  d <- sm_lung()
  fit <- sm_fit(~ age + sexf, d)
  twin <- flexsurv::flexsurvreg(
    survival::Surv(time, ev) ~ age + sexf,
    data = d,
    dist = "weibull"
  )
  medians <- function(l) {
    nd <- transform(d, sexf = factor(l, levels = levels(d$sexf)))
    s <- summary(twin, newdata = nd, type = "median", ci = FALSE, tidy = TRUE)
    # One row per distinct profile.
    key <- function(x) paste(x$age, x$sexf)
    mean(s$est[match(key(nd), key(s))])
  }
  sp <- sm_ame(fit)
  expect_equal(
    sp$estimate[sp$term == "sexfFemale"],
    medians("Female") - medians("Male"),
    tolerance = 1e-3
  )
})

test_that("a stratified fit on data local to a function keeps its AME", {
  sm_skip()
  make <- function() {
    Surv <- survival::Surv
    strata <- survival::strata
    sm_local <- sm_lung()
    survival::survreg(Surv(time, ev) ~ age + sexf + strata(sexf), sm_local)
  }
  expect_no_warning(sp <- sm_ame(make()))
  expect_identical(nrow(sp), 2L)
  expect_false(anyNA(sp$estimate))
})

test_that("a fit whose data are gone is left without its model frame", {
  sm_skip()
  make <- function() {
    Surv <- survival::Surv
    sm_gone <- sm_lung()
    fit <- survival::survreg(Surv(time, ev) ~ age, sm_gone)
    rm(sm_gone)
    fit
  }
  expect_null(spicy:::.survreg_ame_fit(make())$model)
})

test_that("the AME of a tobit is on the median of its latent outcome", {
  sm_skip("AER")
  d <- sm_lung()
  d$y <- pmax(d$time, 100)
  vars <- c("age", "sexf")
  note <- function(fit) {
    x <- table_regression(fit, show_columns = c("b", "ame"))
    gsub("\\s+", " ", paste(attr(x, "note"), collapse = " "))
  }
  on_median <- spicy:::spicy_str("note_ame_median")
  on_latent <- spicy:::spicy_str("note_ame_tobit")
  for (dist in c("weibull", "exponential", "lognormal", "loglogistic")) {
    fit <- AER::tobit(y ~ age + sexf, left = 100, dist = dist, data = d)
    sm_expect(sm_ame(fit), ame_survreg_oracle(fit, ~ age + sexf, d, vars))
    expect_match(note(fit), on_median, fixed = TRUE)
    expect_no_match(note(fit), on_latent, fixed = TRUE)
  }
  # The median of a symmetric distribution is the linear predictor.
  for (dist in c("gaussian", "logistic", "t")) {
    fit <- AER::tobit(y ~ age + sexf, left = 100, dist = dist, data = d)
    sp <- sm_ame(fit)
    i <- match(c("age", "sexfFemale"), sp$term)
    b <- c("age", "sexfFemale")
    expect_equal(sp$estimate[i], unname(stats::coef(fit)[b]), tolerance = 1e-6)
    se <- sqrt(diag(stats::vcov(fit)))[b]
    expect_equal(sp$std.error[i], unname(se), tolerance = 1e-3)
    expect_match(note(fit), on_latent, fixed = TRUE)
    expect_no_match(note(fit), on_median, fixed = TRUE)
  }
})

# insight gives the variance of a tobit without its scale, and its formula as
# an expression that is no formula.
test_that("the AME of a tobit counts its scale, its strata and its offset", {
  sm_skip("AER")
  strata <- survival::strata
  data("Affairs", package = "AER", envir = environment())
  Affairs$y <- pmax(Affairs$affairs, 0.5)
  Affairs$o <- Affairs$rating / 10
  tobit <- function(f) {
    AER::tobit(f, left = 0.5, dist = "weibull", data = Affairs)
  }
  fit <- tobit(y ~ age + yearsmarried + rating)
  vars <- c("age", "yearsmarried", "rating")
  rhs <- ~ age + yearsmarried + rating
  sm_expect(sm_ame(fit), or <- ame_survreg_oracle(fit, rhs, Affairs, vars))
  held <- stats::vcov(fit)
  held["Log(scale)", ] <- held[, "Log(scale)"] <- 0
  without <- ame_survreg_oracle(fit, rhs, Affairs, vars, V = held)
  expect_gt(max(abs(without$se / or$se - 1)), 0.02)
  # A stratum that is a predictor too, and one that is none.
  both <- tobit(y ~ age + gender + strata(gender))
  sm_expect(
    sm_ame(both),
    ame_survreg_oracle(
      both,
      ~ age + gender,
      Affairs,
      c("age", "gender"),
      stratum = function(nd) as.integer(nd$gender)
    )
  )
  alone <- tobit(y ~ age + strata(gender))
  expect_identical(sm_ame(alone)$term, "age")
  # The offset is counted, and has no row.
  for (f in c(
    y ~ age + gender + offset(o),
    y ~ age + gender + offset(rating / 10)
  )) {
    fit <- tobit(f)
    sm_expect(
      sm_ame(fit),
      ame_survreg_oracle(
        fit,
        ~ age + gender + offset(o),
        Affairs,
        c("age", "gender")
      )
    )
  }
})

test_that("the note names the median", {
  sm_skip()
  d <- sm_lung()
  note <- function(fit, ...) {
    x <- table_regression(fit, ...)
    gsub("\\s+", " ", paste(attr(x, "note"), collapse = " "))
  }
  cols <- c("b", "ame")
  time <- sm_fit(~ age + sexf, d)
  response <- sm_fit(~ age + sexf, d, dist = "extreme")
  on_time <- spicy:::spicy_str("note_ame_median_time")
  on_response <- spicy:::spicy_str("note_ame_median")
  expect_match(on_time, "median survival time", fixed = TRUE)
  expect_match(on_response, "median of the latent", fixed = TRUE)
  alone <- note(time, show_columns = cols)
  expect_match(alone, on_time, fixed = TRUE)
  expect_no_match(alone, on_response, fixed = TRUE)
  alone <- note(response, show_columns = cols)
  expect_match(alone, on_response, fixed = TRUE)
  expect_no_match(alone, on_time, fixed = TRUE)
  both <- note(list(time, response), show_columns = cols)
  expect_match(both, on_time, fixed = TRUE)
  expect_match(both, on_response, fixed = TRUE)
  expect_no_match(note(time), "median", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(
    note(time, show_columns = cols),
    "temps de survie m\u00E9dian",
    fixed = TRUE
  )
})
