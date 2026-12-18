# A cluster column read by its name in the data of the call (`cluster =
# "id"`, `cluster = ~id`, R/abort.R) must be read on the rows of the fit.
# Data sorted after the fit, their row names rebuilt (dplyr::arrange() on a
# tibble, `rownames(d) <- NULL`), have as many rows as the fit, and the
# column was read on other rows without a word: CR1 standard errors of
# 0.0946 / 0.0746 / 0.0098 instead of 0.1527 / 0.1137 / 0.0177 on
# AER::Fatalities. The rows read are now checked against the variables of
# the model frame the fit kept, and refused when they differ. mlogit reads
# its long rows by their index and puts the column on its choice
# situations (R/regression_frame_mlogit_betareg.R).
# dev/decisions/2026-12-18-lignes-grappes-suite.md

cd_fatal <- function() {
  data("Fatalities", package = "AER", envir = environment())
  d <- as.data.frame(Fatalities)
  d$frate <- d$fatal / d$pop * 1e4
  d$st_chr <- as.character(d$state)
  d
}

# The numeric columns of the long table.
cd_long <- function(fit, ...) {
  x <- as.data.frame(table_regression(fit, ..., output = "long"))
  x[vapply(x, is.numeric, logical(1))]
}

cd_se <- function(fit, ...) {
  x <- as.data.frame(table_regression(fit, ..., output = "long"))
  x$std.error[x$estimate_type == "B"]
}

cd_err <- function(expr) tryCatch(expr, error = function(e) e)

# A copy of `d` restricted to `keep`, with fresh row names: the rows of a
# fit, in order.
cd_rows <- function(d, keep) {
  x <- d[keep, , drop = FALSE]
  rownames(x) <- NULL
  x
}

test_that("data sorted and renamed after the fit: the cluster column is refused, with two remedies that work", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("clubSandwich")
  base <- cd_fatal()
  d <- base
  fit <- lm(frate ~ beertax + unemp, data = d)
  ref <- cd_long(fit, vcov = "CR1", cluster = "state")
  # The value computed apart, clubSandwich on the fit and its own column:
  # 0.1526541887, 0.1137386126, 0.0176520818.
  expect_equal(
    cd_se(fit, vcov = "CR1", cluster = "state"),
    unname(sqrt(diag(as.matrix(
      clubSandwich::vcovCR(fit, cluster = base$state, type = "CR1")
    )))),
    tolerance = 1e-10
  )
  d <- d[order(d$beertax), ]
  rownames(d) <- NULL
  for (cl in list("state", ~state)) {
    err <- cd_err(table_regression(fit, vcov = "CR1", cluster = cl))
    expect_s3_class(err, "spicy_invalid_input")
    expect_match(
      conditionMessage(err),
      "the rows found there are not those the model was fitted on",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(err),
      "The values of `frate` on these rows are not those of the fit",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(err),
      "reordered or modified since the model was fitted",
      fixed = TRUE
    )
  }
  # Remedy 1: refit on the current data.
  expect_equal(
    cd_long(
      lm(frate ~ beertax + unemp, data = d),
      vcov = "CR1",
      cluster = "state"
    ),
    ref,
    tolerance = 1e-8
  )
  # Remedy 2: a vector in the order of the data of the fit.
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = base$state),
    ref,
    tolerance = 1e-8
  )
  # A tibble sorted by dplyr::arrange(): its row names are always 1..n.
  d <- tibble::as_tibble(base)
  fit_t <- lm(frate ~ beertax + unemp, data = d)
  expect_equal(
    cd_long(fit_t, vcov = "CR1", cluster = ~state),
    ref,
    tolerance = 1e-8
  )
  d <- dplyr::arrange(d, beertax)
  expect_error(
    table_regression(fit_t, vcov = "CR1", cluster = ~state),
    class = "spicy_invalid_input"
  )
})

test_that("data sorted after the fit with their row names kept give back the rows of the fit", {
  skip_on_cran()
  skip_if_not_installed("AER")
  base <- cd_fatal()
  d <- base
  fit <- lm(frate ~ beertax + unemp, data = d)
  ref <- cd_long(fit, vcov = "CR1", cluster = ~state)
  d <- d[order(d$beertax), ]
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = ~state),
    ref,
    tolerance = 1e-8
  )
  # Names that are not numbers.
  d <- base
  rownames(d) <- paste0("r", seq_len(nrow(d)))
  fit_r <- lm(frate ~ beertax + unemp, data = d)
  d <- d[order(d$unemp), ]
  expect_equal(
    cd_long(fit_r, vcov = "CR1", cluster = ~state),
    ref,
    tolerance = 1e-8
  )
})

test_that("the rows of a fit that dropped some, sorted and renamed after, are refused", {
  skip_on_cran()
  skip_if_not_installed("AER")
  base <- cd_fatal()
  base$unemp[c(3, 50, 200)] <- NA
  d <- base
  fit <- lm(frate ~ beertax + unemp, data = d, subset = year != "1982")
  ref <- cd_long(
    lm(
      frate ~ beertax + unemp,
      data = cd_rows(base, base$year != "1982" & !is.na(base$unemp))
    ),
    vcov = "CR2",
    cluster = "state"
  )
  expect_equal(
    cd_long(fit, vcov = "CR2", cluster = "state"),
    ref,
    tolerance = 1e-8
  )
  d <- cd_rows(d, order(d$beertax))
  expect_error(
    table_regression(fit, vcov = "CR2", cluster = "state"),
    class = "spicy_invalid_input"
  )
  # Zero weights, sorted and renamed.
  d <- cd_fatal()
  d$w <- 1
  d$w[c(4, 99, 300)] <- 0
  fz <- lm(frate ~ beertax + unemp, data = d, weights = w)
  d <- cd_rows(d, order(d$beertax))
  expect_error(
    table_regression(fz, vcov = "CR1", cluster = ~state),
    class = "spicy_invalid_input"
  )
})

test_that("no fit whose data are as they were is refused: the table equals that of the clean fit", {
  skip_on_cran()
  skip_if_not_installed("AER")
  base <- cd_fatal()
  d <- base
  f_all <- lm(frate ~ beertax + unemp, data = base)
  ref <- cd_long(f_all, vcov = "CR1", cluster = ~state)
  # A character column.
  expect_equal(
    cd_long(f_all, vcov = "CR1", cluster = "st_chr"),
    ref,
    tolerance = 1e-8
  )
  # A factor relevelled after the fit, outside the model then in it.
  fy <- lm(frate ~ beertax + year, data = d)
  ref_y <- cd_long(fy, vcov = "CR1", cluster = ~state)
  d$year <- stats::relevel(d$year, ref = "1988")
  expect_equal(
    cd_long(f_all, vcov = "CR1", cluster = ~state),
    ref,
    tolerance = 1e-8
  )
  expect_equal(
    cd_long(fy, vcov = "CR1", cluster = ~state),
    ref_y,
    tolerance = 1e-8
  )
  d <- base
  # `subset`, missing values, na.exclude, zero weights.
  dn <- base
  dn$unemp[c(3, 50, 200)] <- NA
  ref_s <- cd_long(
    lm(frate ~ beertax + unemp, data = cd_rows(base, base$year != "1982")),
    vcov = "CR1",
    cluster = ~state
  )
  expect_equal(
    cd_long(
      lm(frate ~ beertax + unemp, data = d, subset = year != "1982"),
      vcov = "CR1",
      cluster = ~state
    ),
    ref_s,
    tolerance = 1e-8
  )
  ref_n <- cd_long(
    lm(frate ~ beertax + unemp, data = cd_rows(dn, !is.na(dn$unemp))),
    vcov = "CR1",
    cluster = ~state
  )
  expect_equal(
    cd_long(
      lm(frate ~ beertax + unemp, data = dn),
      vcov = "CR1",
      cluster = ~state
    ),
    ref_n,
    tolerance = 1e-8
  )
  expect_equal(
    cd_long(
      lm(frate ~ beertax + unemp, data = dn, na.action = na.exclude),
      vcov = "CR1",
      cluster = ~state
    ),
    ref_n,
    tolerance = 1e-8
  )
  dz <- base
  dz$w <- 1
  dz$w[c(4, 99, 300)] <- 0
  expect_equal(
    cd_long(
      lm(frate ~ beertax + unemp, data = dz, weights = w),
      vcov = "CR1",
      cluster = ~state
    ),
    cd_long(
      lm(frate ~ beertax + unemp, data = cd_rows(dz, dz$w > 0), weights = w),
      vcov = "CR1",
      cluster = ~state
    ),
    tolerance = 1e-8
  )
  # Data local to a function, with `subset` and a missing value.
  fitter <- function() {
    dl <- base
    dl$g <- dl$state
    dl$unemp[5] <- NA
    lm(frate ~ beertax + unemp, data = dl, subset = year != "1983")
  }
  ref_l <- base
  ref_l$unemp[5] <- NA
  expect_equal(
    cd_long(fitter(), vcov = "CR1", cluster = ~g),
    cd_long(
      lm(
        frate ~ beertax + unemp,
        data = cd_rows(ref_l, ref_l$year != "1983" & !is.na(ref_l$unemp))
      ),
      vcov = "CR1",
      cluster = ~state
    ),
    tolerance = 1e-8
  )
  # A tibble with `subset`.
  tb <- tibble::as_tibble(base)
  expect_equal(
    cd_long(
      lm(frate ~ beertax + unemp, data = tb, subset = year != "1982"),
      vcov = "CR1",
      cluster = ~state
    ),
    ref_s,
    tolerance = 1e-8
  )
  # A `subset` that repeats rows: the model frame names the copies "1.1",
  # "2.1", ... (make.unique()).
  rep_idx <- c(1:100, 1:20)
  expect_equal(
    cd_long(
      lm(frate ~ beertax + unemp, data = d, subset = rep_idx),
      vcov = "CR1",
      cluster = ~state
    ),
    cd_long(
      lm(frate ~ beertax + unemp, data = cd_rows(base, rep_idx)),
      vcov = "CR1",
      cluster = ~state
    ),
    tolerance = 1e-8
  )
})

test_that("the check holds for the other classes that read the column in the data", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("MASS")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("nnet")
  skip_if_not_installed("carData")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("betareg")
  skip_if_not_installed("lme4")
  base <- cd_fatal()
  d <- base
  sv <- MASS::survey[
    stats::complete.cases(MASS::survey[, c("Exer", "Age", "Height", "Sex")]),
  ]
  sv$Exer <- factor(sv$Exer, levels = c("None", "Some", "Freq"), ordered = TRUE)
  sv$g <- paste0("grp", (seq_len(nrow(sv)) * 7) %% 23)
  ch <- carData::Chile[!is.na(carData::Chile$vote), ]
  ss <- lme4::sleepstudy
  ss$cl <- factor(as.integer(ss$Subject) %% 6)
  data("GasolineYield", package = "betareg", envir = environment())
  wn <- ordinal::wine
  fits <- list(
    glm = list(
      glm(
        fatal ~ beertax + unemp + offset(log(pop)),
        family = poisson,
        data = d,
        subset = year != "1982"
      ),
      ~state,
      "d",
      "CR1"
    ),
    ivreg = list(
      AER::ivreg(frate ~ beertax + unemp | unemp + spirits, data = d),
      ~state,
      "d",
      "CR2"
    ),
    polr = list(
      MASS::polr(Exer ~ Age + Height + Sex, data = sv, Hess = TRUE),
      "g",
      "sv",
      "CR1"
    ),
    clm = list(
      ordinal::clm(rating ~ temp + contact, data = wn),
      ~judge,
      "wn",
      "CR1"
    ),
    # multinom keeps no model frame: its response is compared.
    multinom = list(
      nnet::multinom(vote ~ age + statusquo, data = ch, trace = FALSE),
      ~region,
      "ch",
      "CR1"
    ),
    glmmTMB = list(
      glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = ss),
      ~cl,
      "ss",
      "CR1"
    ),
    betareg = list(
      betareg::betareg(yield ~ temp, data = GasolineYield),
      ~batch,
      "GasolineYield",
      "CR1"
    )
  )
  for (nm in names(fits)) {
    f <- fits[[nm]]
    ref <- cd_long(f[[1L]], vcov = f[[4L]], cluster = f[[2L]])
    saved <- get(f[[3L]])
    sorted <- saved[order(saved[[1L]], decreasing = TRUE), ]
    rownames(sorted) <- NULL
    assign(f[[3L]], sorted)
    expect_error(
      table_regression(f[[1L]], vcov = f[[4L]], cluster = f[[2L]]),
      class = "spicy_invalid_input",
      info = nm
    )
    assign(f[[3L]], saved)
    expect_equal(
      cd_long(f[[1L]], vcov = f[[4L]], cluster = f[[2L]]),
      ref,
      # The same fit read twice; polr, clm, multinom, glmmTMB and betareg
      # are estimated by an optimizer (tolerance of commun_suites.md).
      tolerance = 1e-6,
      info = nm
    )
  }
})

test_that("fits that keep no model frame are checked by the response they keep", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("nnet")
  skip_if_not_installed("carData")
  base <- cd_fatal()
  # glm(model = FALSE) keeps `$y`.
  d <- base
  fg <- glm(
    fatal ~ beertax + offset(log(pop)),
    family = poisson,
    data = d,
    model = FALSE
  )
  ref <- cd_long(fg, vcov = "CR1", cluster = ~state)
  d <- cd_rows(d, order(d$beertax))
  err <- cd_err(table_regression(fg, vcov = "CR1", cluster = ~state))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "The values of `fatal`", fixed = TRUE)
  d <- base
  expect_equal(
    cd_long(fg, vcov = "CR1", cluster = ~state),
    ref,
    tolerance = 1e-8
  )
  # lm(model = FALSE) keeps no `$y`: its response is its fitted values
  # plus its residuals.
  fl <- lm(frate ~ beertax, data = d, model = FALSE)
  expect_null(fl$y)
  expect_equal(
    cd_long(fl, vcov = "CR1", cluster = ~state),
    cd_long(lm(frate ~ beertax, data = base), vcov = "CR1", cluster = ~state),
    tolerance = 1e-8
  )
  d <- cd_rows(base, order(base$beertax))
  err <- cd_err(table_regression(fl, vcov = "CR1", cluster = ~state))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "The values of `frate`", fixed = TRUE)
  # The difference is relative: variables of small values are compared
  # like any others, with the frame of the fit and without it.
  d <- base
  d$tiny <- d$frate * 1e-9
  d$small <- d$beertax * 1e-9
  ft <- lm(tiny ~ small, data = d, model = FALSE)
  ft_frame <- lm(tiny ~ small, data = d)
  expect_no_error(table_regression(ft, vcov = "CR1", cluster = ~state))
  expect_no_error(table_regression(ft_frame, vcov = "CR1", cluster = ~state))
  d <- cd_rows(d, order(d$beertax))
  for (f in list(ft, ft_frame)) {
    err <- cd_err(table_regression(f, vcov = "CR1", cluster = ~state))
    expect_s3_class(err, "spicy_invalid_input")
    expect_match(conditionMessage(err), "The values of `tiny`", fixed = TRUE)
  }
  d <- base
  # A binary multinom.
  ch <- carData::Chile[carData::Chile$vote %in% c("Y", "N"), ]
  ch$vote <- droplevels(ch$vote)
  fm <- nnet::multinom(vote ~ age + statusquo, data = ch, trace = FALSE)
  ref_m <- cd_long(fm, vcov = "CR1", cluster = ~region)
  ch0 <- ch
  ch <- cd_rows(ch, order(ch$age, decreasing = TRUE))
  expect_error(
    table_regression(fm, vcov = "CR1", cluster = ~region),
    class = "spicy_invalid_input"
  )
  ch <- ch0
  expect_equal(
    cd_long(fm, vcov = "CR1", cluster = ~region),
    ref_m,
    tolerance = 1e-6
  )
  # A multinom on a matrix of counts keeps the shares of its columns;
  # the column is read on the rows of the fit. (Its CR1 fails in
  # sandwich::vcovCL(), "invalid 'ncol' value": noted apart.)
  set.seed(3)
  cn <- data.frame(x = rnorm(60), g = rep(1:12, each = 5))
  cn$a <- rpois(60, 3)
  cn$b <- rpois(60, 3 + (cn$x > 0))
  cn$c <- rpois(60, 2)
  fc <- nnet::multinom(cbind(a, b, c) ~ x, data = cn, trace = FALSE)
  expect_identical(spicy:::resolve_cluster(~g, fc), cn$g)
  cn0 <- cn
  cn <- cd_rows(cn, order(cn$x))
  expect_error(
    spicy:::resolve_cluster(~g, fc),
    class = "spicy_invalid_input"
  )
  cn <- cn0
})

test_that("a glm without its frame is compared in the convention of its family", {
  skip_on_cran()
  skip_if_not_installed("AER")
  base <- cd_fatal()
  base$high <- base$frate > stats::median(base$frate)
  base$highf <- factor(base$high, labels = c("low", "high"))
  base$succ <- (seq_len(nrow(base)) %% 5L) + 1L
  base$fail <- 6L - base$succ
  d <- base
  fits <- list(
    factor = glm(
      highf ~ beertax + unemp,
      family = binomial,
      data = d,
      model = FALSE
    ),
    counts = glm(
      cbind(succ, fail) ~ beertax + unemp,
      family = binomial,
      data = d,
      model = FALSE
    ),
    logical = glm(
      high ~ beertax + unemp,
      family = quasibinomial,
      data = d,
      model = FALSE
    )
  )
  for (nm in names(fits)) {
    # The same fit, its clusters by name and as a vector.
    expect_equal(
      cd_long(fits[[nm]], vcov = "CR1", cluster = ~state),
      cd_long(fits[[nm]], vcov = "CR1", cluster = base$state),
      tolerance = 1e-8,
      info = nm
    )
  }
  d <- cd_rows(d, order(d$beertax))
  for (nm in names(fits)) {
    err <- cd_err(table_regression(fits[[nm]], vcov = "CR1", cluster = ~state))
    expect_s3_class(err, "spicy_invalid_input")
    expect_match(
      conditionMessage(err),
      "are not those the model was fitted on",
      fixed = TRUE,
      info = nm
    )
  }
  # The binomial family writes the response of a row of zero weight as 0,
  # whatever the data hold: the rows of positive weight are compared.
  d <- base
  d$w <- 1
  d$w[which(d$high)[1:3]] <- 0
  fz <- glm(
    high ~ beertax,
    family = binomial,
    data = d,
    weights = w,
    model = FALSE
  )
  expect_true(all(fz$y[d$w == 0] == 0))
  expect_null(spicy:::.cluster_response_mismatch(fz, stats::model.frame(fz)))
  d <- cd_rows(d, order(d$beertax))
  expect_identical(
    spicy:::.cluster_response_mismatch(fz, stats::model.frame(fz)),
    "high"
  )
})

test_that("a model made of transformed terms alone is checked like the others", {
  skip_on_cran()
  skip_if_not_installed("AER")
  base <- cd_fatal()
  base$unemp[c(3, 50, 200)] <- NA
  d <- base
  fit <- lm(
    log(frate) ~ poly(beertax, 2) + log(unemp) + factor(year),
    data = d,
    subset = year != "1982"
  )
  # No variable of the frame has the name of a column of the data.
  expect_length(intersect(names(stats::model.frame(fit)), names(d)), 0L)
  used <- base$year != "1982" & !is.na(base$unemp)
  ref <- cd_long(fit, vcov = "CR1", cluster = base$state[used])
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = ~state),
    ref,
    tolerance = 1e-8
  )
  # Sorted with their names kept: the rows are found by name.
  d <- base[order(base$beertax), ]
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = ~state),
    ref,
    tolerance = 1e-8
  )
  # Sorted and renamed: refused, the term named.
  d <- cd_rows(base, order(base$beertax))
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = ~state))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(
    conditionMessage(err),
    "The values of `log(frate)` on these rows",
    fixed = TRUE
  )
  # A generalized linear model, no row dropped.
  d <- base
  fg <- glm(
    I(frate > 2) ~ log(beertax) + factor(year),
    family = binomial,
    data = d
  )
  ref_g <- cd_long(fg, vcov = "CR1", cluster = base$state)
  expect_equal(
    cd_long(fg, vcov = "CR1", cluster = ~state),
    ref_g,
    tolerance = 1e-8
  )
  d <- cd_rows(base, order(base$beertax))
  expect_error(
    table_regression(fg, vcov = "CR1", cluster = ~state),
    class = "spicy_invalid_input"
  )
  # A variable of the model removed from the data after the fit: the
  # terms cannot be evaluated, and the columns left are compared.
  d <- base
  f2 <- lm(frate ~ beertax + unemp, data = d)
  ref2 <- cd_long(f2, vcov = "CR1", cluster = ~state)
  d$unemp <- NULL
  expect_equal(
    cd_long(f2, vcov = "CR1", cluster = ~state),
    ref2,
    tolerance = 1e-8
  )
  d <- cd_rows(d, order(d$beertax))
  err <- cd_err(table_regression(f2, vcov = "CR1", cluster = ~state))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "The values of `frate`", fixed = TRUE)
})

test_that("a fit that keeps neither its frame nor its response is refused, and the vector goes through", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("survival")
  base <- cd_fatal()
  d <- base
  fg <- glm(
    fatal ~ beertax + offset(log(pop)),
    family = poisson,
    data = d,
    model = FALSE,
    y = FALSE
  )
  for (cl in list(~state, "state")) {
    err <- cd_err(table_regression(fg, vcov = "CR1", cluster = cl))
    expect_s3_class(err, "spicy_invalid_input")
    expect_match(
      conditionMessage(err),
      "cannot be checked against those the model was fitted on",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(err),
      "keeps neither its model frame nor its response",
      fixed = TRUE
    )
  }
  # The two remedies: the vector, and the fit with its response.
  fy <- glm(
    fatal ~ beertax + offset(log(pop)),
    family = poisson,
    data = d,
    model = FALSE
  )
  expect_equal(
    cd_long(fg, vcov = "CR1", cluster = base$state),
    cd_long(fy, vcov = "CR1", cluster = ~state),
    tolerance = 1e-8
  )
  # A Cox model fitted with `y = FALSE`.
  lung <- survival::lung[!is.na(survival::lung$inst), ]
  fc <- survival::coxph(
    survival::Surv(time, status) ~ age + sex,
    data = lung,
    y = FALSE
  )
  err <- cd_err(table_regression(fc, vcov = "CR0", cluster = ~inst))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "cannot be checked", fixed = TRUE)
  expect_equal(
    cd_long(fc, vcov = "CR0", cluster = lung$inst),
    cd_long(
      survival::coxph(survival::Surv(time, status) ~ age + sex, data = lung),
      vcov = "CR0",
      cluster = ~inst
    ),
    tolerance = 1e-8
  )
})

test_that("an rms cph that dropped rows is checked by the response it keeps", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  lung <- survival::lung
  lung$g <- rep(1:19, length.out = nrow(lung))
  used <- stats::complete.cases(lung[c("age", "ph.karno", "wt.loss")])
  d <- lung
  # 14 rows have a missing value: survival's model.frame() cannot rebuild
  # the frame of this fit, and its rows are read by the names of its
  # design matrix.
  fit <- rms::cph(
    survival::Surv(time, status) ~ age + ph.karno + wt.loss,
    data = d,
    x = TRUE,
    y = TRUE
  )
  expect_identical(nrow(fit$x), sum(used))
  ref <- cd_long(fit, vcov = "CR0", cluster = lung$g[used])
  # The value computed apart, rms::robcov() on the fit and the whole
  # column, which it cuts to the rows of the fit itself: 0.0103134,
  # 0.0065219, 0.0064599.
  expect_equal(
    cd_se(fit, vcov = "CR0", cluster = ~g),
    unname(sqrt(diag(rms::robcov(fit, cluster = lung$g)$var))),
    tolerance = 1e-8
  )
  expect_equal(cd_long(fit, vcov = "CR0", cluster = ~g), ref, tolerance = 1e-10)
  # Sorted with their names kept: the rows of the fit by name (a refusal,
  # should the frame of such a fit be rebuilt one day), never the
  # clusters of other rows.
  d <- lung[order(lung$age, lung$time), ]
  got <- cd_err(cd_long(fit, vcov = "CR0", cluster = ~g))
  if (inherits(got, "error")) {
    expect_s3_class(got, "spicy_invalid_input")
  } else {
    expect_equal(got, ref, tolerance = 1e-10)
  }
  # Sorted and renamed: the names give other rows, and the response the
  # fit keeps says so.
  rownames(d) <- NULL
  for (cl in list(~g, "g")) {
    err <- cd_err(table_regression(fit, vcov = "CR0", cluster = cl))
    expect_s3_class(err, "spicy_invalid_input")
    expect_match(
      conditionMessage(err),
      "the rows found there are not those the model was fitted on",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(err),
      "The values of `survival::Surv(time, status)` on these rows",
      fixed = TRUE
    )
  }
  # Without its design matrix the fit records no row: the refusal says
  # so on data left as they were, with the remedy of this class.
  d <- lung
  f0 <- rms::cph(
    survival::Surv(time, status) ~ age + ph.karno + wt.loss,
    data = d
  )
  err <- cd_err(table_regression(f0, vcov = "CR0", cluster = ~g))
  expect_s3_class(err, "spicy_invalid_input")
  # While model.frame() fails on this fit (rms 8.3.0, survival 3.8.13).
  if (inherits(cd_err(stats::model.frame(f0)), "error")) {
    expect_match(
      conditionMessage(err),
      "gives 228 values, read in the data of the model, but the model used 214 rows",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(err),
      "The fit keeps no model frame: the rows it left out cannot be found in these data.",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(err),
      "Refit the model with `x = TRUE, y = TRUE`",
      fixed = TRUE
    )
  }
})

test_that("a fit without a frame that dropped rows: the refusal names the frame, not the data", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  bw <- MASS::birthwt
  bw$g <- rep(1:21, each = 9)
  bw$ord <- cut(bw$bwt, c(0, 2500, 3000, 3500, 6000), ordered_result = TRUE)
  bw$age[c(3, 40, 77)] <- NA
  d <- bw
  # The remedy: the fit with its frame reads the column on its rows.
  fm <- MASS::polr(ord ~ age + lwt, data = d, Hess = TRUE)
  expect_equal(
    cd_long(fm, vcov = "CR1", cluster = ~g),
    cd_long(fm, vcov = "CR1", cluster = bw$g[!is.na(bw$age)]),
    tolerance = 1e-10
  )
  fit <- MASS::polr(ord ~ age + lwt, data = d, model = FALSE, Hess = TRUE)
  # model.frame() fails on this fit, whose call keeps `model = FALSE`
  # (MASS 7.3-66): it records no row. A frame rebuilt from the data would
  # send the column to the check of the response, tested above.
  if (!inherits(cd_err(stats::model.frame(fit)), "error")) {
    skip("model.frame() of a polr fitted with `model = FALSE` now works.")
  }
  for (cl in list(~g, "g")) {
    err <- cd_err(table_regression(fit, vcov = "CR1", cluster = cl))
    expect_s3_class(err, "spicy_invalid_input")
    expect_match(
      conditionMessage(err),
      "gives 189 values, read in the data of the model, but the model used 186 rows",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(err),
      "The fit keeps no model frame: the rows it left out cannot be found in these data.",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(err),
      "Refit the model with its frame (`model = TRUE`).",
      fixed = TRUE
    )
    expect_no_match(conditionMessage(err), "have changed", fixed = TRUE)
  }
})

test_that("a coxph with time-transform terms: the cluster-robust variance is refused with its reason", {
  skip_on_cran()
  skip_if_not_installed("survival")
  lung <- survival::lung[!is.na(survival::lung$inst), ]
  log_time <- function(x, t, ...) x * log(t)
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + tt(sex),
    data = lung,
    tt = log_time
  )
  for (cl in list(~inst, lung$inst)) {
    for (ty in c("CR0", "CR1")) {
      err <- cd_err(table_regression(fit, vcov = ty, cluster = cl))
      expect_s3_class(err, "spicy_unsupported_vcov")
      expect_match(
        conditionMessage(err),
        "is not available for a `coxph` fit with time-transform `tt()` terms",
        fixed = TRUE
      )
    }
  }
  # The remedy: the variance coxph() computes itself with `cluster = `.
  fit_c <- survival::coxph(
    survival::Surv(time, status) ~ age + tt(sex),
    data = lung,
    cluster = inst,
    tt = log_time
  )
  x <- as.data.frame(table_regression(fit_c, output = "long"))
  expect_equal(
    x$std.error[!is.na(x$std.error)],
    unname(sqrt(diag(fit_c$var))),
    tolerance = 1e-10
  )
  expect_false(isTRUE(all.equal(fit_c$var, fit_c$naive.var)))
  # A Cox model without such terms keeps its sandwich.
  f0 <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = lung)
  expect_no_error(table_regression(f0, vcov = "CR0", cluster = ~inst))
})

test_that("a column absent from data that are found is not blamed on a function", {
  skip_on_cran()
  skip_if_not_installed("AER")
  d <- cd_fatal()
  fit <- lm(frate ~ beertax, data = d)
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = "nope"))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "column not found", fixed = TRUE)
  expect_no_match(
    conditionMessage(err),
    "cannot be found from where",
    fixed = TRUE
  )
})

test_that("an lme reads its rows from the copy of its data it keeps", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("clubSandwich")
  o <- as.data.frame(nlme::Orthodont)
  fit <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = o)
  ref <- cd_long(fit, vcov = "CR2", cluster = ~Subject)
  o <- cd_rows(o, order(o$distance))
  expect_equal(
    cd_long(fit, vcov = "CR2", cluster = ~Subject),
    ref,
    tolerance = 1e-8
  )
})

test_that("data that cannot be found from the formula are named, and the vector remedy works", {
  skip_on_cran()
  skip_if_not_installed("AER")
  base <- cd_fatal()
  fitter <- function(f) {
    dl <- base
    dl$g <- dl$state
    lm(f, data = dl)
  }
  fit <- fitter(frate ~ beertax + unemp)
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = ~g))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(
    conditionMessage(err),
    "The data of the model (`dl`) cannot be found from where its formula was created",
    fixed = TRUE
  )
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = "g"))
  expect_match(conditionMessage(err), "(`dl`)", fixed = TRUE)
  ref <- cd_long(
    lm(frate ~ beertax + unemp, data = base),
    vcov = "CR1",
    cluster = ~state
  )
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = base$state),
    ref,
    tolerance = 1e-8
  )
  # The other remedy: the formula built inside the function.
  fitter_in <- function() {
    dl <- base
    dl$g <- dl$state
    lm(frate ~ beertax + unemp, data = dl)
  }
  expect_equal(
    cd_long(fitter_in(), vcov = "CR1", cluster = ~g),
    ref,
    tolerance = 1e-8
  )
  # An ivreg fitted in a function, its formula built there.
  fitter_iv <- function() {
    dl <- base
    dl$st <- dl$state
    AER::ivreg(frate ~ beertax + unemp | unemp + spirits, data = dl)
  }
  expect_equal(
    cd_long(fitter_iv(), vcov = "CR1", cluster = ~st),
    cd_long(
      AER::ivreg(frate ~ beertax + unemp | unemp + spirits, data = base),
      vcov = "CR1",
      cluster = ~state
    ),
    tolerance = 1e-8
  )
})

# ---- mlogit ---------------------------------------------------------------

cd_fishing <- function() {
  data("Fishing", package = "mlogit", envir = environment())
  fi <- Fishing
  fi$g <- rep(1:60, length.out = nrow(fi))
  fi$h <- rep(1:2, length.out = nrow(fi))
  fi
}

test_that("mlogit: a cluster column of the long data is put on the choice situations", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  fi <- cd_fishing()
  fl <- mlogit::dfidx(fi, varying = 2:9, shape = "wide", choice = "mode")
  fit <- mlogit::mlogit(mode ~ price + catch, data = fl)
  ref <- cd_long(fit, vcov = "CR1", cluster = fi$g)
  expect_equal(cd_long(fit, vcov = "CR1", cluster = ~g), ref, tolerance = 1e-10)
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = "g"),
    ref,
    tolerance = 1e-10
  )
  # sandwich::vcovCL() on the vector per situation, alone:
  # 0.104133269060, 0.132888804842, 0.119174767606, 0.002346125875,
  # 0.115143583011.
  vc <- sandwich::vcovCL(fit, cluster = fi$g, type = "HC0", cadjust = TRUE)
  x <- as.data.frame(table_regression(
    fit,
    vcov = "CR1",
    cluster = ~g,
    output = "long"
  ))
  b <- x[x$estimate_type == "B", ]
  expect_equal(
    sort(b$std.error),
    sort(unname(sqrt(diag(vc)))),
    tolerance = 1e-10
  )
  expect_equal(
    sort(unname(sqrt(diag(vc)))),
    c(
      0.002346125875,
      0.104133269060,
      0.115143583011,
      0.119174767606,
      0.132888804842
    ),
    # mlogit is estimated by an optimizer: inference columns to 1e-3.
    tolerance = 1e-3
  )
  # Two variables.
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = ~ g + h),
    cd_long(fit, vcov = "CR1", cluster = interaction(fi$g, fi$h, drop = TRUE)),
    tolerance = 1e-10
  )
  # The long rows are matched by their index: reordered, they still give
  # the same table.
  fl <- fl[order(fl$price), ]
  expect_equal(cd_long(fit, vcov = "CR1", cluster = ~g), ref, tolerance = 1e-10)
  # A variable of the model changed after the fit is refused.
  fl <- mlogit::dfidx(fi, varying = 2:9, shape = "wide", choice = "mode")
  fl$catch <- rev(fl$catch)
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = ~g))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "The values of `catch`", fixed = TRUE)
  # So is an index that no longer holds the situations of the fit.
  fl <- mlogit::dfidx(fi[-1, ], varying = 2:9, shape = "wide", choice = "mode")
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = ~g))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "The values of `idx`", fixed = TRUE)
})

test_that("mlogit: the index of a panel is read by name, and its columns by situation and alternative", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  data("Train", package = "mlogit", envir = environment())
  tr <- Train
  tr$g <- tr$id %% 20L
  tl <- mlogit::dfidx(
    tr,
    choice = "choice",
    varying = 4:11,
    sep = "_",
    idx = list(c("choiceid", "id")),
    idnames = c("chid", "alt")
  )
  fit <- mlogit::mlogit(choice ~ price + time | 0, data = tl)
  # The individual of the panel is a column of the index, between the
  # situation and the alternative, and not a column of the data.
  expect_identical(names(tl$idx), c("chid", "id", "alt"))
  expect_false("id" %in% names(tl))
  ref <- cd_long(fit, vcov = "CR1", cluster = tr$id)
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = ~id),
    ref,
    tolerance = 1e-10
  )
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = "id"),
    ref,
    tolerance = 1e-10
  )
  # sandwich::vcovCL() on the vector per situation, alone.
  vc <- sandwich::vcovCL(fit, cluster = tr$id, type = "HC0", cadjust = TRUE)
  x <- as.data.frame(table_regression(
    fit,
    vcov = "CR1",
    cluster = ~id,
    output = "long"
  ))
  expect_equal(
    sort(x$std.error[x$estimate_type == "B"]),
    sort(unname(sqrt(diag(vc)))),
    tolerance = 1e-10
  )
  # A column of the data of a panel.
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = ~g),
    cd_long(fit, vcov = "CR1", cluster = tr$g),
    tolerance = 1e-10
  )
  # The index and a column together: `g` is a function of `id`.
  expect_equal(
    cd_long(fit, vcov = "CR1", cluster = ~ id + g),
    ref,
    tolerance = 1e-10
  )
  # A name that is in neither: the columns of the index are listed.
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = ~nope))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "\"id\"", fixed = TRUE)
})

test_that("mlogit: a cluster column that varies within a choice situation is refused", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  fi <- cd_fishing()
  fl <- mlogit::dfidx(fi, varying = 2:9, shape = "wide", choice = "mode")
  fl$gv <- fl$g
  fl$gv[seq(1, nrow(fl), by = 7)] <- 999L
  fit <- mlogit::mlogit(mode ~ price + catch, data = fl)
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = ~gv))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(
    conditionMessage(err),
    "`cluster = ~gv` varies within 676 choice situation(s)",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err),
    "one value per choice situation",
    fixed = TRUE
  )
  # A missing value in some rows of a situation varies too.
  fl$gv <- fl$g
  fl$gv[2] <- NA
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = ~gv))
  expect_match(conditionMessage(err), "varies within 1 choice", fixed = TRUE)
})

test_that("mlogit fitted on wide data: the column is read per situation and checked", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  fi <- cd_fishing()
  fit <- mlogit::mlogit(
    mode ~ price + catch,
    data = fi,
    shape = "wide",
    varying = 2:9,
    choice = "mode"
  )
  ref <- cd_long(fit, vcov = "CR1", cluster = fi$g)
  expect_equal(cd_long(fit, vcov = "CR1", cluster = ~g), ref, tolerance = 1e-10)
  fi <- cd_rows(fi, order(fi$income))
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = ~g))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "The values of `mode`", fixed = TRUE)
  # A situation removed after the fit: refused for the length.
  fi <- cd_fishing()[-1, ]
  err <- cd_err(table_regression(fit, vcov = "CR1", cluster = ~g))
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "has length 1181", fixed = TRUE)
})

test_that("mlogit with zero weights: one refusal, from the fit, whatever the variance", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  fi <- cd_fishing()
  fi$w <- rep(c(1, 2), length.out = nrow(fi))
  fi$w[c(10, 200, 201)] <- 0
  fz <- mlogit::dfidx(fi, varying = 2:9, shape = "wide", choice = "mode")
  fit <- mlogit::mlogit(mode ~ price + catch, data = fz, weights = w)
  for (v in c("classical", "HC0", "CR0", "CR1", "CR2", "bootstrap")) {
    err <- cd_err(table_regression(
      fit,
      vcov = v,
      cluster = if (startsWith(v, "CR")) ~g
    ))
    expect_s3_class(err, "spicy_unsupported")
    expect_false(inherits(err, "spicy_unsupported_vcov"))
    expect_match(
      conditionMessage(err),
      "3 choice situation(s) have a weight of 0",
      fixed = TRUE
    )
  }
  # The remedy: the fit without those situations, clustered by name.
  fd_rows <- fi[fi$w > 0, ]
  fd <- mlogit::dfidx(fd_rows, varying = 2:9, shape = "wide", choice = "mode")
  fit_d <- mlogit::mlogit(mode ~ price + catch, data = fd, weights = w)
  vc <- sandwich::vcovCL(
    fit_d,
    cluster = fd_rows$g,
    type = "HC0",
    cadjust = TRUE
  )
  x <- as.data.frame(table_regression(
    fit_d,
    vcov = "CR1",
    cluster = ~g,
    output = "long"
  ))
  expect_equal(
    sort(x$std.error[x$estimate_type == "B"]),
    sort(unname(sqrt(diag(vc)))),
    tolerance = 1e-10
  )
})

test_that("a weighted mlogit is reported as weighted", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  fi <- cd_fishing()
  fi$w <- rep(c(1, 2, 3), length.out = nrow(fi))
  fw <- mlogit::dfidx(fi, varying = 2:9, shape = "wide", choice = "mode")
  fit_w <- mlogit::mlogit(mode ~ price + catch, data = fw, weights = w)
  expect_identical(as_regression_frame(fit_w)$info$weights_kind, "case")
  fit_u <- mlogit::mlogit(mode ~ price + catch, data = fw)
  expect_identical(as_regression_frame(fit_u)$info$weights_kind, "none")
  # Constant weights: mlogit divides them by their mean, the fit is the
  # unweighted one.
  fw$w2 <- 2
  fit_c <- mlogit::mlogit(mode ~ price + catch, data = fw, weights = w2)
  expect_identical(as_regression_frame(fit_c)$info$weights_kind, "none")
})

# ---- lme with `subset` and missing values ---------------------------------

test_that("an lme with subset and missing values: the CR refusal gives the remedy that works", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("clubSandwich")
  o <- as.data.frame(nlme::Orthodont)
  o$distance[c(5, 30, 70)] <- NA
  fit <- nlme::lme(
    distance ~ age,
    random = ~ 1 | Subject,
    data = o,
    subset = age > 8,
    na.action = na.omit
  )
  # Sentinel: the refusal exists because clubSandwich fails on this fit.
  alone <- tryCatch(
    clubSandwich::vcovCR(fit, type = "CR2"),
    error = function(e) e
  )
  if (!inherits(alone, "error")) {
    skip(paste0(
      "clubSandwich now computes CR* for an lme with subset and missing ",
      "values: check that the table equals the refit on the rows used, ",
      "and drop .lme_subset_na_remedy() if it does."
    ))
  }
  for (ty in c("CR1", "CR2")) {
    err <- cd_err(table_regression(fit, vcov = ty, cluster = ~Subject))
    expect_s3_class(err, "spicy_unsupported_vcov")
    expect_match(
      conditionMessage(err),
      "drops rows by `subset` and for missing values",
      fixed = TRUE
    )
    expect_no_match(conditionMessage(err), "pick an estimator", fixed = TRUE)
  }
  # The remedy: the same model on the rows it uses. clubSandwich on that
  # fit, alone: 0.9732373384, 0.0896059692.
  oc <- o[o$age > 8 & !is.na(o$distance), ]
  fit_c <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = oc)
  expect_equal(
    cd_se(fit_c, vcov = "CR2", cluster = ~Subject),
    unname(sqrt(diag(as.matrix(clubSandwich::vcovCR(fit_c, type = "CR2"))))),
    tolerance = 1e-8
  )
  expect_equal(
    unname(sqrt(diag(as.matrix(clubSandwich::vcovCR(fit_c, type = "CR2"))))),
    c(0.9732373384, 0.0896059692),
    tolerance = 1e-3
  )
  # The same estimates as the fit with `subset` and missing values.
  expect_equal(nlme::fixef(fit_c), nlme::fixef(fit), tolerance = 1e-6)
})
