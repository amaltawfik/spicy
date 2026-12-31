# Fits of ivreg::ivreg(), whose class AER::ivreg() shares: each package
# registers its methods for "ivreg" over those of the other when it is
# loaded. The oracle is the summary() of the fit by its own package, or
# estimatr::iv_robust() on the same model.

.ip_data <- function() {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$grp <- rep(1:8, 4)
  d$w <- seq(0.5, 2, length.out = nrow(d))
  d$off <- d$drat / 10
  d$wt2 <- 2 * d$wt
  d
}

# The methods of class "ivreg" of `pkg` for the length of the caller, as
# in a session where it was loaded last.
.ip_methods_of <- function(pkg, env = parent.frame()) {
  generics <- list(
    base = c("summary"),
    stats = c("vcov", "hatvalues", "predict", "terms", "model.matrix"),
    sandwich = c("bread", "estfun")
  )
  for (ns in names(generics)) {
    where <- asNamespace(ns)
    for (g in generics[[ns]]) {
      local({
        gen <- g
        at <- where
        old <- utils::getS3method(gen, "ivreg", envir = at)
        withr::defer(registerS3method(gen, "ivreg", old, at), envir = env)
        new <- get(paste0(gen, ".ivreg"), envir = asNamespace(pkg))
        registerS3method(gen, "ivreg", new, at)
      })
    }
  }
}

.ip_long <- function(fit, ...) {
  as.data.frame(table_regression(fit, output = "long", ...))
}

.ip_b <- function(fit, ...) {
  lo <- .ip_long(fit, ...)
  lo <- lo[lo$estimate_type == "B" & !(lo$is_reference %in% TRUE), ]
  lo[match(names(fit$coefficients), lo$term), ]
}

# The summary() of a fit of ivreg::ivreg() by the method of its package.
.ip_summary <- function(fit) {
  .ip_methods_of("ivreg")
  s <- summary(fit, diagnostics = FALSE)
  s$ci <- stats::confint(fit)
  s
}

.ip_printed <- function(tb) paste(capture.output(print(tb)), collapse = "\n")
.ip_note <- function(tb) gsub("\u00A0|\u202F", " ", attr(tb, "note"))

.ip_expect_summary <- function(fit, info) {
  r <- .ip_b(fit)
  s <- .ip_summary(fit)
  expect_gt(nrow(r), 0L)
  cf <- unclass(s$coefficients)[r$term, , drop = FALSE]
  expect_equal(r$estimate, unname(cf[, 1L]), tolerance = 1e-10, info = info)
  expect_equal(r$std.error, unname(cf[, 2L]), tolerance = 1e-10, info = info)
  expect_equal(r$statistic, unname(cf[, 3L]), tolerance = 1e-10, info = info)
  expect_equal(r$p.value, unname(cf[, 4L]), tolerance = 1e-10, info = info)
  ci <- s$ci[r$term, , drop = FALSE]
  expect_equal(r$conf.low, unname(ci[, 1L]), tolerance = 1e-8, info = info)
  expect_equal(r$conf.high, unname(ci[, 2L]), tolerance = 1e-8, info = info)
  st <- as_regression_frame(fit)$info$fit_stats
  expect_equal(st$r_squared, s$r.squared, tolerance = 1e-10, info = info)
  expect_equal(
    st$adj_r_squared,
    s$adj.r.squared,
    tolerance = 1e-10,
    info = info
  )
  expect_equal(st$sigma, s$sigma, tolerance = 1e-10, info = info)
}

test_that("the table of ivreg::ivreg() equals its summary()", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  d <- .ip_data()
  dn <- d
  dn$wt[2L] <- NA
  dn$hp[7L] <- NA
  f <- mpg ~ wt + cyl | qsec + hp + cyl
  fits <- list(
    two_parts = ivreg::ivreg(f, data = d),
    three_parts = ivreg::ivreg(mpg ~ cyl | wt | qsec + hp, data = d),
    weights = ivreg::ivreg(f, data = d, weights = w),
    no_intercept = ivreg::ivreg(
      mpg ~ 0 + wt + cyl | 0 + qsec + hp + cyl,
      data = d,
      weights = w
    ),
    subset = ivreg::ivreg(f, data = d, subset = mpg > 14),
    offset = ivreg::ivreg(f, data = d, offset = off),
    na_exclude = ivreg::ivreg(f, data = dn, na.action = na.exclude),
    M = ivreg::ivreg(mpg ~ cyl | wt | qsec + hp, data = d, method = "M"),
    MM = ivreg::ivreg(mpg ~ cyl | wt | qsec + hp, data = d, method = "MM"),
    M_weights = ivreg::ivreg(f, data = d, weights = w, method = "M")
  )
  for (k in names(fits)) {
    .ip_expect_summary(fits[[k]], k)
  }
  # The two ways to write a formula give one table.
  expect_equal(
    .ip_b(fits$three_parts)$estimate,
    unname(fits$two_parts$coefficients[names(fits$three_parts$coefficients)]),
    tolerance = 1e-10
  )
})

test_that("an ivreg::ivreg() fit takes HC0, HC1 and the CR* of estimatr", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("estimatr")
  d <- .ip_data()
  f <- mpg ~ wt + cyl | qsec + hp + cyl
  fit <- ivreg::ivreg(f, data = d)
  for (ty in c("HC0", "HC1")) {
    er <- estimatr::iv_robust(f, data = d, se_type = ty)
    r <- .ip_b(fit, vcov = ty)
    expect_equal(r$std.error, unname(er$std.error), tolerance = 1e-8, info = ty)
  }
  for (ty in c("CR0", "CR2", "CR1S")) {
    er <- estimatr::iv_robust(
      f,
      data = d,
      clusters = grp,
      se_type = if (ty == "CR1S") "stata" else ty
    )
    r <- .ip_b(fit, vcov = ty, cluster = ~grp)
    expect_equal(r$std.error, unname(er$std.error), tolerance = 1e-8, info = ty)
    if (ty != "CR0") {
      expect_equal(r$df, unname(er$df), tolerance = 1e-6, info = ty)
    }
  }
})

test_that("an ivreg::ivreg() fit takes HC2 to HC5 on its second stage", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("ivreg")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("estimatr")
  loadNamespace("AER")
  d <- .ip_data()
  f <- mpg ~ wt + cyl | qsec + hp + cyl
  al <- mpg ~ wt + wt2 + cyl | qsec + hp + drat + cyl
  dn <- d
  dn$hp[c(3L, 20L)] <- NA
  fits <- list(
    plain = ivreg::ivreg(f, data = d),
    weights = ivreg::ivreg(f, data = d, weights = w),
    aliased = ivreg::ivreg(al, data = d),
    excluded = ivreg::ivreg(f, data = dn, na.action = na.exclude)
  )
  for (k in names(fits)) {
    fit <- fits[[k]]
    # The hat values and the matrices of ivreg's own methods.
    .ip_methods_of("ivreg")
    hats <- fit$hatvalues[, "stage_2"]
    expect_equal(
      unname(hatvalues.spicy_ivreg(fit)),
      unname(hats),
      tolerance = 1e-10,
      info = k
    )
    ref <- lapply(paste0("HC", 2:5), function(ty) {
      sqrt(diag(sandwich::vcovHC(fit, type = ty)))
    })
    names(ref) <- paste0("HC", 2:5)
    for (pkg in c("ivreg", "AER")) {
      .ip_methods_of(pkg)
      for (ty in names(ref)) {
        r <- .ip_b(fit, vcov = ty)
        r <- r[!is.na(r$std.error), ]
        expect_equal(nrow(r), length(ref[[ty]]), info = paste(k, pkg, ty))
        expect_equal(
          r$std.error,
          unname(ref[[ty]][r$term]),
          tolerance = 1e-8,
          info = paste(k, pkg, ty)
        )
      }
    }
  }
  for (ty in c("HC2", "HC3")) {
    er <- estimatr::iv_robust(f, data = d, se_type = ty)
    ew <- estimatr::iv_robust(f, data = d, weights = w, se_type = ty)
    r <- .ip_b(fits$plain, vcov = ty)
    rw <- .ip_b(fits$weights, vcov = ty)
    expect_equal(r$std.error, unname(er$std.error), tolerance = 1e-8)
    expect_equal(rw$std.error, unname(ew$std.error), tolerance = 1e-8)
    expect_equal(r$df, unname(er$df), tolerance = 1e-8)
  }
  expect_match(
    .ip_note(table_regression(fits$plain, vcov = "HC3")),
    "heteroskedasticity-robust (HC3)",
    fixed = TRUE
  )
})

test_that("the table does not depend on the package loaded last", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("ivreg")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects")
  loadNamespace("AER")
  d <- .ip_data()
  f <- mpg ~ wt + cyl | qsec + hp + cyl
  al <- mpg ~ wt + wt2 + cyl | qsec + hp + drat + cyl
  calls <- list(
    list(),
    list(vcov = "HC1"),
    list(vcov = "CR2", cluster = ~grp),
    list(show_columns = c("b", "se", "ame", "ame_se", "ame_p"))
  )
  for (own in c("AER", "ivreg")) {
    fn <- getExportedValue(own, "ivreg")
    fits <- list(
      plain = fn(f, data = d),
      offset = fn(f, data = d, offset = off),
      aliased = fn(al, data = d)
    )
    for (k in names(fits)) {
      for (a in calls) {
        under <- lapply(c(AER = "AER", ivreg = "ivreg"), function(pkg) {
          .ip_methods_of(pkg)
          expect_no_warning(lo <- do.call(.ip_long, c(list(fits[[k]]), a)))
          lo
        })
        info <- paste(own, k, a$vcov, a$show_columns[3L])
        expect_gt(nrow(under$AER), 0L)
        expect_identical(under$AER$term, under$ivreg$term, info = info)
        # The standard error of the AME of a numeric predictor rests on
        # two numerical derivatives, whose noise is not that of the other
        # package: 3e-5 of the value on Windows, more on Linux. The
        # p-value moves several times as much as the statistic, which
        # stands for it there.
        ame <- !is.null(a$show_columns)
        for (v in c(
          "estimate",
          "std.error",
          if (ame) "statistic" else "p.value"
        )) {
          expect_equal(
            under$AER[[v]],
            under$ivreg[[v]],
            tolerance = if (ame) 1e-3 else 1e-4,
            info = paste(info, v)
          )
        }
      }
    }
    # The aliased coefficient keeps its row, without a value.
    r <- .ip_b(fits$aliased)
    expect_identical(is.na(r$std.error), r$term == "wt2", info = own)
  }
})

test_that("the AME of an ivreg fit without instruments are those of its lm", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("ivreg")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  d <- .ip_data()
  f <- mpg ~ log(wt) * cyl
  read <- function(fit, a) {
    expect_no_warning(
      lo <- do.call(
        .ip_long,
        c(list(fit, show_columns = c("b", "ame", "ame_se", "ame_p")), a)
      )
    )
    lo <- lo[lo$estimate_type == "ame", ]
    lo[order(lo$term), ]
  }
  for (own in c("AER", "ivreg")) {
    fit <- getExportedValue(own, "ivreg")(f, data = d, weights = w)
    twin <- stats::lm(f, data = d, weights = w)
    for (a in list(
      list(),
      list(vcov = "HC1"),
      list(vcov = "CR2", cluster = ~grp)
    )) {
      r <- read(fit, a)
      l <- read(twin, a)
      expect_equal(sum(!is.na(r$estimate)), 3L, info = own)
      expect_identical(r$term, l$term)
      # Two lm objects, one numerical derivative each: 5e-12 apart on
      # Windows. The statistic stands for the p-value and the interval.
      for (v in c("estimate", "std.error", "df", "statistic")) {
        expect_equal(r[[v]], l[[v]], tolerance = 1e-6, info = paste(own, v))
      }
    }
  }
  # Data changed since the fit give another lm, which is not taken, and a
  # call that no longer runs none: the fit itself is kept.
  fit <- ivreg::ivreg(f, data = d)
  d$wt <- d$wt + 1
  expect_s3_class(.ivreg_ame_fit(fit), "ivreg")
  rm(d)
  expect_s3_class(.ivreg_ame_fit(fit), "ivreg")
})

test_that("the AME of an ivreg fit without instruments count its offset", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("ivreg")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("sandwich")
  d <- .ip_data()
  d$o <- d$qsec / 4
  f <- mpg ~ wt + cyl + offset(o)
  twin <- stats::lm(f, data = d, weights = w)
  read <- function(fit, type, a) {
    lo <- do.call(
      .ip_long,
      c(list(fit, show_columns = c("b", "se", "ame", "ame_se")), a)
    )
    lo <- lo[lo$estimate_type == type & lo$term != "(Intercept)", ]
    lo <- lo[!is.na(lo$std.error), ]
    expect_identical(sort(lo$term), c("cyl6", "cyl8", "wt"))
    lo[order(lo$term), ]
  }
  for (own in c("AER", "ivreg")) {
    fit <- getExportedValue(own, "ivreg")(f, data = d, weights = w)
    for (a in list(list(), list(vcov = "HC1"))) {
      ame <- read(fit, "ame", a)
      expect_no_warning(b <- read(fit, "B", a))
      # The model is linear: the AME is the coefficient, and its standard
      # error that of the coefficient, the package's own under "classical".
      expect_equal(ame$estimate, b$estimate, tolerance = 1e-6)
      expect_lt(max(abs(ame$std.error / b$std.error - 1)), 1e-2)
      if (length(a)) {
        ref <- read(twin, "ame", a)
        expect_lt(max(abs(ame$std.error / ref$std.error - 1)), 1e-6)
      }
    }
  }
  # Without its model frame, the residuals of an AER fit stay as they are:
  # the lm is not taken.
  bare <- AER::ivreg(f, data = d, weights = w, model = FALSE)
  expect_s3_class(.ivreg_ame_fit(bare), "ivreg")
})

test_that("an ivreg() fit without a predictor has the table of its lm()", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("ivreg")
  skip_if_not_installed("sandwich")
  d <- .ip_data()
  cols <- c("term", "estimate", "std.error", "statistic", "df", "p.value")
  twin <- stats::lm(mpg ~ 1, data = d, weights = w)
  for (own in c("AER", "ivreg")) {
    # The fit warns that no variable is endogenous.
    fit <- suppressWarnings(
      getExportedValue(own, "ivreg")(mpg ~ 1 | 1, data = d, weights = w)
    )
    # The leverages of an AER fit are those of both stages: no HC3.
    for (ty in c("classical", if (own == "AER") "HC1" else "HC3")) {
      r <- .ip_long(fit, vcov = ty)
      expect_identical(r$term, "(Intercept)")
      expect_equal(r[cols], .ip_long(twin, vcov = ty)[cols], tolerance = 1e-8)
    }
    st <- as_regression_frame(fit)$info$fit_stats
    expect_equal(c(st$r_squared, st$adj_r_squared), c(0, 0), tolerance = 1e-10)
  }
})

test_that("a leverage of 1 is that of the second stage", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("ivreg")
  skip_if_not_installed("sandwich")
  d <- .ip_data()
  d$only <- as.numeric(seq_len(nrow(d)) == 5L)
  for (own in c("AER", "ivreg")) {
    fit <- getExportedValue(own, "ivreg")(
      mpg ~ wt + only | qsec + hp + only,
      data = d
    )
    w <- expect_warning(
      table_regression(fit, vcov = "HC1"),
      class = "spicy_caveat"
    )
    expect_match(
      conditionMessage(w),
      "1 observation (row Hornet Sportabout) has a leverage of 1",
      fixed = TRUE,
      info = own
    )
  }
})

test_that("fits saved to a file are read in a session of either order", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("ivreg")
  src <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = FALSE)
  # See test-likelihood_path_load_order.R: covr runs the installed copy.
  is_source <- file.exists(file.path(src, "DESCRIPTION")) &&
    length(list.files(file.path(src, "R"), pattern = "\\.R$")) > 0L
  load_line <- if (is_source) {
    sprintf(
      "suppressMessages(pkgload::load_all(\"%s\", quiet = TRUE, helpers = FALSE))",
      src
    )
  } else {
    "suppressMessages(library(spicy))"
  }
  dir <- withr::local_tempdir()
  d <- .ip_data()
  f <- mpg ~ wt + cyl | qsec + hp + cyl
  fits <- list(
    AER = AER::ivreg(f, data = d),
    ivreg = ivreg::ivreg(f, data = d),
    M = ivreg::ivreg(f, data = d, method = "M")
  )
  rds <- normalizePath(file.path(dir, "fits.rds"), "/", mustWork = FALSE)
  saveRDS(fits, rds)
  run <- function(first) {
    script <- file.path(dir, "read.R")
    out <- normalizePath(file.path(dir, "out.rds"), "/", mustWork = FALSE)
    unlink(out)
    writeLines(
      c(
        sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = "")),
        sprintf("suppressMessages(loadNamespace(\"%s\"))", first),
        load_line,
        sprintf("fits <- readRDS(\"%s\")", rds),
        "res <- lapply(fits, function(f) {",
        "  lo <- as.data.frame(table_regression(f, output = \"long\"))",
        "  lo[c(\"term\", \"estimate\", \"std.error\", \"df\", \"p.value\")]",
        "})",
        "res$loaded <- intersect(c(\"AER\", \"ivreg\"), loadedNamespaces())",
        sprintf("saveRDS(res, \"%s\")", out)
      ),
      script
    )
    system2(
      file.path(R.home("bin"), "Rscript"),
      shQuote(script),
      stdout = FALSE,
      stderr = FALSE
    )
    readRDS(out)
  }
  # No package at first: the fit asks for its own.
  none <- run("stats")
  expect_setequal(none$loaded, c("AER", "ivreg"))
  for (first in c("AER", "ivreg")) {
    res <- run(first)
    for (k in names(fits)) {
      s <- fits[[k]]
      r <- res[[k]][match(names(s$coefficients), res[[k]]$term), ]
      expect_equal(r$estimate, unname(s$coefficients), tolerance = 1e-10)
      expect_equal(
        r$std.error,
        unname(sqrt(diag(stats::vcov(s)))),
        tolerance = 1e-10,
        info = paste(first, k)
      )
      expect_equal(res[[k]], none[[k]], tolerance = 1e-10)
    }
  }
})

test_that("the M- and MM-estimators have their own title and note", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  d <- .ip_data()
  fits <- lapply(c(M = "M", MM = "MM"), function(m) {
    ivreg::ivreg(mpg ~ cyl | wt | qsec + hp, data = d, method = m)
  })
  for (m in names(fits)) {
    tb <- table_regression(fits[[m]])
    title <- sprintf("IV regression (two-stage %s-estimator)", m)
    expect_match(.ip_printed(tb), paste0(title, ": mpg"), fixed = TRUE)
    expect_match(
      .ip_note(tb),
      sprintf("Std. errors: classical (%s-estimation).", m),
      fixed = TRUE
    )
    expect_no_match(.ip_printed(tb), "2SLS", fixed = TRUE)
  }
  both <- .ip_note(table_regression(list(
    ivreg::ivreg(mpg ~ cyl | wt | qsec + hp, data = d),
    fits$M
  )))
  expect_match(both, "Model 1: IV regression (2SLS)", fixed = TRUE)
  expect_match(both, "Model 2: classical (M-estimation)", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  fr <- table_regression(fits$MM)
  expect_match(
    gsub("\u00A0|\u202F", " ", .ip_printed(fr)),
    paste0(
      "R\u00E9gression par variables instrumentales ",
      "(estimateur MM en deux \u00E9tapes)"
    ),
    fixed = TRUE
  )
  expect_match(
    .ip_note(fr),
    "Erreurs standards : classiques (estimation MM)",
    fixed = TRUE
  )
})

test_that("the M- and MM-estimators refuse the sandwiches and the resamplers", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  skip_if_not_installed("sandwich")
  d <- .ip_data()
  fit <- ivreg::ivreg(mpg ~ cyl | wt | qsec + hp, data = d, method = "M")
  # The reason: sandwich's scores do not sum to 0 at the estimates.
  expect_gt(max(abs(colSums(sandwich::estfun(fit)))), 1)
  for (ty in c("HC1", "HC3", "CR2")) {
    e <- expect_error(
      table_regression(fit, vcov = ty, cluster = if (ty == "CR2") ~grp),
      class = "spicy_unsupported_vcov"
    )
    expect_match(conditionMessage(e), "robustness weights", fixed = TRUE)
  }
  e <- expect_error(
    table_regression(fit, vcov = "bootstrap"),
    class = "spicy_unsupported_vcov"
  )
  expect_match(conditionMessage(e), "two-stage M-estimator", fixed = TRUE)
})

test_that("a formula without instruments has the title of its regression", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  d <- .ip_data()
  note <- function(fit) .ip_note(table_regression(fit))
  ols <- note(ivreg::ivreg(mpg ~ wt + cyl, data = d))
  expect_match(
    ols,
    "^Note. Linear regression. Std. errors: classical \\(OLS\\)"
  )
  expect_match(
    note(ivreg::ivreg(mpg ~ wt + cyl, data = d, weights = w)),
    "classical (WLS)",
    fixed = TRUE
  )
  expect_match(
    note(ivreg::ivreg(mpg ~ wt + cyl, data = d, method = "M")),
    "^Note. Robust linear regression \\(M-estimator\\)"
  )
  expect_match(
    note(ivreg::ivreg(mpg ~ wt + cyl, data = d, method = "MM")),
    "^Note. Robust linear regression \\(MM-estimator\\)"
  )
  # The numbers of lm().
  fit <- ivreg::ivreg(mpg ~ wt + cyl, data = d)
  expect_equal(
    .ip_b(fit)$std.error,
    unname(summary(stats::lm(mpg ~ wt + cyl, d))$coefficients[, 2L]),
    tolerance = 1e-10
  )
})

test_that("ivreg::ivreg() beside lm() and an instrumented feols()", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  skip_if_not_installed("fixest")
  d <- .ip_data()
  iv <- ivreg::ivreg(mpg ~ hp | wt | qsec + disp, data = d)
  fe <- fixest::feols(mpg ~ hp | wt ~ qsec + disp, data = d)
  ols <- stats::lm(mpg ~ hp + wt, data = d)
  tb <- table_regression(list(ols, iv, fe))
  note <- .ip_note(tb)
  expect_match(note, "Model 1: linear regression", fixed = TRUE)
  expect_match(note, "Model 2, Model 3: IV regression (2SLS)", fixed = TRUE)
  lo <- .ip_long(list(ols, iv, fe))
  se <- split(lo[lo$term == "wt", "std.error"], lo$model_id[lo$term == "wt"])
  expect_length(se, 3L)
  expect_equal(se[[2L]], se[[3L]], tolerance = 1e-6)
  expect_error(
    table_regression(iv, standardized = "refit"),
    class = "spicy_error"
  )
  expect_error(
    table_regression(list(iv, iv), nested = TRUE),
    class = "spicy_error"
  )
})
