# ---------------------------------------------------------------------------
# The cluster-robust variances of plm::plm() fits (R/regression_frame_plm.R):
# CR0 to CR3 and CR1S against plm::vcovHC(), fixest, clubSandwich and lm(),
# the clusters, the df and the refusals (dev/decisions/2026-12-17-plm.md,
# D2 to D5).
# ---------------------------------------------------------------------------

.plm_vc_data <- function() {
  skip_if_not_installed("plm", "2.6-6")
  e <- new.env()
  utils::data("Grunfeld", package = "plm", envir = e)
  G <- e$Grunfeld
  # Five regions of two firms each: a cluster the firms are nested in.
  G$region <- c("a", "a", "b", "b", "c", "c", "d", "d", "e", "e")[G$firm]
  G
}

.plm_vc_fit <- function(model = "within", effect = "individual", data = NULL) {
  G <- data %||% .plm_vc_data()
  plm::plm(inv ~ value + capital, data = G, model = model, effect = effect)
}

.plm_se <- function(fit, ...) {
  fr <- as_regression_frame(fit, ...)
  b <- fr$coefs[fr$coefs$estimate_type == "B", ]
  stats::setNames(b$std_error, b$term)
}


# ---- 1. Against the references -------------------------------------------------

test_that("plm CR0 is plm's Arellano HC0 and clubSandwich's CR0", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("clubSandwich")
  for (m in c("pooling", "within", "random", "fd")) {
    fit <- .plm_vc_fit(m)
    ref <- plm::vcovHC(fit, method = "arellano", type = "HC0")
    expect_equal(
      unname(.plm_se(fit, vcov = "CR0")),
      unname(sqrt(diag(ref))),
      tolerance = 1e-8
    )
    cs <- clubSandwich::vcovCR(fit, type = "CR0", cluster = "individual")
    expect_equal(
      unname(.plm_se(fit, vcov = "CR0")),
      unname(sqrt(diag(as.matrix(cs)))),
      tolerance = 1e-8
    )
  }
})

test_that("plm CR1S counts the parameters as Stata and fixest do (O3, D3)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  G <- .plm_vc_data()
  # The default of fixest, `K.fixef = "nonnested"`, the count of Stata's
  # `xtreg, fe vce(cluster)`: one row per effect and cluster.
  cases <- list(
    list("individual", "firm", "firm"),
    list("individual", "year", "firm"),
    list("twoways", "firm", "firm + year"),
    list("twoways", "year", "firm + year"),
    list("time", "year", "year"),
    list("time", "firm", "year"),
    list("individual", "region", "firm")
  )
  for (cs in cases) {
    fit <- .plm_vc_fit("within", cs[[1L]], G)
    fx <- fixest::feols(
      stats::as.formula(paste("inv ~ value + capital |", cs[[3L]])),
      G,
      cluster = stats::reformulate(cs[[2L]])
    )
    fr <- as_regression_frame(
      fit,
      vcov = "CR1S",
      cluster = spicy:::.plm_resolve_cluster(
        stats::reformulate(cs[[2L]]),
        fit,
        "cluster",
        NULL
      )
    )
    b <- fr$coefs[fr$coefs$estimate_type == "B", ]
    expect_equal(b$std_error, as.numeric(fixest::se(fx)), tolerance = 1e-7)
    # Tested on t(G - 1), as fixest's t.
    expect_equal(unique(b$df), fixest::degrees_freedom(fx, "t"))
  }
  # Pinned (spec O3): Grunfeld within by firm.
  expect_equal(
    unname(.plm_se(.plm_vc_fit(), vcov = "CR1S")),
    c(0.01519449, 0.05275177),
    tolerance = 1e-6
  )
})

test_that("plm CR1 is fixest's ssc(K.adj = FALSE); CR1S on pooling and fd is lm's (O5)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  skip_if_not_installed("clubSandwich")
  G <- .plm_vc_data()
  fx <- fixest::feols(
    inv ~ value + capital | firm,
    G,
    cluster = ~firm,
    ssc = fixest::ssc(K.adj = FALSE)
  )
  expect_equal(
    unname(.plm_se(.plm_vc_fit(), vcov = "CR1")),
    as.numeric(fixest::se(fx)),
    tolerance = 1e-8
  )
  ols <- stats::lm(inv ~ value + capital, G)
  ref <- clubSandwich::vcovCR(ols, cluster = G$firm, type = "CR1S")
  expect_equal(
    unname(.plm_se(.plm_vc_fit("pooling"), vcov = "CR1S")),
    unname(sqrt(diag(as.matrix(ref)))),
    tolerance = 1e-8
  )
  G <- G[order(G$firm, G$year), ]
  dif <- function(v) ave(v, G$firm, FUN = function(z) c(NA, diff(z)))
  dd <- data.frame(
    inv = dif(G$inv),
    value = dif(G$value),
    capital = dif(G$capital),
    firm = G$firm
  )
  dd <- dd[!is.na(dd$inv), ]
  ref_fd <- clubSandwich::vcovCR(
    stats::lm(inv ~ value + capital, dd),
    cluster = dd$firm,
    type = "CR1S"
  )
  # Pinned (spec 3.2): 3.277201, 0.0135762, 0.155416.
  se_fd <- unname(.plm_se(.plm_vc_fit("fd"), vcov = "CR1S"))
  expect_equal(se_fd, unname(sqrt(diag(as.matrix(ref_fd)))), tolerance = 1e-8)
  expect_equal(se_fd, c(3.277201, 0.0135762, 0.155416), tolerance = 1e-5)
})

test_that("plm CR2 and CR3: clubSandwich's matrices and Satterthwaite df (O4)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("clubSandwich")
  for (m in c("within", "fd", "pooling")) {
    fit <- .plm_vc_fit(m)
    for (ty in c("CR2", "CR3", "CR1", "CR0")) {
      fr <- as_regression_frame(fit, vcov = ty)
      b <- fr$coefs[fr$coefs$estimate_type == "B", ]
      V <- clubSandwich::vcovCR(fit, type = ty, cluster = "individual")
      ct <- clubSandwich::coef_test(fit, vcov = V, test = "Satterthwaite")
      expect_equal(b$std_error, ct$SE, tolerance = 1e-8)
      expect_equal(b$df, ct$df_Satt, tolerance = 1e-6)
      expect_equal(b$p_value, ct$p_Satt, tolerance = 1e-6)
    }
  }
  # Pinned (spec O4): within CR2 of value, df 1.81.
  fr <- as_regression_frame(.plm_vc_fit(), vcov = "CR2")
  expect_equal(fr$coefs$std_error[1L], 0.02063111, tolerance = 1e-6)
  expect_equal(fr$coefs$df[1L], 1.81, tolerance = 1e-2)
  out <- paste(
    capture.output(print(table_regression(.plm_vc_fit(), vcov = "CR2"))),
    collapse = "\n"
  )
  expect_match(out, "cluster-robust Satterthwaite df", fixed = TRUE)
})

test_that("plm random and IV: cluster-robust SE tested on z", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  re <- .plm_vc_fit("random")
  fr <- as_regression_frame(re, vcov = "CR1S")
  b <- fr$coefs[fr$coefs$estimate_type == "B", ]
  # plm's `sss` counts the intercept (spec 3.2: 0.01375566 for value).
  ref <- plm::vcovHC(re, method = "arellano", type = "sss")
  expect_equal(b$std_error, unname(sqrt(diag(ref))), tolerance = 1e-8)
  expect_identical(unique(b$test_type), "z")
  expect_identical(
    fr$info$vcov_label,
    "cluster-robust (CR1S), clusters by firm"
  )
  G <- .plm_vc_data()
  G <- G[order(G$firm, G$year), ]
  G$lagv <- ave(G$value, G$firm, FUN = function(z) c(NA, z[-length(z)]))
  G <- G[!is.na(G$lagv), ]
  iv <- plm::plm(
    inv ~ value + capital | capital + lagv,
    data = G,
    model = "within"
  )
  fx <- fixest::feols(
    inv ~ capital | firm | value ~ lagv,
    G,
    cluster = ~firm,
    ssc = fixest::ssc(K.adj = FALSE, G.adj = FALSE)
  )
  fr <- as_regression_frame(iv, vcov = "CR0")
  b <- fr$coefs[fr$coefs$estimate_type == "B", ]
  expect_equal(
    b$std_error,
    as.numeric(fixest::se(fx)[c("fit_value", "capital")]),
    tolerance = 1e-7
  )
  expect_identical(unique(b$test_type), "z")
  tfr <- as_regression_frame(
    iv,
    vcov = "CR1",
    cluster = spicy:::.plm_resolve_cluster(~year, iv, "cluster", NULL)
  )
  ref_t <- plm::vcovHC(iv, method = "arellano", type = "HC0", cluster = "time")
  g <- 19
  expect_equal(
    tfr$coefs$std_error[1:2],
    unname(sqrt(diag(ref_t) * g / (g - 1))),
    tolerance = 1e-8
  )
})


# ---- 2. Clusters ---------------------------------------------------------------

test_that("plm: without cluster, the individuals, and the note says so (D4)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  out <- paste(
    capture.output(print(table_regression(.plm_vc_fit(), vcov = "CR1S"))),
    collapse = "\n"
  )
  expect_match(out, "clusters by firm", fixed = TRUE)
  expect_match(out, "Stata vce(cluster), t(G\u2212", fixed = TRUE)
})

test_that("plm: an outer cluster by name, formula or vector of the data (D5)", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  G <- .plm_vc_data()
  fit <- .plm_vc_fit(data = G)
  fx <- fixest::feols(inv ~ value + capital | firm, G, cluster = ~region)
  a <- table_regression(
    fit,
    vcov = "CR1S",
    cluster = ~region,
    output = "data.frame"
  )
  b <- table_regression(
    fit,
    vcov = "CR1S",
    cluster = "region",
    output = "data.frame"
  )
  v <- table_regression(
    fit,
    vcov = "CR1S",
    cluster = G$region,
    output = "data.frame"
  )
  se <- function(df) df[df$.row_role == "coef", grep("SE", names(df))]
  expect_equal(se(a), as.numeric(fixest::se(fx)), tolerance = 1e-7)
  expect_equal(se(b), se(a))
  expect_equal(se(v), se(a))
  # The data in another order: the vector is read on its rows.
  set.seed(3)
  Gs <- G[sample(nrow(G)), ]
  fs <- plm::plm(inv ~ value + capital, data = Gs, index = c("firm", "year"))
  vs <- table_regression(
    fs,
    vcov = "CR1S",
    cluster = Gs$region,
    output = "data.frame"
  )
  expect_equal(se(vs), se(a), tolerance = 1e-10)
  # A cluster that splits the rows as an index does is that index.
  spec <- spicy:::.plm_cluster_spec(fit, paste0("f", G$firm))
  expect_identical(spec$kind, "individual")
})

test_that("plm: a cluster vector of the fit's length is refused with the hint", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_vc_data()
  fd <- .plm_vc_fit("fd", data = G)
  expect_error(
    table_regression(fd, vcov = "CR1", cluster = rep(1:10, 19)),
    "one value per row of its data",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fd, vcov = "CR1", cluster = ~nowhere),
    "variable not found",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fd, vcov = "CR1", cluster = ~ firm + year),
    "two-way clustering",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fd, vcov = "CR1", cluster = ~1),
    "at least one variable",
    class = "spicy_invalid_input"
  )
  G$one <- 1
  expect_error(
    table_regression(.plm_vc_fit(data = G), vcov = "CR1", cluster = ~one),
    class = "spicy_invalid_input"
  )
  G$miss <- ifelse(G$firm == 3, NA, G$region)
  expect_error(
    table_regression(.plm_vc_fit(data = G), vcov = "CR1", cluster = ~miss),
    "missing value",
    class = "spicy_invalid_input"
  )
})

test_that("plm: data with missing rows, an outer cluster and clubSandwich's guard", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("fixest")
  skip_if_not_installed("clubSandwich")
  G <- .plm_vc_data()
  G$inv[c(3, 50, 120)] <- NA
  fit <- plm::plm(inv ~ value + capital, data = G)
  fx <- fixest::feols(inv ~ value + capital | firm, G, cluster = ~region)
  se1 <- .plm_se(
    fit,
    vcov = "CR1S",
    cluster = spicy:::.plm_resolve_cluster(~region, fit, "cluster", NULL)
  )
  expect_equal(unname(se1), as.numeric(fixest::se(fx)), tolerance = 1e-7)
  # On a pdata.frame with missing rows, clubSandwich aligns a vector
  # cluster wrongly (0.01185 against 0.01699, measured with 0.7.1): its
  # CR0 is compared with spicy's, and the computation refused.
  P <- plm::pdata.frame(G, index = c("firm", "year"))
  fp <- plm::plm(inv ~ value + capital, data = P)
  expect_error(
    table_regression(fp, vcov = "CR2", cluster = ~region),
    "could not align",
    class = "spicy_unsupported_vcov"
  )
  # The same request on the data frame goes through.
  expect_no_error(table_regression(fit, vcov = "CR2", cluster = ~region))
})


# ---- 3. df -----------------------------------------------------------------------

test_that("plm: `df` takes the individuals as G without cluster", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  fit <- .plm_vc_fit()
  tb <- table_regression(
    fit,
    vcov = "CR1",
    df = "clusters",
    show_columns = c("b", "df")
  )
  df <- as.data.frame(tb)
  expect_equal(unique(df[df$.row_role == "coef", grep("df", names(df))]), 9)
  out <- paste(
    capture.output(print(table_regression(
      fit,
      vcov = "CR1S",
      df = "clusters"
    ))),
    collapse = "\n"
  )
  expect_match(out, "clusters by firm", fixed = TRUE)
  expect_match(out, "(set by the df argument)", fixed = TRUE)
  fd <- .plm_vc_fit("fd")
  expect_identical(spicy:::.plm_cluster_count(fd, NULL), 10L)
  re <- table_regression(
    .plm_vc_fit("random"),
    vcov = "CR2",
    df = "residual",
    show_columns = c("b", "df")
  )
  dr <- as.data.frame(re)
  expect_equal(unique(dr[dr$.row_role == "coef", grep("df", names(dr))]), 197)
})


# ---- 4. Refusals ---------------------------------------------------------------

test_that("plm: HC, the resamplers and the out-of-scope variances are refused", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  fe <- .plm_vc_fit()
  expect_error(
    table_regression(fe, vcov = "HC1"),
    "CR1S",
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(fe, vcov = "jackknife"),
    "resamplers",
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(fe, vcov = "nid"),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(.plm_vc_fit("between"), vcov = "CR1"),
    "between model",
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(.plm_vc_fit("random", "twoways"), vcov = "CR1"),
    "random individual and time effects",
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(.plm_vc_fit("random"), vcov = "CR1", cluster = ~year),
    "hold each `firm` whole",
    class = "spicy_invalid_input"
  )
  # A random effect nested in the clusters is accepted.
  expect_no_error(table_regression(
    .plm_vc_fit("random"),
    vcov = "CR1",
    cluster = ~region
  ))
  # The direct route refuses as the public one.
  expect_error(
    spicy:::compute_model_vcov(fe, "HC1"),
    class = "spicy_unsupported_vcov"
  )
  expect_equal(spicy:::compute_model_vcov(fe, "classical"), stats::vcov(fe))
  expect_equal(
    spicy:::compute_model_vcov(fe, "CR1S"),
    as_regression_frame(fe, vcov = "CR1S")$info$vcov_matrix
  )
  expect_identical(spicy:::.expected_cluster_length(.plm_vc_fit("fd")), 200L)
})

test_that("plm IV: CR2, CR3 and an outer cluster are refused", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_vc_data()
  G <- G[order(G$firm, G$year), ]
  G$lagv <- ave(G$value, G$firm, FUN = function(z) c(NA, z[-length(z)]))
  iv <- plm::plm(inv ~ value + capital | capital + lagv, data = G)
  expect_error(
    table_regression(iv, vcov = "CR2"),
    "first stage",
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(iv, vcov = "CR1", cluster = ~region),
    "index of the panel",
    class = "spicy_invalid_input"
  )
})

test_that("plm: a vector cluster needs the data of the fit", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  # The data are gone from the environment of the fit's formula.
  fit <- local({
    G <- .plm_vc_data()
    f <- plm::plm(inv ~ value + capital, data = G)
    rm(G)
    f
  })
  expect_error(
    table_regression(fit, vcov = "CR1", cluster = rep(1:5, 40)),
    "cannot be found",
    class = "spicy_invalid_input"
  )
  # A variable of the formula is still read on the rows of the fit, for
  # the variances spicy computes; clubSandwich would need the data.
  expect_no_error(table_regression(fit, vcov = "CR1S", cluster = ~capital))
  expect_error(
    table_regression(fit, vcov = "CR1", cluster = ~capital),
    "could not align",
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(fit, vcov = "CR1", cluster = ~region),
    "cannot be found",
    class = "spicy_invalid_input"
  )
  expect_error(
    spicy:::.plm_cluster_spec(fit, list(1)),
    "formula, a column name or a vector",
    class = "spicy_invalid_input"
  )
})

test_that("plm: data without the index columns cannot align a vector", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  G <- .plm_vc_data()
  # An index given as a number of individuals: no index column.
  G2 <- G[order(G$firm, G$year), c("inv", "value", "capital", "region")]
  fit <- plm::plm(inv ~ value + capital, data = G2, index = 10)
  expect_error(
    table_regression(fit, vcov = "CR1", cluster = G2$region),
    "no columns",
    class = "spicy_invalid_input"
  )
})

test_that("plm: time effects take the periods as clusters and components", {
  skip_on_cran()
  skip_if_not_installed("plm", "2.6-6")
  skip_if_not_installed("clubSandwich")
  G <- .plm_vc_data()
  # A random time effect accepts clusters that hold each year whole.
  rt <- .plm_vc_fit("random", "time", G)
  tb <- table_regression(rt, vcov = "CR1", cluster = ~year)
  out <- paste(capture.output(print(tb)), collapse = "\n")
  expect_match(out, "year (Intercept)", fixed = TRUE)
  expect_match(out, "clusters by year", fixed = TRUE)
  # CR2 by period on a within model: clubSandwich reads the time index.
  fit <- .plm_vc_fit(data = G)
  fr <- as_regression_frame(
    fit,
    vcov = "CR2",
    cluster = spicy:::.plm_resolve_cluster(~year, fit, "cluster", NULL)
  )
  V <- clubSandwich::vcovCR(fit, type = "CR2", cluster = "time")
  expect_equal(
    fr$coefs$std_error[1:2],
    unname(sqrt(diag(as.matrix(V)))),
    tolerance = 1e-8
  )
})
