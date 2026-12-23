# ---------------------------------------------------------------------------
# table_categorical_svy(): the design twin of table_categorical().
#
# Same four groups of witnesses as the continuous twin: survey's own
# numbers pinned at 17 significant digits, the estimand boundary, an
# oracle that does not come from survey (the counts), and one refusal
# per branch.
# ---------------------------------------------------------------------------

.svycat_design <- function(which = "clus1") {
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  switch(
    which,
    clus1 = survey::svydesign(
      id = ~dnum,
      weights = ~pw,
      data = apiclus1,
      fpc = ~fpc
    ),
    strat = survey::svydesign(
      id = ~1,
      strata = ~stype,
      weights = ~pw,
      data = apistrat,
      fpc = ~fpc
    ),
    rep1 = survey::as.svrepdesign(survey::svydesign(
      id = ~dnum,
      weights = ~pw,
      data = apiclus1,
      fpc = ~fpc
    ))
  )
}

# The displayed table with its numbers: the header row of each variable,
# which carries its p, then its levels, a pair of columns per block.
.svycat_df <- function(...) {
  suppressWarnings(table_categorical_svy(..., output = "data.frame"))
}

# ---- oracles --------------------------------------------------------------

test_that("the percentages are svymean's, in percent", {
  skip_if_not_installed("survey", "4.5")
  out <- .svycat_df(.svycat_design("clus1"), select = stype)
  expect_identical(out$.row_role, c("factor_header", "level", "level", "level"))
  expect_identical(out$level, c(NA, "E", "H", "M"))
  expect_equal(
    out[["%"]][-1L],
    100 *
      c(0.78688524590163933, 0.07650273224043716, 0.13661202185792351),
    tolerance = 1e-12
  )
  # `n` is the OBSERVED count (decision 28), not `svytotal()`'s
  # 4873.9674682617188 / 473.85794830322266 / 846.17490768432617.
  expect_identical(out$n[-1L], c(144, 14, 25))
  expect_true(is.na(out[["%"]][[1L]]))
})

test_that("the design effects are svymean(deff = )'s, per level", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  out <- .svycat_df(.svycat_design("clus1"), select = stype, deff = TRUE)
  expect_equal(
    out$DEff[-1L],
    c(2.4011450687604481, 1.9080248395269468, 1.3977271807412359),
    tolerance = 1e-12
  )
  # `"replace"` is the other design effect, and the note declares it.
  tbl <- table_categorical_svy(
    .svycat_design("clus1"),
    select = stype,
    deff = "replace"
  )
  expect_match(attr(tbl, "note"), "WITH replacement", fixed = TRUE)
  expect_false(isTRUE(all.equal(
    tbl$DEff[[2L]],
    2.4011450687604481,
    tolerance = 1e-6
  )))
})

test_that("the percentage intervals are svyciprop's, and the point is not", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  out <- .svycat_df(d, select = stype, proportion_ci = TRUE)
  expect_equal(
    c(out[["95% CI LL"]][[2L]], out[["95% CI UL"]][[2L]]),
    100 * c(0.67120113442222151, 0.86976478763647846),
    tolerance = 1e-10
  )
  # The POINT stays `svymean()`'s. `svyciprop(method = "logit")`
  # estimates 0.78688524590150888 on the transformed scale -- the same
  # number to twelve decimals and not to thirteen -- and taking the
  # point from there would make the displayed percentage move with
  # `ci_method`, which is a property of the interval.
  expect_equal(out[["%"]][[2L]], 100 * 0.78688524590163933, tolerance = 1e-12)
  wilson <- .svycat_df(
    d,
    select = stype,
    proportion_ci = TRUE,
    ci_method = "wilson"
  )
  expect_identical(wilson[["%"]], out[["%"]])
  expect_false(isTRUE(all.equal(
    wilson[["95% CI LL"]][[2L]],
    out[["95% CI LL"]][[2L]],
    tolerance = 1e-8
  )))
  # `"mean"` is the Wald interval, i.e. `confint(svymean(), df = degf)`.
  mean_ci <- .svycat_df(
    d,
    select = stype,
    proportion_ci = TRUE,
    ci_method = "mean"
  )
  ref <- 100 *
    as.numeric(stats::confint(
      survey::svyciprop(
        ~ I(stype == "E"),
        d,
        method = "mean",
        df = survey::degf(d)
      )
    ))
  expect_equal(
    c(mean_ci[["95% CI LL"]][[2L]], mean_ci[["95% CI UL"]][[2L]]),
    ref,
    tolerance = 1e-10
  )
})

test_that("the p-value is svychisq's, on the statistic asked for", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  out <- .svycat_df(d, select = stype, by = sch.wide)
  expect_equal(out$p[[1L]], 0.021747462370796899, tolerance = 1e-12)
  expect_true(all(is.na(out$p[-1L])))

  wald <- .svycat_df(
    d,
    select = awards,
    by = sch.wide,
    chisq_statistic = "Wald"
  )
  expect_equal(wald$p[[1L]], 6.8927149345038578e-04, tolerance = 1e-12)
  chisq <- .svycat_df(
    d,
    select = awards,
    by = sch.wide,
    chisq_statistic = "Chisq"
  )
  expect_equal(chisq$p[[1L]], 8.9607421807117829e-44, tolerance = 1e-12)
  f <- .svycat_df(d, select = awards, by = sch.wide)
  expect_equal(f$p[[1L]], 1.4209570188054670e-09, tolerance = 1e-12)
  # The five statistics are genuinely different tests, not five
  # renderings of one. Pinned on `stype`, whose p-values are far from
  # zero -- on `awards` they are all so small that `all.equal()`
  # compares them absolutely and calls 1.4e-09 and 9.0e-44 equal.
  st <- vapply(
    c("F", "Chisq", "Wald", "adjWald", "saddlepoint"),
    function(k) {
      .svycat_df(d, select = stype, by = sch.wide, chisq_statistic = k)$p[[
        1L
      ]]
    },
    numeric(1)
  )
  expect_equal(
    unname(st),
    c(
      0.021747462370796899,
      0.0055532633031132187,
      0.12689630060235083,
      0.14705788690124844,
      0.026441127709637535
    ),
    tolerance = 1e-12
  )
  # "Wald" and "adjWald" differ in their denominator degrees of freedom
  # and therefore in their p-value; on a 2x2 table they coincide, which
  # is why the witness is on a 3x2 one.
  expect_false(isTRUE(all.equal(st[["Wald"]], st[["adjWald"]])))
})

test_that("a sparse table lets no warning escape, and keeps survey's p-value", {
  skip_on_cran()
  # survey's chisq.test() warns on expected counts below 5 and hides it
  # with options(warn = -1), which a calling handler still saw, unclassed
  # and translated. It is muffled, as table_categorical() muffles it.
  skip_if_not_installed("survey", "4.5")
  d <- suppressWarnings(survey::svydesign(ids = ~1, data = sochealth[1:40, ]))
  expect_no_warning(
    out <- table_categorical_svy(
      d,
      select = c(smoking, physical_activity),
      by = region,
      output = "long"
    )
  )
  # The long frame carries the p of a variable on each of its rows.
  expect_equal(
    out$p.value[[1L]],
    suppressWarnings(survey::svychisq(~ smoking + region, d))$p.value[[1L]],
    tolerance = 1e-12
  )
})

test_that("`by` gives one column block per domain plus the margin", {
  d <- .svycat_design("clus1")
  out <- .svycat_df(d, select = stype, by = sch.wide)
  expect_true(all(
    c("No n", "No %", "Yes n", "Yes %", "Total n", "Total %", "p") %in%
      names(out)
  ))
  # The percentages are COLUMN percentages: each block sums to 100
  # inside its own domain.
  for (b in c("No", "Yes", "Total")) {
    expect_equal(sum(out[[paste0(b, " %")]][-1L]), 100, tolerance = 1e-9)
  }
  expect_equal(
    out[["Yes %"]][-1L],
    100 * c(0.825000000000000067, 0.068750000000000006, 0.106250000000000011),
    tolerance = 1e-12
  )
  expect_identical(out[["Yes n"]][-1L], c(132, 11, 17))
  # The margin is the whole design: the same numbers as the one-way
  # table, to the bit.
  overall <- .svycat_df(d, select = stype)
  expect_equal(out[["Total %"]][-1L], overall[["%"]][-1L], tolerance = 1e-12)
  expect_identical(out[["Total n"]][-1L], overall$n[-1L])
  # `include_total = FALSE` drops it and nothing else.
  no_total <- .svycat_df(
    d,
    select = stype,
    by = sch.wide,
    include_total = FALSE
  )
  expect_false(any(grepl("^Total ", names(no_total))))
  expect_equal(no_total[["Yes %"]], out[["Yes %"]], tolerance = 1e-12)
})

test_that("a calibrated domain counts only the rows it kept", {
  skip_on_cran()
  # Same trap as the continuous twin: `[` on a calibrated design keeps
  # the excluded rows at weight zero, so a count that did not filter
  # on a positive weight would read the whole sample in every block.
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  cal <- survey::calibrate(
    survey::svydesign(
      id = ~dnum,
      weights = ~pw,
      data = apiclus1,
      fpc = ~fpc
    ),
    ~stype,
    pop = c(`(Intercept)` = 6194, stypeH = 755, stypeM = 1018)
  )
  out <- .svycat_df(cal, select = awards, by = stype)
  expect_identical(sum(out[["E n"]], na.rm = TRUE), 144)
  expect_identical(sum(out[["H n"]], na.rm = TRUE), 14)
  expect_identical(sum(out[["Total n"]], na.rm = TRUE), 183)
})

test_that("the N of the note counts the rows the n columns count", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  # survey's rule (`unwtd.count()`, `degf()`): a row of zero weight is out
  # of the sample. The N of the note said `nrow(design)`, which counted the
  # zero weights of the data and the rows `subset()` keeps at weight zero.
  data(api, package = "survey", envir = environment())
  a <- apiclus1
  a$pw0 <- a$pw
  a$pw0[c(1L, 2L, 50L)] <- 0
  clus <- survey::svydesign(id = ~dnum, weights = ~pw, data = a, fpc = ~fpc)
  zero <- survey::svydesign(id = ~dnum, weights = ~pw0, data = a, fpc = ~fpc)
  pop <- data.frame(stype = c("E", "H", "M"), Freq = c(4421, 755, 1018))
  totals <- c(`(Intercept)` = 6194, stypeH = 755, stypeM = 1018)
  designs <- list(
    zero = zero,
    replicate = survey::as.svrepdesign(zero),
    post_stratified = subset(
      survey::postStratify(clus, ~stype, pop),
      stype != "H"
    ),
    calibrated = subset(survey::calibrate(clus, ~stype, totals), stype != "H")
  )
  for (nm in names(designs)) {
    des <- designs[[nm]]
    n <- as.integer(survey::unwtd.count(~api00, des)[[1L]])
    expect_lt(n, nrow(des))
    tbl <- table_categorical_svy(des, sch.wide, by = awards)
    df <- as.data.frame(tbl)
    expect_identical(as.integer(sum(df[["Total n"]], na.rm = TRUE)), n)
    expect_true(
      startsWith(attr(tbl, "note"), sprintf(nb("Note. N = %d (weighted "), n)),
      info = nm
    )
    # The percentages stay survey's.
    expect_equal(
      df[["Total %"]][df$level %in% "Yes"],
      100 * unname(stats::coef(survey::svymean(~sch.wide, des))[[2L]]),
      tolerance = 1e-12,
      info = nm
    )
  }
})

test_that("a negative calibration weight is counted, not dropped", {
  skip_on_cran()
  # The categorical half of the same predicate: under `> 0` the counts
  # read 119 / 14 / 22 and no longer summed to the sample.
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  cal <- survey::calibrate(
    survey::svydesign(
      id = ~dnum,
      weights = ~pw,
      data = apiclus1,
      fpc = ~fpc
    ),
    ~api99,
    c(`(Intercept)` = 6194, api99 = 6194 * 500),
    calfun = "linear"
  )
  expect_identical(sum(.design_weights(cal) < 0), 28L)
  out <- .svycat_df(cal, select = stype)
  expect_identical(out$n[-1L], c(144, 14, 25))
  expect_identical(sum(out$n, na.rm = TRUE), 183)
})

test_that("a replicate design gives the same percentages, its own intervals", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  lin <- .svycat_df(
    .svycat_design("clus1"),
    select = stype,
    proportion_ci = TRUE
  )
  rep <- .svycat_df(
    .svycat_design("rep1"),
    select = stype,
    proportion_ci = TRUE
  )
  # The point estimate depends on the weights alone, so it is identical.
  expect_equal(rep[["%"]], lin[["%"]], tolerance = 1e-12)
  expect_identical(rep$n, lin$n)
  # The interval comes from the variance and therefore differs: never
  # pinned equal across regimes.
  expect_false(isTRUE(all.equal(
    rep[["95% CI LL"]][[2L]],
    lin[["95% CI LL"]][[2L]],
    tolerance = 1e-6
  )))
  expect_match(
    attr(table_categorical_svy(.svycat_design("rep1"), select = stype), "note"),
    "Std. errors: design-based (replicate weights, JK1).",
    fixed = TRUE
  )
})

# ---- levels and missing values --------------------------------------------

test_that("missing values are a level of their own by default", {
  skip_on_cran()
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  dat <- apiclus1
  dat$stype[1:5] <- NA
  des <- survey::svydesign(id = ~dnum, weights = ~pw, data = dat, fpc = ~fpc)
  out <- .svycat_df(des, select = stype)
  expect_identical(out$level, c(NA, "E", "H", "M", "(Missing)"))
  expect_identical(out$n[[5L]], 5)
  # Their row shows its count and stands outside the base by default.
  expect_true(is.na(out[["%"]][[5L]]))
  expect_equal(sum(out[["%"]][2:4]), 100, tolerance = 1e-9)
  tot <- .svycat_df(des, select = stype, percent_base = "total")
  expect_equal(sum(tot[["%"]][-1L]), 100, tolerance = 1e-9)
  expect_identical(
    as_structured(table_categorical_svy(des, select = stype))$body$.row_role,
    c("factor_header", "level", "level", "level", "missing")
  )
  # `drop_na = TRUE` removes them and the note says how many.
  dropped <- table_categorical_svy(des, select = stype, drop_na = TRUE)
  expect_identical(nrow(dropped), 4L)
  expect_match(
    attr(dropped, "note"),
    "Missing values removed: 5 for stype.",
    fixed = TRUE
  )
  expect_equal(sum(dropped[["%"]][-1L]), 100, tolerance = 1e-9)
  # The note names the variable as its rows do (`labels`): the name by
  # default, the `label` attribute under `labels = TRUE`.
  relabelled <- table_categorical_svy(
    des,
    select = stype,
    labels = c(stype = "School type"),
    drop_na = TRUE
  )
  expect_match(
    attr(relabelled, "note"),
    "Missing values removed: 5 for School type.",
    fixed = TRUE
  )
  attr(dat$stype, "label") <- "Type of school"
  des_lab <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = dat,
    fpc = ~fpc
  )
  expect_match(
    attr(
      table_categorical_svy(des_lab, select = stype, drop_na = TRUE),
      "note"
    ),
    "Missing values removed: 5 for stype.",
    fixed = TRUE
  )
  expect_match(
    attr(
      table_categorical_svy(
        des_lab,
        select = stype,
        labels = TRUE,
        drop_na = TRUE
      ),
      "note"
    ),
    "Missing values removed: 5 for Type of school.",
    fixed = TRUE
  )
})

.svycat_holed <- function() {
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  dat <- apiclus1
  dat$stype[1:20] <- NA
  survey::svydesign(id = ~dnum, weights = ~pw, data = dat, fpc = ~fpc)
}

test_that("every ci_method returns an interval on a variable with NA", {
  skip_on_cran()
  # `svyciprop()` has no `na.rm`. Handed the whole design it routes,
  # depending on the method, either through `svyglm()` (which drops the
  # NA rows itself) or through `svymean()` without `na.rm` (which
  # returns NA) -- so five of the seven printed a column of dashes,
  # under a footer naming the intervals it had not produced. Only
  # "logit" and "likelihood" survived, and "logit" is the default,
  # which is why nothing red showed.
  d <- .svycat_holed()
  for (m in c(
    "logit",
    "likelihood",
    "asin",
    "beta",
    "mean",
    "xlogit",
    "wilson"
  )) {
    out <- .svycat_df(
      d,
      select = stype,
      proportion_ci = TRUE,
      ci_method = m,
      drop_na = TRUE
    )
    expect_false(
      any(is.na(out[["95% CI LL"]][-1L])),
      info = paste0("no lower bound for ci_method = ", m)
    )
    expect_false(
      any(is.na(out[["95% CI UL"]][-1L])),
      info = paste0("no upper bound for ci_method = ", m)
    )
  }
  # "wilson" is the method that justifies the `survey (>= 4.5)` floor,
  # and it was one of the five. Pinned against survey on the domain.
  wil <- .svycat_df(
    d,
    select = stype,
    proportion_ci = TRUE,
    ci_method = "wilson",
    drop_na = TRUE
  )
  expect_equal(
    c(wil[["95% CI LL"]][[2L]], wil[["95% CI UL"]][[2L]]),
    c(68.155858166588729, 88.675138910321778),
    tolerance = 1e-10
  )
})

test_that("the percentage-CI note names the interval, not the `ci_method` value", {
  skip_on_cran()
  methods <- c(
    "logit",
    "likelihood",
    "asin",
    "beta",
    "mean",
    "xlogit",
    "wilson"
  )
  labels <- vapply(methods, .svy_ci_prop_label, character(1))
  expect_false(anyDuplicated(labels) > 0L)
  expect_identical(labels[["beta"]], "Korn-Graubard")
  expect_identical(labels[["wilson"]], "Wilson score")
  note <- attr(
    table_categorical_svy(
      .svycat_design(),
      select = stype,
      proportion_ci = TRUE
    ),
    "note"
  )
  expect_match(
    note,
    "Percentage CIs: Wald on the logit scale (logistic regression).",
    fixed = TRUE
  )
  expect_no_match(note, "svyciprop", fixed = TRUE)
})

# "b" is absent from domain y, 150 rows: 0% there, and "a" 100%.
.svycat_absent <- function() {
  skip_if_not_installed("survey", "4.5")
  d <- data.frame(psu = rep(1:30, each = 10))
  d$w <- rep(c(0.5, 1, 2, 4), length.out = 300)
  d$h <- factor(ifelse(d$psu <= 15, "x", "y"))
  d$g <- factor(ifelse(d$h == "x" & seq_len(300) %% 3 == 0, "b", "a"))
  survey::svydesign(ids = ~psu, weights = ~w, data = d)
}

# The exact binomial interval of n and of 0 events out of n, in percent:
# the two lower bounds, then the two upper bounds.
.svycat_exact <- function(n, level = 0.95) {
  a <- 1 - level
  100 * c(stats::qbeta(a / 2, n, 1), 0, 1, stats::qbeta(1 - a / 2, 1, n))
}

test_that("a percentage of 0 or 100 gets the exact binomial interval", {
  skip_on_cran()
  # survey has none there: "logit" printed [0.0, 0.0] and [100.0, 100.0]
  # with an unclassed glm.fit warning, "mean" [0, 0], the others NaN.
  # Whatever `ci_method`, the interval is Clopper-Pearson's on the
  # unweighted count of the column (150), and survey is not asked.
  d <- .svycat_absent()
  dom_x <- subset(d, h == "x")
  tables <- list()
  for (m in c(
    "logit",
    "likelihood",
    "asin",
    "beta",
    "mean",
    "xlogit",
    "wilson"
  )) {
    expect_no_warning(
      tbl <- table_categorical_svy(
        d,
        select = g,
        by = h,
        proportion_ci = TRUE,
        ci_method = m
      )
    )
    tables[[m]] <- tbl
    lv <- tbl$.row_role == "level"
    expect_equal(tbl[["y %"]][lv], c(100, 0))
    expect_equal(
      c(tbl[["y % CI lower"]][lv], tbl[["y % CI upper"]][lv]),
      .svycat_exact(150),
      tolerance = 1e-10,
      info = m
    )
    # Said right after the sentence naming the method.
    expect_match(
      attr(tbl, "note"),
      paste(
        spicy_fmt("note_ci_prop_method", .svy_ci_prop_label(m)),
        spicy_str("note_ci_prop_bound")
      ),
      fixed = TRUE
    )
    # A cell strictly between 0 and 100 keeps survey's interval.
    ref <- 100 *
      as.numeric(stats::confint(survey::svyciprop(
        ~ I(g == "b"),
        dom_x,
        method = m,
        df = survey::degf(dom_x)
      )))
    expect_equal(
      c(tbl[["x % CI lower"]][lv][[2L]], tbl[["x % CI upper"]][lv][[2L]]),
      ref,
      tolerance = 1e-10,
      info = m
    )
  }
  long <- table_categorical_svy(
    d,
    select = g,
    by = h,
    proportion_ci = TRUE,
    output = "long"
  )
  y <- long$group == "y"
  expect_equal(
    c(long$ci_lower[y], long$ci_upper[y]),
    .svycat_exact(150),
    tolerance = 1e-10
  )
  # The coverage is `ci_level`'s.
  t90 <- table_categorical_svy(
    d,
    select = g,
    by = h,
    proportion_ci = TRUE,
    ci_level = 0.90
  )
  lv <- t90$.row_role == "level"
  expect_equal(
    c(t90[["y % CI lower"]][lv], t90[["y % CI upper"]][lv]),
    .svycat_exact(150, 0.90),
    tolerance = 1e-10
  )
  # Only when such a cell is shown: the one-way table has none.
  one_way <- table_categorical_svy(d, select = g, proportion_ci = TRUE)
  expect_false(grepl(
    spicy_str("note_ci_prop_bound"),
    attr(one_way, "note"),
    fixed = TRUE
  ))
  withr::local_options(spicy.language = "fr")
  fr <- attr(
    table_categorical_svy(d, select = g, by = h, proportion_ci = TRUE),
    "note"
  )
  expect_match(
    fr,
    paste(
      spicy_fmt("note_ci_prop_method", .svy_ci_prop_label("logit")),
      spicy_str("note_ci_prop_bound")
    ),
    fixed = TRUE
  )
  expect_match(fr, "Pourcentages de 0 ou 100", fixed = TRUE)
  expect_match(fr, "binomial exact sur l'effectif non pond", fixed = TRUE)
  skip_if_not_installed("broom")
  for (m in names(tables)) {
    td <- broom::tidy(tables[[m]])
    y <- td$group == "y"
    expect_equal(
      c(td$conf.low[y], td$conf.high[y]),
      .svycat_exact(150) / 100,
      tolerance = 1e-10,
      info = m
    )
  }
})

test_that("the exact interval at 0 and 100 has the published values", {
  skip_on_cran()
  # The research case: group y holds 100 rows, every one "a". Korn and
  # Graubard (1998, p. 194): [0, 0.03621669] at 0, and its complement at
  # 1 (NCHS, Parker et al. 2017, pp. 2-3).
  skip_if_not_installed("survey", "4.5")
  d <- data.frame(
    w = withr::with_seed(2, stats::runif(200, 0.5, 2)),
    psu = rep(1:20, each = 10),
    g = factor(rep(c("b", "a"), c(6, 194)), levels = c("a", "b", "c")),
    h = factor(rep(c("x", "y"), each = 100))
  )
  des <- survey::svydesign(ids = ~psu, weights = ~w, data = d)
  out <- table_categorical_svy(des, select = g, by = h, proportion_ci = TRUE)
  lv <- out$.row_role == "level"
  expect_identical(out$level[lv], c("a", "b"))
  expect_equal(out[["y % CI lower"]][lv], c(96.37833, 0), tolerance = 1e-6)
  expect_equal(out[["y % CI upper"]][lv], c(100, 3.621669), tolerance = 1e-6)
})

test_that("the p tests the rows the percentages describe", {
  skip_on_cran()
  # `svychisq()` has no `na.rm` either. On the full design the
  # statistic is right and the reference distribution is not: the
  # denominator degrees of freedom follow `degf()`, which falls from 14
  # to 11 on the domain, so the p-value moved from 0.06186 to 0.05710
  # without a word.
  d <- .svycat_holed()
  dom <- survey::svychisq(
    ~ stype + sch.wide,
    subset(d, !is.na(stype))
  )$p.value
  uncut <- survey::svychisq(~ stype + sch.wide, d)$p.value
  expect_equal(as.numeric(dom), 0.061856261403043983, tolerance = 1e-12)
  expect_equal(as.numeric(uncut), 0.057098653216302274, tolerance = 1e-12)

  kept <- .svycat_df(d, select = stype, by = sch.wide)
  expect_equal(kept$p[[1L]], as.numeric(dom), tolerance = 1e-12)
  expect_false(isTRUE(all.equal(kept$p[[1L]], as.numeric(uncut))))

  # And the SAME table is tested whether the `(Missing)` row is shown
  # or not: it is a descriptive row, not a category of the null
  # hypothesis -- the convention `table_categorical()` has always
  # applied. Before this, showing the row tested a 4x2 table (p =
  # 0.0949) and hiding it tested an uncut 3x2 (p = 0.0571): two
  # different hypotheses from one argument that only governs display.
  dropped <- .svycat_df(d, select = stype, by = sch.wide, drop_na = TRUE)
  expect_equal(kept$p[[1L]], dropped$p[[1L]], tolerance = 1e-12)
  expect_identical(kept$level[[5L]], "(Missing)")
  expect_false("(Missing)" %in% dropped$level)
})

test_that("a calibrated design tests the same table, and not NaN", {
  skip_on_cran()
  # The same rule, on the design where `droplevels()` alone could not
  # apply it. `[` on a CALIBRATED design keeps the excluded rows at
  # weight zero instead of dropping them, so with `drop_na = FALSE` the
  # `(Missing)` level was still IN the data of the complete-case
  # domain, survived `droplevels()`, and reached `svychisq()` as an
  # all-zero row of the weighted table -- whose Rao-Scott correction is
  # 0/0. The p-value shipped as NaN.
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  dat <- apiclus1
  dat$stype[1:20] <- NA
  cal <- survey::calibrate(
    survey::svydesign(id = ~dnum, weights = ~pw, data = dat, fpc = ~fpc),
    ~sch.wide,
    pop = c(`(Intercept)` = 6194, sch.wideYes = 5000)
  )
  # The fixture is the trap itself: no weight goes negative (so the
  # test is not refused for another reason), and the domain cut keeps
  # every row.
  expect_identical(.design_negative_weights(cal), 0L)
  mask <- !is.na(dat$stype) & !is.na(dat$sch.wide)
  expect_identical(nrow(.design_subset(cal, mask)$variables), nrow(dat))

  # The oracle is survey's own, on the observed-values domain.
  dom <- .design_subset(cal, mask)
  dom$variables$stype <- droplevels(as.factor(dom$variables$stype))
  dom$variables$sch.wide <- droplevels(as.factor(dom$variables$sch.wide))
  oracle <- as.numeric(
    survey::svychisq(~ stype + sch.wide, dom, statistic = "F")$p.value
  )
  expect_equal(oracle, 0.064102060782059461, tolerance = 1e-12)

  kept <- .svycat_df(cal, select = stype, by = sch.wide, drop_na = FALSE)
  expect_false(is.nan(kept$p[[1L]]))
  expect_equal(kept$p[[1L]], oracle, tolerance = 1e-12)

  # The control: the row is DISPLAYED, and the 20 rows behind it were
  # not part of what was tested -- the p is the one `drop_na = TRUE`
  # gives, which never saw them.
  expect_identical(kept$level[[5L]], "(Missing)")
  expect_identical(kept[["Total n"]][[5L]], 20)
  dropped <- .svycat_df(cal, select = stype, by = sch.wide, drop_na = TRUE)
  expect_false("(Missing)" %in% dropped$level)
  expect_equal(kept$p[[1L]], dropped$p[[1L]], tolerance = 1e-12)
})

test_that("a declared level nobody chose does not enter the test", {
  skip_on_cran()
  # Same rule, the other way in: `droplevels()` inside the test keeps a
  # ghost level out of the table being tested, so a level added to the
  # factor and never observed cannot move the p.
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  dat <- apiclus1
  plain <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = dat,
    fpc = ~fpc
  )
  dat$stype <- factor(as.character(dat$stype), levels = c("E", "H", "M", "Z"))
  ghost <- survey::svydesign(id = ~dnum, weights = ~pw, data = dat, fpc = ~fpc)
  expect_equal(
    .svycat_df(ghost, select = stype, by = sch.wide)$p[[1L]],
    .svycat_df(plain, select = stype, by = sch.wide)$p[[1L]],
    tolerance = 1e-12
  )
})

test_that("`levels_keep` selects levels, as a vector or per variable", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  out <- .svycat_df(d, select = stype, levels_keep = c("E", "M"))
  expect_identical(out$level, c(NA, "E", "M"))
  # The percentages are NOT renormalized: they are estimates of the
  # whole variable's distribution, and dropping a display row does not
  # change what the remaining ones estimate.
  full <- .svycat_df(d, select = stype)
  expect_equal(out[["%"]][[2L]], full[["%"]][[2L]], tolerance = 1e-12)
  per_var <- .svycat_df(
    d,
    select = c(stype, awards),
    levels_keep = list(stype = "E")
  )
  expect_identical(per_var$level, c(NA, "E", NA, "No", "Yes"))
  expect_error(
    table_categorical_svy(d, select = stype, levels_keep = "Z"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, levels_keep = list(nope = "E")),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, levels_keep = list("E")),
    class = "spicy_invalid_input"
  )
})

test_that("declared missing codes leave the table and the note", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("haven")
  d <- data.frame(w = rep(1, 6))
  d$g <- haven::labelled_spss(
    c(1, 1, 2, 9, 2, 1),
    labels = c(a = 1, b = 2, refused = 9),
    na_values = 9
  )
  des <- survey::svydesign(id = ~1, weights = ~w, data = d)
  tbl <- table_categorical_svy(des, select = g, drop_na = TRUE)
  expect_match(
    attr(tbl, "note"),
    "Declared missing values removed: 1 for g.",
    fixed = TRUE
  )
  # Counted once, as declared: the system missing values are the others,
  # as in `table_categorical()`.
  expect_false(grepl("Missing values removed", attr(tbl, "note"), fixed = TRUE))
  expect_identical(sum(tbl$n, na.rm = TRUE), 5L)
  # Shown in the `(Missing)` row, a declared code is not removed.
  shown <- table_categorical_svy(des, select = g)
  expect_false(grepl("removed", attr(shown, "note"), fixed = TRUE))
  expect_identical(shown$n[shown$level %in% "(Missing)"], 1L)
  # `user_na = FALSE` keeps the code as an ordinary category.
  kept <- table_categorical_svy(des, select = g, user_na = FALSE)
  expect_identical(sum(kept$n, na.rm = TRUE), 6L)
})

test_that("the note opens with \"Note.\" once, on the attribute and in print", {
  # The function checks for survey before it forces `design`, so the
  # fixture's own skip would come too late here.
  skip_if_not_installed("survey")
  tbl <- table_categorical_svy(.svycat_design(), select = stype, by = awards)
  note <- attr(tbl, "note")
  expect_true(startsWith(note, nb("Note. N = 183")))
  expect_identical(lengths(gregexpr("Note.", note, fixed = TRUE)), 1L)
  printed <- utils::capture.output(print(tbl))
  expect_identical(sum(grepl("Note.", printed, fixed = TRUE)), 1L)
  expect_identical(sum(startsWith(printed, "Note. ")), 1L)
  expect_identical(
    attr(
      table_categorical_svy(
        .svycat_design(),
        select = stype,
        by = awards,
        output = "data.frame"
      ),
      "note"
    ),
    note
  )
  withr::local_options(spicy.language = "fr")
  expect_true(startsWith(
    attr(table_categorical_svy(.svycat_design(), select = stype), "note"),
    nb("Note. N = 183")
  ))
})

test_that("under by, the note says the percentages are column percentages", {
  skip_on_cran()
  # After the sample size, as `table_categorical()` says it (decision of
  # 2026-10-28); a table without `by` has one direction and says nothing.
  skip_if_not_installed("survey")
  note <- function(...) {
    attr(table_categorical_svy(.svycat_design(), select = stype, ...), "note")
  }
  expect_match(
    note(by = awards),
    "). Percentages are column percentages. Design: ",
    fixed = TRUE
  )
  expect_no_match(note(), "column percentages", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(note(by = awards), "). Pourcentages en colonne. ", fixed = TRUE)
  expect_no_match(note(), "Pourcentages en colonne", fixed = TRUE)
})

test_that("`drop_na` also governs the missing-`by` domain", {
  skip_on_cran()
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  dat <- apiclus1
  dat$sch.wide[1:4] <- NA
  des <- survey::svydesign(id = ~dnum, weights = ~pw, data = dat, fpc = ~fpc)
  kept <- .svycat_df(des, select = stype, by = sch.wide)
  expect_true("(Missing) n" %in% names(kept))
  dropped <- .svycat_df(des, select = stype, by = sch.wide, drop_na = TRUE)
  expect_false("(Missing) n" %in% names(dropped))
  expect_match(
    attr(
      table_categorical_svy(des, select = stype, by = sch.wide, drop_na = TRUE),
      "note"
    ),
    "Missing values removed: 4 for sch.wide.",
    fixed = TRUE
  )
  # A labelled `by` is named by its label under `labels = TRUE`, as in
  # the title.
  attr(dat$sch.wide, "label") <- "School-wide target met"
  des_lab <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = dat,
    fpc = ~fpc
  )
  tbl_lab <- table_categorical_svy(
    des_lab,
    select = stype,
    by = sch.wide,
    labels = TRUE,
    drop_na = TRUE
  )
  expect_match(
    attr(tbl_lab, "note"),
    "Missing values removed: 4 for School-wide target met.",
    fixed = TRUE
  )
  # Dropping those rows does not cost the title its label.
  expect_identical(attr(tbl_lab, "group_label"), "School-wide target met")
  # Nor a factor row variable its label.
  attr(dat$stype, "label") <- "Type of school"
  des_rows <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = dat,
    fpc = ~fpc
  )
  printed <- capture.output(print(table_categorical_svy(
    des_rows,
    select = stype,
    by = sch.wide,
    labels = TRUE,
    drop_na = TRUE
  )))
  expect_true(any(grepl("Type of school", printed, fixed = TRUE)))
})

test_that("labels names the rows, the by title and the notes", {
  skip_on_cran()
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  dat <- apiclus1
  dat$stype[1:5] <- NA
  dat$sch.wide[6:9] <- NA
  attr(dat$stype, "label") <- "Type of school"
  attr(dat$sch.wide, "label") <- "School-wide target met"
  attr(dat$awards, "label") <- ""
  attr(dat$yr.rnd, "label") <- NA_character_
  des <- survey::svydesign(id = ~dnum, weights = ~pw, data = dat, fpc = ~fpc)
  build <- function(...) {
    table_categorical_svy(
      des,
      select = c(stype, awards, yr.rnd, comp.imp),
      by = sch.wide,
      drop_na = TRUE,
      ...
    )
  }
  check <- function(tbl, by, row) {
    expect_identical(attr(tbl, "group_label"), by)
    expect_identical(
      unique(tbl$label[!is.na(tbl$label)]),
      c(row, "awards", "yr.rnd", "comp.imp")
    )
    note <- attr(tbl, "note")
    expect_match(
      note,
      sprintf("Missing values removed: 5 for %s,", row),
      fixed = TRUE
    )
    # `by` closes the same list.
    expect_match(note, sprintf(", 4 for %s.", by), fixed = TRUE)
  }
  check(build(), "sch.wide", "stype")
  # An empty attribute, an NA one and none at all fall back to the name.
  check(build(labels = TRUE), "School-wide target met", "Type of school")
  # A name that is no variable of the table warns and is left out.
  expect_warning(
    relabeled <- build(
      labels = c(stype = "School type", sch.wide = "Target", x = "X")
    ),
    class = "spicy_unknown_name"
  )
  check(relabeled, "Target", "School type")
  withr::local_options(spicy.var_labels = TRUE)
  check(
    build(labels = c(stype = "School type")),
    "School-wide target met",
    "School type"
  )
  check(build(labels = FALSE), "sch.wide", "stype")
  for (b in list(NULL, NA, c("a", "b"), list(stype = "S"))) {
    expect_error(build(labels = b), class = "spicy_invalid_input")
  }
  withr::local_options(spicy.var_labels = "no")
  expect_error(build(), class = "spicy_invalid_input")
})

test_that("var_labels() renames on the attribute base, whatever the option", {
  skip_on_cran()
  skip_if_not_installed("survey")
  des <- survey::svydesign(ids = ~1, weights = ~weight, data = sochealth)
  build <- function() {
    table_categorical_svy(
      des,
      select = c(smoking, physical_activity),
      by = sex,
      labels = var_labels(smoking = "Fumeur")
    )
  }
  check <- function(tbl) {
    expect_identical(attr(tbl, "group_label"), "Sex")
    expect_identical(
      unique(tbl$label),
      c("Fumeur", "Regular physical activity")
    )
  }
  check(build())
  withr::local_options(spicy.var_labels = FALSE)
  check(build())
})

# ---- refusals -------------------------------------------------------------

test_that("the two unusable svychisq statistics are refused by name", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  err <- expect_error(
    table_categorical_svy(
      d,
      select = stype,
      by = sch.wide,
      chisq_statistic = "lincom"
    ),
    class = "spicy_unsupported"
  )
  expect_match(conditionMessage(err), "pchisqsum", fixed = TRUE)
  err2 <- expect_error(
    table_categorical_svy(
      d,
      select = stype,
      by = sch.wide,
      chisq_statistic = "wls-score"
    ),
    class = "spicy_unsupported"
  )
  expect_match(conditionMessage(err2), "reporting convention", fixed = TRUE)
  # An unknown name is still the ordinary enum error.
  expect_error(
    table_categorical_svy(d, select = stype, chisq_statistic = "nope"),
    class = "spicy_invalid_input"
  )
})

test_that("saddlepoint is refused on a replicate design and kept on a linearized one", {
  skip_on_cran()
  # Same option, same survey function, two code paths: the linearized
  # branch passes `ddf = d0 * nu` to pchisqsum(), the replicate branch
  # passes no ddf at all, so its p-value comes out too small. Refused
  # rather than served with a note.
  rep_d <- .svycat_design("rep1")
  err <- expect_error(
    table_categorical_svy(
      rep_d,
      select = stype,
      by = sch.wide,
      chisq_statistic = "saddlepoint"
    ),
    class = "spicy_unsupported"
  )
  msg <- conditionMessage(err)
  expect_match(msg, "replicate-weights design", fixed = TRUE)
  expect_match(msg, "ddf", fixed = TRUE)
  expect_match(msg, "too small", fixed = TRUE)
  # The correct statistics are named, and they still work here.
  expect_match(msg, "adjWald", fixed = TRUE)
  expect_s3_class(
    suppressWarnings(table_categorical_svy(
      rep_d,
      select = stype,
      by = sch.wide,
      chisq_statistic = "Wald"
    )),
    "data.frame"
  )
  # On a linearized design the same option is correct, and accepted.
  lin <- .svycat_design("clus1")
  expect_s3_class(
    suppressWarnings(table_categorical_svy(
      lin,
      select = stype,
      by = sch.wide,
      chisq_statistic = "saddlepoint"
    )),
    "data.frame"
  )
  # The defect itself, in survey's source: one branch passes ddf, the
  # other does not.
  lin_src <- paste(deparse(survey:::svychisq.survey.design), collapse = " ")
  rep_src <- paste(deparse(survey:::svychisq.svyrep.design), collapse = " ")
  expect_match(lin_src, 'method = "saddlepoint", ddf', fixed = TRUE)
  expect_false(grepl('method = "saddlepoint", ddf', rep_src, fixed = TRUE))
})

test_that("the design-only refusals fire, one per branch", {
  d <- .svycat_design("clus1")
  expect_error(
    table_categorical_svy(mtcars, select = cyl),
    class = "spicy_wrong_regime"
  )
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  tw <- survey::twophase(
    id = list(~1, ~1),
    subset = ~ I(comp.imp == "Yes"),
    data = apiclus1
  )
  expect_error(
    table_categorical_svy(tw, select = stype),
    class = "spicy_unsupported"
  )
  # The cross-product one-argument-at-a-time tests cannot see: a
  # data.frame WITH a refused statistic is still, first, not a design.
  # The order used to be the other way round, and the caller was told
  # to fix a statistic on an object that is not a design at all.
  expect_error(
    table_categorical_svy(mtcars, select = cyl, chisq_statistic = "lincom"),
    class = "spicy_wrong_regime"
  )
  err <- expect_error(
    table_categorical_svy(tw, select = stype, chisq_statistic = "lincom"),
    class = "spicy_unsupported"
  )
  expect_match(conditionMessage(err), "twophase2", fixed = TRUE)
  expect_error(
    table_categorical_svy(d, select = stype, deff = "nope"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, df = 0),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, percent_digits = -1),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, ci_level = 0),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, p_digits = 0),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, decimal_mark = "ab"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, labels = "x"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, drop_na = NA),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, p_value = "yes"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, ci_method = "nope"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = character(0)),
    class = "spicy_invalid_input"
  )
  expect_warning(
    table_categorical_svy(d, select = stype, p_value = TRUE),
    class = "spicy_ignored_arg"
  )
})

test_that("the missing-Suggests guard covers this entry point too", {
  skip_on_cran()
  with_mocked_bindings(
    expect_error(
      table_categorical_svy(mtcars, select = cyl),
      class = "spicy_missing_pkg"
    ),
    spicy_pkg_available = function(pkg) FALSE,
    .package = "spicy"
  )
})

test_that("`df` overrides the design df, and the footer changes with it", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  out <- .svycat_df(d, select = stype, proportion_ci = TRUE, df = 100)
  ref <- 100 *
    as.numeric(stats::confint(
      survey::svyciprop(~ I(stype == "E"), d, method = "logit", df = 100)
    ))
  expect_equal(
    c(out[["95% CI LL"]][[2L]], out[["95% CI UL"]][[2L]]),
    ref,
    tolerance = 1e-10
  )
  note <- attr(
    table_categorical_svy(d, select = stype, proportion_ci = TRUE, df = 100),
    "note"
  )
  # The WHOLE sentence, not the tail after the hole: this key carries a
  # `%d`, and reading it with `spicy_str()` shipped the hole itself.
  expect_match(
    note,
    "Confidence intervals use 100 degrees of freedom (supplied by the df argument)",
    fixed = TRUE
  )
  expect_false(grepl("%d", note, fixed = TRUE))
  # And the design line still states the DESIGN's own df -- 14 on this
  # fixture. `df` moves the reference distribution of the intervals and
  # nothing else, which is what the twin does and what `?df` promises.
  expect_match(note, "14 degrees of freedom.", fixed = TRUE)
  expect_false(grepl("100 degrees of freedom.", note, fixed = TRUE))
})

.svycat_neg_design <- function() {
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  survey::calibrate(
    survey::svydesign(
      id = ~dnum,
      weights = ~pw,
      data = apiclus1,
      fpc = ~fpc
    ),
    ~api99,
    c(`(Intercept)` = 6194, api99 = 6194 * 500),
    calfun = "linear"
  )
}

test_that("negative weights are disclosed once, with the exact count", {
  skip_on_cran()
  # Decision 36 / ARB-3: the note is conditional on the FACT. With no
  # `by` no comparison was asked for, so the fact is disclosed and
  # nothing is said about a test.
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  neg <- .svycat_neg_design()
  note <- attr(table_categorical_svy(neg, select = stype), "note")
  expect_match(note, "gave 28 of 183 rows a negative weight", fixed = TRUE)
  expect_false(grepl("group comparison is not reported", note, fixed = TRUE))

  # A calibrated design whose weights all stay positive says nothing:
  # "calibrated" is already on the design line.
  pos <- survey::calibrate(
    survey::svydesign(
      id = ~dnum,
      weights = ~pw,
      data = apiclus1,
      fpc = ~fpc
    ),
    ~stype,
    pop = c(`(Intercept)` = 6194, stypeH = 755, stypeM = 1018)
  )
  expect_identical(.design_negative_weights(pos), 0L)
  note2 <- attr(table_categorical_svy(pos, select = stype), "note")
  expect_match(note2, "calibrated / post-stratified", fixed = TRUE)
  expect_false(grepl("negative weight", note2, fixed = TRUE))
})

test_that("negative weights refuse svychisq too, and say so", {
  skip_on_cran()
  # Decision 36 / ARB-2 applied twin-symmetrically (2026-08-22). The
  # Rao-Scott correction is a function of the design variance, and the
  # footer of this very table says that variance can come out negative
  # here -- so the twin used to print 0.188 under a sentence saying the
  # variance is undefined. The cells stay complete on `w != 0`; only
  # the test is withheld, and it is withheld with a classed condition.
  skip_if_not_installed("survey")
  neg <- .svycat_neg_design()
  expect_warning(
    out <- table_categorical_svy(
      neg,
      select = awards,
      by = stype,
      output = "long"
    ),
    class = "spicy_negative_weights_no_test"
  )
  # No test ran: the test columns are there, and empty.
  expect_identical(unique(out$p.value), NA_real_)
  expect_identical(unique(out$test_type), NA_character_)
  # The percentages are all there: the refusal is the test's, not the
  # sample's.
  expect_identical(sum(out$n[out$total]), 183L)
  note <- attr(out, "note")
  expect_match(note, "gave 28 of 183 rows a negative weight", fixed = TRUE)
  expect_match(note, "The group comparison is not reported", fixed = TRUE)
  # And no method line above it: no test ran to be named.
  expect_false(grepl("Group comparison:|P-value", note))
})

test_that("the categorical refusal clause says how far it reached", {
  skip_on_cran()
  # The mixed regime, same rule as the continuous twin: a variable
  # whose complete cases exclude the negatively weighted rows is
  # tested, and the note scopes the refusal instead of speaking for the
  # table.
  skip_if_not_installed("survey")
  neg <- .svycat_neg_design()
  w <- .design_weights(neg)
  neg$variables$awardsb <- neg$variables$awards
  neg$variables$awardsb[w < 0] <- NA

  # `drop_na = TRUE` here: on a CALIBRATED design the excluded rows
  # stay at weight zero, so a displayed `(Missing)` level survives
  # `droplevels()` as an all-zero row and `svychisq()` returns NaN --
  # a defect of its own, older than this test and not what this test
  # is about.
  # The condition says the same scoped sentence the footer says.
  expect_warning(
    mixed <- table_categorical_svy(
      neg,
      select = c(awards, awardsb),
      by = stype,
      drop_na = TRUE,
      output = "long"
    ),
    regexp = "For variables whose complete cases include negatively weighted rows",
    fixed = TRUE,
    class = "spicy_negative_weights_no_test"
  )
  expect_identical(
    unique(mixed$p.value[mixed$variable == "awards"]),
    NA_real_
  )
  expect_false(anyNA(mixed$p.value[mixed$variable == "awardsb"]))
  note <- attr(mixed, "note")
  # One variable tested, one p-value shown: the singular.
  expect_match(note, "P-value: design-based", fixed = TRUE)
  expect_match(
    note,
    "For variables whose complete cases include negatively weighted rows",
    fixed = TRUE
  )
  expect_false(grepl(
    "The group comparison is not reported",
    note,
    fixed = TRUE
  ))

  # Two refusals, ONE condition: the fact is a property of the design.
  n_signalled <- 0L
  all_ref <- withCallingHandlers(
    table_categorical_svy(
      neg,
      select = c(awards, sch.wide),
      by = stype,
      output = "long"
    ),
    spicy_negative_weights_no_test = function(cnd) {
      n_signalled <<- n_signalled + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(n_signalled, 1L)
  expect_identical(unique(all_ref$p.value), NA_real_)
})

# ---- restitution ----------------------------------------------------------

test_that("the design table comes back visibly, and assigning it says nothing", {
  skip_on_cran()
  # Decision 47, the family invariant: a bare call renders through the
  # print method (capture.output() evaluates as at top level, so the
  # visible return auto-prints), an assignment writes nothing. This
  # twin was already conformant; the witness pins it.
  d <- .svycat_design("clus1")
  bare <- suppressWarnings(
    utils::capture.output(table_categorical_svy(d, select = stype))
  )
  expect_true(length(bare) > 0)

  assigned <- suppressWarnings(
    utils::capture.output(tbl <- table_categorical_svy(d, select = stype))
  )
  expect_identical(assigned, character(0))
  expect_s3_class(tbl, "spicy_categorical_svy_table")
  expect_identical(utils::capture.output(print(tbl)), bare)
})

test_that("the console table prints its blocks, its spanners and its footer", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  expect_snapshot(table_categorical_svy(d, select = c(stype, awards)))
  expect_snapshot(table_categorical_svy(d, select = stype, by = sch.wide))
  expect_snapshot(
    table_categorical_svy(
      d,
      select = stype,
      proportion_ci = TRUE,
      deff = TRUE
    )
  )
})

test_that("every rendering engine accepts a design categorical table", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  for (eng in c("tinytable", "gt", "flextable")) {
    skip_if_not_installed(eng)
  }
  expect_s4_class(
    table_categorical_svy(
      d,
      select = stype,
      by = sch.wide,
      proportion_ci = TRUE,
      output = "tinytable"
    ),
    "tinytable"
  )
  expect_s3_class(
    table_categorical_svy(d, select = stype, by = sch.wide, output = "gt"),
    "spicy_gt"
  )
  expect_s3_class(
    table_categorical_svy(
      d,
      select = stype,
      by = sch.wide,
      output = "flextable"
    ),
    "spicy_flextable"
  )
  skip_if_not_installed("openxlsx2")
  xl <- withr::local_tempfile(fileext = ".xlsx")
  expect_type(
    table_categorical_svy(d, select = stype, output = "excel", excel_path = xl),
    "character"
  )
  expect_true(file.exists(xl))
  skip_if_not_installed("officer")
  doc <- withr::local_tempfile(fileext = ".docx")
  expect_type(
    table_categorical_svy(d, select = stype, output = "word", word_path = doc),
    "character"
  )
  expect_true(file.exists(doc))
})

test_that("the clipboard payload carries the table", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  skip_if_not_installed("clipr")
  captured <- new.env(parent = emptyenv())
  local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(content, ...) {
      captured$text <- content
      invisible(content)
    },
    .package = "clipr"
  )
  expect_message(
    table_categorical_svy(
      d,
      select = stype,
      by = sch.wide,
      output = "clipboard"
    ),
    "Categorical table copied to clipboard."
  )
  expect_match(captured$text, "Categorical table by sch.wide", fixed = TRUE)
  expect_match(captured$text, "78.7", fixed = TRUE)
})

test_that("a domain with no degrees of freedom has no design effect", {
  skip_on_cran()
  # `deff()` returns 0 on a single-PSU domain, not NA, so it printed
  # "0.00" -- "no design effect at all" -- beside cells the same table
  # was already dashing.
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  dat <- apiclus1
  dat$sch.wide[1:3] <- NA
  des <- survey::svydesign(id = ~dnum, weights = ~pw, data = dat, fpc = ~fpc)
  out <- .svycat_df(des, select = stype, by = sch.wide, deff = TRUE)
  expect_true(all(is.na(out[["(Missing) DEff"]])))
  # The percentage is still estimable and still shown.
  expect_false(any(is.na(out[["(Missing) %"]][-1L])))
  expect_false(any(is.na(out[["Yes DEff"]][-1L])))
})

test_that("the typed view keys every column by its block", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  tbl <- table_categorical_svy(
    d,
    select = stype,
    by = sch.wide,
    proportion_ci = TRUE,
    deff = TRUE
  )
  s <- as_structured(tbl)
  expect_identical(s$version, 5L)
  expect_identical(
    s$body$.row_role,
    c("factor_header", "level", "level", "level")
  )
  expect_identical(s$body$.variable, rep("stype", 4L))
  expect_identical(s$col_meta[["Yes %"]]$token, "pct")
  expect_identical(s$col_meta[["Yes %"]]$group, "Yes")
  expect_null(s$col_meta[["Yes %"]]$total)
  expect_true(isTRUE(s$col_meta[["Total %"]]$total))
  expect_identical(s$col_meta[["Yes % CI lower"]]$token, "prop_ci")
  expect_identical(s$col_meta[["Yes % CI lower"]]$ci_pair, "Yes % CI upper")
  expect_identical(s$col_meta[["Yes DEff"]]$token, "deff")
  # The spanner contract of the sibling: a NAMED list of column
  # indices, which is what `inline(model = )` reads.
  expect_identical(names(s$spanners), c("No", "Yes", "Total"))
  expect_true(is.numeric(s$spanners[["Yes"]]))
  # The p sits on the header row, the level statistics on the level
  # rows; the other place is an ABSENCE, not an undefined cell.
  expect_false(is.na(s$body$p[[1L]]))
  expect_true(all(is.na(s$body$p[-1L])))
  expect_true(is.na(s$body[["Yes %"]][[1L]]))
  expect_identical(s$cell_status, list())
})

test_that("`inline()` cites a cell of a design categorical table", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  tbl <- table_categorical_svy(
    d,
    select = stype,
    by = sch.wide,
    proportion_ci = TRUE
  )
  expect_identical(
    inline(tbl, "stype", level = "E", column = "pct", model = "Yes"),
    "82.5"
  )
  expect_identical(
    inline(tbl, "stype", level = "E", column = "n", model = "Yes"),
    "132"
  )
  expect_identical(inline(tbl, "stype", column = "p"), ".022")
  expect_identical(
    inline(tbl, "stype", level = "E", column = "prop_ci", model = "Yes"),
    "[71.4, 89.9]"
  )
  one_way <- table_categorical_svy(d, select = stype)
  expect_identical(
    inline(one_way, "stype", level = "E", column = "pct"),
    "78.7"
  )
})

test_that("`output = \"data.frame\"` is the displayed table, `\"long\"` one row per cell", {
  d <- .svycat_design("clus1")
  tbl <- table_categorical_svy(d, select = stype, by = sch.wide)
  a <- table_categorical_svy(
    d,
    select = stype,
    by = sch.wide,
    output = "data.frame"
  )
  # The data frame is as.data.frame() of the table: one row per printed
  # row, the key columns first and the p last.
  expect_equal(a, as.data.frame(tbl))
  expect_false(inherits(a, "spicy_categorical_svy_table"))
  expect_identical(nrow(a), nrow(as_structured(tbl)$body))
  expect_identical(
    names(a),
    c(
      "variable",
      "label",
      "level",
      ".row_role",
      "No n",
      "No %",
      "Yes n",
      "Yes %",
      "Total n",
      "Total %",
      "p"
    )
  )
  # The long frame: one row per level and block, variable, then level,
  # then block, the margin flagged.
  b <- table_categorical_svy(d, select = stype, by = sch.wide, output = "long")
  expect_false(inherits(b, "spicy_categorical_svy_table"))
  expect_identical(
    names(b),
    c(
      "variable",
      "label",
      "level",
      ".row_role",
      "group",
      ".group_role",
      "total",
      "n",
      "pct",
      "ci_lower",
      "ci_upper",
      "deff",
      "test_type",
      "p.value",
      # The SMD columns of a grouped table, NA without `smd = TRUE`.
      "smd_type",
      "smd_value"
    )
  )
  expect_identical(b$level, rep(c("E", "H", "M"), each = 3L))
  expect_identical(b$group, rep(c("No", "Yes", "Total"), 3L))
  expect_identical(b$total, rep(c(FALSE, FALSE, TRUE), 3L))
  expect_identical(b$.group_role, rep(c("group", "group", "total"), 3L))
  expect_identical(b$n[b$group == "Yes"], c(132L, 11L, 17L))
  # The p of the variable and the statistic it comes from, on every row.
  expect_identical(unique(b$test_type), "F")
  expect_equal(unique(b$p.value), 0.021747462370796899, tolerance = 1e-12)
  # Only the note and the base of the percentages travel with either frame.
  for (x in list(a, b)) {
    expect_identical(
      setdiff(names(attributes(x)), c("names", "row.names", "class")),
      c("note", "percent_base")
    )
    expect_identical(attr(x, "note"), attr(tbl, "note"))
  }
})

test_that("broom tidy() and glance() read a design categorical table", {
  skip_if_not_installed("broom")
  d <- .svycat_design("clus1")
  tbl <- table_categorical_svy(
    d,
    select = stype,
    by = sch.wide,
    proportion_ci = TRUE,
    deff = TRUE
  )
  td <- broom::tidy(tbl)
  # Long reading of a table whose blocks are columns: 3 levels x 3
  # blocks, header rows excluded, in the order of the table (level,
  # then block).
  expect_identical(nrow(td), 9L)
  expect_identical(td$level, rep(c("E", "H", "M"), each = 3L))
  expect_identical(td$group, rep(c("No", "Yes", "Total"), 3L))
  expect_identical(td$total, rep(c(FALSE, FALSE, TRUE), 3L))
  expect_identical(td$.row_role, rep("level", 9L))
  expect_identical(td$n[[1L]], 12L)
  # A proportion, between 0 and 1, and its interval on the same scale.
  expect_equal(td$proportion[[1L]], 0.52173913043478258, tolerance = 1e-10)
  expect_false(any(is.na(td$conf.low)))
  expect_true(all(
    td$conf.low <= td$proportion & td$proportion <= td$conf.high
  ))
  expect_true(all(td$conf.high <= 1))
  expect_false(any(is.na(td$deff)))

  gl <- broom::glance(tbl)
  expect_identical(nrow(gl), 1L)
  expect_identical(gl$n_levels, 3L)
  expect_equal(gl$p.value[[1L]], 0.021747462370796899, tolerance = 1e-12)
  expect_identical(gl$test_type, "F")
  expect_identical(gl$nobs, 183)
  expect_equal(gl$weighted_nobs, sum(stats::weights(d)), tolerance = 1e-12)
  # A table that lost the counts of its variables reads its observed
  # counts, and falls back on the design's weighted count.
  old <- tbl
  attr(old, "glance_counts") <- NULL
  expect_identical(broom::glance(old)$nobs, gl$nobs)
  expect_identical(broom::glance(old)$weighted_nobs, gl$weighted_nobs)
  expect_true(is.na(broom::glance(old)$weighted_nobs_valid))

  # One-way: one block, and it is not a margin of anything.
  one_way <- table_categorical_svy(d, select = stype)
  td1 <- broom::tidy(one_way)
  expect_identical(nrow(td1), 3L)
  expect_true(all(is.na(td1$group)))
  expect_false(any(td1$total))
  # No test ran, so none is named.
  expect_identical(broom::glance(one_way)$test_type, NA_character_)
})

test_that("coercion does not rename the frozen block keys", {
  skip_on_cran()
  # `as.data.frame(unclass(x))` defaults to `check.names = TRUE`, which
  # rewrote "Yes n" to "Yes.n" -- a coercion silently renaming the
  # contract user code indexes into.
  d <- .svycat_design("clus1")
  df <- as.data.frame(
    table_categorical_svy(
      d,
      select = stype,
      by = sch.wide,
      proportion_ci = TRUE
    )
  )
  expect_true(all(
    c("No n", "No %", "Yes 95% CI LL", "Total n", "p") %in% names(df)
  ))
  # No block key came back with a dot where it had a space. (The
  # identity column `.row_role` legitimately opens with one.)
  stat_cols <- setdiff(names(df), c("variable", "label", "level", ".row_role"))
  expect_false(any(grepl(".", stat_cols, fixed = TRUE)))
})

test_that("coercion returns the displayed table, with the note alone", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  tbl <- table_categorical_svy(d, select = stype, by = sch.wide)
  expect_identical(
    class(tbl),
    c("spicy_categorical_svy_table", "spicy_table", "data.frame")
  )
  df <- as.data.frame(tbl)
  expect_identical(class(df), "data.frame")
  expect_identical(
    df,
    table_categorical_svy(
      d,
      select = stype,
      by = sch.wide,
      output = "data.frame"
    )
  )
  # The provenance markers stay on the table; the coerced frame keeps
  # the note only.
  expect_null(attr(df, "group_var"))
  expect_null(attr(df, "design_meta"))
  expect_identical(attr(df, "note"), attr(tbl, "note"))
  expect_identical(attr(tbl, "group_var"), "sch.wide")
  skip_if_not_installed("tibble")
  tb <- tibble::as_tibble(tbl)
  expect_s3_class(tb, "tbl_df")
  expect_identical(names(tb), names(df))
})

test_that("`labels`, a comma mark and a journal style all reach the table", {
  d <- .svycat_design("clus1")
  tbl <- table_categorical_svy(
    d,
    select = stype,
    labels = c(stype = "School type")
  )
  expect_true(any(grepl("School type", unlist(tbl), fixed = TRUE)))
  eu <- table_categorical_svy(d, select = stype, decimal_mark = ",")
  expect_true(any(grepl("78,7", capture.output(print(eu)), fixed = TRUE)))
  expect_s3_class(
    table_categorical_svy(d, select = stype, by = sch.wide, style = "jama"),
    "spicy_categorical_svy_table"
  )
})

test_that("a group displayed with the margin's label is refused", {
  skip_on_cran()
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  dat <- apiclus1
  dat$g <- ifelse(dat$sch.wide == "Yes", "Total", "other")
  des <- survey::svydesign(id = ~dnum, weights = ~pw, data = dat, fpc = ~fpc)
  err <- expect_error(
    table_categorical_svy(des, select = stype, by = g),
    class = "spicy_label_collision"
  )
  expect_match(conditionMessage(err), "header_margin_total", fixed = TRUE)
  # Without the margin, nothing collides.
  expect_true(
    "Total n" %in%
      names(.svycat_df(des, select = stype, by = g, include_total = FALSE))
  )
  # The margin relabeled: the user's "Total" keeps its own columns; the
  # margin, displayed "All", takes the disambiguated key.
  withr::local_options(spicy.labels = list(header_margin_total = "All"))
  out <- .svycat_df(des, select = stype, by = g)
  expect_true("Total n" %in% names(out))
  expect_true("Total_1 n" %in% names(out))
  s <- as_structured(table_categorical_svy(des, select = stype, by = g))
  expect_true(isTRUE(s$col_meta[["Total_1 %"]]$total))
  expect_identical(s$col_meta[["Total_1 %"]]$display_label, "All %")
  expect_null(s$col_meta[["Total %"]]$total)
})

test_that("a level displayed beside the row of missing values is refused", {
  skip_on_cran()
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  dat <- apiclus1
  levels(dat$stype)[levels(dat$stype) == "M"] <- "(Missing)"
  dat$stype[1:3] <- NA
  des <- survey::svydesign(id = ~dnum, weights = ~pw, data = dat, fpc = ~fpc)
  err <- expect_error(
    table_categorical_svy(des, select = stype),
    class = "spicy_label_collision"
  )
  expect_match(
    conditionMessage(err),
    "The level \"(Missing)\" of `stype` has the label of the row spicy adds",
    fixed = TRUE
  )
  # `drop_na = TRUE` adds no row.
  expect_s3_class(
    table_categorical_svy(des, select = stype, drop_na = TRUE),
    "spicy_categorical_svy_table"
  )
  withr::local_options(
    spicy.labels = list(row_missing_level = "(Not stated)")
  )
  tbl <- table_categorical_svy(des, select = stype)
  expect_identical(
    tbl$level[tbl$.row_role != "factor_header"],
    c("E", "H", "(Missing)", "(Not stated)")
  )
  expect_identical(
    tbl$.row_role[tbl$.row_role != "factor_header"],
    c("level", "level", "level", "missing")
  )
})

test_that("glance() counts the whole sample without a margin", {
  skip_on_cran()
  # `nobs` read the LAST block, which is a group under
  # `include_total = FALSE`: 160 of the 183 schools.
  skip_if_not_installed("survey")
  des <- .svycat_design("clus1")
  with_total <- broom::glance(
    table_categorical_svy(des, select = c(stype, awards), by = sch.wide)
  )
  without <- broom::glance(table_categorical_svy(
    des,
    select = c(stype, awards),
    by = sch.wide,
    include_total = FALSE
  ))
  expect_identical(with_total$nobs, c(183, 183))
  expect_identical(without$nobs, with_total$nobs)
})


# ---- "data.frame" and "long": one table, two shapes ---------------------

test_that("output = 'data.frame' and output = 'long' carry the same numbers", {
  skip_on_cran()
  # Two shapes since the ADR of 2026-10-20, as in table_categorical():
  # the displayed table, a group of columns per block, and the long
  # frame, one row per level and block. Every cell of one is a row of the
  # other.
  des <- .svycat_design("clus1")
  build <- function(output) {
    suppressWarnings(table_categorical_svy(
      des,
      select = c(sch.wide, stype),
      by = comp.imp,
      proportion_ci = TRUE,
      deff = TRUE,
      output = output
    ))
  }
  as_df <- build("data.frame")
  as_long <- build("long")
  # The data frame is wide: header rows, then a group of columns per
  # block.
  expect_true(all(c("variable", "level", ".row_role") %in% names(as_df)))
  expect_true(any(grepl(" n$", names(as_df))))
  # The long frame is not: one row per level of each block.
  lv <- as_df$.row_role != "factor_header"
  blocks <- c("No", "Yes", "Total")
  expect_identical(unique(as_long$group), blocks)
  expect_identical(nrow(as_long), sum(lv) * length(blocks))
  for (b in blocks) {
    rows <- as_long$group == b
    expect_identical(as_long$variable[rows], as_df$variable[lv])
    expect_identical(as_long$level[rows], as_df$level[lv])
    expect_equal(as_long$n[rows], as_df[[paste(b, "n")]][lv])
    expect_equal(as_long$pct[rows], as_df[[paste(b, "%")]][lv])
    expect_equal(as_long$ci_lower[rows], as_df[[paste(b, "95% CI LL")]][lv])
    expect_equal(as_long$ci_upper[rows], as_df[[paste(b, "95% CI UL")]][lv])
    expect_equal(as_long$deff[rows], as_df[[paste(b, "DEff")]][lv])
  }
  # The p of a variable: on its header row in one, on each of its rows
  # in the other.
  heads <- as_df[!lv, ]
  expect_identical(
    as_long$p.value,
    heads$p[match(as_long$variable, heads$variable)]
  )
})

# ---- p_adjust ---------------------------------------------------------------

test_that("p_adjust adjusts the one design-based test of each variable", {
  skip_on_cran()
  des <- .svycat_design()
  raw <- table_categorical_svy(
    des,
    c(stype, awards, yr.rnd),
    by = sch.wide,
    output = "long"
  )
  # The long frame repeats the p of a variable on each of its rows.
  first <- !duplicated(raw$variable)
  raw_p <- raw$p.value[first]
  expect_length(raw_p, 3L)
  expect_false(anyNA(raw_p))
  for (method in c("holm", "BH", "bonferroni")) {
    adj <- table_categorical_svy(
      des,
      c(stype, awards, yr.rnd),
      by = sch.wide,
      p_adjust = method,
      output = "long"
    )
    expect_equal(
      adj$p.value[!duplicated(adj$variable)],
      stats::p.adjust(raw_p, method = method)
    )
    expect_identical(adj$p_unadjusted, raw$p.value)
  }
  tbl <- table_categorical_svy(
    des,
    c(stype, awards, yr.rnd),
    by = sch.wide,
    p_adjust = "holm"
  )
  meta <- as_structured(tbl)$col_meta$p
  expect_identical(meta$p_adjust, "holm")
  expect_identical(meta$p_adjust_m, 3L)
  expect_equal(meta$p_unadjusted[!is.na(meta$p_unadjusted)], raw_p)
  expect_match(
    attr(tbl, "note"),
    "Adjusted for 3 tests (Holm method).",
    fixed = TRUE
  )
})

test_that("p_adjust needs `by` and the p-value column", {
  skip_on_cran()
  des <- .svycat_design()
  expect_error(
    table_categorical_svy(des, c(stype, awards), p_adjust = "holm"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(
      des,
      c(stype, awards),
      by = sch.wide,
      p_value = FALSE,
      p_adjust = "holm"
    ),
    class = "spicy_invalid_input"
  )
})

test_that("p_value = FALSE leaves no p column in the frame (issue #9)", {
  skip_on_cran()
  des <- .svycat_design()
  ref <- .svycat_df(des, c(stype, awards), by = sch.wide)
  out <- .svycat_df(des, c(stype, awards), by = sch.wide, p_value = FALSE)
  # Absent, not an empty column; the rest of the frame is the default's.
  expect_identical(names(out), setdiff(names(ref), "p"))
  expect_identical(as.list(out)[names(out)], as.list(ref)[names(out)])
  # The long frame drops its test columns the same way.
  long <- function(...) {
    suppressWarnings(table_categorical_svy(
      des,
      c(stype, awards),
      by = sch.wide,
      ...,
      output = "long"
    ))
  }
  expect_identical(
    setdiff(names(long()), names(long(p_value = FALSE))),
    c("test_type", "p.value")
  )
  tbl <- suppressWarnings(table_categorical_svy(
    des,
    c(stype, awards),
    by = sch.wide,
    p_value = FALSE
  ))
  expect_false("p" %in% names(tbl))
  expect_false("p" %in% names(attr(tbl, "display_df")))
  expect_true(all(is.na(broom::glance(tbl)$p.value)))
})

test_that("the note names the test only when a test ran", {
  skip_on_cran()
  # A one-level `by` and a constant variable run no test: the p cell is
  # blank, and a note naming the Rao-Scott test would describe nothing.
  d <- .svycat_design("strat")
  d$variables$one <- factor("a")
  d$variables$const <- factor("x")
  # One variable tested at most: one p-value, the singular.
  test_line <- spicy_fmt(
    "note_p_values_test_one",
    spicy:::.cat_svy_test_label("F")
  )
  one <- table_categorical_svy(d, select = stype, by = one, output = "long")
  expect_false(grepl(test_line, attr(one, "note"), fixed = TRUE))
  const <- suppressWarnings(
    table_categorical_svy(d, select = const, by = sch.wide, output = "long")
  )
  expect_false(grepl(test_line, attr(const, "note"), fixed = TRUE))
  # A test that ran is named, a variable that ran none beside it or not.
  mixed <- suppressWarnings(table_categorical_svy(
    d,
    select = c(const, awards),
    by = sch.wide,
    output = "long"
  ))
  expect_true(grepl(test_line, attr(mixed, "note"), fixed = TRUE))
})

test_that("`by` named in `select` is refused; a helper skips it", {
  skip_on_cran()
  d <- .svycat_design("strat")
  expect_error(
    table_categorical_svy(d, select = c(stype, awards), by = awards),
    class = "spicy_invalid_input"
  )
  out <- .svycat_df(d, select = c(sch.wide, awards), by = stype)
  expect_setequal(unique(out$variable), c("sch.wide", "awards"))
  expect_error(
    table_categorical_svy(d, select = c(stype, nope)),
    class = "spicy_missing_column"
  )
})

test_that("the design's weights, clusters and fpc are outside the selection", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- data.frame(
    w = rep(c(1, 2, 3, 4), 10),
    psu = rep(1:8, each = 5),
    st = factor(rep(c("north", "south"), each = 20)),
    sex = factor(rep(c("F", "M"), 20)),
    smoker = factor(rep(c("no", "no", "yes"), length.out = 40))
  )
  des <- survey::svydesign(
    ids = ~psu,
    strata = ~st,
    weights = ~w,
    data = d,
    nest = TRUE
  )
  vars <- function(...) unique(.svycat_df(des, ...)$variable)
  # A helper skips them. The strata stay a variable, and a design column
  # is a `by` like any other.
  expect_identical(vars(), c("st", "sex", "smoker"))
  expect_identical(vars(select = c(sex, smoker), by = st), c("sex", "smoker"))
  expect_identical(vars(select = sex, by = psu, p_value = FALSE), "sex")
  # Named, as a name, a string or a position, one is refused, and the
  # error says where to describe it.
  for (cl in alist(
    table_categorical_svy(des, select = c(sex, w)),
    table_categorical_svy(des, select = "w"),
    table_categorical_svy(des, select = c(4, 1))
  )) {
    err <- tryCatch(eval(cl), error = identity)
    expect_s3_class(err, "spicy_invalid_input")
    expect_match(
      conditionMessage(err),
      "`select` cannot contain the design's sampling weights column (\"w\").",
      fixed = TRUE,
      info = deparse(cl)
    )
    expect_match(
      conditionMessage(err),
      "`table_categorical(<data>, select = w)`",
      fixed = TRUE,
      info = deparse(cl)
    )
  }
  expect_error(
    table_categorical_svy(des, select = c(sex, psu)),
    "the design's cluster column (\"psu\")",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a select-less call takes the columns table_categorical() takes", {
  skip_on_cran()
  skip_if_not_installed("survey")
  des <- survey::svydesign(ids = ~1, weights = ~weight, data = sochealth)
  svy_vars <- unique(suppressWarnings(table_categorical_svy(des))$variable)
  plain_vars <- unique(as.data.frame(table_categorical(sochealth))$variable)
  # The categorical columns, in the order of the data. It tabulated the
  # numbers too (age, income, bmi, ...), one level per distinct value,
  # and the date of the interview.
  expect_identical(svy_vars, plain_vars)
  expect_false(any(c("age", "bmi", "response_date") %in% svy_vars))
  # Named, a numeric column is tabulated; alone, it is no default.
  num <- data.frame(n_kids = c(0, 1, 2, 1), w = 1)
  des_num <- survey::svydesign(ids = ~1, weights = ~w, data = num)
  expect_error(
    table_categorical_svy(des_num),
    class = "spicy_invalid_input"
  )
  expect_identical(
    unique(.svycat_df(des_num, select = n_kids)$variable),
    "n_kids"
  )
})

# ---- no data in a group: not a missing answer -------------------------------

# `physical_activity` is not asked in the Tertiary group (`by_sex`: of the
# men): every value is missing there.
.svycat_nd <- function(by_sex = FALSE, extra_na = 0L) {
  skip_if_not_installed("survey")
  d <- as.data.frame(sochealth)
  out <- if (by_sex) d$sex == "Male" else d$education == "Tertiary"
  d$physical_activity[out] <- NA
  if (extra_na > 0L) {
    d$physical_activity[which(!out)[seq_len(extra_na)]] <- NA
  }
  survey::svydesign(ids = ~1, weights = ~weight, data = d)
}

test_that("a group with no data shows the undefined mark, NA in the machine outputs", {
  skip_on_cran()
  des <- .svycat_nd()
  mark <- spicy:::spicy_str("cell_undefined")
  tbl <- table_categorical_svy(des, select = physical_activity, by = education)
  lv <- tbl$.row_role == "level"
  # Not a missing answer: no `(Missing)` row.
  expect_identical(tbl$level[lv], c("No", "Yes"))
  expect_true(all(is.na(tbl[["Tertiary n"]][lv])))
  disp <- attr(tbl, "display_df")
  expect_identical(unique(disp[["Tertiary n"]][lv]), mark)
  expect_identical(unique(disp[["Tertiary %"]][lv]), mark)
  # The margin is the groups that have data.
  asked <- subset(des, education != "Tertiary")
  ref <- survey::svymean(~physical_activity, asked, na.rm = TRUE)
  expect_equal(
    tbl[["Total %"]][lv],
    100 * unname(stats::coef(ref)),
    tolerance = 1e-10
  )
  expect_identical(
    tbl[["Total n"]][lv],
    as.integer(table(asked$variables$physical_activity))
  )
  long <- table_categorical_svy(
    des,
    select = physical_activity,
    by = education,
    output = "long"
  )
  tert <- long$group == "Tertiary"
  expect_true(all(is.na(long$n[tert]) & is.na(long$pct[tert])))
  td <- broom::tidy(tbl)
  expect_true(all(is.na(td$proportion[td$group == "Tertiary"])))
  # The typed view: NA in the body, undefined, with the mark.
  s <- as_structured(tbl)
  hit <- s$body$.row_role == "level"
  expect_true(all(s$cell_status[["Tertiary n"]][hit] == "undefined"))
  expect_true(all(s$col_meta[["Tertiary %"]]$display_cells[hit] == mark))
  expect_true(all(is.na(as.data.frame(tbl)[["Tertiary n"]][hit])))
})

test_that("a group with no data leaves the test of the other groups", {
  skip_on_cran()
  des <- .svycat_nd()
  tbl <- table_categorical_svy(des, select = physical_activity, by = education)
  cc <- subset(des, !is.na(physical_activity) & education != "Tertiary")
  cc$variables$education <- droplevels(cc$variables$education)
  ref <- survey::svychisq(~ physical_activity + education, cc)
  expect_equal(
    tbl$p[tbl$.row_role == "factor_header"],
    unname(ref$p.value),
    tolerance = 1e-10
  )
})

test_that("the missing values of a variable leave out its groups with no data", {
  skip_on_cran()
  des <- .svycat_nd(extra_na = 7L)
  tbl <- table_categorical_svy(
    des,
    select = c(smoking, physical_activity),
    by = education,
    drop_na = TRUE
  )
  expect_match(
    attr(tbl, "note"),
    paste(
      "Missing values removed: 25 for smoking, 7 for physical_activity.",
      "No data for physical_activity in Tertiary."
    ),
    fixed = TRUE
  )
  long <- table_categorical_svy(
    des,
    select = physical_activity,
    by = education,
    output = "long"
  )
  miss <- long[long$level == "(Missing)", ]
  expect_true(is.na(miss$n[miss$group == "Tertiary"]))
  expect_identical(miss$n[miss$group == "Total"], 7L)
})

test_that("with fewer than two groups with data, the variable is not tested", {
  skip_on_cran()
  des <- .svycat_nd(by_sex = TRUE)
  tbl <- table_categorical_svy(
    des,
    select = c(smoking, physical_activity),
    by = sex
  )
  heads <- tbl$.row_role == "factor_header"
  expect_false(is.na(tbl$p[heads][[1L]]))
  expect_true(is.na(tbl$p[heads][[2L]]))
  # Undefined, not blank: the test applies and cannot run. A blank is a
  # cell that does not apply (the level rows).
  mark <- spicy:::spicy_str("cell_undefined")
  expect_identical(attr(tbl, "display_df")$p[heads][[2L]], mark)
  s <- as_structured(tbl)
  expect_identical(s$cell_status$p[heads], c("", "undefined"))
  expect_true(all(s$cell_status$p[!heads] == ""))
  # So is a variable observed at one level, which nothing compares.
  des$variables$constf <- factor("a", levels = c("a", "b"))
  const <- suppressWarnings(
    table_categorical_svy(des, select = c(smoking, constf), by = sex)
  )
  hp <- attr(const, "display_df")$p[const$.row_role == "factor_header"]
  expect_false(hp[[1L]] %in% c("", mark))
  expect_identical(hp[[2L]], mark)
  alone <- table_categorical_svy(des, select = physical_activity, by = sex)
  expect_false(grepl("Group comparison|P-value", attr(alone, "note")))
  expect_match(
    attr(alone, "note"),
    "No data for physical_activity in Male.",
    fixed = TRUE
  )
  expect_true(is.na(broom::glance(alone)$test_type))
})

test_that("without by, a variable with no observed value keeps its levels", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- as.data.frame(sochealth)
  d$physical_activity <- factor(NA, levels = c("No", "Yes"))
  d$chr <- NA_character_
  des <- survey::svydesign(ids = ~1, weights = ~weight, data = d)
  mark <- spicy:::spicy_str("cell_undefined")
  tbl <- table_categorical_svy(
    des,
    select = c(smoking, physical_activity, chr),
    drop_na = TRUE
  )
  disp <- attr(tbl, "display_df")
  pa <- which(disp$Variable == "physical_activity")
  expect_identical(disp$Variable[pa + 1:2], c("  No", "  Yes"))
  expect_identical(disp$n[pa + 1:2], c(mark, mark))
  # No level to show: one row, which carries the cells.
  ch <- which(disp$Variable == "chr")
  expect_identical(c(disp$n[ch], disp[["%"]][ch]), c(mark, mark))
  expect_identical(nrow(disp), ch)
  s <- as_structured(tbl)
  expect_identical(s$cell_status[["n"]][[ch]], "undefined")
  note <- attr(tbl, "note")
  # One sentence names the variables with no value at all.
  expect_match(note, "No data for physical_activity and chr.", fixed = TRUE)
  expect_false(grepl("physical_activity (", note, fixed = TRUE))
  long <- table_categorical_svy(
    des,
    select = c(physical_activity, chr),
    output = "long"
  )
  expect_identical(long$level, c("No", "Yes", NA))
  expect_true(all(is.na(long$n)))
  # The rows observed: smoking less its 25 missing values, none for the
  # two others.
  expect_identical(broom::glance(tbl)$nobs, c(1175, 0, 0))
})

test_that("the note gives its sentences in the four kinds, whatever the language", {
  skip_on_cran()
  neg <- .svycat_neg_design()
  neg$variables$awardsb <- neg$variables$awards
  neg$variables$awardsb[.design_weights(neg) < 0] <- NA
  build <- function() {
    attr(
      suppressWarnings(table_categorical_svy(
        neg,
        select = c(awards, awardsb),
        by = stype,
        drop_na = TRUE,
        proportion_ci = TRUE,
        deff = "replace",
        df = 10,
        p_adjust = "holm"
      )),
      "note"
    )
  }
  note <- build()
  at <- function(s) regexpr(nb(s), note, fixed = TRUE)[[1L]]
  pos <- vapply(
    c(
      "N = ",
      "Design: ",
      "a negative weight",
      "Design effects are computed",
      "Missing values removed",
      "Std. errors",
      "Confidence intervals use 10",
      "Percentage CIs",
      "P-value: ",
      "Adjusted for",
      "% = ",
      "n = observed",
      "DEff = "
    ),
    at,
    integer(1)
  )
  expect_true(all(pos > 0L))
  expect_false(is.unsorted(pos))
  # One paragraph.
  expect_false(grepl("\n", note, fixed = TRUE))
  withr::local_options(spicy.language = "fr")
  note <- build()
  pos <- vapply(
    c("N = ", "Plan de sondage", "Valeurs manquantes", "Erreurs standards"),
    at,
    integer(1)
  )
  expect_true(all(pos > 0L))
  expect_false(is.unsorted(pos))
})

test_that("the default object carries the title the console prints", {
  skip_on_cran()
  d <- .svycat_design()
  tbl <- table_categorical_svy(d, select = stype, by = awards)
  expect_identical(attr(tbl, "title"), "Categorical table by awards")
  expect_identical(attr(tbl, "title"), utils::capture.output(print(tbl))[[1L]])
  expect_identical(
    attr(table_categorical_svy(d, select = stype), "title"),
    "Categorical table"
  )
})

test_that("a level holding the word \"Total\" takes no rule in the console", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  set.seed(3)
  d <- data.frame(
    x = factor(
      sample(c("a", "b", "Total score"), 60, replace = TRUE),
      levels = c("a", "b", "Total score")
    ),
    w = runif(60, 1, 2)
  )
  des <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  out <- utils::capture.output(print(table_categorical_svy(des, select = x)))
  at <- grep("Total score", out, fixed = TRUE)
  expect_length(at, 1L)
  expect_false(grepl("─", out[at - 1L]))
})

# ---- factor_levels and empty declared levels (issue #12) -----------------

test_that("factor_levels = 'all' shows an empty level at 0 and moves no test", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- .svycat_design("clus1")
  d$variables$stype <- factor(
    d$variables$stype,
    levels = c("E", "H", "M", "X")
  )
  # Oracles: survey's weighted table for the percentages, the unweighted
  # table for the counts, and svychisq() on the observed levels.
  wtab <- survey::svytable(~ stype + sch.wide, d)
  ntab <- table(d$variables$stype, d$variables$sch.wide)
  p_obs <- survey::svychisq(~ stype + sch.wide, .svycat_design("clus1"))
  obs <- .svycat_df(d, select = stype, by = sch.wide)
  expect_identical(obs$level, c(NA, "E", "H", "M"))
  all_lv <- .svycat_df(d, select = stype, by = sch.wide, factor_levels = "all")
  expect_identical(all_lv$level, c(NA, "E", "H", "M", "X"))
  for (gr in c("No", "Yes")) {
    expect_equal(all_lv[[paste(gr, "n")]][-1L], as.numeric(ntab[, gr]))
    expect_equal(
      all_lv[[paste(gr, "%")]][-1L],
      100 * as.numeric(prop.table(wtab, 2L)[, gr]),
      tolerance = 1e-12
    )
  }
  expect_equal(all_lv[["Total n"]][-1L], as.numeric(rowSums(ntab)))
  expect_equal(
    all_lv[["Total %"]][-1L],
    100 * as.numeric(prop.table(rowSums(wtab))),
    tolerance = 1e-12
  )
  expect_equal(all_lv$p[[1L]], p_obs$p.value[[1L]], tolerance = 1e-12)
  expect_identical(all_lv$p[[1L]], obs$p[[1L]])
  expect_equal(all_lv[1:4, ], obs, ignore_attr = TRUE)
})

test_that("levels_keep shows an empty declared level whatever factor_levels says", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- .svycat_design("clus1")
  d$variables$stype <- factor(
    d$variables$stype,
    levels = c("E", "H", "M", "X")
  )
  d$variables$chr <- as.character(d$variables$sch.wide)
  # Cross-function oracle: freq() with the design weights gives the same
  # point estimates, the empty level at 0.
  fq <- freq(
    d$variables$stype,
    weights = d$variables$pw,
    factor_levels = "all",
    output = "data.frame"
  )
  fq <- fq[!is.na(fq$value), ]
  for (keep in list(c("E", "X"), list(stype = c("E", "X")))) {
    kept <- .svycat_df(d, select = stype, levels_keep = keep)
    expect_identical(kept$level, c(NA, "E", "X"))
    expect_equal(kept$n[-1L], c(sum(d$variables$stype == "E"), 0))
    expect_equal(
      kept[["%"]][-1L],
      100 * fq$prop[match(c("E", "X"), fq$value)],
      tolerance = 1e-12
    )
  }
  expect_error(
    table_categorical_svy(d, select = stype, levels_keep = list(stype = "Z")),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(d, select = stype, factor_levels = "none"),
    class = "spicy_invalid_input"
  )
  # A character column declares no level: `"all"` changes nothing.
  expect_identical(
    .svycat_df(d, select = chr, factor_levels = "all"),
    .svycat_df(d, select = chr)
  )
})

test_that("factor_levels = 'all' puts the empty level before (Missing)", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- .svycat_design("clus1")
  st <- factor(d$variables$stype, levels = c("E", "H", "M", "X"))
  st[1:3] <- NA
  d$variables$stype <- st
  out <- .svycat_df(d, select = stype, factor_levels = "all")
  expect_identical(out$level, c(NA, "E", "H", "M", "X", "(Missing)"))
  expect_equal(out$n[-1L], c(as.numeric(table(st)), sum(is.na(st))))
  expect_equal(out[["%"]][[5L]], 0)
  # A declared level labelled as the missing row is refused when shown.
  d$variables$stype <- factor(st, levels = c("E", "H", "M", "(Missing)"))
  expect_error(
    table_categorical_svy(d, select = stype, factor_levels = "all"),
    class = "spicy_label_collision"
  )
  expect_identical(
    .svycat_df(d, select = stype)$level,
    c(NA, "E", "H", "M", "(Missing)")
  )
  # The levels_keep error lists the declared levels and the missing row.
  cnd <- expect_error(
    table_categorical_svy(d, select = stype, levels_keep = list(stype = "Z")),
    class = "spicy_invalid_input"
  )
  expect_match(
    conditionMessage(cnd),
    'Levels: "E", "H", "M", "(Missing)".',
    fixed = TRUE
  )
})

# ---- a stratum with a single primary sampling unit -------------------------
# The two designs and the sentence of the note: helper-svy-lonely.R.

test_that("a lonely PSU leaves dashes, warns once and says so in the note", {
  skip_on_cran()
  d <- .svy_lonely_design()
  withr::local_options(
    survey.lonely.psu = "fail",
    survey.adjust.domain.lonely = FALSE
  )
  # The oracle: survey stops on the design itself, for the percentage, its
  # interval and the test, and estimates the domain without the lonely
  # stratum.
  msg <- tryCatch(survey::svymean(~awards, d), error = conditionMessage)
  expect_identical(msg, "Stratum (H) has only one PSU at stage 1")
  expect_error(survey::svyciprop(~ I(awards == "Yes"), d), msg, fixed = TRUE)
  expect_error(survey::svychisq(~ awards + sch.wide, d), msg, fixed = TRUE)
  yes <- subset(d, sch.wide == "Yes")
  pct_yes <- 100 * as.numeric(stats::coef(survey::svymean(~awards, yes)))
  ci_yes <- 100 *
    as.numeric(stats::confint(survey::svyciprop(
      ~ I(awards == "Yes"),
      yes,
      method = "logit",
      df = survey::degf(yes)
    )))
  x <- d$variables

  # Without `by`: every percentage is a dash, every count stands, and one
  # warning for the two variables.
  run <- .svy_collect_warnings(table_categorical_svy(
    d,
    select = c(awards, comp.imp),
    output = "long"
  ))
  out <- run$value
  failed <- .svy_failed_warnings(run$warnings)
  expect_length(run$warnings, 1L)
  expect_length(failed, 1L)
  expect_s3_class(failed[[1L]], "spicy_undefined_stat")
  expect_identical(failed[[1L]]$survey_message, msg)
  expect_identical(failed[[1L]]$fn, list("survey::svymean()"))
  expect_match(conditionMessage(failed[[1L]]), msg, fixed = TRUE)
  expect_true(all(is.na(out$pct)))
  expect_equal(
    out$n,
    c(as.numeric(table(x$awards)), as.numeric(table(x$comp.imp)))
  )
  expect_match(attr(out, "note"), .SVY_LONELY_EN, fixed = TRUE)

  # With `by`: the group that holds the lonely school and the margin are
  # dashed, the other group is survey's own, interval included, and the
  # test of the whole design stops.
  run <- .svy_collect_warnings(table_categorical_svy(
    d,
    select = awards,
    by = sch.wide,
    proportion_ci = TRUE,
    output = "data.frame"
  ))
  out <- run$value
  failed <- .svy_failed_warnings(run$warnings)
  expect_length(failed, 1L)
  expect_identical(
    failed[[1L]]$fn,
    list(c("survey::svychisq()", "survey::svymean()"))
  )
  lv <- out$.row_role == "level"
  expect_identical(out$level[lv], c("No", "Yes"))
  for (col in c(
    "No %",
    "No 95% CI LL",
    "No 95% CI UL",
    "Total %",
    "Total 95% CI LL",
    "Total 95% CI UL",
    "p"
  )) {
    expect_true(all(is.na(out[[col]])), info = col)
  }
  expect_equal(out[["Yes %"]][lv], pct_yes, tolerance = 1e-12)
  expect_equal(
    c(out[["Yes 95% CI LL"]][lv][[2L]], out[["Yes 95% CI UL"]][lv][[2L]]),
    ci_yes,
    tolerance = 1e-10
  )
  tab <- table(x$awards, x$sch.wide)
  expect_equal(out[["No n"]][lv], as.numeric(tab[, "No"]))
  expect_equal(out[["Yes n"]][lv], as.numeric(tab[, "Yes"]))
  expect_equal(out[["Total n"]][lv], as.numeric(rowSums(tab)))
  expect_match(attr(out, "note"), .SVY_LONELY_EN, fixed = TRUE)

  # survey's domain option changes nothing here: the stratum is lonely in
  # the design, not only in the domain.
  withr::local_options(survey.adjust.domain.lonely = TRUE)
  run2 <- .svy_collect_warnings(table_categorical_svy(
    d,
    select = awards,
    by = sch.wide,
    proportion_ci = TRUE,
    output = "data.frame"
  ))
  expect_length(.svy_failed_warnings(run2$warnings), 1L)
  expect_equal(run2$value, out, ignore_attr = TRUE)

  # The note says it in the language of the table, without survey's words.
  withr::local_options(spicy.language = "fr")
  note_fr <- attr(
    suppressWarnings(table_categorical_svy(d, select = awards)),
    "note"
  )
  expect_match(note_fr, .SVY_LONELY_FR, fixed = TRUE)
  expect_false(grepl("only one PSU", note_fr, fixed = TRUE))
})

test_that("under the other lonely.psu options the table is survey's, silent", {
  skip_on_cran()
  d <- .svy_lonely_design()
  for (opt in c("remove", "adjust", "average", "certainty")) {
    withr::local_options(
      survey.lonely.psu = opt,
      survey.adjust.domain.lonely = FALSE
    )
    m <- survey::svymean(~awards, d)
    expect_no_warning(
      out <- table_categorical_svy(
        d,
        select = awards,
        proportion_ci = TRUE,
        output = "long"
      )
    )
    expect_equal(out$pct, 100 * as.numeric(stats::coef(m)), tolerance = 1e-12)
    expect_false(anyNA(out[c("pct", "ci_lower", "ci_upper")]))
    expect_false(grepl("A dash marks", attr(out, "note"), fixed = TRUE))
  }
})

test_that("a lonely PSU of a domain only is survey's warning, not a dash", {
  skip_on_cran()
  d <- .svy_domain_lonely_design()
  for (opt in c("fail", "remove", "adjust", "average", "certainty")) {
    withr::local_options(
      survey.lonely.psu = opt,
      survey.adjust.domain.lonely = TRUE
    )
    ref <- .svy_collect_warnings(
      survey::svymean(~awards, subset(d, grp == "B"))
    )
    expect_identical(
      vapply(ref$warnings, conditionMessage, character(1)),
      "Stratum (H) has only one PSU at stage 1"
    )
    run <- .svy_collect_warnings(table_categorical_svy(
      d,
      select = awards,
      by = grp,
      output = "long"
    ))
    out <- run$value
    # survey's own warning reaches the caller; spicy adds none.
    expect_length(.svy_failed_warnings(run$warnings), 0L)
    msgs <- vapply(run$warnings, conditionMessage, character(1))
    expect_gt(length(msgs), 0L)
    expect_true(all(msgs == "Stratum (H) has only one PSU at stage 1"))
    expect_equal(
      out$pct[out$group == "B"],
      100 * as.numeric(stats::coef(ref$value)),
      tolerance = 1e-12
    )
    expect_false(grepl("A dash marks", attr(out, "note"), fixed = TRUE))
  }
})

test_that("survey's own warnings are said once per table, with their count", {
  skip_on_cran()
  d <- .svy_two_domain_lonely_design()
  withr::local_options(
    survey.lonely.psu = "adjust",
    survey.adjust.domain.lonely = TRUE
  )
  # The oracle: survey on the two lonely domains, one warning per variable
  # in each.
  vars <- c("awards", "comp.imp")
  ref <- .svy_domain_warnings(d, vars, survey::svymean)
  expect_identical(
    unname(ref$msg),
    c(
      "Stratum (H) has only one PSU at stage 1",
      "Stratum (M) has only one PSU at stage 1"
    )
  )
  expect_true(all(ref$n > 1L))
  run <- .svy_collect_warnings(table_categorical_svy(
    d,
    select = c(awards, comp.imp),
    by = grp,
    output = "long"
  ))
  out <- run$value
  # One warning per message, in the order survey raised them, each with
  # its count, survey's classes and survey's call.
  ws <- run$warnings
  expect_identical(
    vapply(ws, conditionMessage, character(1)),
    unname(mapply(.svy_counted, ref$msg, ref$n))
  )
  for (w in ws) {
    expect_identical(class(w), c("simpleWarning", "warning", "condition"))
  }
  expect_identical(conditionCall(ws[[1L]]), conditionCall(ref$first))
  # The percentages are survey's.
  for (g in c("B", "C")) {
    for (x in vars) {
      expect_equal(
        out$pct[out$group == g & out$variable == x],
        100 * ref$est[[paste(g, x)]],
        tolerance = 1e-12
      )
    }
  }
  # Raised once, a message is survey's own words.
  one <- .svy_collect_warnings(table_categorical_svy(
    d,
    select = awards,
    by = grp
  ))
  expect_identical(
    vapply(one$warnings, conditionMessage, character(1)),
    unname(ref$msg)
  )
})

test_that("a table with one observed level on a side is not tested, silently", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  d$variables$one <- "x"
  d$variables$const <- factor(rep("k", nrow(d$variables)))
  # The oracle: survey stops on such a table, which has no association
  # to test. spicy does not ask, so nothing reads as a failure of the
  # design.
  expect_error(survey::svychisq(~ stype + one, d))
  expect_error(survey::svychisq(~ const + sch.wide, d))
  p_stype <- survey::svychisq(~ stype + sch.wide, d)$p.value[[1L]]
  expect_no_warning(
    out <- table_categorical_svy(
      d,
      select = stype,
      by = one,
      output = "data.frame"
    )
  )
  expect_true(all(is.na(out$p)))
  expect_false(grepl("A dash marks", attr(out, "note"), fixed = TRUE))
  expect_no_warning(
    out <- table_categorical_svy(
      d,
      select = c(const, stype),
      by = sch.wide,
      output = "data.frame"
    )
  )
  p <- out$p[out$.row_role == "factor_header"]
  expect_true(is.na(p[[1L]]))
  expect_equal(p[[2L]], p_stype, tolerance = 1e-12)
  expect_false(grepl("A dash marks", attr(out, "note"), fixed = TRUE))
})

test_that("the dash sentence sits with the design sentences", {
  skip_on_cran()
  d <- .svy_lonely_design()
  withr::local_options(
    survey.lonely.psu = "fail",
    survey.adjust.domain.lonely = FALSE
  )
  d$variables$awards[2L] <- NA
  note <- attr(
    suppressWarnings(table_categorical_svy(
      d,
      select = awards,
      by = sch.wide,
      drop_na = TRUE,
      deff = "replace"
    )),
    "note"
  )
  pos <- .svy_note_positions(
    note,
    c(
      nb("N = "),
      "Percentages are column percentages.",
      "Design: ",
      .SVY_LONELY_EN,
      "Design effects are computed",
      "Missing values removed",
      "Std. errors"
    )
  )
  expect_true(all(pos > 0L))
  expect_false(is.unsorted(pos))
})

# ---- negative weights and the logistic-regression intervals ---------------

test_that("negative weights withhold the logistic-regression CIs, and say so", {
  skip_on_cran()
  neg <- .svycat_neg_design()
  # The oracle: survey refuses the "logit" and "likelihood" intervals on
  # these weights and gives the "xlogit" one; the percentage is svymean's
  # whatever the interval.
  expect_error(
    survey::svyciprop(~ I(awards == "Yes"), neg, method = "logit")
  )
  expect_error(
    survey::svyciprop(~ I(awards == "Yes"), neg, method = "likelihood")
  )
  pct <- 100 * as.numeric(stats::coef(survey::svymean(~awards, neg)))
  ci_x <- 100 *
    as.numeric(stats::confint(survey::svyciprop(
      ~ I(awards == "Yes"),
      neg,
      method = "xlogit",
      df = survey::degf(neg)
    )))
  sentence <- "Where the weights change sign, the percentage CIs are not defined: their method rests on a logistic regression, which does not allow negative weights."
  for (method in c("logit", "likelihood")) {
    run <- .svy_collect_warnings(table_categorical_svy(
      neg,
      select = awards,
      proportion_ci = TRUE,
      ci_method = method,
      output = "data.frame"
    ))
    out <- run$value
    expect_length(run$warnings, 1L)
    w <- run$warnings[[1L]]
    expect_s3_class(w, "spicy_negative_weights_no_ci")
    expect_s3_class(w, "spicy_undefined_stat")
    expect_match(conditionMessage(w), "\"xlogit\"", fixed = TRUE)
    lv <- out$.row_role == "level"
    expect_equal(out[["%"]][lv], pct, tolerance = 1e-12)
    expect_true(all(is.na(out[["95% CI LL"]][lv])))
    expect_true(all(is.na(out[["95% CI UL"]][lv])))
    note <- attr(out, "note")
    expect_match(note, sentence, fixed = TRUE)
    expect_false(grepl("A dash marks", note, fixed = TRUE))
    pos <- .svy_note_positions(note, c("a negative weight", sentence))
    expect_true(all(pos > 0L))
    expect_false(is.unsorted(pos))
  }
  # A method that accepts negative weights: the intervals are survey's.
  expect_no_warning(
    out <- table_categorical_svy(
      neg,
      select = awards,
      proportion_ci = TRUE,
      ci_method = "xlogit",
      output = "data.frame"
    )
  )
  lv <- out$.row_role == "level"
  expect_equal(
    c(out[["95% CI LL"]][lv][[2L]], out[["95% CI UL"]][lv][[2L]]),
    ci_x,
    tolerance = 1e-10
  )
  expect_false(grepl("Where the weights", attr(out, "note"), fixed = TRUE))
  # In French.
  withr::local_options(spicy.language = "fr")
  note_fr <- attr(
    suppressWarnings(table_categorical_svy(
      neg,
      select = awards,
      proportion_ci = TRUE
    )),
    "note"
  )
  e <- intToUtf8(0xE9L)
  expect_match(
    note_fr,
    paste0(
      "L",
      intToUtf8(0xE0L),
      " o",
      intToUtf8(0xF9L),
      " les poids changent de signe, les IC des pourcentages ne sont pas d",
      e,
      "finis",
      intToUtf8(0xA0L),
      ": leur m",
      e,
      "thode repose sur une r",
      e,
      "gression logistique, qui n'admet pas de poids n",
      e,
      "gatifs."
    ),
    fixed = TRUE
  )
})

# ---- the base of the percentages (`percent_base`) ---------------------------

# apistrat with missing answers: 16 to `awards`, 10 to `comp.imp`, 6 to
# `sch.wide`.
.svycat_pb_data <- function() {
  data(api, package = "survey", envir = environment())
  dat <- apistrat
  dat$awards[seq(5L, 200L, by = 13L)] <- NA
  dat$comp.imp[seq(2L, 200L, by = 20L)] <- NA
  dat$sch.wide[c(3L, 50L, 77L, 120L, 150L, 199L)] <- NA
  dat
}

.svycat_pb_design <- function(dat = .svycat_pb_data()) {
  survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = dat,
    fpc = ~fpc
  )
}

# The interval survey gives a level on the complete cases of `awards`,
# referred to the degrees of freedom of the block, the convention of
# `drop_na = TRUE`. On a calibrated design the cut rows stay at weight
# zero, which the indicator values 0.
.svycat_pb_ci <- function(sub, level, method, df) {
  f <- stats::as.formula(sprintf(
    "~I(!is.na(awards) & awards == \"%s\")",
    level
  ))
  100 *
    as.numeric(stats::confint(suppressWarnings(survey::svyciprop(
      f,
      sub,
      method = method,
      df = df
    ))))
}

test_that("percent_base = \"valid\" estimates the percentages on the observed values", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  des <- .svycat_pb_design()
  sub <- subset(des, !is.na(awards))
  ref <- survey::svymean(~awards, des, na.rm = TRUE, deff = TRUE)
  for (m in c(
    "logit",
    "likelihood",
    "asin",
    "beta",
    "mean",
    "xlogit",
    "wilson"
  )) {
    long <- table_categorical_svy(
      des,
      select = awards,
      proportion_ci = TRUE,
      ci_method = m,
      deff = TRUE,
      output = "long"
    )
    lv <- long$.row_role == "level"
    expect_equal(
      long$pct[lv],
      100 * as.numeric(stats::coef(ref)),
      tolerance = 1e-10
    )
    expect_equal(
      long$deff[lv],
      as.numeric(survey::deff(ref)),
      tolerance = 1e-10
    )
    for (j in which(lv)) {
      expect_equal(
        c(long$ci_lower[[j]], long$ci_upper[[j]]),
        .svycat_pb_ci(sub, long$level[[j]], m, survey::degf(des)),
        tolerance = 1e-10,
        info = paste(m, long$level[[j]])
      )
    }
    # The `(Missing)` row: its count, and nothing estimated.
    miss <- long[long$.row_role == "missing", ]
    expect_identical(miss$n, 16L)
    expect_true(all(is.na(unlist(miss[c(
      "pct",
      "ci_lower",
      "ci_upper",
      "deff"
    )]))))
  }
  # "total": every row in the base, the numbers of 0.14.1.
  tot <- table_categorical_svy(
    des,
    select = awards,
    percent_base = "total",
    output = "long"
  )
  all_rows <- stats::update(des, awards_na = addNA(awards))
  expect_equal(
    tot$pct,
    100 * as.numeric(stats::coef(survey::svymean(~awards_na, all_rows))),
    tolerance = 1e-10
  )
  expect_identical(tot$n, long$n)
  # `drop_na = TRUE` takes the missing values out of both bases already,
  # and gives the levels of "valid".
  dropped <- table_categorical_svy(
    des,
    select = awards,
    drop_na = TRUE,
    proportion_ci = TRUE,
    ci_method = "wilson",
    deff = TRUE,
    output = "long"
  )
  expect_equal(
    dropped$pct,
    table_categorical_svy(
      des,
      select = awards,
      drop_na = TRUE,
      percent_base = "total",
      output = "long"
    )$pct
  )
  # `long` is the last table of the loop, "wilson".
  for (k in c("pct", "ci_lower", "ci_upper", "deff")) {
    expect_equal(dropped[[k]], long[[k]][lv], info = k)
  }
  # Each variable has its own base.
  two <- table_categorical_svy(
    des,
    select = c(awards, comp.imp),
    output = "long"
  )
  ci <- two[two$variable == "comp.imp" & two$.row_role == "level", ]
  expect_equal(
    ci$pct,
    100 *
      as.numeric(stats::coef(survey::svymean(~comp.imp, des, na.rm = TRUE))),
    tolerance = 1e-10
  )
})

test_that("the `(Missing)` row is blank where its count stands, on every output", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  des <- .svycat_pb_design()
  x <- table_categorical_svy(
    des,
    select = awards,
    proportion_ci = TRUE,
    deff = TRUE
  )
  disp <- attr(x, "display_df")
  miss <- disp$Variable == "  (Missing)"
  expect_identical(disp$n[miss], "16")
  for (k in c("%", "% CI lower", "% CI upper", "DEff")) {
    expect_identical(disp[[k]][miss], "", info = k)
  }
  s <- as_structured(x)
  at <- s$body$.row_role == "missing"
  expect_true(is.na(s$body[["%"]][at]))
  expect_false(identical(s$cell_status[["%"]][at], "undefined"))
  df <- as.data.frame(x)
  expect_true(is.na(df[["%"]][df$.row_role == "missing"]))
  expect_identical(df$n[df$.row_role == "missing"], 16)
  td <- broom::tidy(x)
  expect_true(all(is.na(unlist(td[
    td$.row_role == "missing",
    c("proportion", "conf.low", "conf.high", "deff")
  ]))))
  # The base is recorded on every machine output, as in
  # `table_categorical()`.
  for (o in list(
    x,
    df,
    table_categorical_svy(des, select = awards, output = "long")
  )) {
    expect_identical(attr(o, "percent_base"), "valid")
  }
  expect_identical(
    attr(
      table_categorical_svy(des, select = awards, percent_base = "t"),
      "percent_base"
    ),
    "total"
  )
  expect_error(
    table_categorical_svy(des, select = awards, percent_base = "observed"),
    class = "spicy_invalid_input"
  )
  # The base takes no sentence: the table shows it.
  expect_identical(
    attr(x, "note"),
    attr(
      table_categorical_svy(
        des,
        select = awards,
        proportion_ci = TRUE,
        deff = TRUE,
        percent_base = "total"
      ),
      "note"
    )
  )
  # Under "total", the row keeps its estimates.
  disp_t <- attr(
    table_categorical_svy(des, select = awards, percent_base = "total"),
    "display_df"
  )
  expect_identical(disp_t[["%"]][miss], "6.3")
  # `inline()` says why the cell is empty.
  err <- tryCatch(inline(x, awards, "(Missing)", "pct"), error = identity)
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "exclude missing values", fixed = TRUE)
  expect_identical(inline(x, awards, "(Missing)", "n"), "16")
})

test_that("under `by`, the base is the observed values of each domain", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  des <- .svycat_pb_design()
  long <- table_categorical_svy(
    des,
    select = awards,
    by = sch.wide,
    proportion_ci = TRUE,
    deff = TRUE,
    output = "long"
  )
  tot <- table_categorical_svy(
    des,
    select = awards,
    by = sch.wide,
    percent_base = "total",
    output = "long"
  )
  domains <- list(
    No = subset(des, sch.wide == "No"),
    Yes = subset(des, sch.wide == "Yes"),
    "(Missing)" = subset(des, is.na(sch.wide)),
    Total = des
  )
  for (g in names(domains)) {
    lv <- long$group == g & long$.row_role == "level"
    expect_equal(
      long$pct[lv],
      100 *
        as.numeric(stats::coef(survey::svymean(
          ~awards,
          domains[[g]],
          na.rm = TRUE
        ))),
      tolerance = 1e-10,
      info = g
    )
    expect_true(is.na(long$pct[long$group == g & long$.row_role == "missing"]))
  }
  # A domain strictly inside 0 and 100: its intervals and design effects.
  dom <- domains$Yes
  lv <- which(long$group == "Yes" & long$.row_role == "level")
  ref <- survey::svymean(~awards, dom, na.rm = TRUE, deff = TRUE)
  expect_equal(long$deff[lv], as.numeric(survey::deff(ref)), tolerance = 1e-10)
  for (j in lv) {
    expect_equal(
      c(long$ci_lower[[j]], long$ci_upper[[j]]),
      .svycat_pb_ci(
        subset(dom, !is.na(awards)),
        long$level[[j]],
        "logit",
        survey::degf(dom)
      ),
      tolerance = 1e-10
    )
  }
  expect_identical(long$n, tot$n)
  # The test runs on the complete cases under both bases.
  expect_identical(long$p.value, tot$p.value)
  expect_equal(
    unique(long$p.value),
    survey::svychisq(
      ~ awards + sch.wide,
      subset(des, !is.na(awards) & !is.na(sch.wide))
    )$p.value[[1L]],
    tolerance = 1e-10
  )
  # The `(Missing)` row: a count in every block, no percentage.
  disp <- attr(
    table_categorical_svy(des, select = awards, by = sch.wide),
    "display_df"
  )
  miss <- disp$Variable == "  (Missing)"
  for (g in names(domains)) {
    expect_identical(disp[[paste(g, "%")]][miss], "", info = g)
    expect_true(nzchar(disp[[paste(g, "n")]][miss]), info = g)
  }
})

test_that("percent_base = \"valid\" follows survey on every kind of design", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  des <- .svycat_pb_design()
  set.seed(7)
  designs <- list(
    replicate = survey::as.svrepdesign(
      des,
      type = "bootstrap",
      replicates = 50
    ),
    poststratified = survey::postStratify(
      des,
      ~stype,
      data.frame(stype = c("E", "H", "M"), Freq = c(4421, 755, 1018))
    ),
    calibrated = survey::calibrate(
      des,
      ~stype,
      pop = c(`(Intercept)` = 6194, stypeH = 755, stypeM = 1018)
    )
  )
  for (k in names(designs)) {
    d <- designs[[k]]
    long <- table_categorical_svy(
      d,
      select = awards,
      proportion_ci = TRUE,
      deff = TRUE,
      output = "long"
    )
    lv <- which(long$.row_role == "level")
    ref <- survey::svymean(~awards, d, na.rm = TRUE, deff = TRUE)
    expect_equal(
      long$pct[lv],
      100 * as.numeric(stats::coef(ref)),
      tolerance = 1e-10,
      info = k
    )
    expect_equal(
      long$deff[lv],
      as.numeric(survey::deff(ref)),
      tolerance = 1e-10,
      info = k
    )
    for (j in lv) {
      expect_equal(
        c(long$ci_lower[[j]], long$ci_upper[[j]]),
        .svycat_pb_ci(
          subset(d, !is.na(awards)),
          long$level[[j]],
          "logit",
          survey::degf(d)
        ),
        tolerance = 1e-10,
        info = paste(k, long$level[[j]])
      )
    }
    expect_true(is.na(long$pct[long$.row_role == "missing"]), info = k)
  }
})

test_that("percent_base = \"valid\" at the edges: zero weights, empty and single levels", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  dat <- .svycat_pb_data()
  # Rows of zero weight are out of the sample, missing or not.
  zw <- dat
  zw$pw[1:10] <- 0
  dz <- survey::svydesign(id = ~1, strata = ~stype, weights = ~pw, data = zw)
  long <- table_categorical_svy(dz, select = awards, output = "long")
  expect_equal(
    long$pct[long$.row_role == "level"],
    100 * as.numeric(stats::coef(survey::svymean(~awards, dz, na.rm = TRUE))),
    tolerance = 1e-10
  )
  expect_identical(
    long$n[long$.row_role == "missing"],
    sum(is.na(zw$awards) & zw$pw != 0)
  )
  # A declared level nobody chose: 0, and the exact interval on the count
  # of observed values, the base.
  em <- dat
  em$awards <- factor(em$awards, levels = c("No", "Maybe", "Yes"))
  n_obs <- sum(!is.na(em$awards))
  long <- table_categorical_svy(
    .svycat_pb_design(em),
    select = awards,
    factor_levels = "all",
    proportion_ci = TRUE,
    output = "long"
  )
  maybe <- long[long$level == "Maybe", ]
  expect_identical(maybe$pct, 0)
  expect_equal(
    c(maybe$ci_lower, maybe$ci_upper),
    .svycat_exact(n_obs)[c(2L, 4L)],
    tolerance = 1e-10
  )
  # One observed level: 100 by arithmetic, the exact interval on the
  # count of observed values, no design effect; the `(Missing)` row blank.
  one <- dat
  one$only <- factor(ifelse(is.na(one$awards), NA, "only"))
  x <- table_categorical_svy(
    .svycat_pb_design(one),
    select = only,
    proportion_ci = TRUE,
    deff = TRUE
  )
  lv <- x$.row_role == "level"
  expect_identical(x[["%"]][lv], 100)
  expect_equal(
    c(x[["% CI lower"]][lv], x[["% CI upper"]][lv]),
    .svycat_exact(n_obs)[c(1L, 3L)],
    tolerance = 1e-10
  )
  expect_true(is.na(x$DEff[lv]))
  disp <- attr(x, "display_df")
  expect_identical(disp[["%"]][disp$Variable == "  (Missing)"], "")
  # A column with no observed value has no base: the dash on its levels,
  # the blank on its `(Missing)` row.
  nb <- dat
  nb$awards[is.na(nb$sch.wide)] <- NA
  disp <- attr(
    table_categorical_svy(
      .svycat_pb_design(nb),
      select = awards,
      by = sch.wide
    ),
    "display_df"
  )
  lv <- disp$Variable %in% c("  No", "  Yes")
  expect_identical(
    disp[["(Missing) %"]][lv],
    rep(spicy_str("cell_undefined"), 2L)
  )
  at <- disp$Variable == "  (Missing)"
  expect_identical(disp[["(Missing) %"]][at], "")
  expect_identical(disp[["(Missing) n"]][at], "6")
  # A `(Missing)` row that `levels_keep` hides still leaves its values out
  # of the base.
  des <- .svycat_pb_design()
  kept <- table_categorical_svy(
    des,
    select = awards,
    levels_keep = "Yes",
    output = "long"
  )
  expect_equal(
    kept$pct,
    100 *
      as.numeric(stats::coef(survey::svymean(~awards, des, na.rm = TRUE)))[[
        2L
      ]],
    tolerance = 1e-10
  )
})

test_that("glance() counts the rows with an observed value apart", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  skip_if_not_installed("broom")
  dat <- .svycat_pb_data()
  dat$pw[1:4] <- 0
  des <- survey::svydesign(id = ~1, strata = ~stype, weights = ~pw, data = dat)
  w <- stats::weights(des)
  obs <- !is.na(dat$awards)
  rows <- w != 0
  # `nobs` and `weighted_nobs` count the `(Missing)` row whatever the base,
  # `nobs_valid` and `weighted_nobs_valid` the observed values only. Under
  # `by`, the column of missing `by` values counts in both.
  tab <- list(
    function(pb) {
      table_categorical_svy(des, c(awards, stype), percent_base = pb)
    },
    function(pb) {
      table_categorical_svy(
        des,
        c(awards, stype),
        by = sch.wide,
        percent_base = pb
      )
    }
  )
  for (pb in c("valid", "total")) {
    for (f in tab) {
      g <- broom::glance(suppressWarnings(f(pb)))
      expect_equal(g$nobs, rep(sum(rows), 2L))
      expect_equal(g$nobs_valid, c(sum(rows & obs), sum(rows)))
      expect_equal(g$weighted_nobs, rep(sum(w), 2L), tolerance = 1e-12)
      expect_equal(
        g$weighted_nobs_valid,
        c(sum(w[obs]), sum(w)),
        tolerance = 1e-12
      )
    }
  }
  # Under `drop_na = TRUE`, the counts of `nobs` and `weighted_nobs`.
  g <- broom::glance(table_categorical_svy(des, awards, drop_na = TRUE))
  expect_identical(g$nobs_valid, g$nobs)
  expect_equal(g$nobs, sum(rows & obs))
  expect_equal(g$weighted_nobs_valid, g$weighted_nobs, tolerance = 1e-12)
  expect_identical(
    names(g)[grepl("nobs", names(g))],
    c("nobs", "nobs_valid", "weighted_nobs", "weighted_nobs_valid")
  )
})

test_that("glance() counts are the bases of the estimates, whatever `levels_keep`", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  skip_if_not_installed("broom")
  dat <- .svycat_pb_data()
  dat$pw[1:4] <- 0
  des <- survey::svydesign(id = ~1, strata = ~stype, weights = ~pw, data = dat)
  w <- stats::weights(des)
  obs <- !is.na(dat$awards)
  tab <- function(by, ...) {
    if (by) {
      table_categorical_svy(des, awards, by = sch.wide, ...)
    } else {
      table_categorical_svy(des, awards, ...)
    }
  }
  for (keep in list(NULL, "Yes", "(Missing)", c("Yes", "(Missing)"))) {
    for (dn in c(FALSE, TRUE)) {
      # The row of missing values is no level under `drop_na = TRUE`.
      if (dn && "(Missing)" %in% keep) {
        next
      }
      for (pb in c("valid", "total")) {
        for (by in c(FALSE, TRUE)) {
          info <- paste(c(keep, dn, pb, by), collapse = " ")
          tbl <- suppressWarnings(tab(
            by,
            drop_na = dn,
            percent_base = pb,
            levels_keep = keep
          ))
          g <- broom::glance(tbl)
          rows <- w != 0 & (!dn | (obs & (!by | !is.na(dat$sch.wide))))
          expect_equal(g$nobs, sum(rows), info = info)
          expect_equal(g$nobs_valid, sum(rows & obs), info = info)
          expect_equal(g$weighted_nobs, sum(w[rows]), tolerance = 1e-12)
          expect_equal(g$weighted_nobs_valid, sum(w[rows & obs]))
          # Each row shown: its estimated total over the base is its
          # estimated proportion, on the margin under `by`; the row of
          # missing values has one under "total" only.
          td <- broom::tidy(tbl)
          role <- if (pb == "total") c("level", "missing") else "level"
          td <- td[td$.row_role %in% role & (!by | td$total), ]
          tot <- c(
            stats::coef(survey::svytotal(
              ~awards,
              subset(des, rows),
              na.rm = TRUE
            )),
            `awards(Missing)` = sum(w[rows & !obs])
          )
          base <- if (pb == "valid") g$weighted_nobs_valid else g$weighted_nobs
          expect_equal(
            td$proportion,
            unname(tot[paste0("awards", td$level)])[seq_len(nrow(td))] / base,
            tolerance = 1e-10,
            info = info
          )
        }
      }
    }
  }
  # survey's own proportion on the observed values, under "valid".
  td <- broom::tidy(table_categorical_svy(des, awards, levels_keep = "Yes"))
  expect_equal(
    td$proportion[td$level == "Yes"],
    unname(stats::coef(survey::svymean(~awards, des, na.rm = TRUE))[[
      "awardsYes"
    ]]),
    tolerance = 1e-10
  )
})

# ---- a calibrated design with missing values -------------------------------

test_that("a calibrated design with missing values keeps its percentage CIs", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  data(api, package = "survey", envir = environment())
  d <- apiclus1
  set.seed(11)
  d$awards[sample(nrow(d), 9)] <- NA
  cal <- survey::calibrate(
    survey::svydesign(id = ~dnum, weights = ~pw, data = d, fpc = ~fpc),
    ~stype,
    pop = c(`(Intercept)` = 6194, stypeH = 755, stypeM = 1018)
  )
  # On a calibrated design `[` keeps the rows of a missing answer at weight
  # zero, and survey stops on their NA. The oracle values them 0, survey's
  # own convention in `svymean(na.rm = TRUE)`.
  expect_error(
    survey::svyciprop(~ I(awards == "Yes"), subset(cal, !is.na(awards)))
  )
  oracle <- function(sub, dom, level, method) {
    f <- stats::as.formula(sprintf(
      "~I(!is.na(awards) & awards == \"%s\")",
      level
    ))
    100 *
      as.numeric(stats::confint(suppressWarnings(survey::svyciprop(
        f,
        sub,
        method = method,
        df = survey::degf(dom)
      ))))
  }
  methods <- c(
    "logit",
    "likelihood",
    "mean",
    "beta",
    "xlogit",
    "asin",
    "wilson"
  )
  sub <- subset(cal, !is.na(awards))
  pct <- 100 *
    as.numeric(stats::coef(survey::svymean(~awards, sub, na.rm = TRUE)))
  for (m in methods) {
    expect_no_warning(
      out <- table_categorical_svy(
        cal,
        select = awards,
        drop_na = TRUE,
        proportion_ci = TRUE,
        ci_method = m,
        output = "data.frame"
      )
    )
    lv <- which(out$.row_role == "level")
    expect_equal(out[["%"]][lv], pct, tolerance = 1e-12, info = m)
    for (j in lv) {
      expect_equal(
        c(out[["95% CI LL"]][[j]], out[["95% CI UL"]][[j]]),
        oracle(sub, cal, out$level[[j]], m),
        tolerance = 1e-10,
        info = paste(m, out$level[[j]])
      )
    }
    expect_false(grepl("A dash marks", attr(out, "note"), fixed = TRUE))
  }
  # With `by`, on each domain.
  for (m in methods) {
    expect_no_warning(
      out <- table_categorical_svy(
        cal,
        select = awards,
        by = stype,
        drop_na = TRUE,
        proportion_ci = TRUE,
        ci_method = m,
        output = "data.frame"
      )
    )
    lv <- which(out$.row_role == "level")
    for (g in c("E", "H", "M")) {
      dom <- subset(cal, stype == g)
      sub_g <- subset(cal, stype == g & !is.na(awards))
      expect_equal(
        out[[paste(g, "%")]][lv],
        100 *
          as.numeric(stats::coef(survey::svymean(
            ~awards,
            sub_g,
            na.rm = TRUE
          ))),
        tolerance = 1e-12,
        info = paste(m, g)
      )
      for (j in lv) {
        expect_equal(
          c(
            out[[paste(g, "95% CI LL")]][[j]],
            out[[paste(g, "95% CI UL")]][[j]]
          ),
          oracle(sub_g, dom, out$level[[j]], m),
          tolerance = 1e-10,
          info = paste(m, g, out$level[[j]])
        )
      }
    }
    expect_false(grepl("A dash marks", attr(out, "note"), fixed = TRUE))
  }
})

test_that("the console heads the domains of `by` above their columns", {
  skip_on_cran()
  d <- .svycat_design("clus1")
  x <- table_categorical_svy(
    d,
    select = stype,
    by = sch.wide,
    proportion_ci = TRUE,
    deff = TRUE
  )
  out <- withr::with_options(list(width = 200), capture.output(print(x)))
  at <- grep("^ Variable ", out)
  expect_match(out[[at - 2L]], "^ +No +Yes +Total +$")
  expect_match(
    out[[at]],
    "\u2502 +n +% +95% CI LL +95% CI UL +DEff +n +% +95% CI LL "
  )
  expect_false(any(grepl("No n", out, fixed = TRUE)))
  expect_true(all(
    c("No n", "No %", "No 95% CI LL", "No DEff") %in% names(as.data.frame(x))
  ))
  # A one-way table puts its interval bounds under their coverage, as the
  # rich engines do.
  one <- table_categorical_svy(d, select = stype, proportion_ci = TRUE)
  out <- withr::with_options(list(width = 200), capture.output(print(one)))
  at <- grep("^ Variable ", out)
  expect_match(out[[at - 2L]], "^ +95% CI +$")
  expect_match(out[[at]], "\u2502 +n +% +LL +UL +$")
  expect_true(all(
    c("95% CI LL", "95% CI UL") %in% names(as.data.frame(one))
  ))
  # A narrow console keeps each domain whole.
  narrow <- withr::with_options(list(width = 60), capture.output(print(x)))
  at <- grep("^ Variable ", narrow)
  expect_identical(trimws(narrow[at - 2L]), c("No", "Yes", "Total"))
})

test_that("glance() returns the SMD of the table", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("broom")
  e <- new.env()
  utils::data("api", package = "survey", envir = e)
  d <- survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = e$apistrat
  )
  tab <- function(...) {
    table_categorical_svy(d, select = c(sch.wide, stype), by = both, ...)
  }
  long <- tab(smd = TRUE, output = "long")
  long <- long[!duplicated(long$variable), ]
  gl <- broom::glance(tab(smd = TRUE))
  expect_false(anyNA(gl$smd_value))
  expect_equal(gl$smd_value, long$smd_value)
  expect_identical(gl$smd_type, long$smd_type)
  # The columns stay without `smd = TRUE`, empty.
  gl <- broom::glance(tab())
  expect_identical(gl$smd_type, rep(NA_character_, 2L))
  expect_identical(gl$smd_value, rep(NA_real_, 2L))
})
