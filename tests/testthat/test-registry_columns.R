# The columns `columns`, `ci_method`, `standardized` and `nested` of the
# registry are the contract of each class: on the fixtures of
# helper-class-fixtures.R and the variants below, a value is accepted, and
# its column gets a value, if and only if the cell of the class lists it
# and the fit meets the condition of its parenthesis. Any other value is
# refused by a classed error or leaves its cells empty with a classed
# warning.

# ---- The fits --------------------------------------------------------------

# The variants a condition needs and helper-class-fixtures.R does not have.
rc_variants <- list(
  lmerTest = .cf(
    "lmerMod",
    function(d) lmerTest::lmer(y ~ x + (1 | g), d),
    "lmerTest",
    "g"
  ),
  glmmTMB_logit = .cf(
    "glmmTMB",
    function(d) glmmTMB::glmmTMB(yb ~ x + (1 | g), d, family = binomial),
    "glmmTMB",
    "g"
  ),
  gee_logit = .cf(
    "geeglm",
    function(d) geepack::geeglm(yb ~ x, binomial, d, id = id),
    "geepack"
  ),
  brglm_ml_logit = .cf(
    "brglmFit",
    function(d) {
      glm(yb ~ x, binomial, d, method = brglm2::brglmFit, type = "ML")
    },
    "brglm2"
  ),
  glmrob_by = .cf(
    "glmrob",
    function(d) robustbase::glmrob(yb ~ x, binomial, d, method = "BY"),
    "robustbase"
  ),
  lme_ml = .cf(
    "lme",
    function(d) nlme::lme(y ~ x, random = ~ 1 | g, data = d, method = "ML"),
    "nlme",
    "g"
  ),
  gls_ml = .cf(
    "gls",
    function(d) nlme::gls(y ~ x, data = d, method = "ML"),
    "nlme"
  ),
  mmrm_ml = .cf(
    "mmrm",
    function(d) {
      mmrm::mmrm(y ~ x + cs(visit | subj), .cf_mmrm_data(d), reml = FALSE)
    },
    c(mmrm = "0.3.18"),
    NULL
  ),
  nls_plinear = .cf("nls", function(d) {
    nls(ynl ~ exp(-b * xnl), d, start = list(b = 0.4), algorithm = "plinear")
  }),
  coxph_entry = .cf(
    "coxph",
    function(d) {
      d$t0 <- 0
      survival::coxph(survival::Surv(t0, time, status) ~ x, d)
    },
    "survival"
  ),
  heckit = .cf(
    "selection",
    function(d) sampleSelection::heckit(sel ~ z, ysel ~ x, data = d),
    "sampleSelection"
  )
)
rc_fixtures <- c(.CLASS_FIXTURES, rc_variants)
rc_first <- names(rc_fixtures)[
  !duplicated(vapply(rc_fixtures, `[[`, "", "class"))
]

rc_cache <- new.env(parent = emptyenv())
rc_fit <- function(id) {
  if (id %in% names(.CLASS_FIXTURES)) {
    return(.class_fixture(id))
  }
  fx <- rc_variants[[id]]
  for (p in if (is.null(names(fx$pkgs))) fx$pkgs else names(fx$pkgs)) {
    skip_if_not_installed(p)
  }
  if (is.null(rc_cache[[id]])) {
    rc_cache[[id]] <- suppressWarnings(suppressMessages(
      fx$fit(.class_fixture_data())
    ))
  }
  rc_cache[[id]]
}

# The same model with one more predictor: the VIF needs two, and
# `nested = TRUE` a larger model. The formula of the fixture gets `+ z`
# (`+ w` when it has a smooth of z), or the class has a fit of its own.
rc_larger_own <- list(
  nls = function(d) {
    nls(
      ynl ~ a * exp(-b * xnl) + c,
      d,
      start = list(a = 3, b = 0.4, c = 0)
    )
  },
  nls_plinear = function(d) {
    nls(
      ynl ~ cbind(exp(-b * xnl), 1),
      d,
      start = list(b = 0.4),
      algorithm = "plinear"
    )
  },
  ivreg = function(d) ivreg::ivreg(yiv ~ xen + z | inst + z, data = d),
  ivreg_AER = function(d) AER::ivreg(yiv ~ xen + z | inst + z, data = d),
  rivreg = function(d) {
    ivreg::ivreg(yiv ~ xen + z | inst + z, data = d, method = "M")
  },
  iv_robust = function(d) {
    estimatr::iv_robust(yiv ~ xen + z | inst + z, data = d)
  },
  feols_iv = function(d) fixest::feols(yiv ~ z | xen ~ inst, d),
  plm_iv = function(d) {
    plm::plm(
      yiv ~ xen + z | inst + z,
      .plm_fixture_data(d),
      model = "within"
    )
  },
  flac = function(d) do.call(logistf::flac, list(yb ~ x + z, data = d)),
  selection = function(d) {
    sampleSelection::selection(sel ~ z, ysel ~ x + w, data = d)
  },
  # The nominal fixture already has z on the thresholds.
  clm_nominal = function(d) {
    ordinal::clm(ord ~ x + w, nominal = ~z, data = d)
  },
  mlogit = function(d) {
    e <- environment()
    utils::data("Fishing", package = "mlogit", envir = e)
    fd <- mlogit::mlogit.data(
      e$Fishing,
      varying = 2:9,
      shape = "wide",
      choice = "mode"
    )
    mlogit::mlogit(mode ~ price + catch | income, data = fd)
  }
)
rc_larger <- function(id) {
  key <- paste0(id, "+")
  if (is.null(rc_cache[[key]])) {
    f <- rc_larger_own[[id]]
    if (is.null(f)) {
      f <- rc_fixtures[[id]]$fit
      src <- paste(deparse(f), collapse = "\n")
      add <- if (grepl("s(z)", src, fixed = TRUE)) "w" else "z"
      new <- gsub("~ x\\b", paste("~ x +", add), src)
      stopifnot(!identical(new, src))
      f <- eval(parse(text = new), environment(f))
    }
    rc_cache[[key]] <- suppressWarnings(suppressMessages(
      f(.class_fixture_data())
    ))
  }
  rc_cache[[key]]
}

# ---- The conditions --------------------------------------------------------

# The predicate of each parenthesis of the four columns, on a fit under
# the default `vcov`. A condition on `vcov` is FALSE there, and has its
# own test below.
rc_binomial <- function(fit) identical(stats::family(fit)$family, "binomial")
rc_dispersion <- function(fit) {
  !stats::family(fit)$family %in% c("binomial", "poisson") &&
    !inherits(fit$family, "extended.family")
}
rc_iv_bare <- function(fit) {
  .fixest_is_iv_second_stage(fit) &&
    length(fit$iv_endo_names) >=
      length(setdiff(names(coef(fit)), "(Intercept)"))
}
rc_no_entry <- function(fit) {
  y <- fit$y %||% stats::model.frame(fit)[[1L]]
  identical(attr(y, "type"), "right")
}
rc_is_ml <- function(fit) {
  if (inherits(fit, "brglmFit")) {
    !.is_bias_reduced(fit)
  } else if (inherits(fit, "selection")) {
    identical(fit$method, "ml")
  } else if (inherits(fit, "glmmTMB")) {
    !isTRUE(fit$modelInfo$REML)
  } else if (inherits(fit, "mmrm")) {
    !isTRUE(fit$reml)
  } else {
    identical(fit$method, "ML")
  }
}
rc_conditions <- list(
  "binomial" = rc_binomial,
  "estimated dispersion" = rc_dispersion,
  "estimated dispersion, maximum likelihood" = function(fit) {
    rc_is_ml(fit) && rc_dispersion(fit)
  },
  "fixed dispersion" = function(fit) !rc_dispersion(fit),
  "estimated dispersion, or vcov CR0 to CR3" = rc_dispersion,
  "vcov CR0 to CR3" = function(fit) FALSE,
  "vcov kenward-roger" = function(fit) FALSE,
  "vcov other than rank" = function(fit) TRUE,
  "vcov other than bootstrap or rank" = function(fit) TRUE,
  "lmerTest fit, or vcov CR0 to CR3 or kenward-roger" = function(fit) {
    inherits(fit, "lmerModLmerTest")
  },
  "profile tests" = function(fit) all(fit$method.ci != "Wald"),
  "not a two-step fit, a treatment-effects model or an outcome in intervals" = function(
    fit
  ) {
    identical(as.character(fit$tobitType), "2") &&
      identical(fit$method, "ml") &&
      !identical(fit$outcomeVar, "interval")
  },
  "not the BY and WBY methods" = function(fit) {
    !fit$method %in% c("BY", "WBY")
  },
  "not the plinear algorithm" = function(fit) {
    fit$call$algorithm != "plinear"
  },
  "feols" = function(fit) is.null(fit$family),
  "feols, not IV without exogenous regressor" = function(fit) {
    is.null(fit$family) && !rc_iv_bare(fit)
  },
  "not a GLM with fixed effects, nor an IV fit without exogenous regressor" = function(
    fit
  ) {
    !rc_iv_bare(fit) &&
      !(identical(fit$method_type, "feglm") && .fixest_has_fe(fit)) &&
      !(fit$method %in% c("fepois", "fenegbin", "feglm") && .fixest_has_fe(fit))
  },
  "not random, not IV" = function(fit) {
    !identical(.plm_model(fit), "random") && !.plm_is_iv(fit)
  },
  "not IV" = function(fit) !.plm_is_iv(fit),
  "not the ordinal family" = function(fit) !.glmmTMB_is_ordinal(fit),
  "not the ordinal family or a REML fit" = function(fit) {
    !.glmmTMB_is_ordinal(fit) && rc_is_ml(fit)
  },
  "right-censored without entry time" = rc_no_entry,
  "multinomial logit alone" = function(fit) {
    sum(fit$npar) == fit$npar[["covariates"]]
  },
  "no strata" = function(fit) length(fit$scale) == 1L,
  "maximum likelihood" = rc_is_ml,
  "family with a log-likelihood" = function(fit) {
    has_usable_loglik(.as_vglm_view(fit))
  },
  "family with the table of its model" = function(fit) {
    fit@family@vfamily[1L] != "uninormal"
  },
  "maximum likelihood, or the same fixed effects" = rc_is_ml,
  "model-based variance, by maximum likelihood or with the same fixed effects" = function(
    fit
  ) {
    rc_is_ml(fit) && !.mmrm_is_empirical(fit)
  },
  "fixed-effects fit" = function(fit) {
    scope <- if (inherits(fit, "brmsfit")) {
      .brms_beta_scope
    } else {
      .stan_beta_scope
    }
    identical(scope(fit), "ok")
  },
  "replaced by refit" = function(fit) TRUE,
  "replaced by refit, not the ordinal family" = function(fit) {
    !.glmmTMB_is_ordinal(fit)
  }
)

# The conditions of `nested` that leave the change rows empty, on the pair:
# TRUE when it gets a test.
rc_pair_conditions <- list(
  "change rows empty when the effective df grow by less than 1" = function(
    fit,
    large
  ) {
    lrt_admissible(1, loglik_df_increase(fit, large))
  },
  "change rows empty for an IV fit without a robust variance" = function(
    fit,
    large
  ) {
    !.fixest_is_iv_second_stage(large) || nested_own_robust_vcov(large)
  }
)

# The tokens of a cell that hold for `fit`.
rc_holds <- function(cell, fit) {
  cond <- .reg_cell_conditions(cell)
  ok <- vapply(
    cond,
    function(k) is.na(k) || isTRUE(rc_conditions[[k]](fit)),
    logical(1)
  )
  setdiff(names(cond)[ok], "-")
}

# ---- What a call gives -----------------------------------------------------

# "value" when the columns the call adds to those of `base` hold a number,
# "refused" for a classed error, "empty" for blank columns announced by a
# classed warning, "silent" for blank columns without one.
rc_keys <- c("variable", "label", "level", ".row_role")
rc_outcome <- function(models, args, base = character()) {
  warned <- character()
  res <- tryCatch(
    withCallingHandlers(
      suppressMessages(do.call(
        table_regression,
        c(list(models, output = "data.frame"), args)
      )),
      warning = function(w) {
        if (inherits(w, "spicy_warning")) {
          warned <<- c(warned, class(w))
        }
        invokeRestart("muffleWarning")
      }
    ),
    spicy_error = function(e) e
  )
  if (inherits(res, "spicy_error")) {
    return(list(is = "refused", msg = conditionMessage(res)))
  }
  new <- setdiff(names(res), c(rc_keys, base))
  filled <- vapply(res[new], function(v) any(is.finite(v)), logical(1))
  list(
    is = if (any(filled)) {
      "value"
    } else if (length(warned)) {
      "empty"
    } else {
      "silent"
    },
    data = res,
    warned = warned,
    new = new
  )
}

# The argument each token goes with.
rc_with <- function(token, bayes) {
  c(
    if (token == "beta") {
      list(standardized = if (bayes) "posthoc" else "refit")
    },
    if (token == "p_adj") list(p_adjust = "holm"),
    if (startsWith(token, "rmst")) list(tau = 0.5, boot_n = 20L),
    if (startsWith(token, "risk_diff")) list(at_time = 0.5, boot_n = 20L)
  )
}

# The estimand columns of a svycoxph refit it once per primary sampling
# unit, `boot_n` times at most: 20 clusters, not the 240 rows of the fixture.
rc_svycoxph_clusters <- function() {
  d <- .class_fixture_data()
  d$block <- rep(1:20, each = 12)
  survey::svycoxph(
    survival::Surv(time, status) ~ x,
    design = survey::svydesign(id = ~block, weights = ~w, data = d)
  )
}

rc_is_bayes <- function(id) isTRUE(rc_fixtures[[id]]$stan)
rc_row <- function(id) {
  reg <- table_regression_models()
  as.list(reg[reg$class == rc_fixtures[[id]]$class, ])
}

# ---- The cells -------------------------------------------------------------

test_that("the cells of the four columns parse to known values", {
  skip_on_cran()
  reg <- table_regression_models()
  atomic <- .regression_tokens$show_columns_atomic
  expect_true(all(.REG_COLUMNS_BASE %in% atomic))
  expect_true(all(.REG_COLUMNS_INPUT %in% atomic))
  # Every token of the vocabulary is common, set by the table, or of a
  # theme, and of one of them only.
  expect_setequal(
    c(.REG_COLUMNS_BASE, .REG_COLUMNS_INPUT, unlist(.REG_COLUMN_THEMES)),
    atomic
  )
  expect_length(
    c(.REG_COLUMNS_BASE, .REG_COLUMNS_INPUT, unlist(.REG_COLUMN_THEMES)),
    length(atomic)
  )
  conds <- character()
  for (i in seq_len(nrow(reg))) {
    cl <- reg$class[i]
    toks <- .reg_cell_tokens(reg$columns[i])
    expect_false(anyDuplicated(toks) > 0L, label = cl)
    expect_true(all(toks %in% unlist(.REG_COLUMN_THEMES)), label = cl)
    expect_true(
      all(
        .reg_cell_tokens(reg$ci_method[i]) %in%
          c("wald", "profile", "boot_percentile", "hdi")
      ),
      label = cl
    )
    expect_true(
      all(
        .reg_cell_tokens(reg$standardized[i]) %in%
          c("-", setdiff(eval(formals(table_regression)$standardized), "none"))
      ),
      label = cl
    )
    expect_true(.reg_cell_tokens(reg$nested[i]) %in% c("yes", "-"), label = cl)
    conds <- c(
      conds,
      .reg_cell_conditions(reg$columns[i]),
      .reg_cell_conditions(reg$standardized[i]),
      .reg_cell_conditions(reg$nested[i])
    )
  }
  # Every parenthesis has a predicate, and every predicate is used.
  conds <- setdiff(unique(conds[!is.na(conds)]), names(rc_pair_conditions))
  expect_setequal(intersect(conds, names(rc_conditions)), conds)
  expect_true(all(names(rc_conditions) %in% conds))
})

test_that("`columns` agrees with `ame`, `vif`, `standardized` and `df`", {
  skip_on_cran()
  reg <- table_regression_models()
  has <- function(token) {
    vapply(
      reg$columns,
      function(x) token %in% .reg_cell_tokens(x),
      logical(1),
      USE.NAMES = FALSE
    )
  }
  # A cell of `ame` that opens with "yes" or "per" has the AME tokens; "no"
  # and the survival estimands of a Cox model do not.
  expect_identical(has("ame"), grepl("^(yes|per)", reg$ame))
  # What limits the AME is a parenthesis of both cells, or of neither.
  cond <- vapply(
    reg$columns,
    function(x) !is.na(.reg_cell_conditions(x)["ame"]),
    logical(1),
    USE.NAMES = FALSE
  )
  limited <- grepl("(no for", reg$ame, fixed = TRUE)
  expect_true(any(limited))
  expect_identical(cond[has("ame")], (limited | reg$class == "rq")[has("ame")])
  expect_identical(has("rmst"), grepl("RMST", reg$ame, fixed = TRUE))
  expect_identical(has("vif"), reg$vif)
  expect_identical(has("beta"), reg$standardized != "-")
  # The p-value of a term goes with its statistic.
  expect_identical(has("partial_p"), has("partial_f") | has("partial_chi2"))
  bayes <- reg$family == "Bayesian"
  expect_true(any(bayes))
  expect_identical(has("p"), !bayes)
  expect_identical(has("pd"), bayes)
})

# ---- show_columns ----------------------------------------------------------

for (id in names(rc_fixtures)) {
  local({
    id <- id
    test_that(paste0("the registry gives the column tokens of ", id), {
      skip_on_cran()
      skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
      fit <- rc_fit(id)
      row <- rc_row(id)
      expected <- c(.REG_COLUMNS_BASE, rc_holds(row$columns, fit))
      base <- names(rc_outcome(fit, list(show_columns = "b"))$data)
      expect_gt(length(base), length(rc_keys))
      # The tokens the cell does not list at all are refused by class: the
      # first fixture of the class is enough for them.
      sweep <- if (id %in% rc_first) {
        .regression_tokens$show_columns_atomic
      } else {
        c(.REG_COLUMNS_BASE, .reg_cell_tokens(row$columns))
      }
      for (tk in setdiff(sweep, c("b", .REG_COLUMNS_INPUT))) {
        models <- if (tk == "vif" && row$vif) {
          rc_larger(id)
        } else if (id == "svycoxph" && tk %in% .ESTIMAND_TOKENS) {
          rc_svycoxph_clusters()
        } else {
          fit
        }
        got <- rc_outcome(
          models,
          c(list(show_columns = c("b", tk)), rc_with(tk, rc_is_bayes(id))),
          base
        )$is
        if (id == "clm_nominal" && tk == "vif") {
          # The covariance of the larger nominal fit may be singular.
          expect_true(got %in% c("value", "empty"), label = paste(id, tk))
        } else if (tk %in% expected) {
          expect_identical(got, "value", label = paste(id, tk))
        } else {
          expect_true(
            got %in% c("refused", "empty"),
            label = paste(id, tk, got)
          )
        }
      }
    })
  })
}

test_that("the tokens the table decides are refused for one ordinary model", {
  skip_on_cran()
  fit <- rc_fit("lm")
  for (tk in .REG_COLUMNS_INPUT) {
    expect_identical(
      rc_outcome(fit, list(show_columns = c("b", tk)))$is,
      "refused",
      label = tk
    )
  }
})

# The conditions on `vcov`, FALSE under the default: the value it takes to
# fill the column, or to lose it.
rc_vcov_cases <- list(
  list("glm_logit", "CR1", c("df", "ame_df"), "value"),
  list("glm.nb", "CR1", c("df", "ame_df"), "value"),
  list("lmer", "CR1", c("df", "ame_df"), "value"),
  list("lmer", "kenward-roger", c("df", "ame_df", "partial_f"), "value"),
  list("glm_logit", "HC1", c("df", "ame_df"), "refused"),
  list("rq", "bootstrap", c("df", "ame_df"), "refused"),
  list(
    "rq",
    "rank",
    c("df", "ame", "ame_se", "ame_ci", "ame_p", "ame_df"),
    "refused"
  )
)
for (case in rc_vcov_cases) {
  local({
    case <- case
    test_that(paste("the columns of", case[[1]], "under", case[[2]]), {
      skip_on_cran()
      skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
      if (case[[2]] == "kenward-roger") {
        skip_if_not_installed("pbkrtest")
      }
      if (startsWith(case[[2]], "CR")) {
        skip_if_not_installed("clubSandwich")
      }
      fit <- rc_fit(case[[1]])
      args <- list(vcov = case[[2]])
      if (startsWith(case[[2]], "CR")) {
        clu <- rc_fixtures[[case[[1]]]]$cluster
        args$cluster <- if (is.function(clu)) clu(fit) else clu
      }
      if (case[[2]] == "bootstrap") {
        args$boot_n <- 20L
      }
      base <- names(rc_outcome(fit, list(show_columns = "b"))$data)
      expect_gt(length(base), length(rc_keys))
      for (tk in case[[3]]) {
        expect_identical(
          rc_outcome(fit, c(list(show_columns = c("b", tk)), args), base)$is,
          case[[4]],
          label = paste(case[[1]], case[[2]], tk)
        )
      }
    })
  })
}

# ---- ci_method -------------------------------------------------------------

for (id in names(rc_fixtures)) {
  local({
    id <- id
    test_that(paste0("the registry gives the ci_method values of ", id), {
      skip_on_cran()
      fit <- rc_fit(id)
      row <- rc_row(id)
      cond <- .reg_cell_conditions(row$ci_method)
      base <- names(rc_outcome(fit, list(show_columns = "b"))$data)
      for (m in c("wald", "profile", "boot_percentile", "hdi")) {
        args <- list(show_columns = c("b", "ci"), ci_method = m)
        listed <- m %in% names(cond)
        boot <- listed && identical(cond[[m]], "vcov bootstrap")
        # Without its bootstrap the percentile interval is refused; a
        # class that does not list the value refuses it with one too.
        expect_identical(
          rc_outcome(fit, args, base)$is,
          if (listed && !boot) "value" else "refused",
          label = paste(id, m)
        )
        if (boot) {
          args <- c(args, list(vcov = "bootstrap", boot_n = 20L))
          expect_identical(
            rc_outcome(fit, args, base)$is,
            "value",
            label = paste(id, m, "under a bootstrap")
          )
        }
      }
    })
  })
}

# ---- standardized ----------------------------------------------------------

for (id in names(rc_fixtures)) {
  local({
    id <- id
    test_that(paste0("the registry gives the standardized methods of ", id), {
      skip_on_cran()
      fit <- rc_fit(id)
      row <- rc_row(id)
      cond <- .reg_cell_conditions(row$standardized)
      expected <- rc_holds(row$standardized, fit)
      base <- names(rc_outcome(fit, list(show_columns = "b"))$data)
      beta <- warned <- list()
      for (m in setdiff(eval(formals(table_regression)$standardized), "none")) {
        got <- rc_outcome(
          fit,
          list(show_columns = c("b", "beta"), standardized = m),
          base
        )
        if (m %in% expected) {
          expect_identical(got$is, "value", label = paste(id, m))
          beta[[m]] <- got$data[[got$new[1L]]]
          warned[[m]] <- got$warned
        } else {
          expect_true(
            got$is %in% c("refused", "empty"),
            label = paste(id, m, got$is)
          )
        }
      }
      # "replaced by refit": the numbers of the refit, under a fallback warning.
      same <- intersect(
        names(cond)[grepl("^replaced by refit", cond)],
        names(beta)
      )
      for (m in same) {
        expect_equal(beta[[m]], beta$refit, tolerance = 1e-8, label = m)
        expect_true("spicy_fallback" %in% warned[[m]], label = m)
      }
    })
  })
}

# ---- nested ----------------------------------------------------------------

# "value" when the rows `nested = TRUE` adds hold a number, "empty" when it
# adds none, "refused" for a classed error.
rc_nested <- function(small, large) {
  flat <- rc_outcome(list(small, large), list())
  got <- rc_outcome(list(small, large), list(nested = TRUE))
  if (got$is == "refused") {
    return(got)
  }
  rows <- got$data[!got$data$label %in% flat$data$label, , drop = FALSE]
  num <- rows[setdiff(names(rows), rc_keys)]
  filled <- nrow(rows) > 0L &&
    any(vapply(num, function(v) any(is.finite(v)), logical(1)))
  list(is = if (filled) "value" else "empty", warned = got$warned)
}

for (id in names(rc_fixtures)) {
  local({
    id <- id
    test_that(paste0("the registry says whether nested compares ", id), {
      skip_on_cran()
      fit <- rc_fit(id)
      row <- rc_row(id)
      cond <- .reg_cell_conditions(row$nested)
      if (names(cond) == "-") {
        # The class is refused before the two models are compared.
        got <- rc_nested(fit, fit)
        expect_identical(got$is, "refused", label = id)
        expect_no_match(got$msg, "no more parameters", fixed = TRUE)
        return(invisible())
      }
      large <- rc_larger(id)
      got <- rc_nested(fit, large)
      if (cond %in% names(rc_pair_conditions)) {
        tested <- rc_pair_conditions[[cond]](fit, large)
        expect_identical(got$is, if (tested) "value" else "empty", label = id)
        if (!tested) {
          expect_true("spicy_undefined_stat" %in% got$warned, label = id)
        }
      } else {
        expect_identical(
          got$is,
          if (length(rc_holds(row$nested, fit))) "value" else "refused",
          label = id
        )
      }
    })
  })
}

test_that("two REML fits with the same fixed effects are compared", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("mmrm", "0.3.18")
  d <- .class_fixture_data()
  o <- transform(nlme::Orthodont, visit = factor(age))
  pairs <- list(
    lme = list(
      nlme::lme(distance ~ age, random = ~ 1 | Subject, data = o),
      nlme::lme(distance ~ age, random = ~ age | Subject, data = o)
    ),
    gls = list(
      nlme::gls(y ~ x, d),
      nlme::gls(y ~ x, d, correlation = nlme::corCompSymm(form = ~ 1 | g))
    ),
    glmmTMB = list(
      glmmTMB::glmmTMB(distance ~ age + (1 | Subject), o, REML = TRUE),
      glmmTMB::glmmTMB(distance ~ age + (age | Subject), o, REML = TRUE)
    ),
    mmrm = list(
      mmrm::mmrm(distance ~ Sex + cs(visit | Subject), o),
      mmrm::mmrm(distance ~ Sex + us(visit | Subject), o)
    )
  )
  reg <- table_regression_models()
  for (cl in names(pairs)) {
    expect_match(
      reg$nested[reg$class == cl],
      "the same fixed effects",
      fixed = TRUE
    )
    expect_identical(
      rc_nested(pairs[[cl]][[1]], pairs[[cl]][[2]])$is,
      "value",
      label = cl
    )
  }
})
