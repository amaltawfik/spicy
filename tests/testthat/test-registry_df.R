# The column `df` of the registry is the contract of each class: on the
# fixtures of helper-class-fixtures.R, a value of `df` is accepted if and
# only if the cell of the class lists it, and a refusal is a classed
# error. An accepted value tests every B and AME row on the distribution
# asked for. dev/decisions/2026-11-19-capability-registry.md.

# The values of the sweep, with the token of the cell each one stands for.
df_values <- list(
  `Inf` = Inf,
  number = 30,
  residual = "residual",
  clusters = "clusters"
)

test_that("every df cell parses to known tokens and conditions", {
  reg <- .supported_models_registry()
  for (cell in reg$df) {
    toks <- .reg_cell_tokens(cell)
    expect_true(all(toks %in% c(names(df_values), "none")), label = cell)
    expect_true(identical(toks, "none") || !"none" %in% toks, label = cell)
  }
  # The parenthesis of a "none" cell is its reason, not a condition.
  open <- !startsWith(reg$df, "none")
  conds <- regmatches(
    reg$df[open],
    gregexpr("(?<=\\()[^)]*(?=\\))", reg$df[open], perl = TRUE)
  )
  conds <- unique(unlist(conds))
  expect_setequal(conds, names(.REG_DF_CONDITIONS))
  expect_setequal(names(.REG_DF), reg$class)
  # Every class with a Wald test of its own takes `df`; a posterior does
  # not, nor a Firth fit, whose tests are those it computed.
  expect_setequal(
    setdiff(reg$class, .reg_df_classes()),
    c("stanreg", "brmsfit", "logistf", "flic", "flac")
  )
  # "residual" where the class or its software tests on residual df
  # (decision of 2026-12-05), and for polr and multinom, whose pooled test
  # in mice::pool() is on them; svyglm until its default df is checked.
  has_residual <- vapply(
    names(.REG_DF),
    function(cl) "residual" %in% .reg_df_values(cl),
    logical(1)
  )
  expect_setequal(
    names(.REG_DF)[has_residual],
    c(
      "lm",
      "glm",
      "negbin",
      "brglmFit",
      "lmrob",
      "nls",
      "lm_robust",
      "iv_robust",
      "ivreg",
      "rivreg",
      "rq",
      "fixest",
      "plm",
      "lmerMod",
      "glmerMod",
      "glmmTMB",
      "lme",
      "gls",
      "mmrm",
      "svyglm",
      "gam",
      "selection",
      "ols",
      "Glm",
      "polr",
      "multinom",
      "clm"
    )
  )
})

# "clusters" is derived from the `vcov` column, with no judgment per
# class: "vcov by clusters" for a class that takes a CR* variance or a
# bootstrap or jackknife (by `cluster`), "fit by clusters" for a class
# whose fit carries its own variance, and nothing for a survey design or
# a posterior. The day a class gains a clustered variance, this breaks
# until its df cell follows.
test_that("df = \"clusters\" follows the vcov column of the registry", {
  classes <- names(.REG_DF)
  expect_gt(length(classes), 30L)
  derived <- vapply(
    classes,
    function(cl) {
      cell <- .REG_VCOV[[cl]]
      toks <- .reg_cell_tokens(cell)
      if (grepl("design-based", cell, fixed = TRUE)) {
        NA_character_
      } else if (
        any(startsWith(toks, "CR") | toks %in% c("bootstrap", "jackknife"))
      ) {
        "vcov by clusters"
      } else if (grepl("the fit's own", cell, fixed = TRUE)) {
        "fit by clusters"
      } else {
        NA_character_
      }
    },
    character(1)
  )
  actual <- vapply(
    classes,
    function(cl) {
      if (!"clusters" %in% .reg_df_values(cl)) {
        return(NA_character_)
      }
      .reg_df_condition(cl, "clusters") %||% "no condition"
    },
    character(1)
  )
  expect_identical(sum(!is.na(derived)), sum(!is.na(actual)))
  expect_gt(sum(derived %in% "vcov by clusters"), 20L)
  expect_identical(
    sort(classes[derived %in% "fit by clusters"]),
    c("fixest", "geeglm", "iv_robust", "lm_robust", "mmrm")
  )
  expect_identical(actual, derived)
})

# The refusal of "fit by clusters" names the argument of the class of the
# fit: one reason per class whose fit may not be computed by clusters,
# every class of the condition but geeglm, whose fit always is.
test_that("each class of \"fit by clusters\" has a reason of its own", {
  skip_on_cran()
  classes <- names(.REG_DF)[vapply(
    names(.REG_DF),
    function(cl) {
      identical(.reg_df_condition(cl, "clusters"), "fit by clusters")
    },
    logical(1)
  )]
  expect_identical(
    sort(names(.REG_DF_CONDITION_WHY[["fit by clusters"]])),
    sort(setdiff(classes, "geeglm"))
  )
  for (why in .REG_DF_CONDITION_WHY[["fit by clusters"]]) {
    expect_length(why, 2L)
    expect_match(why[[2L]], "or give the df as a number.", fixed = TRUE)
  }
})

.refusal_reset("df")

# What the sweep below did: the fixtures it ran, those that accepted a
# value, and the count of accepted and refused calls.
df_tally <- new.env(parent = emptyenv())
df_tally$ran <- character(0)
df_tally$open <- character(0)
df_tally$calls <- c(accepted = 0L, refused = 0L)
df_tally$blocks <- integer(0)

# The `cluster` of a fixture, and the cluster-robust value of its cell.
df_cluster <- function(fit, id) {
  clu <- .CLASS_FIXTURES[[id]]$cluster
  if (is.null(clu)) {
    return(NULL)
  }
  if (is.function(clu)) clu(fit) else clu
}
df_cr <- function(fit, cl) {
  cr <- grep("^CR", .reg_vcov_values(cl, fit), value = TRUE)
  if ("CR1" %in% cr) "CR1" else cr[1L]
}

df_call <- function(fit, id, value, cr = NULL, ame = FALSE) {
  args <- list(fit, df = value, output = "default")
  if (!is.null(cr)) {
    args$vcov <- cr
    args$cluster <- df_cluster(fit, id)
  }
  if (ame) {
    args$show_columns <- c("b", "ame", "ame_p")
  }
  suppressWarnings(suppressMessages(do.call(table_regression, args)))
}

# Whether the registry accepts a value for the fixture: the cell lists its
# token, and the condition of its parenthesis holds for the call.
df_want <- function(fit, cl, tok, vcov, cluster) {
  if (!tok %in% .reg_df_values(cl)) {
    return(FALSE)
  }
  cond <- .reg_df_condition(cl, tok)
  is.null(cond) || isTRUE(.REG_DF_CONDITIONS[[cond]](vcov, cluster, fit))
}

# The df an accepted value gives the fixture, computed here from the fit:
# n - rank(X) of the fixed part for a mixed model, the df of their own
# summary for rq, fixest and selection, df.residual() otherwise; G - 1 on
# the `cluster` of the call or on the clusters the fit carries.
df_expected <- function(fit, id, value, with_cr) {
  cl <- .CLASS_FIXTURES[[id]]$class
  if (identical(value, "residual")) {
    fixed <- switch(
      cl,
      lmerMod = ,
      glmerMod = lme4::fixef(fit),
      glmmTMB = glmmTMB::fixef(fit)$cond,
      lme = nlme::fixef(fit),
      gls = stats::coef(fit),
      NULL
    )
    if (!is.null(fixed)) {
      return(stats::nobs(fit) - sum(!is.na(fixed)))
    }
    # mmrm has no nobs() method: its observations are a component.
    if (identical(cl, "mmrm")) {
      return(mmrm::component(fit, "n_obs") - sum(!is.na(stats::coef(fit))))
    }
    return(as.numeric(switch(
      cl,
      rq = length(fit$residuals) - length(stats::coef(fit)),
      fixest = fixest::degrees_freedom(fit, "resid"),
      selection = fit$param$df,
      multinom = stats::nobs(fit) - fit$edf,
      stats::df.residual(fit)
    )))
  }
  if (identical(value, "clusters")) {
    if (!with_cr && inherits(fit, "fixest")) {
      return(fixest::degrees_freedom(fit, "t"))
    }
    # The subjects of an mmrm fit are the clusters of its empirical
    # variance.
    if (!with_cr && inherits(fit, "mmrm")) {
      return(mmrm::component(fit, "n_subjects") - 1)
    }
    clu <- if (with_cr) df_cluster(fit, id) else fit$id
    # A column name, looked up in the data of the fixtures.
    if (is.character(clu) && length(clu) == 1L) {
      clu <- .class_fixture_data()[[clu]]
    }
    return(length(unique(clu)) - 1)
  }
  value
}

# The fixtures whose table has rows of a block (thresholds, scale,
# components), with the least count of tested B rows the blocks give.
df_block_rows <- c(
  polr = 3L,
  clm = 3L,
  clm_scale = 4L,
  zeroinfl = 3L,
  hurdle = 3L,
  glmmTMB_zi = 3L,
  glmmTMB_disp = 4L
)

for (id in names(.CLASS_FIXTURES)) {
  local({
    id <- id
    test_that(paste0("the registry gives the df values of ", id), {
      skip_on_cran()
      fit <- .class_fixture(id)
      cl <- .CLASS_FIXTURES[[id]]$class
      ok <- .reg_df_values(cl)
      cr <- df_cr(fit, cl)
      # The AME rows are asked for where the fixture has them without `df`
      # (the AME column of the registry has exceptions within a class).
      ame <- length(ok) > 0L &&
        requireNamespace("marginaleffects", quietly = TRUE) &&
        !is.null(tryCatch(
          df_call(fit, id, NULL, ame = TRUE),
          spicy_error = function(e) NULL
        ))
      for (tok in names(df_values)) {
        for (with_cr in c(FALSE, TRUE)) {
          if (with_cr && (is.na(cr) || is.null(df_cluster(fit, id)))) {
            next
          }
          key <- paste0(
            .df_shown(df_values[[tok]]),
            if (with_cr) paste0(" with vcov = \"", cr, "\"")
          )
          want <- df_want(
            fit,
            cl,
            tok,
            if (with_cr) cr else "classical",
            if (with_cr) df_cluster(fit, id)
          )
          res <- tryCatch(
            df_call(fit, id, df_values[[tok]], if (with_cr) cr, ame && want),
            spicy_error = function(e) {
              .refusal_note("df", id, key, e)
              NULL
            }
          )
          expect_identical(
            !is.null(res),
            want,
            label = paste(id, key)
          )
          df_tally$calls[[if (is.null(res)) "refused" else "accepted"]] <-
            df_tally$calls[[if (is.null(res)) "refused" else "accepted"]] + 1L
          if (is.null(res)) {
            next
          }
          df_tally$open <- union(df_tally$open, id)
          td <- as.data.frame(broom::tidy(res))
          # The error terms of a selection model keep their own test.
          rows <- td[
            td$estimate_type %in%
              c("B", "ame") &
              is.finite(td$std.error) &
              !startsWith(td$term, "Error terms::"),
          ]
          d <- df_expected(fit, id, df_values[[tok]], with_cr)
          expect_gt(nrow(rows), 0L)
          if (id %in% names(df_block_rows)) {
            df_tally$blocks[[id]] <- sum(rows$estimate_type == "B")
          }
          if (ame) {
            expect_true("ame" %in% rows$estimate_type, label = paste(id, key))
          }
          dd <- rows$df
          dd[is.na(dd)] <- Inf
          expect_equal(dd, rep(d, nrow(rows)), label = paste(id, key))
          expect_identical(
            rows$test_type,
            rep(if (is.finite(d)) "t" else "z", nrow(rows)),
            label = paste(id, key)
          )
        }
      }
      .refusal_ran("df", id)
      df_tally$ran <- union(df_tally$ran, id)
    })
  })
}

# The sweep ran, and took both branches: every fixture of an open class
# accepted a value, and no other did.
test_that("the df sweep covered the fixtures, open and refused", {
  skip_on_cran()
  ran <- df_tally$ran
  expect_gt(length(ran), 40L)
  cls <- vapply(.CLASS_FIXTURES[ran], `[[`, "", "class")
  open <- ran[cls %in% .reg_df_classes()]
  expect_gte(length(open), 10L)
  expect_setequal(df_tally$open, open)
  expect_gt(df_tally$calls[["accepted"]], 0L)
  expect_gt(df_tally$calls[["refused"]], 0L)
  # The rows of the blocks were among the rows tested on the df.
  ran_blocks <- intersect(names(df_block_rows), ran)
  expect_gte(length(ran_blocks), 5L)
  expect_setequal(names(df_tally$blocks), ran_blocks)
  expect_true(all(df_tally$blocks[ran_blocks] >= df_block_rows[ran_blocks]))
})

# The text and the class of every refusal above, frozen
# (helper-refusal-log.R). The Stan fixtures, swept on local runs only,
# have a snapshot of their own.
test_that("the refusals of the df sweep keep their text and class", {
  skip_on_cran()
  .refusal_snapshot("df", .refusal_ids())
})

test_that("the refusals of the df sweep keep their text and class: Stan", {
  .skip_unless_local_stan()
  .refusal_snapshot("df", .refusal_ids(stan = TRUE))
})

test_that("a clm is tested on n less its parameters, thresholds counted", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  wine <- ordinal::wine
  fit <- ordinal::clm(rating ~ temp + contact, data = wine)
  td <- broom::tidy(table_regression(
    fit,
    df = "residual",
    show_columns = c("b", "ci", "p")
  ))
  td <- td[td$term %in% c("tempwarm", "contactyes"), ]
  z <- coef(summary(fit))[td$term, ]
  # 72 ratings less 4 thresholds and 2 slopes.
  expect_identical(nrow(td), 2L)
  expect_equal(td$df, c(66, 66))
  expect_equal(
    td$p.value,
    unname(2 * pt(-abs(z[, "z value"]), 66)),
    tolerance = 1e-10
  )
  expect_equal(
    td$conf.low,
    unname(z[, "Estimate"] - qt(.975, 66) * z[, "Std. Error"]),
    tolerance = 1e-10
  )
})
