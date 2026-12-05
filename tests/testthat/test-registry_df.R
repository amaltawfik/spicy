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
  conds <- regmatches(
    reg$df,
    gregexpr("(?<=\\()[^)]*(?=\\))", reg$df, perl = TRUE)
  )
  conds <- unique(unlist(conds))
  conds <- conds[
    !startsWith(conds, "a posterior") & !startsWith(conds, "not yet")
  ]
  expect_setequal(conds, names(.REG_DF_CONDITIONS))
  expect_setequal(.reg_df_classes(), c("lm", "glm", "negbin", "ivreg"))
  expect_setequal(names(.REG_DF), reg$class)
})

.refusal_reset("df")

# What the sweep below did: the fixtures it ran, those that accepted a
# value, and the count of accepted and refused calls.
df_tally <- new.env(parent = emptyenv())
df_tally$ran <- character(0)
df_tally$open <- character(0)
df_tally$calls <- c(accepted = 0L, refused = 0L)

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

# The df an accepted value gives the fixture.
df_expected <- function(fit, id, value) {
  if (identical(value, "residual")) {
    return(as.numeric(stats::df.residual(fit)))
  }
  if (identical(value, "clusters")) {
    return(length(unique(df_cluster(fit, id))) - 1)
  }
  value
}

for (id in names(.CLASS_FIXTURES)) {
  local({
    id <- id
    test_that(paste0("the registry gives the df values of ", id), {
      skip_on_cran()
      fit <- .class_fixture(id)
      cl <- .CLASS_FIXTURES[[id]]$class
      ok <- .reg_df_values(cl)
      cr <- df_cr(fit, cl)
      ame <- length(ok) > 0L &&
        requireNamespace("marginaleffects", quietly = TRUE)
      for (tok in names(df_values)) {
        for (with_cr in c(FALSE, TRUE)) {
          if (with_cr && (is.na(cr) || is.null(df_cluster(fit, id)))) {
            next
          }
          key <- paste0(
            .df_shown(df_values[[tok]]),
            if (with_cr) paste0(" with vcov = \"", cr, "\"")
          )
          want <- tok %in% ok && (tok != "clusters" || with_cr)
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
          rows <- td[
            td$estimate_type %in% c("B", "ame") & is.finite(td$std.error),
          ]
          d <- df_expected(fit, id, df_values[[tok]])
          expect_gt(nrow(rows), 0L)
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
