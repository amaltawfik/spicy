# table_regression_models(): the machine-readable registry of supported
# classes. The same registry renders the documentation table, so this test
# also guards the published list against drift from the actual dispatch
# methods.

test_that("the registry matches the as_regression_frame dispatch methods", {
  reg <- table_regression_models()
  expect_s3_class(reg, "data.frame")
  expect_identical(
    names(reg),
    c(
      "family",
      "class",
      "engine",
      "ame",
      "exponentiate",
      "blocks",
      "vcov",
      "df",
      "ame_re",
      "vif",
      "ci_method",
      "standardized",
      "nested",
      "columns",
      "fit_stats_default",
      "fit_stats"
    )
  )
  expect_true(all(nzchar(reg$vcov)))
  expect_true(all(nzchar(reg$class)))
  expect_false(any(duplicated(reg$class)))

  # Every registry class has a dispatch method...
  dispatched <- sub(
    "^as_regression_frame\\.",
    "",
    utils::methods("as_regression_frame")
  )
  dispatched <- setdiff(dispatched, "default")
  # (registry rows name the user-facing class; a few dispatch classes are
  # umbrella/inherited entries not listed separately)
  umbrella <- c(
    "lmerModLmerTest", # inherits the lmerMod row
    "spicy_uv_screen", # internal bundle built by
    # table_regression_uv(), not a
    # user-fitted model class
    "spicy_outcomes_screen", # the same, built by
    # table_regression_outcomes()
    "gee", # refusal stub: gee::gee fits inherit glm and would
    # otherwise silently get naive SEs; the method points at
    # geepack::geeglm (the supported, registry-listed engine)
    "mmrm_tmb" # refusal stub: a bare mmrm::fit_mmrm() fit, which has
    # no formula parts nor data; the method points at mmrm::mmrm()
  )
  expect_true(
    all(reg$class %in% dispatched),
    info = paste(
      "registry classes without a method:",
      paste(setdiff(reg$class, dispatched), collapse = ", ")
    )
  )
  # ...and every dispatch method is in the registry (no silent additions).
  expect_true(
    all(setdiff(dispatched, umbrella) %in% reg$class),
    info = paste(
      "methods missing from the registry:",
      paste(setdiff(setdiff(dispatched, umbrella), reg$class), collapse = ", ")
    )
  )
})

test_that("the rendered documentation table covers every registry row", {
  md <- spicy:::.render_supported_models_md()
  reg <- table_regression_models()
  expect_equal(length(strsplit(md, "\n")[[1]]), nrow(reg) + 2L)
})

test_that("a pipe inside a cell of the documentation table is escaped", {
  skip_on_cran()
  md <- strsplit(spicy:::.render_supported_models_md(), "\n", fixed = TRUE)[[1]]
  row <- md[grepl("`betareg`", md, fixed = TRUE)]
  expect_match(row, "Precision (y ~ x \\| z)", fixed = TRUE)
  # Seven columns: eight unescaped separators.
  expect_length(gregexpr("(?<!\\\\)\\|", row, perl = TRUE)[[1]], 8L)
})

test_that("the table of one family keeps its classes and drops the Family column", {
  skip_on_cran()
  reg <- table_regression_models()
  md <- strsplit(
    spicy:::.render_supported_models_md("Survival"),
    "\n",
    fixed = TRUE
  )[[1]]
  surv <- reg$class[reg$family == "Survival"]
  # Header, rule, then one row per class of the family and no other.
  expect_length(md, length(surv) + 2L)
  expect_false(grepl("Family", md[1L], fixed = TRUE))
  expect_match(md[1L], "| Class | Engine |", fixed = TRUE)
  for (cl in surv) {
    expect_true(any(startsWith(md, paste0("| `", cl, "` |"))), info = cl)
  }
  expect_false(any(grepl("`lmerMod`", md, fixed = TRUE)))
  # A name that is no family of the registry stops the page from building.
  expect_error(
    spicy:::.render_supported_models_md("Survivl"),
    "Not a family of the registry: Survivl",
    fixed = TRUE
  )
})

test_that("the table of families of the README comes from the registry, notes included", {
  skip_on_cran()
  reg <- table_regression_models()
  md <- strsplit(spicy:::.render_family_engines_md(), "\n", fixed = TRUE)[[1]]
  fams <- unique(reg$family)
  # Header, rule, then one row per family, in the order of the registry.
  expect_identical(md[1:2], c("| Family | Engines |", "|---|---|"))
  expect_length(md, length(fams) + 2L)
  expect_true(all(startsWith(md[-(1:2)], paste0("| ", fams, " | "))))
  row <- function(fam) md[startsWith(md, paste0("| ", fam, " | "))]
  # Every engine of a family is in its row, one function per code span.
  for (i in seq_len(nrow(reg))) {
    for (fn in strsplit(reg$engine[i], ", ", fixed = TRUE)[[1]]) {
      expect_true(
        grepl(paste0("`", fn, "`"), row(reg$family[i]), fixed = TRUE),
        info = fn
      )
    }
  }
  # glmmTMB is lent to the families it also serves, with what it brings.
  expect_match(
    row("Ordinal"),
    "`glmmTMB::glmmTMB()` (ordinal family)",
    fixed = TRUE
  )
  expect_match(
    row("Counts, two-part"),
    "`glmmTMB::glmmTMB()` (zero-inflation, hurdle and dispersion components)",
    fixed = TRUE
  )
  # The engine whose class carries a non-proportional block says so.
  expect_match(
    row("Ordinal"),
    "`ordinal::clm()` (incl. partial proportional odds)",
    fixed = TRUE
  )
  # The engines of Firth logistic regression are named so.
  expect_match(
    row("Generalized linear"),
    "`logistf::flac()` (Firth logistic regression)",
    fixed = TRUE
  )
  # The note of a family closes its row, and only the families that have
  # one get a note.
  expect_match(
    row("Bayesian"),
    "(posterior median, MAD SD, credible intervals, probability of direction on request) |",
    fixed = TRUE
  )
  expect_match(row("Survey-weighted"), "(design-based SEs) |", fixed = TRUE)
  expect_false(grepl(") |", row("Survival"), fixed = TRUE))
})

test_that("the README shows the table of families the registry renders", {
  skip_on_cran()
  readme <- testthat::test_path("..", "..", "README.md")
  skip_if_not(file.exists(readme), "README.md not in this tree")
  lines <- readLines(readme, warn = FALSE, encoding = "UTF-8")
  # pandoc writes a no-break space after an abbreviation ("incl."), and
  # its own rule under the header: the rows are compared with plain
  # spaces, and the rule is left out.
  lines <- gsub(intToUtf8(160L), " ", lines, fixed = TRUE)
  md <- strsplit(spicy:::.render_family_engines_md(), "\n", fixed = TRUE)[[1]]
  md <- md[md != "|---|---|"]
  # A README that was not rebuilt after the registry changed fails here.
  for (l in md) {
    expect_true(l %in% lines, info = l)
  }
})

test_that("every argument of table_regression() is common or of a family", {
  skip_on_cran()
  args <- names(formals(table_regression))
  fam <- names(.REG_FAMILY_ARGS)
  expect_length(intersect(fam, .REG_COMMON_ARGS), 0L)
  expect_setequal(c(fam, .REG_COMMON_ARGS), args)
  expect_false(anyDuplicated(.REG_COMMON_ARGS) > 0L)
  reg <- table_regression_models()
  expect_true(all(names(.REG_FAMILY_PAGE) %in% reg$family))
  expect_true(all(unlist(.REG_FAMILY_ARGS) %in% names(.REG_FAMILY_PAGE)))
})

test_that("an argument of a family is documented on the page of its family", {
  skip_on_cran()
  # The Usage block is generated from .REG_FAMILY_ARGS: the argument must
  # also be named in the rest of the page. Source tree when available, the
  # built package's Rd database otherwise.
  src <- testthat::test_path("..", "..", "man")
  page_text <- function(tp) {
    f <- file.path(src, paste0(tp, ".Rd"))
    rd <- if (file.exists(f)) {
      tools::parse_Rd(f)
    } else {
      tools::Rd_db("spicy")[[paste0(tp, ".Rd")]]
    }
    keep <- vapply(
      rd,
      function(x) {
        !(identical(attr(x, "Rd_tag"), "\\section") &&
          identical(paste(as.character(x[[1L]]), collapse = ""), "Usage"))
      },
      logical(1)
    )
    paste(unlist(lapply(rd[keep], as.character)), collapse = "")
  }
  for (a in names(.REG_FAMILY_ARGS)) {
    for (fam in .REG_FAMILY_ARGS[[a]]) {
      tp <- .REG_FAMILY_PAGE[[fam]]
      expect_match(
        page_text(tp),
        paste0("\\b", a, "\\b"),
        label = paste(a, "on", tp)
      )
      expect_match(
        .render_family_usage(fam),
        paste0("\n  ", a, " = "),
        fixed = TRUE,
        label = paste(a, "in the Usage of", tp)
      )
    }
  }
})

test_that("the default fit statistics of a page come from the registry", {
  skip_on_cran()
  expect_identical(
    .render_fit_stats_default("coxph"),
    "`c(\"nobs\", \"n_events\", \"aic\")`"
  )
  expect_identical(.render_fit_stats_default("iv_robust"), "`\"nobs\"`")
  # A token with a condition is left out.
  expect_identical(
    .render_fit_stats_default("lm_robust"),
    "`c(\"nobs\", \"r2\", \"adj_r2\")`"
  )
  expect_error(.render_fit_stats_default("nope"), "Not a class")
  expect_error(.render_family_usage("nope"), "Not a family with a page")
  # An argument renamed in the signature stops the page from building.
  local_mocked_bindings(.REG_PAGE_ARGS = c("vcov", "nope"))
  expect_error(
    .render_family_usage("Survival"),
    "Not an argument of table_regression(): nope",
    fixed = TRUE
  )
})

test_that("every family page shows the nine arguments the class decides", {
  skip_on_cran()
  expect_true(all(.REG_PAGE_ARGS %in% names(formals(table_regression))))
  expect_setequal(names(.REG_ARG_COLUMN), setdiff(.REG_PAGE_ARGS, "cluster"))
  # In the Usage block, after the arguments of the family and in the order
  # of the signature.
  expect_false(is.unsorted(match(
    .REG_PAGE_ARGS,
    names(formals(table_regression))
  )))
  for (fam in names(.REG_FAMILY_PAGE)) {
    lines <- strsplit(.render_family_usage(fam), "\n", fixed = TRUE)[[1]]
    args <- sub(" = .*$", "", trimws(grep(" = ", lines, value = TRUE)))
    own <- names(Filter(function(f) fam %in% f, .REG_FAMILY_ARGS))
    expect_identical(tail(args, length(.REG_PAGE_ARGS)), .REG_PAGE_ARGS)
    expect_setequal(head(args, -length(.REG_PAGE_ARGS)), own)
  }
  # Under Arguments, each entry calls the renderer of its own family.
  # An installed package has an R/ folder too (the lazy-load database),
  # so test for a source file itself, as covr runs the installed copy.
  src <- testthat::test_path("..", "..", "R")
  skip_if_not(
    file.exists(file.path(src, "table_regression_models.R")),
    "package sources not available"
  )
  for (fam in names(.REG_FAMILY_PAGE)) {
    page <- readLines(
      file.path(src, paste0(.REG_FAMILY_PAGE[[fam]], ".R")),
      encoding = "UTF-8"
    )
    calls <- grep(".render_family_arg(", page, value = TRUE, fixed = TRUE)
    expect_identical(
      sub('^.*render_family_arg\\("(.*)", "(.*)"\\).*$', "\\1|\\2", calls),
      paste0(fam, "|", names(.REG_ARG_COLUMN)),
      label = fam
    )
  }
})

test_that("the values of an argument are written from the registry", {
  skip_on_cran()
  # One value for the whole family is a sentence, several are a list with
  # one line per group of classes of the same cell.
  expect_identical(
    .render_family_arg("Survival", "ci_method"),
    "`\"wald\"` only."
  )
  expect_identical(.render_family_arg("Quantile", "standardized"), "Refused.")
  expect_identical(
    .render_family_arg("Linear", "exponentiate"),
    "No effect, with a warning."
  )
  expect_identical(
    .render_family_arg("Linear", "nested"),
    paste(
      "\\itemize{",
      "  \\item `lm`, `ols`: `TRUE` accepted.",
      "  \\item `lm_robust`, `rlm`, `lmrob`: refused.",
      "}",
      sep = "\n"
    )
  )
  # A range is written by its two ends, and a parenthesis that limits the
  # whole cell leaves its last value.
  vc <- .render_family_arg("Mixed effects", "vcov")
  expect_match(
    vc,
    "`\"CR0\"` to `\"CR3\"`, `\"kenward-roger\"`; no `\"kenward-roger\"` for",
    fixed = TRUE
  )
  expect_match(
    vc,
    "`mmrm`: `\"classical\"` only (the fit's own).",
    fixed = TRUE
  )
  # A df is written as in a call, and a class that takes none says why.
  df <- .render_family_arg("Generalized linear", "df")
  expect_match(df, "`glmrob`: `Inf`, a number.", fixed = TRUE)
  expect_match(df, "`flac`: refused (the tests are those", fixed = TRUE)
  # The common tokens are recalled once, then each class has its own by
  # theme, a condition written once for the tokens that share it.
  cols <- .render_family_arg("Panel, fixed effects", "show_columns")
  expect_length(gregexpr("\"p_adj\"", cols, fixed = TRUE)[[1]], 1L)
  expect_match(cols, "*Coefficient*: `\"df\"` (feols).", fixed = TRUE)
  expect_match(cols, "`\"ame_p\"` (these 4: not IV)", fixed = TRUE)
  expect_match(cols, "given as a number fills", fixed = TRUE)
  expect_match(
    .render_family_arg("Multinomial", "show_columns"),
    "`\"ame_p\"` (these 4: multinomial logit alone).",
    fixed = TRUE
  )
  expect_identical(.md_columns_cell("t, p", c("t", "p")), "no other token")
  # A class with several themes has a list under its name, one theme a
  # line; a class with one theme stays on its line.
  ord <- .render_family_arg("Ordinal", "show_columns")
  expect_match(
    ord,
    paste(
      "  \\item `clm`:",
      "\\itemize{",
      "  \\item *Marginal effects*: `\"ame\"`, `\"ame_se\"`, `\"ame_ci\"`, `\"ame_p\"`.",
      "  \\item *Collinearity*: `\"vif\"`.",
      "}",
      "  \\item `clmm`: *Collinearity*: `\"vif\"`.",
      "}",
      "A `df` given as a number fills",
      sep = "\n"
    ),
    fixed = TRUE
  )
  # So does a page of one class.
  expect_match(
    .render_family_arg("Quantile", "show_columns"),
    ", and beyond them:\n\\itemize{\n  \\item *Coefficient*: `\"df\"` (",
    fixed = TRUE
  )
  bayes <- .render_family_arg("Bayesian", "show_columns")
  expect_match(bayes, "`\"b\"`, `\"se\"` and `\"ci\"`", fixed = TRUE)
  expect_no_match(bayes, "\"p\"", fixed = TRUE)
  expect_no_match(bayes, "given as a number", fixed = TRUE)
  expect_match(
    .render_family_arg("Nonlinear", "show_fit_stats"),
    "by default: `\"nobs\"`, `\"aic\"`.",
    fixed = TRUE
  )
  # A class that takes the argument gives its values, and the ratio that
  # `exponentiate` shows.
  expect_match(
    .render_family_arg("Linear", "standardized"),
    "`lm`: `\"refit\"`, `\"posthoc\"`, `\"basic\"`, `\"smart\"`.",
    fixed = TRUE
  )
  expect_identical(
    .render_family_arg("Beta regression", "exponentiate"),
    "`TRUE` gives OR (mean link); exp(B) for an extended support."
  )
  # A page of one class recalls the common tokens without "every class".
  expect_identical(
    .render_family_arg("Nonlinear", "show_columns"),
    paste0(
      "`\"b\"`, `\"se\"`, `\"ci\"`, `\"t\"`, `\"p\"` and `\"p_adj\"`, ",
      "and beyond them:\n\\itemize{\n  \\item *Coefficient*: `\"df\"`.\n",
      "  \\item *Marginal effects*: `\"ame\"`, `\"ame_se\"`, `\"ame_ci\"`, ",
      "`\"ame_p\"`, `\"ame_df\"` (these 5: not the plinear algorithm).\n}"
    )
  )
  # Default fit statistics that differ by class are a list.
  expect_match(
    .render_family_arg("Tobit, selection", "show_fit_stats"),
    "by default:\n\\itemize{\n  \\item `tobit`: `\"nobs\"`, `\"sigma\"` (Gaussian), `\"aic\"`.",
    fixed = TRUE
  )
  # A cell of the registry: a theme by its tokens, a condition after its
  # token.
  expect_identical(
    .reg_columns_cell("t", c(df = "feols"), "Bayesian"),
    "t, df (feols), pd, rhat, ess_bulk, ess_tail, mcse"
  )
  expect_error(.render_family_arg("nope", "df"), "Not a family")
  expect_error(.render_family_arg("Survival", "tau"), "registry column")
})

test_that("a registry cell is split on its top-level commas", {
  skip_on_cran()
  expect_identical(
    .reg_cell_tokens(
      "classical, HC0-HC2, CR1 (only without x = TRUE, y = TRUE)"
    ),
    c("classical", "HC0", "HC1", "HC2", "CR1")
  )
  expect_identical(
    .reg_cell_tokens("nobs, r2 (a, b), aic", conditional = FALSE),
    c("nobs", "aic")
  )
})

## ---- Phase 3 matrix (lot T2) ----------------------------------------------

# Phase 3 matrix: rd-vcov-classes:help-topic-aliases
test_that("each model family has a help page of its own", {
  skip_on_cran()
  wanted <- c(
    "table_regression_models",
    "table_regression_lm",
    "table_regression_glm",
    "table_regression_mixed",
    "table_regression_gee",
    "table_regression_ordinal",
    "table_regression_multinomial",
    "table_regression_counts",
    "table_regression_survival",
    "table_regression_iv",
    "table_regression_quantile",
    "table_regression_panel",
    "table_regression_tobit",
    "table_regression_gam",
    "table_regression_betareg",
    "table_regression_vglm",
    "table_regression_nls",
    "table_regression_survey",
    "table_regression_bayesian"
  )
  rd_aliases <- function(rd) {
    tags <- vapply(
      rd,
      function(x) as.character(attr(x, "Rd_tag")),
      character(1)
    )
    unlist(lapply(rd[tags == "\\alias"], function(x) as.character(x[[1]])))
  }
  # Source tree when available (devtools::test), the built package's Rd
  # database otherwise (R CMD check on the installed copy). Each topic is
  # the one alias of its own Rd file.
  src <- testthat::test_path("..", "..", "man")
  for (tp in wanted) {
    f <- file.path(src, paste0(tp, ".Rd"))
    rd <- if (file.exists(f)) {
      tools::parse_Rd(f)
    } else {
      tools::Rd_db("spicy")[[paste0(tp, ".Rd")]]
    }
    expect_identical(rd_aliases(rd), tp)
  }
})

# Phase 3 matrix: rd-vcov-classes:shared-programmatic-methods
# One representative fit per registry family: tidy() / glance() /
# as_structured() / as.data.frame() all return non-empty objects.
test_that("tidy / glance / as_structured / as.data.frame work for every registry family", {
  skip_on_cran()
  skip_if_not_installed("quantreg")
  skip_if_not_installed("AER")
  skip_if_not_installed("plm")
  skip_if_not_installed("betareg")
  skip_if_not_installed("VGAM")
  skip_if_not_installed("lme4")
  skip_if_not_installed("geepack")
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  skip_if_not_installed("pscl")
  skip_if_not_installed("survival")
  skip_if_not_installed("survey")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  set.seed(7)
  n <- 150
  d <- data.frame(x1 = rnorm(n), g = factor(sample(10, n, TRUE)))
  d$z1 <- d$x1 + rnorm(n)
  d$y <- 1 + 0.5 * d$x1 + rnorm(n)
  d$yo <- factor(sample(1:3, n, TRUE), ordered = TRUE)
  d$time <- rexp(n, exp(-0.2 * d$x1))
  d$status <- rbinom(n, 1, 0.7)
  data("engel", package = "quantreg", envir = environment())
  engel <- get("engel", envir = environment())
  data("bioChemists", package = "pscl", envir = environment())
  bioChemists <- get("bioChemists", envir = environment())
  des <- suppressWarnings(survey::svydesign(id = ~1, data = d))
  fits <- list(
    "Linear" = stats::lm(y ~ x1, data = d),
    "Generalized linear" = stats::glm(
      I(y > 1) ~ x1,
      family = binomial,
      data = d
    ),
    "Quantile" = quantreg::rq(
      foodexp ~ income,
      data = engel,
      tau = 0.5
    ),
    "Mixed effects" = lme4::lmer(
      Reaction ~ Days + (1 | Subject),
      data = lme4::sleepstudy
    ),
    "Population-averaged (GEE)" = geepack::geeglm(
      y ~ x1,
      id = g,
      data = d,
      corstr = "exchangeable"
    ),
    "Ordinal" = MASS::polr(yo ~ x1, data = d, Hess = TRUE),
    "Multinomial" = nnet::multinom(yo ~ x1, data = d, trace = FALSE),
    "Counts, two-part" = pscl::zeroinfl(
      art ~ fem + ment | ment,
      data = bioChemists
    ),
    "Survival" = survival::coxph(
      survival::Surv(time, status) ~ x1,
      data = d
    ),
    "Survey-weighted" = survey::svyglm(y ~ x1, design = des),
    "Instrumental variables" = AER::ivreg(y ~ x1 | z1, data = d),
    "Panel, fixed effects" = plm::plm(
      y ~ x1,
      data = d[c("y", "x1", "g")],
      index = "g",
      model = "within"
    ),
    "Tobit, selection" = AER::tobit(y ~ x1, left = 0, data = d),
    "Additive" = mgcv::gam(y ~ x1, data = d),
    "Beta regression" = betareg::betareg(stats::plogis(y) ~ x1, data = d),
    "Vector generalized linear" = VGAM::vglm(y ~ x1, VGAM::uninormal, d),
    "Nonlinear" = stats::nls(
      y ~ a + b * x1,
      data = d,
      start = list(a = 1, b = 0)
    ),
    "Bayesian" = suppressWarnings(rstanarm::stan_glm(
      y ~ x1,
      data = d,
      iter = 400,
      chains = 1,
      refresh = 0,
      seed = 1
    ))
  )
  # The sample really spans EVERY registry family.
  expect_setequal(names(fits), unique(table_regression_models()$family))
  for (fam in names(fits)) {
    tbl <- suppressWarnings(table_regression(fits[[fam]]))
    td <- broom::tidy(tbl)
    gl <- broom::glance(tbl)
    st <- as_structured(tbl)
    df <- as.data.frame(tbl)
    expect_s3_class(td, "data.frame")
    expect_gt(nrow(td), 0L)
    expect_identical(nrow(gl), 1L)
    expect_gt(ncol(gl), 0L)
    st_body <- if (is.data.frame(st)) st else st$body
    expect_s3_class(st_body, "data.frame")
    expect_gt(nrow(st_body), 0L)
    expect_gt(nrow(df), 0L)
  }
})

test_that("a refusal sends a fit to the help page of its family", {
  skip_on_cran()
  fake <- function(cls) structure(list(), class = cls)
  expect_identical(
    .reg_help_page(fake(c("tobit", "survreg"))),
    "?table_regression_tobit"
  )
  expect_identical(
    .reg_help_page(fake(c("glmerMod", "merMod"))),
    "?table_regression_mixed"
  )
  expect_identical(.reg_help_page(fake("lm")), "?table_regression_lm")
  expect_identical(
    .reg_help_page(fake(c("negbin", "glm", "lm"))),
    "?table_regression_glm"
  )
  expect_identical(
    .reg_help_page(fake(c("ols", "rms", "lm"))),
    "?table_regression_lm"
  )
  expect_identical(
    .reg_help_page(fake(c("geeglm", "gee", "glm", "lm"))),
    "?table_regression_gee"
  )
  expect_identical(
    .reg_help_page(fake(c("bam", "gam", "glm", "lm"))),
    "?table_regression_gam"
  )
  expect_identical(.reg_help_page(fake("nls")), "?table_regression_nls")
  # A class outside the registry.
  expect_identical(.reg_help_page(fake("foo")), "?table_regression")
  for (cl in .supported_models_registry()$class) {
    page <- sub("^[?]", "", .reg_help_page(fake(cl)))
    expect_true(page %in% .REG_FAMILY_PAGE, label = cl)
  }
})

test_that("each family of the registry holds the classes of one model", {
  skip_on_cran()
  reg <- table_regression_models()
  wanted <- list(
    "Linear" = c("lm", "lm_robust", "rlm", "lmrob", "ols"),
    "Generalized linear" = c(
      "glm",
      "negbin",
      "brglmFit",
      "logistf",
      "flic",
      "flac",
      "glmrob",
      "Glm",
      "lrm"
    ),
    "Mixed effects" = c("lmerMod", "glmerMod", "glmmTMB", "lme", "gls", "mmrm"),
    "Population-averaged (GEE)" = "geeglm",
    "Ordinal" = c("polr", "clm", "clmm"),
    "Multinomial" = c("multinom", "mblogit", "mlogit"),
    "Counts, two-part" = c("zeroinfl", "hurdle"),
    "Survival" = c("coxph", "survreg", "cph", "flexsurvreg"),
    "Instrumental variables" = c("ivreg", "rivreg", "iv_robust"),
    "Quantile" = "rq",
    "Panel, fixed effects" = c("fixest", "plm"),
    "Tobit, selection" = c("tobit", "selection"),
    "Additive" = "gam",
    "Beta regression" = "betareg",
    "Vector generalized linear" = c("vglm", "pvgam"),
    "Nonlinear" = "nls",
    "Survey-weighted" = c("svyglm", "svyolr", "svycoxph"),
    "Bayesian" = c("stanreg", "brmsfit")
  )
  # A class is filed under the model it fits, not under its package.
  expect_identical(unique(reg$family), names(wanted))
  for (f in names(wanted)) {
    expect_identical(reg$class[reg$family == f], wanted[[f]], label = f)
  }
  expect_identical(
    .REG_FAMILY_PAGE,
    c(
      "Linear" = "table_regression_lm",
      "Generalized linear" = "table_regression_glm",
      "Mixed effects" = "table_regression_mixed",
      "Population-averaged (GEE)" = "table_regression_gee",
      "Ordinal" = "table_regression_ordinal",
      "Multinomial" = "table_regression_multinomial",
      "Counts, two-part" = "table_regression_counts",
      "Survival" = "table_regression_survival",
      "Instrumental variables" = "table_regression_iv",
      "Quantile" = "table_regression_quantile",
      "Panel, fixed effects" = "table_regression_panel",
      "Tobit, selection" = "table_regression_tobit",
      "Additive" = "table_regression_gam",
      "Beta regression" = "table_regression_betareg",
      "Vector generalized linear" = "table_regression_vglm",
      "Nonlinear" = "table_regression_nls",
      "Survey-weighted" = "table_regression_survey",
      "Bayesian" = "table_regression_bayesian"
    )
  )
})

test_that("the list of the family pages names every class of every family with a page", {
  skip_on_cran()
  reg <- table_regression_models()
  md <- strsplit(.render_family_pages_md(), "\n", fixed = TRUE)[[1]]
  expect_length(md, length(.REG_FAMILY_PAGE))
  src <- testthat::test_path("..", "..", "man")
  for (i in seq_along(.REG_FAMILY_PAGE)) {
    page <- .REG_FAMILY_PAGE[[i]]
    expect_true(startsWith(md[i], paste0("- [", page, "]: ")), label = page)
    cls <- reg$class[reg$family == names(.REG_FAMILY_PAGE)[i]]
    expect_gt(length(cls), 0L)
    for (cl in cls) {
      expect_match(md[i], paste0("`", cl, "`"), fixed = TRUE)
    }
    # The page exists: the source tree under devtools::test(), the help of
    # the built package under R CMD check.
    if (dir.exists(src)) {
      expect_true(
        file.exists(file.path(src, paste0(page, ".Rd"))),
        label = page
      )
    } else {
      expect_true(paste0(page, ".Rd") %in% names(tools::Rd_db("spicy")))
    }
  }
  # Every family has its page, and each class is on one line only.
  expect_identical(names(.REG_FAMILY_PAGE), unique(reg$family))
  for (cl in reg$class) {
    on <- grepl(paste0("`", cl, "`"), sub(", and .*$", "", md), fixed = TRUE)
    expect_identical(sum(on), 1L, label = cl)
  }
  # What a page covers beside its classes closes its line.
  expect_match(
    md[.REG_FAMILY_PAGE == "table_regression_survival"],
    "fits, and the RMST and risk-difference columns.",
    fixed = TRUE
  )
})
