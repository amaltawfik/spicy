# ---------------------------------------------------------------------------
# as_regression_frame() generic + validator.
#
# Internal S3 generic that produces a standardized data frame from a fitted
# regression model object, plus a per-model metadata list. Sits upstream of
# build_structured_body() in the rendering pipeline.
#
# This file ships the generic, the default fallback, the schema validator,
# and the version constant. Per-class methods (lm, glm, ...) live in
# regression_frame_lm.R and similar siblings.
#
# Design: dev/design_as_regression_frame.md (single source of truth).
# Status: LIVE. table_regression() builds frames and nothing else -- every
# downstream renderer (title, footer, alignment, body, nested LRT) consumes
# them directly, and the legacy extract shape and its adapter are gone (see
# table_regression.R, "orchestrator now builds ONLY the frames list").
# extract_lm_phase1() survives only as the lm / glm extraction engine behind
# .legacy_to_frame() (regression_frame_lm.R), one method's internals rather
# than a parallel pipeline.
#
# Q2 settlement (dev/design_as_regression_frame.md): this generic stays
# INTERNAL throughout the 0.x cycle. No @export. No public reference page.
# ---------------------------------------------------------------------------

# ---- Version constant -----------------------------------------------------

# Schema version attached as attr(frame, "spicy_frame_version"). Bumped only
# on documented-breaking schema changes (rename or remove a field; change
# semantics of a field). Additive changes do NOT bump. See design doc §5.
spicy_frame_version <- function() {
  "1"
}


# ---- Schema constructors --------------------------------------------------

# Default capability flags: every capability is FALSE unless a method opts in.
# new_regression_frame() merges a method's `info$supports` onto this, so a
# method need only set the flags it supports and any newly-added flag
# defaults safely across all classes. This list is ALSO the
# single source of truth for the supports field set the validator requires.
# The class names to PUT IN A MESSAGE for a set of frames. Normally
# `info$class`, except for the univariable screen, whose frame is a
# composite named `uv_screen`: a refusal citing that name would name an
# internal object rather than the models the user passed, so the screen
# publishes the classes it stands for in `extras$screen_classes` and
# they are spliced in here. Read by the capability guards in
# table_regression().
.frame_class_labels <- function(frames) {
  out <- unlist(lapply(frames, function(fr) {
    wrapped <- fr$info$extras$screen_classes
    if (length(wrapped) > 0L) {
      return(as.character(wrapped))
    }
    fr$info$class %||% "?"
  }))
  unique(as.character(out))
}


default_supports <- function() {
  list(
    ame = FALSE,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = FALSE,
    exponentiate = FALSE,
    standardise_refit = FALSE,
    # The Bayesian counterpart of standardise_refit: posthoc / basic /
    # smart standardization as exact affine rescales of the draws, with
    # no refit. Declared TRUE only by the stanreg builder; read beside
    # standardise_refit in table_regression()'s standardization gate.
    standardise_algebraic = FALSE
  )
}


# ---- info$vcov_kind: one vocabulary, one default -------------------------
#
# The canonical name for the variance the FIT ITSELF reports -- the
# model-based standard errors, whatever a given class calls them
# internally. "classical" is the historical synonym: it is what the user
# still types in `vcov = "classical"` and what sandwich-free branches of
# the lm / MASS / geepack builders passed straight through, so ~25
# builders wrote "model" while four wrote "classical" for the same thing.
# Every consumer then carried the ambiguity as a literal disjunction,
# `%in% c("model", "classical")`, in 14 files -- and two of them, three
# lines apart in the same file, disagreed about which spelling a MISSING
# value should default to.
#
# The synonym is not removed from the user's vocabulary; it is normalized
# out of the FRAME's. new_regression_frame() canonicalizes on the way in,
# .frame_vcov_kind() canonicalizes on the way out (for frames built by
# hand or by older code), and .validate_info() asserts the closed set.
.MODEL_VCOV_KIND <- "model"

# The closed vocabulary of info$vcov_kind, DERIVED rather than typed: it
# is the compute layer's estimator set (minus the "classical" synonym,
# which normalizes to the canon) plus the three class-native defaults no
# spicy estimator produces -- estimatr's own HC (`robust`), the Bayesian
# posterior, and survey's design-based linearization. A function, not a
# constant, so it does not depend on which file R sources first.
.frame_vcov_kinds <- function() {
  unique(c(
    .MODEL_VCOV_KIND,
    setdiff(.VCOV_COMPUTE_MODES, "classical"),
    # estimatr::lm_robust / iv_robust: the fit carries its own HC.
    "robust",
    # rstanarm / brms: the uncertainty comes from the draws.
    "posterior",
    # survey::svyglm / svyolr / svycoxph: the design is the authority.
    "survey-Taylor"
  ))
}

# Normalize one vcov_kind value: a missing one is the model-based
# default, and "classical" IS the model-based default under its older
# name. Anything else passes through untouched -- an unknown token is
# the validator's business, not this function's.
.canon_vcov_kind <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x)) {
    return(.MODEL_VCOV_KIND)
  }
  x <- as.character(x)
  if (identical(x, "classical")) .MODEL_VCOV_KIND else x
}

# The vcov_kind of a frame, read through the canon. THE accessor: every
# consumer that used to write `frame$info$vcov_kind %||% <a literal>`
# calls this instead, so the default cannot be spelled two ways again.
.frame_vcov_kind <- function(frame) {
  .canon_vcov_kind(frame$info$vcov_kind)
}

# TRUE when a token -- an argument the user passed or a field read off a
# frame -- names the model's own variance rather than a re-derived one.
.is_model_vcov <- function(x) {
  identical(.canon_vcov_kind(x), .MODEL_VCOV_KIND)
}


# Default `info$extras` skeleton: the keys common to (nearly) every frame.
# Method-specific extras (smooth_terms, random-effect engine, zero-inflation
# component, ...) are merged on top by new_regression_frame().
default_extras <- function() {
  list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = NULL,
    exp_applied = FALSE,
    exp_header = NA_character_
  )
}

# Canonical empty `info$random_effects` for non-mixed (or RE-less) fits. One
# shape everywhere -- key set matches the populated form built by the
# mixed-effects methods (variance_components / icc / icc_omitted / method /
# null_lrt) -- so consumers never NULL-deref `$icc` (NA_real_ vs NULL) or
# `$variance_components`. `icc_omitted` names WHY the ICC is NA when the
# reason is one the reader can act on (see .merMod_icc_omitted_reason);
# NA_character_ otherwise, including here, where there is no ICC to explain.
empty_random_effects <- function() {
  list(
    variance_components = data.frame(),
    icc = NA_real_,
    icc_omitted = NA_character_,
    method = NA_character_,
    null_lrt = NULL
  )
}

# Low-level constructor for the `spicy_regression_frame` S3 object: the single
# place that assembles a {coefs, info} frame, normalizes info$supports /
# info$extras against their defaults, sets the object class, and attaches the
# two schema attributes (spicy_frame_version, fit). Every as_regression_frame.*
# method ends with a call to this, so the object's structure + schema contract
# live in exactly one location. Pairs with validate_regression_frame() per the
# standard new_<class>() / validate_<class>() constructor convention.
new_regression_frame <- function(coefs, info, fit) {
  .assert_no_reserved_residual_group(info$random_effects, fit)
  info$supports <- utils::modifyList(
    default_supports(),
    info$supports %||% list()
  )
  info$extras <- utils::modifyList(default_extras(), info$extras %||% list())
  # One spelling of the model-based default reaches every consumer,
  # whatever the builder was handed. See .MODEL_VCOV_KIND.
  info$vcov_kind <- .canon_vcov_kind(info$vcov_kind)
  frame <- structure(
    list(coefs = coefs, info = info),
    class = "spicy_regression_frame",
    spicy_frame_version = spicy_frame_version(),
    fit = fit
  )
  # ---- The CONSTRUCTOR boundary (validation site 1 of 2) ------------------
  # Every one of the ~34 frame constructions in the package passes through
  # here, including the ones a per-class method reaches by calling another
  # method directly rather than through the generic (negbin -> .glm,
  # tobit -> .survreg, glm.nb-style fixest -> .lm). A schema violation is
  # therefore attributed to the method that CREATED it, at the line that
  # created it, rather than surfacing later as an unrelated rendering
  # anomaly downstream (4ff93cda is the bug class this exists to stop).
  #
  # This site cannot be the only one: the methods that keep editing their
  # frame after this returns (negbin, tobit, and the five that attach
  # event counts) are seen here only in their PRE-mutation state. Their
  # final state is checked at the mutation sites themselves and again at
  # the dispatch boundary, as_regression_frame_validated(). See that
  # function for the cost measurement.
  validate_regression_frame(frame)
  frame
}

# "Residual" is not a name in the variance-components frame, it is a KEY.
# Every mixed engine writes the residual row as group = "Residual",
# term = "", and every consumer reads that string back to find the
# residual: the SE / CI walks (nlme, glmmTMB), the ICC kernel
# (`setdiff(unique(group), "Residual")`), the block sort, the null-model
# LR test, the footer panel. A grouping factor a user happens to have
# named `Residual` therefore does not merely look like the residual -- it
# IS the residual as far as those seven readers are concerned.
#
# What that produced, measured on `lme(distance ~ age, random = ~ 1 |
# Residual)`: the group's variance row (4.47) rendered with the RESIDUAL's
# interval, [1.50, 2.79] -- an interval that does not contain its own
# estimate -- because the name-keyed branch of the SE walk fired for both
# rows. The ICC went silently NA on every engine, since subtracting the
# reserved key left no grouping factor at all.
#
# Disambiguating would mean giving the residual an internal key no data
# value can collide with and migrating all seven readers plus five
# engines onto it: a change to the frame contract, not a guard. Fixing
# only the walk that was caught would leave the ICC, the sort and the
# footer keyed on the collision and hide the rest of the damage. So the
# frame refuses to be built, at the one place every engine passes
# through, and says which word is taken and what to do about it. The
# residual row itself is exempt by its empty term -- that is what marks
# it in all five engines.
.assert_no_reserved_residual_group <- function(random_effects, fit) {
  vc <- random_effects$variance_components
  if (!is.data.frame(vc) || nrow(vc) == 0L) {
    return(invisible(NULL))
  }
  if (!all(c("group", "term") %in% names(vc))) {
    return(invisible(NULL)) # nocov  (schema guarantees both columns)
  }
  hit <- !is.na(vc$group) & vc$group == "Residual" & nzchar(vc$term %||% "")
  if (!any(hit)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        paste0(
          "A grouping factor of this `%s` fit is named \"Residual\", ",
          "which spicy reserves for the residual variance."
        ),
        class(fit)[1L]
      ),
      "i" = paste0(
        "The random-effects table keys every row on its grouping ",
        "factor, and \"Residual\" is the key of the residual row ",
        "itself: the two would share one identity, one interval and ",
        "one ICC."
      ),
      "i" = "Rename the grouping variable and refit."
    ),
    class = "spicy_unsupported"
  )
}

#' Print method for internal regression frames
#'
#' @description
#' Prints a compact one-glance summary of a `spicy_regression_frame`
#' (the internal intermediate representation behind
#' [table_regression()]): model class, sample size, coefficient
#' dimensions, family / link, CI method, and the capability flags the
#' frame advertises.
#'
#' @param x A `spicy_regression_frame` object.
#' @param ... Additional arguments (currently ignored).
#'
#' @return Invisibly returns `x`.
#'
#' @seealso [table_regression()]
#' @keywords internal
#' @export
print.spicy_regression_frame <- function(x, ...) {
  info <- x$info
  fam <- info$family
  cat(sprintf(
    "<spicy_regression_frame> %s  (n = %s)\n",
    info$class %||% "?",
    format(info$n_obs %||% NA)
  ))
  cat(sprintf(
    "  coefs: %d rows x %d cols | family: %s / %s | ci: %s\n",
    nrow(x$coefs),
    ncol(x$coefs),
    fam$family %||% "?",
    fam$link %||% "?",
    info$ci_method %||% "?"
  ))
  on_flags <- names(Filter(isTRUE, info$supports))
  cat(sprintf(
    "  supports: %s\n",
    if (length(on_flags)) paste(on_flags, collapse = ", ") else "(none)"
  ))
  invisible(x)
}

# Type predicate for the frame object.
is_regression_frame <- function(x) inherits(x, "spicy_regression_frame")


# ---- The generic ----------------------------------------------------------

# as_regression_frame(fit, ...) -> list(coefs = tibble, info = list)
#
# Returns the spicy-standardized frame for one fit. Per-class methods do the
# extraction; the rest of the pipeline (alignment, AME orchestration, body
# build, render) is class-agnostic and reads from the returned object only.
#
# Per design doc §2, the return value carries two attributes:
#   * spicy_frame_version: schema version string ("1" today).
#   * fit                : reference to the original fit object; read by
#                          AME orchestration, refit standardization, and
#                          nested LRT downstream. Stripped on
#                          as.data.frame() / clipboard / Excel / Word
#                          serialization paths (§12.1).
#
# The generic itself is NOT exported per Q2 settlement: it stays internal
# throughout 0.x. Tests reach it via `spicy:::as_regression_frame()`. The
# per-class methods below carry `@export` because roxygen treats that as
# "register the S3 dispatch via S3method() in NAMESPACE" -- it does NOT
# add the method name to the user-facing namespace.
#'
#' @keywords internal
#' @noRd
as_regression_frame <- function(fit, ...) {
  # R's S3 dispatch on NULL is special: UseMethod() on NULL does not fall
  # through to as_regression_frame.default() (it errors with "no applicable
  # method"). Handle NULL explicitly here so the user-facing error is the
  # spicy_unsupported_class one, not R's cryptic dispatch error.
  if (is.null(fit)) {
    return(as_regression_frame.default(fit, ...))
  }
  # A subclass the serving method was not written for (blme, gamlss...).
  .refuse_inherited_subclass(fit)
  UseMethod("as_regression_frame")
}

# ---- The DISPATCH boundary ------------------------------------------------
#
# The validating front door to the generic above, and the ONLY way the
# pipeline is allowed to obtain a frame: table_regression() (the
# orchestrator loop) and table_regression_uv() (per wrapped fit) both
# call this, never `as_regression_frame()` directly.
#
# Why the check is here and not one line higher, inside the generic:
# UseMethod() returns from the generic's own frame, so nothing written
# after it ever runs, and moving the dispatch into a shim so the check
# could follow it would strip the literal `UseMethod` call out of
# `body(as_regression_frame)`. utils:::findGeneric() reads exactly that
# body to decide whether a function is an S3 generic -- and with it gone
# `utils::getS3method("as_regression_frame", cl)` stops resolving the
# family (which is how classify_unsupported_lm_class() decides a class
# is supported at all), while `methods("as_regression_frame")` -- which
# the registry test reads -- starts warning
# "appears not to be S3 generic". Measured, not assumed: with the shim
# in place every supported model was rejected as unsupported. So the
# generic stays a textbook generic and the boundary sits around it.
#
# What this site catches that new_regression_frame() cannot: a frame
# that never passed through the constructor at all -- a hand-built one,
# or one from an `as_regression_frame()` method registered outside this
# package -- and the final, post-mutation state of the methods that keep
# editing their frame after construction.
#
# Measured cost: ~345 us per call on a typical lm frame (9 coef rows),
# ~330 us on a 31-row glm frame -- flat in nrow(coefs), because the work
# is ~30 column and field checks, not a row scan. One
# table_regression(lm) call is ~90 ms, so the whole validation budget is
# well under 1% of a table.
as_regression_frame_validated <- function(
  fit,
  ...,
  fallback = NULL,
  df = NULL
) {
  # A class without a method, read by its tidier under `fallback`
  # (R/regression_frame_fallback.R). `df` is refused for it upstream.
  if (!is.null(fallback) && .needs_fallback(fit)) {
    return(.fallback_frame(fit, fallback, ...))
  }
  # Under `df` the rows skip their Satterthwaite df (.df_in_force()).
  if (!is.null(df)) {
    df_set_before <- .df_state$set
    .df_state$set <- TRUE
    on.exit(.df_state$set <- df_set_before, add = TRUE)
  }
  # The fit statistics the table shows (.fit_stat_shown()).
  shown <- list(...)[["show_fit_stats"]]
  if (!is.null(shown)) {
    shown_before <- .fit_stats_state$tokens
    .fit_stats_state$tokens <- shown
    on.exit(.fit_stats_state$tokens <- shown_before, add = TRUE)
  }
  # A table without random-effect rows (.re_rows_hidden()).
  if (isFALSE(list(...)[["show_re"]])) {
    re_hidden_before <- .re_rows_state$hidden
    .re_rows_state$hidden <- TRUE
    on.exit(.re_rows_state$hidden <- re_hidden_before, add = TRUE)
  }
  # A bundle of fits hands `df` to the frame of each fit, and is not
  # tested again itself.
  if (inherits(fit, "spicy_screen")) {
    frame <- as_regression_frame(fit, ..., df = df)
    validate_regression_frame(frame)
    return(.unestimated_coefs(frame))
  }
  # A fit that did not converge, by its own verdict
  # (R/regression_convergence.R): the note, the warning, and its
  # anonymous "NaNs produced" muted.
  problems <- .convergence_problems(fit)
  frame <- .mute_nan_warnings(
    length(problems) > 0L,
    as_regression_frame(fit, ...)
  )
  frame <- .disclose_nonconvergence(frame, problems, fit)
  validate_regression_frame(frame)
  frame <- .unestimated_coefs(frame)
  if (is.null(df)) {
    return(frame)
  }
  # The distribution the user set (R/regression_df.R).
  a <- list(...)
  .apply_df_to_frame(
    frame,
    df,
    fit,
    vcov = a[["vcov"]] %||% "classical",
    cluster = a[["cluster"]],
    cluster_name = a[["cluster_name"]],
    ci_level = a[["ci_level"]] %||% 0.95
  )
}

# A coefficient the fit could not estimate (an aliased column, a level
# without observations) has no SE, statistic, p or interval, whatever
# the class's own accessors return beside it: vcov.coxph() puts 0 on the
# row and column of an NA coefficient, which printed "SE 0.00" next to a
# dashed estimate. Asked once here, for every class, and the model gets
# the rank-deficiency note an lm gets. A mixed frame keeps its own flag,
# which says that the random part is singular.
.unestimated_coefs <- function(frame) {
  cf <- frame$coefs
  gone <- is.na(cf$estimate) & !cf$is_ref
  if (!any(gone)) {
    return(frame)
  }
  cols <- c(
    "std_error",
    "ci_lower",
    "ci_upper",
    "statistic",
    "p_value",
    "df",
    "df_residual",
    "pd",
    "test_type"
  )
  for (col in intersect(cols, names(cf))) {
    cf[[col]][gone] <- NA
  }
  frame$coefs <- cf
  # Only a coefficient (a B row) makes the model rank-deficient: a beta,
  # AME or estimand row can be empty in a full-rank fit
  # (`standardized = "pseudo"` on a Poisson glm).
  if (!.is_mixed_frame(frame) && .frame_has_dropped_coefs(frame)) {
    frame$info$extras$has_singular <- TRUE
  }
  frame
}

#' Default `as_regression_frame()` method (unsupported class fallback).
#'
#' Aborts with a structured message naming the offending class and
#' pointing the user at the issue tracker. Per Q2 there is no public
#' extension contract in the 0.x cycle.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.default <- function(fit, ...) {
  cls <- if (is.null(fit)) "NULL" else paste(class(fit), collapse = "/")
  spicy_abort(
    c(
      sprintf(
        "table_regression() does not support model class %s.",
        sQuote(cls)
      ),
      "i" = paste0(
        "Supported classes today: ",
        paste(.supported_models_registry()$class, collapse = ", "),
        ". Robust mixed (robustlmm) and Bayesian-hierarchical (MCMCglmm) ",
        "are on the 2026-2027 roadmap."
      ),
      "i" = paste0(
        "If you would like to see support for ",
        sQuote(cls),
        ", ",
        "please open an issue: ",
        "https://github.com/amaltawfik/spicy/issues"
      )
    ),
    class = "spicy_unsupported_class"
  )
}


# ---- Schema validator -----------------------------------------------------

# Checks that `frame` matches the schema documented in
# dev/design_as_regression_frame.md §§3-4. Returns invisibly TRUE on
# success; aborts with a structured message naming the violated field on
# failure.
#
# Required `coefs` columns (with types):
#   term            chr
#   parent_var      chr
#   label           chr
#   factor_level_pos int
#   is_ref          lgl
#   estimate_type   chr  (values restricted to "B", "beta", "ame")
#   estimate        dbl
#   std_error       dbl
#   ci_lower        dbl
#   ci_upper        dbl
#
# Optional `coefs` columns (type-checked if present):
#   outcome_level   chr
#   df              dbl
#   df_residual     dbl  (the second df of an F; NA elsewhere)
#   statistic       dbl
#   p_value         dbl
#   pd              dbl
#   row_extras      list
#
# Required `info` fields:
#   class           chr
#   family          list (with $family chr, $link chr)
#   dv              chr
#   n_obs           int / dbl
#   weights_kind    chr  (one of "none", "frequency", "sampling", "case")
#   fit_stats       list (must contain nobs)
#   vcov_kind       chr  (one of .frame_vcov_kinds(); read through
#                         .frame_vcov_kind(), which normalizes the
#                         historical "classical" to the canon "model")
#   vcov_label      chr
#   ci_level        dbl (in (0, 1))
#   ci_method       chr
#   supports        list (with all six logical fields)
#   extras          list
#
# Optional `info` fields (type-checked if present):
#   dv_label        chr
#   n_groups        named int vector OR NULL
#   random_effects  list OR NULL
#
# Set by table_regression() after validation, never by a frame method:
#   dv_display      chr  (the outcome as the table names it under
#                         `labels`, decision 54)
#
# Required attributes:
#   spicy_frame_version chr (must equal the current version)
#   fit                 (any) -- presence checked, not type
#
# @keywords internal
# @noRd
validate_regression_frame <- function(frame) {
  # ---- Type ---------------------------------------------------------------
  if (!inherits(frame, "spicy_regression_frame")) {
    spicy_abort(
      "Invalid regression frame: not a <spicy_regression_frame> object.",
      class = "spicy_invalid_frame"
    )
  }
  # ---- Top-level structure ------------------------------------------------
  if (!is.list(frame) || is.null(names(frame))) {
    spicy_abort(
      "Invalid regression frame: must be a named list.",
      class = "spicy_invalid_frame"
    )
  }
  required_top <- c("coefs", "info")
  missing_top <- setdiff(required_top, names(frame))
  if (length(missing_top) > 0L) {
    spicy_abort(
      c(
        "Invalid regression frame: missing top-level slot(s).",
        "x" = paste("missing:", paste(missing_top, collapse = ", "))
      ),
      class = "spicy_invalid_frame"
    )
  }

  # ---- Attributes ---------------------------------------------------------
  ver <- attr(frame, "spicy_frame_version")
  if (is.null(ver)) {
    spicy_abort(
      c(
        "Invalid regression frame: missing attribute 'spicy_frame_version'.",
        "i" = paste0(
          "Set attr(frame, 'spicy_frame_version') <- spicy_frame_version() ",
          "at the end of the per-class method."
        )
      ),
      class = "spicy_invalid_frame"
    )
  }
  if (!identical(ver, spicy_frame_version())) {
    spicy_abort(
      c(
        sprintf(
          "Regression frame schema version mismatch: got '%s', expected '%s'.",
          ver,
          spicy_frame_version()
        ),
        "i" = paste0(
          "If you are running an external as_regression_frame() method ",
          "written for an older spicy, update the method to match the ",
          "current schema (see dev/design_as_regression_frame.md)."
        )
      ),
      class = "spicy_invalid_frame"
    )
  }
  if (!"fit" %in% names(attributes(frame))) {
    spicy_abort(
      c(
        "Invalid regression frame: missing attribute 'fit'.",
        "i" = paste0(
          "Set attr(frame, 'fit') <- fit at the end of the per-class ",
          "method. Downstream AME and refit-standardization paths read ",
          "from this attribute."
        )
      ),
      class = "spicy_invalid_frame"
    )
  }

  # ---- coefs tibble -------------------------------------------------------
  .validate_coefs(frame$coefs)

  # ---- info list ----------------------------------------------------------
  .validate_info(frame$info)

  invisible(TRUE)
}


# Internal: coefs-specific schema checks. Split out for readability.
.validate_coefs <- function(coefs) {
  if (!is.data.frame(coefs)) {
    spicy_abort(
      "Invalid regression frame: `coefs` must be a data.frame / tibble.",
      class = "spicy_invalid_frame"
    )
  }

  required_cols <- c(
    "term",
    "parent_var",
    "label",
    "factor_level_pos",
    "is_ref",
    "estimate_type",
    "estimate",
    "std_error",
    "ci_lower",
    "ci_upper"
  )
  missing_cols <- setdiff(required_cols, names(coefs))
  if (length(missing_cols) > 0L) {
    spicy_abort(
      c(
        "Invalid regression frame: `coefs` missing required column(s).",
        "x" = paste("missing:", paste(missing_cols, collapse = ", "))
      ),
      class = "spicy_invalid_frame"
    )
  }

  # Type checks for required columns. Per-column to give actionable errors.
  type_specs <- list(
    term = "character",
    parent_var = "character",
    label = "character",
    factor_level_pos = "integer",
    is_ref = "logical",
    estimate_type = "character",
    estimate = "double",
    std_error = "double",
    ci_lower = "double",
    ci_upper = "double"
  )
  for (col in names(type_specs)) {
    expected <- type_specs[[col]]
    actual <- typeof(coefs[[col]])
    if (!identical(actual, expected)) {
      spicy_abort(
        c(
          sprintf(
            "Invalid regression frame: `coefs$%s` has wrong type.",
            col
          ),
          "x" = sprintf("expected %s, got %s", expected, actual)
        ),
        class = "spicy_invalid_frame"
      )
    }
  }

  # Optional columns: type-check only if present. Skipping checks on a
  # missing optional column is the contract -- per-class methods may
  # legitimately omit them.
  optional_specs <- list(
    outcome_level = "character",
    df = "double",
    df_residual = "double",
    statistic = "double",
    p_value = "double",
    pd = "double",
    test_type = "character",
    model_term = "character",
    row_extras = "list"
  )
  for (col in names(optional_specs)) {
    if (col %in% names(coefs)) {
      expected <- optional_specs[[col]]
      actual <- typeof(coefs[[col]])
      if (!identical(actual, expected)) {
        spicy_abort(
          c(
            sprintf(
              "Invalid regression frame: optional `coefs$%s` has wrong type.",
              col
            ),
            "x" = sprintf("expected %s, got %s", expected, actual)
          ),
          class = "spicy_invalid_frame"
        )
      }
    }
  }

  # Restricted values for estimate_type. Canonical vocabulary (all
  # lowercase): c("B", "beta", "ame") for coefficient / standardized /
  # average-marginal-effect rows, "vc" for random-effect variance
  # components, the partial-effect-size tokens ("partial_f2",
  # "partial_eta2", "partial_omega2", "partial_chi2", "partial_f")
  # emitted by extract_partial_effect_rows(), and the causal survival estimands
  # ("rmst", "risk_diff") that .coxph_estimand_rows() /
  # .survreg_estimand_rows() rbind onto coefs before the frame is
  # constructed (regression_frame_survival.R). The legacy uppercase
  # "AME" emitted by extract_lm_phase1() has been normalized to "ame".
  allowed_types <- c(
    "B",
    "beta",
    "ame",
    "vc",
    # Smooth terms of a GAM: the edf, with mgcv's approximate test.
    "edf",
    "partial_f2",
    "partial_eta2",
    "partial_omega2",
    "partial_chi2",
    "partial_f",
    "rmst",
    "risk_diff"
  )
  bad_types <- setdiff(unique(coefs$estimate_type), allowed_types)
  if (length(bad_types) > 0L) {
    spicy_abort(
      c(
        "Invalid regression frame: `coefs$estimate_type` contains unknown token(s).",
        "x" = paste("unknown:", paste(bad_types, collapse = ", ")),
        "i" = paste(
          "Allowed values:",
          paste(allowed_types, collapse = ", ")
        )
      ),
      class = "spicy_invalid_frame"
    )
  }

  # is_ref rows must have NA estimate (en-dash placeholder). Catching this
  # here prevents downstream rendering anomalies where a non-NA estimate
  # in a reference row would be silently dropped.
  if (any(coefs$is_ref & !is.na(coefs$estimate))) {
    spicy_abort(
      c(
        "Invalid regression frame: `coefs` has reference row(s) with non-NA estimate.",
        "i" = "Reference rows must have estimate = NA_real_ (en-dash placeholder)."
      ),
      class = "spicy_invalid_frame"
    )
  }

  invisible(TRUE)
}


# Internal: info-specific schema checks. Split out for readability.
.validate_info <- function(info) {
  if (!is.list(info) || is.null(names(info))) {
    spicy_abort(
      "Invalid regression frame: `info` must be a named list.",
      class = "spicy_invalid_frame"
    )
  }

  required_info <- c(
    "class",
    "family",
    "dv",
    "n_obs",
    "weights_kind",
    "fit_stats",
    "vcov_kind",
    "vcov_label",
    "ci_level",
    "ci_method",
    "supports",
    "extras"
  )
  missing_info <- setdiff(required_info, names(info))
  if (length(missing_info) > 0L) {
    spicy_abort(
      c(
        "Invalid regression frame: `info` missing required field(s).",
        "x" = paste("missing:", paste(missing_info, collapse = ", "))
      ),
      class = "spicy_invalid_frame"
    )
  }

  # Scalar string fields
  for (field in c(
    "class",
    "dv",
    "vcov_kind",
    "vcov_label",
    "ci_method",
    "weights_kind"
  )) {
    val <- info[[field]]
    # A fit read by its tidier (`fallback`) may have no readable outcome.
    na_ok <- identical(field, "dv") &&
      is.list(info$extras) &&
      !is.null(info$extras$fallback)
    if (!is.character(val) || length(val) != 1L || (is.na(val) && !na_ok)) {
      spicy_abort(
        c(
          sprintf(
            "Invalid regression frame: `info$%s` must be a length-1 non-NA character.",
            field
          )
        ),
        class = "spicy_invalid_frame"
      )
    }
  }

  # vcov_kind vocabulary. Asserted through the canon, so the historical
  # "classical" spelling of the model-based default passes -- a frame
  # built by older code or by hand is valid, and .frame_vcov_kind() gives
  # its consumers the canonical reading. What this refuses is a token
  # from no vocabulary at all, which is how a mislabeled variance
  # reaches a footer.
  allowed_vcov <- .frame_vcov_kinds()
  if (!.canon_vcov_kind(info$vcov_kind) %in% allowed_vcov) {
    spicy_abort(
      c(
        sprintf(
          "Invalid regression frame: `info$vcov_kind` = %s is not a recognized value.",
          sQuote(info$vcov_kind)
        ),
        "i" = paste("Allowed:", paste(allowed_vcov, collapse = ", "))
      ),
      class = "spicy_invalid_frame"
    )
  }

  # weights_kind vocabulary
  allowed_weights <- c("none", "frequency", "sampling", "case")
  if (!info$weights_kind %in% allowed_weights) {
    spicy_abort(
      c(
        sprintf(
          "Invalid regression frame: `info$weights_kind` = %s is not a recognized value.",
          sQuote(info$weights_kind)
        ),
        "i" = paste(
          "Allowed:",
          paste(allowed_weights, collapse = ", ")
        )
      ),
      class = "spicy_invalid_frame"
    )
  }

  # n_obs: positive integer or numeric
  if (
    !is.numeric(info$n_obs) ||
      length(info$n_obs) != 1L ||
      is.na(info$n_obs) ||
      info$n_obs <= 0
  ) {
    spicy_abort(
      "Invalid regression frame: `info$n_obs` must be a positive scalar.",
      class = "spicy_invalid_frame"
    )
  }

  # ci_level in (0, 1)
  cl <- info$ci_level
  if (!is.numeric(cl) || length(cl) != 1L || is.na(cl) || cl <= 0 || cl >= 1) {
    spicy_abort(
      "Invalid regression frame: `info$ci_level` must be a scalar in (0, 1).",
      class = "spicy_invalid_frame"
    )
  }

  # family: list with $family and $link
  fam <- info$family
  if (!is.list(fam) || is.null(fam$family) || is.null(fam$link)) {
    spicy_abort(
      c(
        "Invalid regression frame: `info$family` must be a list with $family and $link.",
        "i" = paste0(
          "Example: list(family = 'gaussian', link = 'identity'). ",
          "For lm: family = 'gaussian', link = 'identity'."
        )
      ),
      class = "spicy_invalid_frame"
    )
  }

  # fit_stats: list, must contain nobs
  fs <- info$fit_stats
  if (!is.list(fs)) {
    spicy_abort(
      "Invalid regression frame: `info$fit_stats` must be a list.",
      class = "spicy_invalid_frame"
    )
  }
  if (!"nobs" %in% names(fs)) {
    spicy_abort(
      "Invalid regression frame: `info$fit_stats$nobs` is required.",
      class = "spicy_invalid_frame"
    )
  }

  # supports: list with six required logical fields
  sp <- info$supports
  if (!is.list(sp)) {
    spicy_abort(
      "Invalid regression frame: `info$supports` must be a list.",
      class = "spicy_invalid_frame"
    )
  }
  # Single source of truth: the supports field set IS whatever
  # default_supports() declares (so adding a flag there auto-updates the
  # validator + every method via new_regression_frame()'s normalization).
  required_supports <- names(default_supports())
  missing_supports <- setdiff(required_supports, names(sp))
  if (length(missing_supports) > 0L) {
    spicy_abort(
      c(
        "Invalid regression frame: `info$supports` missing required field(s).",
        "x" = paste("missing:", paste(missing_supports, collapse = ", "))
      ),
      class = "spicy_invalid_frame"
    )
  }
  for (field in required_supports) {
    if (
      !is.logical(sp[[field]]) ||
        length(sp[[field]]) != 1L ||
        is.na(sp[[field]])
    ) {
      spicy_abort(
        sprintf(
          "Invalid regression frame: `info$supports$%s` must be a length-1 non-NA logical.",
          field
        ),
        class = "spicy_invalid_frame"
      )
    }
  }

  # extras: list (may be empty); ensures forward-compatibility for
  # class-specific oddities documented in design doc §9 Q5.
  if (!is.list(info$extras)) {
    spicy_abort(
      "Invalid regression frame: `info$extras` must be a list (possibly empty).",
      class = "spicy_invalid_frame"
    )
  }

  # Optional info fields: type-check if present.
  if ("dv_label" %in% names(info) && !is.null(info$dv_label)) {
    if (!is.character(info$dv_label) || length(info$dv_label) != 1L) {
      spicy_abort(
        "Invalid regression frame: optional `info$dv_label` must be length-1 character or NULL.",
        class = "spicy_invalid_frame"
      )
    }
  }
  if ("n_groups" %in% names(info) && !is.null(info$n_groups)) {
    if (!is.numeric(info$n_groups) || is.null(names(info$n_groups))) {
      spicy_abort(
        "Invalid regression frame: optional `info$n_groups` must be a named numeric vector or NULL.",
        class = "spicy_invalid_frame"
      )
    }
  }
  if ("random_effects" %in% names(info) && !is.null(info$random_effects)) {
    if (!is.list(info$random_effects)) {
      spicy_abort(
        "Invalid regression frame: optional `info$random_effects` must be a list or NULL.",
        class = "spicy_invalid_frame"
      )
    }
  }

  invisible(TRUE)
}


# Phase 7c19: LR test vs no-random-effects model.
#
# Stata `mixed` / `melogit` / `mepoisson` print a single line at the
# bottom of the output:
#
#   LR test vs. linear regression: chibar2(01) = 121.07
#                                Prob >= chibar2 = 0.0000
#
# It answers the publication-substantive question "are the random
# effects needed at all?" The statistic is
#
#   LRT = 2 * ( logLik(fit_full) - logLik(fit_null) )
#
# where fit_null is an `lm` / `glm` / `gls` fit on the same data
# without any random effects. The p-value uses the chi-bar-squared
# correction (Self & Liang 1987):
#
#   p_chibar2 = 0.5 * P( chi^2_q > LRT ),   LRT > 0
#   p_chibar2 = 1                           LRT = 0 (point mass)
#
# where q = number of free parameters in the random structure
# (variances + covariances per grouping factor). The factor 0.5
# accounts for the point mass at the boundary 0; this pragmatic
# halved-chi2(q) covers the joint several-parameter case without
# invoking the multi-component Stram-Lee (1994) mixture. (Stata's
# `mixed` halves only the single-parameter chibar2(01) case and
# prints the UN-halved chi2 with a "conservative" caveat for joint
# tests -- the halving here is spicy's own extension, not Stata's
# joint convention.) At a zero statistic the p-value is 1: half the
# null distribution is the point mass AT zero, so P(chibar2 >= 0)
# = 1 -- matching Stata's boundary output "Prob >= chibar2 = 1.0000".
#
# Returns a list(chi2, df, p_chibar2, family_label) or NULL when
# computation isn't possible (refit error, lme4 unavailable, etc.).
#
# lme4 / glmmTMB / nlme::lme / ordinal::clmm are handled via engine
# dispatch.
#
# LIKELIHOOD CONVENTION (2026-07-09, dev/re_lrt_ml_reml_finding.md):
# the test follows the FIT'S OWN estimator, matching
# lmerTest::ranova(), Stata mixed, and RLRsim. A Gaussian REML fit is
# compared on the REML likelihood to the fixed-effects-only model's
# REML likelihood (nlme::gls(method = "REML") -- nlme is a
# recommended package); ML fits (and glmer, always ML) compare on ML
# vs lm/glm as before. REML-LRT between models with identical fixed
# effects and nested random structures is valid (Morrell 1998).
# Previously REML fits were auto-refit with ML, which made the
# "(REML)" footer label describe the fit but not the statistic, and
# broke reproduction against ranova.
#
# REML log-likelihood of the fixed-effects-only Gaussian null model,
# via nlme::gls(method = "REML") on the same data. Prior weights (when
# the mixed fit carried any) enter as a fixed variance function --
# Var(e_i) = sigma^2 / w_i, i.e. varFixed(~ 1/w) -- which reproduces
# both lmerTest::ranova()'s weighted null and logLik(lm(w), REML=TRUE)
# exactly (cross-checked 2026-07-09). Returns NA_real_ when gls is
# unavailable or fails -- callers then return NULL (no LRT line)
# rather than printing a number under a wrong label.
#
# `lm_fit`: the null lm already fitted on the same data and weights. Its
# REML log-likelihood is read off it, without refitting gls (equal to
# gls's to 1e-15 on the test models, 2026-12-09). A rank-deficient lm
# and zero weights keep gls, which gives no value there (no LRT line).
.null_reml_loglik_lm <- function(null_f, data, weights = NULL, lm_fit = NULL) {
  if (
    !is.null(lm_fit) &&
      lm_fit$rank == length(stats::coef(lm_fit)) &&
      (is.null(weights) || all(weights > 0))
  ) {
    return(as.numeric(stats::logLik(lm_fit, REML = TRUE)))
  }
  # gls has no offset: it would fit another model.
  if (!is.null(attr(stats::terms(null_f), "offset"))) {
    return(NA_real_)
  }
  if (!requireNamespace("nlme", quietly = TRUE)) {
    return(NA_real_) # nocov
  }
  fit0 <- tryCatch(
    if (is.null(weights)) {
      nlme::gls(null_f, data = data, method = "REML")
    } else {
      vw <- .unused_column_name(".spicy_vw.", names(data))
      data[[vw]] <- 1 / weights
      nlme::gls(
        null_f,
        data = data,
        method = "REML",
        weights = nlme::varFixed(stats::as.formula(paste("~", vw)))
      )
    },
    error = function(e) NULL
  )
  if (is.null(fit0)) {
    return(NA_real_)
  }
  as.numeric(stats::logLik(fit0))
}


# The null model of the LR test: the registry key the footer resolves in
# the table language, its holes, and its English text (`family_label`,
# which the frame keeps, like its title prefix). The `.null_lrt_*()`
# helpers pick the key from the family and link tokens of the fit. A
# numeric hole (the theta of a negative binomial) stays a number in
# `family_args`: the footer formats it as the other numbers of the note,
# with the table's decimal mark. A family hole (`.re_null_family_hole()`)
# stays the title head of the family: the footer writes it in the table
# language, as the titles write the family.
.re_null_model <- function(key, ...) {
  args <- list(...)
  shown <- lapply(args, function(a) {
    if (is.numeric(a)) {
      .footer_num(a, 2L)
    } else if (inherits(a, "spicy_family_hole")) {
      .title_family_word(a, "en")
    } else {
      a
    }
  })
  list(
    family_label = do.call(sprintf, c(list(.spicy_strings[[key]]), shown)),
    family_key = key,
    family_args = args
  )
}

# The family of a null-model name, as a title head ("Negative-binomial").
.re_null_family_hole <- function(head) {
  structure(head, class = "spicy_family_hole")
}


.compute_null_model_lrt <- function(fit) {
  res <- tryCatch(
    {
      if (inherits(fit, "glmmTMB")) {
        .null_lrt_glmmTMB(fit)
      } else if (inherits(fit, "merMod")) {
        .null_lrt_merMod(fit)
      } else if (inherits(fit, "lme")) {
        .null_lrt_lme(fit)
      } else if (inherits(fit, "clmm")) {
        .null_lrt_clmm(fit)
      } else {
        NULL
      }
    },
    error = function(e) NULL
  )
  if (is.null(res)) {
    return(NULL)
  }
  # nocov start -- the per-engine helpers already guard df <= 0 / non-finite
  # chi^2 and return NULL upstream, so a non-NULL res is always well-formed.
  if (!is.finite(res$chi2) || !is.finite(res$df) || res$df <= 0L) {
    return(NULL)
  }
  # nocov end
  # A REML difference can be numerically infinitesimally negative when
  # the random structure explains nothing (singular fits): clamp the
  # statistic so the footer never prints "-0.00", and give the exact
  # boundary p (the point mass at zero makes P(chibar2 >= 0) = 1).
  res$chi2 <- max(0, res$chi2)
  res$p_chibar2 <- if (res$chi2 == 0) {
    1
  } else {
    0.5 * stats::pchisq(res$chi2, df = res$df, lower.tail = FALSE)
  }
  res
}


# Count the number of free parameters in lme4's random structure:
# per grouping factor, n * (n + 1) / 2 (lower triangle of the
# variance / covariance block).
.merMod_n_re_params <- function(fit) {
  vc <- tryCatch(lme4::VarCorr(fit), error = function(e) NULL)
  if (is.null(vc)) {
    return(NA_integer_) # nocov -- VarCorr never fails on a converged merMod
  }
  total <- 0L
  for (g in names(vc)) {
    n <- nrow(as.matrix(vc[[g]]))
    total <- total + n * (n + 1L) / 2L
  }
  total
}


# lme4 >= 1.1-37 moved findbars() / nobars() to the `reformulas` package and
# re-exports them with a once-per-session deprecation warning. Prefer the new
# home when installed (it is a hard dependency of those lme4 versions), fall
# back to the lme4 re-export otherwise.
.re_findbars <- function(x) {
  if (requireNamespace("reformulas", quietly = TRUE)) {
    reformulas::findbars(x)
  } else {
    suppressWarnings(lme4::findbars(x)) # nocov
  }
}

.re_nobars <- function(x) {
  if (requireNamespace("reformulas", quietly = TRUE)) {
    reformulas::nobars(x)
  } else {
    suppressWarnings(lme4::nobars(x)) # nocov
  }
}


# The name of a column added to a model frame for a refit: `base`, or
# `base` followed by a number when a column of the frame already has it,
# so that the added column can never take the place of a variable of the
# model.
.unused_column_name <- function(base, taken) {
  nm <- base
  k <- 0L
  while (nm %in% taken) {
    k <- k + 1L
    nm <- paste0(base, k)
  }
  nm
}


# The right-hand side `rhs` of a formula, rewritten to evaluate on the
# model frame `frame` of the fit: a call whose text names a column of the
# frame (`log(Days + 1)`, `factor(Days)`, `poly(Days, 2)`) becomes that
# column, as the frame holds it and not its variables. An offset column
# keeps its wrapper, so it stays an offset. Random-effect bars are kept
# as they are. With `offset = TRUE`, the `(offset)` column of an
# `offset =` argument is added as an offset term.
.rhs_on_frame <- function(rhs, frame, offset = FALSE) {
  cols <- names(frame)
  walk <- function(e) {
    if (!is.call(e)) {
      return(e)
    }
    if (deparse1(e) %in% cols) {
      col <- as.name(deparse1(e))
      return(
        if (identical(e[[1L]], as.name("offset"))) call("offset", col) else col
      )
    }
    if (as.character(e[[1L]])[1L] %in% c("|", "||")) {
      return(e)
    }
    for (i in seq_along(e)[-1L]) {
      e[[i]] <- walk(e[[i]])
    }
    e
  }
  out <- walk(rhs)
  if (offset && "(offset)" %in% cols) {
    out <- call("+", out, call("offset", as.name("(offset)")))
  }
  out
}


# The model without random effects of the LR test in the note was fitted
# and the fit failed: the note leaves the test out, and says why here. Not
# for a class or a family the test is not attempted for.
.warn_null_lrt_failed <- function(err) {
  spicy_warn(
    .once_message("null_lrt_failed", details = conditionMessage(err)),
    class = "spicy_fallback",
    spicy_once = "null_lrt_failed",
    spicy_detail = conditionMessage(err)
  )
}

# The text of a warning that table_regression() gives once per table
# (`spicy_once`). `names`, the labels of the models it concerns, NULL for
# a table of one model; `details`, the error of each of those models,
# each distinct one said once with the models it came from.
.once_message <- function(key, names = NULL, details = NULL) {
  which_models <- if (is.null(names)) {
    ""
  } else {
    paste0(" for ", paste(unique(names), collapse = ", "))
  }
  switch(
    key,
    null_lrt_failed = {
      head <- paste0(
        "The LR test of the random effects is left out of the note",
        which_models,
        ": the model without random effects could not be fitted."
      )
      if (is.null(names)) {
        return(c(head, "x" = details[[1L]]))
      }
      errs <- unique(details)
      by_err <- vapply(
        errs,
        function(d) {
          paste0(paste(unique(names[details == d]), collapse = ", "), ": ", d)
        },
        character(1)
      )
      c(head, stats::setNames(by_err, rep("x", length(by_err))))
    },
    nakagawa_null_failed = c(
      paste0(
        "The R-squared of Nakagawa is left empty",
        which_models,
        ": the null model of ",
        if (is.null(names)) "this model" else "a model",
        " with an offset could not be fitted without it."
      ),
      "i" = "Without it the R-squared would depend on the unit of the offset."
    ),
    glm_zero_weight_dispersion = paste0(
      "Observations with zero weight are not used to calculate the ",
      "dispersion",
      which_models,
      "."
    )
  )
}

.null_lrt_merMod <- function(fit) {
  if (!requireNamespace("lme4", quietly = TRUE)) {
    return(NULL)
  }
  fam <- tryCatch(stats::family(fit), error = function(e) NULL)
  # The null keeps the family AND the link: lm() is the null of a gaussian
  # identity fit only. A gaussian GLMM with another link (log, inverse)
  # is tested against the glm() of that family and link, like every other
  # glmer family.
  is_linear <- !is.null(fam) &&
    identical(fam$family, "gaussian") &&
    identical(fam$link, "identity")

  no_re_formula <- suppressWarnings(
    .re_nobars(stats::formula(fit, fixed.only = TRUE))
  )
  data <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (is.null(data)) {
    return(NULL) # nocov -- model.frame succeeds for a fitted merMod
  }

  # Likelihood follows the fit's estimator (ranova / Stata / RLRsim
  # convention): a REML lmer keeps its REML logLik and is compared to
  # the REML logLik of the null lm below; ML fits and glmer
  # (always ML) stay on ML.
  is_reml <- inherits(fit, "lmerMod") && isTRUE(lme4::isREML(fit))
  fit_full_ml <- fit

  # Refit against the model frame under a SAFE response name: a transformed
  # or matrix response (e.g. `cbind(incidence, size - incidence)`) exists in
  # the model frame only as its combined deparsed column, so re-evaluating
  # the original response expression there fails ("object 'incidence' not
  # found"). model.response() hands us the already-evaluated response.
  resp <- .unused_column_name(".spicy_response.", names(data))
  data[[resp]] <- stats::model.response(data)
  null_f <- tryCatch(
    stats::as.formula(
      paste(
        resp,
        "~",
        deparse1(
          .rhs_on_frame(no_re_formula[[3L]], data, offset = TRUE),
          backtick = TRUE
        )
      )
    ),
    error = function(e) NULL
  )
  if (is.null(null_f)) {
    return(NULL) # nocov
  }
  # Prior weights ride the model frame ("(weights)" column); the null
  # refit must carry them or its likelihood is not comparable -- the
  # unweighted null inflated chi2 (e.g. 103.91 vs ranova's 102.05 on
  # weighted sleepstudy). NULL for unweighted fits (lm/glm accept it).
  # Passed by value (do.call()): lm() and glm() look `weights` up in
  # `data` first, where a variable of the model named `w` would stand in
  # for the weights.
  w <- stats::model.weights(data)
  fit_null <- tryCatch(
    if (is_linear) {
      do.call(stats::lm, list(null_f, data = data, weights = w))
    } else {
      do.call(
        stats::glm,
        list(null_f, data = data, family = fam, weights = w)
      )
    },
    error = function(e) e
  )
  if (inherits(fit_null, "error")) {
    .warn_null_lrt_failed(fit_null)
    return(NULL)
  }

  ll_full <- as.numeric(stats::logLik(fit_full_ml))
  ll_null <- if (is_reml) {
    .null_reml_loglik_lm(null_f, data, weights = w, lm_fit = fit_null)
  } else {
    as.numeric(stats::logLik(fit_null))
  }
  if (!is.finite(ll_null)) {
    return(NULL)
  }
  chi2 <- 2 * (ll_full - ll_null)
  df_q <- .merMod_n_re_params(fit)
  if (is.na(df_q)) {
    return(NULL) # nocov -- .merMod_n_re_params is non-NA for a converged fit
  }

  fam_name <- fam$family %||% ""
  null_model <- if (is_linear) {
    .re_null_model("note_re_null_linear")
  } else if (
    identical(fam_name, "binomial") && !identical(fam$link, "probit")
  ) {
    # The titles of .merMod_glm_family_title(), one key each; a probit
    # keeps its own name through `note_re_null_family`.
    .re_null_model(switch(
      fam$link,
      logit = "note_re_null_logistic",
      cloglog = "note_re_null_cloglog",
      log = "note_re_null_log_binomial",
      "note_re_null_binomial"
    ))
  } else if (identical(fam_name, "poisson")) {
    .re_null_model("note_re_null_poisson")
  } else if (identical(fam_name, "gaussian")) {
    # A gaussian family with a link other than identity: `is_linear` took
    # the identity link above.
    .re_null_model("note_re_null_gaussian")
  } else if (identical(fam_name, "inverse.gaussian")) {
    .re_null_model("note_re_null_inverse_gaussian")
  } else if (identical(fam_name, "Gamma")) {
    .re_null_model("note_re_null_gamma")
  } else if (startsWith(fam_name, "Negative Binomial(")) {
    # glmer.nb: lme4 names the family with its theta, rounded to four
    # decimals; the null is refit at the theta itself.
    theta <- tryCatch(
      as.numeric(lme4::getME(fit, "glmer.nb.theta")),
      error = function(e) NA_real_
    )
    if (!is.finite(theta)) {
      # nocov start: getME() reads the theta of a glmer.nb fit and of a
      # glmer with MASS::negative.binomial(), the only fits named so.
      theta <- as.numeric(sub("^Negative Binomial\\((.*)\\)$", "\\1", fam_name))
      # nocov end
    }
    .re_null_model("note_re_null_negative_binomial", theta)
  } else {
    .re_null_model(
      "note_re_null_family",
      .merMod_glm_family_title_safe(fit, fam)
    )
  }
  c(list(chi2 = chi2, df = as.integer(df_q)), null_model)
}


# Pretty family label for the LRT footer line. Falls back to the
# bare family name when the title-case helper isn't available.
.merMod_glm_family_title_safe <- function(fit, fam) {
  if (exists(".merMod_glm_family_title", mode = "function", inherits = TRUE)) {
    out <- tryCatch(.merMod_glm_family_title(fit), error = function(e) {
      NA_character_
    })
    if (!is.na(out) && nzchar(out)) {
      return(tolower(out))
    }
  }
  fam$family %||% "regression"
}


# The key of the null model of each glmmTMB family the title names (see
# .GLMMTMB_FAMILY_LABELS); poisson, binomial, gaussian, inverse.gaussian
# and ordinal have their own arms below.
.GLMMTMB_NULL_KEYS <- c(
  Gamma = "note_re_null_gamma",
  nbinom1 = "note_re_null_nb1",
  nbinom2 = "note_re_null_nb",
  nbinom12 = "note_re_null_nb12",
  tweedie = "note_re_null_tweedie",
  beta = "note_re_null_beta",
  betabinomial = "note_re_null_beta_binomial",
  ordbeta = "note_re_null_ordered_beta",
  compois = "note_re_null_compois",
  combinomial = "note_re_null_combinomial",
  genpois = "note_re_null_genpois",
  bell = "note_re_null_bell",
  lognormal = "note_re_null_lognormal",
  t = "note_re_null_student_t",
  skewnormal = "note_re_null_skewnormal",
  truncated_poisson = "note_re_null_truncated_poisson",
  truncated_nbinom1 = "note_re_null_truncated_nb1",
  truncated_nbinom2 = "note_re_null_truncated_nb",
  truncated_compois = "note_re_null_truncated_compois",
  truncated_genpois = "note_re_null_truncated_genpois"
)

.null_lrt_glmmTMB <- function(fit) {
  if (!requireNamespace("glmmTMB", quietly = TRUE)) {
    return(NULL)
  }
  fam <- tryCatch(stats::family(fit), error = function(e) NULL)
  # Names the null only: the refit below keeps the family and its link.
  is_linear <- !is.null(fam) &&
    identical(fam$family, "gaussian") &&
    identical(fam$link, "identity")

  no_re_formula <- suppressWarnings(
    .re_nobars(stats::formula(fit, fixed.only = TRUE, component = "cond"))
  )
  data <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (is.null(data)) {
    return(NULL) # nocov -- model.frame succeeds for a fitted glmmTMB
  }

  # Safe response name: see the .null_lrt_merMod comment (a transformed or
  # matrix response only exists in the model frame as its combined column).
  # The formula glmmTMB keeps already holds an `offset =` argument as an
  # offset() term: its `(offset)` column is not added again.
  resp <- .unused_column_name(".spicy_response.", names(data))
  data[[resp]] <- stats::model.response(data)
  null_f <- tryCatch(
    stats::as.formula(
      paste(
        resp,
        "~",
        deparse1(
          .rhs_on_frame(no_re_formula[[3L]], data),
          backtick = TRUE
        )
      )
    ),
    error = function(e) NULL
  )
  if (is.null(null_f)) {
    return(NULL) # nocov
  }
  # ENGINE-NATIVE null: refit with glmmTMB itself, dropping only the
  # conditional random effects (which is what df_q counts below).
  # Same estimator (TMB), same REML flag, same weight convention --
  # glmmTMB weights MULTIPLY the log-likelihood (frequency weights),
  # they are not lm/lmer precision weights, so an lm/gls null is not
  # likelihood-comparable for weighted fits. The zi / dispersion
  # components stay in the null untouched. Cross-checked 2026-07-09:
  # reproduces the gls REML null and the glm ML null exactly for
  # unweighted fits, and gives nbinom / zero-inflated fits a valid
  # LRT (the old glm() null could not fit those families at all).
  w <- stats::model.weights(data)
  is_reml <- isTRUE(tryCatch(fit$modelInfo$REML, error = function(e) FALSE))
  args <- list(
    null_f,
    data = data,
    family = fit$modelInfo$family,
    REML = is_reml
  )
  zif <- tryCatch(fit$modelInfo$allForm$ziformula, error = function(e) NULL)
  dif <- tryCatch(fit$modelInfo$allForm$dispformula, error = function(e) NULL)
  if (!is.null(w)) {
    args$weights <- w
  }
  # The zi and dispersion formulas evaluate on the frame too.
  on_frame <- function(f) {
    f[[length(f)]] <- .rhs_on_frame(f[[length(f)]], data)
    f
  }
  if (!is.null(zif)) {
    args$ziformula <- on_frame(zif)
  }
  if (!is.null(dif)) {
    args$dispformula <- on_frame(dif)
  }
  fit_null <- tryCatch(
    suppressWarnings(do.call(glmmTMB::glmmTMB, args)),
    error = function(e) e
  )
  if (inherits(fit_null, "error")) {
    # From beta = 0, a log-binomial or inverse-link null can start outside
    # its parameter space (NaN likelihood): retry from the fitted fixed
    # effects, which the null shares column for column.
    args$start <- list(beta = unname(glmmTMB::fixef(fit)$cond))
    fit_null <- tryCatch(
      suppressWarnings(do.call(glmmTMB::glmmTMB, args)),
      error = function(e) e
    )
  }
  if (inherits(fit_null, "error")) {
    .warn_null_lrt_failed(fit_null)
    return(NULL)
  }

  ll_full <- as.numeric(stats::logLik(fit))
  ll_null <- as.numeric(stats::logLik(fit_null))
  if (!is.finite(ll_null)) {
    # Not constructible from package entry points: a glmmTMB null refit
    # that returns an object carries a finite logLik. Kept so a
    # degenerate refit yields "no LRT line" rather than NaN output.
    return(NULL) # nocov
  }
  chi2 <- 2 * (ll_full - ll_null)

  # Count random params in glmmTMB: VarCorr()$cond is a list of
  # per-grouping covariance matrices.
  vc <- tryCatch(glmmTMB::VarCorr(fit)$cond, error = function(e) NULL)
  if (is.null(vc)) {
    return(NULL) # nocov -- VarCorr$cond is non-NULL for a converged glmmTMB
  }
  df_q <- sum(vapply(
    vc,
    function(m) {
      n <- nrow(as.matrix(m))
      as.integer(n * (n + 1L) / 2L)
    },
    integer(1)
  ))
  if (df_q <= 0L) {
    return(NULL) # nocov -- a fitted random structure has >= 1 free parameter
  }

  # The null of a two-part fit keeps its zero part (the refit above passes
  # the ziformula through), so it is that two-part model without the
  # conditional random effects, named as the title names it:
  # "negative-binomial hurdle regression", "zero-inflated Poisson
  # regression". Named after the count family alone, a hurdle and a
  # zero-inflated fit read as tested against a plain count regression they
  # were never compared to. When the zi or dispersion formula has a random
  # term, the null keeps it too and is still a mixed model: no short name
  # says so in both languages, so the line gives the test without naming
  # its null.
  zi_disp_re <- any(vapply(
    fit$modelInfo$reTrms[c("zi", "disp")],
    function(r) length(r$cnms) > 0L,
    logical(1)
  ))
  if (zi_disp_re) {
    return(list(chi2 = chi2, df = df_q, unnamed = TRUE))
  }
  has_zi <- length(glmmTMB::fixef(fit)$zi) > 0L
  null_model <- if (has_zi) {
    is_hurdle <- .glmmTMB_is_hurdle(fam, has_zi)
    head_fam <- fam
    if (is_hurdle) {
      head_fam$family <- sub("^truncated_", "", fam$family)
    }
    .re_null_model(
      if (is_hurdle) "note_re_null_hurdle" else "note_re_null_zero_inflated",
      .re_null_family_hole(
        if (is_linear) "Linear" else .glmmTMB_family_label(head_fam)
      )
    )
  } else if (is_linear) {
    .re_null_model("note_re_null_linear")
  } else if (identical(fam$family, "ordinal")) {
    # The null of an ordinal glmmTMB is a cumulative-link model; named
    # as the clmm null is, so the two engines' footers read alike.
    .re_null_cumulative(fam$link)
  } else if (identical(fam$family, "poisson")) {
    .re_null_model("note_re_null_poisson")
  } else if (
    identical(fam$family, "binomial") && !identical(fam$link, "probit")
  ) {
    # Link-aware, with the keys of the merMod null above: the line reads
    # like the title and translates like lme4's.
    .re_null_model(switch(
      fam$link,
      logit = "note_re_null_logistic",
      cloglog = "note_re_null_cloglog",
      log = "note_re_null_log_binomial",
      "note_re_null_binomial"
    ))
  } else if (identical(fam$family, "binomial")) {
    .re_null_model("note_re_null_family", "probit")
  } else if (identical(fam$family, "gaussian")) {
    .re_null_model("note_re_null_gaussian")
  } else if (identical(fam$family, "inverse.gaussian")) {
    # nocov: glmmTMB has no inverse-Gaussian family (1.1.15).
    .re_null_model("note_re_null_inverse_gaussian") # nocov
  } else if (fam$family %in% names(.GLMMTMB_NULL_KEYS)) {
    # Named as the title names them, never by glmmTMB's family code, with
    # a key each so the name translates.
    .re_null_model(unname(.GLMMTMB_NULL_KEYS[fam$family]))
  } else {
    # nocov: every family of glmmTMB 1.1.15 is taken above, or has a key.
    .re_null_model("note_re_null_family", fam$family) # nocov
  }
  c(list(chi2 = chi2, df = df_q), null_model)
}


# clmm: the null is ordinal::clm() on the same fixed part, link and
# threshold structure, refitted on the model frame under a safe response
# name (see .null_lrt_merMod). clmm and clm both maximize the exact (or
# Laplace-approximated) likelihood, so their logLik values compare.
#
# The link of the null is the link clmm actually fitted
# (.clmm_fitted_link()), which is not the one its call names for cloglog
# and loglog on the single-random-intercept path (runehaubo/ordinal#76:
# there, clmm "loglog" on ordinal::wine has the logLik of glmmTMB's
# cloglog with the same random intercept). Refitted with the link of the
# call, that null was not nested in the model and the chi-bar-squared was
# wrong (12.35 instead of 10.19). Other random structures fit the link
# they name and keep it. When the fitted link cannot be told, no LR line
# is printed. The null keeps the name of the link the call asked for, as
# the title does.
.null_lrt_clmm <- function(fit) {
  null_link <- .clmm_fitted_link(fit)
  if (is.na(null_link)) {
    return(NULL)
  }
  data <- stats::model.frame(fit)
  fixed <- suppressWarnings(.re_nobars(stats::formula(fit)))
  resp <- .unused_column_name(".spicy_response.", names(data))
  data[[resp]] <- stats::model.response(data)
  null_f <- stats::as.formula(
    paste(
      resp,
      "~",
      deparse1(
        .rhs_on_frame(fixed[[3L]], data, offset = TRUE),
        backtick = TRUE
      )
    )
  )
  args <- list(
    null_f,
    data = data,
    link = null_link,
    threshold = fit$threshold
  )
  w <- stats::model.weights(data)
  if (!is.null(w)) {
    args$weights <- w
  }
  fit_null <- do.call(ordinal::clm, args)
  df_q <- sum(vapply(
    ordinal::VarCorr(fit),
    function(m) {
      n <- nrow(as.matrix(m))
      as.integer(n * (n + 1L) / 2L)
    },
    integer(1)
  ))
  c(
    list(
      chi2 = 2 *
        (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(fit_null))),
      df = df_q
    ),
    .re_null_cumulative(fit$link)
  )
}

# The cumulative-link null model, named by its link as the ordinal
# titles name it: logit, probit and cauchit are words and fill the hole
# of `note_re_null_cumulative`; cloglog and loglog are spelled out by
# keys of their own, which the table language translates whole.
.re_null_cumulative <- function(link) {
  link <- tolower(link)
  switch(
    link,
    cloglog = .re_null_model("note_re_null_cumulative_cloglog"),
    loglog = .re_null_model("note_re_null_cumulative_loglog"),
    .re_null_model("note_re_null_cumulative", link)
  )
}


.null_lrt_lme <- function(fit) {
  if (!requireNamespace("nlme", quietly = TRUE)) {
    return(NULL)
  }
  no_re_formula <- stats::formula(fit)
  data <- .nlme_get_data(fit)
  if (is.null(data)) {
    return(NULL) # the data of the fit cannot be found
  }

  # nlme::lme is Gaussian by spec. Likelihood follows the fit's
  # estimator (ranova / Stata convention): a REML lme keeps its REML
  # logLik and compares to the REML logLik of the null lm (gls,
  # trivially available here since nlme is loaded); an ML lme
  # compares to the ML logLik of lm.
  is_reml <- identical(fit$method, "REML")
  ll_full <- as.numeric(stats::logLik(fit))

  var_struct <- fit$modelStruct$varStruct
  cor_struct <- fit$modelStruct$corStruct
  ll_null <- if (!is.null(var_struct) || !is.null(cor_struct)) {
    # Within-group variance (weights = varFunc) and/or correlation
    # structures must survive into the null, or their improvement is
    # mislabeled as the random-effect test (e.g. varPower Orthodont:
    # 62.23 against the plain-lm null vs the correct 61.25). gls
    # accepts the FITTED structures as specs and re-estimates their
    # parameters on the null model, matching anova(gls, lme).
    fit0 <- tryCatch(
      nlme::gls(
        no_re_formula,
        data = data,
        method = fit$method,
        weights = var_struct,
        correlation = cor_struct
      ),
      error = function(e) NULL
    )
    if (is.null(fit0)) NA_real_ else as.numeric(stats::logLik(fit0))
  } else if (is_reml) {
    .null_reml_loglik_lm(no_re_formula, data)
  } else {
    fit_null <- tryCatch(
      stats::lm(no_re_formula, data = data),
      error = function(e) NULL
    )
    if (is.null(fit_null)) {
      return(NULL) # nocov -- null lm fits on the same data
    }
    as.numeric(stats::logLik(fit_null))
  }
  if (!is.finite(ll_null)) {
    return(NULL)
  }
  chi2 <- 2 * (ll_full - ll_null)

  # Count random params in lme: reStruct holds per-grouping pdMat.
  re_struct <- tryCatch(fit$modelStruct$reStruct, error = function(e) NULL)
  if (is.null(re_struct)) {
    return(NULL) # nocov -- reStruct is present for a fitted lme
  }
  df_q <- 0L
  for (g in names(re_struct)) {
    n <- nrow(as.matrix(nlme::pdMatrix(re_struct[[g]])))
    df_q <- df_q + as.integer(n * (n + 1L) / 2L)
  }
  if (df_q <= 0L) {
    return(NULL) # nocov -- a fitted random structure has >= 1 free parameter
  }

  c(list(chi2 = chi2, df = df_q), .re_null_model("note_re_null_linear"))
}


# Phase 7c9a: Nakagawa & Schielzeth (2013, 2017) marginal /
# conditional R^2 for mixed-effects fits. Implemented natively
# (no `performance` runtime dependency) following the formulas:
#
#   sigma^2_f = var( fixed-effect linear predictor X beta_fixed )
#   sigma^2_g = sum_g mean_i ( z_i,g  W_g  z_i,g^T )   over grouping factors g
#   sigma^2_d = family-specific distribution variance on link scale
#                (Nakagawa et al. 2017 sec. 3):
#                  gaussian  ->  sigma(fit)^2
#                  binomial(logit)   ->  pi^2 / 3
#                  binomial(probit)  ->  1
#                  binomial(cloglog) ->  pi^2 / 6
#                  poisson(log)      ->  log(1 + 1/lambda),
#                                          lambda = exp(intercept_LP + 0.5 sigma^2_g)
#
#   R^2_marginal    = sigma^2_f / (sigma^2_f + sigma^2_g + sigma^2_d)
#   R^2_conditional = (sigma^2_f + sigma^2_g) / (denominator)
#
# Returns list(marginal, conditional) of length-1 numerics, with
# NA_real_ when computation is not possible (missing engine, fit
# singular, family unsupported -- e.g. quasi, beta, nbinom, Tweedie).
#
# Cross-validated against `performance::r2_nakagawa()` to 1e-10 for
# every (engine x family) combination spicy supports, in
# tests/testthat/test-nakagawa_r2.R.
#
# The frames of a table compute it only when the table shows it
# (`.fit_stat_shown()`): for a Poisson fit and for every family read by
# performance it refits the null model, a second each on sound data and
# minutes on a glmmTMB Tweedie fit whose variance collapses.
#
# `pos`: the rows of positive prior weight (.positive_weight_rows()), NULL
# when no weight is 0. The variances then run over these rows only, so
# that the R^2 is that of the fit without the rows of weight 0
# (dev/decisions/2026-12-17-lignes-poids-nuls-r2-mlogit.md).
.nakagawa_r2 <- function(fit, pos = NULL) {
  # No R^2 for the glmmTMB beta, ordered beta and beta-binomial
  # families. The fallback below would take insight's distribution
  # variance for them, log1p((1 - mu) / (mu * (1 + phi))): the lognormal
  # approximation of a log link, applied to a logit link (and, for the
  # beta-binomial, without the trials). Measured 2026-11-13, insight
  # 1.7.0, performance 0.19.0, ADR
  # dev/decisions/2026-11-13-nakagawa-r2-beta-families.md:
  #   * beta and ordered beta: the R^2 changes when y is recoded 1 - y,
  #     a refit with the same variance components (conditional R^2
  #     0.730 against 0.987 for the beta, 0.766 against 0.987 for the
  #     ordered beta, at phi = 10, means over five simulated data sets);
  #   * beta-binomial: the conditional R^2 tends to 1 as phi grows
  #     instead of joining the binomial's (1.000 against 0.627 on a fit
  #     at the boundary, above the binomial in 25 of 27 simulated data
  #     sets), and insight's help lists the family as not yet validated.
  #   * Conway-Maxwell binomial (combinomial): insight takes the binomial
  #     branch, pi^2 / (3 * mean trials), whatever the dispersion; at
  #     dispersion 0.2, 1 and 2.72 the distribution variance stays
  #     0.2188 (measured 2026-12-08, insight 1.7.0, glmmTMB 1.1.15.2).
  # The rows stay empty, as for an ordinal family. insight 1.8.0 takes the
  # delta method for the beta families with a logit link: the measures
  # above are those of 1.7.0, and lifting the exclusion waits for a new
  # measure under 1.8.0.
  fam <- tryCatch(stats::family(fit)$family, error = function(e) NULL)
  if (isTRUE(fam %in% c("beta", "ordbeta", "betabinomial", "combinomial"))) {
    return(.nakagawa_na())
  }
  # Self-implementation: Gaussian + Bernoulli (binomial 1-trial) +
  # Poisson(log). For these three the formula is closed-form per
  # Nakagawa & Schielzeth (2013) / Nakagawa et al. (2017) and the
  # output matches `performance::r2_nakagawa()` to 1e-10 (oracle
  # cross-validation in tests/testthat/test-nakagawa_r2.R).
  comps <- tryCatch(.nakagawa_components(fit, pos), error = function(e) NULL)
  if (!is.null(comps)) {
    out <- .nakagawa_assemble(comps)
    if (is.finite(out$marginal) && is.finite(out$conditional)) return(out)
  }
  # performance runs its variances over every row of the fit: with rows of
  # weight 0, it is given the fit without them.
  if (!is.null(pos)) {
    return(.nakagawa_r2_positive_refit(fit, pos))
  }
  # Fallback for cases we don't (yet) implement natively: negative
  # binomial / Gamma / Tweedie families, zero-inflation, dispersion
  # components.
  # These require the delta / trigamma / lognormal approximation
  # families cataloged in Nakagawa et al. 2017 sec. 3 + the
  # observation-level overdispersion handling implemented in
  # `insight::.variance_distributional()`. We delegate to
  # `performance::r2_nakagawa()` (Suggests) so the user sees a value
  # rather than NA, accepting the runtime dependency for this case.
  .nakagawa_r2_via_performance(fit)
}

.nakagawa_r2_via_performance <- function(fit) {
  if (!requireNamespace("performance", quietly = TRUE)) {
    return(.nakagawa_na())
  }
  # Installed but older than the floor: `null_model` below may not exist.
  .spicy_require("performance", "The Nakagawa R\u00B2 of this mixed model")
  # performance reads the variances in insight::get_variance(), whose
  # values depend on the version (floor 1.8.0, R/globals.R).
  .spicy_require("insight", "The Nakagawa R\u00B2 of this mixed model")
  # With an offset, performance's own null model keeps it. Before insight
  # 1.8.0 the mean of the distribution variance was then the rate at an
  # exposure of 1, and the R^2 changed with the unit of the exposure;
  # 1.8.0 no longer depends on that unit. The null model of the native
  # Poisson path, without the offset (.nakagawa_null_fit()), is kept: it is
  # our definition of the R^2 of a fit with an offset.
  null_model <- NULL
  if (!is.null(.fit_cond_offset(fit))) {
    null_model <- .nakagawa_null_fit(fit)
    if (is.null(null_model)) {
      spicy_warn(
        .once_message("nakagawa_null_failed"),
        class = "spicy_fallback",
        spicy_once = "nakagawa_null_failed"
      )
      return(.nakagawa_na())
    }
  }
  # performance runs the variances of the fixed and random parts over the
  # rows as if each had weight 1.
  if (!is.null(.nakagawa_row_weights(fit))) {
    return(.nakagawa_r2_weighted(fit, null_model))
  }
  # `verbose = FALSE`: on a singular fit performance prints its notice
  # with cat(), which suppressMessages() does not catch.
  res <- tryCatch(
    suppressWarnings(suppressMessages(
      performance::r2_nakagawa(fit, null_model = null_model, verbose = FALSE)
    )),
    error = function(e) NULL
  )
  if (is.null(res)) {
    return(.nakagawa_na()) # nocov -- performance::r2_nakagawa() does not error on supported fits
  }
  marg <- tryCatch(as.numeric(res$R2_marginal), error = function(e) NA_real_)
  cond <- tryCatch(as.numeric(res$R2_conditional), error = function(e) NA_real_)
  if (length(marg) != 1L) {
    marg <- NA_real_ # nocov -- r2_nakagawa() returns scalar R2_marginal
  }
  if (length(cond) != 1L) {
    cond <- NA_real_ # nocov -- r2_nakagawa() returns scalar R2_conditional
  }
  list(marginal = marg, conditional = cond)
}

.nakagawa_na <- function() list(marginal = NA_real_, conditional = NA_real_)

# The R^2 of a weighted fit whose family is read by performance: the
# distribution variance of insight::get_variance(), which performance
# takes, and the variances of the fixed and random parts over the weighted
# rows. For weights that are counts, the value is that of the expanded rows.
# A glmer family with a scale has no value: its distribution variance is a
# function of sigma, which changes with the scale of the weights.
.nakagawa_r2_weighted <- function(fit, null_model = NULL) {
  if (!inherits(fit, "glmmTMB") && !is.null(.precision_weights(fit))) {
    return(.nakagawa_na())
  }
  vars <- tryCatch(
    suppressWarnings(suppressMessages(
      insight::get_variance(fit, null_model = null_model, verbose = FALSE)
    )),
    error = function(e) NULL
  )
  var_d <- vars$var.residual
  parts <- if (inherits(fit, "glmmTMB")) {
    .nakagawa_parts_glmmTMB(fit)
  } else {
    .nakagawa_parts_merMod(fit)
  }
  if (is.null(parts) || length(var_d) != 1L || !is.finite(var_d)) {
    return(.nakagawa_na())
  }
  total <- parts$var_f + parts$var_g + var_d
  list(
    marginal = parts$var_f / total,
    conditional = (parts$var_f + parts$var_g) / total
  )
}

# The R^2 of a fit with rows of weight 0 whose family is read by
# performance: that of the same model refitted on its model frame without
# these rows. performance takes the variance of the fixed part and the
# mean of the random part over every row of the fit (insight 1.8.0,
# .compute_variance_fixed() and .compute_variance_random()). The refit is
# used only when its fixed effects are those of `fit`: where the engine
# counts the rows of weight 0 in its estimates, there is no fit without
# them to give the R^2 of, and the R^2 is left out with the cause, as it
# is when the refit fails.
.nakagawa_r2_positive_refit <- function(fit, pos) {
  refit <- .nakagawa_refit_on_rows(fit, pos)
  same <- !is.null(refit) &&
    isTRUE(all.equal(
      .nakagawa_cond_fixef(refit),
      .nakagawa_cond_fixef(fit),
      tolerance = 1e-4
    ))
  if (!same) {
    spicy_warn(
      c(
        "The Nakagawa R\u00B2 of this mixed model is left out.",
        "x" = sprintf(
          "%d row(s) have a prior weight of 0, and %s",
          sum(!pos),
          if (is.null(refit)) {
            "the model could not be refitted without them."
          } else {
            "the estimates of the model change without them."
          }
        ),
        "i" = paste0(
          "Drop the rows of weight 0 from the data and refit: the R\u00B2 ",
          "is then that of the fit."
        )
      ),
      class = "spicy_fallback"
    )
    return(.nakagawa_na())
  }
  .nakagawa_r2(refit)
}

# The fixed effects of the conditional part of a mixed fit, without their
# names: a term the refit reads off a column of the frame (`poly(age, 2)`)
# is named with backticks.
.nakagawa_cond_fixef <- function(fit) {
  fe <- tryCatch(lme4::fixef(fit), error = function(e) NULL)
  unname(if (inherits(fit, "glmmTMB")) fe$cond else fe)
}

# `fit` refitted on the rows `rows` of its model frame, as the null model
# is (.nakagawa_null_on_frame()): the terms read off the frame, its
# weights and its offset, the rest of the call kept. NULL when the refit
# fails.
.nakagawa_refit_on_rows <- function(fit, rows) {
  tryCatch(
    suppressWarnings(suppressMessages({
      data <- stats::model.frame(fit)
      resp <- .unused_column_name(".spicy_response.", names(data))
      data[[resp]] <- stats::model.response(data)
      data <- data[rows, , drop = FALSE]
      f <- if (inherits(fit, "glmmTMB")) {
        stats::formula(fit, component = "cond")
      } else {
        stats::formula(fit)
      }
      rhs <- .rhs_on_frame(f[[length(f)]], data)
      cl <- stats::update(
        fit,
        stats::as.formula(paste(resp, "~", deparse1(rhs, backtick = TRUE))),
        evaluate = FALSE
      )
      cl$data <- data
      cl$weights <- stats::model.weights(data)
      # An `offset =` argument is the "(offset)" column of the frame; an
      # offset() term of the formula is a column of its own, kept by the
      # rewritten formula.
      cl$offset <- if (!"offset" %in% all.names(rhs)) {
        stats::model.offset(data)
      }
      cl$subset <- NULL
      if (inherits(fit, "glmmTMB")) {
        forms <- fit$modelInfo$allForm
        for (part in c("ziformula", "dispformula")) {
          given <- cl[[part]]
          if (!is.null(given) && !"." %in% all.vars(given)) {
            g <- forms[[part]]
            g[[length(g)]] <- .rhs_on_frame(g[[length(g)]], data)
            cl[[part]] <- g
          }
        }
      }
      eval(cl, environment(stats::formula(fit)) %||% parent.frame())
    })),
    error = function(e) NULL
  )
}

# The tokens of `show_fit_stats` of the table whose frames are being
# built, set by as_regression_frame_validated() with on.exit(), as
# `.df_state` carries `df` (R/regression_df.R). NULL outside a table: a
# frame built on its own computes every statistic.
.fit_stats_state <- new.env(parent = emptyenv())

# TRUE when the table shows one of `tokens`, or when no table asked.
.fit_stat_shown <- function(tokens) {
  shown <- .fit_stats_state$tokens
  is.null(shown) || any(tokens %in% shown)
}

# Set by as_regression_frame_validated() for a table built with
# `show_re = FALSE`, whose random-effect rows are not drawn: the numerical
# Hessian behind their SE and CI (.merMod_re_sdcor_vcov()) is not
# computed, and the note of `df` does not count their tests
# (.df_kept_tests()). NULL outside a table.
.re_rows_state <- new.env(parent = emptyenv())
.re_rows_hidden <- function() isTRUE(.re_rows_state$hidden)

# The R^2 of Nakagawa of a mixed frame, NA when the table does not show it.
# `pos`: the rows of positive prior weight of a glmer or glmmTMB fit
# (.nakagawa_r2()).
.nakagawa_r2_shown <- function(fit, pos = NULL) {
  if (.fit_stat_shown(c("r2_marginal", "r2_conditional"))) {
    .nakagawa_r2(fit, pos)
  } else {
    .nakagawa_na()
  }
}

# The offset of the conditional part of a mixed fit, one value a fitted row,
# NULL without one. The model frame of a glmmTMB fit given `offset =` holds
# it twice, as an offset() term and as "(offset)", so model.offset() would
# double it: the vector glmmTMB fitted with is read instead.
.fit_cond_offset <- function(fit) {
  off <- tryCatch(
    if (inherits(fit, "glmmTMB")) {
      fit$obj$env$data$offset
    } else if (inherits(fit, "merMod")) {
      lme4::getME(fit, "offset")
    } else {
      stats::model.offset(stats::model.frame(fit))
    },
    error = function(e) NULL
  )
  if (is.null(off) || !any(off != 0, na.rm = TRUE)) NULL else as.numeric(off)
}

# The fixed part of the linear predictor without the offset: sigma^2_f is
# var(sum_h b_h x_hij) over the k fixed-effect predictors (Nakagawa et al.
# 2017, eq. 2.6), and the offset has no coefficient. predict(re.form = NA)
# adds the offset back, so it is subtracted, which keeps predict()'s
# handling of the columns dropped as rank-deficient. NULL when the offset
# does not have one value per row of `lp`.
.nakagawa_drop_offset <- function(lp, fit) {
  off <- .fit_cond_offset(fit)
  if (is.null(off)) {
    return(lp)
  }
  if (length(off) != length(lp)) {
    return(NULL) # nocov -- both are over the fitted rows
  }
  lp - off
}

# Engine dispatch. Returns NULL when no method applies, or a list
# with the building blocks (var_f, var_g, family, link, sigma,
# intercept_lp) consumed by .nakagawa_assemble().
.nakagawa_components <- function(fit, pos = NULL) {
  if (inherits(fit, "glmmTMB")) {
    return(.nakagawa_components_glmmTMB(fit, pos))
  }
  if (inherits(fit, "merMod")) {
    return(.nakagawa_components_merMod(fit, pos))
  }
  if (inherits(fit, "lme")) {
    return(.nakagawa_components_lme(fit))
  }
  NULL
}

# Combine the components into the two R^2 values.
.nakagawa_assemble <- function(comps) {
  var_d <- .nakagawa_distribution_variance(comps)
  if (!is.finite(var_d)) {
    return(.nakagawa_na())
  }
  total <- comps$var_f + comps$var_g + var_d
  if (!is.finite(total) || total <= 0) {
    return(.nakagawa_na())
  }
  list(
    marginal = comps$var_f / total,
    conditional = (comps$var_f + comps$var_g) / total
  )
}

# Link-scale distribution variance per Nakagawa et al. 2017 sec. 3.
# Gaussian uses the residual sigma; non-Gaussian uses the closed-form
# theoretical variance of the latent-link representation.
.nakagawa_distribution_variance <- function(comps) {
  fam <- comps$family
  link <- comps$link

  # Gaussian / Gaussian identity: residual variance from sigma(fit).
  if (identical(fam, "gaussian")) {
    sig <- comps$sigma
    if (!is.finite(sig)) {
      return(NA_real_)
    }
    return(sig^2)
  }

  # Binomial: the variance of the latent distribution of the link, the
  # same whatever the number of trials of a row (Nakagawa et al. 2017,
  # Table 2 p. 6: pi^2 / 3 for binomial(n, p) and for the Bernoulli).
  # Only the observation-level variance of the delta method, 1 / (n p
  # (1 - p)), depends on n. insight 1.7.0 divides pi^2 / 3 by the mean
  # number of trials, which moved the R^2 of a cbind() fit away from that
  # of its expanded 0/1 rows (0.438 against 0.181, measured 2026-12-09).
  if (identical(fam, "binomial")) {
    return(switch(
      link,
      logit = pi^2 / 3,
      probit = 1,
      cloglog = pi^2 / 6,
      NA_real_
    ))
  }

  # Poisson log: lognormal approximation (Nakagawa et al. 2017
  # sec. 3.6, "Observation-level log-normal approximation"). The
  # baseline lambda is exp(intercept_null + 0.5 * var_g_null) where
  # the intercept AND the random-effect variance come from the NULL
  # model (random structure intact, fixed effects collapsed to ~ 1).
  # Using var_g of the FULL model would underestimate var_g_null,
  # because removing the fixed-effect predictors shifts unexplained
  # variance into the random-effect component. insight uses var_g_null;
  # we match it to keep the cross-validation tolerance at 1e-10.
  if (identical(fam, "poisson") && identical(link, "log")) {
    int_null <- comps$null_intercept
    var_g_null <- comps$null_var_g
    if (!is.finite(int_null) || !is.finite(var_g_null)) {
      return(NA_real_)
    }
    lambda <- exp(int_null + 0.5 * var_g_null)
    if (!is.finite(lambda) || lambda <= 0) {
      return(NA_real_)
    }
    return(log1p(1 / lambda))
  }

  NA_real_
}


# ---- Family-coverage gate ------------------------------------------------

# Return TRUE iff `fit`'s family is one our self-implementation covers:
#   * gaussian   identity   (any link inverse becomes identity here)
#   * binomial   logit / probit / cloglog, one trial a row or several
#     (a cbind() response, proportions with weights), the variances
#     weighted by the trials (.nakagawa_trials())
#   * poisson    log
# The Gaussian, the Bernoulli and the Poisson match
# `performance::r2_nakagawa()` to 1e-10; a binomial with trials matches
# it on its expanded 0/1 rows. Returns FALSE for negative binomial,
# beta, Tweedie, dispersion models, zero-inflation: the caller falls
# through to performance for those.
.nakagawa_supported_family <- function(fit) {
  fam <- tryCatch(stats::family(fit), error = function(e) NULL)
  if (is.null(fam) || is.null(fam$family)) {
    return(FALSE)
  }
  if (identical(fam$family, "gaussian")) {
    return(TRUE)
  }
  if (identical(fam$family, "binomial")) {
    return(fam$link %in% c("logit", "probit", "cloglog"))
  }
  if (identical(fam$family, "poisson") && identical(fam$link, "log")) {
    return(TRUE)
  }
  FALSE
}

# The trials of each row of a binomial fit. They weight the variance of
# the fixed part and the mean of the random part, so that a cbind()
# response, proportions with `weights` and weighted 0/1 rows give the
# R^2 of the expanded 0/1 rows, as the pseudo-R^2 of a glm does. NULL
# when every row is one trial, and for any other family. glmer keeps the
# trials as its prior weights, glmmTMB in its cbind() response or its
# weights column.
.nakagawa_trials <- function(fit) {
  fam <- tryCatch(stats::family(fit)$family, error = function(e) NULL)
  if (!identical(fam, "binomial")) {
    return(NULL)
  }
  w <- if (inherits(fit, "glmmTMB")) {
    .glmmTMB_binomial_trials(fit) %||% stats::model.frame(fit)[["(weights)"]]
  } else {
    stats::weights(fit)
  }
  w <- as.numeric(w)
  if (length(w) == 0L || all(w == 1)) NULL else w
}

# The weight of each row in the variances of the fixed and random parts:
# the trials of a binomial fit (.nakagawa_trials()), the prior weights of
# another one, and 0 for a row of prior weight 0 (`pos` FALSE), which is
# not an observation. NULL when every row counts once. The engine says
# what a prior weight is:
#   * glmmTMB, and a glmer family without a scale: it multiplies the
#     log-likelihood of its row. A row counts w times, and the R^2 is that
#     of the expanded rows.
#   * lmer, lme, and a glmer family with a scale: a precision, the residual
#     variance of a row being sigma^2 / w (.precision_weights()). The
#     weights are scaled to a mean of 1, as for `standardized`.
.nakagawa_row_weights <- function(fit, pos = NULL) {
  w <- .precision_weights(fit)
  if (!is.null(w)) {
    return(w / mean(w[w > 0]))
  }
  w <- if (!inherits(fit, "lme")) {
    .nakagawa_trials(fit) %||% .count_weights(fit)
  }
  if (is.null(pos)) {
    return(w)
  }
  (w %||% 1) * as.numeric(pos)
}

# The prior weights of a glmer or glmmTMB fit where they multiply the
# log-likelihood of the row. NULL when every weight is 1.
.count_weights <- function(fit) {
  w <- if (inherits(fit, "glmmTMB")) {
    stats::model.frame(fit)[["(weights)"]]
  } else {
    stats::weights(fit)
  }
  w <- as.numeric(w)
  if (length(w) == 0L || all(w == 1)) NULL else w
}

# The precision weights of a mixed model: the residual variance of row i is
# sigma^2 / w_i. Those of lmer and of a glmer family with a scale are its
# `weights`; those of lme are the inverse of the variance function
# (`weights = varFixed(~ v)` is lmer's `weights = 1 / v`). NULL without
# weights, or for an engine whose weights are counts.
.precision_weights <- function(fit) {
  w <- if (inherits(fit, "lme")) {
    # `std` is sigma times the variance function, in the order of the rows.
    if (!is.null(fit$modelStruct$varStruct)) {
      (stats::sigma(fit) / attr(fit$residuals, "std"))^2
    }
  } else if (
    inherits(fit, "lmerMod") ||
      (inherits(fit, "glmerMod") && fit@devcomp$dims[["useSc"]] == 1L)
  ) {
    stats::weights(fit)
  }
  w <- as.numeric(w)
  if (length(w) == 0L || all(w == 1)) NULL else w
}

# The residual variance of a mixed model with precision weights, averaged
# over its rows with these weights: sum(w sigma^2 / w) / sum(w), which is
# sigma^2 over the mean weight. sigma^2 alone is the variance of a row of
# weight 1, and it changes with the scale of the weights.
.mean_residual_variance <- function(sigma2, fit) {
  w <- .precision_weights(fit)
  if (is.null(w)) sigma2 else sigma2 / mean(w[w > 0])
}

# The variance of `x` over the expanded rows: each value counted `w`
# times, over sum(w) - 1 as stats::var() divides by n - 1.
.nakagawa_wvar <- function(x, w = NULL) {
  if (is.null(w)) {
    return(as.numeric(stats::var(x)))
  }
  m <- sum(w * x) / sum(w)
  sum(w * (x - m)^2) / (sum(w) - 1)
}

# The mean of the random-effect variance of each row, z_i W z_i', over
# the expanded rows.
.nakagawa_wmean_quad <- function(Z, W, w = NULL) {
  q <- rowSums((Z %*% W) * Z)
  if (is.null(w)) mean(q) else sum(w * q) / sum(w)
}


# ---- Engine-specific component extractors --------------------------------

.nakagawa_components_merMod <- function(fit, pos = NULL) {
  if (!requireNamespace("lme4", quietly = TRUE)) {
    return(NULL)
  }

  # Self-impl covers Gaussian + binomial + Poisson(log). Anything else
  # (negbinom, custom families) -> NULL so the caller falls through to
  # performance::r2_nakagawa().
  if (!.nakagawa_supported_family(fit)) {
    return(NULL)
  }
  # With rows of weight 0, only the binomial and Poisson families, whose
  # deviance function is that of the fit without these rows (lme4 2.1.0,
  # difference 0 at the same parameters). The other families go to the
  # refit check of .nakagawa_r2_positive_refit(): lme4 gives a gaussian
  # family with a link a log-likelihood of -Inf, counts these rows for a
  # negative binomial one, and keeps the effect of a group left without an
  # observation in a Gamma or inverse gaussian fit.
  if (
    !is.null(pos) &&
      !stats::family(fit)$family %in% c("binomial", "poisson")
  ) {
    # `pos` comes from the glmer frame alone, and the one family left here
    # is the gaussian, whose glmer fit with rows of weight 0 is refused at
    # the entry of its frame (.refuse_glmer_zero_weights()).
    return(NULL) # nocov -- a guard for a later caller
  }
  parts <- .nakagawa_parts_merMod(fit, pos)
  if (is.null(parts)) {
    return(NULL)
  }

  fam <- stats::family(fit)
  null <- .nakagawa_null_params(fit, fam)
  list(
    var_f = parts$var_f,
    var_g = parts$var_g,
    family = fam$family,
    link = fam$link,
    sigma = sqrt(.mean_residual_variance(stats::sigma(fit)^2, fit)),
    intercept_lp = parts$intercept_lp,
    null_intercept = null$intercept,
    null_var_g = null$var_g
  )
}

# The variances of the fixed and random parts of a merMod fit, whatever its
# family, over its weighted rows (.nakagawa_row_weights()).
.nakagawa_parts_merMod <- function(fit, pos = NULL) {
  # Fixed-effect linear predictor (population-level, re.form = NA).
  fix_lp <- tryCatch(stats::predict(fit, re.form = NA), error = function(e) {
    NULL
  })
  if (is.null(fix_lp) || !any(is.finite(fix_lp))) {
    return(NULL)
  }
  fix_lp <- .nakagawa_drop_offset(fix_lp[!is.na(fix_lp)], fit)
  if (is.null(fix_lp)) {
    return(NULL) # nocov -- the offset has a value per fitted row
  }
  w <- .nakagawa_row_weights(fit, pos)
  if (!is.null(w) && length(w) != length(fix_lp)) {
    return(NULL) # nocov -- the trials are those of the fitted rows
  }
  var_f <- .nakagawa_wvar(fix_lp, w)
  if (!is.finite(var_f)) {
    return(NULL) # nocov -- variance of a finite linear predictor is finite
  }

  # Random-effect variance contribution: sum_g mean_i(z_i W_g z_i^T).
  # VarCorr() keys by grouping factor (e.g. "Subject"); mmList() keys
  # by the full term "<RHS> | <group>". Match them via the trailing
  # "| group" segment so (1 | g) and (x | g) both map to grouping g.
  vc <- tryCatch(lme4::VarCorr(fit), error = function(e) NULL)
  # lme4 evaluates the term `a:b` of a nested grouping `(1 | a/b)` on the
  # data while building mmList: with numeric `a` and `b`, `:` warns
  # ("numerical expression has n elements"). The matrices it returns do
  # not depend on that value (the table equals that of the factors), so
  # that one warning, raised by `:`, is muffled; any other passes.
  mm_list <- tryCatch(
    withCallingHandlers(
      lme4::getME(fit, "mmList"),
      warning = function(w) {
        cl <- conditionCall(w)
        if (is.call(cl) && identical(cl[[1L]], as.name(":"))) {
          invokeRestart("muffleWarning")
        }
      }
    ),
    error = function(e) NULL
  )
  if (is.null(vc) || is.null(mm_list)) {
    return(NULL) # nocov -- VarCorr / mmList present for a fitted merMod
  }
  # Build group_for_mm: each mmList name parsed to its grouping factor.
  group_for_mm <- vapply(
    names(mm_list),
    function(nm) {
      parts <- strsplit(nm, "\\|", fixed = FALSE)[[1L]]
      if (length(parts) < 2L) {
        return(NA_character_) # nocov -- mmList names always contain a "| group" segment
      }
      trimws(parts[length(parts)])
    },
    character(1)
  )
  var_g <- 0
  for (g in names(vc)) {
    W <- as.matrix(vc[[g]]) # random-effect covariance matrix
    idx <- which(group_for_mm == g)
    if (length(idx) == 0L) {
      return(NULL) # nocov -- every VarCorr group has a matching mmList entry
    }
    # Per-group contribution: sum over mmList entries assigned to g.
    for (k in idx) {
      Z <- as.matrix(mm_list[[k]])
      # The per-term mmList entry has columns matching the RHS of the
      # random-effect formula; W is keyed by the same columns.
      cols <- intersect(colnames(W), colnames(Z))
      if (length(cols) == 0L) {
        return(NULL) # nocov -- W and Z share random-effect column names by construction
      }
      W_sub <- W[cols, cols, drop = FALSE]
      Z_sub <- Z[, cols, drop = FALSE]
      if (!is.null(w) && length(w) != nrow(Z_sub)) {
        return(NULL) # nocov -- Z has a row per fitted row
      }
      var_g <- var_g + .nakagawa_wmean_quad(Z_sub, W_sub, w)
    }
  }
  if (!is.finite(var_g)) {
    return(NULL) # nocov -- accumulated random-effect variance is finite
  }
  list(var_f = var_f, var_g = var_g, intercept_lp = mean(fix_lp))
}

# Refit the null model (random structure intact, fixed effects ~ 1, no
# offset) and return its intercept + random-effect variance on the link
# scale.
# Used by the Poisson distribution-variance formula (Nakagawa et al.
# 2017 sec. 3.6, "Observation-level log-normal approximation"). Returns
# a list of NAs when not needed (Gaussian, Bernoulli -- the formula
# doesn't depend on the null model) or when the refit fails.
#
# Note. `update(fit, . ~ 1)` strips the random part for lme4 fits
# ("No random effects terms specified" error). Rebuild the formula as
# `~ 1 + (re | g)` preserving the original random structure.
.nakagawa_null_params <- function(fit, fam) {
  na_pair <- list(intercept = NA_real_, var_g = NA_real_)
  if (!identical(fam$family, "poisson")) {
    return(na_pair)
  }
  null_fit <- .nakagawa_null_fit(fit)
  if (is.null(null_fit)) {
    return(na_pair)
  }
  .nakagawa_null_params_of(null_fit)
}

# The null model of `fit`: its random structure, an intercept, no offset.
# NULL when the refit fails.
.nakagawa_null_fit <- function(fit) {
  bars <- tryCatch(
    (.re_findbars(stats::formula(fit))),
    error = function(e) NULL
  )
  if (is.null(bars) || length(bars) == 0L) {
    return(NULL) # nocov -- a mixed-effects fit always has random-effect bars
  }
  null_rhs <- paste0(
    "1 + ",
    paste(
      vapply(
        bars,
        function(b) {
          # deparse1(), not deparse(): a long random-effect bar
          # deparses to a multi-line character vector, which would
          # violate the vapply `character(1)` contract and throw
          # (silently bypassing native Nakagawa R^2). deparse1()
          # collapses to a single string. R >= 4.0 (Depends 4.1).
          paste0("(", deparse1(b), ")")
        },
        character(1)
      ),
      collapse = " + "
    )
  )
  on_frame <- .nakagawa_null_on_frame(fit, null_rhs)
  if (!is.null(on_frame)) {
    return(on_frame)
  }
  # Fallback, where the frame is not enough: the call refitted on its own
  # data. The response as written, a call included (`I(y + 1)`), which
  # reformulate() refuses as a character vector of length > 1.
  null_formula <- tryCatch(
    stats::as.formula(
      paste(deparse1(stats::formula(fit)[[2L]]), "~", null_rhs)
    ),
    error = function(e) NULL
  )
  if (is.null(null_formula)) {
    return(NULL) # nocov -- a deparsed response and bars parse back
  }
  # The null model has no offset, whichever way the fit gives it: the
  # rebuilt formula drops an offset() term, and `offset = NULL` drops the
  # `offset =` argument that update() would otherwise keep. lambda is the
  # mean count E[y] (Nakagawa et al. 2017, eqs 5.8-5.9); with the offset
  # kept it would be the rate at an exposure of 1, and the ICC of one model
  # would change with the unit of the exposure (0.30, 0.78, 0.10 for
  # glmmTMB::Owls with BroodSize, BroodSize / 10, BroodSize * 10). The
  # call is evaluated where the model formula was made, as lme4's update()
  # does: glmmTMB's update() would evaluate it from this frame, where data
  # local to the user's function is not visible.
  tryCatch(
    suppressWarnings(suppressMessages({
      cl <- stats::update(fit, null_formula, offset = NULL, evaluate = FALSE)
      eval(cl, environment(stats::formula(fit)) %||% parent.frame())
    })),
    error = function(e) NULL
  )
}

# The null model fitted on the model frame of `fit`, so on the rows the
# model was estimated on: lambda comes from the estimation sample, as in
# performance, and the data of the call, which may be out of reach, is
# not evaluated again. The response and the terms are read off the frame
# as for the null of the LR test (.rhs_on_frame()), the weights come from
# the frame, and there is no offset (see above) and no subset; the rest
# of the call (family, nAGQ, control, the zi and dispersion parts of
# glmmTMB) is kept. NULL when this fit fails.
.nakagawa_null_on_frame <- function(fit, null_rhs) {
  tryCatch(
    suppressWarnings(suppressMessages({
      data <- stats::model.frame(fit)
      resp <- .unused_column_name(".spicy_response.", names(data))
      data[[resp]] <- stats::model.response(data)
      null_formula <- stats::as.formula(paste(
        resp,
        "~",
        deparse1(.rhs_on_frame(str2lang(null_rhs), data), backtick = TRUE)
      ))
      cl <- stats::update(fit, null_formula, evaluate = FALSE)
      cl$data <- data
      cl$weights <- stats::model.weights(data)
      cl$offset <- NULL
      cl$subset <- NULL
      if (inherits(fit, "glmmTMB")) {
        on_frame <- function(f) {
          f[[length(f)]] <- .rhs_on_frame(f[[length(f)]], data)
          f
        }
        # A zi or dispersion formula given with `.` is left as written: the
        # `.` stands for the conditional formula of the null, as in the
        # fallback below.
        forms <- fit$modelInfo$allForm
        for (part in c("ziformula", "dispformula")) {
          given <- cl[[part]]
          if (!is.null(given) && !"." %in% all.vars(given)) {
            cl[[part]] <- on_frame(forms[[part]])
          }
        }
      }
      eval(cl, environment(stats::formula(fit)) %||% parent.frame())
    })),
    error = function(e) NULL
  )
}

# The intercept and the random-intercept variance of a null fit.
.nakagawa_null_params_of <- function(null_fit) {
  na_pair <- list(intercept = NA_real_, var_g = NA_real_)
  fe <- tryCatch(lme4::fixef(null_fit), error = function(e) NULL)
  # glmmTMB gives the coefficients and the variances of each part of the
  # model: the conditional part is the one of the formula.
  if (inherits(null_fit, "glmmTMB")) {
    fe <- fe$cond
  }
  if (is.null(fe) || length(fe) == 0L) {
    return(na_pair) # nocov -- the null "~ 1 + (re|g)" fit always has an intercept
  }
  int <- as.numeric(fe[1L])
  # Random-effect variance of the null model for the Poisson lognormal
  # baseline lambda = exp(intercept_null + 0.5 * var_g_null). Nakagawa
  # et al. (2017) / insight use the null model's random-INTERCEPT
  # variance -- the (Intercept),(Intercept) diagonal of each grouping
  # factor's VarCorr block, summed across grouping factors -- NOT the
  # full design-averaged Z W Z' / n accumulation used for var_g of the
  # FULL model. The two coincide for a plain (1 | g) structure (where
  # the only random term IS the intercept) but diverge for random-slope
  # structures: the ZWZ'/n form over-counts by folding in the slope
  # variance and intercept-slope covariance, inflating lambda and
  # corrupting the distribution variance. Verified to reproduce
  # performance::r2_nakagawa() to ~1e-16 on (x | g) Poisson fits.
  vc_null <- tryCatch(lme4::VarCorr(null_fit), error = function(e) NULL)
  if (inherits(null_fit, "glmmTMB")) {
    vc_null <- vc_null$cond
  }
  if (is.null(vc_null)) {
    return(list(intercept = int, var_g = NA_real_)) # nocov -- VarCorr present for the converged null fit
  }
  var_g_null <- 0
  for (g in names(vc_null)) {
    W <- as.matrix(vc_null[[g]])
    int_col <- match("(Intercept)", colnames(W))
    if (is.na(int_col)) {
      next # nocov -- the rebuilt "1 + (re|g)" null model always carries a random intercept
    }
    var_g_null <- var_g_null + W[int_col, int_col]
  }
  list(intercept = int, var_g = var_g_null)
}

.nakagawa_components_lme <- function(fit) {
  if (!requireNamespace("nlme", quietly = TRUE)) {
    return(NULL)
  }
  # nlme::lme is Gaussian / identity in the standard interface.
  # Fixed-effect linear predictor: level = 0 -> population-level.
  fix_lp <- tryCatch(stats::predict(fit, level = 0), error = function(e) NULL)
  if (is.null(fix_lp) || !any(is.finite(fix_lp))) {
    return(NULL) # nocov -- predict(level=0) is finite for a converged lme
  }
  w <- .nakagawa_row_weights(fit)
  var_f <- .nakagawa_wvar(fix_lp, w)
  if (!is.finite(var_f)) {
    return(NULL) # nocov -- variance of a finite linear predictor is finite
  }

  # Random-effect variance: sum_g mean_i(z_i W_g z_i^T).
  vc <- tryCatch(.lme_random_covariance_matrices(fit), error = function(e) NULL)
  if (is.null(vc)) {
    return(NULL) # nocov -- reStruct-derived covariance matrices are recoverable for a fitted lme
  }
  var_g <- tryCatch(
    .lme_re_variance_contribution(fit, vc, w),
    error = function(e) NA_real_
  )
  if (!is.finite(var_g)) {
    return(NULL) # nocov -- accumulated random-effect variance is finite
  }

  list(
    var_f = var_f,
    var_g = var_g,
    family = "gaussian",
    link = "identity",
    sigma = sqrt(.mean_residual_variance(stats::sigma(fit)^2, fit)),
    intercept_lp = mean(fix_lp),
    null_intercept = NA_real_,
    null_var_g = NA_real_ # not needed for Gaussian
  )
}

# Build the list of random-effect covariance matrices (one per grouping
# factor) for an `lme` fit. nlme::VarCorr() returns a character matrix
# with Variance / StdDev / Corr columns; we parse it back into numeric
# covariance matrices keyed by grouping factor.
.lme_random_covariance_matrices <- function(fit) {
  re_struct <- fit$modelStruct$reStruct
  sig2 <- stats::sigma(fit)^2
  out <- list()
  # reStruct is a list of pdMat objects keyed by grouping-factor name.
  for (g in names(re_struct)) {
    # pdMat objects store the random-effect covariance ON THE SIGMA SCALE
    # (i.e. scaled by sigma^2). nlme::pdMatrix() returns the scaled matrix;
    # multiply by sigma^2 to get the unscaled covariance.
    W_scaled <- as.matrix(nlme::pdMatrix(re_struct[[g]]))
    out[[g]] <- W_scaled * sig2
  }
  out
}

# Random-effect variance contribution for an `lme` fit: sum over
# grouping factors g of mean_i(z_i W_g z_i^T).
.lme_re_variance_contribution <- function(fit, vc_list, w = NULL) {
  data <- .nlme_get_data(fit)
  if (is.null(data)) {
    return(NA_real_) # the data of the fit cannot be found
  }
  re_formulas <- nlme::reStruct(fit$modelStruct$reStruct)
  total <- 0
  n <- stats::nobs(fit)
  for (g in names(vc_list)) {
    W <- vc_list[[g]]
    rhs <- attr(re_formulas[[g]], "formula")
    if (is.null(rhs)) {
      rhs <- stats::formula(re_formulas[[g]]) # nocov -- reStruct entries always carry a "formula" attribute
    }
    Z <- stats::model.matrix(rhs, data = data)
    if (nrow(Z) != n) {
      return(NA_real_) # nocov -- Z is built from the same n-row model data
    }
    total <- total + .nakagawa_wmean_quad(Z, W, w)
  }
  total
}

# glmmTMB: implemented via the engine's own VarCorr + model.matrix
# infrastructure for the conditional model. zero-inflation and
# multi-level dispersion components are NOT included (Nakagawa et al.
# 2017 only formalizes the standard one-level case); fits with active
# zi / dispformula components return NA gracefully.
.nakagawa_components_glmmTMB <- function(fit, pos = NULL) {
  if (!requireNamespace("glmmTMB", quietly = TRUE)) {
    return(NULL)
  }

  # Self-impl families only; fall through to performance otherwise.
  if (!.nakagawa_supported_family(fit)) {
    return(NULL)
  }
  # Refuse zero-inflated / dispformula models (Nakagawa formulas don't
  # cover these without the extra components performance handles).
  zi_form <- tryCatch(
    stats::formula(fit, component = "zi"),
    error = function(e) NULL
  )
  disp_form <- tryCatch(
    stats::formula(fit, component = "disp"),
    error = function(e) NULL
  )
  # The zi formula is one-sided (`~0` without zero-inflation): its
  # right-hand side is its second element.
  if (
    !is.null(zi_form) &&
      length(zi_form) >= 2L &&
      !identical(deparse(zi_form[[length(zi_form)]]), "0")
  ) {
    return(NULL)
  }
  if (
    !is.null(disp_form) &&
      length(disp_form) >= 2L &&
      !identical(deparse(disp_form[[length(disp_form)]]), "1") &&
      !identical(deparse(disp_form[[length(disp_form)]]), "")
  ) {
    # ~1 is the default flat dispersion -- fine. Anything else: bail.
    if (length(all.vars(disp_form)) > 0L) return(NULL)
  }
  parts <- .nakagawa_parts_glmmTMB(fit, pos)
  if (is.null(parts)) {
    return(NULL) # nocov -- each part is defined for a fitted glmmTMB
  }

  fam <- stats::family(fit)
  null <- .nakagawa_null_params(fit, fam)
  list(
    var_f = parts$var_f,
    var_g = parts$var_g,
    family = fam$family,
    link = fam$link,
    sigma = tryCatch(stats::sigma(fit), error = function(e) NA_real_),
    intercept_lp = parts$intercept_lp,
    null_intercept = null$intercept,
    null_var_g = null$var_g
  )
}

# The variances of the fixed and random parts of the conditional model of a
# glmmTMB fit, whatever its family, over its weighted rows
# (.nakagawa_row_weights()).
.nakagawa_parts_glmmTMB <- function(fit, pos = NULL) {
  # Conditional fixed-effect linear predictor.
  fix_lp <- tryCatch(
    stats::predict(fit, re.form = NA, type = "link"),
    error = function(e) NULL
  )
  if (is.null(fix_lp) || !any(is.finite(fix_lp))) {
    return(NULL) # nocov -- conditional predict is finite for a converged glmmTMB
  }
  fix_lp <- .nakagawa_drop_offset(fix_lp[!is.na(fix_lp)], fit)
  if (is.null(fix_lp)) {
    return(NULL) # nocov -- the offset has a value per fitted row
  }
  w <- .nakagawa_row_weights(fit, pos)
  if (!is.null(w) && length(w) != length(fix_lp)) {
    return(NULL) # nocov -- the trials are those of the fitted rows
  }
  var_f <- .nakagawa_wvar(fix_lp, w)
  if (!is.finite(var_f)) {
    return(NULL) # nocov -- variance of a finite linear predictor is finite
  }

  # Random-effect variance: glmmTMB::VarCorr()$cond is a list of
  # grouping-factor covariance matrices on the variance scale. We
  # reconstruct the per-group random-effect model matrix from the
  # right-hand side of each random-effect formula in formula(fit).
  vc <- tryCatch(glmmTMB::VarCorr(fit), error = function(e) NULL)
  if (is.null(vc) || is.null(vc$cond)) {
    return(NULL) # nocov -- VarCorr$cond is present for a fitted glmmTMB
  }
  var_g <- tryCatch(
    .glmmTMB_re_variance_contribution(fit, vc$cond, w),
    error = function(e) NA_real_
  )
  if (!is.finite(var_g)) {
    return(NULL) # nocov -- accumulated random-effect variance is finite
  }
  list(var_f = var_f, var_g = var_g, intercept_lp = mean(fix_lp))
}

# Per-grouping random-effect variance contribution for glmmTMB. Builds
# the per-row random-effect model matrix from the random-effect formula
# (RHS of each (...|group) term in formula(fit, component = "cond")).
# `w`: the weights of the rows (.nakagawa_row_weights()), or NULL.
.glmmTMB_re_variance_contribution <- function(fit, vc_cond, w = NULL) {
  data <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (is.null(data)) {
    return(NA_real_) # nocov -- model.frame succeeds for a fitted glmmTMB
  }
  # lme4-style parser: pick (..|group) terms from the conditional formula.
  full_formula <- stats::formula(fit, component = "cond")
  re_terms <- .extract_re_terms(full_formula)
  if (length(re_terms) == 0L) {
    return(NA_real_) # nocov -- a mixed-effects fit always has >= 1 random-effect term
  }
  n <- stats::nobs(fit)
  total <- 0
  for (g in names(vc_cond)) {
    W <- as.matrix(vc_cond[[g]])
    # Find the random-effect formula whose RHS-group matches g.
    re_form <- re_terms[[g]]
    if (is.null(re_form)) {
      next # nocov -- every VarCorr$cond group has a matching parsed random-effect term
    }
    Z <- tryCatch(
      stats::model.matrix(re_form, data = data),
      error = function(e) NULL
    )
    if (is.null(Z) || nrow(Z) != n || (!is.null(w) && length(w) != n)) {
      return(NA_real_) # nocov -- Z is built from the same n-row model data
    }
    total <- total + .nakagawa_wmean_quad(Z, W, w)
  }
  total
}

# Walk a (lme4-style) formula and return a named list of random-effect
# formulas (one per grouping factor), keyed by grouping factor name.
# `(slope | group)` -> list(group = ~ slope), `(1 | group)` -> list(group = ~ 1).
.extract_re_terms <- function(formula) {
  rhs <- formula[[length(formula)]]
  out <- list()
  walk <- function(node) {
    if (length(node) == 1L) {
      return(invisible(NULL))
    }
    op <- as.character(node[[1L]])
    if (op == "(" && length(node) == 2L) {
      walk(node[[2L]])
      return(invisible(NULL))
    }
    if (op %in% c("+", "*", ":")) {
      for (k in 2:length(node)) {
        walk(node[[k]])
      }
      return(invisible(NULL))
    }
    if (op == "|") {
      slope_expr <- node[[2L]]
      group_expr <- node[[3L]]
      slope_f <- stats::as.formula(call("~", slope_expr))
      group <- deparse(group_expr)
      out[[group]] <<- slope_f
    }
  }
  walk(rhs)
  out
}
