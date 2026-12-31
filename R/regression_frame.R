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
# null_lrt / structures) -- so consumers never NULL-deref `$icc` (NA_real_ vs
# NULL) or `$variance_components`. `icc_omitted` names WHY the ICC is NA when the
# reason is one the reader can act on (see .merMod_icc_omitted_reason);
# NA_character_ otherwise, including here, where there is no ICC to explain.
empty_random_effects <- function() {
  list(
    variance_components = data.frame(),
    icc = NA_real_,
    icc_omitted = NA_character_,
    method = NA_character_,
    null_lrt = NULL,
    structures = list()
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
# residual: the SE / CI walks (nlme, glmmTMB), the ICC kernel, the block
# sort, the null-model LR test, the footer panel. A grouping factor a user
# happens to have named `Residual` therefore does not merely look like the
# residual -- it IS the residual as far as those seven readers are
# concerned.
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
  .refuse_two_na(fit)
  .refuse_twin_categories(fit)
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
  # fixest codes the factors of a fit by the option in force.
  if (inherits(fit, "fixest")) {
    contrasts_before <- options(
      contrasts = fit$spicy_contrasts %||% getOption("contrasts")
    )
    on.exit(options(contrasts_before), add = TRUE)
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
  fit <- .name_fit_link(fit)
  .warn_factor_codes(fit)
  .warn_dot_takes(fit)
  nan <- list()
  frame <- .mute_nan_warnings(
    TRUE,
    as_regression_frame(fit, ...),
    on_mute = function(w) nan <<- c(nan, list(w))
  )
  # A fit that did not converge, by its own verdict or by its distance to the
  # maximum (R/regression_convergence.R): the note, the warning, and its
  # anonymous "NaNs produced" muted. Asked of a fit the table did not refuse:
  # the distance can read the data of the call again.
  problems <- .convergence_problems(fit)
  frame <- .disclose_nonconvergence(frame, problems, fit)
  if (
    length(problems) == 0L &&
      !.warn_infinite_variance(frame) &&
      !(.is_model_vcov(list(...)[["vcov"]] %||% "model") &&
        .warn_negative_variance(frame, fit, length(nan) > 0L))
  ) {
    # Not a negative variance of the fit: R's own warning passes.
    lapply(nan, warning)
  }
  validate_regression_frame(frame)
  frame <- .unestimated_coefs(.mark_held_reference(frame, fit))
  if (any(.AME_COLUMN_TOKENS %in% list(...)[["show_columns"]])) {
    .warn_ame_aliased(frame$coefs, fit)
  }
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

# The reference of a factor when no row of the fit holds the one of its
# coding, a level kept from the data or whose rows have a weight of 0. The
# columns of the levels held then sum to the constant: the fit drops one, and
# measures the others against its level, which takes the mark. A multinom
# drops none.
.mark_held_reference <- function(frame, fit) {
  tt <- .spicy_get_terms(fit)
  if (!isTRUE(attr(tt, "intercept") == 1L)) {
    return(frame)
  }
  in_term <- attr(tt, "factors") > 0
  coded <- frame$coefs$estimate_type %in% "B" & frame$coefs$is_ref %in% TRUE
  for (v in unique(frame$coefs$parent_var[coded])) {
    cf <- frame$coefs
    own <- cf$parent_var %in% v
    level <- .row_levels(cf$label, cf$term, cf[["outcome_level"]])
    of <- level[own & cf$is_ref][1L]
    known <- level[own & cf$estimate_type %in% "B" & !is.na(cf$estimate)]
    lost <- setdiff(.spicy_get_xlevels(fit)[[v]], c(of, known))
    kept <- inherits(fit, "multinom")
    alone <- sum(in_term[rownames(in_term) %in% v, ]) == 1L
    if (!kept && (length(lost) == 0L || !alone)) {
      next
    }
    held <- .held_levels(fit, v)
    lost <- intersect(lost, held)
    if (length(held) == 0L || of %in% held) {
      next
    }
    if (kept) {
      frame$coefs <- .without_reference(cf, fit, v, of, in_term, frame$info$dv)
    } else if (length(lost) == 1L) {
      frame$coefs <- .move_reference(cf, fit, own, level, v, lost)
    }
  }
  frame
}

# The mark of the reference on the level `lost`, in the rows `own` of the
# factor `v`. The coded reference becomes a level without observations: a row
# without an estimate, or no row in the classes that give those levels none.
.move_reference <- function(cf, fit, own, level, v, lost) {
  ref <- own & cf$is_ref
  dropped <- own & level %in% lost
  if (!any(dropped)) {
    # No row for a dropped coefficient (fixest).
    cf$term[ref] <- paste0(v, lost)
    cf$label[ref] <- lost
    cf$factor_level_pos[ref] <- match(lost, .spicy_get_xlevels(fit)[[v]])
    return(cf)
  }
  cf$is_ref <- (cf$is_ref & !ref) | dropped
  if (inherits(fit, c("polr", "svyolr"))) {
    cf <- cf[!ref, , drop = FALSE]
  }
  cf
}

# The rows of a multinom when no row holds `level`, the reference of the
# factor `v`. Nothing in the data says how far its other levels are from it,
# nor what the constant is, the value there, or the slopes that meet `v` in an
# interaction. As for a singular information, these coefficients stay, without
# inference. The AME of `v` are empty.
.without_reference <- function(cf, fit, v, level, in_term, outcome) {
  met <- rowSums(in_term[, in_term[v, ], drop = FALSE]) > 0
  terms <- which(colSums(in_term[!met, , drop = FALSE]) == 0)
  X <- stats::model.matrix(fit)
  loose <- colnames(X)[attr(X, "assign") %in% c(0L, terms)]
  column <- .row_levels(cf$term, cf$term, cf$outcome_level)
  inference <- c("std_error", "ci_lower", "ci_upper", "statistic", "p_value")
  b <- cf$estimate_type %in% "B"
  cf[b & column %in% loose, inference] <- NA_real_
  cf$estimate[!b & cf$parent_var %in% v] <- NA_real_
  spicy_warn(
    c(
      sprintf(
        paste0(
          "No observation holds `%s`, the reference level of `%s` ",
          "(outcome: %s): the coefficients measured from it have no SE, CI ",
          "or p, and `%s` has no AME."
        ),
        level,
        v,
        outcome,
        v
      ),
      "i" = paste0(
        "Leave out the rows of zero weight and the level, with ",
        "`droplevels()`, and refit."
      )
    ),
    class = "spicy_undefined_stat"
  )
  cf
}

# A coefficient the fit could not estimate (an aliased column, a level
# without observations) has no SE, statistic, p or interval, whatever
# the class's own accessors return beside it: vcov.coxph() puts 0 on the
# row and column of an NA coefficient, which printed "SE 0.00" next to a
# dashed estimate. Asked once here, for every class, and the model gets
# the rank-deficiency note an lm gets. A mixed frame keeps its own flag,
# which says that the random part is singular. An infinite standard error,
# that of a singular information matrix, printed "Inf" and p = 1.000: it
# says nothing of the estimate, which stands alone
# (.warn_infinite_variance()).
.unestimated_coefs <- function(frame) {
  cf <- frame$coefs
  no_se <- is.infinite(cf$std_error)
  inference <- c("std_error", "ci_lower", "ci_upper", "statistic", "p_value")
  cf[no_se, intersect(inference, names(cf))] <- NA_real_
  frame$coefs <- cf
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
  # constructed (regression_frame_survival.R), and "vif", the variance
  # inflation factor of a term (regression_vif.R). The legacy uppercase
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
    "vif",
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
# REML log-likelihood of the fixed-effects-only Gaussian null model of a
# lme fit, via nlme::gls(method = "REML") on the same data. Returns
# NA_real_ when gls is unavailable or fails -- the caller then returns
# NULL (no LRT line) rather than printing a number under a wrong label.
.null_reml_loglik_lm <- function(null_f, data) {
  # gls has no offset: it would fit another model.
  if (!is.null(attr(stats::terms(null_f), "offset"))) {
    return(NA_real_)
  }
  if (!requireNamespace("nlme", quietly = TRUE)) {
    return(NA_real_) # nocov
  }
  fit0 <- tryCatch(
    nlme::gls(null_f, data = data, method = "REML"),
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
  # The note gives this test beside the random-effect rows only: the null
  # model is not fitted for a table that hides them.
  if (.re_rows_hidden()) {
    return(NULL)
  }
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
  .chibar2_test(res)
}

# A likelihood-ratio test of standard deviations, `chi2` on `df`
# parameters, with its p-value under the boundary mixture. NULL without a
# finite statistic: a fit that has not converged has no log-likelihood.
.chibar2_test <- function(res) {
  if (!is.finite(res$chi2) || !is.finite(res$df) || res$df <= 0L) {
    return(NULL)
  }
  res$chi2 <- .lrt_statistic(res$chi2)
  res$p_chibar2 <- if (res$chi2 == 0) {
    1
  } else {
    0.5 * stats::pchisq(res$chi2, df = res$df, lower.tail = FALSE)
  }
  res
}

# The statistic of a test of standard deviations. When they explain nothing
# (a singular fit), the two log-likelihoods are equal up to the precision of
# the optimizers, and their difference falls on either side of zero. It is set
# to zero there: the footer never prints "-0.00", and the p-value is that of
# the point mass at zero, P(chibar2 >= 0) = 1, and not the 0.5 of the
# smallest positive number.
.lrt_statistic <- function(chi2) {
  if (chi2 < 1e-5) 0 else chi2
}


# The `map` and the `start` of a null model of the glmmTMB fit `fit`: what
# `map` holds or makes equal in the fit stays so in its null, at the values
# of the fit, but for the parameters `gone`, which the null does not have.
# An empty list when nothing is left to hold.
.glmmTMB_null_held <- function(fit, gone) {
  held <- fit$modelInfo$map
  held <- held[setdiff(names(held), gone)]
  if (length(held) == 0L) {
    return(list())
  }
  list(map = held, start = fit$obj$env$parList(fit$fit$par)[names(held)])
}


# The arguments `args` of a glmmTMB fit whose zero-inflation or dispersion has
# the formula `f`: that of `fit` without the random effects of the `part`.
# With nothing else in it, `~ 0 + (1 | g)`, glmmTMB would leave the whole part
# out, whose predictor is then 0: an intercept held at 0 gives it.
.glmmTMB_null_part <- function(args, fit, part, f) {
  if (
    length(fit$modelInfo$reTrms[[part]]$cnms) > 0L &&
      !any(.glmmTMB_smooths(fit, part)) &&
      length(glmmTMB::fixef(fit)[[part]]) == 0L
  ) {
    f[[length(f)]] <- call("+", f[[length(f)]], 1)
    par <- paste0("beta", part)
    args$map <- c(args$map, stats::setNames(list(factor(NA)), par))
    args$start <- c(args$start, stats::setNames(list(0), par))
  }
  args[[paste0(part, "formula")]] <- f
  args
}


# TRUE when a random-effect covariance block, relative to the residual
# variance, has collapsed onto the edge of the parameter space. The
# criterion is the definition of lme4::isSingular(): the variance of a
# linear combination of the effects is near 0, which a variance at 0 or a
# correlation at +/-1 gives. The smallest of these variances is the
# smallest eigenvalue of the block. The determinant, the product of the
# eigenvalues, also shrinks with the size of the block: with every
# variance at 0.3 of the residual one, it is under 1e-5 from ten effects on.
#
# `v` is the block for standardized predictors (.re_standardized()). In the
# units of the data, a sound slope on an income in francs has a variance
# near 0, and on a calendar year its correlation with the intercept is near
# -1.
#
# The tolerance is on the variance scale: sd/sigma < 3.2e-3 for a single
# effect, looser than the 1e-4 of lme4. Neither glmmTMB, which optimizes
# log-SD, nor nlme, on log-Cholesky, reaches an exact 0. A block that is
# not finite is not called singular: the fit has not converged.
.re_block_singular <- function(v, tolerance = 1e-5) {
  v <- unname(as.matrix(v))
  all(is.finite(v)) &&
    min(eigen(v, symmetric = TRUE, only.values = TRUE)$values) < tolerance
}


# The covariance `v` of the effects of a random term of design `Z`, in the
# units of the data, for standardized predictors: centered, scaled and made
# orthogonal by the triangular factor of `Z`. The effects a structure keeps
# `independent` have variances alone, which are scaled. `Z` is NULL when no
# effect has a unit.
.re_standardized <- function(v, Z, independent = FALSE) {
  if (is.null(Z)) {
    return(v)
  }
  if (independent) {
    return(v * colMeans(Z^2))
  }
  q <- qr(Z / sqrt(nrow(Z)))
  r <- qr.R(q)[, order(q$pivot), drop = FALSE]
  r %*% v %*% t(r)
}

# The designs of the random terms of a fit. `x` holds their values that are
# not 0, `i` the rows of these and `j` their columns, among those of all the
# terms, `k` by term. NULL for an intercept and indicators alone.
.re_designs <- function(i, j, x, k) {
  before <- cumsum(k) - k
  lapply(seq_along(k), function(t) {
    on <- j > before[t] & j <= before[t] + k[t]
    if (all(x[on] == 1)) {
      return(NULL)
    }
    Z <- matrix(0, max(i), k[t])
    Z[cbind(i[on], j[on] - before[t])] <- x[on]
    Z
  })
}


# The covariance parameters of the random effects of a glmmTMB fit, those of
# the conditional part, of the zero-inflation part and of the dispersion part.
.GLMMTMB_RE_PARS <- c(cond = "theta", zi = "thetazi", disp = "thetadisp")

# TRUE when a variance of the random part is held and not estimated, by `map`
# or by `equalto()`: with the estimated parameters sent to a variance of zero,
# one is left. The fit then keeps that variance and its null model has no
# random effect, so the two are not nested. A held correlation, or two
# parameters made equal, leave them nested.
.glmmTMB_holds_variance <- function(fit) {
  par <- fit$obj$env$last.par.best
  theta <- names(par) %in% .GLMMTMB_RE_PARS
  if (sum(theta) == length(unlist(fit$obj$env$parList()[.GLMMTMB_RE_PARS]))) {
    return(FALSE)
  }
  par[theta] <- -100
  sds <- fit$obj$report(par)[c("sd", "sdzi", "sddisp")]
  any(unlist(sds) > 1e-10)
}

# TRUE for a Gaussian fit without a residual variance (`dispformula = ~ 0`):
# its random effects hold all of the variance, and the model without them
# has none.
.glmmTMB_no_residual <- function(fit) {
  # Each part of VarCorr() that has random effects says it.
  use_sc <- lapply(
    unclass(glmmTMB::VarCorr(fit))[names(.GLMMTMB_RE_PARS)],
    attr,
    "useSc"
  )
  identical(stats::family(fit)$family, "gaussian") &&
    any(vapply(use_sc, isFALSE, NA))
}


# The number of parameters of the random part of a lme4 fit: those logLik()
# counts, without the fixed effects, sigma and the theta of glmer.nb(). The
# size of a covariance block does not give it: `diag(x | g)` has no
# correlation, `ar1(t + 0 | g)` two parameters whatever the number of times.
.merMod_n_re_params <- function(fit) {
  nb <- startsWith(stats::family(fit)$family, "Negative Binomial(")
  as.integer(
    attr(stats::logLik(fit), "df") -
      length(lme4::getME(fit, "beta")) -
      fit@devcomp$dims[["useSc"]] -
      nb
  )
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
# for a class or a family the test is not attempted for. `key`:
# "smooth_lrt_failed" for the test of the smooths of a glmmTMB fit.
.warn_null_lrt_failed <- function(err, key = "null_lrt_failed") {
  spicy_warn(
    .once_message(key, details = conditionMessage(err)),
    class = "spicy_fallback",
    spicy_once = key,
    spicy_detail = conditionMessage(err)
  )
  invisible(NULL)
}

# " for Model 1, Model 2", or nothing for a table of one model.
.once_models <- function(names) {
  if (is.null(names)) {
    return("")
  }
  paste0(" for ", paste(unique(names), collapse = ", "))
}

# The text of a warning that table_regression() gives once per table
# (`spicy_once`). `names`, the labels of the models it concerns, NULL for
# a table of one model; `details`, the error of each of those models,
# each distinct one said once with the models it came from (for
# "ame_on_frame", what each was made from: "data", or the "flic" of a fit).
.once_message <- function(key, names = NULL, details = NULL) {
  which_models <- .once_models(names)
  switch(
    key,
    null_lrt_failed = ,
    smooth_lrt_failed = {
      smooth <- key == "smooth_lrt_failed"
      head <- paste0(
        "The LR test of the ",
        if (smooth) "smooth terms" else "random effects",
        " is left out of the note",
        which_models,
        ": the model ",
        if (smooth) {
          "with their unpenalized part alone"
        } else {
          "without random effects"
        },
        " could not be fitted."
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
    nakagawa_null_failed = {
      # `details`: "r2" or "icc", the statistic of each entry of `names`.
      what <- c(r2 = "the R-squared of Nakagawa", icc = "the ICC")
      what <- what[names(what) %in% details]
      of <- vapply(
        names(what),
        function(s) .once_models(names[details == s]),
        character(1)
      )
      left <- if (length(unique(of)) == 1L) {
        paste0(
          paste(what, collapse = " and "),
          if (length(what) == 1L) " is" else " are",
          " left empty",
          of[[1L]]
        )
      } else {
        paste0(
          what[[1L]],
          " is left empty",
          of[[1L]],
          ", ",
          what[[2L]],
          of[[2L]]
        )
      }
      c(
        paste0(
          sub("^t", "T", left),
          ": the null model of ",
          if (is.null(names)) "this model" else "a model",
          " could not be fitted."
        ),
        "i" = sprintf(
          "The null model gives the mean count that %s.",
          if (length(what) == 1L) paste(what, "needs") else "they need"
        )
      )
    },
    ame_on_frame = c(
      paste0(
        "The AME",
        which_models,
        " are computed on the model frame: the data of the fit were not ",
        "all found again."
      ),
      "i" = if ("data" %in% details) {
        paste0(
          "To avoid it, keep the variables of the fit in a data frame of the ",
          "workspace, or attach the data to the model, for this table to ",
          "read: `marginaleffects::set_modeldata(model, data)`."
        )
      },
      "i" = if ("flic" %in% details) .HINT_FLIC_DATA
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
  ll_null <- if (is_linear) {
    .null_loglik_lmer(fit)
  } else {
    .null_loglik_glmer(fit, fam)
  }
  if (!is.finite(ll_null)) {
    return(NULL)
  }
  chi2 <- 2 * (as.numeric(stats::logLik(fit)) - ll_null)
  df_q <- .merMod_n_re_params(fit)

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


# The log-likelihood of the linear model without random effects of a lmer fit,
# by the criterion of the fit (ranova / Stata / RLRsim convention): REML or
# ML. It is that of lm() on the design of the fit, its response less the
# offset, and its prior weights. The formula would bring back the columns
# lme4 has dropped as aliased, on which the likelihood by REML depends.
.null_loglik_lmer <- function(fit) {
  X <- lme4::getME(fit, "X")
  resp <- fit@resp
  null <- stats::lm.wfit(X, resp$y - resp$offset, resp$weights)
  as.numeric(
    stats::logLik(structure(null, class = "lm"), REML = lme4::isREML(fit))
  )
}


# The same for a glmer fit, always by ML: that of glm(). NA when it cannot be
# fitted, which a warning says.
.null_loglik_glmer <- function(fit, fam) {
  no_re_formula <- suppressWarnings(
    .re_nobars(stats::formula(fit, fixed.only = TRUE))
  )
  data <- stats::model.frame(fit)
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
    return(NA_real_) # nocov
  }
  # Prior weights ride the model frame ("(weights)" column); the null
  # refit must carry them or its likelihood is not comparable. NULL for
  # unweighted fits (glm accepts it). Passed by value (do.call()): glm()
  # looks `weights` up in `data` first, where a variable of the model
  # named `w` would stand in for the weights.
  fit_null <- tryCatch(
    do.call(
      stats::glm,
      list(
        null_f,
        data = data,
        family = fam,
        weights = stats::model.weights(data)
      )
    ),
    error = function(e) e
  )
  if (inherits(fit_null, "error")) {
    .warn_null_lrt_failed(fit_null)
    return(NA_real_)
  }
  as.numeric(stats::logLik(fit_null))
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
  if (
    !requireNamespace("glmmTMB", quietly = TRUE) ||
      .glmmTMB_holds_variance(fit) ||
      .glmmTMB_no_residual(fit)
  ) {
    return(NULL)
  }
  # The estimated parameters of the random effects: `diag(x | g)` and
  # `(x || g)` have no correlation, `ar1(t + 0 | g)` has two parameters. The
  # null keeps the smooths, which are not random effects. Two of them that
  # `map` gives one standard deviation would be free there.
  smooths <- .glmmTMB_smooth_pars(fit)
  df_q <- sum(names(fit$fit$par) %in% .GLMMTMB_RE_PARS) - length(smooths)
  if (df_q <= 0L || anyDuplicated(smooths) > 0L) {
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
  # ENGINE-NATIVE null: refit with glmmTMB itself, without the random
  # effects of any part (which is what df_q counts).
  # Same estimator (TMB), same REML flag, same weight convention --
  # glmmTMB weights MULTIPLY the log-likelihood (frequency weights),
  # they are not lm/lmer precision weights, so an lm/gls null is not
  # likelihood-comparable for weighted fits. The fixed effects of the
  # zi / dispersion components stay in the null. Cross-checked 2026-07-09:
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
  if (!is.null(w)) {
    args$weights <- w
  }
  args <- c(args, .glmmTMB_null_held(fit, gone = .GLMMTMB_RE_PARS))
  # The zi and dispersion formulas evaluate on the frame too.
  for (part in c("zi", "disp")) {
    f <- fit$modelInfo$allForm[[paste0(part, "formula")]]
    f <- suppressWarnings(.re_nobars(f))
    f[[length(f)]] <- .rhs_on_frame(f[[length(f)]], data)
    args <- .glmmTMB_null_part(args, fit, part, f)
  }
  # A start that fails leaves the message "Timing stopped at:".
  refit <- function(args) {
    tryCatch(
      {
        null <- suppressMessages(suppressWarnings(
          do.call(glmmTMB::glmmTMB, args)
        ))
        # glmmTMB gives no log-likelihood to such a fit. For a predictor in
        # large units, its own Hessian can be the one at fault.
        if (!is.finite(stats::logLik(null))) {
          null <- .fit_with_hessian(null)
        }
        if (!is.finite(stats::logLik(null))) {
          stop("Its Hessian matrix is not positive definite.")
        }
        null
      },
      error = function(e) e
    )
  }
  fit_null <- refit(args)
  if (inherits(fit_null, "error")) {
    # From beta = 0, a log-binomial or inverse-link null can start outside
    # its parameter space (NaN likelihood), and the dispersion model of a
    # predictor in large units leave it at the first step: retry from the
    # fitted fixed effects of each part, which the null shares column for
    # column.
    fitted <- fit$obj$env$parList(fit$fit$par)
    fitted <- fitted[names(fitted) %in% c("beta", "betazi", "betadisp")]
    fitted <- fitted[lengths(fitted) > 0L]
    args$start[names(fitted)] <- fitted
    fit_null <- refit(args)
  }
  if (inherits(fit_null, "error")) {
    .warn_null_lrt_failed(fit_null)
    return(NULL)
  }

  ll_full <- as.numeric(stats::logLik(fit))
  chi2 <- 2 * (ll_full - as.numeric(stats::logLik(fit_null)))

  # The null of a two-part fit keeps the fixed effects of its zero part, so
  # it is that two-part model without random effects, named as the title
  # names it: "negative-binomial hurdle regression", "zero-inflated Poisson
  # regression". Named after the count family alone, a hurdle and a
  # zero-inflated fit read as tested against a plain count regression they
  # were never compared to.
  has_zi <- .glmmTMB_has_zi(fit)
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
  c(
    list(chi2 = chi2, df = df_q, smooths = length(smooths) > 0L),
    null_model
  )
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
  # coef() gives the free parameters: a pdDiag() has no correlation.
  df_q <- length(stats::coef(re_struct))
  if (df_q == 0L) {
    return(NULL) # nocov -- a fitted random structure has >= 1 free parameter
  }

  c(list(chi2 = chi2, df = df_q), .re_null_model("note_re_null_linear"))
}


# The marginal and conditional R^2 of a mixed model (Nakagawa & Schielzeth
# 2013; Johnson 2014; Nakagawa, Johnson & Schielzeth 2017):
#
#   var_f = var( X beta ), the fixed part without the offset
#   var_g = sum over the random terms of mean_i ( z_i W z_i' )
#   var_o = the same sum for the terms with one level per row
#   var_d = the variance of the family on the scale of the link
#           (.nakagawa_var_d())
#
#   R^2_marginal    = var_f / (var_f + var_g + var_o + var_d)
#   R^2_conditional = (var_f + var_g) / (the same total)
#
# A term with one level per row is the additive overdispersion of the 2017
# article: "a part of" the observation-level variance (p. 3), so in the
# total and not in the numerator.
#
# Returns list(marginal, conditional), NA where the article gives no
# distribution variance for the family and its link. The values are those
# of performance::r2_nakagawa() on a fit with random intercepts
# (tests/testthat/test-nakagawa_r2.R). They differ from it where its values
# change with the origin of a random-slope variable or the unit of the
# response, or leave out a covariance structure
# (dev/decisions/2026-12-23-r2-nakagawa-natif.md).
#
# The frames of a table compute it only when the table shows it
# (`.fit_stat_shown()`): most families with a log link refit the null
# model, a second each on sound data and minutes on a glmmTMB Tweedie fit
# whose variance collapses.
#
# A glmmTMB fit without a random effect has none: the two R^2, those of a
# mixed model, would be one number.
#
# `pos`: the rows of positive prior weight (.positive_weight_rows()), NULL
# when no weight is 0. The variances then run over these rows only, so
# that the R^2 is that of the fit without the rows of weight 0
# (dev/decisions/2026-12-17-lignes-poids-nuls-r2-mlogit.md).
.nakagawa_r2 <- function(fit, pos = NULL) {
  if (.nakagawa_needs_positive_refit(fit, pos)) {
    return(.nakagawa_r2_positive_refit(fit, pos))
  }
  if (inherits(fit, "glmmTMB") && .no_random_effect(fit)) {
    return(.nakagawa_na())
  }
  v <- tryCatch(.nakagawa_components(fit, pos), error = function(e) NULL)
  total <- if (is.null(v)) NA_real_ else v$var_f + v$var_g + v$var_o + v$var_d
  if (!is.finite(total) || total <= 0) {
    return(.nakagawa_na())
  }
  # Without a residual variance (`dispformula = ~ 0`), the random effects hold
  # what the fixed effects leave: the conditional R^2 is 1 whatever the data,
  # unless one of the terms has a level per row.
  all_random <- inherits(fit, "glmmTMB") &&
    v$var_o == 0 &&
    .glmmTMB_no_residual(fit)
  list(
    marginal = v$var_f / total,
    conditional = if (all_random) NA_real_ else (v$var_f + v$var_g) / total
  )
}

# A glmmTMB fit whose conditional part has no random effect, which lme4 and
# nlme refuse to fit, or a fit of another class. A smooth is not one.
.no_random_effect <- function(fit) {
  if (inherits(fit, "glmmTMB")) {
    length(.glmmTMB_flist(fit)) == 0L
  } else {
    !inherits(fit, c("merMod", "lme"))
  }
}

.nakagawa_na <- function() list(marginal = NA_real_, conditional = NA_real_)

# With rows of weight 0, the variances run over the other rows of the fit
# for a glmmTMB model, and for a binomial or Poisson glmer one, whose
# deviance function is that of the fit without these rows (lme4 2.1.0,
# difference 0 at the same parameters). A Gamma glmer is refitted: lme4
# keeps the effect of a group left without an observation. With other
# weights than 0 and 1 it has no R^2 either way (.nakagawa_var_d()). A
# negative binomial glmer with a weight other than 1 is refused before
# (.refuse_glmer_zero_weights()).
.nakagawa_needs_positive_refit <- function(fit, pos) {
  if (is.null(pos) || !inherits(fit, "glmerMod")) {
    return(FALSE)
  }
  fam <- stats::family(fit)
  fam$family == "Gamma" &&
    fam$link == "log" &&
    all(stats::weights(fit)[pos] == 1)
}

# The R^2 of such a fit: that of the same model refitted on its model
# frame without the rows of weight 0. The refit is used only when its fixed
# effects are those of `fit`: where the engine counts the rows of weight 0
# in its estimates, there is no fit without them to give the R^2 of, and
# the R^2 is left out with the cause, as it is when the refit fails.
.nakagawa_r2_positive_refit <- function(fit, pos) {
  refit <- .nakagawa_refit_on_rows(fit, pos)
  same <- !is.null(refit) &&
    # Without the names: a term the refit reads off a column of the frame
    # (`poly(age, 2)`) is named with backticks.
    isTRUE(all.equal(
      unname(lme4::fixef(refit)),
      unname(lme4::fixef(fit)),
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

# The call of a glmer fit with the family object of the fit in place of
# the expression given: `family = fam` names a variable of the function
# that made the fit, which the environment of the formula may not see.
.own_family <- function(cl, fit) {
  if (inherits(fit, "glmerMod") && !is.null(cl$family)) {
    cl$family <- stats::family(fit)
  }
  cl
}

# The glmer fit `fit` refitted on the rows `rows` of its model frame, as
# the null model is (.nakagawa_null_on_frame()): the terms read off the
# frame, its weights and its offset, the rest of the call kept. NULL when
# the refit fails.
.nakagawa_refit_on_rows <- function(fit, rows) {
  tryCatch(
    suppressWarnings(suppressMessages({
      data <- stats::model.frame(fit)
      resp <- .unused_column_name(".spicy_response.", names(data))
      data[[resp]] <- stats::model.response(data)
      data <- data[rows, , drop = FALSE]
      f <- stats::formula(fit)
      rhs <- .rhs_on_frame(f[[length(f)]], data)
      cl <- stats::update(fit, evaluate = FALSE)
      cl$formula <- stats::as.formula(
        paste(resp, "~", deparse1(rhs, backtick = TRUE))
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
      cl <- .own_family(cl, fit)
      env <- environment(stats::formula(fit)) %||% parent.frame()
      .merMod_in_data_units(eval(cl, env))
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
# `show_re = FALSE`, whose random-effect rows are not drawn: the null model
# of their LR test (.compute_null_model_lrt()) and the numerical Hessian
# behind their SE and CI (.merMod_re_sdcor_vcov()) is not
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

# The offset of the conditional part of a glmmTMB or lme4 fit, one value a
# fitted row, NULL without one. The model frame of a glmmTMB fit given `offset =` holds
# it twice, as an offset() term and as "(offset)", so model.offset() would
# double it: the vector glmmTMB fitted with is read instead.
.fit_cond_offset <- function(fit) {
  off <- tryCatch(
    if (inherits(fit, "glmmTMB")) {
      fit$obj$env$data$offset
    } else {
      lme4::getME(fit, "offset")
    },
    error = function(e) NULL
  )
  if (is.null(off) || !any(off != 0, na.rm = TRUE)) NULL else as.numeric(off)
}

# What the coefficients that `map` holds add to the linear predictor of a
# glmmTMB fit, one value a fitted row, NULL without one: such a model is the
# one with that sum as its offset.
.glmmTMB_held_part <- function(fit) {
  if (!inherits(fit, "glmmTMB") || is.null(fit$modelInfo$map$beta)) {
    return(NULL)
  }
  b <- glmmTMB::fixef(fit)$cond
  held <- !is.na(b) & is.na(.glmmTMB_ranks(fit)[seq_along(b)])
  X <- glmmTMB::getME(fit, "X")[, names(b)[held], drop = FALSE]
  as.numeric(X %*% b[held])
}

# What the penalized part of the smooths of a glmmTMB fit adds to its linear
# predictor, one value a fitted row, NULL without one.
.glmmTMB_smooth_part <- function(fit) {
  if (!inherits(fit, "glmmTMB") || !any(.glmmTMB_smooths(fit))) {
    return(NULL)
  }
  own <- .glmmTMB_smooth_columns(fit)
  b <- fit$obj$env$parList(fit$fit$par, fit$fit$parfull)$b
  as.numeric(fit$obj$env$data$Z[, own, drop = FALSE] %*% b[own])
}

# The fixed part of the linear predictor without the offset: sigma^2_f is
# var(sum_h b_h x_hij) over the k fixed-effect predictors (Nakagawa et al.
# 2017, eq. 2.6), and the offset has no coefficient. predict(re.form = NA)
# adds the offset back, so it is subtracted, which keeps predict()'s
# handling of the columns dropped as rank-deficient. So is the part of the
# coefficients held by `map`, an offset under another name. NULL when the
# offset does not have one value per row of `lp`.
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

# The four variances of .nakagawa_r2() for a fit of each engine, or NULL.
.nakagawa_components <- function(fit, pos = NULL) {
  var_d <- if (inherits(fit, "lme")) {
    .mean_residual_variance(stats::sigma(fit)^2, fit)
  } else if (inherits(fit, c("merMod", "glmmTMB"))) {
    .nakagawa_var_d(fit)
  }
  # Before the variances of the two parts, which cost more.
  if (is.null(var_d) || !is.finite(var_d)) {
    return(NULL)
  }
  parts <- if (inherits(fit, "lme")) {
    .nakagawa_parts_lme(fit)
  } else {
    .nakagawa_parts(fit, pos)
  }
  c(parts, var_d = var_d)
}

# The distribution variance of a lme4 or glmmTMB fit, on the scale of its
# link. NA for a family and a link without one:
#   * identity: sigma^2 for the gaussian and the skew-normal, times
#     nu / (nu - 2) for the t. With precision weights, the mean over the
#     rows (.mean_residual_variance()).
#   * binomial: the variance of the latent distribution of the link, the
#     same whatever the number of trials of a row (Nakagawa et al. 2017,
#     Table 2 p. 6). insight divides pi^2 / 3 by the mean number
#     of trials, which moves the R^2 of a cbind() fit away from that of its
#     expanded 0/1 rows (0.438 against 0.181, measured 2026-12-09).
#   * Poisson with a square-root link: 1 / 4 (Table 1).
#   * log link: ln(1 + Var(y) / E(y)^2), the lognormal approximation of
#     Table 1, at the mean count of the null model (.nakagawa_lambda()).
# Left out, among others (the frame of an ordinal glmmTMB fit asks for no
# R^2, as that of clmm()):
#   * the beta, ordered beta and beta-binomial. insight 1.7.0 applied the
#     approximation of a log link to a logit link: the R^2 changed when y
#     was recoded 1 - y (0.730 against 0.987), and the beta-binomial did
#     not tend to the binomial (measured 2026-11-13, ADR
#     dev/decisions/2026-11-13-nakagawa-r2-beta-families.md);
#   * the Conway-Maxwell binomial, whose latent variance is unknown;
#   * a gaussian family with a link, the Gamma with another link than the
#     log and the inverse gaussian: sigma^2 is not on the scale of the link,
#     and the R^2 of performance changes with the unit of the response
#     (0.044 for y and 0.0005 for 10 y with gaussian("log")).
#   * a weighted glmer() fit of a family with a scale: its sigma changes
#     with the scale of the weights, its random variances with it.
# `stat`: the statistic that needs it, "r2" or "icc", for the warning.
.nakagawa_var_d <- function(fit, stat = "r2") {
  fam <- tryCatch(stats::family(fit), error = function(e) NULL)
  if (is.null(fam$family) || .nakagawa_dispersion_modelled(fit)) {
    return(NA_real_)
  }
  # glmer.nb() writes theta in the name of the family.
  name <- sub("^Negative Binomial\\(.*$", "nbinom2", fam$family)
  zi <- .has_zero_inflation(fit)
  if (name == "binomial" && !zi) {
    return(switch(
      fam$link,
      logit = pi^2 / 3,
      probit = 1,
      cloglog = pi^2 / 6,
      NA_real_
    ))
  }
  if (identical(fam$link, "identity") && !zi) {
    s2 <- .mean_residual_variance(stats::sigma(fit)^2, fit)
    return(switch(
      name,
      gaussian = ,
      skewnormal = s2,
      t = .t_variance(fit, s2),
      NA_real_
    ))
  }
  if (inherits(fit, "glmerMod") && !is.null(.precision_weights(fit))) {
    return(NA_real_)
  }
  if (identical(fam$link, "sqrt") && name == "poisson" && !zi) {
    return(0.25)
  }
  if (!identical(fam$link, "log")) {
    return(NA_real_)
  }
  s <- stats::sigma(fit)
  if (name == "Gamma" && !zi) {
    return(log1p(s^2)) # the same at any mean
  }
  # The variance of y at the mean m, by family. glmmTMB gives sigma() as
  # phi of nbinom1 (m (1 + phi)), theta of nbinom2, the ratio of the
  # variance to the mean of genpois, the standard deviation of a lognormal
  # and 1 / sqrt(shape) of a Gamma; the second parameter of nbinom12 is
  # kept on the log scale.
  var_y <- switch(
    sub("^truncated_", "", name),
    poisson = function(m) m,
    nbinom1 = function(m) m * (1 + s),
    nbinom2 = function(m) m + m^2 / .nbinom2_theta(fit),
    nbinom12 = function(m) {
      m * (1 + s + m / exp(fit$obj$env$parList(fit$fit$par)$psi))
    },
    genpois = function(m) m * s,
    compois = function(m) fam$variance(m, s),
    tweedie = function(m) s * m^glmmTMB::family_params(fit)[[1L]],
    lognormal = function(m) s^2,
    Gamma = function(m) (s * m)^2
  )
  # The probability of a count of 0 before truncation.
  p0 <- switch(
    name,
    truncated_poisson = function(m) exp(-m),
    truncated_nbinom1 = function(m) (1 + s)^(-m / s),
    truncated_nbinom2 = function(m) (1 + m / s)^-s,
    if (!startsWith(name, "truncated_")) function(m) 0
  )
  if (is.null(var_y) || is.null(p0)) {
    return(NA_real_)
  }
  null <- .nakagawa_null_fit(fit)
  if (is.null(null)) {
    spicy_warn(
      .once_message("nakagawa_null_failed", details = stat),
      class = "spicy_fallback",
      spicy_once = "nakagawa_null_failed",
      spicy_detail = stat
    )
    return(NA_real_)
  }
  w <- .nakagawa_row_weights(null)
  m <- .nakagawa_lambda(null, w)
  # Zero-truncated, then with a share p of zeros of another origin.
  p_pos <- 1 - p0(m)
  m_pos <- m / p_pos
  cv2 <- (var_y(m) + m^2) / p_pos / m_pos^2 - 1
  p <- 0
  if (zi) {
    p_zi <- stats::predict(null, type = "zprob")
    p <- stats::weighted.mean(p_zi, w %||% rep(1, length(p_zi)))
  }
  log1p((cv2 + p) / (1 - p))
}

# The variance of a t distribution of squared scale `s2`, NA (infinite)
# with 2 degrees of freedom or fewer.
.t_variance <- function(fit, s2) {
  nu <- glmmTMB::family_params(fit)[[1L]]
  if (nu > 2) s2 * nu / (nu - 2) else NA_real_
}

.nbinom2_theta <- function(fit) {
  if (inherits(fit, "glmmTMB")) {
    stats::sigma(fit)
  } else {
    lme4::getME(fit, "glmer.nb.theta")
  }
}

.has_zero_inflation <- function(fit) {
  zi <- if (inherits(fit, "glmmTMB")) fit$modelInfo$allForm$ziformula
  !is.null(zi) && !identical(zi[[length(zi)]], 0)
}

# Does the dispersion of a glmmTMB fit depend on covariates? There is then
# one distribution variance per row.
.nakagawa_dispersion_modelled <- function(fit) {
  disp <- if (inherits(fit, "glmmTMB")) fit$modelInfo$allForm$dispformula
  !is.null(disp) && length(all.vars(disp[[length(disp)]])) > 0L
}

# The mean of y in the null model on the scale of the response, before any
# inflation or truncation: exp(b0 + V / 2), where V is the total variance
# of the random part (Nakagawa et al. 2017, eq. 5.8), the additive
# overdispersion included. With random slopes it is the mean variance of
# Johnson (2014), which a change of the origin of the slope variable leaves
# as it is.
.nakagawa_lambda <- function(null, w = NULL) {
  fe <- lme4::fixef(null)
  if (inherits(null, "glmmTMB")) {
    fe <- fe$cond
  }
  v <- .re_mean_variances(null, w)
  exp(as.numeric(fe[1L]) + sum(v$variance) / 2)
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
  .weights_not_one(w)
}

# `w` as a numeric vector, NULL when it is empty or 1 for every row. The
# weights of a lme4 fit made with `na.exclude` have an NA for each row left
# out of the fit: they are dropped, the other values being those of the
# fitted rows.
.weights_not_one <- function(w) {
  w <- as.numeric(w)
  w <- w[!is.na(w)]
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
  .weights_not_one(w)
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
  .weights_not_one(w)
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
# times, with the N / (N - 1) of stats::var(). N is the number of expanded
# rows, sum(w). Where the weights are fractions whose sum is below the
# number of rows, N is that number: sum(w) - 1 would tend to 0, or be
# negative.
.nakagawa_wvar <- function(x, w = NULL) {
  if (is.null(w)) {
    return(as.numeric(stats::var(x)))
  }
  m <- sum(w * x) / sum(w)
  n <- max(sum(w), sum(w > 0))
  sum(w * (x - m)^2) / sum(w) * n / (n - 1)
}

# The mean of the random-effect variance of each row, z_i W z_i', over
# the expanded rows.
.nakagawa_wmean_quad <- function(Z, W, w = NULL) {
  q <- rowSums((Z %*% W) * Z)
  if (is.null(w)) mean(q) else sum(w * q) / sum(w)
}


# ---- The variances of the fixed and random parts -------------------------

# var_f, var_g and var_o of .nakagawa_r2() for a lme4 or glmmTMB fit, over
# its weighted rows (.nakagawa_row_weights()). For glmmTMB they are those
# of the conditional model, where a smooth is a fixed effect: predict() has
# its unpenalized part only.
.nakagawa_parts <- function(fit, pos = NULL) {
  fix_lp <- stats::predict(fit, re.form = NA, type = "link")
  fix_lp <- .nakagawa_drop_offset(fix_lp[!is.na(fix_lp)], fit)
  fix_lp <- fix_lp -
    (.glmmTMB_held_part(fit) %||% 0) +
    (.glmmTMB_smooth_part(fit) %||% 0)
  w <- .nakagawa_row_weights(fit, pos)
  re <- .re_mean_variances(fit, w)
  list(
    var_f = .nakagawa_wvar(fix_lp, w),
    var_g = sum(re$variance[!re$per_row]),
    var_o = sum(re$variance[re$per_row])
  )
}

# For each random term of a lme4 or glmmTMB fit: `variance`, the mean of
# z_i W z_i' over the rows (weighted by `w`), and `per_row`, whether its
# grouping factor has one level per row. The terms are read by position in
# the design the engine fitted, whose columns run over the terms, then over
# the levels of the grouping factor, then over the coefficients of the
# term: two terms can have the same grouping factor, and a nested grouping
# or a covariance structure (`g/b`, `||`, `ar1()`) is not read off the
# formula. A smooth has no variance of its own here (.nakagawa_parts()).
.re_mean_variances <- function(fit, w = NULL) {
  smooth <- logical(0)
  if (inherits(fit, "glmmTMB")) {
    smooth <- .glmmTMB_smooths(fit)
    Z <- fit$obj$env$data$Z
    vcov <- glmmTMB::VarCorr(fit)$cond
    blocks <- fit$modelInfo$reStruc$condReStruc
    size <- vapply(blocks, function(b) as.numeric(b$blockSize), numeric(1))
    levels <- vapply(blocks, function(b) as.numeric(b$blockReps), numeric(1))
  } else {
    Z <- lme4::getME(fit, "Z")
    vcov <- lme4::VarCorr(fit)
    size <- lengths(lme4::getME(fit, "cnms"))
    levels <- diff(lme4::getME(fit, "Gp")) / size
  }
  stopifnot(
    sum(size * levels) == ncol(Z),
    vapply(vcov, nrow, integer(1)) == size,
    is.null(w) || length(w) == nrow(Z)
  )
  first <- cumsum(c(0, size * levels))
  variance <- vapply(
    seq_along(vcov),
    function(i) {
      # The row of each observation in the design of the term: its values
      # are in the columns of its own level, 0 in those of the others.
      z <- vapply(
        seq_len(size[i]),
        function(k) {
          cols <- first[i] + seq(k, by = size[i], length.out = levels[i])
          as.numeric(Z[, cols, drop = FALSE] %*% rep(1, levels[i]))
        },
        numeric(nrow(Z))
      )
      W <- matrix(as.numeric(vcov[[i]]), size[i])
      .nakagawa_wmean_quad(matrix(z, nrow(Z)), W, w)
    },
    numeric(1)
  )
  variance[smooth] <- 0
  list(variance = variance, per_row = unname(levels == nrow(Z)))
}

# The null model of `fit`: its random structure, an intercept, no offset.
# NULL when the refit fails.
.nakagawa_null_fit <- function(fit) {
  # deparse1(), not deparse(): a long term takes several lines.
  null_rhs <- paste(
    c("1", vapply(.re_terms_of(stats::formula(fit)), deparse1, character(1))),
    collapse = " + "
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
      cl$formula <- null_formula
      cl <- .null_call_map(.own_family(cl, fit), fit)
      .eval_null_call(cl, environment(stats::formula(fit)) %||% parent.frame())
    })),
    error = function(e) NULL
  )
}

# The call `cl` of the null model of a glmmTMB fit made with `map`, whose
# conditional part is an intercept: the entry of the coefficients is left
# out, and the other parameters are held as in the fit.
.null_call_map <- function(cl, fit) {
  if (inherits(fit, "glmmTMB") && !is.null(cl$map)) {
    held <- .glmmTMB_null_held(fit, gone = "beta")
    cl$map <- held$map
    cl$start <- held$start
  }
  cl
}

# The call of a null model, evaluated as written and, when that fails,
# without its `start`: starting values given for the coefficients of the
# model have the wrong length for those of its null. With a `map`, they are
# the values it holds (.null_call_map()).
.eval_null_call <- function(cl, env) {
  force(env)
  if (is.null(cl$start) || !is.null(cl$map)) {
    return(eval(cl, env))
  }
  tryCatch(eval(cl, env), error = function(e) {
    cl$start <- NULL
    eval(cl, env)
  })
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
      # As written: update() puts `diag(x | g)` in parentheses, which
      # lme4 does not read back.
      cl$formula <- null_formula
      cl$data <- data
      cl$weights <- stats::model.weights(data)
      cl$offset <- NULL
      cl$subset <- NULL
      cl <- .null_call_map(.own_family(cl, fit), fit)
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
      .eval_null_call(cl, environment(stats::formula(fit)) %||% parent.frame())
    })),
    error = function(e) NULL
  )
}

# The random terms of a formula as they are written, the covariance
# structure of glmmTMB and lme4 included: `(x | g)`, `diag(x | g)`,
# `ar1(t + 0 | g)`. findbars() gives the bar without its structure. lme4
# writes `(x || g)` as `((1 | g) + (0 + x | g))`.
.re_terms_of <- function(f) {
  is_call_of <- function(e, names) {
    is.call(e) && deparse1(e[[1L]]) %in% names
  }
  walk <- function(e) {
    if (is_call_of(e, c("+", "-")) && length(e) == 3L) {
      return(c(walk(e[[2L]]), walk(e[[3L]])))
    }
    if (!is.call(e) || length(e) < 2L || is_call_of(e, "I")) {
      return(NULL)
    }
    if (is_call_of(e[[2L]], c("|", "||"))) {
      return(list(e))
    }
    if (is_call_of(e, "(")) walk(e[[2L]])
  }
  walk(f[[length(f)]])
}

.nakagawa_parts_lme <- function(fit) {
  # The rows of the model: predict() pads those na.exclude leaves out.
  fix_lp <- fit$fitted[, "fixed"]
  w <- .nakagawa_row_weights(fit)
  vc <- .lme_random_covariance_matrices(fit)
  list(
    var_f = .nakagawa_wvar(fix_lp, w),
    var_g = .lme_re_variance_contribution(fit, vc, w),
    var_o = 0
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
