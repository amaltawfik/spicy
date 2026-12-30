# Internal helper that wraps `rlang::abort()` to attach the
# package-wide `spicy_error` parent class. Callers pass the leaf
# class (e.g., `"spicy_invalid_input"`); this helper guarantees
# `spicy_error` is always present so consumers can catch any spicy
# error with `tryCatch(spicy_error = ...)`.
#
# The complete, maintained class taxonomy lives in the roxygen of
# R/spicy-package.R (rendered on ?spicy) -- keep THAT list exhaustive;
# this header deliberately carries no copy to drift.
#
# `call` defaults to the immediate caller of `spicy_abort()`, which
# is typically the validator. A helper that checks an input on behalf
# of a table function takes `call = rlang::caller_env()` itself and
# passes it here, so the error names the function the user called
# (the pattern of `.check_integer64()` below).
spicy_abort <- function(
  message,
  class = NULL,
  ...,
  call = rlang::caller_env()
) {
  rlang::abort(
    message = message,
    class = c(.spicy_error_classes(class), "spicy_error"),
    call = call,
    ...
  )
}

# Leaf classes that refine another leaf. An error of the first is
# signaled with the second too, so a handler on the parent catches it:
# `tryCatch(spicy_invalid_input = )` an unknown column, and
# `tryCatch(spicy_invalid_data = )` a survey design handed to a plain
# table as well as a matrix.
.SPICY_ERROR_PARENTS <- c(
  spicy_missing_column = "spicy_invalid_input",
  spicy_wrong_regime = "spicy_invalid_data",
  spicy_not_implemented = "spicy_unsupported",
  spicy_stack_mismatch = "spicy_invalid_input",
  spicy_p_adjust_tables_method = "spicy_invalid_input",
  spicy_p_adjust_tables_names = "spicy_invalid_input",
  spicy_p_adjust_tables_too_few = "spicy_invalid_input",
  spicy_p_adjust_tables_not_table = "spicy_invalid_input",
  spicy_p_adjust_tables_has_p_adjust = "spicy_invalid_input",
  spicy_p_adjust_tables_no_p = "spicy_invalid_input",
  spicy_outdated_pkg = "spicy_missing_pkg"
)

.spicy_error_classes <- function(class) {
  hit <- intersect(class, names(.SPICY_ERROR_PARENTS))
  unique(c(class, unname(.SPICY_ERROR_PARENTS[hit])))
}

# Evaluate `expr` and re-signal a spicy error it raises with `call`, the
# call of the public function. Wraps the shared machinery a table
# function reaches deep down (the variance estimators of `R/vcov.R`, the
# model frames), whose errors would otherwise name an internal frame. An
# error raised and handled inside `expr` never reaches the handler.
.with_public_call <- function(expr, call) {
  withCallingHandlers(
    expr,
    error = function(e) {
      if (inherits(e, "spicy_error") && !identical(e$call, call)) {
        e$call <- call
        stop(e)
      }
    }
  )
}


# The warnings of the modeling functions a table has let through. One that
# the model frame raises (`Surv()` on an invalid status) comes back each
# time spicy rebuilds that frame. `.engine_warnings_open()` starts the log
# in the function the user called, for the tables it builds in turn, and
# returns the function that closes it. `.engine_warnings_once()` lets each
# message pass the first time, and all of them outside a table. A spicy
# warning is never touched.
.engine_warnings <- new.env(parent = emptyenv())

.engine_warnings_open <- function() {
  if (!is.null(.engine_warnings$seen)) {
    return(function() NULL)
  }
  .engine_warnings$seen <- character()
  function() .engine_warnings$seen <- NULL
}

.engine_warnings_once <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      seen <- .engine_warnings$seen
      if (!is.null(seen) && !inherits(w, "spicy_warning")) {
        msg <- conditionMessage(w)
        if (msg %in% seen) {
          invokeRestart("muffleWarning")
        }
        .engine_warnings$seen <- c(seen, msg)
      }
    }
  )
}


# Refuse a label a summary table generates -- the row or column of missing
# values, the margin, the base row and the rows of `none_row` of
# `table_multiresponse()`, the Overall row of `table_outcome()` -- when the
# table would display it beside a level, a value or a label of the user's
# that reads the same. A numbered suffix ("(Missing_1)", the idiom of
# `make.unique()` and of vctrs name repair) keeps KEYS unique, and the
# machine outputs keep it for theirs; on a published label it is an
# artifact the reader cannot interpret. So the table stops, and the message
# gives both ways out: rename the user's element, or give the generated one
# another label through `options(spicy.labels)`. `cross_tab()` and `freq()`
# are console tools and keep their rename with a `spicy_renamed_column`
# warning. Decision record: dev/decisions/2026-10-20-generated-label-
# collisions.md.
#
# Leaf class `spicy_label_collision`, signaled together with
# `spicy_invalid_input`, so a generic input handler still catches it.
#   shown      the text both elements display
#   var        the column the user's element belongs to
#   type       "level": a level or value of `var`, renamed in the data;
#              "label": the label `var` displays, set with `labels`
#   generated  the element spicy adds, "the row spicy adds for the base"
#   kind       "row" or "column", how the hint names that element
#   key        the registry key of its label, and `example` a label it
#              could take instead
.abort_label_collision <- function(
  shown,
  var,
  type = c("level", "label"),
  generated,
  kind,
  key,
  example,
  call = rlang::caller_env()
) {
  type <- match.arg(type)
  lead <- if (identical(type, "level")) {
    sprintf(
      "The level %s of `%s` has the label of %s.",
      .quote_val(shown),
      var,
      generated
    )
  } else {
    sprintf(
      "The label %s of `%s` is that of %s.",
      .quote_val(shown),
      var,
      generated
    )
  }
  fix <- if (identical(type, "level")) {
    "Rename the level"
  } else {
    "Choose another label in `labels`"
  }
  spicy_abort(
    c(
      lead,
      "i" = sprintf(
        "%s, or give that %s another label: `options(spicy.labels = list(%s = %s))`.",
        fix,
        kind,
        key,
        .quote_val(example)
      )
    ),
    class = c("spicy_label_collision", "spicy_invalid_input"),
    call = call
  )
}


# Quote a value for message text. `shQuote()` is SHELL quoting: it
# renders '...' on Unix and "..." on Windows, so the same error would
# read differently depending on where it was raised -- and a test that
# pins the quotes can only be green on one platform. `encodeString()`
# gives double quotes everywhere, and escapes an embedded quote or
# backslash instead of pasting it raw. Every message in the package
# that quotes a value goes through here.
.quote_val <- function(x) encodeString(as.character(x), quote = "\"")

# An enumeration as the messages write it: "a", "a and b", "a, b and c"
# (a list of alternatives: `conj = "or"`).
.fmt_and <- function(x, conj = "and") {
  n <- length(x)
  if (n <= 1L) {
    return(paste(x, collapse = ""))
  }
  paste(paste(x[-n], collapse = ", "), conj, x[n])
}

# A token of `show_columns` or `show_fit_stats` as the code writes it,
# `"aic"`, and a list of them as an enumeration.
.fmt_tokens <- function(x, conj = "and") {
  .fmt_and(paste0("`", .quote_val(x), "`"), conj)
}

# A family as a message names it: without the parameter some families
# carry in `family$family` ("Negative Binomial(1.4352)", "Beta
# regression(33.032)", "Tweedie(p=1.5)").
.family_label <- function(fam) sub("\\s*\\(.*\\)$", "", fam)

# A message about tokens, in one form for one token or several: in
# `template`, "{Tokens}" (or "{tokens}") becomes `Token `"x"`` or
# `Tokens `"x"` and `"y"``, and "{are}", "{have}", "{need}", "{they}"
# agree with the number. Any other "%s" of the template is left to the
# caller's sprintf().
.token_msg <- function(template, tokens) {
  one <- length(tokens) == 1L
  subs <- c(
    "{Tokens}" = paste(if (one) "Token" else "Tokens", .fmt_tokens(tokens)),
    "{tokens}" = paste(if (one) "token" else "tokens", .fmt_tokens(tokens)),
    "{are}" = if (one) "is" else "are",
    "{have}" = if (one) "has" else "have",
    "{need}" = if (one) "needs" else "need",
    "{they}" = if (one) "it" else "they"
  )
  for (k in names(subs)) {
    template <- gsub(k, subs[[k]], template, fixed = TRUE)
  }
  template
}


# Symmetric helper for non-fatal conditions. Wraps `rlang::warn()`
# to attach the package-wide `spicy_warning` parent class. Callers
# pass the leaf class (e.g., `"spicy_ignored_arg"`); this helper
# guarantees `spicy_warning` is always present so consumers can
# catch any spicy warning with
# `withCallingHandlers(spicy_warning = ...)`.
#
# Class hierarchy (mirror of the error one):
#   spicy_warning              (root -- catch-all)
#   |- spicy_undefined_stat    (statistic is undefined for this input,
#                               returning NA -- e.g., Tau-b on a table
#                               with all-zero marginals)
#      |- spicy_negative_weights_no_test (a design table withheld its
#                               group comparison because the analytic
#                               sample carries negatively weighted
#                               rows; decision 36 / ARB-2)
#      |- spicy_negative_weights_no_ci (table_categorical_svy() withheld
#                               the percentage CIs of a domain whose
#                               weights change sign, under a ci_method
#                               that fits a logistic regression)
#      |- spicy_svy_estimation_failed (survey stopped on estimates of a
#                               design table, which show a dash; one
#                               warning per table, which carries the
#                               table call, quotes survey's messages,
#                               typically a stratum with a single PSU)
#   |- spicy_dropped_na        (NA observations silently excluded from
#                               the computation, e.g., NA weights)
#   |- spicy_ignored_arg       (an argument is ignored due to context,
#                               e.g., `correct = TRUE` on a non-2x2)
#   |- spicy_unknown_name      (an argument named by variable -- `labels`,
#                               `note_labels`, `digits`, `show_columns` --
#                               holds a name that matches nothing in the
#                               table; the table is built without it)
#   |- spicy_no_selection      (a selection or a filter produced an
#                               empty set; returning an empty result
#                               rather than erroring. The table
#                               functions refuse an empty selection)
#   |- spicy_fallback          (the requested computation failed;
#                               falling back to a simpler estimator)
#   |- spicy_caveat            (computation succeeded but its inter-
#                               pretation carries a non-trivial methodo-
#                               logical caveat the user should know
#                               about -- e.g., standardized coefficients
#                               on non-additive terms, gaussian glm
#                               equivalent to lm, Menard pseudo-
#                               standardization requested on a non-
#                               binomial family)
#      |- spicy_bayes_diagnostics (a Bayesian fit's sampler or
#                               predictive-accuracy diagnostics missed
#                               their targets: R-hat / ESS / divergences /
#                               E-BFMI guard, PSIS-LOO Pareto k, WAIC
#                               p_waic. Nested under spicy_caveat so
#                               generic caveat handlers still catch it,
#                               while withCallingHandlers(
#                               spicy_bayes_diagnostics = ...) can mute
#                               this guard selectively)
#      |- spicy_nonconvergence  (the fitting engine reports that its
#                               optimizer did not converge: the table
#                               still shows the numbers the object
#                               holds, and a footer note says what they
#                               are worth. Nested under spicy_caveat so
#                               generic caveat handlers still catch it,
#                               while withCallingHandlers(
#                               spicy_nonconvergence = ...) can mute
#                               this guard selectively)
#      |- spicy_ignored_subset  (the fitting function ignored the
#                               `subset` of the call: the table shows
#                               the fit on every row, once per model)
#   |- spicy_summary_failed    (varlist() could not summarize one
#                               column; the rest of the table is fine)
#   |- spicy_passthrough       (a third-party warning re-emitted under
#                               the spicy taxonomy)
#      |- spicy_typst_warning  (Typst warned while compiling the PDF of
#                               code_book(), which it still wrote)
#   |- spicy_renamed_column    (a user data column or factor level
#                               collided with a spicy-internal name
#                               and was auto-renamed to preserve the
#                               data; emitted by cross_tab())
#   |- spicy_internal_invariant (an internal consistency check on a
#                               spicy-built object failed; the result
#                               still renders so the user can see both
#                               the output and the diagnostic --
#                               emitted by the structured-body
#                               validator of table_regression())
spicy_warn <- function(message, class = NULL, ...) {
  rlang::warn(
    message = message,
    class = c(class, "spicy_warning"),
    ...
  )
}


# Inform-level message (less intrusive than a warning): printed to
# stderr by default but doesn't trigger R's warning machinery (no
# stack-trace prompt, no late "Warning messages:" reprint at the
# end of an interactive session). Use for "you should know this,
# but it's not a problem" hints. Always carries `spicy_info` so
# callers can muffle with `withCallingHandlers(spicy_info = ...)`
# in tests.
spicy_inform <- function(message, class = NULL, ...) {
  rlang::inform(
    message = message,
    class = c(class, "spicy_info"),
    ...
  )
}


# Classed drop-in replacement for `match.arg()` on USER-FACING enum
# arguments. Same matching semantics -- returns the first choice when
# the argument is still the full default vector, partial-matches a
# single string otherwise -- but an invalid value raises a classed
# `spicy_invalid_input` error naming the argument and listing the
# valid values, instead of the locale-dependent base "'arg' should be
# one of ..." error (which escapes the documented
# `tryCatch(spicy_error = ...)` catch-all).
#
# Like `match.arg()`, `choices = NULL` reads the choices from the
# calling function's formal default for `arg`, so call sites stay
# single-source: `output <- spicy_match_arg(output)`.
#
# Internal helpers with controlled inputs keep plain `match.arg()`;
# this wrapper is for arguments a user can reach directly.
spicy_match_arg <- function(arg, choices = NULL, arg_name = NULL) {
  if (is.null(arg_name)) {
    arg_name <- deparse1(substitute(arg))
  }
  if (is.null(choices)) {
    fn <- sys.function(sys.parent())
    choices <- eval(formals(fn)[[arg_name]], envir = environment(fn))
  }
  if (identical(arg, choices)) {
    return(choices[[1L]])
  }
  matched <- NULL
  is_string <- is.character(arg) && length(arg) == 1L && !is.na(arg)
  if (is_string) {
    matched <- tryCatch(
      match.arg(arg, choices = choices),
      error = function(e) NULL
    )
  }
  if (is.null(matched)) {
    spicy_abort(
      sprintf(
        "`%s` must be one of %s%s.",
        arg_name,
        paste0('"', choices, '"', collapse = ", "),
        if (is_string) sprintf(', not "%s"', arg) else ""
      ),
      class = "spicy_invalid_input",
      call = rlang::caller_env()
    )
  }
  matched
}


# Internal: reject bit64::integer64 input before any numeric
# computation. integer64 stores 64-bit integers in the bit pattern of
# a double, so `is.numeric()` returns TRUE while `sum()`, `tapply()`,
# `xtabs()`, `rowSums()` and friends silently read the raw bit
# patterns as doubles and return garbage on the order of 1e-323.
# spicy cannot convert safely itself (bit64 is not a dependency), so
# the only safe response is a loud classed error naming the
# conversion. `what` is the user-facing label of the offending input
# (e.g. "`weights`", "`x`", "Column `id`").
.check_integer64 <- function(x, what, call = rlang::caller_env()) {
  if (inherits(x, "integer64")) {
    spicy_abort(
      c(
        sprintf(
          "%s is a bit64::integer64 vector, which base R numeric code silently misreads as garbage values near 1e-323.",
          what
        ),
        "i" = "Convert it first with `as.numeric()` (or `bit64::as.double()`)."
      ),
      class = "spicy_invalid_data",
      call = call
    )
  }
  invisible(x)
}


# Internal: the `data` gate of the summary-table family.
#
# The four builders (`table_categorical()`, `table_continuous()`,
# `table_continuous_lm()`, `table_outcome()`) all opened on the same
# copied-and-pasted two lines. One helper on the
# `.check_integer64_columns(data, cols, fn)` pattern -- it takes the
# calling function's name too -- so the family's first refusal is
# written once and every later branch enters it once as well.
#
# `fn` is the caller's name, for the messages the branches below add;
# the plain non-data.frame message is deliberately unchanged and
# unparameterized (`expect_error(..., "data. must be a data.frame")`
# pins it as a literal in two test files).
.check_data_frame <- function(data, fn, call = rlang::caller_env()) {
  .check_not_design(data, fn, call = call)
  if (!is.data.frame(data)) {
    spicy_abort(
      c(
        "`data` must be a data.frame.",
        "i" = if (inherits(data, "mids")) {
          "`mids` holds several imputed data sets. `table_regression()` pools a model fitted on them: `with(imp, lm(y ~ x))`."
        }
      ),
      class = "spicy_invalid_data",
      call = call
    )
  }
  if (nrow(data) == 0L) {
    .abort_no_rows("data", call = call)
  }
  invisible(data)
}

# A survey design reaching a plain builder is not a type error, it is the
# wrong REGIME: the weights alone cannot reproduce the design-based
# standard errors, degrees of freedom and tests, so the answer is a
# different function rather than a coercion. `.check_data_frame()` opens
# with it; `cross_tab()` and `freq()`, which also take vectors, call it
# alone (`expects`). The row-wise summaries call it with
# `inference = FALSE`: a respondent's score does not depend on the
# design, and the sentence on design-based inference does not apply.
.check_not_design <- function(
  data,
  fn,
  expects = "a data.frame",
  inference = TRUE,
  call = rlang::caller_env()
) {
  if (.is_survey_design(data)) {
    hint <- .design_regime_hint(data, fn)
    names(hint) <- rep("i", length(hint))
    spicy_abort(
      c(
        sprintf(
          "`%s()` expects %s; it received a survey design object (`%s`).",
          fn,
          expects,
          class(data)[1L]
        ),
        hint,
        if (inference) {
          c(
            "i" = "Design-based standard errors, degrees of freedom and tests cannot be recovered from the weights alone."
          )
        }
      ),
      class = "spicy_wrong_regime",
      call = call
    )
  }
  invisible(data)
}

# `cross_tab()` and `freq()` take a data frame or a vector. A plain list
# is neither (a classed list -- a data frame, a POSIXlt vector -- is not
# plain), and `freq()` would count its elements as categories. A matrix
# is refused where the caller asks (`cross_tab()`; `freq()` tabulates
# its cells). Called after `.check_not_design()`: a design is a list too.
.check_not_list <- function(
  data,
  refuse_matrix = FALSE,
  call = rlang::caller_env()
) {
  what <- if (is.list(data) && !is.object(data)) {
    "a list"
  } else if (refuse_matrix && is.matrix(data)) {
    "a matrix"
  }
  if (!is.null(what)) {
    spicy_abort(
      c(
        sprintf(
          "`data` must be a data.frame or a vector; it received %s.",
          what
        ),
        "i" = "Convert it with `as.data.frame()`, or pass its variables as vectors."
      ),
      class = "spicy_invalid_data",
      call = call
    )
  }
  invisible(data)
}

# Data with no rows leaves nothing to tabulate, with or without `by`:
# every table function refuses it with this one error, from its data gate
# (`.check_data_frame()`, or `.svy_validate_common()` for a survey design),
# so the refusal comes before any selection or role check. `what` is the
# argument that holds the rows: `data`, or the `design` of a survey twin.
.abort_no_rows <- function(what = "data", call = rlang::caller_env()) {
  spicy_abort(
    c(
      "A table needs at least one row of data.",
      "x" = sprintf("`%s` has no rows.", what)
    ),
    class = "spicy_invalid_data",
    call = call
  )
}

# Where each plain builder sends a caller who handed it a design. Three
# have a twin; the others name the function that does carry the
# design-based version of what they compute, or say there is none.
.DESIGN_REGIME_HINT <- c(
  table_continuous = "Use `table_continuous_svy(design, ...)`: it delegates every statistic to the survey package and documents the design in the table note.",
  table_categorical = "Use `table_categorical_svy(design, ...)`: it delegates every statistic to the survey package and documents the design in the table note.",
  table_continuous_lm = "There is no design twin of this table: fit the model on the design and tabulate it with `table_regression(survey::svyglm(y ~ group, design = ))`.",
  table_outcome = "Use `table_outcome_svy(design, ...)`: it delegates every statistic to the survey package and documents the design in the table note.",
  table_multiresponse = "There is no design twin of this table: its tests assume a simple random sample of respondents, and a complex design needs its own correction.",
  table_battery = "Use `table_battery_svy(design, ...)`: it delegates every statistic to the survey package and documents the design in the table note.",
  table_regression_uv = "There is no design twin of this table: fit each model on the design with `survey::svyglm()` and tabulate them with `table_regression()`.",
  table_regression_outcomes = "There is no design twin of this table: fit each model on the design with `survey::svyglm()` and tabulate them with `table_regression()`.",
  cross_tab = "There is no design twin of this table: use `table_categorical_svy(design, select = <x>, by = <y>)`, the distribution of `x` within each level of `y` and survey's test of their independence.",
  freq = "There is no design twin of this table: use `table_categorical_svy(design, select = <x>)`, the distribution of `x` estimated under the design.",
  mean_n = "A row score does not depend on the design: compute it on the design's data and add it to the design, `design <- update(design, score = mean_n(design$variables, select = ...))`.",
  sum_n = "A row score does not depend on the design: compute it on the design's data and add it to the design, `design <- update(design, score = sum_n(design$variables, select = ...))`.",
  count_n = "A row count does not depend on the design: compute it on the design's data and add it to the design, `design <- update(design, score = count_n(design$variables, select = ..., count = ...))`."
)

# A message never recommends a call that fails, so the hint follows the
# design. A table whose hint names a `_svy` twin names it only for a
# design the twin accepts, the twins' own predicate; for any other it
# gives the lines of the twin's refusal (`.unsupported_design_lines()`).
# The other tables' hints stand: `survey::svyglm()` fits a two-phase
# design and `table_regression()` tabulates the fit (run 2026-11-14),
# and `table_multiresponse()` names no call.
#
# The row-wise summaries' recipe above reads `design$variables` and
# lets `update()` write the score back, so it is given only where the
# design keeps its data there. A two-phase design of survey has none:
# its `update()` evaluates the expression in each of its two tables, so
# the items are named in it. No call is given for a srvyr two-phase
# design (srvyr's `mutate()` fills only srvyr's copy of the phase-2
# data, `update()` only survey's tables) nor for a design with no
# `$variables`: a database-backed design, a multiframe design, an
# `xdesign`. Each recipe was run on its classes, with `svymean()` on the
# result, and the generic call on the classes that get none, where it
# fails (2026-11-14).
.design_regime_hint <- function(data, fn) {
  hint <- .DESIGN_REGIME_HINT[[fn]]
  if (!.is_supported_design(data) && grepl("_svy(", hint, fixed = TRUE)) {
    return(.unsupported_design_lines(
      data,
      "The design twins of spicy's tables do not"
    ))
  }
  if (!fn %in% c("mean_n", "sum_n", "count_n")) {
    return(hint)
  }
  what <- if (fn == "count_n") "count" else "score"
  two_phase <- inherits(data, c("twophase", "twophase2"))
  if (two_phase && !inherits(data, "tbl_svy")) {
    return(sprintf(
      "A row %s does not depend on the design, but a two-phase design keeps its data in two tables: name the items, and `update()` computes the %s in each, `design <- update(design, score = %s(data.frame(<item1>, <item2>, ...)%s))`.",
      what,
      what,
      fn,
      if (fn == "count_n") ", count = ..." else ""
    ))
  }
  if (two_phase || !is.data.frame(data[["variables"]])) {
    return(sprintf(
      "A row %s does not depend on the design: compute it with `%s()` on the data before building the design.",
      what,
      fn
    ))
  }
  hint
}


# Internal: column-selection sibling of `.check_integer64()` for the
# summary-table family (table_categorical / table_continuous /
# table_continuous_lm). Checks the named columns of `data` and
# refuses when any is bit64::integer64, listing every offender at
# once. Even the paths that LOOK right with the bit64 namespace
# loaded (categorical levels, group labels via as.character dispatch)
# print raw denormal doubles ("9.88e-324") as soon as it is not, and
# every numeric statistic reads the int64 bit patterns as garbage
# near 1e-323 -- so the whole family shares one loud contract, the
# same as freq() / cross_tab() / mean_n(). The hint names both
# conversions because the right one depends on use and magnitude.
# `cols` may contain names not in `data` (they are ignored) and
# NULLs are dropped by c(), so callers can pass optional arguments
# unconditionally.
.check_integer64_columns <- function(data, cols, fn) {
  cols <- intersect(cols, names(data))
  bad <- cols[vapply(data[cols], inherits, logical(1), "integer64")]
  if (length(bad) > 0L) {
    spicy_abort(
      c(
        sprintf(
          "%s(): column%s %s %s bit64::integer64, which base R code silently misreads as garbage values near 1e-323.",
          fn,
          if (length(bad) > 1L) "s" else "",
          paste0("`", bad, "`", collapse = ", "),
          if (length(bad) > 1L) "are" else "is"
        ),
        "i" = "Convert explicitly first: `as.integer()` / `as.numeric()` for values in numeric range, or `as.character()` for codes wider than 2^53."
      ),
      class = "spicy_invalid_data",
      call = rlang::caller_env()
    )
  }
  invisible(data)
}


# Internal indirection for `requireNamespace()`. Exists so the
# missing-Suggests guards across the regression files can be
# exercised in tests via `local_mocked_bindings(.package = "spicy")`
# -- `requireNamespace` itself is in `base::`, and mocking it there
# does not propagate cleanly to instrumented code under
# `covr::package_coverage()`. Going through this wrapper makes the
# guards both more readable and properly testable.
spicy_pkg_available <- function(pkg) {
  requireNamespace(pkg, quietly = TRUE)
}

# The version of a loaded namespace, the code that runs (a library updated
# during the session can hold another one on disk). Same indirection as
# above, so the tests can simulate an old version.
spicy_pkg_version <- function(pkg) {
  as.package_version(getNamespaceVersion(pkg))
}

# The door to a suggested package: installed, then recent enough. `what`
# is the subject of the sentence, what needs the package ("A glmmTMB fit",
# "`output = \"excel\"`"). `min` defaults to the floor DESCRIPTION declares
# (.SPICY_MIN_VERSIONS, R/globals.R); a feature that needs more passes its
# own. Without this check a too-old package would fail later, inside its
# own code, with an error that names neither the version nor the fix.
# `info` adds "i" lines to either message, `class` leaf classes to either
# condition.
.spicy_require <- function(
  pkg,
  what,
  min = NULL,
  info = NULL,
  class = NULL,
  call = rlang::caller_env()
) {
  min <- min %||% unname(.SPICY_MIN_VERSIONS[pkg])
  has_min <- !is.na(min)
  info <- if (length(info)) stats::setNames(info, rep("i", length(info)))
  if (!spicy_pkg_available(pkg)) {
    spicy_abort(
      c(
        sprintf("%s requires the '%s' package.", what, pkg),
        "i" = sprintf(
          "Install it with `install.packages(\"%s\")`%s.",
          pkg,
          if (has_min) sprintf(" (>= %s)", min) else ""
        ),
        info
      ),
      class = c(class, "spicy_missing_pkg"),
      call = call
    )
  }
  if (has_min) {
    found <- spicy_pkg_version(pkg)
    if (found < min) {
      spicy_abort(
        c(
          sprintf(
            "%s requires %s >= %s; %s is installed.",
            what,
            pkg,
            min,
            format(found)
          ),
          "i" = sprintf("Update with `install.packages(\"%s\")`.", pkg),
          info
        ),
        class = c(class, "spicy_outdated_pkg"),
        call = call
      )
    }
  }
  invisible(NULL)
}

# A suggested package behind a fallback: FALSE when it is not installed
# (the caller falls back), TRUE when it is and recent enough, the error
# of .spicy_require() when it is older than its floor. Too old is not
# absent (dev/decisions/2026-12-10-versions-minimales-a-l-execution.md):
# an old version would answer with other values, without a message.
.spicy_optional <- function(pkg, what, call = rlang::caller_env()) {
  if (!spicy_pkg_available(pkg)) {
    return(FALSE)
  }
  .spicy_require(pkg, what, call = call)
  TRUE
}


# Internal: derive a friendly column name from a captured expression
# (typically `substitute(arg)` in the immediate caller). Used by
# `table_regression()` to print "clusters by clinic_id" in the
# footer when the user passed `cluster = data$clinic_id`, instead
# of the generic "cluster vector supplied".
#
# Recognized forms:
#   * symbol            `df$col`              -> "col"  (extracted from `$`)
#   * symbol            `df[["col"]]`         -> "col"  (extracted from `[[`)
#   * bare symbol       `mycluster`           -> "mycluster"
#   * literal vector    `c(1, 2, 3)`          -> NA   (no meaningful name)
#   * NULL / missing    `cluster_expr` is NULL -> NA
#
# Returns a character scalar (NA_character_ when no name applies).
# Lives next to `spicy_pkg_available()` because it is a small,
# horizontally-shared utility used across the regression layer.
extract_arg_column_name <- function(arg_expr) {
  if (is.null(arg_expr)) {
    return(NA_character_)
  }
  if (is.symbol(arg_expr)) {
    nm <- as.character(arg_expr)
    if (identical(nm, "NULL") || !nzchar(nm)) {
      return(NA_character_)
    }
    return(nm)
  }
  if (is.call(arg_expr)) {
    op <- tryCatch(as.character(arg_expr[[1]]), error = function(e) "")
    if (
      identical(op, "$") && length(arg_expr) == 3L && is.symbol(arg_expr[[3]])
    ) {
      return(as.character(arg_expr[[3]]))
    }
    if (
      identical(op, "[[") &&
        length(arg_expr) == 3L &&
        is.character(arg_expr[[3]])
    ) {
      return(arg_expr[[3]])
    }
    # `~region` -> "region";  `~region:year` -> "region:year"
    if (identical(op, "~") && length(arg_expr) >= 2L) {
      vars <- tryCatch(all.vars(arg_expr), error = function(e) character(0))
      if (length(vars)) return(paste(vars, collapse = ":"))
    }
  }
  # String literal: `cluster = "region"`
  if (is.character(arg_expr) && length(arg_expr) == 1L && nzchar(arg_expr)) {
    return(arg_expr)
  }
  NA_character_
}


# The name the note gives the clusters of each of `n` models, NA without
# one. `cluster` is the argument as given, one per model when it is a list,
# and `expr` the expression typed for it. A formula or a column name says it
# itself, wherever it was typed. A vector is named by the stamp a wrapper put
# on it (`spicy_cluster_name`), else by the expression typed for it: a list
# held in a variable gives its vectors none.
.cluster_names <- function(cluster, expr, n) {
  per_model <- is.list(cluster) && !inherits(cluster, "formula")
  exprs <- if (!per_model) {
    rep(list(expr), n)
  } else if (is.call(expr) && identical(expr[[1L]], quote(list))) {
    as.list(expr)[-1L]
  }
  vapply(
    seq_len(n),
    function(k) {
      cl <- if (per_model) cluster[[k]] else cluster
      stamp <- attr(cl, "spicy_cluster_name", exact = TRUE)
      if (!is.null(stamp)) {
        return(stamp)
      }
      by_value <- inherits(cl, "formula") ||
        (is.character(cl) && length(cl) == 1L)
      extract_arg_column_name(if (by_value) cl else exprs[[k]])
    },
    character(1)
  )
}


# A `cluster` formula is one term: a variable, or variables joined by `:`
# (their cells). `~a + b` is refused: sandwich::vcovCL() and fixest read it
# as two-way clustering, another variance, which is not computed here.
.check_cluster_formula <- function(cluster, arg_label, call) {
  if (!inherits(cluster, "formula")) {
    return(invisible(NULL))
  }
  written <- sprintf(
    "`%s = %s`",
    arg_label,
    paste(deparse(cluster), collapse = " ")
  )
  if (length(cluster) == 3L) {
    spicy_abort(
      c(
        sprintf("%s has a left-hand side.", written),
        "i" = "A `cluster` formula is one-sided: `cluster = ~region`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  # A variable or a cross of variables, however the cross is written.
  is_cell <- function(e) {
    is.name(e) ||
      (is.call(e) &&
        deparse1(e[[1L]]) %in%
          c(":", "%in%", "(", "factor", "as.factor", "interaction") &&
        all(vapply(as.list(e)[-1L], is_cell, logical(1))))
  }
  if (is_cell(cluster[[2L]])) {
    return(invisible(NULL))
  }
  vars <- all.vars(cluster)
  # A `.` has no terms without data.
  terms <- tryCatch(
    attr(stats::terms(cluster), "term.labels"),
    error = function(e) vars
  )
  if (length(vars) < 2L || length(terms) == 1L) {
    spicy_abort(
      c(
        sprintf("%s does not name a variable.", written),
        "i" = paste0(
          "A `cluster` formula names the variable that holds the clusters: ",
          "compute it as a column of the data first, or give `cluster` the ",
          "vector itself."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  cells <- paste(
    vapply(vars, function(v) deparse(as.name(v), backtick = TRUE), ""),
    collapse = ":"
  )
  spicy_abort(
    c(
      sprintf(
        "%s could mean the cells of the variables or two-way clustering.",
        written
      ),
      "i" = sprintf(
        "For one set of clusters, the cells: `%s = ~%s`.",
        arg_label,
        cells
      ),
      "i" = paste0(
        "Two-way clustering is not computed here. A fixest model fitted ",
        "with two-way clusters keeps its variance when `vcov` is left at ",
        "its default."
      )
    ),
    class = "spicy_invalid_input",
    call = call
  )
}


# Resolve a `cluster` argument to a vector usable by sandwich /
# clubSandwich. Accepts three forms (documented in @param cluster
# of `table_regression()`):
#   * formula  `~region`  -> model.frame(fit)[[all.vars(formula)]]
#                              (or interaction of multiple vars).
#   * string   `"region"` -> model.frame(fit)[["region"]].
#   * vector   `df$col`   -> returned as-is.
#   * NULL                -> returned as-is.
# Returns a vector, NULL, or raises `spicy_invalid_input` when the
# requested column is missing from `model.frame(fit)`.
#
# A formula of several variables means their cells, written `~a:b`: see
# .check_cluster_formula() for the other operators.
#
# Sibling, NOT duplicate: resolve_cluster_argument() (R/lm_helpers.R)
# serves the descriptive-table functions by tidy-evaluating a quosure
# against their raw `data`; this one resolves against a fitted
# model's model.frame. See the twin comment there for why they stay
# separate.
resolve_cluster <- function(
  cluster,
  fit,
  arg_label = "cluster",
  call = rlang::caller_env()
) {
  if (is.null(cluster)) {
    return(NULL)
  }
  # A table of outcomes from fitted models reads the clusters in the data
  # of each model, when the frame of that model is built
  # (.screen_cluster_for_fit()).
  if (
    inherits(fit, "spicy_outcomes_screen") &&
      isTRUE(fit$fitted) &&
      (inherits(cluster, "formula") ||
        (is.character(cluster) && length(cluster) == 1L))
  ) {
    return(cluster)
  }
  # A design-based fit has the clusters of its design: `cluster` is
  # ignored with a warning (validate_cluster_lists()), so a formula or a
  # column name is not looked up. A design variable the model does not
  # use is not an unknown variable.
  if (.is_design_fit(fit)) {
    if (is.character(cluster) && length(cluster) == 1L) {
      return(stats::reformulate(cluster))
    }
    if (inherits(cluster, "formula")) {
      return(cluster)
    }
  }
  # A panel model reads its clusters in the index of the panel or the
  # data it was called on, and aligns them with the rows it used, which
  # plm sorts by individual and period (.plm_cluster_spec()).
  if (inherits(fit, "plm")) {
    return(.plm_resolve_cluster(cluster, fit, arg_label, call))
  }
  .check_cluster_formula(cluster, arg_label, call)
  if (inherits(cluster, "formula")) {
    vars <- all.vars(cluster)
    src <- cluster_lookup_data(fit, vars)
    if (length(src$missing)) {
      spicy_abort(
        c(
          sprintf(
            "`%s` formula references unknown variable(s): %s.",
            arg_label,
            paste(.quote_val(src$missing), collapse = ", ")
          ),
          "i" = paste0(
            "Looked in: model.frame(fit)",
            if (src$tried_original) " + the model's `data`" else "",
            if (length(src$available)) {
              paste0(
                ". Available there: ",
                paste(.quote_val(src$available), collapse = ", ")
              )
            } else {
              "."
            }
          ),
          "i" = .cluster_data_unfound_hint(src)
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    what <- sprintf(
      "`%s = %s`",
      arg_label,
      paste(deparse(cluster), collapse = " ")
    )
    .abort_cluster_rows_changed(src, what, call)
    vec <- if (length(vars) == 1L) {
      src$df[[vars]]
    } else {
      # The columns one by one: the long data of an mlogit fit keep
      # their index column through `[`.
      interaction(
        lapply(stats::setNames(vars, vars), function(v) src$df[[v]]),
        drop = TRUE
      )
    }
    if (inherits(fit, "mlogit")) {
      vec <- .mlogit_cluster_per_situation(vec, src$df, fit, what, call)
    }
    vec <- .cluster_on_weighted_rows(vec, fit)
    .check_read_cluster_length(fit, vec, what, call)
    return(vec)
  }
  if (is.character(cluster) && length(cluster) == 1L) {
    src <- cluster_lookup_data(fit, cluster)
    if (length(src$missing)) {
      avail <- if (length(src$available)) {
        paste(.quote_val(src$available), collapse = ", ")
      } else {
        "<no data attached to the fit>"
      }
      spicy_abort(
        c(
          sprintf("`%s = \"%s\"`: column not found.", arg_label, cluster),
          "i" = paste0(
            "Looked in: model.frame(fit)",
            if (src$tried_original) " + the model's `data`" else "",
            ". Available: ",
            avail,
            "."
          ),
          "i" = .cluster_data_unfound_hint(src),
          "i" = "Or pass a formula (`cluster = ~region`) or a vector."
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    what <- sprintf("`%s = \"%s\"`", arg_label, cluster)
    .abort_cluster_rows_changed(src, what, call)
    vec <- src$df[[cluster]]
    if (inherits(fit, "mlogit")) {
      vec <- .mlogit_cluster_per_situation(vec, src$df, fit, what, call)
    }
    vec <- .cluster_on_weighted_rows(vec, fit)
    .check_read_cluster_length(fit, vec, what, call)
    return(vec)
  }
  # Anything else is a vector (validation downstream checks length etc.).
  if (!is.atomic(cluster)) {
    .abort_cluster_type(cluster, arg_label, call)
  }
  .cluster_on_weighted_rows(.align_cluster_to_fit(cluster, fit), fit)
}

# R's warning on a glm whose dispersion is estimated and that holds rows
# of zero weight ("observations with zero weight not used for calculating
# dispersion"). summary.glm() gives it at each call, and a table calls it
# three to twelve times (the variance, the name of the test, the fit
# statistics, the nested pair): table_regression() gives it once. The
# text is translated, so it is compared with its translation.
.is_zero_weight_dispersion <- function(w) {
  identical(
    conditionMessage(w),
    gettext(
      "observations with zero weight not used for calculating dispersion",
      domain = "R-stats"
    )
  )
}

.muffle_zero_weight_dispersion <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (.is_zero_weight_dispersion(w)) invokeRestart("muffleWarning")
    }
  )
}

# A `cluster` that is neither a formula, a column name nor a vector. The
# usual case is a data frame (`data["id"]` for `data$id`). It is not
# unwrapped: sandwich reads the columns of a data frame as multiway
# clustering, and a formula of several variables clusters on their
# crossing here, so two columns would have two meanings. One column
# reached clubSandwich as it was, which stopped on it with its own words.
# `vector_only`: the tables of R/regression_screen.R take a vector alone,
# one value per row of `data`, and offer no formula.
.abort_cluster_type <- function(
  cluster,
  arg_label,
  call,
  vector_only = FALSE
) {
  what <- if (is.data.frame(cluster)) {
    sprintf(
      "a data frame with %d column%s",
      ncol(cluster),
      if (ncol(cluster) == 1L) "" else "s"
    )
  } else {
    sprintf("an object of class \"%s\"", class(cluster)[[1L]])
  }
  spicy_abort(
    c(
      if (vector_only) {
        sprintf(
          "`%s` must be a vector with one value per row of `data`.",
          arg_label
        )
      } else {
        sprintf("`%s` must be a formula, a column name or a vector.", arg_label)
      },
      "x" = sprintf("It is %s.", what),
      "i" = if (vector_only) {
        "Pass the column itself (`cluster = data$region`)."
      } else {
        paste0(
          "Pass the column itself (`cluster = data$region`) or a formula ",
          "(`cluster = ~region`)."
        )
      }
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# A cluster column read in the data of the model, whose length is not the
# number of rows the model used. The column is read on the rows the fit
# records (cluster_lookup_data()), so the length differs when those rows
# can no longer be found in the data: the data have changed since the
# model was fitted. It also differs, on data left as they were, for a fit
# that records no row: it keeps no frame and none can be rebuilt (a polr
# or a clm fitted with `model = FALSE`, an rms cph without its design
# matrix), and it dropped rows. The advice of .check_cluster_length(), to
# give the column name, does not apply to a column name. mlogit is left to
# that check: its clusters are choice situations, its model frame the rows
# of the long format.
.check_read_cluster_length <- function(fit, cluster, what, call) {
  n_exp <- .expected_cluster_length(fit)
  if (is.na(n_exp) || length(cluster) == n_exp || inherits(fit, "mlogit")) {
    return(invisible(NULL))
  }
  no_frame <- !.fit_keeps_frame(fit) &&
    is.null(tryCatch(stats::model.frame(fit), error = function(e) NULL))
  if (no_frame) {
    spicy_abort(
      c(
        sprintf(
          "%s gives %d values, read in the data of the model, but the model used %d rows.",
          what,
          length(cluster),
          n_exp
        ),
        "x" = paste0(
          "The fit keeps no model frame: the rows it left out cannot be ",
          "found in these data."
        ),
        "i" = if (inherits(fit, .RMS_CR_CLASSES)) {
          paste0(
            "Refit the model with `x = TRUE, y = TRUE`: its rows are then ",
            "read by their names."
          )
        } else {
          "Refit the model with its frame (`model = TRUE`)."
        }
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  spicy_abort(
    c(
      sprintf(
        "%s gives %d values, read in the data of the model, but the model used %d rows.",
        what,
        length(cluster),
        n_exp
      ),
      "x" = paste0(
        "The rows of the model could not be found in these data: they ",
        "have probably changed since the model was fitted."
      ),
      "i" = paste0(
        "Refit the model on the current data, or give `cluster` as a ",
        "vector with one value per row the model used."
      ),
      "i" = .hint_formula_outside()
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# A cluster column read in the data of the call whose rows are no longer
# those of the fit (cluster_lookup_data() names the first column of the
# model frame that differs there, `src$changed`). Data sorted after the
# fit, with their row names rebuilt (dplyr::arrange(), `rownames(d) <-
# NULL`), have the right number of rows, and the column was read on other
# rows without a word (2026-12-18). `src$changed` is NA for a fit that
# keeps nothing the rows read can be compared with: the column is refused
# too, the rows being as likely those of the fit as any others.
.abort_cluster_rows_changed <- function(src, what, call) {
  if (is.null(src$changed)) {
    return(invisible(NULL))
  }
  if (is.na(src$changed)) {
    spicy_abort(
      c(
        sprintf(
          paste0(
            "%s is read in the data of the model, but the rows found there ",
            "cannot be checked against those the model was fitted on."
          ),
          what
        ),
        "x" = paste0(
          "The fit keeps neither its model frame nor its response: data ",
          "reordered since the model was fitted would give the clusters ",
          "of other rows."
        ),
        "i" = paste0(
          "Refit the model keeping one of them (`model = TRUE` or ",
          "`y = TRUE`), or give `cluster` as a vector with one value per ",
          "row the model used, in the order of the data it was fitted on."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  spicy_abort(
    c(
      sprintf(
        paste0(
          "%s is read in the data of the model, but the rows found there ",
          "are not those the model was fitted on."
        ),
        what
      ),
      "x" = sprintf(
        paste0(
          "The values of `%s` on these rows are not those of the fit: the ",
          "data have probably been reordered or modified since the model ",
          "was fitted."
        ),
        src$changed
      ),
      "i" = paste0(
        "Refit the model on the current data, or give `cluster` as a ",
        "vector with one value per row the model used, in the order of ",
        "the data it was fitted on."
      ),
      "i" = .hint_formula_outside()
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# The `data` of the call could not be evaluated where the formula of the
# model was created: a model fitted inside a function, on data local to
# it, with a formula built outside. Nothing in the fit leads back to those
# data. NULL (no line) otherwise.
.cluster_data_unfound_hint <- function(src) {
  if (is.null(src$data_unfound)) {
    return(NULL)
  }
  sprintf(
    paste0(
      "The data of the model (`%s`) cannot be found from where its ",
      "formula was created, as when the model is fitted inside a function ",
      "on data local to it. Build the formula inside that function, or ",
      "give `cluster` as a vector with one value per row the model used."
    ),
    src$data_unfound
  )
}

# The positions, in the data of the call, of the rows of a model frame,
# by their names. A `subset` that repeats a row names the copies by
# make.unique() ("12", "12.1"): a name absent from the data is looked up
# again without that suffix. The values of the rows found are then
# checked against the model frame (.cluster_rows_mismatch()).
.cluster_rows_by_name <- function(rn, data_rn) {
  pos <- match(rn, data_rn)
  miss <- is.na(pos)
  if (any(miss)) {
    pos[miss] <- match(sub("\\.[0-9]+$", "", rn[miss]), data_rn)
  }
  pos
}

# The same positions for a model frame, by its integer row names when the
# frame and the data both have them (automatic names, or the numbers the
# rows kept through `subset` and the NA handling): an integer match, where
# the names as strings cost a tenth of a second on 200,000 rows.
.cluster_frame_rows <- function(mf, data) {
  int_rows <- function(x) {
    if (.row_names_info(x, 1L) < 0L) {
      return(seq_len(nrow(x)))
    }
    r <- attr(x, "row.names")
    if (is.integer(r)) r
  }
  a <- int_rows(mf)
  b <- int_rows(data)
  if (is.null(a) || is.null(b)) {
    return(.cluster_rows_by_name(rownames(mf), rownames(data)))
  }
  if (identical(a, b)) seq_along(a) else match(a, b)
}

# Do two numeric or logical vectors hold the same values? Missing values
# at the same places, the others equal to a relative 1e-6 of the largest.
# all.equal() compares absolute differences once the values are smaller
# than its tolerance, and would let through a variable of small values
# read on other rows.
.same_numbers <- function(a, b) {
  if (length(a) != length(b)) {
    return(FALSE)
  }
  a <- as.numeric(a)
  b <- as.numeric(b)
  tol <- 1e-6 * max(abs(b[is.finite(b)]), 0)
  isTRUE(all(
    (is.na(a) & is.na(b)) |
      (!is.na(a) & !is.na(b) & (a == b | abs(a - b) <= tol))
  ))
}

# The first variable of the model frame whose values differ on the rows
# read in the data of the call, NULL when none does. The variables of the
# frame are evaluated again in those data, the way model.frame() evaluated
# them for the fit: on every row of the data, the rows of the fit taken
# afterwards (`rows`, their positions; NULL when the data hold these rows
# alone, in order). A transformed term is compared like the others
# (`log(x)`, `factor(x)`; `poly(x, 2)` and `scale(x)` through the
# `predvars` of the frame), so a model made of such terms alone is checked
# too: `log(wage) ~ log(exper) + factor(region)` shares no column name
# with its data. When the variables cannot be evaluated (one of them is
# gone from the data, or `mf` is not a model frame), the columns the frame
# and the data share by name are compared. A factor and a character column
# hold the same values; a factor whose levels were reordered after the fit
# keeps its values.
.cluster_rows_mismatch <- function(mf, data, rows = NULL) {
  same <- function(a, b) {
    if (
      (is.factor(a) || is.factor(b)) &&
        !(is.factor(a) && is.factor(b) && identical(levels(a), levels(b)))
    ) {
      a <- as.character(a)
      b <- as.character(b)
    }
    a <- unclass(a)
    b <- unclass(b)
    if ((is.numeric(a) || is.logical(a)) && (is.numeric(b) || is.logical(b))) {
      return(.same_numbers(a, b))
    }
    isTRUE(all.equal(a, b, check.attributes = FALSE))
  }
  on_rows <- function(x) {
    if (is.null(rows)) {
      x
    } else if (is.null(dim(x))) {
      x[rows]
    } else {
      x[rows, , drop = FALSE]
    }
  }
  tt <- attr(mf, "terms")
  # The warnings of a term (`log()` of a negative value) were given when
  # the model was fitted.
  now <- if (!is.null(tt)) {
    suppressWarnings(tryCatch(
      stats::model.frame(tt, data = data, na.action = stats::na.pass),
      error = function(e) NULL
    ))
  }
  if (is.null(now) || !length(intersect(names(mf), names(now)))) {
    now <- data
  }
  for (v in intersect(names(mf), names(now))) {
    if (!same(mf[[v]], on_rows(now[[v]]))) {
      return(v)
    }
  }
  NULL
}

# Does the fit keep the frame it was fitted on? model.frame() returns that
# copy when it exists (`$model`, glmmTMB's `$frame`, the frame of a
# merMod); otherwise it rebuilds the frame from the data as they are now,
# and the comparison above would compare the data with themselves.
.fit_keeps_frame <- function(fit) {
  isS4(fit) ||
    (is.list(fit) &&
      (is.data.frame(fit[["model"]]) || is.data.frame(fit[["frame"]])))
}

# For a fit that keeps no frame (multinom by default, coxph, survreg, a
# fit with `model = FALSE`), the response it keeps is compared with that
# of the frame rebuilt from the current data, on the rows read there. What
# a fit keeps: `$y` (glm, coxph, survreg, rms with `y = TRUE`), which
# glm.fit() writes in the convention of its family
# (.glm_response_as_kept()); the shares of the categories of a multinom
# (`$residuals + $fitted.values`); `$fitted.values + $residuals` of an lm.
# NULL when they agree, the name of the response when they differ, NA
# when the fit keeps nothing to compare with.
.cluster_response_mismatch <- function(fit, mf) {
  agree <- function(a, b) {
    a <- unclass(a)
    b <- unclass(b)
    (is.numeric(a) || is.logical(a)) &&
      (is.numeric(b) || is.logical(b)) &&
      .same_numbers(a, b)
  }
  y_now <- if (!is.null(mf)) stats::model.response(mf)
  y_fit <- fit[["y"]]
  if (inherits(fit, "multinom")) {
    y_fit <- as.matrix(fit$residuals + fit$fitted.values)
    y_now <- if (is.matrix(y_now)) {
      y_now / rowSums(y_now)
    } else {
      outer(as.character(y_now), fit$lev, "==") * 1
    }
    # Two categories: multinom keeps the share of the second.
    if (ncol(y_fit) == 1L && ncol(y_now) == 2L) {
      y_now <- y_now[, 2L]
    }
  } else if (is.null(y_fit) && inherits(fit, "lm") && !inherits(fit, "glm")) {
    y_fit <- fit$fitted.values + fit$residuals
  }
  if (is.null(y_fit) || is.null(y_now)) {
    return(NA_character_)
  }
  if (agree(y_now, y_fit)) {
    return(NULL)
  }
  if (inherits(fit, "glm")) {
    used <- (fit$prior.weights %||% 1) > 0
    if (agree(.glm_response_as_kept(y_now)[used], y_fit[used])) {
      return(NULL)
    }
  }
  deparse1(stats::formula(fit)[[2L]])
}

# The response of the model evaluated on `data`, as a model frame of that
# single variable, for a fit whose whole frame cannot be rebuilt. NULL
# when the response cannot be evaluated either.
.response_frame <- function(fit, data) {
  tryCatch(
    {
      f <- stats::formula(fit)
      f[[3L]] <- 1
      stats::model.frame(f, data = data, na.action = stats::na.pass)
    },
    error = function(e) NULL
  )
}

# The response of a glm as glm.fit() keeps it in `$y`, in the convention
# of the binomial families (?family): a factor is 0 on its first level and
# 1 elsewhere, a two-column matrix of counts is the share of its first
# column. The family also sets it to 0 on the rows of zero weight, which
# the comparison leaves out.
.glm_response_as_kept <- function(y) {
  if (is.factor(y)) {
    return(as.numeric(y != levels(y)[1L]))
  }
  if (is.matrix(y) && ncol(y) == 2L) {
    n <- y[, 1L] + y[, 2L]
    return(ifelse(n > 0, y[, 1L] / n, 0))
  }
  y
}


# A cluster vector given on the rows of the data, before the fit dropped
# the rows with missing values: keep the rows the fit used, which its
# `na.action` lists, as the column name does (cluster_lookup_data()).
# Only when the lengths say so exactly: one value per row kept plus one
# per row dropped. A call with `subset` drops rows `na.action` does not
# list, and any other length is left to the refusal of
# .check_cluster_length(): a vector aligned by guess would be a wrong
# variance.
#
# mlogit is left out: its `cluster` has one value per choice situation,
# while its dropped rows are rows of the long format, one per
# alternative. Their counts do not add up.
.align_cluster_to_fit <- function(cluster, fit) {
  if (!is.atomic(cluster) || is.null(cluster) || inherits(fit, "mlogit")) {
    return(cluster)
  }
  cl <- tryCatch(stats::getCall(fit), error = function(e) NULL)
  if (!is.null(cl[["subset"]])) {
    return(cluster)
  }
  na <- .fit_na_action(fit)
  if (!length(na) || !is.numeric(na)) {
    return(cluster)
  }
  n_exp <- .expected_cluster_length(fit)
  if (
    is.na(n_exp) ||
      length(cluster) != n_exp + length(na) ||
      any(na < 1L | na > length(cluster))
  ) {
    return(cluster)
  }
  cluster[-as.integer(na)]
}

# The rows a fit dropped for missing values, where the fit keeps them:
# na.action() for most classes (merMod through its method), the attribute
# of the model frame stored in the fit otherwise (`$model` of betareg,
# zeroinfl and hurdle, `$frame` of glmmTMB). NULL when none is found.
.fit_na_action <- function(fit) {
  na <- tryCatch(stats::na.action(fit), error = function(e) NULL)
  # rms keeps a list of class "delete", whose `omit` holds the rows.
  if (inherits(na, "delete")) {
    return(na$omit)
  }
  if (length(na) || isS4(fit) || !is.list(fit)) {
    return(na)
  }
  for (slot in c("model", "frame")) {
    mf <- fit[[slot]]
    if (is.data.frame(mf) && length(attr(mf, "na.action"))) {
      return(attr(mf, "na.action"))
    }
  }
  NULL
}


# The data of a fit without `data` in its call, `with(d, lm(y ~ x))`: the
# columns are the variables of the environment of its formula. NULL unless
# that environment holds the variables of the model and `vars`, all of one
# length; the global environment is not data. The variables of the formula
# are looked up as R did when the model was fitted, in the enclosing
# environments too, and the shorter ones are left out: they are constants
# of the formula, `m` of `I(x - m)` or `k` of `ns(x, knots = k)`. With
# `global`, the workspace is data as well: the AME checks what it finds
# this way against the fit, which a cluster cannot.
.cluster_data_with <- function(fit, vars, global = FALSE) {
  f <- stats::formula(fit)
  env <- environment(f)
  # A clm has a formula for its scale and one for its nominal effects.
  parts <- if (inherits(fit, "clm")) unlist(lapply(fit$formulas, all.vars))
  need <- unique(c(all.vars(f), parts, vars))
  if (
    is.null(env) ||
      (!global && identical(env, globalenv())) ||
      !all(vapply(need, exists, NA, envir = env)) ||
      (!global && !all(vapply(vars, exists, NA, envir = env, inherits = FALSE)))
  ) {
    return(NULL)
  }
  cols <- mget(need, envir = env, inherits = TRUE)
  if (length(cols)) {
    n <- vapply(cols, NROW, 1L)
    short <- names(cols)[n < max(n[all.vars(f)])]
    cols <- cols[setdiff(names(cols), setdiff(short, vars))]
  }
  if (length(unique(vapply(cols, NROW, 1L))) != 1L) {
    return(NULL)
  }
  as.data.frame(cols, optional = TRUE)
}

# Helper: locate cluster variables for a fitted model. Tries
# `model.frame(fit)` first (variables that appear in the formula);
# falls back to the ORIGINAL `data` argument captured in
# `fit$call$data` (cluster variables that exist in the dataset but
# were not part of the model's RHS -- the common case). Returns a
# list:
#   df             : a data.frame containing the requested variables.
#   missing        : character vector of variables NOT found anywhere.
#   available      : character vector of column names in `df` for
#                    the error message.
#   tried_original : whether we needed to fall back to fit$call$data.
cluster_lookup_data <- function(fit, vars) {
  # model.frame() of an lme or gls is its model structure, not data: the
  # rows of the model come from .nlme_get_data(), `subset` and the NA
  # handling applied.
  if (inherits(fit, c("lme", "gls"))) {
    d <- .nlme_get_data(fit)
    if (!is.null(d)) {
      return(list(
        df = d,
        missing = setdiff(vars, names(d)),
        available = names(d),
        tried_original = TRUE
      ))
    }
  }
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  # The index of the long data of an mlogit fit is read by name like a
  # column (.mlogit_with_index()).
  if (inherits(fit, "mlogit") && !is.null(mf)) {
    mf <- .mlogit_with_index(mf)
  }
  # The rows the fit used, by their names in the data: those of the model
  # frame, or, for an rms fit whose model frame cannot be rebuilt (a cph
  # that dropped rows: survival's model.frame.coxph() expects the indices
  # rms does not keep), those of its design matrix.
  rn <- if (!is.null(mf)) {
    rownames(mf)
  } else if (inherits(fit, .RMS_CR_CLASSES) && !is.null(fit[["x"]])) {
    rownames(fit[["x"]])
  }
  if (!is.null(mf) && all(vars %in% names(mf))) {
    return(list(
      df = mf,
      missing = character(0),
      available = names(mf),
      tried_original = FALSE
    ))
  }
  # Fall back to the original `data` argument (full dataset). The call is
  # read by getCall(): `fit$call` fails on an S4 fit (a merMod keeps its
  # call in a slot), and a cluster column outside the model of an lmer
  # was refused as an unknown variable (2026-12-18).
  data_expr <- tryCatch(stats::getCall(fit)[["data"]], error = function(e) NULL)
  orig <- tryCatch(
    {
      if (is.null(data_expr)) {
        .cluster_data_with(fit, vars)
      } else {
        eval(data_expr, environment(stats::formula(fit)))
      }
    },
    error = function(e) NULL
  )
  if (is.null(orig) && !is.null(data_expr) && is.symbol(data_expr)) {
    # The call names its data, and they cannot be found from the
    # environment of the formula (.cluster_data_unfound_hint()).
    unfound <- list(data_unfound = as.character(data_expr))
  } else {
    unfound <- list()
  }
  if (inherits(fit, "mlogit") && is.data.frame(orig)) {
    orig <- .mlogit_with_index(orig)
  }
  if (!is.null(orig) && is.data.frame(orig)) {
    # The rows the cluster needs, those of the length check
    # (.expected_cluster_length()), not nobs(): it has no method for rq,
    # multinom or an rms Glm, counts the events of a coxph and the sum of
    # the weights of a polr or a clm, and leaves out the rows of zero
    # weight. With NA, the na.action subsetting below was skipped and the
    # length gate refused the column the model used.
    n_fit <- .expected_cluster_length(fit)
    # Many fits drop rows via NA-handling; sandwich / clubSandwich
    # require the cluster vector to have length nobs(fit). When the
    # original data has more rows, subset using the model frame's
    # `na.action` attribute (the standard R idiom for "rows the
    # model actually used").
    # n_fit is NA when no count of rows is known: skip the subsetting --
    # downstream length validation / capability gates handle the rest.
    # `full` keeps every row of the data and `rows` the positions of
    # those read: the variables of the model are evaluated on all of them
    # (.cluster_rows_mismatch()).
    full <- orig
    rows <- NULL
    if (!is.na(n_fit) && !is.null(rn)) {
      na_action <- if (is.null(mf)) NULL else attr(mf, "na.action")
      # The model frame keeps the row names of the rows the fit used,
      # those left by `subset` and by the NA handling. They are read by
      # name also when the data have as many rows as the fit: data sorted
      # after the fit, their names kept, give back the rows of the fit.
      pos <- if (is.null(mf)) {
        .cluster_rows_by_name(rn, rownames(orig))
      } else {
        .cluster_frame_rows(mf, orig)
      }
      if (
        length(rn) == n_fit &&
          !anyNA(pos) &&
          !any(names(na_action) %in% rn)
      ) {
        if (!identical(pos, seq_len(nrow(orig)))) {
          rows <- pos
        }
      } else if (
        nrow(orig) != n_fit &&
          !is.null(na_action) &&
          nrow(orig) - length(na_action) == n_fit
      ) {
        rows <- seq_len(nrow(orig))[-na_action]
      }
      if (!is.null(rows)) {
        orig <- orig[rows, , drop = FALSE]
      }
    }
    have <- intersect(vars, names(orig))
    if (length(have) == length(vars)) {
      # The rows read must be those of the fit: the variables of the
      # model frame are compared with the data on them. Names alone do
      # not tell, once the data were sorted and renamed 1..n. A fit
      # without its frame is checked by the response it keeps, and
      # refused when it keeps none (`changed` is then NA).
      # mlogit reads its long rows by their index
      # (.mlogit_cluster_per_situation()).
      changed <- if (
        !is.null(mf) &&
          !is.na(n_fit) &&
          nrow(orig) == n_fit &&
          !inherits(fit, "mlogit")
      ) {
        if (!.fit_keeps_frame(fit)) {
          .cluster_response_mismatch(fit, mf)
        } else if (nrow(mf) == n_fit) {
          .cluster_rows_mismatch(mf, full, rows)
        }
      } else if (
        is.null(mf) &&
          !is.na(n_fit) &&
          nrow(orig) == n_fit &&
          !(inherits(fit, .RMS_CR_CLASSES) && is.null(fit[["y"]]))
      ) {
        # No frame can be rebuilt (an rms cph that dropped rows, read by
        # the row names of its design matrix): the response the fit keeps
        # is compared with the response of the rows read. An rms fit
        # without `y = TRUE` is left to the gate of its variance, which
        # asks for both matrices.
        .cluster_response_mismatch(fit, .response_frame(fit, orig))
      }
      return(list(
        df = orig,
        missing = character(0),
        available = names(orig),
        tried_original = TRUE,
        changed = changed
      ))
    }
    return(list(
      df = orig,
      missing = setdiff(vars, names(orig)),
      available = names(orig),
      tried_original = TRUE
    ))
  }
  # Last resort: report what model.frame had.
  c(
    list(
      df = mf %||% data.frame(),
      missing = setdiff(vars, names(mf %||% data.frame())),
      available = names(mf %||% data.frame()),
      tried_original = FALSE
    ),
    unfound
  )
}


# Dispatch wrapper for `table_regression(cluster = ...)`. Detects
# whether `cluster` is a per-model list and resolves each element
# against its model's `model.frame`. Returns a list of length
# `length(models)` (vectors / NULL), or a single resolved cluster
# (vector / NULL) when one cluster is recycled across all models.
#
# A "list of clusters" is detected as: a plain list whose first
# element is NULL, a formula, a string, or an atomic vector.
# Heuristically excludes a single atomic vector (which is itself a
# vector cluster) and a single formula (formulas are lists under
# the hood but inherit "formula").
resolve_cluster_arg <- function(cluster, models, call = rlang::caller_env()) {
  if (is.null(cluster)) {
    return(NULL)
  }
  if (inherits(cluster, "formula")) {
    # Single formula -> recycle to all models.
    return(lapply(models, function(m) resolve_cluster(cluster, m, call = call)))
  }
  if (is.character(cluster) && length(cluster) == 1L) {
    return(lapply(models, function(m) resolve_cluster(cluster, m, call = call)))
  }
  # A plain list (not an atomic vector) treated as per-model.
  if (
    is.list(cluster) && !is.atomic(cluster) && identical(class(cluster), "list")
  ) {
    if (length(cluster) != length(models)) {
      spicy_abort(
        c(
          sprintf(
            "`cluster` is a list of length %d but `models` has length %d.",
            length(cluster),
            length(models)
          ),
          "i" = paste0(
            "Pass one cluster (recycled to all models) or a ",
            "list of length(models)."
          )
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    return(Map(
      function(cl, m) resolve_cluster(cl, m, call = call),
      cluster,
      models
    ))
  }
  # Single atomic vector -> recycled to all models.
  lapply(models, function(m) resolve_cluster(cluster, m, call = call))
}
