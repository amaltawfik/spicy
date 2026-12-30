# The checks and the fitting shared by the functions that fit their own
# models and hand them to `table_regression()` as one bundle:
# table_regression_uv() and table_regression_outcomes(). Each helper
# keeps the message, the class and the `call` of the error the user
# sees; a helper that names the calling function takes it as an argument.

# The names `...` passes to `table_regression()`: every one an argument
# of it, typed in full. `models`, `layout` and the arguments the calling
# function has itself (`own_args`, the names of its formals) are not,
# and an unnamed argument has nowhere to go. `layout_msg`, the refusal of
# `layout`, says what the table of the calling function is.
.screen_check_dots <- function(
  dot_names,
  n_dots,
  own_args,
  fun = "table_regression_uv",
  layout_msg = c(
    "`layout` does not apply to a univariable screen: the screen is one table.",
    "i" = "Stack several screens with `table_stack()`."
  ),
  call = rlang::caller_env()
) {
  if (n_dots == 0L) {
    return(invisible(NULL))
  }
  if (is.null(dot_names) || any(!nzchar(dot_names))) {
    spicy_abort(
      c(
        "Every argument passed through `...` must be named.",
        "i" = "They go to `table_regression()`, by name."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  # `layout` lays out several models; the bundle is one table.
  if ("layout" %in% dot_names) {
    spicy_abort(layout_msg, class = "spicy_invalid_input", call = call)
  }
  known <- setdiff(
    names(formals(table_regression)),
    c("models", "layout", own_args)
  )
  bad <- setdiff(dot_names, known)
  if (length(bad) == 0L) {
    return(invisible(NULL))
  }
  hints <- character(0)
  for (b in bad) {
    cand <- known[startsWith(known, b)]
    if (length(cand) == 1L) {
      hints <- c(
        hints,
        "i" = sprintf(
          "Did you mean `%s`? Arguments are matched by their full name.",
          cand
        )
      )
    }
  }
  spicy_abort(
    c(
      sprintf(
        "Unknown argument%s of `%s()`: %s.",
        if (length(bad) > 1L) "s" else "",
        fun,
        paste0("`", bad, "`", collapse = ", ")
      ),
      hints,
      "i" = "The arguments of `...` go to `table_regression()`, each by its full name."
    ),
    class = "spicy_invalid_input",
    call = call
  )
}


# Normalize `family` the way stats::glm() itself does -- the name
# ("binomial") or the bare constructor (binomial) becomes the family
# object -- so every check after it can read `family$family` safely
# instead of erroring on `$` for atomic vectors / closures. `env` is the
# frame a name is looked up from: the caller of the user-facing function.
.screen_normalize_family <- function(
  family,
  env,
  call = rlang::caller_env()
) {
  if (is.character(family) && length(family) == 1L && !is.na(family)) {
    family <- tryCatch(
      get(family, mode = "function", envir = env),
      error = function(e) family
    )
  }
  if (is.function(family)) {
    family <- tryCatch(family(), error = function(e) family)
  }
  if (!inherits(family, "family")) {
    spicy_abort(
      c(
        paste0(
          "`family` must be a stats::family object, its name, or ",
          "its constructor function."
        ),
        "i" = paste0(
          "E.g. `family = binomial()`, `family = \"binomial\"`, ",
          "or `family = binomial`."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  .name_link(family)
}


# A gaussian/identity glm is lm by another name; the right spelling
# exists as an argument, so point straight at it (the generic "refit
# with lm()" caveat would be off-target here). `hint` says how the
# calling function fits a linear model.
.screen_refuse_gaussian_glm <- function(
  method,
  family,
  hint = "Use `method = \"lm\"` for the linear screen.",
  call = rlang::caller_env()
) {
  if (
    identical(method, "glm") &&
      identical(family$family, "gaussian") &&
      identical(family$link, "identity")
  ) {
    spicy_abort(
      c(
        paste0(
          "`family = gaussian()` with the identity link is ",
          "`lm` by another name."
        ),
        "i" = hint
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  invisible(NULL)
}


# Cluster contract of a bundle: ONE value per row of `data`. The
# single-model contract (length = the fit's estimation sample) cannot be
# satisfied by one vector when the Ns of the fits differ, so the vector
# is aligned per fit (.screen_cluster_for_fit()). `what` names the table
# of the calling function in the refusal of a list.
.screen_check_cluster <- function(
  cluster,
  n_rows,
  what = "a univariable screen",
  call = rlang::caller_env()
) {
  if (is.null(cluster)) {
    return(invisible(NULL))
  }
  # A data frame (`data["id"]` for `data$id`), a formula or another object
  # that is no vector is refused as by table_regression()
  # (.abort_cluster_type()); a plain list is a list of clusters per model.
  if (!is.atomic(cluster) && !identical(class(cluster), "list")) {
    .abort_cluster_type(cluster, "cluster", call, vector_only = TRUE)
  }
  if (!is.atomic(cluster)) {
    spicy_abort(
      c(
        sprintf("`cluster` must be a single vector for %s.", what),
        "i" = paste0(
          "Supply one value per row of `data`; per-model ",
          "cluster lists are not meaningful here."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (length(cluster) != n_rows) {
    spicy_abort(
      sprintf(
        "`cluster` must have one value per row of `data` (%d), not %d.",
        n_rows,
        length(cluster)
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  invisible(NULL)
}


# The rows of `data` complete on `vars`, and the cluster vector cut to
# them. `[.data.frame` drops the `label` attribute of plain vectors and
# factors (a tibble keeps it): the subset must not take the variables'
# labels away from `labels = TRUE`.
.screen_complete_cases <- function(data, vars, cluster = NULL) {
  cc <- stats::complete.cases(data[, vars])
  kept <- data[cc, , drop = FALSE]
  for (nm in vars) {
    lab <- attr(data[[nm]], "label", exact = TRUE)
    if (!is.null(lab)) {
      attr(kept[[nm]], "label") <- lab
    }
  }
  if (!is.null(cluster)) {
    cluster <- cluster[cc]
  }
  list(data = kept, cluster = cluster)
}


# Linear model on a categorical outcome: lm() cannot model a factor
# response. A two-level outcome is coded 0/1 on its second level -- the
# glm convention -- so the linear model is a linear probability model for
# P(outcome = second level). Under the DEFAULTED method the choice is
# disclosed in a classed warning (LPM coefficients are probability
# differences, comparable across models; Mood 2010); explicit
# `method = "lm"` is an informed choice and stays silent. More than two
# observed levels are refused. Returns `data`, the outcome recoded.
# `texts` words the warning and the refusal for the calling table
# (.SCREEN_LPM_TEXTS, the univariable screen's).
.screen_lpm_recode <- function(
  data,
  outcome_name,
  method_supplied,
  texts = .SCREEN_LPM_TEXTS,
  call = rlang::caller_env()
) {
  y <- data[[outcome_name]]
  lpm_level <- NULL
  if (is.factor(y) || is.character(y) || is.logical(y)) {
    y_fac <- if (is.logical(y)) {
      factor(y, levels = c(FALSE, TRUE))
    } else {
      droplevels(as.factor(y))
    }
    if (nlevels(y_fac) == 2L) {
      lpm_level <- levels(y_fac)[2L]
      data[[outcome_name]] <- as.integer(y_fac) - 1L
    } else {
      spicy_abort(
        c(
          sprintf(texts$levels, outcome_name, nlevels(y_fac)),
          "i" = texts$levels_hint
        ),
        class = "spicy_invalid_data",
        call = call
      )
    }
  } else if (all(y[!is.na(y)] %in% c(0, 1)) && any(!is.na(y))) {
    lpm_level <- "1"
  }
  if (!is.null(lpm_level) && !method_supplied) {
    spicy_warn(
      c(
        sprintf(texts$binary, outcome_name, outcome_name, lpm_level),
        "i" = paste0(
          "Its coefficients are probability differences ",
          "(comparable across models; Mood 2010). Consider ",
          "`vcov = \"HC3\"` for the model's built-in ",
          "heteroskedasticity."
        ),
        "i" = texts$glm_hint
      ),
      class = "spicy_model_choice"
    )
  }
  data
}

.SCREEN_LPM_TEXTS <- list(
  binary = paste0(
    "`%s` is binary: the default linear screen fits a linear ",
    "probability model for P(%s = %s)."
  ),
  glm_hint = paste0(
    "For the logistic screen, use `method = \"glm\"` ",
    "(odds ratios with `exponentiate = TRUE`)."
  ),
  levels = paste0(
    "The linear screen needs a numeric or two-level outcome; ",
    "`%s` has %d observed levels."
  ),
  levels_hint = paste0(
    "Multinomial outcomes have no univariable screen: fit ",
    "`nnet::multinom()` models and pass them to ",
    "`table_regression()`."
  )
)


# The `weights` of a bundle: the name of one numeric column of `data`,
# NULL without weights. The column is selected as `exposure` is: its
# name, unquoted or as a string, a string held in an object, or
# `all_of()`. Its values are checked as the descriptive tables check
# them. A missing weight takes its row out of the models, as `lm()`,
# `glm()` and `coxph()` do. A vector that is no column is refused: the
# call of each model names the column, and the note reads it there.
.screen_weights_column <- function(quo, data, call = rlang::caller_env()) {
  if (rlang::quo_is_null(quo)) {
    return(NULL)
  }
  hint <- "Add the weights to `data` and name the column: `weights = w`."
  expr <- rlang::quo_get_expr(quo)
  if (!(rlang::is_symbol(expr) && rlang::as_string(expr) %in% names(data))) {
    # Evaluated outside the data first: NULL held in an object means no
    # weights, and a vector of values is no column (tidyselect would read
    # numbers as positions).
    probe <- .selection_probe(quo, data)
    if (probe$ok && is.null(probe$value)) {
      return(NULL)
    }
    if (probe$ok && !is.character(probe$value)) {
      spicy_abort(
        c(
          "`weights` must name a column of `data`, not hold values.",
          "i" = hint
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
  }
  name <- tryCatch(
    resolve_single_column_selection(quo, data, "weights", call = call),
    error = function(e) {
      if (inherits(e, "spicy_missing_column")) {
        stop(e)
      }
      spicy_abort(
        c(
          sprintf(
            "`weights` must name one column of `data`, not `%s`.",
            deparse1(expr)
          ),
          "i" = hint
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
  )
  w <- data[[name]]
  .check_integer64(w, "`weights`", call = call)
  if (!is.numeric(w)) {
    spicy_abort(
      sprintf(
        "`weights` must be a numeric column; `%s` is %s.",
        name,
        .screen_class_phrase(w)
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  .check_weights_values(as.vector(unclass(w)), call = call)
  name
}

.screen_class_phrase <- function(x) {
  cls <- class(x)[1L]
  sprintf("%s `%s`", if (grepl("^[aeiou]", cls)) "an" else "a", cls)
}

# Weights of 0 under a Cox model: coxph() refuses them, and dropping the
# rows here would change the table silently. Refused up front, with the
# count, before any model is fitted.
.screen_refuse_zero_weights <- function(
  data,
  weights_name,
  is_cox,
  call = rlang::caller_env()
) {
  if (is.null(weights_name) || !is_cox) {
    return(invisible(NULL))
  }
  n0 <- sum(data[[weights_name]] == 0, na.rm = TRUE)
  if (n0 > 0L) {
    spicy_abort(
      c(
        sprintf(
          "The `weights` column `%s` has %d row%s of weight 0, which a Cox model refuses.",
          weights_name,
          n0,
          if (n0 == 1L) "" else "s"
        ),
        "i" = "Drop those rows from `data`, or give them a positive weight."
      ),
      class = "spicy_invalid_data",
      call = call
    )
  }
  invisible(NULL)
}

# The rows a bundle's models use, for the note of `complete_cases`: the
# complete rows, less those of weight 0, which `nobs()` does not count.
.screen_n_used <- function(data, weights_name) {
  if (is.null(weights_name)) {
    return(nrow(data))
  }
  sum(data[[weights_name]] > 0, na.rm = TRUE)
}

# A survival outcome of a Cox screen: a `Surv(time, status)` expression,
# kept unevaluated (the tbl_uvregression convention), whose variables are
# columns of `data`. Returns the columns it reads and the expression as
# the left-hand side of the formula.
.screen_surv_outcome <- function(expr, data, call = rlang::caller_env()) {
  is_surv_call <- is.call(expr) &&
    deparse1(expr[[1L]]) %in% c("Surv", "survival::Surv")
  if (!is_surv_call) {
    spicy_abort(
      c(
        paste0(
          "`method = \"coxph\"` needs a survival outcome: ",
          "`outcome = Surv(time, status)`."
        ),
        "i" = sprintf("Got `%s`.", deparse1(expr))
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  vars <- intersect(all.vars(expr), names(data))
  if (length(vars) == 0L) {
    spicy_abort(
      "The `Surv()` outcome references no column of `data`.",
      class = "spicy_invalid_input",
      call = call
    )
  }
  # A misspelled column: a name that is no object of the workspace either
  # (`Surv(time, status == k)`), a function of that name left aside.
  lost <- setdiff(all.vars(expr), names(data))
  lost <- lost[vapply(
    lost,
    function(v) is.function(get0(v, envir = globalenv()) %||% identity),
    logical(1)
  )]
  if (length(lost) > 0L) {
    spicy_abort(
      sprintf(
        "The `Surv()` outcome names %s, which `data` does not have.",
        .screen_join_names(lost)
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  list(vars = vars, response = deparse1(expr))
}

# A column with a role of its own given as the weights too.
.screen_refuse_weights_role <- function(
  weights_name,
  cols,
  arg,
  call = rlang::caller_env()
) {
  if (!is.null(weights_name) && weights_name %in% cols) {
    .abort_role_in_selection(weights_name, arg, "`weights`", call)
  }
  invisible(NULL)
}


# One model of a bundle: `response ~ rhs_names`, the right-hand side
# backticked, the response as given (a backticked column name, or the
# verbatim `Surv()` expression of a Cox model). The formula's
# environment is this frame, which holds the `data` and `family` the
# call of the fit names. `weights`, a column name, enters the call as
# that name, so the fit's call reads `weights = w` as a typed one would.
# The fit drops its rows by the session `na.action`: under na.exclude it
# reads as its na.omit twin, as a fit passed to table_regression() does
# (.fit_as_omit()).
.screen_fit <- function(
  rhs_names,
  response,
  method,
  data,
  family,
  weights = NULL
) {
  f <- stats::reformulate(paste0("`", rhs_names, "`"), response = response)
  environment(f) <- environment()
  cl <- switch(
    method,
    lm = quote(stats::lm(f, data = data)),
    coxph = quote(survival::coxph(f, data = data)),
    quote(stats::glm(f, data = data, family = family))
  )
  if (!is.null(weights)) {
    cl$weights <- as.name(weights)
  }
  .fit_as_omit(eval(cl))
}

# .screen_fit(), its failure refused with `failed` as the headline and
# the error of the fitting function below it. The warnings of the
# fitting function go to `log` under `who` (.screen_warning_log()),
# which says each one once for the whole table.
.screen_fit_or_abort <- function(
  rhs_names,
  response,
  method,
  data,
  family,
  failed,
  weights = NULL,
  log = NULL,
  who = NA_character_,
  call = rlang::caller_env()
) {
  fit <- withCallingHandlers(
    tryCatch(
      .screen_fit(rhs_names, response, method, data, family, weights),
      error = function(e) {
        spicy_abort(
          c(failed, "x" = conditionMessage(e)),
          class = "spicy_invalid_data",
          call = call
        )
      }
    ),
    warning = function(w) {
      if (!is.null(log)) {
        log$msg <- c(log$msg, conditionMessage(w))
        log$who <- c(log$who, who)
        invokeRestart("muffleWarning")
      }
    }
  )
  # A Cox outcome without an event in the rows used: coxph() returns a
  # fit whose coefficients are all dropped.
  if (identical(method, "coxph") && isTRUE(fit$nevent == 0)) {
    spicy_abort(
      c(failed, "x" = sprintf("`%s` has no event in the rows used.", response)),
      class = "spicy_invalid_data",
      call = call
    )
  }
  fit
}

# The warnings of a bundle's fits, gathered by .screen_fit_or_abort() and
# said once each, with the models that raised them: `describe` turns the
# `who` of those models into the sentence that names them.
.screen_warning_log <- function() {
  log <- new.env(parent = emptyenv())
  log$msg <- character()
  log$who <- character()
  log
}

.screen_emit_fit_warnings <- function(log, describe) {
  for (m in unique(log$msg)) {
    spicy_warn(
      c(m, "i" = describe(unique(log$who[log$msg == m]))),
      class = c("spicy_fit_warning", "spicy_passthrough")
    )
  }
  invisible(NULL)
}

# "`a`", "`a` and `b`", "`a`, `b` and `c`".
.screen_join_names <- function(x) {
  x <- sprintf("`%s`", x)
  n <- length(x)
  if (n < 2L) {
    return(x)
  }
  paste(paste(x[-n], collapse = ", "), x[n], sep = " and ")
}

# The models of a bundle as a refusal names them: their class and the
# function that fitted them.
.screen_function <- function(bundle) {
  if (inherits(bundle, "spicy_uv_screen")) {
    "table_regression_uv"
  } else {
    "table_regression_outcomes"
  }
}

.screen_models_label <- function(bundle) {
  cls <- unique(vapply(bundle$fits, function(f) class(f)[1L], character(1)))
  sprintf(
    "the %s models of `%s()`",
    .screen_join_names(cls),
    .screen_function(bundle)
  )
}


# Stamp the column name the user typed for `cluster` on the vector (or on
# each vector of a list): subsetting strips attributes, and the footer
# says "clusters by region" instead of "cluster vector supplied".
.screen_stamp_cluster <- function(cluster, cluster_name) {
  if (is.null(cluster) || is.na(cluster_name)) {
    return(cluster)
  }
  if (is.list(cluster)) {
    lapply(cluster, function(x) {
      attr(x, "spicy_cluster_name") <- cluster_name
      x
    })
  } else {
    attr(cluster, "spicy_cluster_name") <- cluster_name
    cluster
  }
}


# The labels the note gives the weights and cluster columns of a bundle,
# `vars`, as the `note_labels` of table_regression(): from `note_labels`,
# else from `labels`. A column that keeps its name is left out.
.screen_note_labels <- function(vars, data, labels, note_labels) {
  vars <- intersect(vars, names(data))
  shown <- resolve_variable_labels(data, vars, labels)
  noted <- .note_labels_of(vars, shown, note_labels)
  if (any(noted != vars)) stats::setNames(noted, vars)[noted != vars]
}


# `do.call()` hands `table_regression()` the function itself, so an
# error raised in it carries no name a header can print ("Error:"), and
# a base error the deparse of its whole body. Both are re-signaled with
# `call`, the call of the function the user called. Whether the caller
# typed the title is stamped on the table, for `table_stack()`, which
# labels a panel by its title only then. The path of a file, the table
# sent to the clipboard come back invisibly, as from table_regression().
# `log`: the warnings of the fits, already said.
.screen_call_table_regression <- function(
  models,
  args,
  call,
  title_typed,
  log = NULL
) {
  warnings_close <- .engine_warnings_open()
  on.exit(warnings_close(), add = TRUE)
  .engine_warnings$seen <- c(.engine_warnings$seen, log$msg)
  res <- withVisible(withCallingHandlers(
    do.call(table_regression, c(list(models), args)),
    error = function(e) {
      cl <- conditionCall(e)
      if (
        inherits(e, "spicy_error") || (is.call(cl) && is.function(cl[[1L]]))
      ) {
        e$call <- call
        stop(e)
      }
    }
  ))
  out <- res$value
  if (inherits(out, "spicy_regression_table")) {
    attr(out, "spicy_title_typed") <- title_typed
  }
  if (res$visible) out else invisible(out)
}


# The bundle-level cluster vector has one value per row of the data;
# each fit wants one per row of its OWN estimation sample. A formula or a
# column name (a table of fitted models) is read in the data of each
# model; a variable that model's data lacks is refused, naming `who`.
.screen_cluster_for_fit <- function(cluster, fit, who = NULL) {
  if (
    inherits(cluster, "formula") ||
      (is.character(cluster) && length(cluster) == 1L)
  ) {
    return(withCallingHandlers(
      resolve_cluster(cluster, fit, call = NULL),
      spicy_error = function(e) {
        spicy_abort(
          sprintf(
            "`cluster` cannot be read in the data of the model for `%s`.",
            who
          ),
          class = "spicy_invalid_input",
          parent = e
        )
      }
    ))
  }
  if (!is.null(cluster) && is.atomic(cluster)) {
    om <- stats::na.action(fit)
    if (!is.null(om) && length(cluster) != .uv_fit_n(fit)) {
      cluster <- cluster[-om]
    }
  }
  cluster
}


# The frame of one fit of a bundle. The N column is the bundle's own
# (one N per block), and a bundle neither standardizes nor computes the
# Satterthwaite AME of its fits.
.screen_block_frame <- function(
  fit,
  model_id,
  vcov,
  cluster,
  boot_n,
  ci_level,
  ci_method,
  exponentiate,
  show_columns,
  show_fit_stats,
  cluster_name,
  tau,
  at_time,
  df = NULL
) {
  as_regression_frame_validated(
    fit,
    model_id = model_id,
    vcov = vcov,
    cluster = cluster,
    boot_n = boot_n,
    ci_level = ci_level,
    ci_method = ci_method,
    standardized = "none",
    exponentiate = exponentiate,
    show_columns = setdiff(show_columns, "n"),
    show_fit_stats = show_fit_stats,
    use_ame_satterthwaite = FALSE,
    cluster_name = cluster_name,
    tau = tau,
    at_time = at_time,
    df = df
  )
}


# The `info` of the composite frame of a bundle, pooled from the frames
# of its fits (`frames`, one per fit, in the order of `fits`). It starts
# from the first fit's, and carries `frame_class` as its own class.
.screen_pool_info <- function(frames, fits, ns, frame_class) {
  base_info <- frames[[1L]]$info
  # Per-fit flags must be pooled, not read off the first fit: any
  # rank-deficient model keeps its footer disclosure.
  singular <- vapply(
    frames,
    function(fr) isTRUE(fr$info$extras$has_singular),
    logical(1)
  )
  singular_terms <- unlist(lapply(frames[singular], function(fr) {
    fr$info$extras$singular_terms
  }))
  # Partial effect sizes are computed PER FIT and their rows survive into
  # the bundle, so the pooled frame declares the capability the wrapped
  # fits actually have -- an lm / glm / mixed screen fills the column, a
  # coxph or multinom screen leaves it empty and says so.
  any_partial_es <- any(vapply(
    frames,
    function(fr) isTRUE(fr$info$supports$partial_effect_size),
    logical(1)
  ))

  info <- base_info
  info$class <- frame_class
  # The classes the bundle stands for. `info$class` is the composite's
  # own name, which says nothing to a user reading a refusal: a message
  # about `uv_screen` names an internal object, not the models they
  # passed. Capability guards read this instead.
  info$extras$screen_classes <- unique(vapply(
    fits,
    function(f) class(f)[1L],
    character(1)
  ))
  info$n_obs <- max(ns)
  # A fit that did not converge keeps its note (R/regression_convergence.R),
  # named by its predictor or outcome.
  conv <- lapply(frames, function(fr) fr$info$extras$convergence_note)
  hit <- which(!vapply(conv, is.null, logical(1)))
  info$extras$convergence_note <- if (length(hit)) {
    who <- names(fits) %||% vapply(frames, function(fr) fr$info$dv, "")
    line <- function(k) {
      spicy_fmt("note_model_line", who[k], .case_after_label(conv[[k]]))
    }
    paste(vapply(hit, line, ""), collapse = "\n")
  }
  info$extras$has_singular <- any(singular)
  info$extras$singular_terms <- unique(as.character(singular_terms))
  # The df `df` gave each fit ("residual" differs from fit to fit).
  if (!is.null(base_info$extras$df_set)) {
    sets <- lapply(frames, function(fr) fr$info$extras$df_set)
    info$extras$df_set$df <- unique(unlist(lapply(sets, `[[`, "df")))
    info$extras$df_set$kept <- any(vapply(sets, function(s) isTRUE(s$kept), NA))
    info$extras$df_set$ame <- any(vapply(sets, function(s) isTRUE(s$ame), NA))
  }
  # The composite is not class "glm", so the footer's vcov theme would
  # fall back to the frame's raw vcov_label and print a different string
  # than a glm next to it ("Model-based (asymptotic)" vs "classical
  # (Fisher information)"), splitting the note into per-model lines.
  # Resolve the label the same way the footer would for the underlying
  # fits, so the two groups dedupe to one line.
  info$vcov_label <- format_vcov_label_from_frame(list(info = base_info))
  # Model-level statistics are undefined for a bundle (one fit per
  # block): blank them so the fit-stat rows print nothing under its
  # group. The display-blank marker keeps the renderers from en-dashing
  # these cells like a mixed-table class mismatch.
  info$fit_stats <- .blank_fit_stats(info$fit_stats)
  info$extras$fit_stats_display_blank <- TRUE
  # The pooled frame is not a fit: no AME backend, no single R-squared,
  # nothing to compare a hierarchy against (`nested = TRUE` is refused
  # upstream). The partial-effect flag is the exception, because those
  # rows come from the wrapped fits and are already in `coefs`.
  info$supports$ame <- FALSE
  info$supports$partial_effect_size <- any_partial_es
  info$supports$classical_r2 <- FALSE
  info$supports$nested_lrt <- FALSE
  info$supports$standardise_refit <- FALSE
  info
}
