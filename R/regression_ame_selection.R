# ---------------------------------------------------------------------------
# Average marginal effects of a sample-selection fit
# (sampleSelection::selection() and heckit()).
#
# Each equation has the AME of its own quantity:
#   * the selection equation, a probit: the probability of being observed,
#     Phi(z'g), averaged over the rows of the fit;
#   * the outcome equation: the mean of the outcome in the whole population,
#     observed or not, x'b for a continuous outcome and Phi(x'b) for a
#     binary one, averaged over the rows of the fit whose outcome regressors
#     are known (a row not selected may lack them).
# Each quantity depends on the coefficients of its own equation alone, so the
# delta method takes the block of the covariance of the fit for that
# equation, and the AME is that of a generalized linear model with these
# coefficients and this block. .selection_ame_view() builds that model, and
# the AME rows come from the path every class shares
# (.attach_ame_to_frame_coefs()). The default prediction of marginaleffects
# for the class is the probability of selection in both equations: it is not
# used.
# ---------------------------------------------------------------------------

# Why the AME of a selection fit are not computed, NULL when they are. The
# sentence goes to the error or the warning of table_regression().
.selection_ame_refused <- function(fit) {
  if (!identical(as.character(fit$tobitType), "2")) {
    paste0(
      "the AME is computed for a sample-selection model, whose outcome is ",
      "observed on the selected rows only, and not for a treatment-effects ",
      "model."
    )
  } else if (identical(fit$outcomeVar, "interval")) {
    paste0(
      "the AME is computed for a continuous or a binary outcome, and not for ",
      "an outcome observed in intervals (`boundaries`)."
    )
  }
}

# The coefficient rows of a selection fit with the AME of its two equations,
# when the columns ask for one.
.selection_attach_ame <- function(coefs, fit, ci_level, show_columns) {
  if (!any(.AME_COLUMN_TOKENS %in% show_columns)) {
    return(coefs)
  }
  rows <- .selection_ame_rows(fit)
  if (is.character(rows)) {
    .warn_ame_data_check(fit, rows)
    return(coefs)
  }
  # The warnings on an equation name it (.ame_where()).
  on.exit(.ame_state$equation <- NULL, add = TRUE)
  blocks <- lapply(names(rows$designs), function(eq) {
    .ame_state$equation <- eq
    own <- coefs[coefs$outcome_level %in% eq, , drop = FALSE]
    # An equation without a predictor has no AME to compute.
    if (!length(attr(rows$terms[[eq]], "term.labels"))) {
      return(own)
    }
    prefix <- paste0(eq, ": ")
    texts <- c("term", "label")
    own[texts] <- lapply(own[texts], substring, nchar(prefix) + 1L)
    own$outcome_level <- NA_character_
    view <- .selection_ame_view(fit, eq, rows)
    own <- .attach_ame_to_frame_coefs(own, view, ci_level, show_columns)
    if (any(fit$fixed)) {
      own <- .selection_ame_held(own, fit, eq, rows, view)
    }
    own[texts] <- lapply(own[texts], function(x) paste0(prefix, x))
    own$outcome_level <- eq
    own$is_intercept <- own$is_intercept %in% TRUE
    own
  })
  do.call(rbind, blocks)
}

# Whether an equation is a probit: that of the selection, and that of a
# binary outcome. The equation of a continuous outcome is linear.
.selection_is_probit <- function(fit, eq) {
  eq == "selection" || identical(fit$outcomeVar, "binary")
}

# An AME that no estimated coefficient enters is a constant: it stands
# without a standard error and a test, as the coefficients held by `fixed`
# do. In a linear equation, only those it moves enter it. In a probit, all
# those of the equation do, `mean(dnorm(eta)) * b`, unless those it moves are
# held at 0: the delta method counts the variance of the estimated ones, that
# of a held one being 0 in vcov().
.selection_ame_held <- function(coefs, fit, eq, rows, view) {
  at <- fit$param$index[[c(selection = "betaS", outcome = "betaO")[[eq]]]]
  free <- !fit$fixed[at]
  enters <- free | (.selection_is_probit(fit, eq) & stats::coef(fit)[at] != 0)
  X <- rows$designs[[eq]]
  trm <- rows$terms[[eq]]
  mf <- rows$frames[[eq]]
  labels <- c("1", attr(trm, "term.labels"))
  vars <- lapply(labels[attr(X, "assign") + 1L], .ame_row_vars)
  refs <- .term_references(view, rows$data)
  # The coefficients an AME moves: those of its variable or, for a level of a
  # factor, those that set it apart from its reference, whatever the coding.
  moved <- function(v, level) {
    col <- gsub("`", "", v, fixed = TRUE)
    lv <- if (.spicy_is_categorical(mf[[col]])) .spicy_cat_levels(mf[[col]])
    nth <- match(level, .level_names(lv))
    if (is.na(nth)) {
      return(vapply(vars, function(set) any(.ame_row_vars(v) %in% set), NA))
    }
    on <- lapply(c(lv[nth], refs[[v]]$reference %||% lv[1L]), function(l) {
      mf[[col]] <- factor(rep(l, nrow(mf)), lv, exclude = NULL)
      stats::model.matrix(trm, mf, attr(X, "contrasts"))
    })
    apart <- colSums(abs(on[[1L]] - on[[2L]]), na.rm = TRUE)
    apart > 1e-8 * colSums(abs(on[[1L]]) + abs(on[[2L]]), na.rm = TRUE)
  }
  inference <- c("std_error", "ci_lower", "ci_upper", "statistic", "p_value")
  for (i in which(coefs$estimate_type == "ame")) {
    own <- moved(coefs$parent_var[i], coefs$label[i])
    if (!any(free) || !any(enters[own])) {
      coefs[i, c(inference, "df", "test_type")] <- NA
    }
  }
  coefs
}

# The rows of a selection fit, for its AME: what .selection_read_rows()
# reads in its data, or the reason no data give the fit back.
#
# The data are those heckit() worked on, kept in its frame, that of the
# second step of a two-step fit or of the start of a fit by maximum
# likelihood, then those of the call, for a fit given `start`.
.selection_ame_rows <- function(fit) {
  trms <- lapply(c(selection = "selection", outcome = "outcome"), function(eq) {
    .selection_drop_offset(.selection_equation_terms(fit, eq))
  })
  two_step <- identical(fit$method, "2step")
  two <- if (two_step) fit else fit$twoStep
  own <- if (!is.null(two)) environment(two$lm$terms)
  # The frame that holds the rows of the fit: that of heckit(), or that of
  # the likelihood, which maxLik keeps, for a fit given `start` and for one
  # with a `subset`, which heckit() did not apply.
  held <- if (is.environment(own) && (two_step || is.null(fit$call$subset))) {
    own
  } else if (is.function(fit$objectiveFn)) {
    environment(fit$objectiveFn)
  }
  if (is.null(held)) {
    return("it does not keep its rows, and its data cannot be checked.")
  }
  sources <- list(
    function() get("data", envir = own, inherits = FALSE),
    function() eval(fit$call$data, environment(trms$selection))
  )
  why <- "its data are no longer found, and the rows it used cannot be read back."
  for (source in sources) {
    rows <- tryCatch(
      .selection_read_rows(fit, trms, source(), two$weights),
      error = function(e) NULL
    )
    if (is.null(rows)) {
      next
    }
    if (.selection_rows_are_own(rows, held)) {
      return(rows)
    }
    why <- "the data of the fit are no longer those it was fitted on."
  }
  why
}

# The terms of an equation without its offset(), which selection() leaves
# out of the fit (.selection_warn_offset()).
.selection_drop_offset <- function(trm) {
  if (is.null(attr(trm, "offset"))) {
    return(trm)
  }
  out <- stats::terms(stats::reformulate(
    c("1", attr(trm, "term.labels")),
    trm[[2L]],
    attr(trm, "intercept") == 1,
    environment(trm)
  ))
  # The bases of the fit, `poly(age, 2)`, stay with their variables.
  at <- match(as.list(attr(out, "variables")), as.list(attr(trm, "variables")))
  attr(out, "predvars") <- attr(trm, "predvars")[at]
  attr(out, "dataClasses") <- attr(trm, "dataClasses")[at[-1L] - 1L]
  out
}

# The `data` of the call as a data frame, the variables a formula reads
# outside them included (.ame_add_outside()), with the terms of the two
# equations. selection() looks for the variables in an environment in place
# of that of the formulas, in a list before it, and there alone without
# `data`: as many values as the selection response are a column.
.selection_call_data <- function(trms, data) {
  if (is.data.frame(data)) {
    data <- as.data.frame(data)
  } else {
    trms <- lapply(trms, function(trm) {
      if (is.environment(data)) {
        environment(trm) <- data
      } else if (is.list(data)) {
        environment(trm) <- list2env(data, parent = environment(trm))
      }
      trm
    })
    y <- eval(trms$selection[[2L]], environment(trms$selection))
    data <- data.frame(row.names = seq_along(y))
  }
  for (trm in trms) {
    data <- .ame_add_outside(
      data,
      env = environment(trm),
      vars = all.vars(trm)
    )
  }
  list(data = data, terms = trms)
}

# The rows of `data`, the argument of the call, as selection() reads them
# (sampleSelection 1.2.16): the terms are evaluated on all of them (`all`),
# then `subset` is applied, by maximum likelihood only. A row is dropped when
# its selection response, a selection regressor or its weight is missing, or,
# for a selected row, its outcome or an outcome regressor, an infinite one
# included. `data`, `frames`, `designs` (by equation), `selected`, `y`,
# `weights` and `used` (by equation) have the rows of the subset.
.selection_read_rows <- function(fit, trms, data, weights) {
  w <- weights %||% eval(fit$call$weights, environment(trms$selection))
  read <- .selection_call_data(trms, data)
  trms <- read$terms
  data <- read$data
  i <- seq_len(nrow(data))
  if (identical(fit$method, "ml") && !is.null(fit$call$subset)) {
    names(i) <- rownames(data)
    i <- unname(i[eval(
      fit$call$subset,
      data,
      environment(trms$selection)
    )])
  }
  frames <- lapply(trms, function(trm) {
    do.call(
      stats::model.frame,
      list(
        trm,
        data = data,
        subset = i,
        na.action = stats::na.pass,
        drop.unused.levels = TRUE
      )
    )
  })
  designs <- Map(stats::model.matrix, trms, frames)
  known <- lapply(designs, function(X) rowSums(!is.finite(X)) == 0)
  ys <- stats::model.response(frames$selection)
  ys <- ys == utils::tail(levels(as.factor(ys)), 1L)
  y <- .selection_number(stats::model.response(frames$outcome))
  w <- (w %||% rep(1, length(i)))[seq_along(i)]
  used <- !is.na(ys) &
    known$selection &
    (!ys | (known$outcome & is.finite(y))) &
    !is.na(w)
  list(
    all = data,
    data = data[i, , drop = FALSE],
    terms = trms,
    frames = frames,
    designs = designs,
    selected = ys,
    y = y,
    used = list(selection = used, outcome = used & known$outcome),
    weights = w
  )
}

# An outcome as numbers: heckit() takes those the labels of a factor hold.
.selection_number <- function(y) {
  suppressWarnings(as.numeric(if (is.factor(y)) as.character(y) else y))
}

# Whether the rows read are those of the fit, which the frame `held` keeps:
# the rows selected, the regressors of both equations, the outcome and the
# weights.
#
# The likelihood has no use for the outcome regressors of a row not selected,
# and its frame has NA in their place: for a fit given `start`, whose data
# are read again, they are taken as they are now. That of heckit() has them.
.selection_rows_are_own <- function(rows, held) {
  same <- function(a, b) {
    isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-8))
  }
  at <- rows$used$selection
  on <- rows$selected[at]
  if (!same(on, held$YS)) {
    return(FALSE)
  }
  X <- lapply(rows$designs, function(X) X[at, , drop = FALSE])
  known <- on | rowSums(!is.na(held$XO)) > 0
  same(X$selection, held$XS) &&
    same(X$outcome[known, ], held$XO[known, ]) &&
    same(rows$y[at][on], .selection_number(held$YO)[on]) &&
    same(rows$weights[at], held$weightsNoNA %||% held$w %||% rep(1, sum(at)))
}

# The coding of the factors of a fit, which keeps its designs and not their
# coding: `option`, the value of `options(contrasts = )` under which the data
# give these designs, the one in force or another since the fit, `factors`,
# the coding of each factor, and `levels`, its levels. NULL for a fit without
# a factor, and when no coding gives them.
.selection_contrasts <- function(fit) {
  classes <- lapply(c("selection", "outcome"), function(eq) {
    attr(.selection_equation_terms(fit, eq), "dataClasses")
  })
  if (
    !is.null(.selection_ame_refused(fit)) ||
      !any(c("factor", "ordered", "character", "logical") %in% unlist(classes))
  ) {
    return(NULL)
  }
  known <- c("contr.treatment", "contr.sum", "contr.helmert", "contr.SAS")
  codings <- c(
    list(getOption("contrasts")),
    lapply(known, c, "contr.poly"),
    lapply(known, rep, 2L)
  )
  for (k in seq_along(codings)) {
    old <- options(contrasts = codings[[k]])
    rows <- tryCatch(.selection_ame_rows(fit), finally = options(old))
    if (!is.character(rows)) {
      own <- do.call(c, lapply(unname(rows$designs), attr, "contrasts"))
      own <- own[!duplicated(names(own))]
      columns <- do.call(c, lapply(unname(rows$frames), as.list))
      return(list(
        option = codings[[k]],
        factors = own,
        levels = lapply(columns[names(own)], .spicy_cat_levels)
      ))
    }
  }
  NULL
}

# One equation of a selection fit as the generalized linear model of its
# AME: a probit for the selection and for a binary outcome, a linear model
# for a continuous one, with the coefficients of the equation. Its class
# gives it the covariance of the fit (vcov() below).
.selection_ame_view <- function(fit, eq, rows) {
  at <- fit$param$index[[c(selection = "betaS", outcome = "betaO")[[eq]]]]
  on <- rows$used[[eq]]
  X <- rows$designs[[eq]][on, , drop = FALSE]
  trm <- rows$terms[[eq]]
  mf <- rows$frames[[eq]][on, , drop = FALSE]
  attr(mf, "terms") <- trm
  b <- stats::setNames(unname(stats::coef(fit)[at]), colnames(X))
  V <- unname(stats::vcov(fit)[at, at, drop = FALSE])
  dimnames(V) <- list(names(b), names(b))
  family <- if (.selection_is_probit(fit, eq)) {
    stats::binomial("probit")
  } else {
    stats::gaussian()
  }
  eta <- drop(X %*% b)
  data <- rows$data[on, , drop = FALSE]
  view <- structure(
    list(
      coefficients = b,
      linear.predictors = eta,
      fitted.values = family$linkinv(eta),
      rank = length(b),
      qr = structure(list(pivot = seq_along(b)), class = "qr"),
      family = family,
      prior.weights = rows$weights[on],
      df.residual = .selection_df(fit),
      call = as.call(list(
        quote(stats::glm),
        formula = stats::formula(trm),
        data = fit$call$data
      )),
      formula = stats::formula(trm),
      terms = trm,
      model = mf,
      xlevels = stats::.getXlevels(trm, mf),
      contrasts = attr(rows$designs[[eq]], "contrasts"),
      vcov = V
    ),
    class = c("spicy_selection_equation", "glm", "lm")
  )
  # A term that reads the other rows (`x - mean(x)`) is held at what
  # selection() read on every row of the data, those it then left out or
  # dropped included.
  view <- .freeze_terms(view, rows$all)$fit
  if (utils::packageVersion("marginaleffects") >= "1.0.0") {
    view <- marginaleffects::set_modeldata(view, data)
  }
  view
}

#' @exportS3Method stats::vcov
#' @noRd
vcov.spicy_selection_equation <- function(object, ...) {
  object$vcov
}
