# ---------------------------------------------------------------------------
# The AME of a model whose data hold a matrix: `d$M <- cbind(a, b)`, then
# `y ~ M + g`, of coefficients `Ma` and `Mb`.
#
# marginaleffects moves one vector at a time and stacks the data it moves: a
# matrix among them left every predictor without an AME. The data it is given
# hold the columns of the matrix as variables, named as their coefficients,
# and the prediction binds them again: in a method of get_predict(), or in the
# terms of an S4 fit, whose class is its own. Each column then has the AME of
# a variable. The columns of a matrix that a call reads (`log(M)`, `s(M)`) are
# those of no coefficient: .ame_refuse_matrices() says so, and the other
# predictors have their AME.
# ---------------------------------------------------------------------------

# The matrices of `data` that the formulas of `fit` read, NULL without any:
#   * `columns`: the columns of each, as the coefficients name them, without
#     the backticks of a name that is not syntactic. `M` gives
#     c(a = "Ma", b = "Mb"), or c("M1", "M2") without column names;
#   * `alone`: those that are a term by themselves, whose columns have an AME;
#   * `called`: the first call that reads each of them, c(M = "log(M)"), for
#     those that a call reads;
#   * `plain`: the columns of those that no call reads, nor the `offset`
#     argument of the fit;
#   * `read`: every variable of the formulas.
# A matrix of one column is a vector (.columns_as_vectors()).
.ame_matrices <- function(fit, data) {
  held <- names(Filter(
    function(x) is.matrix(x) && ncol(x) > 1L,
    as.list(data)
  ))
  # set_modeldata() came with marginaleffects 1.0.0.
  if (
    length(held) == 0L || utils::packageVersion("marginaleffects") < "1.0.0"
  ) {
    return(NULL)
  }
  # What the terms read, part by part of the model, without the response.
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  read <- lapply(.ame_formulas(fit), function(f) {
    # `data` for the `.` that some fits keep in their formula.
    tt <- tryCatch(
      stats::terms(f, data = if (is.data.frame(mf)) mf),
      error = function(e) NULL
    )
    v <- if (is.null(tt) && inherits(f, "formula")) {
      # `a * x^b` of an nls() has no terms: its formula is one call.
      list(f[[length(f)]])
    } else {
      as.list(attr(tt, "variables"))[-c(1L, 1L + attr(tt, "response"))]
    }
    # rms reads the matrix `M` as `M` or as `matrx(M)`.
    lapply(v, function(e) if (.call_is(e, "matrx")) e[[2L]] else e)
  })
  taken <- unique(unlist(lapply(unlist(read), all.vars)))
  in_offset <- unlist(lapply(.ame_call_offset(fit), all.vars))
  held <- intersect(held, c(taken, in_offset))
  if (length(held) == 0L) {
    return(NULL)
  }
  columns <- list()
  for (m in held) {
    columns[[m]] <- stats::setNames(
      paste0(m, .spicy_column_suffixes(data[[m]])),
      colnames(data[[m]])
    )
  }
  # The groups of a random effect are none of its predictors.
  read <- unlist(read[!startsWith(names(read), "random")])
  calls <- Filter(is.call, read)
  called <- unlist(lapply(stats::setNames(nm = held), function(m) {
    of <- Filter(function(e) m %in% all.vars(e), calls)
    if (length(of) > 0L) deparse1(of[[1L]])
  }))
  alone <- intersect(held, vapply(Filter(is.name, read), as.character, ""))
  list(
    columns = columns,
    alone = alone,
    called = called,
    plain = unlist(columns[setdiff(alone, c(names(called), in_offset))]),
    read = taken
  )
}

# The columns of the matrices `fit` reads, by matrix (.ame_matrices()).
.matrix_columns <- function(fit) {
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  .ame_matrices(
    fit,
    if (is.data.frame(mf)) mf else .ame_model_data(fit)
  )$columns
}

# `data` with the columns of its matrices as variables, and the reverse.
.split_matrices <- function(data, columns) {
  for (m in names(columns)) {
    x <- data[[m]]
    data[[m]] <- NULL
    data[columns[[m]]] <- .matrix_vectors(x)
  }
  data
}

# The columns of the matrix `x`, a list of vectors, and the call that binds
# those of the data named `columns` into it again.
.matrix_vectors <- function(x) {
  x <- unclass(x)
  lapply(seq_len(ncol(x)), function(j) unname(x[, j]))
}

.bound_columns <- function(columns) {
  as.call(c(quote(cbind), lapply(columns, as.name), deparse.level = 0))
}

.bind_matrices <- function(data, columns) {
  for (m in names(columns)) {
    x <- do.call(cbind, unname(as.list(data)[columns[[m]]]))
    colnames(x) <- names(columns[[m]])
    data[[m]] <- x
  }
  data
}

# .ame_matrices() with the `model` and the `data` marginaleffects is given,
# NULL for a model that reads no matrix. `fit`: the fit itself, when `model`
# is its envelope.
.ame_on_columns <- function(model, data, fit = model) {
  held <- .ame_matrices(fit, data)
  if (is.null(held)) {
    return(NULL)
  }
  if (isS4(model)) {
    bound <- lapply(held$columns, .bound_columns)
    model <- .map_terms(model, function(tt) {
      for (a in grep("^predvars", names(attributes(tt)), value = TRUE)) {
        attr(tt, a) <- do.call(substitute, list(attr(tt, a), bound))
      }
      tt
    })
  } else {
    attr(model, "spicy_columns") <- held$columns
    class(model) <- c("spicy_matrix_columns", class(model))
  }
  held$data <- .split_matrices(as.data.frame(data), held$columns)
  held$model <- marginaleffects::set_modeldata(model, held$data)
  held
}

# The type the call was given goes by the first class of the model: the
# method of the fit takes its own.
#' @exportS3Method marginaleffects::get_predict
#' @noRd
get_predict.spicy_matrix_columns <- function(model, newdata, type, ...) {
  nd <- .bind_matrices(as.data.frame(newdata), attr(model, "spicy_columns"))
  class(model) <- setdiff(class(model), "spicy_matrix_columns")
  marginaleffects::get_predict(model, newdata = nd, ...)
}

# The predictions of `fit` on `data`, a row per row of `data` and category.
.ame_predictions <- function(fit, data) {
  on <- .ame_on_columns(fit, data)
  marginaleffects::predictions(
    on$model %||% fit,
    newdata = on$data %||% data,
    vcov = FALSE
  )
}

# The predictors `vars` with the columns of the matrices of `held`
# (.ame_matrices()) in place of the matrices.
.ame_matrix_vars <- function(vars, held) {
  by_column <- c(
    held$columns[held$alone],
    stats::setNames(nm = setdiff(vars, names(held$columns)))
  )
  unlist(by_column[intersect(vars, names(by_column))], use.names = FALSE)
}

# The variables each coefficient reads, `dep`, with the columns of the
# matrices of `fit`: `Ma:gb` reads `Ma`, and `I(M^2)a` any of them.
.ame_read_columns <- function(dep, fit) {
  columns <- .matrix_columns(fit)
  for (m in names(columns)) {
    for (b in names(Filter(function(v) m %in% v, dep))) {
      read <- strsplit(gsub("`", "", b), ":", fixed = TRUE)[[1L]]
      own <- intersect(read, columns[[m]])
      dep[[b]] <- c(dep[[b]], if (length(own) > 0L) own else columns[[m]])
    }
  }
  dep
}

# Why no AME is taken when the column `a` of a matrix `M` has the name of a
# variable `Ma` of the model: a row `Ma` would be that of either.
.ame_matrix_homonym <- function(fit, data) {
  held <- .ame_matrices(fit, data)
  own <- unlist(held$columns)
  twice <- own[own %in% held$read | duplicated(own)]
  if (length(twice) > 0L) {
    structure(
      sprintf(
        "two of its predictors are named `%s`, one of them a matrix column.",
        twice[1L]
      ),
      hint = "Rename one of them and refit."
    )
  }
}

# The warning and the note of the matrices that calls alone read.
.ame_refuse_matrices <- function(fit, data) {
  held <- .ame_matrices(fit, data)
  called <- held$called
  for (m in setdiff(names(called), c(held$alone, .offset_only_vars(fit)))) {
    # `s(M)` of mgcv is one smooth for all the columns of `M`: as variables,
    # they would make another model.
    smooth <- inherits(fit, "gam") &&
      .call_name(str2lang(called[[m]])) %in% c("s", "te", "ti", "t2")
    spicy_warn(
      c(
        sprintf(
          paste0(
            "No AME for `%s`%s: `%s` is a matrix, and the AME moves one ",
            "variable at a time."
          ),
          called[[m]],
          .ame_where(),
          m
        ),
        "i" = if (!smooth) {
          paste0(
            "Put its columns in the data as variables, name them in the ",
            "formula and refit."
          )
        },
        "i" = "The AME cells are left empty."
      ),
      class = "spicy_undefined_stat",
      spicy_key = paste("ame_matrix", m, .ame_where())
    )
    if (!is.null(.ame_state$undefined)) {
      .ame_state$undefined <- union(.ame_state$undefined, "matrix")
    }
  }
}
