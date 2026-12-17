#' Fit-weighted composite across attribute combinations.
#'
#' Evaluates combinations of predictive attributes across relevance and
#' similarity thresholds, then forms a fit-weighted composite prediction for
#' circumstances `theta`. Combinations that fit this task more reliably pull
#' harder on the forecast. The result also includes variable-level Impact on
#' Fit and Impact on Prediction.
#'
#' Recommended default path for analysis.
#'
#' One set of circumstances gives one prediction. A matrix or data frame of
#' circumstances, one row per prediction, gives one prediction per row against
#' the same `y` and `X`, without a loop (see [BatchResults]).
#'
#' @param y Numeric outcomes, length N.
#' @param X Numeric matrix or data frame, N rows by K columns (R column-major
#'   is native).
#' @param theta Circumstances. A vector of length K gives one prediction, as
#'   does a single row or column. A matrix or data frame with K columns and Q
#'   rows gives Q predictions. When both `theta` and `X` have column names,
#'   `theta` columns are matched to `X` columns by name. `NA` marks a missing
#'   circumstance: [predict_grid()] predicts from the rest, while
#'   [predict_maxfit()] and [predict_psr()] need every value and refuse the
#'   call.
#' @param options Optional [PredictOptions], [MaxFitOptions], or [GridOptions].
#'   Every row of a batch uses the same options.
#' @param labels Optional names for the rows of `theta`, one per row. Defaults
#'   to the row names of `theta`.
#' @return For one set of circumstances, a nested list of class
#'   `PredictionResults` (same field layout as Python
#'   `rbp_engine.PredictionResults`). Access fields with `$`, e.g.
#'   `result$yhat`, `result$insights$relevance`. For a matrix of
#'   circumstances, a [BatchResults] with one entry per row.
#'
#' @examples
#' PredictOptions(threshold = 0.5)
#' if (engine_available()) {
#'   set.seed(1)
#'   N <- 40; K <- 3
#'   X <- matrix(rnorm(N * K), N, K)
#'   y <- rnorm(N)
#'   theta <- colMeans(X)
#'   out <- predict_grid(y, X, theta, GridOptions(k = 1L, max_iter = 50L))
#'   as.numeric(out$yhat[1])
#'   best <- predict_maxfit(y, X, theta)
#'   res <- predict_psr(y, X, theta, PredictOptions(threshold = 0.5))
#'   res$yhat
#'
#'   # One prediction per row of circumstances
#'   thetas <- X[1:5, ]
#'   batch <- predict_grid(y, X, thetas, GridOptions(k = 1L, max_iter = 50L))
#'   batch$yhat
#'   as.data.frame(batch)
#' }
#'
#' @export
predict_grid <- function(y, X, theta, options = NULL, labels = NULL) {
  if (is.null(options)) {
    options <- GridOptions()
  }
  run_predict("grid", y, X, theta, options, labels)
}

#' Strongest prediction on a fixed set of attributes.
#'
#' Searches candidate thresholds and returns the single winner on your
#' objective: fit, adjusted fit, or k-fit (the default).
#'
#' Useful when you want that maximum on one attribute set, without a full
#' combination grid. For primary analysis, prefer [predict_grid()], which
#' diversifies across attribute combinations and thresholds, then blends by fit.
#'
#' @inheritParams predict_grid
#' @return A nested list of class `PredictionResults`. `yhat`, `fit`, and
#'   `thresholds` have length 1 (the winner). For a matrix of circumstances, a
#'   [BatchResults] with one winner per row.
#'
#' @examples
#' if (engine_available()) {
#'   set.seed(1)
#'   N <- 40; K <- 3
#'   X <- matrix(rnorm(N * K), N, K)
#'   y <- rnorm(N)
#'   theta <- colMeans(X)
#'   best <- predict_maxfit(y, X, theta)
#'   best$yhat
#'   best <- predict_maxfit(y, X, theta, MaxFitOptions(objective = "fit"))
#' }
#'
#' @export
predict_maxfit <- function(y, X, theta, options = NULL, labels = NULL) {
  if (is.null(options)) {
    options <- MaxFitOptions()
  }
  run_predict("maxfit", y, X, theta, options, labels)
}

#' Partial-sample regression at thresholds you choose.
#'
#' Forms a relevance-weighted forecast at the censoring thresholds you choose.
#' The prediction uses the informative, relevant subset of the sample, rather
#' than treating every past observation equally.
#'
#' This is the evaluation inside each Grid cell and inside MaxFit. Use
#' `predict_psr()` when the attribute set and thresholds are already fixed.
#' For primary analysis, prefer [predict_grid()].
#'
#' Named `predict_psr` (not `predict`) so base R's [stats::predict] is not masked.
#'
#' @inheritParams predict_grid
#' @return A nested list of class `PredictionResults`. `yhat` has one prediction
#'   per threshold. For a matrix of circumstances, a [BatchResults] with one
#'   entry per row; with several thresholds, `yhat` is a Q by T matrix.
#'
#' @examples
#' if (engine_available()) {
#'   set.seed(1)
#'   N <- 40; K <- 3
#'   X <- matrix(rnorm(N * K), N, K)
#'   y <- rnorm(N)
#'   theta <- colMeans(X)
#'   res <- predict_psr(y, X, theta, PredictOptions(threshold = 0.5))
#'   res$yhat
#' }
#'
#' @export
predict_psr <- function(y, X, theta, options = NULL, labels = NULL) {
  run_predict("predict", y, X, theta, options, labels)
}

#' Print a compact summary of prediction results.
#'
#' @param x A `PredictionResults` object from [predict_grid], [predict_maxfit],
#'   or [predict_psr].
#' @param ... Unused.
#' @return `x`, invisibly.
#' @method print PredictionResults
#' @export
print.PredictionResults <- function(x, ...) {
  cat(
    "PredictionResults(n=", x$n_observations,
    ", k=", x$n_variables,
    ", T=", x$n_thresholds,
    ", yhat=", paste(sprintf("%.4g", x$yhat), collapse = ", "),
    sep = ""
  )
  if (!is.null(x$grid_insights)) {
    cat(", grid_insights")
  }
  if (!is.null(x$grid_cells)) {
    cat(", grid_cells")
  }
  cat(")\n")
  invisible(x)
}

# ---- internals ----

# One prediction, or one per row of theta when it has several.
run_predict <- function(kind, y, X, theta, options, labels) {
  call <- sys.call(-1L)
  ensure_engine()
  x_names <- colnames(X)
  X <- as_matrix_x(X)
  y <- as_numeric_vec(y, "y")
  if (length(y) != nrow(X)) {
    stop("y length (", length(y), ") must equal X rows (", nrow(X), ")", call. = FALSE)
  }
  theta <- align_theta(theta, x_names)
  options <- as_options_list(options)
  if (theta_is_batch(theta, ncol(X))) {
    return(run_batch(kind, y, X, theta, options, labels, x_names, call))
  }
  if (!is.null(labels) && length(labels) != 1L) {
    stop(
      "labels has ", length(labels), " entries but theta is one set of circumstances",
      call. = FALSE
    )
  }
  theta <- as.numeric(as_theta_matrix(theta))
  check_dims(y, X, theta)
  check_circumstances(kind, matrix(theta, nrow = 1L), NULL, single = TRUE)
  call_engine(kind, y, X, theta, options, call)
}

# One native prediction. Engine errors are reported against the caller's
# call (predict_grid(...), not run_predict(...)); in a batch they also name
# the row, except license errors, which no row causes.
call_engine <- function(kind, y, X, theta, options, call, row = NULL) {
  tryCatch(
    .Call(C_rbpengine_run, kind, y, X, theta, options),
    error = function(e) {
      if (!is.null(row) && !startsWith(conditionMessage(e), "RbpLicenseError")) {
        e$message <- paste0("theta row ", row, ": ", conditionMessage(e))
      }
      e$call <- call
      stop(e)
    }
  )
}

as_matrix_x <- function(X) {
  if (is.data.frame(X)) {
    X <- data.matrix(X)
  }
  if (!is.matrix(X)) {
    stop("X must be a numeric matrix (N x K)", call. = FALSE)
  }
  storage.mode(X) <- "double"
  X
}

as_numeric_vec <- function(x, name) {
  x <- as.numeric(x)
  if (anyNA(x)) {
    stop(name, " must be finite numeric (no NA)", call. = FALSE)
  }
  x
}

# Put a matrix or data frame of circumstances in X column order, by name.
# Anything without column names, or any theta when X has none, is read in X
# column order as it is.
align_theta <- function(theta, x_names) {
  theta_names <- if (length(dim(theta)) == 2L) colnames(theta) else NULL
  if (is.null(theta_names) || is.null(x_names) || identical(theta_names, x_names)) {
    return(theta)
  }
  if (length(theta_names) == length(x_names) && setequal(theta_names, x_names) &&
      !anyDuplicated(theta_names)) {
    return(theta[, x_names, drop = FALSE])
  }
  quoted <- function(v) {
    if (length(v)) paste0("'", v, "'", collapse = ", ") else "none"
  }
  stop(
    "theta columns do not match X columns. ",
    "In X but not theta: ", quoted(setdiff(x_names, theta_names)), ". ",
    "In theta but not X: ", quoted(setdiff(theta_names, x_names)), ".",
    call. = FALSE
  )
}

# TRUE when theta holds one set of circumstances per row, and not just one.
# One row, or one column, is a single set. Rows of K values are a batch: two
# or more give one prediction each, and none gives an empty batch.
theta_is_batch <- function(theta, k) {
  d <- dim(theta)
  if (length(d) != 2L) {
    return(FALSE)
  }
  rows <- d[[1L]]
  cols <- d[[2L]]
  if (cols == k && rows != 1L) {
    return(TRUE)
  }
  if (rows == 1L || cols == 1L) {
    return(FALSE)
  }
  hint <- if (rows == k) " If each column is one set of circumstances, pass t(theta)." else ""
  stop(
    "theta has ", cols, " columns but X has ", k, ". ",
    "Each row of theta is one set of circumstances, in X column order.", hint,
    call. = FALSE
  )
}

# Circumstances as a double matrix (or vector), NA allowed.
as_theta_matrix <- function(theta) {
  if (is.data.frame(theta)) {
    theta <- data.matrix(theta)
  } else if (is.list(theta)) {
    theta <- unlist(theta, use.names = FALSE)
  }
  if (!is.numeric(theta) && !is.logical(theta)) {
    stop("theta must be numeric", call. = FALSE)
  }
  storage.mode(theta) <- "double"
  theta
}

model_label <- function(kind) {
  switch(kind, grid = "Grid", maxfit = "MaxFit", predict = "PSR")
}

# Refuse circumstances the model cannot read, before anything runs. Grid
# predicts from a row with gaps, but needs one value. MaxFit and PSR need
# every value: given a gap, they return 0 rather than refusing it.
check_circumstances <- function(kind, thetas, labels, single = FALSE) {
  infinite <- which(rowSums(is.infinite(thetas)) > 0)
  if (length(infinite)) {
    stop("theta has an infinite value", where_rows(infinite, labels, single), ".", call. = FALSE)
  }
  if (identical(kind, "grid")) {
    empty <- which(rowSums(!is.na(thetas)) == 0)
    if (length(empty)) {
      stop(
        "Grid needs at least one circumstance, and every value of theta is missing",
        where_rows(empty, labels, single), ".",
        call. = FALSE
      )
    }
    return(invisible(NULL))
  }
  gaps <- which(rowSums(is.na(thetas)) > 0)
  if (length(gaps)) {
    stop(
      model_label(kind), " needs every circumstance, and theta has a missing value",
      where_rows(gaps, labels, single), ". ",
      "Grid (predict_grid) predicts from circumstances with gaps.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

task_name <- function(i, labels) {
  if (is.null(labels)) {
    return(as.character(i))
  }
  label <- labels[[i]]
  shown <- if (is.character(label)) paste0("'", label, "'") else format(label)
  paste0(i, " (", shown, ")")
}

where_rows <- function(rows, labels, single) {
  if (single) {
    return("")
  }
  shown <- vapply(utils::head(rows, 8L), task_name, character(1), labels = labels)
  more <- if (length(rows) > 8L) paste0(" and ", length(rows) - 8L, " more") else ""
  paste0(" in row", if (length(rows) > 1L) "s" else "", " ", paste(shown, collapse = ", "), more)
}

check_dims <- function(y, X, theta) {
  if (length(y) != nrow(X)) {
    stop("y length (", length(y), ") must equal X rows (", nrow(X), ")", call. = FALSE)
  }
  if (length(theta) != ncol(X)) {
    stop(
      "theta (circumstances) length (", length(theta),
      ") must equal X cols (", ncol(X), ")",
      call. = FALSE
    )
  }
}
