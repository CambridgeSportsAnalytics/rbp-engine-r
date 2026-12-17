#' Predictions for several sets of circumstances.
#'
#' [predict_grid()], [predict_maxfit()], and [predict_psr()] return a
#' `BatchResults` when `theta` is a matrix or data frame with several rows:
#' one prediction per row, against the same `y` and `X`. Each row is predicted
#' exactly as the function predicts it on its own, one after another. A
#' `theta` with no rows gives an empty `BatchResults`.
#'
#' A `BatchResults` is a list with these fields:
#'
#' * `model`: `"grid"`, `"maxfit"`, or `"psr"`.
#' * `labels`: one label per row (from `labels =` or the row names of
#'   `theta`), or `NULL`.
#' * `variables`: column names of `X`, else of `theta`, or `NULL`.
#' * `thetas`: the circumstances, Q rows by K columns, in `X` column order.
#' * `results`: a list of Q `PredictionResults`; `batch$results[[i]]` is row
#'   `i` in full.
#' * `thresholds`, `yhat`, `fit`, `adjusted_fit`, `agreement`, `asymmetry`,
#'   `k_fit`, `outlier_influence`: one value per row, or a Q by T matrix when
#'   each row has T thresholds ([predict_psr()] with several thresholds).
#'   Named by the row labels when there are any.
#' * `sigma`: spread of the solo predictions per row, when the model reports
#'   it (`NA` for rows that do not), else `NULL`.
#' * `impact_on_fit`, `impact_on_prediction`: Grid only, Q rows by K columns.
#'
#' `as.data.frame()` gives one row per prediction, with the same column names
#' as Python `BatchResults.to_frame()`: `task` (when labelled), the fields
#' above, `threshold` (MaxFit), `sigma` (when reported), then for Grid
#' `impact_on_fit[<variable>]` and `impact_on_prediction[<variable>]`. With
#' several PSR thresholds each field has a column per threshold, e.g.
#' `yhat[0.5]`. Variables without names are called `x1`, `x2`, ...
#'
#' @param x A `BatchResults`.
#' @param row.names,optional Unused; present for the `as.data.frame()` generic.
#' @param ... Unused.
#' @return `as.data.frame()`: a data frame with one row per prediction.
#'   `print()`: `x`, invisibly.
#'
#' @examples
#' if (engine_available()) {
#'   set.seed(1)
#'   N <- 60; K <- 3
#'   X <- matrix(rnorm(N * K), N, K, dimnames = list(NULL, c("a", "b", "c")))
#'   y <- rnorm(N)
#'   thetas <- X[1:4, ]
#'   batch <- predict_grid(y, X, thetas, GridOptions(k = 1L, max_iter = 50L),
#'                         labels = c("w", "x", "y", "z"))
#'   batch
#'   batch$yhat[["x"]]
#'   batch$results[[2]]$fit
#'   as.data.frame(batch)
#' }
#'
#' @name BatchResults
NULL

#' @rdname BatchResults
#' @method print BatchResults
#' @export
print.BatchResults <- function(x, ...) {
  q <- length(x$results)
  n <- if (q) x$results[[1L]]$n_observations else 0L
  cat(
    "BatchResults(model=\"", x$model, "\", tasks=", q,
    ", n=", n, ", k=", ncol(x$thetas),
    ", yhat=", preview_values(x$yhat), ")\n",
    sep = ""
  )
  if (!q) {
    return(invisible(x))
  }
  columns <- batch_columns(x)
  task <- if (is.null(columns$task)) as.character(seq_len(q)) else as.character(columns$task)
  columns <- columns[grepl("^(yhat|fit|adjusted_fit|threshold|sigma)(\\[|$)", names(columns))]
  rows <- if (q > 12L) c(1:5, NA, (q - 4L):q) else seq_len(q)
  width <- max(4L, nchar(task))
  widths <- pmax(14L, nchar(names(columns)) + 2L)
  cat("  ", formatC("task", width = -width),
      paste(sprintf("%*s", widths, names(columns)), collapse = ""), "\n", sep = "")
  for (i in rows) {
    if (is.na(i)) {
      cat("  ... ", q - 10L, " more\n", sep = "")
      next
    }
    cells <- mapply(function(v, w) sprintf("%*.6g", w, v[[i]]), columns, widths)
    cat("  ", formatC(task[[i]], width = -width), paste(cells, collapse = ""), "\n", sep = "")
  }
  invisible(x)
}

#' @rdname BatchResults
#' @method as.data.frame BatchResults
#' @export
as.data.frame.BatchResults <- function(x, row.names = NULL, optional = FALSE, ...) {
  list2DF(batch_columns(x), nrow = length(x$results))
}

# ---- internals ----

batch_fields <- c(
  "yhat", "fit", "adjusted_fit", "agreement", "asymmetry", "k_fit", "outlier_influence"
)

# Predict every row of thetas (already in X column order), one after another.
run_batch <- function(kind, y, X, thetas, options, labels, x_names, call) {
  theta_names <- colnames(thetas)
  labels <- task_labels(labels, thetas)
  thetas <- as_theta_matrix(thetas)
  dimnames(thetas) <- NULL
  check_circumstances(kind, thetas, labels)
  q <- nrow(thetas)
  results <- vector("list", q)
  for (i in seq_len(q)) {
    results[[i]] <- call_engine(
      kind, y, X, thetas[i, ], options, call,
      row = task_name(i, labels)
    )
  }
  variables <- if (!is.null(x_names)) x_names else theta_names
  batch_results(kind, results, thetas, labels, variables)
}

task_labels <- function(labels, thetas) {
  q <- nrow(thetas)
  if (is.null(labels)) {
    return(rownames(thetas))
  }
  if (is.factor(labels)) {
    labels <- as.character(labels)
  }
  if (length(labels) != q) {
    stop("labels has ", length(labels), " entries but theta has ", q, " rows", call. = FALSE)
  }
  labels
}

# Stack per-row results into a BatchResults.
batch_results <- function(kind, results, thetas, labels, variables) {
  row_names <- if (is.null(labels)) NULL else as.character(labels)
  field <- function(name) stack_rows(lapply(results, `[[`, name), row_names)
  if (!is.null(row_names) || !is.null(variables)) {
    dimnames(thetas) <- list(row_names, variables)
  }

  sigma <- NULL
  sigmas <- lapply(results, function(r) r$solo_distribution$statistics$sigma)
  if (any(!vapply(sigmas, is.null, logical(1)))) {
    t <- results[[1L]]$n_thresholds
    sigma <- stack_rows(
      lapply(sigmas, function(s) if (is.null(s)) rep(NA_real_, t) else s),
      row_names
    )
  }

  impact <- function(name) {
    m <- do.call(rbind, lapply(results, function(r) as.numeric(r$grid_insights[[name]])))
    dimnames(m) <- list(row_names, variables)
    m
  }
  has_impacts <- length(results) &&
    all(vapply(results, function(r) !is.null(r$grid_insights), logical(1)))

  out <- list(
    model = switch(kind, predict = "psr", kind),
    labels = labels,
    variables = variables,
    thetas = thetas,
    results = results,
    thresholds = field("thresholds"),
    yhat = field("yhat"),
    fit = field("fit"),
    adjusted_fit = field("adjusted_fit"),
    agreement = field("agreement"),
    asymmetry = field("asymmetry"),
    k_fit = field("k_fit"),
    outlier_influence = field("outlier_influence"),
    sigma = sigma,
    impact_on_fit = if (has_impacts) impact("impact_on_fit") else NULL,
    impact_on_prediction = if (has_impacts) impact("impact_on_prediction") else NULL
  )
  structure(out, class = "BatchResults")
}

# Per-row values of length T: a vector when T is 1, else a Q by T matrix.
stack_rows <- function(rows, row_names) {
  if (!length(rows)) {
    return(numeric(0))
  }
  if (all(lengths(rows) == 1L)) {
    values <- as.numeric(unlist(rows, use.names = FALSE))
    names(values) <- row_names
    return(values)
  }
  m <- do.call(rbind, lapply(rows, as.numeric))
  rownames(m) <- row_names
  m
}

# One column per field, one entry per row, named as in Python to_dict().
batch_columns <- function(x) {
  out <- list()
  if (!is.null(x$labels)) {
    out$task <- unname(x$labels)
  }
  levels <- if (is.matrix(x$yhat) && nrow(x$yhat)) x$thresholds[1L, ] else NULL
  for (name in batch_fields) {
    out <- put_column(out, name, x[[name]], levels)
  }
  if (identical(x$model, "maxfit")) {
    out$threshold <- unname(x$thresholds)
  }
  if (!is.null(x$sigma)) {
    out <- put_column(out, "sigma", x$sigma, levels)
  }
  variables <- x$variables
  if (is.null(variables)) {
    variables <- paste0("x", seq_len(ncol(x$thetas)))
  }
  for (group in c("impact_on_fit", "impact_on_prediction")) {
    m <- x[[group]]
    if (!is.null(m)) {
      for (j in seq_along(variables)) {
        out[[sprintf("%s[%s]", group, variables[[j]])]] <- unname(m[, j])
      }
    }
  }
  out
}

put_column <- function(out, name, values, levels) {
  if (!is.matrix(values) || is.null(levels)) {
    out[[name]] <- unname(values)
    return(out)
  }
  for (j in seq_along(levels)) {
    out[[sprintf("%s[%g]", name, levels[[j]])]] <- unname(values[, j])
  }
  out
}

preview_values <- function(v) {
  if (is.matrix(v)) {
    return(sprintf("<%d x %d>", nrow(v), ncol(v)))
  }
  shown <- sprintf("%.4g", v)
  if (length(shown) > 6L) {
    shown <- c(utils::head(shown, 3L), "...", utils::tail(shown, 3L))
  }
  paste0("[", paste(shown, collapse = ", "), "]")
}
