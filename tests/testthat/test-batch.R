batch_data <- function(n = 60L, k = 3L, seed = 7L) {
  set.seed(seed)
  X <- matrix(rnorm(n * k), n, k, dimnames = list(NULL, letters[seq_len(k)]))
  y <- as.numeric(X %*% seq_len(k) + rnorm(n))
  list(X = X, y = y)
}

grid_opts <- function() GridOptions(k = 1L, max_iter = 20L, seed = 3L)

test_that("each row of a batch matches the same prediction made on its own", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data()
  thetas <- d$X[1:4, ]
  cases <- list(
    list(f = predict_grid, opts = grid_opts()),
    list(f = predict_maxfit, opts = MaxFitOptions()),
    list(f = predict_psr, opts = PredictOptions(threshold = 0.5))
  )
  for (case in cases) {
    batch <- case$f(d$y, d$X, thetas, case$opts)
    expect_s3_class(batch, "BatchResults")
    expect_length(batch$results, 4L)
    for (i in 1:4) {
      one <- case$f(d$y, d$X, thetas[i, ], case$opts)
      expect_identical(batch$results[[i]]$yhat, one$yhat)
      expect_identical(batch$results[[i]]$fit, one$fit)
      expect_identical(batch$yhat[[i]], one$yhat[[1]])
    }
  }
})

test_that("one set of circumstances gives one PredictionResults in every shape", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data()
  theta <- colMeans(d$X)
  opts <- PredictOptions(threshold = 0.5)
  want <- predict_psr(d$y, d$X, theta, opts)$yhat
  shapes <- list(
    vector = unname(theta),
    named_vector = theta,
    row = matrix(theta, nrow = 1L),
    column = matrix(theta, ncol = 1L),
    list = as.list(unname(theta)),
    data_frame_row = as.data.frame(as.list(theta))
  )
  for (shape in names(shapes)) {
    res <- predict_psr(d$y, d$X, shapes[[shape]], opts)
    expect_s3_class(res, "PredictionResults")
    expect_identical(res$yhat, want, label = shape)
  }
  expect_s3_class(predict_psr(d$y, d$X, theta, opts, labels = "only"), "PredictionResults")
  expect_error(
    predict_psr(d$y, d$X, theta, opts, labels = c("a", "b")),
    "labels has 2 entries but theta is one set of circumstances"
  )
})

test_that("Grid batch stacks fields and impacts by row and variable", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data()
  thetas <- d$X[c(2, 5, 9), ]
  rownames(thetas) <- c("p", "q", "r")
  batch <- predict_grid(d$y, d$X, thetas, grid_opts())
  expect_equal(batch$model, "grid")
  expect_equal(batch$labels, c("p", "q", "r"))
  expect_equal(batch$variables, c("a", "b", "c"))
  expect_equal(dim(batch$thetas), c(3L, 3L))
  expect_equal(names(batch$yhat), c("p", "q", "r"))
  for (field in c("yhat", "fit", "adjusted_fit", "agreement", "asymmetry", "k_fit",
                  "outlier_influence")) {
    expect_length(batch[[field]], 3L)
  }
  expect_equal(dim(batch$impact_on_fit), c(3L, 3L))
  expect_equal(dimnames(batch$impact_on_fit), list(c("p", "q", "r"), c("a", "b", "c")))
  expect_identical(
    unname(batch$impact_on_fit["q", ]),
    as.numeric(batch$results[[2]]$grid_insights$impact_on_fit)
  )

  df <- as.data.frame(batch)
  expect_equal(nrow(df), 3L)
  expect_equal(df$task, c("p", "q", "r"))
  expect_true(all(c("impact_on_fit[a]", "impact_on_prediction[c]") %in% names(df)))
  expect_false("threshold" %in% names(df))
})

test_that("PSR with several thresholds gives a column per threshold", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data()
  batch <- predict_psr(d$y, d$X, d$X[1:3, ], PredictOptions(threshold = c(0, 0.5)))
  expect_equal(dim(batch$yhat), c(3L, 2L))
  df <- as.data.frame(batch)
  expect_true(all(c("yhat[0]", "yhat[0.5]", "fit[0.5]") %in% names(df)))
  expect_identical(df[["yhat[0.5]"]], unname(batch$yhat[, 2]))
  expect_null(batch$impact_on_fit)
})

test_that("MaxFit batch reports each row's winning threshold", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data()
  batch <- predict_maxfit(d$y, d$X, d$X[1:3, ])
  expect_equal(batch$model, "maxfit")
  df <- as.data.frame(batch)
  expect_identical(df$threshold, unname(batch$thresholds))
  expect_identical(batch$thresholds[[2]], batch$results[[2]]$thresholds[[1]])
})

test_that("one attribute: a column of rows is a batch, a single value is not", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data(k = 1L)
  opts <- PredictOptions(threshold = 0)
  batch <- predict_psr(d$y, d$X, matrix(c(-1, 0, 1), ncol = 1L), opts)
  expect_s3_class(batch, "BatchResults")
  expect_length(batch$yhat, 3L)
  expect_s3_class(predict_psr(d$y, d$X, 0.5, opts), "PredictionResults")
})

test_that("no rows gives an empty batch", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data()
  batch <- predict_grid(d$y, d$X, d$X[0, , drop = FALSE], grid_opts())
  expect_s3_class(batch, "BatchResults")
  expect_length(batch$results, 0L)
  expect_length(batch$yhat, 0L)
  expect_equal(nrow(as.data.frame(batch)), 0L)
  expect_output(print(batch), "tasks=0")
})

test_that("circumstances in columns point at t(theta)", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data()
  expect_error(
    predict_grid(d$y, d$X, unname(t(d$X[1:4, ])), grid_opts()),
    "theta has 4 columns but X has 3.*pass t\\(theta\\)"
  )
  expect_error(
    predict_grid(d$y, d$X, matrix(0, 2L, 5L), grid_opts()),
    "theta has 5 columns but X has 3\\. Each row of theta is one set of circumstances, in X column order\\.$"
  )
})

test_that("circumstances the model cannot read are refused before anything runs", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data()
  thetas <- d$X[1:4, ]
  rownames(thetas) <- c("a", "b", "c", "d")
  gappy <- thetas
  gappy["b", "a"] <- NA
  gappy["d", "c"] <- NaN

  expect_error(
    predict_psr(d$y, d$X, gappy, PredictOptions(threshold = 0.5)),
    "PSR needs every circumstance, and theta has a missing value in rows 2 ('b'), 4 ('d'). Grid (predict_grid) predicts from circumstances with gaps.",
    fixed = TRUE
  )
  expect_error(
    predict_maxfit(d$y, d$X, gappy[2, ]),
    "MaxFit needs every circumstance, and theta has a missing value. Grid",
    fixed = TRUE
  )

  grid <- predict_grid(d$y, d$X, gappy, grid_opts())
  expect_true(all(is.finite(grid$yhat)))
  expect_true(is.finite(predict_grid(d$y, d$X, gappy[2, ], grid_opts())$yhat[[1]]))

  empty <- thetas
  empty["c", ] <- NA
  expect_error(
    predict_grid(d$y, d$X, empty, grid_opts()),
    "Grid needs at least one circumstance, and every value of theta is missing in row 3 ('c').",
    fixed = TRUE
  )
  expect_error(
    predict_grid(d$y, d$X, c(NA, NA, NA), grid_opts()),
    "every value of theta is missing.",
    fixed = TRUE
  )

  infinite <- thetas
  infinite["a", "b"] <- Inf
  expect_error(
    predict_grid(d$y, d$X, infinite, grid_opts()),
    "theta has an infinite value in row 1 ('a').",
    fixed = TRUE
  )
  expect_error(
    predict_psr(d$y, d$X, c(0, -Inf, 0)),
    "theta has an infinite value.",
    fixed = TRUE
  )
})

test_that("an engine error names the row it came from", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data()
  bad <- GridOptions(k = 1L, max_iter = 0L)
  err <- tryCatch(
    predict_grid(d$y, d$X, d$X[1:3, ], bad, labels = c("x", "y", "z")),
    error = identity
  )
  expect_match(conditionMessage(err), "^theta row 1 \\('x'\\): RbpError \\(3\\): max_iter")
  expect_identical(err$call[[1]], as.name("predict_grid"))

  single <- tryCatch(predict_grid(d$y, d$X, d$X[1, ], bad), error = identity)
  expect_match(conditionMessage(single), "^RbpError \\(3\\): max_iter")
  expect_identical(single$call[[1]], as.name("predict_grid"))
})

test_that("labels come from labels = or row names, and print as a table", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data(n = 80L)
  thetas <- d$X[1:20, ]
  batch <- predict_psr(d$y, d$X, thetas, PredictOptions(threshold = 0.5),
                       labels = sprintf("t%02d", 1:20))
  expect_equal(batch$labels, sprintf("t%02d", 1:20))
  out <- capture.output(print(batch))
  expect_match(out[[1]], '^BatchResults\\(model="psr", tasks=20, n=80, k=3, yhat=\\[')
  expect_match(out[[2]], "task\\s+yhat\\s+fit\\s+adjusted_fit")
  expect_true(any(grepl("^  \\.\\.\\. 10 more$", out)))
  expect_true(any(startsWith(out, "  t20")))
  expect_length(out, 13L)

  expect_error(
    predict_psr(d$y, d$X, thetas, PredictOptions(threshold = 0.5), labels = c("a", "b")),
    "labels has 2 entries but theta has 20 rows"
  )
  unlabelled <- predict_psr(d$y, d$X, unname(thetas), PredictOptions(threshold = 0.5))
  expect_null(unlabelled$labels)
  expect_false("task" %in% names(as.data.frame(unlabelled)))
})

test_that("data frame circumstances are matched to X columns by name", {
  skip_if_not(engine_available(), "native engine runtime not available")
  d <- batch_data()
  xdf <- as.data.frame(d$X)
  thetas <- xdf[c(3, 1, 7), c("c", "a", "b")]
  rownames(thetas) <- c("r3", "r1", "r7")
  opts <- PredictOptions(threshold = 0.5)

  batch <- predict_psr(d$y, xdf, thetas, opts)
  expect_equal(batch$labels, c("r3", "r1", "r7"))
  expect_equal(colnames(batch$thetas), c("a", "b", "c"))
  expect_identical(batch$results[[2]]$yhat, predict_psr(d$y, d$X, d$X[1, ], opts)$yhat)

  auto <- predict_psr(d$y, xdf, xdf[c(2, 1, 3), c("b", "c", "a")], opts)
  expect_equal(auto$labels, c("2", "1", "3"))
  expect_identical(auto$results[[2]]$yhat, predict_psr(d$y, d$X, d$X[1, ], opts)$yhat)

  one <- predict_psr(d$y, xdf, xdf[4, c("c", "b", "a")], opts)
  expect_s3_class(one, "PredictionResults")
  expect_identical(one$yhat, predict_psr(d$y, d$X, d$X[4, ], opts)$yhat)

  wrong <- xdf[1:2, ]
  names(wrong) <- c("a", "b", "z")
  expect_error(
    predict_psr(d$y, xdf, wrong, opts),
    "theta columns do not match X columns. In X but not theta: 'c'. In theta but not X: 'z'.",
    fixed = TRUE
  )
})
