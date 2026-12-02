# Unit tests for utilities-scaling.R

# Test setup helpers -------------------------------------------------------

create_test_params <- function() {
  list(
    dtPrior = data.table::data.table(
      id = c("param1", "param2", "param3"),
      value = c(5, 50, 0.5),
      minValue = c(1, 10, 0.1),
      maxValue = c(10, 100, 1),
      scaling = c("linear", "linear", "log"),
      valueMode = c("hyperParameter", "global", "hyperParameter")
    ),
    dtStartValues = data.table::data.table(
      id = c("param4"),
      value = c(0.75),
      minValue = c(0.5),
      maxValue = c(1),
      scaling = c("linear")
    )
  )
}

# Tests for .getScaleFunction -----------------------------------------------

test_that(".getScaleFunction returns .scaleToLogSig for logsig method", {
  result <- .getScaleFunction(SCALINGMETHOD$logsig)
  expect_identical(result, .scaleToLogSig)
})

test_that(".getScaleFunction returns .scaleWithinBounds for hardBounds method", {
  result <- .getScaleFunction(SCALINGMETHOD$hardBounds)
  expect_identical(result, .scaleWithinBounds)
})

test_that(".getScaleFunction throws error for unknown method", {
  expect_error(
    .getScaleFunction("unknownMethod"),
    messages$errorUnknownScalingMethod()
  )
})

# Tests for .getUnscaleFunction -----------------------------------------------

test_that(".getUnscaleFunction returns .unscaleFromLogSig for logsig method", {
  result <- .getUnscaleFunction(SCALINGMETHOD$logsig)
  expect_identical(result, .unscaleFromLogSig)
})

test_that(".getUnscaleFunction returns .unscaleFromBounds for hardBounds method", {
  result <- .getUnscaleFunction(SCALINGMETHOD$hardBounds)
  expect_identical(result, .unscaleFromBounds)
})

test_that(".getUnscaleFunction throws error for unknown method", {
  expect_error(
    .getUnscaleFunction("unknownMethod"),
    messages$errorUnknownScalingMethod()
  )
})

# Tests for .getParams -----------------------------------------------

test_that(".getParams returns named numeric vector of scaled parameters", {
  params <- create_test_params()
  result <- .getParams(
    dtPrior = params$dtPrior,
    dtStartValues = data.table::data.table(),
    scalingMethod = SCALINGMETHOD$hardBounds,
    optimizationGroup = "both"
  )

  expect_true(is.numeric(result))
  expect_true(!is.null(names(result)))
  expect_equal(names(result), c("param1", "param2", "param3"))
  expect_equal(length(result), 3)
})

test_that(".getParams includes both prior and startValues when optimizationGroup is 'both'", {
  params <- create_test_params()
  result <- .getParams(
    dtPrior = params$dtPrior,
    dtStartValues = params$dtStartValues,
    scalingMethod = SCALINGMETHOD$hardBounds,
    optimizationGroup = "both"
  )

  expect_equal(length(result), 4)
  expect_true("param4" %in% names(result))
})

test_that(".getParams filters to external parameters only", {
  params <- create_test_params()
  result <- .getParams(
    dtPrior = params$dtPrior,
    dtStartValues = params$dtStartValues,
    scalingMethod = SCALINGMETHOD$hardBounds,
    optimizationGroup = "external"
  )

  # Only param2 and param4 (global or startValue)
  expect_equal(length(result), 2)
  expect_false("param1" %in% names(result))
  expect_false("param3" %in% names(result))
  expect_true("param2" %in% names(result))
})

test_that(".getParams throws error for missing values", {
  params <- create_test_params()
  params$dtPrior[1, value := NA]

  expect_error(
    .getParams(
      dtPrior = params$dtPrior,
      dtStartValues = data.table::data.table(),
      scalingMethod = SCALINGMETHOD$hardBounds,
      optimizationGroup = "both"
    ),
    "missing"
  )
})

test_that(".getParams throws error for out of bounds values", {
  params <- create_test_params()
  params$dtPrior[1, value := 15] # Out of bounds [1, 10]

  expect_error(
    .getParams(
      dtPrior = params$dtPrior,
      dtStartValues = data.table::data.table(),
      scalingMethod = SCALINGMETHOD$hardBounds,
      optimizationGroup = "both"
    )
  )
})

# Tests for .setParameterToTables -----------------------------------------------

test_that(".setParameterToTables updates parameter values in tables", {
  params <- create_test_params()
  params_scaled <- .getParams(
    dtPrior = params$dtPrior,
    dtStartValues = data.table::data.table(),
    scalingMethod = SCALINGMETHOD$hardBounds,
    optimizationGroup = "both"
  )

  dtList <- list(
    prior = data.table::copy(params$dtPrior),
    startValues = data.table::data.table()
  )

  result <- .setParameterToTables(
    dtList = dtList,
    params = params_scaled,
    scalingMethod = SCALINGMETHOD$hardBounds
  )

  expect_true("param" %in% names(result$prior))
  expect_true("value" %in% names(result$prior))
  expect_equal(nrow(result$prior), 3)
})

test_that(".setParameterToTables sets correct parameter and value", {
  params <- create_test_params()

  dtList <- list(
    prior = data.table::data.table(
      id = c("param1"),
      minValue = c(1),
      maxValue = c(10),
      scaling = c("linear")
    ),
    startValues = data.table::data.table()
  )

  scaled_params <- c(param1 = 0.5)

  result <- .setParameterToTables(
    dtList = dtList,
    params = scaled_params,
    scalingMethod = SCALINGMETHOD$hardBounds
  )

  expect_equal(result$prior[id == "param1", param], 0.5)
  # Value should be unscaled: 0.5 * (10 - 1) + 1 = 5.5
  expect_equal(result$prior[id == "param1", value], 5.5, tolerance = 1e-6)
})

# Tests for .scaleWithinBounds -----------------------------------------------

test_that(".scaleWithinBounds scales linear values to [0, 1]", {
  result <- .scaleWithinBounds(
    value = 5,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expected <- (5 - 1) / (10 - 1)
  expect_equal(result, expected)
})

test_that(".scaleWithinBounds scales log values correctly", {
  result <- .scaleWithinBounds(
    value = 10,
    minValue = 1,
    maxValue = 100,
    scaling = "log"
  )

  expected <- (log(10) - log(1)) / (log(100) - log(1))
  expect_equal(result, expected)
})

test_that(".scaleWithinBounds returns NA for value at min boundary", {
  result <- .scaleWithinBounds(
    value = 1,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.na(result))
})

test_that(".scaleWithinBounds returns NA for value at max boundary", {
  result <- .scaleWithinBounds(
    value = 10,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.na(result))
})

test_that(".scaleWithinBounds returns NA for value below min", {
  result <- .scaleWithinBounds(
    value = 0,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.na(result))
})

test_that(".scaleWithinBounds returns NA for value above max", {
  result <- .scaleWithinBounds(
    value = 11,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.na(result))
})

# Tests for .unscaleFromBounds -----------------------------------------------

test_that(".unscaleFromBounds inverts linear scaling", {
  scaled <- 0.5
  result <- .unscaleFromBounds(
    param = scaled,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expected <- scaled * (10 - 1) + 1
  expect_equal(result, expected)
})

test_that(".unscaleFromBounds inverts log scaling", {
  scaled <- 0.5
  result <- .unscaleFromBounds(
    param = scaled,
    minValue = 1,
    maxValue = 100,
    scaling = "log"
  )

  expected <- exp(scaled * (log(100) - log(1)) + log(1))
  expect_equal(result, expected)
})

test_that(".unscaleFromBounds returns NA for param at zero boundary", {
  result <- .unscaleFromBounds(
    param = 0,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.na(result))
})

test_that(".unscaleFromBounds returns NA for param at one boundary", {
  result <- .unscaleFromBounds(
    param = 1,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.na(result))
})

test_that(".unscaleFromBounds returns NA for param below zero", {
  result <- .unscaleFromBounds(
    param = -0.1,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.na(result))
})

test_that(".unscaleFromBounds returns NA for param above one", {
  result <- .unscaleFromBounds(
    param = 1.1,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.na(result))
})

# Tests for .scaleToLogSig -----------------------------------------------

test_that(".scaleToLogSig scales to unbounded range", {
  result <- .scaleToLogSig(
    value = 5,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.finite(result))
  expect_true(result >= -20 && result <= 20)
})

test_that(".scaleToLogSig clips extreme values", {
  result <- .scaleToLogSig(
    value = 1.0001,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(result >= -20)
  expect_true(result <= 20)
})

test_that(".scaleToLogSig returns NA for out of bounds value", {
  result <- .scaleToLogSig(
    value = 0,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.na(result) || !is.finite(result))
})

# Tests for .unscaleFromLogSig -----------------------------------------------

test_that(".unscaleFromLogSig inverts .scaleToLogSig", {
  original_value <- 5
  scaled <- .scaleToLogSig(
    value = original_value,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  unscaled <- .unscaleFromLogSig(
    param = scaled,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_equal(unscaled, original_value, tolerance = 1e-5)
})

test_that(".unscaleFromLogSig returns NA for param at boundary", {
  result <- .unscaleFromLogSig(
    param = -Inf,
    minValue = 1,
    maxValue = 10,
    scaling = "linear"
  )

  expect_true(is.na(result))
})

# Integration tests -----------------------------------------------

test_that("Round-trip scaling for linear method preserves value", {
  value <- 5
  min_val <- 1
  max_val <- 10

  scaled <- .scaleWithinBounds(
    value = value,
    minValue = min_val,
    maxValue = max_val,
    scaling = "linear"
  )

  unscaled <- .unscaleFromBounds(
    param = scaled,
    minValue = min_val,
    maxValue = max_val,
    scaling = "linear"
  )

  expect_equal(unscaled, value)
})

test_that("Round-trip scaling for log method preserves value", {
  value <- 50
  min_val <- 1
  max_val <- 100

  scaled <- .scaleWithinBounds(
    value = value,
    minValue = min_val,
    maxValue = max_val,
    scaling = "log"
  )

  unscaled <- .unscaleFromBounds(
    param = scaled,
    minValue = min_val,
    maxValue = max_val,
    scaling = "log"
  )

  expect_equal(unscaled, value, tolerance = 1e-6)
})

test_that("Round-trip scaling with logsig preserves value", {
  value <- 5
  min_val <- 1
  max_val <- 10

  scaled <- .scaleToLogSig(
    value = value,
    minValue = min_val,
    maxValue = max_val,
    scaling = "linear"
  )

  unscaled <- .unscaleFromLogSig(
    param = scaled,
    minValue = min_val,
    maxValue = max_val,
    scaling = "linear"
  )

  expect_equal(unscaled, value, tolerance = 1e-5)
})

test_that(".getParams and .setParameterToTables round-trip", {
  params <- create_test_params()

  # Get scaled params
  scaled_params <- .getParams(
    dtPrior = params$dtPrior,
    dtStartValues = data.table::data.table(),
    scalingMethod = SCALINGMETHOD$hardBounds,
    optimizationGroup = "both"
  )

  dtList <- list(
    prior = data.table::copy(params$dtPrior),
    startValues = data.table::data.table()
  )

  # Set them back
  result <- .setParameterToTables(
    dtList = dtList,
    params = scaled_params,
    scalingMethod = SCALINGMETHOD$hardBounds
  )

  # Values should match original
  for (i in 1:nrow(result$prior)) {
    expect_equal(
      result$prior[i, value],
      params$dtPrior[i, value],
      tolerance = 1e-6
    )
  }
})
