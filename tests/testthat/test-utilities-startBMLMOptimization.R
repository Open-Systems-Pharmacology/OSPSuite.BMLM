# Unit tests for simple utility functions in utilities-startBMLMOptimization.R

# Test .initializeOptimEnv ----
test_that(".initializeOptimEnv creates environment with default values", {
  dtList <- list(
    prior = data.table(),
    startValues = data.table(),
    scalingMethod = SCALINGMETHOD$hardBounds
  )

  optimEnv <- .initializeOptimEnv(dtList)

  expect_type(optimEnv, "environment")
  expect_equal(optimEnv$iteration, 0)
  expect_equal(optimEnv$bestValue, Inf)
  expect_equal(optimEnv$failValue, Inf)
  expect_equal(optimEnv$NAcounter, 0)
  expect_equal(optimEnv$outsideRangeCounter, 0)
  expect_equal(length(optimEnv$dtResList), 0)
  expect_equal(optimEnv$scalingMethod, SCALINGMETHOD$hardBounds)
})

test_that(".initializeOptimEnv respects custom parameters", {
  dtList <- list(
    prior = data.table(),
    startValues = data.table(),
    scalingMethod = SCALINGMETHOD$hardBounds
  )

  optimEnv <- .initializeOptimEnv(
    dtList,
    failValue = 100,
    bestValue = 50,
    naCounter = 5,
    outsideRangeCounter = 3,
    iteration = 10,
    scalingMethod = SCALINGMETHOD$logsig,
    params = c(0.5, 0.6)
  )

  expect_equal(optimEnv$failValue, 100)
  expect_equal(optimEnv$bestValue, 50)
  expect_equal(optimEnv$NAcounter, 5)
  expect_equal(optimEnv$outsideRangeCounter, 3)
  expect_equal(optimEnv$iteration, 10)
  expect_equal(optimEnv$scalingMethod, SCALINGMETHOD$logsig)
  expect_equal(optimEnv$currentParams, c(0.5, 0.6))
})

# Test .updateOptimStatus ----
test_that(".updateOptimStatus returns correct list structure", {
  dtPrior <- data.table(
    name = c("param1", "param2"),
    value = c(1, 2),
    minValue = c(0.1, 0.2),
    maxValue = c(10, 20),
    scaling = c("linear", "linear"),
    valueMode = c(PARAMETERTYPE$global, PARAMETERTYPE$global),
    id = c("id1", "id2")
  )
  dtStartValues <- data.table()

  optimEnv <- new.env()
  optimEnv$iteration <- 5
  optimEnv$scalingMethod <- SCALINGMETHOD$hardBounds
  optimEnv$NAcounter <- 2
  optimEnv$outsideRangeCounter <- 1

  status <- .updateOptimStatus(dtPrior, dtStartValues, optimEnv)

  expect_type(status, "list")
  expect_true("iteration" %in% names(status))
  expect_true("params" %in% names(status))
  expect_true("scalingMethod" %in% names(status))
  expect_true("NAcounter" %in% names(status))
  expect_true("outsideRangeCounter" %in% names(status))
  expect_equal(status$iteration, 5)
  expect_equal(status$NAcounter, 2)
  expect_equal(status$outsideRangeCounter, 1)
})

# Test .evaluateLogLikelihood ----
test_that(".evaluateLogLikelihood handles finite values correctly", {
  loglikelihoods <- c(logTimeProfile = -10.5, logHyper = -5.2, logOther = -3.1)
  optimEnv <- new.env()
  optimEnv$failValue <- 999
  optimEnv$NAcounter <- 0
  optimEnv$iteration <- 1
  optimEnv$currentParams <- c(0.5)

  result <- .evaluateLogLikelihood(loglikelihoods, optimEnv, tempdir())

  expect_type(result, "numeric")
  expect_equal(result, min(-1 * sum(loglikelihoods), 999))
})

test_that(".evaluateLogLikelihood returns failValue when NA present", {
  loglikelihoods <- c(logTimeProfile = NA, logHyper = -5.2, logOther = -3.1)
  optimEnv <- new.env()
  optimEnv$failValue <- 999
  optimEnv$NAcounter <- 0
  optimEnv$iteration <- 2
  optimEnv$currentParams <- c(0.5)

  result <- .evaluateLogLikelihood(loglikelihoods, optimEnv, tempdir())

  expect_equal(result, 999)
  expect_equal(optimEnv$NAcounter, 1)
})

test_that(".evaluateLogLikelihood stops on first iteration with NA", {
  loglikelihoods <- c(logTimeProfile = NA, logHyper = -5.2, logOther = -3.1)
  optimEnv <- new.env()
  optimEnv$failValue <- 999
  optimEnv$NAcounter <- 0
  optimEnv$iteration <- 1
  optimEnv$currentParams <- c(0.5)

  expect_error(
    .evaluateLogLikelihood(loglikelihoods, optimEnv, tempdir()),
    messages$errorFirstLikelihoodEvaluationFailed()
  )
})

test_that(".evaluateLogLikelihood stops with strange likelihood", {
  loglikelihoods <- c(logTimeProfile = -10)
  optimEnv <- new.env()
  optimEnv$failValue <- 999

  expect_error(
    .evaluateLogLikelihood(loglikelihoods, optimEnv, tempdir()),
    messages$errorStrangeLikelihood()
  )
})

# Test .updateModelError ----
test_that(".updateModelError adds sigma column from prior", {
  dtPrior <- data.table(
    name = c("modelError1", "modelError2"),
    value = c(0.1, 0.2),
    valueMode = c(PARAMETERTYPE$outputError, PARAMETERTYPE$outputError)
  )

  dtRes <- data.table(
    modelErrorId = c("modelError1", "modelError2", "modelError1"),
    yValues = c(1, 2, 3),
    predicted = c(1.1, 2.1, 3.1)
  )

  dtResult <- .updateModelError(dtPrior, dtRes)

  expect_true("sigma" %in% names(dtResult))
  expect_equal(dtResult$sigma, c(0.1, 0.1, 0.2))
})

test_that(".updateModelError handles empty input", {
  dtPrior <- data.table(
    name = character(),
    value = numeric(),
    valueMode = character()
  )

  dtRes <- data.table(
    modelErrorId = character(),
    yValues = numeric(),
    predicted = numeric()
  )

  dtResult <- .updateModelError(dtPrior, dtRes)

  expect_equal(nrow(dtResult), 0)
})

# Test .saveOptimStatusIfNeeded ----
test_that(".saveOptimStatusIfNeeded saves when interval exceeded", {
  tmpdir <- tempdir()
  optimStatus <- list(iteration = 1, params = c(0.5))
  optimEnv <- new.env()
  optimEnv$lastSaveTime <- Sys.time() - 10
  optimEnv$failValue <- 999

  .saveOptimStatusIfNeeded(optimStatus, optimEnv, tmpdir, interval = 5)

  expect_true(file.exists(file.path(tmpdir, "optimStatus.RDS")))
  expect_true(optimEnv$lastSaveTime > Sys.time() - 1)
})

test_that(".saveOptimStatusIfNeeded skips when interval not exceeded", {
  tmpdir <- tempdir()
  statusFile <- file.path(tmpdir, "optimStatus.RDS")

  if (file.exists(statusFile)) {
    file.remove(statusFile)
  }

  optimStatus <- list(iteration = 1, params = c(0.5))
  optimEnv <- new.env()
  optimEnv$lastSaveTime <- Sys.time()
  optimEnv$failValue <- 999

  .saveOptimStatusIfNeeded(optimStatus, optimEnv, tmpdir, interval = 60)

  expect_false(file.exists(statusFile))
})

test_that(".saveOptimStatusIfNeeded returns invisible", {
  tmpdir <- tempdir()
  optimStatus <- list(iteration = 1, params = c(0.5))
  optimEnv <- new.env()
  optimEnv$lastSaveTime <- Sys.time() - 10

  result <- .saveOptimStatusIfNeeded(
    optimStatus,
    optimEnv,
    tmpdir,
    interval = 5
  )

  expect_equal(result, invisible())
})

# Test .updateBestValueIfImproved ----
test_that(".updateBestValueIfImproved updates when value is better", {
  tmpdir <- tempdir()
  currentValue <- 50
  loglikelihoods <- c(logTimeProfile = -10, logHyper = -5)

  optimEnv <- new.env()
  optimEnv$bestValue <- 100
  optimEnv$iteration <- 1
  optimEnv$NAcounter <- 0
  optimEnv$outsideRangeCounter <- 0
  optimEnv$dtResList <- list()

  optimStatus <- list(iteration = 1, params = c(0.5))

  .updateBestValueIfImproved(
    currentValue,
    optimEnv,
    optimStatus,
    tmpdir,
    loglikelihoods
  )

  expect_equal(optimEnv$bestValue, 50)
  expect_true(file.exists(file.path(tmpdir, "bestOptimStatus.RDS")))
  expect_true(file.exists(file.path(tmpdir, "bestPrediction.RDS")))
})

test_that(".updateBestValueIfImproved skips when value not improved", {
  tmpdir <- tempdir()
  statusFile <- file.path(tmpdir, "bestOptimStatus.RDS")
  predFile <- file.path(tmpdir, "bestPrediction.RDS")

  if (file.exists(statusFile)) {
    file.remove(statusFile)
  }
  if (file.exists(predFile)) {
    file.remove(predFile)
  }

  currentValue <- 150
  loglikelihoods <- c(logTimeProfile = -10, logHyper = -5)

  optimEnv <- new.env()
  optimEnv$bestValue <- 100
  optimEnv$iteration <- 1
  optimEnv$NAcounter <- 0
  optimEnv$outsideRangeCounter <- 0

  optimStatus <- list(iteration = 1, params = c(0.5))

  .updateBestValueIfImproved(
    currentValue,
    optimEnv,
    optimStatus,
    tmpdir,
    loglikelihoods
  )

  expect_equal(optimEnv$bestValue, 100)
  expect_false(file.exists(statusFile))
})

test_that(".updateBestValueIfImproved skips with non-finite value", {
  tmpdir <- tempdir()
  statusFile <- file.path(tmpdir, "bestOptimStatus.RDS")

  if (file.exists(statusFile)) {
    file.remove(statusFile)
  }

  currentValue <- Inf
  loglikelihoods <- c(logTimeProfile = -10, logHyper = -5)

  optimEnv <- new.env()
  optimEnv$bestValue <- 100
  optimEnv$iteration <- 1

  optimStatus <- list(iteration = 1, params = c(0.5))

  .updateBestValueIfImproved(
    currentValue,
    optimEnv,
    optimStatus,
    tmpdir,
    loglikelihoods
  )

  expect_equal(optimEnv$bestValue, 100)
  expect_false(file.exists(statusFile))
})
