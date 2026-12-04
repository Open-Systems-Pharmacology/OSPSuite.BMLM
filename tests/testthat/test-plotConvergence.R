# Sample data for testing
sampleData <- data.table(
  iteration = 1:10,
  logTimeProfile = runif(10, 0, 1),
  logHyperParameter = runif(10, 0, 1),
  logPrior = runif(10, 0, 1),
  NAcounter = sample(0:10, 10, replace = TRUE),
  outsideRangeCounter = sample(0:10, 10, replace = TRUE),
  event = c(rep("best", 7), rep("restart", 1), rep("best", 2))
)

# Unit tests for plotConvergence
test_that("plotConvergence produces a list with ggplot object", {
  plotObj <- plotConvergence(sampleData, displayVariablesIndx = c(1, 2, 3), title = "Test Plot")
  expect_type(plotObj, "list")
  expect_named(plotObj, "convergence")
  expect_s3_class(plotObj$convergence, "ggplot")
})

test_that("plotConvergence handles insufficient points with empty return", {
  result <- plotConvergence(sampleData[1], displayVariablesIndx = c(1, 2, 3))
  expect_message(
    plotConvergence(sampleData[1], displayVariablesIndx = c(1, 2, 3)),
    "only one point available, please wait for plots"
  )
  expect_type(result, "list")
  expect_length(result, 0)  # Returns empty list
})

test_that("plotConvergence throws an error for missing data.table", {
  expect_error(plotConvergence(NULL), "Assertion on 'convergence table' failed")
})

# Unit tests for .calculateConvergenceMetrics
test_that(".calculateConvergenceMetrics adds required columns", {
  result <- .calculateConvergenceMetrics(sampleData)
  expect_true("objectiveValue" %in% names(result))
  expect_true("percentageOfFailure" %in% names(result))
  expect_true("percentageOutsideRange" %in% names(result))
})

test_that(".calculateConvergenceMetrics throws an error for missing columns", {
  incompleteData <- data.table(iteration = 1:10)
  expect_error(
    .calculateConvergenceMetrics(incompleteData),
    "Convergence table must contain the following columns:"
  )
})

# Unit tests for .getConvergenceColumnHeaders
test_that(".getConvergenceColumnHeaders returns correct headers", {
  result <- .getConvergenceColumnHeaders(sampleData, displayVariablesIndx = c(1, 2))
  expect_equal(names(result), c("objectiveValue", "logTimeProfile"))
})

test_that(".getConvergenceColumnHeaders handles NULL displayVariablesIndx", {
  result <- .getConvergenceColumnHeaders(sampleData, NULL)
  expect_true(length(result) > 0)
})

# Unit tests for .selectIterations
test_that(".selectIterations selects correct number of points", {
  dtConvergenceSplit <- split(sampleData[event == "best"], by = "event")
  selectedData <- .selectIterations(dtConvergenceSplit, nPointsAvailable = 9, nPoints = 5, selectionMode = "first")
  expect_equal(nrow(selectedData$best), 5)
})

test_that(".selectIterations throws an error for unknown selection mode", {
  dtConvergenceSplit <- split(sampleData[event == "best"], by = "event")
  expect_error(
    .selectIterations(dtConvergenceSplit, nPointsAvailable = 9, nPoints = 5, selectionMode = "unknown"),
    "unknown sectionMode"
  )
})

test_that(".selectIterations selects correct points using 'last' mode", {
  dtConvergenceSplit <- split(sampleData[event == "best"], by = "event")
  selectedData <- .selectIterations(dtConvergenceSplit, nPointsAvailable = 9, nPoints = 5, selectionMode = "last")
  expect_equal(nrow(selectedData$best), 5)
})

test_that(".selectIterations selects correct points using 'random' mode", {
  dtConvergenceSplit <- split(sampleData[event == "best"], by = "event")
  nPointsAvailable <- nrow(dtConvergenceSplit$best)
  set.seed(123)
  selectedData <- .selectIterations(dtConvergenceSplit, nPointsAvailable = nPointsAvailable, nPoints = 5, selectionMode = "random")
  expect_equal(nrow(selectedData$best), 5)
  expect_true(dplyr::n_distinct(selectedData$best$iteration) == 5)  # Ensure points are unique
})

# Test for edge cases
test_that(".selectIterations returns all points when nPoints exceeds nPointsAvailable", {
  dtConvergenceSplit <- split(sampleData[event == "best"], by = "event")
  nPointsAvailable <- nrow(dtConvergenceSplit$best)
  selectedData <- .selectIterations(dtConvergenceSplit, nPointsAvailable = nPointsAvailable, nPoints = 20, selectionMode = "first")
  expect_equal(nrow(selectedData$best), nPointsAvailable)
})

# Unit tests for edge cases
test_that("plotConvergence handles empty data", {
  expect_error(plotConvergence(sampleData[0]), "Assertion on 'convergence table' failed")
})
