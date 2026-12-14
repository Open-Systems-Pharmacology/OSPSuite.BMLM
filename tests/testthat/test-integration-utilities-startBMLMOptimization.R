# - Run with: RUN_INTEGRATION_TESTS=true
#
# Skip by default to keep unit test suite fast

skip_if_not(nzchar(Sys.getenv("RUN_INTEGRATION_TESTS")))
skip_on_cran()


testProj <- createBMLMTestProject(
  analysisSubfolderName = "UC3a",
  loadData = TRUE,
  createScenarios = TRUE,
  configStatus = 2
)
projectConfiguration <- testProj$projectConfiguration
dataObserved <- testProj$dataObserved
scenarioList <- testProj$scenarioList

myRun <- BMLMOptimization$new(
  projectConfiguration = projectConfiguration,
  runName = 'myRun',
  scenarioList = scenarioList,
  dataObserved = dataObserved
)

# Test setup -------------------------------------------------------------------

test_that("evaluateInitialValues runs without errors", {
  expect_no_error(myRun$evaluateInitialValues())

  # Verify output directory was created and contains expected files
  expect_true(dir.exists(myRun$outputDir))

  logFile <- file.path(myRun$outputDir, "log.txt")
  expect_true(file.exists(logFile))

  logContent <- readLines(logFile)
  expect_true(any(grepl("Initial loglikelihood", logContent)))

  statusFile <- file.path(myRun$outputDir, "optimStatus.RDS")
  expect_true(file.exists(statusFile))

  optimStatus <- readRDS(statusFile)
  expect_type(optimStatus, "list")
  expect_true("iteration" %in% names(optimStatus))
  expect_true("params" %in% names(optimStatus))
  expect_true("scalingMethod" %in% names(optimStatus))
})

test_that("startOptimization runs without errors", {
  myRun$startOptimization(
    projectConfiguration = projectConfiguration,
    method = "Nelder-Mead", # Specify the optimization method
    control = list(maxit = 10), # Control parameters for the optimization
    startInBackground = FALSE
  )

  # Verify optimization completed successfully
  expect_true(dir.exists(myRun$outputDir))

  # Verify convergence file was created (tracks optimization iterations)
  convergenceFile <- file.path(myRun$outputDir, "convergence.csv")
  expect_true(file.exists(convergenceFile))

  convergenceData <- fread(convergenceFile)
  expect_true(nrow(convergenceData) > 0)
  expect_true("iteration" %in% names(convergenceData))
  expect_true("event" %in% names(convergenceData))

  # Verify optimization results were saved
  resultFile <- file.path(myRun$outputDir, "result.RDS")
  expect_true(file.exists(resultFile))

  result <- readRDS(resultFile)
  expect_type(result, "list")
  expect_true("par" %in% names(result)) # Optimized parameters
  expect_true("value" %in% names(result)) # Final objective value

  # Verify best optimization status was saved
  bestOptimFile <- file.path(myRun$outputDir, "bestOptimStatus.RDS")
  expect_true(file.exists(bestOptimFile))

  bestOptimStatus <- readRDS(bestOptimFile)
  expect_type(bestOptimStatus, "list")
  expect_true("iteration" %in% names(bestOptimStatus))
  expect_true("params" %in% names(bestOptimStatus))
  expect_true("loglikelihoods" %in% names(bestOptimStatus))

  # Verify best prediction results exist
  bestPredFile <- file.path(myRun$outputDir, "bestPrediction.RDS")
  expect_true(file.exists(bestPredFile))

  # Verify log file contains optimization info
  logFile <- file.path(myRun$outputDir, "log.txt")
  expect_true(file.exists(logFile))

  logContent <- readLines(logFile)
  expect_true(any(grepl("Optimization started", logContent)))
  expect_true(any(grepl("Function call", logContent)))
  expect_true(any(grepl("method:", logContent)))
  expect_true(any(grepl("Optimization finalized", logContent)))
})
