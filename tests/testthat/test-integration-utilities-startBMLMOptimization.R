# - Run with: RUN_INTEGRATION_TESTS=true
#
# Skip by default to keep unit test suite fast

skip_if_not(nzchar(Sys.getenv("RUN_INTEGRATION_TESTS")))
skip_on_cran()

# Test setup -------------------------------------------------------------------

test_that("evaluateInitialValues runs without errors", {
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

  expect_no_error(myRun$evaluateInitialValues())

  # Verify output directory was created and contains expected files
  expect_true(dir.exists(myRun$outputDir))

  logFile <- file.path(myRun$outputDir, "optimization_log.txt")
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

  myRun$startOptimization(
    projectConfiguration = projectConfiguration,
    method = "Nelder-Mead", # Specify the optimization method
    control = list(maxit = 10), # Control parameters for the optimization
    startInBackground = FALSE
  )
})
