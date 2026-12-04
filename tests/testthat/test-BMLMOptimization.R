# Unit tests for BMLMOptimization R6 class

test_that("BMLMOptimization class structure is correct", {
  # Verify that BMLMOptimization is an R6 class
  expect_true(R6::is.R6Class(BMLMOptimization))

  # Check that it has expected public methods
  expected_methods <- c(
    "initialize",
    "cleanUpStatus",
    "print",
    "exportIndividualResultsToPkml",
    "exportResultAsPopulation",
    "exportIndividualValuesToConfigTable",
    "exportModelParametersToConfigTables",
    "exportHyperParametersToConfigTables",
    "exportFinalValuesToBMLConfigTable",
    "getCurrentConfigTable",
    "checkResidualsAsQQ",
    "checkResidualsVsTime",
    "checkResidualDistribution",
    "checkResidualsAsHistogram",
    "checkPredictedVsObserved",
    "checkPredictedVsTime",
    "checkCorrelations",
    "checkParameterValuesVsPrior",
    "checkBestVsStartParameter",
    "checkParameterLimits",
    "checkDistributions",
    "checkConvergence",
    "evaluateInitialValues",
    "startOptimization",
    "openLogFile"
  )

  for (method in expected_methods) {
    expect_true(method %in% names(BMLMOptimization$public_methods))
  }
})

test_that("BMLMOptimization has correct active bindings", {
  # Verify active bindings
  expect_true("runName" %in% names(BMLMOptimization$active))
  expect_true("outputDir" %in% names(BMLMOptimization$active))
})

test_that("Active binding 'runName' is read-only", {
  mockConfig <- createMockProjectConfiguration()
  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  skip_if(is.null(mockConfig$addOns$bMLMConfigurationFile))

  # Create a minimal BMLM config file
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  # Create instance
  expect_no_error(
    obj <- BMLMOptimization$new(
      projectConfiguration = mockConfig,
      runName = "testRun",
      scenarioList = mockScenarios,
      dataObserved = mockData
    )
  )

  # Verify runName returns correct value
  expect_equal(obj$runName, "testRun")

  # Verify that attempting to set runName directly fails (read-only)
  expect_error(obj$runName <- "newName")
})

test_that("Active binding 'outputDir' is read-only", {
  mockConfig <- createMockProjectConfiguration()
  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  expect_no_error(
    obj <- BMLMOptimization$new(
      projectConfiguration = mockConfig,
      runName = "testRun",
      scenarioList = mockScenarios,
      dataObserved = mockData
    )
  )

  # Verify outputDir returns a path
  expect_true(is.character(obj$outputDir))
  expect_true(nchar(obj$outputDir) > 0)

  # Verify that attempting to set outputDir directly fails (read-only)
  expect_error(obj$outputDir <- file.path(tempdir(), "newOutputDir"))
})

test_that("print method works without errors", {
  mockConfig <- createMockProjectConfiguration()
  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  # Print method should return invisibly and display run info, status, and output directory
  expect_no_error(result <- print(obj))
  expect_invisible(result)

  expect_no_error(obj$print())
})

test_that("initialize validates required configuration", {
  mockConfig <- createMockProjectConfiguration()
  # Remove BMLM configuration file reference
  mockConfig$addOns <- list()
  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  # Should stop if BMLM configuration is missing
  expect_error(
    BMLMOptimization$new(
      projectConfiguration = mockConfig,
      runName = "testRun",
      scenarioList = mockScenarios,
      dataObserved = mockData
    )
  )
})

test_that("initialize rejects Individual scenario types", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()

  # Create scenarioList with Individual type (should be rejected)
  mockScenarios <- list(
    testScenario = list(
      scenarioType = "Individual",
      name = "testScenario",
      population = "testPopulation"
    )
  )

  expect_error(
    BMLMOptimization$new(
      projectConfiguration = mockConfig,
      runName = "testRun",
      scenarioList = mockScenarios,
      dataObserved = mockData
    )
  )
})

test_that("initialize validates runName parameter", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  # Should stop if runName is not a string
  expect_error(
    BMLMOptimization$new(
      projectConfiguration = mockConfig,
      runName = 123, # Not a string
      scenarioList = mockScenarios,
      dataObserved = mockData
    )
  )
})

test_that("checkResidualsAsQQ returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  # Should return invisible empty list when no predictions exist
  result <- obj$checkResidualsAsQQ()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("checkResidualsVsTime returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  result <- obj$checkResidualsVsTime()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("checkResidualDistribution returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  result <- obj$checkResidualDistribution()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("checkResidualsAsHistogram returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  result <- obj$checkResidualsAsHistogram()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("cleanUpStatus handles missing files correctly", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  # cleanUpStatus should message about corrupt run when necessary files are missing
  expect_message(obj$cleanUpStatus(), "corrupt")
})

test_that("Export methods return invisible when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  # Export methods should return invisible when no results exist
  expect_invisible(obj$exportResultAsPopulation(mockConfig))
  expect_invisible(obj$exportIndividualValuesToConfigTable(mockConfig))
  expect_invisible(obj$exportModelParametersToConfigTables(mockConfig))
  expect_invisible(obj$exportHyperParametersToConfigTables(mockConfig))
  expect_invisible(obj$exportFinalValuesToBMLConfigTable(mockConfig))
})

test_that("checkConvergence returns empty list when file doesn't exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  expect_message(obj$checkConvergence(), "convergence.csv does not exist yet")
  result <- obj$checkConvergence()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("openLogFile handles missing log file gracefully", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  expect_message(obj$openLogFile(), "no Log file exists")
})

test_that("checkCorrelations returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  result <- obj$checkCorrelations()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("checkParameterValuesVsPrior returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  result <- obj$checkParameterValuesVsPrior()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("checkBestVsStartParameter returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  result <- obj$checkBestVsStartParameter()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("checkParameterLimits returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  result <- obj$checkParameterLimits()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("checkDistributions returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  result <- obj$checkDistributions()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("checkPredictedVsObserved returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  result <- obj$checkPredictedVsObserved()
  expect_true(is.list(result))
  expect_length(result, 0)
})

test_that("checkPredictedVsTime returns invisible list when no results exist", {
  mockConfig <- createMockProjectConfiguration()
  if (!file.exists(mockConfig$addOns$bMLMConfigurationFile)) {
    file.create(mockConfig$addOns$bMLMConfigurationFile)
  }

  mockData <- createMockDataObserved()
  mockScenarios <- createMockScenarioList()

  obj <- BMLMOptimization$new(
    projectConfiguration = mockConfig,
    runName = "testRun",
    scenarioList = mockScenarios,
    dataObserved = mockData
  )

  result <- obj$checkPredictedVsTime()
  expect_true(is.list(result))
  expect_length(result, 0)
})
