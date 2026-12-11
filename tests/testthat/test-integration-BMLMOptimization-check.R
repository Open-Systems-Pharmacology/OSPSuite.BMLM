# - Run with: RUN_INTEGRATION_TESTS=true
#
# Skip by default to keep unit test suite fast
# but announce snapshots, otherwise devtools:test() will delete them
test_that("announce integration snapshot", {
  snapshotNames <- c(
    "best-vs-start-0.svg",
    "convergence.svg",
    "correlations.svg",
    "distributions-1.svg",
    "individual-1.svg",
    "parameter-values-vs-prior.svg",
    "predicted-vs-observed.svg",
    "predicted-vs-time.svg",
    "residuals-qq.svg"
  )

  # Register expected snapshots BEFORE any skip or expensive setup.
  for (snapshotName in snapshotNames) {
    testthat::announce_snapshot_file(name = snapshotName)
  }
})

skip_if_not(nzchar(Sys.getenv("RUN_INTEGRATION_TESTS")))
skip_on_cran()

# Setup BMLMOptimization object once for all tests
testProj <- createBMLMTestProject(
  analysisSubfolderName = "UC5a",
  loadData = TRUE,
  createScenarios = TRUE,
  configStatus = 2
)

myRun <- BMLMOptimization$new(
  projectConfiguration = testProj$projectConfiguration,
  runName = 'testRun',
  scenarioList = testProj$scenarioList,
  dataObserved = testProj$dataObserved
)

copyOptimizationResults(myRun$outputDir)

# Set graphic defaults
ggplot2::theme_set(ospsuite.plots::theme_osp())
theme_update(legend.position = 'top')

test_that("checkConvergence returns valid plot structure", {
  plotList <- myRun$checkConvergence()

  expect_type(plotList, "list")
  expect_named(plotList, "convergence")
  expect_s3_class(plotList$convergence, "ggplot")

  vdiffr::expect_doppelganger(
    "convergence",
    plotList$convergence
  )
})

test_that("checkParameterLimits returns valid plot structure", {
  plotList <- myRun$checkParameterLimits()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  vdiffr::expect_doppelganger(
    "individual_1",
    plotList$individual_1
  )
})

test_that("checkDistributions returns valid plot structure", {
  plotList <- myRun$checkDistributions()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  vdiffr::expect_doppelganger(
    "distributions_1",
    plotList$distributions_1
  )
})

test_that("checkBestVsStartParameter returns valid plot structure", {
  plotList <- myRun$checkBestVsStartParameter()

  expect_type(plotList, "list")

  vdiffr::expect_doppelganger(
    "best_vs_start_0",
    plotList$best_vs_start_0
  )
})

test_that("checkParameterValuesVsPrior returns valid plot structure", {
  plotList <- myRun$checkParameterValuesVsPrior()

  expect_contains(class(plotList), "gg")

  if (length(plotList) > 0) {
    vdiffr::expect_doppelganger(
      "parameter_values_vs_prior",
      plotList
    )
  }
})

test_that("checkPredictedVsTime returns valid plot structure", {
  plotList <- myRun$checkPredictedVsTime()

  expect_type(plotList, "list")

  if (length(plotList) > 0) {
    vdiffr::expect_doppelganger(
      "predicted_vs_time",
      plotList$Plasma_BMLM_po
    )
  }
})

test_that("checkResidualsAsQQ returns valid plot structure", {
  plotList <- myRun$checkResidualsAsQQ()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  vdiffr::expect_doppelganger(
    "residuals_qq",
    plotList$Plasma
  )
})

test_that("checkPredictedVsObserved returns valid plot structure", {
  plotList <- myRun$checkPredictedVsObserved()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  vdiffr::expect_doppelganger(
    "predicted_vs_observed",
    plotList$Plasma
  )
})

test_that("checkCorrelations returns valid plot structure", {
  plotList <- myRun$checkCorrelations(
    corCut = 0.5,
    pValueCut = 0.1
  )

  expect_type(plotList, "list")

  if ("correlation_fitparameter" %in% names(plotList)) {
    vdiffr::expect_doppelganger(
      "correlations",
      plotList$correlation_fitparameter
    )
  }
})

test_that("getCurrentConfigTable returns valid structure", {
  configTable <- myRun$getCurrentConfigTable(
    projectConfiguration = testProj$projectConfiguration
  )

  # Verify JSON config file was saved
  jsonConfigFile <- file.path(myRun$outputDir, BMLM_INITIAL_CONFIG_FILENAME)
  expect_true(file.exists(jsonConfigFile))

  expect_s3_class(configTable, "data.table")
  expect_true("name" %in% names(configTable))
  expect_true("value" %in% names(configTable))

  configTable <- myRun$getCurrentConfigTable(
    projectConfiguration = testProj$projectConfiguration,
    sheetName = 'IndividualStartValues'
  )

  # Verify JSON config file was saved
  expect_true(file.exists(jsonConfigFile))

  expect_s3_class(configTable, "data.table")
  expect_true("name" %in% names(configTable))
  expect_true("value" %in% names(configTable))

  expect_error(
    myRun$getCurrentConfigTable(
      projectConfiguration = testProj$projectConfiguration,
      sheetName = 'Invalid'
    ),
    "should be one of"
  )
})


test_that("preparePopulationForCorrelationCheck returns valid structure", {
  testProjPop <- createBMLMTestProject(
    analysisSubfolderName = "UC5b",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 2
  )

  result <- preparePopulationForCorrelationCheck(
    scenarioList = testProjPop$scenarioList,
    dtMappedPaths = data.table(linkedParameters = character(0))
  )
})
