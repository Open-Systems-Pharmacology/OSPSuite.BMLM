test_that("checkConvergence returns valid plot object", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC5a",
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

  copyOptimizationResults(myRun$outputDir)

  # Set graphic defaults
  ggplot2::theme_set(ospsuite.plots::theme_osp())
  theme_update(legend.position = 'top')

  # Test checkConvergence
  plotList <- myRun$checkConvergence()

  # Verify return value structure
  expect_type(plotList, "list")
  expect_named(plotList, "convergence")
  expect_s3_class(plotList$convergence, "ggplot")

  #checkParameterLimits returns valid plot object"

  plotList <- myRun$checkParameterLimits()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  plotList <- myRun$checkDistributions()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  plotList <- myRun$checkBestVsStartParameter()

  plotList <- myRun$checkParameterValuesVsPrior()

  plotList <- myRun$checkPredictedVsTime()

  plotList <- myRun$checkResidualsAsQQ()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  plotList <- myRun$checkPredictedVsObserved(excludeCensored = TRUE)

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  # Test plotCorrelations with empty scenario list
  plotList <- myRun$checkCorrelations()
})
