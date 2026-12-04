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

  # Test checkConvergence
  plotList <- myRun$checkConvergence()

  # Verify return value structure
  expect_type(plotList, "list")
  expect_named(plotList, "convergence")
  expect_s3_class(plotList$convergence, "ggplot")

  # Verify convergence data was read and processed
  expect_true(file.exists(file.path(myRun$outputDir, "convergence.csv")))
})

test_that("checkParameterLimits returns valid plot object", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC5b",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 2
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  scenarioList <- testProj$scenarioList

  myRun <- BMLMOptimization$new(
    projectConfiguration = projectConfiguration,
    runName = 'myRun2',
    scenarioList = scenarioList,
    dataObserved = dataObserved
  )

  copyOptimizationResults(myRun$outputDir)
  ggplot2::theme_set(ospsuite.plots::theme_osp())

  plotList <- myRun$checkParameterLimits()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)
})

test_that("checkResidualsAsQQ returns valid plot object", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC5c",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 2
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  scenarioList <- testProj$scenarioList

  myRun <- BMLMOptimization$new(
    projectConfiguration = projectConfiguration,
    runName = 'myRun3',
    scenarioList = scenarioList,
    dataObserved = dataObserved
  )

  copyOptimizationResults(myRun$outputDir)
  ggplot2::theme_set(ospsuite.plots::theme_osp())

  plotList <- myRun$checkResidualsAsQQ()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)
})

test_that("checkPredictedVsObserved returns valid plot object", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC5d",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 2
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  scenarioList <- testProj$scenarioList

  myRun <- BMLMOptimization$new(
    projectConfiguration = projectConfiguration,
    runName = 'myRun4',
    scenarioList = scenarioList,
    dataObserved = dataObserved
  )

  copyOptimizationResults(myRun$outputDir)
  ggplot2::theme_set(ospsuite.plots::theme_osp())

  plotList <- myRun$checkPredictedVsObserved()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)
})
