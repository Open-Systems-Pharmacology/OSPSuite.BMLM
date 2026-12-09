#skip_if_not(nzchar(Sys.getenv("RUN_INTEGRATION_TESTS")))
skip_on_cran()

# Setup BMLMOptimization object once for all tests
testProj <- createBMLMTestProject(
  analysisSubfolderName = "UC6a",
  loadData = TRUE,
  createScenarios = TRUE,
  configStatus = 2
)

projectConfiguration <- testProj$projectConfiguration

myRun <- BMLMOptimization$new(
  projectConfiguration = projectConfiguration,
  runName = 'testRun',
  scenarioList = testProj$scenarioList,
  dataObserved = testProj$dataObserved
)

copyOptimizationResults(myRun$outputDir)


myRun$exportModelParametersToConfigTables(
  projectConfiguration = projectConfiguration
)


test_that("exportPopulationWithVariability creates new population file", {
  # Get population name from test data
  populationName <- "adults"
  populationFile <- file.path(
    projectConfiguration$populationsFolder,
    paste0(populationName, ".csv")
  )

  expect_true(file.exists(populationFile))
  dtOriginalPop <- data.table::fread(populationFile)

  newPopFile <- file.path(
    projectConfiguration$populationsFolder,
    paste0(populationName, '_', myRun$runName, ".csv")
  )

  # Clean up any existing test file from previous runs
  if (file.exists(newPopFile)) {
    file.remove(newPopFile)
  }

  # Test the function - first call should create file
  expect_message(
    exportPopulationWithVariability(
      projectConfiguration = projectConfiguration,
      populationName = populationName,
      variabilitySheetName = myRun$runName,
      overwrite = TRUE
    ),
    "Successfully created population with variability"
  )

  # Check that new file was created
  expect_true(file.exists(newPopFile))

  # Read the new population and verify structure
  dtNewPop <- data.table::fread(newPopFile)

  # Should have same number of rows as original
  expect_equal(nrow(dtNewPop), nrow(dtOriginalPop))

  # Should have same columns
  expect_equal(names(dtNewPop), names(dtOriginalPop))

  # Values should be different (with high probability) due to randomization
  testParameter <- tail(myRun$dtList$mappedPaths$linkedParameters, 1)
  expect_false(all(dtNewPop[[testParameter]] == dtOriginalPop[[testParameter]]))

  # Second call with overwrite=FALSE - should not overwrite (file still exists)
  expect_message(
    exportPopulationWithVariability(
      projectConfiguration = projectConfiguration,
      populationName = populationName,
      variabilitySheetName = myRun$runName,
      overwrite = FALSE
    ),
    "already exists"
  )

  # Third call with overwrite=TRUE - should overwrite
  expect_message(
    exportPopulationWithVariability(
      projectConfiguration = projectConfiguration,
      populationName = populationName,
      variabilitySheetName = myRun$runName,
      overwrite = TRUE
    ),
    "Successfully created"
  )

  # Clean up test file
  if (file.exists(newPopFile)) {
    file.remove(newPopFile)
  }
})


test_that("exportPopulationWithVariability handles missing files gracefully", {
  # Test with non-existent population
  expect_error(
    suppressMessages(exportPopulationWithVariability(
      projectConfiguration = projectConfiguration,
      populationName = "nonexistent_population",
      variabilitySheetName = myRun$runName
    )),
    "does not exist"
  )
})

test_that("exportPopulationWithVariability handles missing variability sheet", {
  populationName <- "adults"
  populationFile <- file.path(
    projectConfiguration$populationsFolder,
    paste0(populationName, ".csv")
  )
  expect_true(file.exists(populationFile))

  # Test with non-existent variability sheet
  expect_error(
    suppressMessages(exportPopulationWithVariability(
      projectConfiguration = projectConfiguration,
      populationName = populationName,
      variabilitySheetName = "nonexistent_sheet"
    )),
    "not found"
  )
})
