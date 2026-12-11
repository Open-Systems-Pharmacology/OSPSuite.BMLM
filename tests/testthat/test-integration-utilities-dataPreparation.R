# Integration tests for utilities-dataPreparation.R
#
# These tests require:
# - Full BMLM setup with real data
# - Excel configuration files
# - OSPSuite simulations
# - Run with: RUN_INTEGRATION_TESTS=true
#
# Skip by default to keep unit test suite fast

skip_if_not(nzchar(Sys.getenv("RUN_INTEGRATION_TESTS")))
skip_on_cran()

# Test setup -------------------------------------------------------------------

test_that(".prepareDataForMatch integrates with real configuration", {

  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC2a",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 0
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  scenarioList <- testProj$scenarioList

  expect_gt(nrow(dataObserved), 0)

  dataObservedForMatch <- .prepareDataForMatch(
    projectConfiguration = projectConfiguration,
    dataObserved = dataObserved,
    scenarioList = scenarioList
  )

  # Verify output structure
  expect_s3_class(dataObservedForMatch, "data.table")
  expect_gt(nrow(dataObservedForMatch), 0)
  expect_true(all(
    c("scenario", "outputPath", "unitFactorX", "unitFactorY") %in%
      names(dataObservedForMatch)
  ))
  expect_true(all(dataObservedForMatch$xValues >= 0))
  expect_true(all(
    dataObservedForMatch$xValues <= dataObservedForMatch$endTimeSimulation
  ))
  expect_true(all(dataObservedForMatch$unitFactorY > 0))
  expect_true(all(dataObservedForMatch$dataFactor > 0))
})


test_that(".validatePriorDefinition integrates with real configuration", {

  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC2b",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 2
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  scenarioList <- testProj$scenarioList

  bMLMConfigurationFile <- file.path(
    projectConfiguration$configurationsFolder,
    "BMLMConfiguration.xlsx"
  )

  dtPrior <- xlsxReadData(
    bMLMConfigurationFile,
    sheetName = "Prior",
    skipDescriptionRow = TRUE,
    alwaysCharacter = c("P1_type", "P2_type", "P3_type")
  )

  dtDefinition <- xlsxReadData(
    bMLMConfigurationFile,
    sheetName = "ParameterDefinition",
    skipDescriptionRow = TRUE
  )

  expect_gt(nrow(dtPrior), 0)
  expect_gt(nrow(dtDefinition), 0)

  dtPriorValidated <- .validatePriorDefinition(dtPrior, dtDefinition)

  # Verify output structure
  expect_s3_class(dtPriorValidated, "data.table")
  expect_true(all(
    c("id", "probability", "startValue") %in% names(dtPriorValidated)
  ))
  expect_true(all(nchar(dtPriorValidated$id) > 0))
  expect_true(all(dtPriorValidated$probability > 0))
  expect_true(all(dtPriorValidated$startValue >= dtPriorValidated$minValue))
  expect_true(all(dtPriorValidated$startValue <= dtPriorValidated$maxValue))

  dtStartValues <- xlsxReadData(
    bMLMConfigurationFile,
    sheetName = "IndividualStartValues",
    skipDescriptionRow = TRUE
  )

  dtHyperParameter <- .getHyperParameter(dtPrior)

  dtStartValuesValidated <- .validateIndividualStartValues(
    dtStartValues,
    dtDefinition,
    dtHyperParameter,
    dataObserved
  )

  # Verify output structure
  expect_s3_class(dtStartValuesValidated, "data.table")
  if (nrow(dtStartValuesValidated) > 0) {
    expect_true(all(c("id", "startValue") %in% names(dtStartValuesValidated)))
    expect_true(all(nchar(dtStartValuesValidated$id) > 0))
  }

  dtMappedPaths <- xlsxReadData(
    bMLMConfigurationFile,
    sheetName = "ParameterMappedPaths",
    skipDescriptionRow = TRUE
  )

  expect_gt(nrow(dtMappedPaths), 0)
  expect_gt(length(scenarioList), 0)

  dtMappedPathsValidated <- .validateMappedPaths(
    dtMappedPaths,
    dtPrior,
    dtStartValues,
    scenarioList
  )

  # Verify output structure
  expect_s3_class(dtMappedPathsValidated, "data.table")
  expect_equal(nrow(dtMappedPathsValidated), 4)
  expect_true(all(c("unit", "useAsFactor") %in% names(dtMappedPathsValidated)))
})

test_that(".createDtList produces valid output structure", {

  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC2c",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 2
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  scenarioList <- testProj$scenarioList

  expect_gt(nrow(dataObserved), 0)
  expect_gt(length(scenarioList), 0)

  bMLMConfigurationFile <- file.path(
    projectConfiguration$configurationsFolder,
    "BMLMConfiguration.xlsx"
  )

  dtList <- .createDtList(
    projectConfiguration = projectConfiguration,
    bMLMConfigurationFile = bMLMConfigurationFile,
    scenarioList = scenarioList,
    dataObserved = dataObserved,
    seed = 123
  )

  # Verify all required components present
  expect_true(all(
    c("data", "prior", "startValues", "mappedPaths") %in% names(dtList)
  ))

  # Verify data integrity
  expect_s3_class(dtList$data, "data.table")
  expect_gt(nrow(dtList$data), 0)
  expect_true(all(
    c("outputPathId", "yValues", "xValues") %in% names(dtList$data)
  ))

  expect_s3_class(dtList$prior, "data.table")
  expect_gt(nrow(dtList$prior), 0)
  expect_true(all(c("name", "id", "probability") %in% names(dtList$prior)))

  expect_s3_class(dtList$startValues, "data.table")
  expect_true(all(c("name", "id") %in% names(dtList$startValues)))

  expect_s3_class(dtList$mappedPaths, "data.table")
  expect_true(all(c("name", "linkedParameters") %in% names(dtList$mappedPaths)))
})

test_that(".createDtList produces reproducible results with seed", {

  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC2d",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 2
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  scenarioList <- testProj$scenarioList

  bMLMConfigurationFile <- file.path(
    projectConfiguration$configurationsFolder,
    "BMLMConfiguration.xlsx"
  )

  # Run twice with same seed
  dtList1 <- .createDtList(
    projectConfiguration = projectConfiguration,
    bMLMConfigurationFile = bMLMConfigurationFile,
    scenarioList = scenarioList,
    dataObserved = dataObserved,
    seed = 42
  )

  dtList2 <- .createDtList(
    projectConfiguration = projectConfiguration,
    bMLMConfigurationFile = bMLMConfigurationFile,
    scenarioList = scenarioList,
    dataObserved = dataObserved,
    seed = 42
  )

  # Results should be identical
  expect_equal(nrow(dtList1$prior), nrow(dtList2$prior))
  expect_equal(nrow(dtList1$startValues), nrow(dtList2$startValues))
  if (nrow(dtList1$startValues) > 0 && nrow(dtList2$startValues) > 0) {
    expect_equal(
      dtList1$startValues$startValue,
      dtList2$startValues$startValue,
      tolerance = 1e-10
    )
  }
})

test_that("Full workflow with JSON snapshot and loadListsForRun", {

  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC2e",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 2
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  scenarioList <- testProj$scenarioList

  tmpdir <- tempdir()

  bMLMConfigurationFile <- file.path(
    projectConfiguration$configurationsFolder,
    "BMLMConfiguration.xlsx"
  )

  # Create dtList
  dtList <- .createDtList(
    projectConfiguration = projectConfiguration,
    bMLMConfigurationFile = bMLMConfigurationFile,
    scenarioList = scenarioList,
    dataObserved = dataObserved,
    seed = 123
  )

  # Convert to JSON structure (simulating what .saveInitialConfigAsJson does)
  configStructure <- list()
  for (name in names(dtList)) {
    df <- dtList[[name]]
    configStructure[[name]] <- list(
      column_names = names(df),
      rows = lapply(1:nrow(df), function(i) as.list(as.character(df[i, ])))
    )
  }

  # Save to JSON (single source of truth)
  jsonPath <- file.path(tmpdir, BMLM_INITIAL_CONFIG_FILENAME)
  jsonContent <- jsonlite::toJSON(configStructure, pretty = TRUE, auto_unbox = TRUE)
  writeLines(jsonContent, jsonPath)

  # Verify JSON file created
  expect_true(file.exists(jsonPath))

  # Load from JSON (the new approach)
  dtListLoaded <- loadListsForRun(tmpdir, "test_run")

  # Verify loaded data matches original structure
  expect_equal(nrow(dtListLoaded$data), nrow(dtList$data))
  expect_equal(nrow(dtListLoaded$prior), nrow(dtList$prior))
  expect_equal(nrow(dtListLoaded$startValues), nrow(dtList$startValues))
  expect_equal(nrow(dtListLoaded$mappedPaths), nrow(dtList$mappedPaths))

  # Verify columns added
  expect_true("parameter" %in% names(dtListLoaded$prior))
  expect_true("individualId" %in% names(dtListLoaded$startValues))

  # Cleanup
  unlink(jsonPath)
})
