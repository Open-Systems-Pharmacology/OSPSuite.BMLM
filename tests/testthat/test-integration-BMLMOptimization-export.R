# - Run with: RUN_INTEGRATION_TESTS=true
#
# Skip by default to keep unit test suite fast

skip_if_not(nzchar(Sys.getenv("RUN_INTEGRATION_TESTS")))
skip_on_cran()

# Setup BMLMOptimization object once for all tests
testProj <- createBMLMTestProject(
  analysisSubfolderName = "UC6a",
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


test_that("exportIndividualValuesToConfigTable exports correctly", {
  individualIds <- unique(myRun$dtList$startValues$individualId)
  originalIndividualsFile <- testProj$projectConfiguration$individualsFile

  # Test that function returns new file path
  newIndividualsFile <- myRun$exportIndividualValuesToConfigTable(
    projectConfiguration = testProj$projectConfiguration
  )

  # Verify that the new file was created with correct naming
  expect_true(file.exists(newIndividualsFile))
  expect_true(grepl(
    paste0("Individuals_", myRun$runName, ".xlsx"),
    newIndividualsFile
  ))

  # Verify that original file is unchanged
  expect_true(file.exists(originalIndividualsFile))

  # Open the new individuals file
  wb <- openxlsx::loadWorkbook(newIndividualsFile)

  # Check that sheets with original individual IDs (no suffix) exist
  expectedSheetNames <- individualIds
  expect_true(all(expectedSheetNames %in% wb$sheet_names))

  # Verify that optimized values are in the individual sheets
  dt <- xlsxReadData(wb, sheetName = expectedSheetNames[1])
  expect_gt(nrow(dt), 0)

  # Verify individuals were filtered in biometrics sheet
  dtBiometrics <- xlsxReadData(wb, sheetName = "IndividualBiometrics")
  expect_true(all(dtBiometrics$individualId %in% individualIds))

  # Verify VirtualTwinPopulation was filtered and updated with suffix
  if ("VirtualTwinPopulation" %in% wb$sheet_names) {
    dtVirtual <- xlsxReadData(wb, sheetName = "VirtualTwinPopulation")
    expect_true(all(dtVirtual$individualId %in% individualIds))
    if ("populationName" %in% names(dtVirtual)) {
      expect_true(all(grepl(
        paste0("_", myRun$runName, "$"),
        dtVirtual$populationName
      )))
    }
  }

  # Verify export is logged
  logFile <- file.path(myRun$outputDir, "log.txt")
  expect_true(file.exists(logFile))
  logContent <- readLines(logFile)
  expect_true(any(grepl(
    "Export Individual Values to Individuals File",
    logContent
  )))
})

test_that("reconstructBMLMConfiguration saves correctly", {
  expect_true(file.exists(file.path(
    myRun$outputDir,
    BMLM_INITIAL_CONFIG_FILENAME
  )))

  # Test that function completes without error
  expect_no_error(
    myRun$reconstructBMLMConfiguration(
      projectConfiguration = testProj$projectConfiguration,
      filename = "BMLMConfigurationNew.xlsx"
    )
  )

  # Read the saved data and verify structure
  bmlmConfigFile <- file.path(
    testProj$projectConfiguration$configurationsFolder,
    "BMLMConfigurationNew.xlsx"
  )
  expect_true(file.exists(bmlmConfigFile))

  wb <- openxlsx::loadWorkbook(bmlmConfigFile)
  dtPrior <- xlsxReadData(wb, sheetName = "Prior", skipDescriptionRow = TRUE)
  dtStartValues <- xlsxReadData(
    wb,
    sheetName = "IndividualStartValues",
    skipDescriptionRow = TRUE
  )

  expect_true(nrow(dtPrior) > 0)
  expect_true(all(!is.na(dtPrior$finalValue)))
  expect_true(nrow(dtStartValues) > 0)
  expect_true(all(!is.na(dtStartValues$finalValue)))

  # Test that function does not overwrite existing file
  expect_error(
    myRun$reconstructBMLMConfiguration(
      projectConfiguration = testProj$projectConfiguration,
      filename = "BMLMConfigurationNew.xlsx"
    ),
    "File exists"
  )

  # It does overwrite if overwrtite = TRUE
  expect_no_error(
    myRun$reconstructBMLMConfiguration(
      projectConfiguration = testProj$projectConfiguration,
      filename = "BMLMConfigurationNew.xlsx",
      overwrite = TRUE
    )
  )
})

test_that("exportModelParametersToConfigTables exports correctly", {
  sheetName <- "OptimizedParameters"

  # Test that function completes without error
  expect_no_error(
    myRun$exportModelParametersToConfigTables(
      projectConfiguration = testProj$projectConfiguration,
      overwrite = TRUE
    )
  )

  # Verify that the Excel file was updated with new sheet
  wb <- openxlsx::loadWorkbook(
    testProj$projectConfiguration$modelParamsFile
  )
  expectedSheetNames <- paste(myRun$runName, c('global', 'median'), sep = '_')
  expect_contains(wb$sheet_names, expectedSheetNames)

  # Read the exported data and verify structure
  for (sheetName in expectedSheetNames) {
    dtExported <- xlsxReadData(
      wb,
      sheetName = sheetName,
      skipDescriptionRow = TRUE
    )
    expect_true(nrow(dtExported) > 0)
    expect_true(
      all(c("container Path", "parameter Name") %in% names(dtExported))
    )
  }

  wb <- openxlsx::loadWorkbook(
    testProj$projectConfiguration$populationsFile
  )
  sheetName <- myRun$runName
  expect_contains(wb$sheet_names, sheetName)

  # Read the exported data and verify structure
  dtExported <- xlsxReadData(
    wb,
    sheetName = sheetName,
    skipDescriptionRow = TRUE
  )
  expect_true(nrow(dtExported) > 0)
  expect_true(
    all(c("container Path", "parameter Name") %in% names(dtExported))
  )

  # Verify export is logged
  logFile <- file.path(myRun$outputDir, "log.txt")
  expect_true(file.exists(logFile))
  logContent <- readLines(logFile)
  expect_true(any(grepl("Export Model Parameters", logContent)))
})


test_that("exportIndividualResultsToPkml exports PKML files correctly", {
  individualId <- unique(myRun$dtList$startValues$individualId)[1]

  # Test that function completes without error
  expect_no_error(
    myRun$exportIndividualResultsToPkml(
      projectConfiguration = testProj$projectConfiguration,
      individualId = individualId
    )
  )

  exportedFiles <- list.files(
    myRun$outputDir,
    pattern = paste0(individualId, ".pkml$")
  )
  expect_gt(length(exportedFiles), 0)

  expect_no_error(loadSimulation(
    filePath = file.path(myRun$outputDir, exportedFiles[1])
  ))
})
