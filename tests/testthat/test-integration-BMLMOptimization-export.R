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

  # Test that function completes without error
  expect_no_error(
    myRun$exportIndividualValuesToConfigTable(
      projectConfiguration = testProj$projectConfiguration
    )
  )

  # Verify that the Excel file was updated with NEW sheets (renamed individuals)
  wb <- openxlsx::loadWorkbook(testProj$projectConfiguration$individualsFile)

  # Check that new sheets with <IndividualId>_<runName> were created
  expectedSheetNames <- paste0(individualIds, "_", myRun$runName)
  expect_true(all(expectedSheetNames %in% wb$sheet_names))

  # Verify that optimized values are in the new sheets
  dt <- xlsxReadData(wb, sheetName = expectedSheetNames[1])
  expect_equal(
    nrow(dt),
    unique(myRun$dtList$startValues[, .N, by = individualId]$N)
  )

  # Verifiy individuals were added to biometrics
  dt <- xlsxReadData(wb, sheetName = "IndividualBiometrics")

  expect_contains(dt$individualId, expectedSheetNames)
})

test_that("exportFinalValuesToBMLConfigTable saves correctly", {
  # Test that function completes without error
  expect_no_error(
    myRun$exportFinalValuesToBMLConfigTable(
      projectConfiguration = testProj$projectConfiguration
    )
  )

  # Read the saved data and verify structure
  wb <- openxlsx::loadWorkbook(
    testProj$projectConfiguration$addOns$bMLMConfigurationFile
  )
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

test_that("exportResultAsPopulation exports correctly", {
  # Test that function completes without error
  expect_no_error(
    myRun$exportResultAsPopulation(
      projectConfiguration = testProj$projectConfiguration,
      addAsNewScenarios = FALSE,
      overwrite = TRUE
    )
  )

  # Verify that population CSV files were created
  populationFiles <- list.files(
    testProj$projectConfiguration$populationsFolder,
    pattern = ".*_testRun\\.csv$",
    full.names = TRUE
  )
  expect_gt(length(populationFiles), 0)

  dtPop <- fread(populationFiles[1])

  expect_all_true(myRun$dtList$mappedPaths$linkedParameters %in% names(dtPop))

  dtStartValues <- myRun$getCurrentConfigTable(
    projectConfiguration = testProj$projectConfiguration,
    sheetName = 'IndividualStartValues'
  ) |>
    merge(myRun$dtList$mappedPaths, by = "name")

  testParameter <- tail(myRun$dtList$mappedPaths$linkedParameters, 1)

  tmp <- merge(
    dtStartValues[
      linkedParameters == testParameter,
      c('individualId', "finalValue")
    ],
    dtPop[, c("ObservedIndividualId", testParameter), with = FALSE],
    by.x = "individualId",
    by.y = "ObservedIndividualId"
  )

  # Compare with tolerance for rounding differences
  expect_equal(
    tmp$finalValue,
    tmp[[testParameter]],
    tolerance = 1e-5,
    label = "Final values should match exported population values"
  )
})
