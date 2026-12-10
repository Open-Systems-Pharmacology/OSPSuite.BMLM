# Integration tests for addBMLMPConfiguration --------------

skip_if_not(nzchar(Sys.getenv("RUN_INTEGRATION_TESTS")))
skip_on_cran()

test_that("addBMLMPConfiguration adds BMLM configuration to project", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1a",
    loadData = FALSE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration
  snapshotFile <- file.path(projectConfiguration$modelFolder, "PI_UC1.json")
  expect_true(file.exists(snapshotFile))

  configFilename <- addBMLMPConfiguration(
    projectConfiguration,
    snapshotFile = snapshotFile,
    nameOfParameterIdentification = "UC1",
    overwrite = FALSE
  )

  expect_type(configFilename, "character")
  bmlmConfigFile <- file.path(
    projectConfiguration$configurationsFolder,
    configFilename
  )
  expect_true(file.exists(bmlmConfigFile))

  sheetNames <- openxlsx::getSheetNames(bmlmConfigFile)

  expectedSheets <- c(
    ParameterDefinition = c(4),
    ParameterMappedPaths = c(5),
    ModelError = c(3)
  )
  for (sheet in names(expectedSheets)) {
    expect_true(sheet %in% sheetNames)
    dt <- xlsxReadData(
      wb = bmlmConfigFile,
      sheetName = sheet,
      skipDescriptionRow = TRUE
    )
    expect_equal(nrow(dt), expectedSheets[[sheet]])
  }

  # check if fixed parameters are transferred
  sheetNames <- openxlsx::getSheetNames(projectConfiguration$modelParamsFile)
  expect_contains(sheetNames, "UC1")
})

test_that("addBMLMPConfiguration fails for invalid inputs", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1b",
    loadData = FALSE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration
  invalidSnapshotFile <- file.path(
    projectConfiguration$modelFolder,
    "nonexistent.json"
  )

  expect_error(
    addBMLMPConfiguration(
      projectConfiguration,
      snapshotFile = invalidSnapshotFile,
      nameOfParameterIdentification = "UC1",
      overwrite = FALSE
    ),
    "snapshotFile"
  )

  snapshotFile <- file.path(projectConfiguration$modelFolder, "PI_UC1.json")

  expect_error(
    addBMLMPConfiguration(
      projectConfiguration,
      snapshotFile = snapshotFile,
      nameOfParameterIdentification = "InvalidPI",
      overwrite = FALSE
    ),
    "nameOfParameterIdentification"
  )
})


test_that("addBMLMPConfiguration without snapshot creates default config", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1c",
    loadData = FALSE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration

  configFilename <- addBMLMPConfiguration(
    projectConfiguration,
    snapshotFile = NULL,
    nameOfParameterIdentification = "TestParam",
    overwrite = FALSE
  )

  bmlmConfigFile <- file.path(
    projectConfiguration$configurationsFolder,
    configFilename
  )
  expect_true(file.exists(bmlmConfigFile))
})

test_that("addBMLMPConfiguration with overwrite=FALSE preserves data", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1d",
    loadData = FALSE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration
  snapshotFile <- file.path(projectConfiguration$modelFolder, "PI_UC1.json")

  configFilename <- addBMLMPConfiguration(
    projectConfiguration,
    snapshotFile = snapshotFile,
    nameOfParameterIdentification = "UC1",
    overwrite = FALSE
  )

  bmlmConfigFile <- file.path(
    projectConfiguration$configurationsFolder,
    configFilename
  )
  dt1 <- xlsxReadData(wb = bmlmConfigFile, sheetName = "ParameterDefinition")
  rowCount1 <- nrow(dt1)

  expect_warning(
    configFilename2 <- addBMLMPConfiguration(
      projectConfiguration,
      snapshotFile = NULL,
      nameOfParameterIdentification = "UC1",
      overwrite = FALSE
    )
  )

  bmlmConfigFile2 <- file.path(
    projectConfiguration$configurationsFolder,
    configFilename2
  )
  dt2 <- xlsxReadData(wb = bmlmConfigFile2, sheetName = "ParameterDefinition")
  rowCount2 <- nrow(dt2)

  expect_equal(rowCount1, rowCount2)
})

# configurePriors tests ------------------

test_that("configurePriors loads and populates prior data", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1e",
    loadData = TRUE,
    createScenarios = FALSE,
    configStatus = 1
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved

  # Get the config file created by test helper
  configFilename <- "BMLMConfiguration_UC1.xlsx"
  bmlmConfigFile <- file.path(
    projectConfiguration$configurationsFolder,
    configFilename
  )

  expect_silent(
    configurePriors(
      projectConfiguration = projectConfiguration,
      dataObserved = dataObserved,
      bMLMConfigFile = bmlmConfigFile,
      overwrite = FALSE
    )
  )

  dtPrior <- xlsxReadData(
    wb = bmlmConfigFile,
    sheetName = "Prior",
    skipDescriptionRow = TRUE
  )
  expect_gt(nrow(dtPrior), 1)
  expect_true("name" %in% names(dtPrior))
  expect_contains(
    unique(dtPrior$valueMode),
    c(
      "global",
      "hyperParameter",
      "outputError"
    )
  )

  dtStartValues <- xlsxReadData(
    wb = bmlmConfigFile,
    sheetName = "IndividualStartValues",
    skipDescriptionRow = TRUE
  )
  expect_gt(nrow(dtStartValues), 1)
  expect_true("name" %in% names(dtStartValues))
  expect_true("individualId" %in% names(dtStartValues))

  if (nrow(dtPrior) > 1) {
    modelErrorParams <- dtPrior[grepl("^sigma_", name)]
    expect_gt(nrow(modelErrorParams), 0)
  }
})

test_that("configurePriors gives meaningful error when config file not set", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1f",
    loadData = TRUE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved

  expect_error(
    configurePriors(
      projectConfiguration = projectConfiguration,
      dataObserved = dataObserved,
      overwrite = FALSE
    ),
    "BMLM configuration file not set"
  )
})

test_that("configurePriors gives meaningful error when config file doesn't exist", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1g",
    loadData = TRUE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  snapshotFile <- file.path(projectConfiguration$modelFolder, "PI_UC1.json")

  configFilename <- addBMLMPConfiguration(
    projectConfiguration,
    snapshotFile = snapshotFile,
    nameOfParameterIdentification = "UC1",
    overwrite = FALSE
  )

  configFile <- file.path(
    projectConfiguration$configurationsFolder,
    configFilename
  )
  invisible(file.remove(configFile))

  expect_error(
    configurePriors(
      projectConfiguration = projectConfiguration,
      dataObserved = dataObserved,
      bMLMConfigFile = configFile,
      overwrite = FALSE
    ),
    "File does not exist"
  )
})

# copyVariabilitySheet tests ------------------

test_that("copyVariabilitySheet creates Template_Variability sheet", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1h",
    loadData = FALSE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration

  expect_silent(
    copyVariabilitySheet(projectConfiguration)
  )

  sheetNames <- openxlsx::getSheetNames(projectConfiguration$populationsFile)
  expect_contains(sheetNames, "Template_Variability")

  expect_silent(
    copyVariabilitySheet(projectConfiguration, "CustomVariabilityTemplate")
  )

  sheetNames <- openxlsx::getSheetNames(projectConfiguration$populationsFile)
  expect_contains(sheetNames, "CustomVariabilityTemplate")

  # do not add an existing sheet
  expect_error(
    copyVariabilitySheet(projectConfiguration, "CustomVariabilityTemplate")
  )
})

# resetOutputDirectory tests ------------------

test_that("resetOutputDirectory archives and clears optimization results", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1j",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 2
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  scenarioList <- testProj$scenarioList

  myRun <- BMLMOptimization$new(
    projectConfiguration = projectConfiguration,
    runName = "testReset",
    scenarioList = scenarioList,
    dataObserved = dataObserved
  )

  outputDir <- myRun$outputDir

  # Create dummy optimization files
  writeLines("test", file.path(outputDir, "result.RDS"))
  writeLines("test", file.path(outputDir, "bestOptimStatus.RDS"))
  writeLines("test", file.path(outputDir, "convergence.csv"))

  expect_true(file.exists(file.path(outputDir, "result.RDS")))

  # Reset the directory (skip dialogue for testing)
  resetOutputDirectory(
    projectConfiguration = projectConfiguration,
    runName = "testReset",
    skipDialogue = TRUE
  )

  # Check that files are archived
  archiveDirs <- list.dirs(outputDir, recursive = FALSE)
  archiveExists <- any(grepl("archive_reset_", archiveDirs))
  expect_true(archiveExists)

  # Check that files are removed from main directory
  expect_false(file.exists(file.path(outputDir, "result.RDS")))
  expect_false(file.exists(file.path(outputDir, "bestOptimStatus.RDS")))
  expect_false(file.exists(file.path(outputDir, "convergence.csv")))

  expect_no_warning(myRun <- BMLMOptimization$new(
    projectConfiguration = projectConfiguration,
    runName = "testReset",
    scenarioList = scenarioList,
    dataObserved = dataObserved
  ))

  expect_warning(myRun <- BMLMOptimization$new(
    projectConfiguration = projectConfiguration,
    runName = "testReset",
    scenarioList = scenarioList,
    dataObserved = dataObserved
  ))

})
