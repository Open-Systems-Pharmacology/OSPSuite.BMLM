# Integration tests for addBMLMPConfiguration --------------

test_that("addBMLMPConfiguration adds BMLM configuration to project", {
  skip_on_cran()
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1a",
    loadData = FALSE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration
  snapshotFile <- file.path(projectConfiguration$modelFolder, "PI_UC1.json")
  expect_true(file.exists(snapshotFile))

  projectConfiguration <- addBMLMPConfiguration(
    projectConfiguration,
    snapshotFile = snapshotFile,
    nameOfParameterIdentification = "UC1",
    overwrite = FALSE
  )

  expect_contains(class(projectConfiguration), "ProjectConfigurationRF")
  expect_true("bMLMConfigurationFile" %in% names(projectConfiguration$addOns))
  expect_true(grepl(
    "BMLMConfiguration_UC1",
    projectConfiguration$addOns$bMLMConfigurationFile
  ))

  bmlmConfigFile <- projectConfiguration$addOns$bMLMConfigurationFile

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

  # check if BMLM version was stamped into configuration
  wb <- openxlsx::loadWorkbook(bmlmConfigFile)
  targetSheet <- if ("addons" %in% wb$sheet_names) "addons" else wb$sheet_names[1]
  dtConfig <- xlsxReadData(wb = wb, sheetName = targetSheet)
  expect_true(BMLM_VERSION_PROPERTY %in% dtConfig$property)
  expect_true(nrow(dtConfig[property == BMLM_VERSION_PROPERTY]) == 1)
})

test_that("addBMLMPConfiguration fails for invalid inputs", {
  skip_on_cran()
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
  skip_on_cran()
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1c",
    loadData = FALSE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration

  projectConfiguration <- addBMLMPConfiguration(
    projectConfiguration,
    snapshotFile = NULL,
    nameOfParameterIdentification = "TestParam",
    overwrite = FALSE
  )

  bmlmConfigFile <- file.path(
    projectConfiguration$configurationsFolder,
    "BMLMConfiguration_TestParam.xlsx"
  )
  expect_true(file.exists(bmlmConfigFile))
})

test_that("addBMLMPConfiguration with overwrite=FALSE preserves data", {
  skip_on_cran()
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1d",
    loadData = FALSE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration
  snapshotFile <- file.path(projectConfiguration$modelFolder, "PI_UC1.json")

  projectConfiguration <- addBMLMPConfiguration(
    projectConfiguration,
    snapshotFile = snapshotFile,
    nameOfParameterIdentification = "UC1",
    overwrite = FALSE
  )

  bmlmConfigFile <- projectConfiguration$addOns$bMLMConfigurationFile
  dt1 <- xlsxReadData(wb = bmlmConfigFile, sheetName = "ParameterDefinition")
  rowCount1 <- nrow(dt1)

  expect_warning(
    projectConfiguration <- addBMLMPConfiguration(
      projectConfiguration,
      snapshotFile = NULL,
      nameOfParameterIdentification = "UC1",
      overwrite = FALSE
    )
  )

  dt2 <- xlsxReadData(wb = bmlmConfigFile, sheetName = "ParameterDefinition")
  rowCount2 <- nrow(dt2)

  expect_equal(rowCount1, rowCount2)
})

# configurePriors tests ------------------

test_that("configurePriors loads and populates prior data", {
  skip_on_cran()
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1e",
    loadData = TRUE,
    createScenarios = FALSE,
    configStatus = 1
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved

  expect_silent(
    configurePriors(
      projectConfiguration = projectConfiguration,
      dataObserved = dataObserved,
      overwrite = FALSE
    )
  )

  bmlmConfigFile <- projectConfiguration$addOns$bMLMConfigurationFile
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
  skip_on_cran()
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
  skip_on_cran()
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC1g",
    loadData = TRUE,
    createScenarios = FALSE
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  snapshotFile <- file.path(projectConfiguration$modelFolder, "PI_UC1.json")

  projectConfiguration <- addBMLMPConfiguration(
    projectConfiguration,
    snapshotFile = snapshotFile,
    nameOfParameterIdentification = "UC1",
    overwrite = FALSE
  )

  configFile <- projectConfiguration$addOns$bMLMConfigurationFile
  invisible(file.remove(configFile))

  expect_error(
    configurePriors(
      projectConfiguration = projectConfiguration,
      dataObserved = dataObserved,
      overwrite = FALSE
    ),
    "File does not exist"
  )
})
