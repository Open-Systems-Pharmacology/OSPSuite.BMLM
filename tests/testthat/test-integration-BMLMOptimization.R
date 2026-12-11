# - Run with: RUN_INTEGRATION_TESTS=true
#
# Skip by default to keep unit test suite fast

skip_if_not(nzchar(Sys.getenv("RUN_INTEGRATION_TESTS")))
skip_on_cran()

# Test setup -------------------------------------------------------------------

test_that("initialisation create a valid object with a valid ouputfolder", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC4a",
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

  # Verify runName returns correct value
  expect_equal(myRun$runName, "myRun")

  # Verify that attempting to set runName directly fails (read-only)
  expect_error(myRun$runName <- "newName")

  # Verify directory was created during initialization
  expect_true(dir.exists(myRun$outputDir))

  # Verify that attempting to set outputDir directly fails (read-only)
  newDir <- file.path(tempdir(), "newOutputDir")
  expect_error(myRun$outputDir <- newDir)

  # Verify status.RDS exists (run is valid/can be reloaded)
  expect_true(file.exists(file.path(myRun$outputDir, "status.RDS")))

  # Verify JSON config file was created
  expect_true(file.exists(file.path(
    myRun$outputDir,
    BMLM_INITIAL_CONFIG_FILENAME
  )))

  # Reload the same run
  expect_warning(
    myRun2 <- BMLMOptimization$new(
      projectConfiguration = projectConfiguration,
      runName = "myRun",
      scenarioList = scenarioList,
      dataObserved = dataObserved
    ),
    "BMLMConfiguration file ignored"
  )

  # Verify both have same output directory
  expect_equal(myRun$outputDir, myRun2$outputDir)

  # Verify status property is accessible (read-only)
  expect_equal(myRun$status, "initialized")
  expect_error(myRun$status <- "running")

  # Verify initialization log was created
  expect_true(file.exists(file.path(myRun$outputDir, "log.txt")))

  # Verify JSON config file was saved with all required data
  jsonConfigFile <- file.path(myRun$outputDir, BMLM_INITIAL_CONFIG_FILENAME)
  expect_true(file.exists(jsonConfigFile))

  # Verify JSON file contains valid configuration
  jsonContent <- jsonlite::read_json(jsonConfigFile)
  expect_true("Prior" %in% names(jsonContent))
  expect_true("IndividualStartValues" %in% names(jsonContent))
  expect_true("ParameterMappedPaths" %in% names(jsonContent))

  #Verify data file was created
  dataFile <- file.path(myRun$outputDir, "data.csv")
  expect_true(file.exists(dataFile))
  dtData <- fread(dataFile)
  expect_equal(nrow(dataObserved), nrow(dtData))

  # print method works without errors and displays all relevant information
  expect_no_error(
    output <- utils::capture.output(myRun$print())
  )

  # Verify print output contains expected information
  output_text <- paste(output, collapse = " ")
  expect_true(
    any(grepl(myRun$runName, output, fixed = TRUE)),
    label = "Print output should contain run name"
  )
  expect_true(
    any(grepl("Status", output, fixed = TRUE)),
    label = "Print output should contain Status field"
  )
  expect_true(
    any(grepl("OutputDirectory", output, fixed = TRUE)),
    label = "Print output should contain OutputDirectory field"
  )

  expect_no_error(myRun$openLogFile())

  #creates BMLM_VERSION.yaml on initialization
  versionFile <- file.path(myRun$outputDir, "BMLM_VERSION.yaml")
  expect_true(file.exists(versionFile))

  # Verify version file has correct structure
  content <- readLines(versionFile)
  expect_true(any(grepl("version:", content)))
  expect_true(any(grepl("package: ospsuite.bmlm", content)))
  expect_true(any(grepl("release:", content)))
  expect_true(any(grepl("timestamp:", content)))
  expect_true(any(grepl("branch:", content)))
})

test_that("initialize validates required configuration", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC4b",
    loadData = TRUE,
    createScenarios = TRUE,
    configStatus = 0
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved
  scenarioList <- testProj$scenarioList

  # Should stop if BMLM configuration is missing
  expect_error(
    BMLMOptimization$new(
      projectConfiguration = projectConfiguration,
      runName = "testRun",
      scenarioList = scenarioList,
      dataObserved = dataObserved
    ),
    "Expected configuration file"
  )
})

test_that("initialize rejects Individual and random population scenario types", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC4c",
    loadData = TRUE,
    createScenarios = FALSE,
    configStatus = 2
  )
  projectConfiguration <- testProj$projectConfiguration
  dataObserved <- testProj$dataObserved

  invalidScenarios <- c(
    'one_individual',
    'random_population_po',
    'virtual_twin_population'
  )

  invisible(file.copy(
    from = system.file(
      "extdata",
      "Tutorial",
      "adults.csv",
      package = "ospsuite.reportingframework"
    ),
    to = file.path(
      projectConfiguration$populationsFolder,
      "random_population.csv"
    ),
    overwrite = TRUE
  ))

  scenarioList <- ospsuite.reportingframework::createScenariosWrapped(
    projectConfiguration = projectConfiguration,
    scenarioNames = invalidScenarios
  )

  # individual scenario fails
  expect_error(
    BMLMOptimization$new(
      projectConfiguration = projectConfiguration,
      runName = "testRunInd",
      scenarioList = scenarioList['one_individual'],
      dataObserved = dataObserved
    ),
    "virtual twin populations"
  )

  # random scenario fails
  expect_error(
    BMLMOptimization$new(
      projectConfiguration = projectConfiguration,
      runName = "testRunPop",
      scenarioList = scenarioList['random_population_po'],
      dataObserved = dataObserved
    ),
    "virtual twin populations"
  )

  # scenario which i not configures failed
  expect_error(
    BMLMOptimization$new(
      projectConfiguration = projectConfiguration,
      runName = "testRunNonConfig",
      scenarioList = scenarioList['virtual_twin_population'],
      dataObserved = dataObserved
    ),
    messages$errorScenariosNotDefaultScenario(
      'virtual_twin_population'
    )
  )
})

test_that("detects invalid outputfolder and crashes with recovery instructions", {
  testProj <- createBMLMTestProject(
    analysisSubfolderName = "UC4d",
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

  # Delete all files to make directory corrupt (some files exist but not all mandatory ones)
  allFiles <- list.files(myRun$outputDir, full.names = TRUE)
  unlink(allFiles[!grepl("status.RDS$", allFiles)]) # Keep status.RDS, delete everything else

  # Should now error (not warn)
  expect_error(
    myRun <- BMLMOptimization$new(
      projectConfiguration = projectConfiguration,
      runName = 'myRun',
      scenarioList = scenarioList,
      dataObserved = dataObserved
    ),
    "Output directory is corrupt"
  )
})
