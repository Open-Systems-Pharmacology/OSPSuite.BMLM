# Helper function to mark and skip integration tests
#
# Use this in your test files to conditionally skip integration tests

skip_if_no_integration_setup <- function() {
  if (!isTRUE(as.logical(Sys.getenv("RUN_INTEGRATION_TESTS", "FALSE")))) {
    skip(paste(
      "Integration test setup not available.",
      "Set RUN_INTEGRATION_TESTS=true to run."
    ))
  }
}

# Check if test data is available
is_integration_setup_available <- function() {
  isTRUE(as.logical(Sys.getenv("RUN_INTEGRATION_TESTS", "FALSE"))) &&
    exists("projectConfiguration") &&
    exists("scenarioList") &&
    exists("dataObserved")
}

# Helper functions for unit tests
# Provides lightweight test data and utilities that don't require TestProjectBuilder

# Create minimal mock projectConfiguration for unit tests
createMockProjectConfiguration <- function() {
  mockConfig <- list(
    projectName = "testProject",
    projectFolder = tempdir(),
    modelFolder = file.path(tempdir(), "models"),
    dataFolder = file.path(tempdir(), "data"),
    addOns = list(
      bMLMConfigurationFile = file.path(tempdir(), "BMLMConfiguration.xlsx")
    ),
    plotsFile = file.path(tempdir(), "Plots.xlsx")
  )

  # Create directories if they don't exist
  dir.create(mockConfig$modelFolder, showWarnings = FALSE)
  dir.create(mockConfig$dataFolder, showWarnings = FALSE)

  return(mockConfig)
}

# Create minimal mock dataObserved for unit tests
createMockDataObserved <- function() {
  data.table(
    id = 1:10,
    time = rep(c(0.5, 1, 2, 4, 8), 2),
    concentration = rnorm(10, 50, 10),
    unit = "ng/mL"
  )
}

# Create minimal mock scenarioList for unit tests
createMockScenarioList <- function() {
  list(
    testScenario = list(
      name = "testScenario",
      population = "testPopulation",
      outputPath = "Plasma"
    )
  )
}

# Create minimal mock BMLMOptimization for unit tests
createMockBMLMOptimization <- function(projectConfiguration = NULL,
                                       dataObserved = NULL,
                                       scenarioList = NULL) {
  if (is.null(projectConfiguration)) {
    projectConfiguration <- createMockProjectConfiguration()
  }
  if (is.null(dataObserved)) {
    dataObserved <- createMockDataObserved()
  }
  if (is.null(scenarioList)) {
    scenarioList <- createMockScenarioList()
  }

  list(
    projectConfiguration = projectConfiguration,
    dataObserved = dataObserved,
    scenarioList = scenarioList,
    runName = "testRun"
  )
}
