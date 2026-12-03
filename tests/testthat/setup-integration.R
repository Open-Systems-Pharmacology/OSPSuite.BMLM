# Setup for INTEGRATION TESTS (time-consuming, skipped by default)
# This file is sourced only when running integration tests
# Set environment variable RUN_INTEGRATION_TESTS=true to execute these tests

# Only load integration helpers if the environment variable is set
if (isTRUE(as.logical(Sys.getenv("RUN_INTEGRATION_TESTS", "FALSE")))) {
  # Load integration test helpers
  # Use basename for sourcing from same directory (testthat convention)
  source("helpers-integration.R")

  # Create BMLM test project with default configuration
  # Parameters can be customized:
  #   - analysisSubfolderName: Subfolder for analysis (default: "UC1")
  #   - scenarioNames: Scenario names to create (default: c("BMLM_iv", "BMLM_po"))
  testProject <- createBMLMTestProject(
    analysisSubfolderName = "UC1",
    scenarioNames = c("BMLM_iv", "BMLM_po")
  )

  # Extract project components for use in tests
  projectConfiguration <- testProject$projectConfiguration
  dataObserved <- testProject$dataObserved
  scenarioList <- testProject$scenarioList
}
