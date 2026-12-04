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
