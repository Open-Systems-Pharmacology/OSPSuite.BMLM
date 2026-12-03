# Helper script to run integration tests as a background job in RStudio
# Usage: rstudioapi::jobRunScript("tools/run_integration_tests.R")

# Check if script is being run from project root
if (!file.exists("DESCRIPTION")) {
  stop("This script must be run from the project root directory (where DESCRIPTION file is located)")
}

# Ensure working directory is project root
project_root <- getwd()
cat("Project root:", project_root, "\n")

# Set environment variables to enable integration tests
Sys.setenv(RUN_INTEGRATION_TESTS = "true")
Sys.setenv(NOT_CRAN = "true")

# Create logs directory if it doesn't exist
logs_dir <- "logs"
if (!dir.exists(logs_dir)) {
  dir.create(logs_dir)
}

# Create output file in logs directory
output_file <- file.path(logs_dir, paste0("integration-tests-", format(Sys.time(), "%Y%m%d-%H%M%S"), ".txt"))

# Open connection and redirect both stdout and stderr to output file
out_conn <- file(output_file, open = "wt")
sink(file = out_conn, append = FALSE, split = FALSE)
sink(file = out_conn, append = FALSE, type = "message", split = FALSE)

cat(paste0(strrep("=", 73), "\n"))
cat("Integration Tests Run -", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(paste0(strrep("=", 73), "\n\n"))

tryCatch({
  # Load all package code
  cat("Loading package...\n")
  devtools::load_all(quiet = TRUE)
  cat("Package loaded successfully.\n\n")

  # Find all integration test files
  test_dir <- "tests/testthat"
  test_files <- list.files(
    path = test_dir,
    pattern = "^test-integration.*\\.R$",
    full.names = TRUE
  )

  if (length(test_files) == 0) {
    cat("No integration test files found.\n")
  } else {
    cat("Found", length(test_files), "integration test file(s):\n")
    cat(paste0("  - ", basename(test_files)), sep = "\n")
    cat("\n")

    # Run tests
    cat("Running integration tests...\n")
    cat(strrep("-", 73), "\n\n")

    # Run each integration test file explicitly instead of using test_dir with pattern
    for (test_file in test_files) {
      testthat::test_file(test_file, reporter = "progress")
    }

    cat("\n", strrep("-", 73), "\n")
    cat("Integration tests completed.\n")
  }
}, error = function(e) {
  cat("\nERROR:", conditionMessage(e), "\n")
  cat("\nTraceback:\n")
  print(traceback())
})

cat("\n")
cat("Output saved to:", output_file, "\n")

# Close sinks
sink()
sink(type = "message")
close(out_conn)

# Print message to console
cat("Integration tests completed. Output saved to:\n", output_file, "\n")
