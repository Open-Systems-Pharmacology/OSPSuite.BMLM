# Main test setup - applies to all test files
#
# Unit tests run by default and don't require heavy dependencies
# Integration tests require RUN_INTEGRATION_TESTS=true environment variable

tryCatch(
  {
    theme_set(theme_osp())
    theme_update(legend.position = "top")
  },
  error = function(e) {
    # Ignore errors if ggplot2 theme functions are not available
  }
)

# Note: Integration test is setup-integration.R
# This allows faster unit test execution without loading heavy dependencies
