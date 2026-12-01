# Main test setup - applies to all test files
#
# Unit tests run by default and don't require heavy dependencies
# Integration tests require RUN_INTEGRATION_TESTS=true environment variable

oldOspSuitePlotDefaults <- ospsuite.plots::setDefaults() # Set default plotting parameters
theme_update(legend.position = "top") # Update theme for legend position
options(OSPSuite.RF.skipFailingPlots = FALSE)

withr::defer(
  ospsuite.plots::resetDefaults(oldOspSuitePlotDefaults),
  teardown_env()
)

# Note: Integration test is setup-integration.R
# This allows faster unit test execution without loading heavy dependencies
