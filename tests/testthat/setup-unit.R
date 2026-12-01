# Setup for UNIT TESTS (fast, run by default)
# This file is sourced for all unit tests

oldOspSuitePlotDefaults <- ospsuite.plots::setDefaults()
theme_update(legend.position = "top")
options(OSPSuite.RF.skipFailingPlots = FALSE)

withr::defer(ospsuite.plots::resetDefaults(oldOspSuitePlotDefaults), teardown_env())
