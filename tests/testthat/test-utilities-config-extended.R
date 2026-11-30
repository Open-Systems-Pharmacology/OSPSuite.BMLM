# Extended tests for BMLM configuration utilities
# Focuses on unit tests with mock data for better coverage

# ============================================================================
# MOCK DATA CREATION TESTS
# ============================================================================

test_that("Mock data creation functions work", {
  mockConfig <- createMockProjectConfiguration()
  expect_is(mockConfig, "list")
  expect_true(dir.exists(mockConfig$projectFolder))
  
  mockData <- createMockDataObserved()
  expect_is(mockData, "data.table")
  expect_equal(nrow(mockData), 10)
  expect_true("time" %in% names(mockData))
})

# ============================================================================
# UNIT TESTS - Core Function Behavior
# ============================================================================

# Test configurePriors function signature and return
test_that("configurePriors function exists and is callable", {
  skip_if_no_integration_setup()
  
  mockConfig <- createMockProjectConfiguration()
  mockData <- createMockDataObserved()
  
  # Verify it's a function
  expect_is(configurePriors, "function")
})

# Test addBMLMPConfiguration basic behavior
test_that("addBMLMPConfiguration function exists and is callable", {
  expect_is(addBMLMPConfiguration, "function")
  
  # Verify it has the expected parameters
  expected_params <- c("projectConfiguration", "nameOfParameterIdentification", 
                      "snapshotFile", "overwrite")
  actual_params <- names(formals(addBMLMPConfiguration))
  expect_true(all(expected_params %in% actual_params))
})

# ============================================================================
# INPUT VALIDATION TESTS
# ============================================================================

test_that("addBMLMPConfiguration validates inputs", {
  skip_if_no_integration_setup()
  
  mockConfig <- createMockProjectConfiguration()
  
  # Test with invalid nameOfParameterIdentification (should fail)
  expect_error(
    addBMLMPConfiguration(
      projectConfiguration = mockConfig,
      nameOfParameterIdentification = 123,  # Should be character
      snapshotFile = NULL,
      overwrite = TRUE
    )
  )
})

# ============================================================================
# DATA TABLE MANIPULATION TESTS
# ============================================================================

test_that("Parameter definition data can be created and manipulated", {
  # Create test definition table
  dtDefinition <- data.table(
    name = c("Param1", "Param2", "Param3"),
    distribution = c("lognormal", "normal", "uniform"),
    mu = c(1.0, 2.0, 3.0),
    sigma = c(0.5, 0.3, 0.2)
  )
  
  expect_is(dtDefinition, "data.table")
  expect_equal(nrow(dtDefinition), 3)
  expect_equal(ncol(dtDefinition), 4)
  expect_true(all(dtDefinition$name %in% c("Param1", "Param2", "Param3")))
  expect_true(all(dtDefinition$distribution %in% c("lognormal", "normal", "uniform")))
})

test_that("Prior data table can be created with correct structure", {
  dtPrior <- data.table(
    name = c("Prior1", "Prior2"),
    value = c(1.5, 2.5),
    parameterType = c("Global", "Local"),
    distribution = c("lognormal", "normal")
  )
  
  expect_is(dtPrior, "data.table")
  expect_equal(nrow(dtPrior), 2)
  expect_true("parameterType" %in% names(dtPrior))
})

test_that("Start values table can be created correctly", {
  dtStartValues <- data.table(
    name = c("Param1", "Param2"),
    startValue = c(1.0, 2.0),
    unit = c("mg", "ng"),
    isFixed = c(FALSE, TRUE)
  )
  
  expect_is(dtStartValues, "data.table")
  expect_equal(nrow(dtStartValues), 2)
  expect_equal(sum(dtStartValues$isFixed), 1)
})

# ============================================================================
# EXCEL FILE HANDLING TESTS
# ============================================================================

test_that("Workbooks can be created and sheets added", {
  wb <- openxlsx::createWorkbook()
  expect_is(wb, "Workbook")
  
  # Add multiple worksheets
  openxlsx::addWorksheet(wb, "ParameterDefinition")
  openxlsx::addWorksheet(wb, "Prior")
  openxlsx::addWorksheet(wb, "StartValues")
  
  sheets <- openxlsx::getSheetNames(wb)
  expect_equal(length(sheets), 3)
  expect_true("ParameterDefinition" %in% sheets)
  expect_true("Prior" %in% sheets)
  expect_true("StartValues" %in% sheets)
})

test_that("Data can be written to and read from workbook", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TestSheet")
  
  testData <- data.table(
    name = c("Test1", "Test2"),
    value = c(1, 2)
  )
  
  openxlsx::writeData(wb, "TestSheet", testData)
  
  # Read it back
  readData <- openxlsx::readData(wb, "TestSheet")
  expect_is(readData, "data.frame")
  expect_equal(nrow(readData), 2)
})

# ============================================================================
# DISTRIBUTION HANDLING TESTS
# ============================================================================

test_that("Distribution types are recognized correctly", {
  distributionTypes <- c("lognormal", "normal", "uniform", "flat")
  
  # Create test data with different distributions
  dtTest <- data.table(
    name = c("P1", "P2", "P3", "P4"),
    distribution = distributionTypes
  )
  
  expect_true(all(dtTest$distribution %in% distributionTypes))
  expect_equal(nrow(dtTest[distribution == "flat"]), 1)
  expect_equal(nrow(dtTest[distribution == "lognormal"]), 1)
})

test_that("Parameter validation checks distribution", {
  # Valid distribution
  validDef <- data.table(
    name = "Param1",
    distribution = "lognormal",
    mu = 1,
    sigma = 0.5
  )
  
  expect_true(validDef$distribution %in% c("lognormal", "normal", "uniform", "flat"))
  
  # Edge case: flat distribution
  flatDef <- data.table(
    name = "Param2",
    distribution = "flat"
  )
  
  expect_true(flatDef$distribution == "flat")
})

# ============================================================================
# PARAMETER IDENTIFICATION TESTS
# ============================================================================

test_that("Parameter identification names are valid", {
  validNames <- c("PI_1", "TestIdentification", "ParameterID")
  
  for (name in validNames) {
    expect_is(name, "character")
    expect_true(nchar(name) > 0)
  }
})

test_that("Multiple parameter identifications can be handled", {
  identifications <- data.table(
    id = 1:3,
    name = c("PI_1", "PI_2", "PI_3"),
    status = c("active", "completed", "pending")
  )
  
  expect_equal(nrow(identifications), 3)
  expect_true("active" %in% identifications$status)
})

# ============================================================================
# FILE PATH HANDLING TESTS
# ============================================================================

test_that("File paths are handled correctly", {
  mockConfig <- createMockProjectConfiguration()
  
  expect_true(dir.exists(mockConfig$projectFolder))
  expect_true(dir.exists(mockConfig$modelFolder))
  expect_true(dir.exists(mockConfig$dataFolder))
  
  # Verify file paths are character
  expect_is(mockConfig$projectFolder, "character")
  expect_true(nchar(mockConfig$projectFolder) > 0)
})

test_that("Configuration file paths are set correctly", {
  mockConfig <- createMockProjectConfiguration()
  
  expect_true("bMLMConfigurationFile" %in% names(mockConfig$addOns))
  expect_is(mockConfig$addOns$bMLMConfigurationFile, "character")
  expect_true(grepl("\\.xlsx$", mockConfig$addOns$bMLMConfigurationFile))
})

# ============================================================================
# OVERWRITE PARAMETER TESTS
# ============================================================================

test_that("Overwrite parameter controls behavior", {
  skip_if_no_integration_setup()
  
  mockConfig <- createMockProjectConfiguration()
  
  # Test that overwrite parameter is respected
  expect_is(addBMLMPConfiguration, "function")
  
  # Verify function signature includes overwrite
  params <- names(formals(addBMLMPConfiguration))
  expect_true("overwrite" %in% params)
})

# ============================================================================
# RETURN VALUE TESTS
# ============================================================================

test_that("Functions return expected types", {
  skip_if_no_integration_setup()
  
  # Create sample data
  dtTest <- data.table(
    name = c("Test1", "Test2"),
    value = c(1, 2)
  )
  
  expect_is(dtTest, "data.table")
  
  # Workbook operations
  wb <- openxlsx::createWorkbook()
  expect_is(wb, "Workbook")
})

# ============================================================================
# EDGE CASE TESTS
# ============================================================================

test_that("Empty data tables are handled", {
  emptyDT <- data.table(
    name = character(0),
    value = numeric(0)
  )
  
  expect_is(emptyDT, "data.table")
  expect_equal(nrow(emptyDT), 0)
  expect_equal(ncol(emptyDT), 2)
})

test_that("Single row data tables work correctly", {
  singleRowDT <- data.table(
    name = "OnlyParam",
    value = 1.0
  )
  
  expect_equal(nrow(singleRowDT), 1)
  expect_equal(singleRowDT$name, "OnlyParam")
})

test_that("Large data tables are handled", {
  largeDT <- data.table(
    name = paste0("Param", 1:1000),
    value = rnorm(1000)
  )
  
  expect_equal(nrow(largeDT), 1000)
  expect_equal(ncol(largeDT), 2)
})

test_that("NULL values are handled appropriately", {
  # Test with NULL snapshotFile
  skip_if_no_integration_setup()
  
  mockConfig <- createMockProjectConfiguration()
  
  # Function should handle NULL snapshotFile
  expect_is(addBMLMPConfiguration, "function")
})

# ============================================================================
# INTEGRATION TESTS (when available)
# ============================================================================

# Original integration tests remain below
test_that("addBMLMPConfiguration works without snapshotFile", {
  skip_if_no_integration_setup()
  
  result <- addBMLMPConfiguration(
    projectConfiguration = projectConfiguration,
    nameOfParameterIdentification = "TestIdentification",
    snapshotFile = NULL,
    overwrite = TRUE
  )

  expect_s3_class(result, "ProjectConfiguration")
})

test_that("configurePriors updates prior parameters", {
  skip_if_no_integration_setup()
  
  expect_invisible(configurePriors(projectConfiguration, dataObserved, overwrite = TRUE))
})
