# Unit tests for utilities-dataPreparation.R

# Test setup helpers -------------------------------------------------------

create_test_data_observed <- function() {
  data.table::data.table(
    group = c("Group1", "Group1", "Group2"),
    outputPathId = c("output1", "output1", "output2"),
    yValues = c(1.0, 2.0, 3.0),
    yUnit = c("mg/L", "mg/L", "ng/mL"),
    xValues = c(1, 2, 3),
    xUnit = "h",
    individualId = c("ind1", "ind2", "ind3"),
    dataClass = "Individual"
  )
}

create_test_data_groups <- function() {
  data.table::data.table(
    group = c("Group1", "Group2"),
    defaultScenario = c("Scenario1", "Scenario2")
  )
}

create_test_outputs <- function() {
  data.table::data.table(
    outputPathId = c("output1", "output2"),
    outputPath = c("Organism|Output1", "Organism|Output2"),
    displayUnit = c("mg/L", "ng/mL")
  )
}

# Tests for .checkDuplicates -----------------------------------------------

test_that(".checkDuplicates detects duplicate rows", {
  dt <- data.table::data.table(
    name = c("param1", "param1", "param2"),
    value = c(1, 2, 3)
  )

  expect_error(
    .checkDuplicates(dt, "name", "TestSheet"),
    "param1"
  )
})

test_that(".checkDuplicates passes for no duplicates", {
  dt <- data.table::data.table(
    name = c("param1", "param2", "param3"),
    value = c(1, 2, 3)
  )

  expect_invisible(
    .checkDuplicates(dt, "name", "TestSheet")
  )
})

test_that(".checkDuplicates detects duplicates across multiple columns", {
  dt <- data.table::data.table(
    name = c("param1", "param1", "param2"),
    cov = c("A", "A", "B"),
    value = c(1, 2, 3)
  )

  expect_error(
    .checkDuplicates(dt, c("name", "cov"), "TestSheet")
  )
})

# Tests for .checkMinMaxValues ----------------------------------------------

test_that(".checkMinMaxValues rejects values outside bounds", {
  dt <- data.table::data.table(
    name = "param1",
    startValue = 10,
    minValue = 1,
    maxValue = 5
  )

  expect_error(
    .checkMinMaxValues(dt),
    messages$errorValuesNotSatisfyCondition()
  )
})

test_that(".checkMinMaxValues accepts values within bounds", {
  dt <- data.table::data.table(
    name = "param1",
    startValue = 3,
    minValue = 1,
    maxValue = 5,
    scaling = "linear"
  )

  result <- .checkMinMaxValues(dt)
  expect_equal(nrow(result), 1)
  expect_equal(result$value, 3)
})

test_that(".checkMinMaxValues rejects negative values for log scaling", {
  dt <- data.table::data.table(
    name = "param1",
    startValue = -1,
    minValue = -2,
    maxValue = 10,
    scaling = "log"
  )

  expect_error(
    .checkMinMaxValues(dt),
    messages$errorColumnsNotPositiveForLogScaling()
  )
})

test_that(".checkMinMaxValues rejects negative bounds for log scaling", {
  dt <- data.table::data.table(
    name = "param1",
    startValue = 1,
    minValue = -1,
    maxValue = 10,
    scaling = "log"
  )

  expect_error(
    .checkMinMaxValues(dt),
    messages$errorColumnsNotPositiveForLogScaling()
  )
})

# Tests for .getHyperParameter ----------------------------------------------

test_that(".getHyperParameter filters hyperparameters only", {
  dtPrior <- data.table::data.table(
    name = c("param1", "param2", "param3"),
    hyperParameter = c("hp1", NA, "hp2"),
    valueMode = c("hyperParameter", "individual", "hyperParameter"),
    hyperDistribution = c("norm", NA, "lnorm"),
    scaling = c("linear", NA, "log")
  )

  result <- .getHyperParameter(dtPrior)

  expect_equal(nrow(result), 2)
  expect_true(all(result$valueMode == "hyperParameter"))
  expect_equal(result$name, c("param1", "param3"))
})

test_that(".getHyperParameter returns empty table if no hyperparameters", {
  dtPrior <- data.table::data.table(
    name = c("param1", "param2"),
    valueMode = c("individual", "global")
  )

  result <- .getHyperParameter(dtPrior)

  expect_equal(nrow(result), 0)
})

# Tests for .adjustHyperParameter -------------------------------------------

test_that(".adjustHyperParameter filters to available start values", {
  dtPrior <- data.table::data.table(
    name = c("param1", "param2", "param3"),
    categoricCovariate = c("A", "A", "B"),
    valueMode = c("hyperParameter", "individual", "hyperParameter"),
    id = c("P1", "P2", "P3")
  )

  dtStartValues <- data.table::data.table(
    name = c("param1"),
    categoricCovariate = c("A")
  )

  result <- .adjustHyperParameter(dtPrior, dtStartValues)

  # Should keep non-hyperParameter rows and only hyperparameters that match startValues
  expect_equal(nrow(result), 2)
  expect_true("param2" %in% result$name)
  expect_true("param1" %in% result$name)
})

# Tests for .checkConsistencyWithDefinition ---------------------------------

test_that(".checkConsistencyWithDefinition warns on mismatch", {
  dtDef <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    unit = "mg/L"
  )

  dtTable <- data.table::data.table(
    name = "param1",
    hyperDistribution = "lnorm",
    unit = "mg/L"
  )

  expect_warning(
    .checkConsistencyWithDefinition(
      dtDef,
      c("distribution", "unit"),
      dtTable,
      c("hyperDistribution", "unit"),
      "Prior"
    ),
    "not consistent"
  )
})

test_that(".checkConsistencyWithDefinition silent on match", {
  dtDef <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    unit = "mg/L"
  )

  dtTable <- data.table::data.table(
    name = "param1",
    hyperDistribution = "norm",
    unit = "mg/L"
  )

  expect_silent(
    .checkConsistencyWithDefinition(
      dtDef,
      c("distribution", "unit"),
      dtTable,
      c("hyperDistribution", "unit"),
      "Prior"
    )
  )
})

# Tests for randomization logic (without ospsuite dependency) ----------------

test_that(".randomizeIndividualStartValues generates within bounds", {
  indGroup <- data.table::data.table(
    name = "param1",
    value = NA_real_,
    minValue = 1,
    maxValue = 10
  )

  set.seed(123)
  result <- .randomizeIndividualStartValues(indGroup, data.table::data.table())

  expect_false(is.na(result$value[1]))
  expect_true(result$value[1] >= 1 && result$value[1] <= 10)
})

# Tests for .addAndValidateErrorModel ------------------------------------

test_that(".addAndValidateErrorModel merges error model correctly", {
  dtErrorModel <- data.table::data.table(
    outputPathId = c("output1", "output2"),
    modelErrorId = c("error1", "error2"),
    errorModel = c("proportional", "absolute"),
    lowerBound = c(0.1, 0.05),
    lloq = c(0.5, 0.1)
  )

  dtPrior <- data.table::data.table(
    valueMode = c("outputError", "individual"),
    name = c("error1", "param1")
  )

  dataObserved <- data.table::data.table(
    outputPathId = c("output1", "output1", "output2"),
    yValues = c(1.0, 2.0, 3.0),
    group = c("G1", "G1", "G2"),
    individualId = c("ind1", "ind2", "ind3"),
    xValues = c(1, 2, 3)
  )

  result <- .addAndValidateErrorModel(
    dtErrorModel = dtErrorModel,
    dtPrior = dtPrior,
    dataObservedForMatch = dataObserved
  )

  expect_true("errorModel" %in% names(result))
  expect_true("modelErrorId" %in% names(result))
  expect_equal(nrow(result), 3)
})

test_that(".addAndValidateErrorModel detects missing outputPathId", {
  dtErrorModel <- data.table::data.table(
    outputPathId = c("output1"),
    modelErrorId = c("error1"),
    errorModel = c("proportional"),
    lowerBound = c(0.1),
    lloq = c(0.5)
  )

  dtPrior <- data.table::data.table(
    valueMode = c("outputError"),
    name = c("error1")
  )

  dataObserved <- data.table::data.table(
    outputPathId = c("output1", "output2"),
    yValues = c(1.0, 2.0),
    group = c("G1", "G2"),
    individualId = c("ind1", "ind2"),
    xValues = c(1, 2)
  )

  expect_error(
    .addAndValidateErrorModel(
      dtErrorModel = dtErrorModel,
      dtPrior = dtPrior,
      dataObservedForMatch = dataObserved
    ),
    "must.include"
  )
})

test_that(".addAndValidateErrorModel detects missing errorModel types", {
  dtErrorModel <- data.table::data.table(
    outputPathId = c("output1"),
    modelErrorId = c("error1"),
    errorModel = c("invalid_model"),
    lowerBound = c(0.1),
    lloq = c(0.5)
  )

  dtPrior <- data.table::data.table(
    valueMode = c("outputError"),
    name = c("error1")
  )

  dataObserved <- data.table::data.table(
    outputPathId = c("output1"),
    yValues = c(1.0),
    group = c("G1"),
    individualId = c("ind1"),
    xValues = c(1)
  )

  expect_error(
    .addAndValidateErrorModel(
      dtErrorModel = dtErrorModel,
      dtPrior = dtPrior,
      dataObservedForMatch = dataObserved
    ),
    "subset.of"
  )
})

test_that(".addAndValidateErrorModel handles values below LLOQ", {
  dtErrorModel <- data.table::data.table(
    outputPathId = c("output1"),
    modelErrorId = c("error1"),
    errorModel = c("proportional"),
    lowerBound = c(NA_real_),
    lloq = c(1.0)
  )

  dtPrior <- data.table::data.table(
    valueMode = c("outputError"),
    name = c("error1")
  )

  dataObserved <- data.table::data.table(
    outputPathId = c("output1", "output1"),
    yValues = c(0.1, 2.0), # 0.1 is below LLOQ
    group = c("G1", "G1"),
    individualId = c("ind1", "ind2"),
    xValues = c(1, 2)
  )

  expect_warning(
    result <- .addAndValidateErrorModel(
      dtErrorModel = dtErrorModel,
      dtPrior = dtPrior,
      dataObservedForMatch = dataObserved
    ),

    messages$warningDataBelowLLOQ()
  )

  # Value below LLOQ should be replaced with LLOQ/2
  expect_equal(result$yValues[1], 0.5)
})

test_that(".addAndValidateErrorModel rejects proportional model with negative values", {
  dtErrorModel <- data.table::data.table(
    outputPathId = c("output1"),
    modelErrorId = c("error1"),
    errorModel = c("proportional"),
    lowerBound = c(0.1),
    lloq = c(0.5)
  )

  dtPrior <- data.table::data.table(
    valueMode = c("outputError"),
    name = c("error1")
  )

  dataObserved <- data.table::data.table(
    outputPathId = c("output1"),
    yValues = c(-1.0), # Negative value with proportional model
    group = c("G1"),
    individualId = c("ind1"),
    xValues = c(1)
  )

  expect_warning(
    .addAndValidateErrorModel(
      dtErrorModel = dtErrorModel,
      dtPrior = dtPrior,
      dataObservedForMatch = dataObserved
    ),
    messages$warningDataBelowLLOQ()
  )
})

test_that(".addAndValidateErrorModel rejects log_absolute model with zero values", {
  dtErrorModel <- data.table::data.table(
    outputPathId = c("output1"),
    modelErrorId = c("error1"),
    errorModel = c("log_absolute"),
    lowerBound = c(0),
    lloq = c(NA)
  )

  dtPrior <- data.table::data.table(
    valueMode = c("outputError"),
    name = c("error1")
  )

  dataObserved <- data.table::data.table(
    outputPathId = c("output1"),
    yValues = c(0.0), # Zero value with log_absolute model
    group = c("G1"),
    individualId = c("ind1"),
    xValues = c(1)
  )

  expect_error(
    .addAndValidateErrorModel(
      dtErrorModel = dtErrorModel,
      dtPrior = dtPrior,
      dataObservedForMatch = dataObserved
    ),
    messages$errorValuesNotAllowedForErrorModel()
  )
})

test_that(".addAndValidateErrorModel sets NA lowerBound to 0", {
  dtErrorModel <- data.table::data.table(
    outputPathId = c("output1", "output2"),
    modelErrorId = c("error1", "error2"),
    errorModel = c("proportional", "absolute"),
    lowerBound = c(NA_real_, 0.05),
    lloq = c(0.5, 0.1)
  )

  dtPrior <- data.table::data.table(
    valueMode = c("outputError", "outputError"),
    name = c("error1", "error2")
  )

  dataObserved <- data.table::data.table(
    outputPathId = c("output1", "output2"),
    yValues = c(1.0, 2.0),
    group = c("G1", "G2"),
    individualId = c("ind1", "ind2"),
    xValues = c(1, 2)
  )

  result <- .addAndValidateErrorModel(
    dtErrorModel = dtErrorModel,
    dtPrior = dtPrior,
    dataObservedForMatch = dataObserved
  )

  # First row should have lowerBound = 0 (was NA)
  expect_equal(result$lowerBound[1], 0)
  expect_equal(result$lowerBound[2], 0.05)
})


test_that(".saveDataTablesAsCSV saves all adjusted tables", {
  # Test that function saves all 4 tables: data, prior, startValues, mappedPaths
  # These tables contain all adjustments from .createDtList() transformations
  tmpdir <- tempdir()

  dtList <- list(
    data = data.table::data.table(x = c(1, 2, 3), y = c("a", "b", "c")),
    prior = data.table::data.table(name = c("p1", "p2")),
    startValues = data.table::data.table(id = c("s1", "s2")),
    mappedPaths = data.table::data.table(path = c("path1", "path2"))
  )

  .saveDataTablesAsCSV(dtList, tmpdir)

  # All 4 CSV files should be created
  expect_true(file.exists(file.path(tmpdir, "data.csv")))
  expect_true(file.exists(file.path(tmpdir, "prior.csv")))
  expect_true(file.exists(file.path(tmpdir, "startValues.csv")))
  expect_true(file.exists(file.path(tmpdir, "mappedPaths.csv")))

  # Verify data content
  dtData <- data.table::fread(file.path(tmpdir, "data.csv"))
  expect_equal(nrow(dtData), 3)
  expect_equal(names(dtData), c("x", "y"))

  dtPrior <- data.table::fread(file.path(tmpdir, "prior.csv"))
  expect_equal(nrow(dtPrior), 2)

  dtStartValues <- data.table::fread(file.path(tmpdir, "startValues.csv"))
  expect_equal(nrow(dtStartValues), 2)

  dtMappedPaths <- data.table::fread(file.path(tmpdir, "mappedPaths.csv"))
  expect_equal(nrow(dtMappedPaths), 2)

  # Cleanup
  unlink(c(
    file.path(tmpdir, "data.csv"),
    file.path(tmpdir, "prior.csv"),
    file.path(tmpdir, "startValues.csv"),
    file.path(tmpdir, "mappedPaths.csv")
  ))
})

test_that("loadListsForRun loads from CSV files", {
  tmpdir <- tempdir()

  # Create CSV files with adjusted data
  dtData <- data.table::data.table(
    outputPathId = c("out1", "out2"),
    xValues = c("1", "2"),
    yValues = c("10", "20"),
    unitFactorX = c("1", "1"),
    unitFactorY = c("1", "1")
  )
  write.csv(file.path(tmpdir, "data.csv"), x = dtData, row.names = FALSE)

  dtPrior <- data.table::data.table(
    name = c("param1", "param2"),
    id = c("p1", "p2"),
    probability = c("0.5", "0.5")
  )
  write.csv(file.path(tmpdir, "prior.csv"), x = dtPrior, row.names = FALSE)

  dtStartValues <- data.table::data.table(
    name = c("start1", "start2"),
    id = c("s1", "s2"),
    individualId = c("ind1", "ind2")
  )
  write.csv(file.path(tmpdir, "startValues.csv"), x = dtStartValues, row.names = FALSE)

  dtMappedPaths <- data.table::data.table(
    name = c("path1", "path2"),
    linkedParameters = c("param1", "param2")
  )
  write.csv(file.path(tmpdir, "mappedPaths.csv"), x = dtMappedPaths, row.names = FALSE)

  # Load from CSV files
  result <- loadListsForRun(tmpdir, "test_run")

  # Verify all required components are present
  expect_true("data" %in% names(result))
  expect_true("prior" %in% names(result))
  expect_true("startValues" %in% names(result))
  expect_true("mappedPaths" %in% names(result))

  # Verify data was loaded correctly
  expect_equal(nrow(result$data), 2)
  expect_equal(nrow(result$prior), 2)
  expect_equal(nrow(result$startValues), 2)
  expect_equal(nrow(result$mappedPaths), 2)

  # Check that parameter column was added for backward compatibility
  expect_true("parameter" %in% names(result$prior))
  expect_true("parameter" %in% names(result$startValues))

  # Check individualId conversion to character
  expect_equal(typeof(result$startValues$individualId), "character")

  # Cleanup
  unlink(c(
    file.path(tmpdir, "data.csv"),
    file.path(tmpdir, "prior.csv"),
    file.path(tmpdir, "startValues.csv"),
    file.path(tmpdir, "mappedPaths.csv")
  ))
})

# Tests for .validatePriorDefinition -------------------------------------------

test_that(".validatePriorDefinition validates prior correctly", {
  dtPrior <- data.table::data.table(
    name = c("param1", "param1", "param2"),
    valueMode = c("hyperParameter", "hyperParameter", "global"),
    hyperParameter = c("mean", "sd", ""),
    categoricCovariate = c(NA, NA, NA),
    hyperDistribution = c("norm", "norm", "flat"),
    minValue = c(0.1, 0.1, 1),
    maxValue = c(10, 4, 100),
    startValue = c(1, 1, 10),
    probability = c(NA, NA, NA),
    scaling = c("linear", "linear", "linear"),
    useAsFactor = c(0, 0, 0),
    distribution = c("norm", "unif", "unif"),
    p1_type = c("mean", "min", "min"),
    p1_value = c(1, 0.1, 1),
    p2_type = c("sd", "max", "max"),
    p2_value = c(0.1, 4, 100),
    p3_type = c("", "", ""),
    p3_value = c("", "", ""),
    unit = c("mg/L", "mg/L", "")
  )

  dtDefinition <- data.table::data.table(
    name = c("param1", "param2"),
    valueMode = c("individual", "global"),
    distribution = c("norm", "flat"),
    unit = c("mg/L", ""),
    useAsFactor = c(0, 0),
    minValue = c(0.1, 1),
    maxValue = c(10, 100),
    scaling = c("linear", "linear"),
    startValue = c(1, 10)
  )

  result <- .validatePriorDefinition(dtPrior, dtDefinition)

  expect_true("id" %in% names(result))
  expect_true("probability" %in% names(result))
  expect_true(all(nchar(result$id) > 0))
})

test_that(".validatePriorDefinition detects empty prior sheet", {
  dtPrior <- data.table::data.table()
  dtDefinition <- data.table::data.table()

  expect_error(
    .validatePriorDefinition(dtPrior, dtDefinition),
    messages$errorEmptyPriorSheet()
  )
})

test_that(".validatePriorDefinition generates missing startValues", {
  dtPrior <- data.table::data.table(
    name = c("param1", "param1", "param2"),
    valueMode = c("hyperParameter", "hyperParameter", "global"),
    hyperParameter = c("mean", "sd", ""),
    categoricCovariate = c(NA, NA, NA),
    hyperDistribution = c("norm", "norm", "flat"),
    minValue = c(0.1, 0.1, 1),
    maxValue = c(10, 4, 100),
    startValue = c(NA, 1, 10),
    probability = c(NA, NA, NA),
    scaling = c("linear", "linear", "linear"),
    useAsFactor = c(0, 0, 0),
    distribution = c("norm", "unif", "unif"),
    p1_type = c("mean", "min", "min"),
    p1_value = c(1, 0.1, 1),
    p2_type = c("sd", "max", "max"),
    p2_value = c(0.1, 4, 100),
    p3_type = c("", "", ""),
    p3_value = c("", "", ""),
    unit = c("mg/L", "mg/L", "")
  )

  dtDefinition <- data.table::data.table(
    name = c("param1", "param2"),
    valueMode = c("individual", "global"),
    distribution = c("norm", "flat"),
    unit = c("mg/L", ""),
    useAsFactor = c(0, 0),
    minValue = c(0.1, 1),
    maxValue = c(10, 100),
    scaling = c("linear", "linear"),
    startValue = c(1, 10)
  )

  set.seed(123)
  result <- .validatePriorDefinition(dtPrior, dtDefinition)

  # startValue should be generated for first row
  expect_false(is.na(result$startValue[1]))
  expect_true(result$startValue[1] >= 0.1 && result$startValue[1] <= 10)
})

test_that(".validatePriorDefinition detects invalid distributions", {
  dtPrior <- data.table::data.table(
    name = c("param1", "param1", "param2"),
    valueMode = c("hyperParameter", "hyperParameter", "global"),
    hyperParameter = c("mean", "sd", ""),
    categoricCovariate = c(NA, NA, NA),
    hyperDistribution = c("norm", "norm", "flat"),
    minValue = c(0.1, 0.1, 1),
    maxValue = c(10, 4, 100),
    startValue = c(NA, 1, 10),
    probability = c(NA, NA, NA),
    scaling = c("linear", "linear", "linear"),
    useAsFactor = c(0, 0, 0),
    distribution = c("invalidDist", "flat", "flat"),
    p1_type = c("mean", "min", "min"),
    p1_value = c(1, 0.1, 1),
    p2_type = c("sd", "max", "max"),
    p2_value = c(0.1, 4, 100),
    p3_type = c("", "", ""),
    p3_value = c("", "", ""),
    unit = c("mg/L", "mg/L", "")
  )

  dtDefinition <- data.table::data.table(
    name = c("param1", "param2"),
    valueMode = c("individual", "global"),
    distribution = c("norm", "flat"),
    unit = c("mg/L", ""),
    useAsFactor = c(0, 0),
    minValue = c(0.1, 1),
    maxValue = c(10, 100),
    scaling = c("linear", "linear"),
    startValue = c(1, 10)
  )

  expect_error(
    .validatePriorDefinition(dtPrior, dtDefinition),
    "subset.of"
  )
})

# Tests for .validateIndividualStartValues -------------------------------------

test_that(".validateIndividualStartValues filters by observed individuals", {
  dtStartValues <- data.table::data.table(
    name = c("param1", "param1", "param2"),
    individualId = c("ind1", "ind2", "ind3"),
    categoricCovariate = c(NA, NA, NA),
    minValue = c(0.1, 0.1, 1),
    maxValue = c(10, 10, 100),
    startValue = c(1, 2, 10),
    scaling = c("linear", "linear", "linear"),
    useAsFactor = c(0, 0, 0)
  )

  dtDefinition <- data.table::data.table(
    name = c("param1", "param2"),
    valueMode = c("individual", "individual"),
    startValue = c(NA, NA),
    minValue = c(0.1, 1),
    maxValue = c(10, 100),
    scaling = c("linear", "linear"),
    useAsFactor = c(0, 0)
  )

  dtHyperParameter <- data.table::data.table()

  dataObserved <- data.table::data.table(
    individualId = c("ind1", "ind2")
  )

  result <- .validateIndividualStartValues(
    dtStartValues,
    dtDefinition,
    dtHyperParameter,
    dataObserved
  )

  # Should only include ind1 and ind2
  expect_true(all(c("ind1", "ind2") %in% result$individualId))
  expect_false("ind3" %in% result$individualId)
})

test_that(".validateIndividualStartValues handles empty start values", {
  dtStartValues <- data.table::data.table(
    name = character(),
    individualId = character(),
    categoricCovariate = character()
  )

  dtDefinition <- data.table::data.table()
  dtHyperParameter <- data.table::data.table()

  dataObserved <- data.table::data.table(
    individualId = c("ind1", "ind2")
  )

  result <- .validateIndividualStartValues(
    dtStartValues,
    dtDefinition,
    dtHyperParameter,
    dataObserved
  )

  expect_equal(nrow(result), 0)
})

test_that(".validateIndividualStartValues returns data with id column", {
  dtStartValues <- data.table::data.table(
    name = c("param1", "param1"),
    individualId = c("ind1", "ind2"),
    categoricCovariate = c(NA, NA),
    minValue = c(0.1, 0.1),
    maxValue = c(10, 10),
    startValue = c(1, 2),
    scaling = c("linear", "linear"),
    useAsFactor = c(0, 0)
  )

  dtDefinition <- data.table::data.table(
    name = "param1",
    valueMode = "individual",
    minValue = 0.1,
    maxValue = 10,
    scaling = "linear",
    useAsFactor = 0
  )

  dtHyperParameter <- data.table::data.table()

  dataObserved <- data.table::data.table(
    individualId = c("ind1", "ind2")
  )

  result <- .validateIndividualStartValues(
    dtStartValues,
    dtDefinition,
    dtHyperParameter,
    dataObserved
  )

  expect_true("id" %in% names(result))
  expect_true("startValue" %in% names(result))
  expect_true(all(nchar(result$id) > 0))
})

# Tests for .validateMappedPaths (basic validation) ----------------------------

test_that(".validateMappedPaths merges definitions correctly", {
  dtMappedPaths <- data.table::data.table(
    name = c("param1", "param2"),
    linkedParameters = c("path1", "path2"),
    scenarios = c(NA, "Scenario1")
  )

  dtPrior <- data.table::data.table(
    name = c("param1", "param2"),
    valueMode = c("global", "hyperParameter"),
    unit = c("mg/L", "h"),
    useAsFactor = c(0, 1)
  )

  dtStartValues <- data.table::data.table(
    name = "param2",
    useAsFactor = 1
  )

  scenarioList <- list()

  result <- .validateMappedPaths(
    dtMappedPaths,
    dtPrior,
    dtStartValues,
    scenarioList
  )

  expect_true("unit" %in% names(result))
  expect_true("useAsFactor" %in% names(result))
  expect_equal(nrow(result), 2)
})

test_that(".validateMappedPaths detects duplicate paths", {
  dtMappedPaths <- data.table::data.table(
    name = c("param1", "param1"),
    linkedParameters = c("path1", "path1")
  )

  dtPrior <- data.table::data.table(
    name = "param1",
    valueMode = "global",
    unit = "mg/L",
    useAsFactor = 0
  )

  dtStartValues <- data.table::data.table()
  scenarioList <- list()

  expect_error(
    .validateMappedPaths(
      dtMappedPaths,
      dtPrior,
      dtStartValues,
      scenarioList
    ),
    "must be unique"
  )
})


test_that(".checkDuplicates handles empty data.table", {
  dt <- data.table::data.table(name = character())
  expect_invisible(.checkDuplicates(dt, "name", "TestSheet"))
})

test_that(".checkMinMaxValues handles data.table with NA values", {
  dt <- data.table::data.table(
    name = "param1",
    startValue = NA_real_,
    minValue = 1,
    maxValue = 5,
    scaling = "linear"
  )

  expect_no_error(.checkMinMaxValues(dt))
})


# Tests for .calculateUnitFactors -----------------------------------------------

simFilePath <- system.file("extdata", "Aciclovir.pkml", package = "ospsuite")
sim <- loadSimulation(simFilePath)
output1 <- sim$outputSelections$allOutputs[[1]]
output2 <- sim$outputSelections$allOutputs[[2]]

test_that(".calculateUnitFactors returns data.table with correct structure", {
  skip_if_not_installed("ospsuite")

  dataObserved <- data.table::data.table(
    scenario = c("S1", "S1"),
    outputPathId = c("O1", "O2"),
    yUnit = c("mg/L", "mg/L"),
    yValues = c(10, 20),
    xValues = c(1, 2),
    xUnit = "h"
  )

  dtOutputs <- data.table::data.table(
    outputPathId = c("O1", "O2"),
    displayUnit = c("mg/L", "mg/L"),
    outputPath = c(as.character(output1$path), as.character(output2$path))
  )

  scenarioList <- list(S1 = list(simulation = sim))

  result <- .calculateUnitFactors(dataObserved, dtOutputs, scenarioList)

  expect_s3_class(result, "data.table")
  expect_true(all(c("unitFactorX", "unitFactorY") %in% names(result)))
  expect_gt(nrow(result), 0)

  # .calculateUnitFactors removes temporary columns from output
  expect_false("endTimeSimulation" %in% names(result))
  expect_false("dataFactor" %in% names(result))
  expect_false("displayUnit" %in% names(result))
})


test_that(".calculateUnitFactors filters data with negative xValues", {
  skip_if_not_installed("ospsuite")

  dataObserved <- data.table::data.table(
    scenario = c("S1", "S1"),
    outputPathId = c("O1", "O1"),
    yUnit = "mg/L",
    yValues = c(10, 20),
    xValues = c(-1, 2),
    xUnit = "h"
  )

  dtOutputs <- data.table::data.table(
    outputPathId = "O1",
    displayUnit = "mg/L",
    outputPath = as.character(output1$path)
  )

  scenarioList <- list(S1 = list(simulation = sim))

  expect_warning(
    {
      result <- .calculateUnitFactors(dataObserved, dtOutputs, scenarioList)
      expect_equal(nrow(result), 1)
      expect_equal(result$xValues[1], 2)
    },
    class = "warning"
  )
})


test_that(".calculateUnitFactors filters data beyond endTimeSimulation", {
  skip_if_not_installed("ospsuite")

  dataObserved <- data.table::data.table(
    scenario = c("S1", "S1"),
    outputPathId = c("O1", "O1"),
    yUnit = "mg/L",
    yValues = c(10, 20),
    xValues = c(10, sim$outputSchema$endTime + 50),
    xUnit = "h"
  )

  dtOutputs <- data.table::data.table(
    outputPathId = "O1",
    displayUnit = "mg/L",
    outputPath = as.character(output1$path)
  )

  scenarioList <- list(S1 = list(simulation = sim))

  expect_warning(
    {
      result <- .calculateUnitFactors(dataObserved, dtOutputs, scenarioList)
      expect_lte(nrow(result), 1)
    },
    messages$warningDataOutsideSimulationRange()
  )
})


test_that(".calculateUnitFactors handles multiple scenarios", {
  skip_if_not_installed("ospsuite")

  dataObserved <- data.table::data.table(
    scenario = c("S1", "S2"),
    outputPathId = c("O1", "O1"),
    yUnit = c("mg/L", "mg/L"),
    yValues = c(10, 20),
    xValues = c(1, 2),
    xUnit = "h"
  )

  dtOutputs <- data.table::data.table(
    outputPathId = "O1",
    displayUnit = "mg/L",
    outputPath = as.character(output1$path)
  )

  scenarioList <- list(
    S1 = list(simulation = sim),
    S2 = list(simulation = sim)
  )

  result <- .calculateUnitFactors(dataObserved, dtOutputs, scenarioList)
  expect_equal(nrow(result), 2)
  expect_true(all(c("S1", "S2") %in% result$scenario))
})


test_that(".calculateUnitFactors preserves all original columns", {
  skip_if_not_installed("ospsuite")

  dataObserved <- data.table::data.table(
    scenario = "S1",
    outputPathId = "O1",
    yUnit = "mg/L",
    yValues = 10,
    xValues = 1,
    xUnit = "h",
    group = "GroupA",
    individualId = "Ind1"
  )

  dtOutputs <- data.table::data.table(
    outputPathId = "O1",
    displayUnit = "mg/L",
    outputPath = as.character(output1$path)
  )

  scenarioList <- list(
    S1 = list(simulation = sim)
  )

  result <- .calculateUnitFactors(dataObserved, dtOutputs, scenarioList)

  expect_true(all(
    c("group", "individualId", "scenario", "outputPathId") %in%
      names(result)
  ))
  expect_equal(result$group[1], "GroupA")
  expect_equal(result$individualId[1], "Ind1")
})


test_that(".calculateUnitFactors updates yUnit to displayUnit", {
  skip_if_not_installed("ospsuite")

  dataObserved <- data.table::data.table(
    scenario = c("S1", "S1"),
    outputPathId = c("O1", "O2"),
    yUnit = c("mg/L", "mg/L"),
    yValues = c(10, 20),
    xValues = c(1, 2),
    xUnit = "h"
  )

  dtOutputs <- data.table::data.table(
    outputPathId = c("O1", "O2"),
    displayUnit = c("ng/mL", "ng/L"),
    outputPath = c(as.character(output1$path), as.character(output2$path))
  )

  scenarioList <- list(S1 = list(simulation = sim))

  result <- .calculateUnitFactors(dataObserved, dtOutputs, scenarioList)

  expect_equal(result$yUnit[1], "ng/mL")
  expect_equal(result$yUnit[2], "ng/L")
})

# Tests for .validateHyperParameterDefinition ---------------------------------

test_that(".validateHyperParameterDefinition accepts valid hyperParameter", {
  dtPrior <- data.table::data.table(
    name = "CL",
    valueMode = "hyperParameter",
    hyperParameter = "mean",
    hyperDistribution = "norm",
    unit = "L/h"
  )

  expect_silent(
    .validateHyperParameterDefinition(dtPrior)
  )
})

test_that(".validateHyperParameterDefinition rejects invalid hyperParameter", {
  dtPrior <- data.table::data.table(
    name = "CL",
    valueMode = "hyperParameter",
    hyperParameter = "invalidParam",
    hyperDistribution = "norm",
    unit = "L/h"
  )

  expect_error(
    .validateHyperParameterDefinition(dtPrior),
    "invalidParam.*norm.*Valid parameters"
  )
})

test_that(".validateHyperParameterDefinition skips non-hyperParameter rows", {
  dtPrior <- data.table::data.table(
    name = c("param1", "param2"),
    valueMode = c("individual", "global"),
    hyperParameter = c(NA_character_, NA_character_),
    hyperDistribution = c(NA_character_, NA_character_)
  )

  expect_silent(
    .validateHyperParameterDefinition(dtPrior)
  )
})

# Tests for .validateDistributionParameterDefinition --------------------------

test_that(".validateDistributionParameterDefinition accepts valid p1_type", {
  dtPrior <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "mean",
    p1_value = 5.0,
    p2_type = NA_character_,
    p2_value = NA_real_,
    p3_type = NA_character_,
    p3_value = NA_real_
  )

  expect_silent(
    .validateDistributionParameterDefinition(dtPrior)
  )
})

test_that(".validateDistributionParameterDefinition rejects invalid p1_type", {
  dtPrior <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "invalidType",
    p1_value = 5.0,
    p2_type = NA_character_,
    p2_value = NA_real_,
    p3_type = NA_character_,
    p3_value = NA_real_
  )

  expect_error(
    .validateDistributionParameterDefinition(dtPrior),
    "invalidType.*norm.*Valid parameters"
  )
})

test_that(".validateDistributionParameterDefinition requires p1_value when p1_type given", {
  dtPrior <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "mean",
    p1_value = NA_real_,
    p2_type = NA_character_,
    p2_value = NA_real_,
    p3_type = NA_character_,
    p3_value = NA_real_
  )

  expect_error(
    .validateDistributionParameterDefinition(dtPrior),
    "p1_value must be filled"
  )
})

test_that(".validateDistributionParameterDefinition accepts empty p1_type", {
  dtPrior <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "",
    p1_value = NA_real_,
    p2_type = NA_character_,
    p2_value = NA_real_,
    p3_type = NA_character_,
    p3_value = NA_real_
  )

  expect_silent(
    .validateDistributionParameterDefinition(dtPrior)
  )
})

test_that(".validateDistributionParameterDefinition accepts multiple parameters", {
  dtPrior <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "mean",
    p1_value = 5.0,
    p2_type = "sd",
    p2_value = 1.0,
    p3_type = NA_character_,
    p3_value = NA_real_
  )

  expect_silent(
    .validateDistributionParameterDefinition(dtPrior)
  )
})

test_that(".validateDistributionParameterDefinition rejects missing p2_value", {
  dtPrior <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "mean",
    p1_value = 5.0,
    p2_type = "sd",
    p2_value = NA_real_,
    p3_type = NA_character_,
    p3_value = NA_real_
  )

  expect_error(
    .validateDistributionParameterDefinition(dtPrior),
    "p2_value must be filled"
  )
})

test_that(".validateDistributionParameterDefinition rejects invalid p3_type", {
  dtPrior <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "mean",
    p1_value = 5.0,
    p2_type = "sd",
    p2_value = 1.0,
    p3_type = "invalid",
    p3_value = 0.5
  )

  expect_error(
    .validateDistributionParameterDefinition(dtPrior),
    "invalid.*norm.*Valid parameters"
  )
})

test_that(".validateDistributionParameterDefinition handles lognormal parameters", {
  dtPrior <- data.table::data.table(
    name = "param1",
    distribution = "lnorm",
    p1_type = "meanlog",
    p1_value = 1.0,
    p2_type = "sdlog",
    p2_value = 0.5,
    p3_type = NA_character_,
    p3_value = NA_real_
  )

  expect_silent(
    .validateDistributionParameterDefinition(dtPrior)
  )
})

# Tests for .validateParameterTypeValue ----------------------------------------

test_that(".validateParameterTypeValue accepts valid parameter", {
  row <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "mean",
    p1_value = 5.0
  )[1, ]
  dist_params <- c("mean", "sd")

  expect_silent(
    .validateParameterTypeValue(1, row, dist_params, "p1")
  )
})

test_that(".validateParameterTypeValue rejects empty value for given type", {
  row <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "mean",
    p1_value = NA_real_
  )[1, ]
  dist_params <- c("mean", "sd")

  expect_error(
    .validateParameterTypeValue(1, row, dist_params, "p1"),
    "p1_value must be filled"
  )
})

test_that(".validateParameterTypeValue skips empty type", {
  row <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "",
    p1_value = NA_real_
  )[1, ]
  dist_params <- c("mean", "sd")

  expect_silent(
    .validateParameterTypeValue(1, row, dist_params, "p1")
  )
})

test_that(".validateParameterTypeValue rejects invalid parameter", {
  row <- data.table::data.table(
    name = "param1",
    distribution = "norm",
    p1_type = "invalid",
    p1_value = 5.0
  )[1, ]
  dist_params <- c("mean", "sd")

  expect_error(
    .validateParameterTypeValue(1, row, dist_params, "p1"),
    "invalid.*not a valid parameter"
  )
})
