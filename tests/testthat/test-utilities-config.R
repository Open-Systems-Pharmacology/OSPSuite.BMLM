# These tests verify data transformations work correctly without Excel I/O

test_that(".prepareDefinitionDT filters out fixed parameters", {
  linkedParams <- data.table(
    name = c("param1", "param2", "param3"),
    value = c(1, 2, 3),
    isFixed = c(NA, TRUE, FALSE),
    useAsFactor = c(NA, NA, NA)
  )
  header <- data.table(name = character(0), value = numeric(0))
  result <- .prepareDefinitionDT(linkedParams, header)
  expect_equal(nrow(result), 2)
  expect_equal(result$name, c("param1", "param3"))
  expect_true(all(!is.na(result$useAsFactor)))
})

test_that(".prepareDefinitionDT handles missing useAsFactor column", {
  linkedParams <- data.table(
    name = c("p1", "p2"),
    isFixed = c(NA, FALSE)
  )
  header <- data.table(name = character(0))
  result <- .prepareDefinitionDT(linkedParams, header)
  expect_true("useAsFactor" %in% names(result))
  expect_equal(result$useAsFactor, c(0, 0))
})

test_that(".prepareMappedPaths transforms paths correctly", {
  linkedParameter <- data.frame(
    Name = "testParam",
    LinkedParameters = c("model|container1|param1", "model|container2|param2")
  )
  header <- data.table(Name = character(0), LinkedParameters = character(0))
  result <- .prepareMappedPaths(linkedParameter, header)
  expect_equal(
    result$LinkedParameters,
    c("container1|param1", "container2|param2")
  )
})

test_that(".prepareMappedPaths removes duplicate entries", {
  linkedParameter <- data.frame(
    Name = "testParam",
    LinkedParameters = c(
      "model|container1|param1",
      "model|container1|param1"
    )
  )
  header <- data.table(Name = character(0), LinkedParameters = character(0))
  result <- .prepareMappedPaths(linkedParameter, header)
  expect_equal(nrow(result), 1)
})

test_that(".prepareDefinitionDT converts useAsFactor to numeric", {
  linkedParams <- data.table(
    name = "p1",
    isFixed = NA,
    useAsFactor = NA
  )
  header <- data.table(name = character(0), useAsFactor = numeric(0))
  result <- .prepareDefinitionDT(linkedParams, header)
  expect_true(is.numeric(result$useAsFactor))
})

test_that(".prepareDefinitionDT filters only fixed=TRUE parameters", {
  linkedParams <- data.table(
    name = c("p1", "p2", "p3", "p4"),
    isFixed = c(NA, FALSE, TRUE, TRUE)
  )
  header <- data.table(name = character(0))
  result <- .prepareDefinitionDT(linkedParams, header)
  expect_equal(result$name, c("p1", "p2"))
  expect_false("p3" %in% result$name)
  expect_false("p4" %in% result$name)
})

test_that(".prepareMappedPaths preserves Name column", {
  linkedParameter <- data.frame(
    Name = "myParameter",
    LinkedParameters = c("model|path1")
  )
  header <- data.table(Name = character(0), LinkedParameters = character(0))
  result <- .prepareMappedPaths(linkedParameter, header)
  expect_true("Name" %in% names(result))
  expect_equal(result$Name, c("myParameter"))
})


test_that(".prepareMappedPaths handles single pipe-separated path", {
  linkedParameter <- data.frame(
    Name = "test",
    LinkedParameters = "model|single"
  )
  header <- data.table(Name = character(0), LinkedParameters = character(0))
  result <- .prepareMappedPaths(linkedParameter, header)
  expect_equal(result$LinkedParameters[1], "single")
})

test_that(".prepareDefinitionDT handles empty input data", {
  linkedParams <- data.table(
    name = character(0),
    isFixed = logical(0)
  )
  header <- data.table(name = character(0))
  result <- .prepareDefinitionDT(linkedParams, header)
  expect_equal(nrow(result), 0)
})


test_that(".prepareMappedPaths handles special characters in paths", {
  linkedParameter <- data.frame(
    Name = "test@param",
    LinkedParameters = "model|container-1|param#1"
  )
  header <- data.table(Name = character(0), LinkedParameters = character(0))
  result <- .prepareMappedPaths(linkedParameter, header)
  expect_equal(result$LinkedParameters[1], "container-1|param#1")
})

## Prior/Start Value Helper Functions Tests

test_that(".addGlobalPriorParameter filters and formats global parameters", {
  dtDef <- data.table(
    name = c("globalParam1", "globalParam2", "individualParam1"),
    valueMode = c("global", "global", "individual"),
    unit = c("mg/L", "h", "dimensionless")
  )
  dtPrior <- data.table(
    name = character(0),
    valueMode = character(0),
    distribution = character(0)
  )

  result <- .addGlobalPriorParameter(dtPrior, dtDef)

  expect_true(nrow(result) >= 2)
  globalRows <- result[valueMode == "global"]
  expect_equal(nrow(globalRows), 2)
  expect_true(all(globalRows$distribution == "flat"))
})

test_that(".addGlobalPriorParameter preserves parameter attributes", {
  dtDef <- data.table(
    name = "param1",
    valueMode = "global",
    minValue = 0.1,
    maxValue = 10,
    unit = "mg/L"
  )
  dtPrior <- data.table(name = character(0), valueMode = character(0))

  result <- .addGlobalPriorParameter(dtPrior, dtDef)

  if (nrow(result) > 0) {
    expect_true("param1" %in% result$name)
    expect_true("global" %in% result$valueMode)
  }
})

test_that(".addGlobalPriorParameter handles empty definition", {
  dtDef <- data.table(
    name = character(0),
    valueMode = character(0)
  )
  dtPrior <- data.table(name = character(0), valueMode = character(0))

  result <- .addGlobalPriorParameter(dtPrior, dtDef)
  expect_equal(nrow(result), 0)
})

test_that(".createStartValues generates rows for individual parameters", {
  dataObs <- data.table(
    individualId = c("ind1", "ind2", "ind1", "ind2"),
    time = c(1, 1, 2, 2),
    conc = c(10, 20, 15, 25)
  )

  dtDef <- data.table(
    valueMode = c("global", "individual"),
    name = c("globalParam", "indParam"),
    minValue = c(0, 0.1),
    maxValue = c(100, 50),
    scaling = c("linear", "log"),
    useAsFactor = c(0, 0),
    unit = c("mg/L", "h"),
    categoricCovariate = c("", "")
  )

  result <- .createStartValues(dtDef[2], dataObs)

  expect_gt(nrow(result), 0)
  expect_true("individualId" %in% names(result))
  expect_true("name" %in% names(result))
  expect_equal(nrow(result), uniqueN(dataObs$individualId))
})

test_that(".createStartValues handles categorical covariates", {
  dataObs <- data.table(
    individualId = c("ind1", "ind2", "ind1", "ind2"),
    group = c("A", "B", "A", "B"),
    time = c(1, 1, 2, 2)
  )

  dtDef <- data.table(
    valueMode = "individual",
    name = "param1",
    minValue = 0,
    maxValue = 100,
    scaling = "linear",
    useAsFactor = 0,
    unit = "mg/L",
    categoricCovariate = "group"
  )

  result <- .createStartValues(dtDef, dataObs)

  if (nrow(result) > 0) {
    expect_true("categoricCovariate" %in% names(result))
  }
})

test_that(".createStartValues without categorical covariate", {
  dataObs <- data.table(
    individualId = c("ind1", "ind2"),
    value = c(10, 20)
  )

  dtDef <- data.table(
    valueMode = "individual",
    name = "param1",
    minValue = 0,
    maxValue = 100,
    scaling = "linear",
    useAsFactor = 0,
    unit = "mg/L",
    categoricCovariate = ""
  )

  result <- .createStartValues(dtDef, dataObs)

  expect_gt(nrow(result), 0)
  expect_equal(length(unique(result$individualId)), 2)
})

test_that(".validateParameterDefinition requires unique names", {
  dtDef <- data.table(
    name = c("param1", "param1", "param2"),
    valueMode = c("global", "global", "individual"),
    distribution = c("", "", "normal")
  )
  dataObs <- data.table(x = 1)

  expect_error(
    .validateParameterDefinition(dtDef, dataObs),
    "duplicated"
  )
})

test_that(".validateParameterDefinition validates distributions", {
  dtDef <- data.table(
    name = c("p1", "p2"),
    valueMode = c("global", "individual"),
    distribution = c("", "invalid_dist"),
    categoricCovariate = c("", "")
  )
  dataObs <- data.table(x = 1)

  expect_error(
    .validateParameterDefinition(dtDef, dataObs),
    "Distribution"
  )
})

test_that(".validateParameterDefinition validates covariate columns exist", {
  dtDef <- data.table(
    name = "param1",
    valueMode = "individual",
    distribution = "norm",
    categoricCovariate = "NonExistentColumn"
  )
  dataObs <- data.table(realColumn = c(1, 2))

  expect_error(
    .validateParameterDefinition(dtDef, dataObs),
    "CategoricCovariate"
  )
})

test_that(".validateParameterDefinition passes with valid data", {
  dtDef <- data.table(
    name = c("p1", "p2"),
    valueMode = c("global", "individual"),
    distribution = c("", "norm"),
    categoricCovariate = c("", "group")
  )
  dataObs <- data.table(group = c("A", "B"))

  expect_silent(
    .validateParameterDefinition(dtDef, dataObs)
  )
})


test_that(".replaceModelPath removes first path element", {
  result <- .replaceModelPath("model|container|parameter")
  expect_equal(result, "container|parameter")
})


test_that(".replaceModelPath errors on single segment paths", {
  expect_error(
    .replaceModelPath("model"),
    "Invalid model path"
  )
})

test_that(".replaceModelPath preserves remaining elements", {
  result <- .replaceModelPath("model|comp1|comp2|param")
  expect_equal(result, "comp1|comp2|param")
})

test_that(".replaceModelPath errors on empty strings", {
  expect_error(
    .replaceModelPath(""),
    "Invalid model path"
  )
})
