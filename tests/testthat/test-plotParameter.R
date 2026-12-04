# Sample data for testing
dtList <- list(
  prior = data.table(
    name = c("param1", "param2", "param3"),
    hyperParameter = c("geomean", "sd", ""),
    hyperDistribution = c("lnorm_geomean", "norm", ""),
    id = c("P1", "P2", "P3"),
    categoricCovariate = c("", "", ""),
    startValue = c(1, 2, 3),
    minValue = c(0, 1, 2),
    maxValue = c(1, 5, 4),
    scaling = c("linear", "log", "linear"),
    unit = "mg",
    valueMode = c(
      PARAMETERTYPE$hyperParameter,
      PARAMETERTYPE$hyperParameter,
      PARAMETERTYPE$global
    ),
    distribution = c("flat", "flat", "unif"),
    p1_type = c("", "", "min"),
    p1_value = c(NA, NA, 2),
    p2_type = c("", "", "max"),
    p2_value = c(NA, NA, 4),
    p3_type = c("", "", ""),
    p3_value = c(NA, NA, NA)
  ),
  startValues = data.table(
    name = c(rep("param1", 3), rep("param2", 4)),
    minValue = c(rep(0, 3), rep(1, 4)),
    maxValue = c(rep(1, 3), rep(5, 4)),
    id = paste0("S", seq(1, 7)),
    categoricCovariate = "",
    startValue = c(0.2, 0.3, 0.4, 1.2, 1.3, 1.4, 1.5),
    scaling = c(rep("linear", 3), rep("log", 4)),
    individualId = seq(1, 7)
  )
)

statusList <- list(
  current = list(
    params = c(
      P1 = 0.1,
      P2 = 0.2,
      P3 = 0.6,
      S1 = 0.4,
      S2 = 0.5,
      S3 = 0.1,
      S4 = 0.4,
      S5 = 0.3,
      S6 = 0.2,
      S7 = 0.2
    ),
    scalingMethod = SCALINGMETHOD$hardBounds
  ),
  best = list(
    params = c(
      P1 = 0.3,
      P2 = 0.4,
      P3 = 0.1,
      S1 = 0.43,
      S2 = 0.53,
      S3 = 0.13,
      S4 = 0.2,
      S5 = 0.2,
      S6 = 0.2,
      S7 = 0.4
    ),
    scalingMethod = SCALINGMETHOD$hardBounds
  )
)

# Unit tests
test_that("plotParameterLimits works correctly", {
  plotList <- plotParameterLimits(dtList, statusList, "Test Plot", 2, 2)
  expect_length(plotList, n = 2)
  vdiffr::expect_doppelganger("plotParameterLimits_global", plotList$global)
  vdiffr::expect_doppelganger(
    "plotParameterLimits_individual",
    plotList$individual_1
  )
})

test_that("plotDistributions works correctly", {
  expect_warning(
    plotList <- plotDistributions(dtList, statusList = statusList["best"])
  )
  expect_length(plotList, n = 2)

  plotList <- plotDistributions(
    dtList,
    statusList = statusList,
    xScale = "linear"
  )
  expect_length(plotList, n = 3)
  vdiffr::expect_doppelganger(
    "plotParameterLimits_global_2",
    plotList$distributions_1
  )
})

test_that("plotParameterValuesVsPrior works correctly", {
  plotObject <- plotParameterValuesVsPrior(dtList, statusList = statusList)
  vdiffr::expect_doppelganger("plotParameterValuesVsPrior", plotObject)
})

test_that("plotBestVsStartParameter works correctly", {
  plotObject <- plotBestVsStartParameter(dtList, statusList = statusList)
  vdiffr::expect_doppelganger("plotBestVsStartParameter", plotObject)
})

test_that(".prepareDataForParameterLimits works correctly", {
  result <- .prepareDataForParameterLimits(dtList, statusList)
  expect_true("individuals" %in% names(result))
  expect_true("globals" %in% names(result))
})

test_that(".prepareDataForDistributionPlot works correctly", {
  result <- .prepareDataForDistributionPlot(
    dtList = dtList,
    statusList = statusList,
    zoomOnData = FALSE,
    parameterFilter = NULL,
    xScale = "linear"
  )
  expect_true(all(
    c(
      "name",
      "status",
      "statusParam",
      "statusValue",
      "rangeMin",
      "rangeMax"
    ) %in%
      names(result)
  ))
})


test_that("defaultColorsParameterPlots returns correct default colors", {
  newColors <- c(current = "blue", start = "black", best = "magenta")
  options(ospsuite.BMLM.defaultColors = newColors)
  expect_equal(newColors, defaultColorsParameterPlots())
  options(ospsuite.BMLM.defaultColors = NULL)

  colors <- defaultColorsParameterPlots()
  expect_equal(
    colors,
    c(current = "darkgreen", start = "lightblue", best = "orange")
  )
})

test_that(".getFacetToPlotList works correctly", {
  labelVector <- c("A", "B", "C", "D", "E")
  facets <- .getFacetToPlotList(labelVector, 2, 2)
  expect_equal(facets[[1]], expected = c("A", "B", "C", "D"))
  expect_equal(facets[[2]], expected = c("E"))
})

# Unit tests for .adjustLimitsPlot
test_that(".adjustLimitsPlot adds horizontal lines and formatting", {
  plotData <- data.table(
    statusParam = c(0.2, 0.5, 0.8),
    name = c("param1", "param2", "param3"),
    status = c("best", "current", "start"),
    valueMode = c("global", "global", "global")
  )
  baseplot <- ggplotWithWatermark(plotData) +
    geom_point(aes(y = statusParam, x = name, fill = status))

  colorVec <- defaultColorsParameterPlots()
  result <- .adjustLimitsPlot(baseplot, colorVec, "Test Title")

  expect_s3_class(result, "ggplot")
  expect_equal(result$labels$title, "Test Title")
})

# Unit tests for .preparePlotDataParameterValues
test_that(".preparePlotDataParameterValues creates required columns", {
  result <- .preparePlotDataParameterValues(dtList, statusList)
  expect_true("startParam" %in% names(result))
  expect_true("currentValue" %in% names(result))
  expect_true("bestValue" %in% names(result))
  expect_true("currentParam" %in% names(result))
  expect_true("bestParam" %in% names(result))
})

test_that(".preparePlotDataParameterValues handles empty statusList", {
  emptyStatusList <- list(current = NULL, best = NULL)
  result <- .preparePlotDataParameterValues(dtList, emptyStatusList)
  expect_true("startParam" %in% names(result))
})

# Unit tests for .reshapePlotDataParameterValues
test_that(".reshapePlotDataParameterValues reshapes data correctly", {
  plotData <- .preparePlotDataParameterValues(dtList, statusList)
  result <- .reshapePlotDataParameterValues(plotData)

  expect_true("status" %in% names(result))
  expect_true("statusParam" %in% names(result))
  expect_true("statusValue" %in% names(result))
  expect_true(all(result$status %in% c("start", "current", "best")))
})

# Unit tests for .addLabel
test_that(".addLabel adds unit-based labels", {
  plotData <- .preparePlotDataParameterValues(dtList, statusList)
  result <- .addLabel(plotData, dtList$prior)

  expect_true("label" %in% names(result))
  expect_true(all(nchar(result$label) > 0))
})

test_that(".addLabel handles NULL unitSep", {
  plotData <- .preparePlotDataParameterValues(dtList, statusList)
  result <- .addLabel(plotData, dtList$prior, unitSep = NULL)

  expect_true("label" %in% names(result))
})

test_that(".addLabel handles categorical covariate identifier", {
  testData <- data.table(
    name = c("param1", "param2"),
    categoricCovariate = c("cov1", "cov2"),
    id = c("P1", "P2")
  )
  priorData <- data.table(
    name = c("param1", "param2"),
    categoricCovariate = c("cov1", "cov2"),
    unit = c("mg", "kg")
  )
  result <- .addLabel(
    testData,
    priorData,
    identifier = c("name", "categoricCovariate")
  )

  expect_true("label" %in% names(result))
  expect_true(all(grepl("\\(", result$label)))
})

# Unit tests for .createLineData
test_that(".createLineData generates line data for distributions", {
  hyperParam <- data.table(
    hyperParameter = c("mean", "sd"),
    status = c("best", "best"),
    value = c(1, 0.5),
    displayMin = c(0.5, 0.1),
    displayMax = c(2, 2),
    label = c("param1", "param2")
  )

  result <- .createLineData(hyperParam, xScale = "linear")

  expect_true(nrow(result) > 0)
  expect_true(all(c("x", "value", "status", "label") %in% names(result)))
})

test_that(".createLineData handles log scale", {
  hyperParam <- data.table(
    hyperParameter = "mean",
    status = "best",
    value = 1,
    displayMin = 0.5,
    displayMax = 2,
    label = "param1"
  )

  result <- .createLineData(hyperParam, xScale = "log")

  expect_true(nrow(result) > 0)
  expect_true(all(result$x > 0))
})

# Unit tests for .customizeLegend
test_that(".customizeLegend adds color scale to plot", {
  plotData <- data.table(
    x = 1:10,
    y = 1:10,
    status = rep(c("best", "current"), 5)
  )
  baseplot <- ggplotWithWatermark(plotData, aes(x = x, y = y, color = status))

  colorVec <- defaultColorsParameterPlots()
  result <- .customizeLegend(baseplot, colorVec, aesthetics = "color")

  expect_s3_class(result, "ggplot")
})

test_that(".customizeLegend handles multiple aesthetics", {
  plotData <- data.table(
    x = 1:10,
    y = 1:10,
    status = rep(c("best", "current"), 5)
  )
  baseplot <- ggplotWithWatermark(
    plotData,
    aes(x = x, y = y, color = status, fill = status)
  )

  colorVec <- defaultColorsParameterPlots()
  result <- .customizeLegend(
    baseplot,
    colorVec,
    aesthetics = c("color", "fill")
  )

  expect_s3_class(result, "ggplot")
})

# Unit tests for .generateParameterDistributionPlot
test_that(".generateParameterDistributionPlot generates ggplot", {
  plotData <- .preparePlotDataParameterValues(dtList, statusList)
  dtValues <- plotData[valueMode == PARAMETERTYPE$individual]
  dtValues[, ecdf := seq_len(.N) / .N, by = c("status", "name")]
  dtValues <- .addLabel(dtValues, dtList$prior)

  hyperParam <- data.table(
    hyperParameter = "mean",
    status = "best",
    value = 1,
    displayMin = 0.5,
    displayMax = 2,
    label = "param1",
    hyperDistribution = "norm"
  )

  result <- .generateParameterDistributionPlot(
    dtValues[1:3],
    hyperParam,
    title = "Test",
    xScale = "linear",
    colorScalingVector = defaultColorsParameterPlots(),
    nCols = 2
  )

  expect_s3_class(result, "ggplot")
})

# Unit tests for .createPriorLineData
test_that(".createPriorLineData generates prior line data", {
  priorData <- dtList$prior[distribution != "flat"]

  result <- .createPriorLineData(priorData)

  expect_true(nrow(result) > 0)
  expect_true(all(c("x", "y", "id", "label") %in% names(result)))
})

test_that(".createPriorLineData creates meaningful labels", {
  priorData <- dtList$prior[distribution != "flat"]

  result <- .createPriorLineData(priorData)

  expect_true(all(nchar(result$label) > 0))
})

# Unit tests for .createDistributionTables
test_that(".createDistributionTables builds list with tables", {
  plotData <- .preparePlotDataParameterValues(dtList, statusList)
  dtValues <- plotData[valueMode == PARAMETERTYPE$individual]
  dtValues[, ecdf := seq_len(.N) / .N, by = c("status", "name")]
  dtValues <- .addLabel(dtValues, dtList$prior)

  hyperParam <- data.table(
    hyperParameter = "mean",
    status = "best",
    value = 1,
    displayMin = 0.5,
    displayMax = 2,
    label = "param1",
    hyperDistribution = "norm",
    minValue = 0.1,
    maxValue = 2,
    logTruncationOffset = 0.1,
    name = "param1",
    categoricCovariate = ""
  )

  plotList <- list()
  result <- .createDistributionTables(
    dtList$prior,
    hyperParam,
    dtValues,
    plotList
  )

  expect_type(result, "list")
})
