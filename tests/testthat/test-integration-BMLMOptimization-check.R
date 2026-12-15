# - Run with: RUN_INTEGRATION_TESTS=true
#
# Skip by default to keep unit test suite fast
# but announce snapshots, otherwise devtools:test() will delete them
test_that("announce integration snapshot", {
  snapshotNames <- c(
    "best-vs-start-0.svg",
    "convergence.svg",
    "correlations.svg",
    "distributions-1.svg",
    "individual-1.svg",
    "parameter-values-vs-prior.svg",
    "predicted-vs-observed.svg",
    "predicted-vs-time.svg",
    "residuals-qq.svg"
  )

  # Register expected snapshots BEFORE any skip or expensive setup.
  for (snapshotName in snapshotNames) {
    testthat::announce_snapshot_file(name = snapshotName)
  }
})

# skip_if_not(nzchar(Sys.getenv("RUN_INTEGRATION_TESTS")))
# skip_on_cran()

# Helper function to suppress expected plotting warnings
suppressPlottingWarnings <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (any(grepl(
        "NaNs produced|log-10 transformation|Removed.*rows containing",
        w$message
      ))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# Setup BMLMOptimization object once for all tests
testProj <- createBMLMTestProject(
  analysisSubfolderName = "UC5a",
  loadData = TRUE,
  createScenarios = TRUE,
  configStatus = 2
)

myRun <- BMLMOptimization$new(
  projectConfiguration = testProj$projectConfiguration,
  runName = 'testRun',
  scenarioList = testProj$scenarioList,
  dataObserved = testProj$dataObserved
)

copyOptimizationResults(myRun$outputDir)

# Set graphic defaults
ggplot2::theme_set(ospsuite.plots::theme_osp())
theme_update(legend.position = 'top')

test_that("checkConvergence returns valid plot structure", {
  plotList <- myRun$checkConvergence()

  expect_type(plotList, "list")
  expect_named(plotList, "convergence")
  expect_s3_class(plotList$convergence, "ggplot")

  vdiffr::expect_doppelganger(
    "convergence",
    plotList$convergence
  )

  plotList <- myRun$checkConvergence(
    displayVariablesIndx = c(1),
    nPoints = 3,
    selectionMode = 'last'
  )

  vdiffr::expect_doppelganger(
    "convergence_withInputs",
    plotList$convergence
  )
})

test_that("checkParameterLimits returns valid plot structure", {
  plotList <- myRun$checkParameterLimits()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  vdiffr::expect_doppelganger(
    "individual_1",
    plotList$individual_1
  )

  plotList <- myRun$checkParameterLimits(nCols = 1)
  pb <- ggplot_build(plotList$individual_1)
  expect_equal(max(pb@layout$layout$COL), 1)
})

test_that("checkDistributions returns valid plot structure", {
  plotList <- myRun$checkDistributions()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  vdiffr::expect_doppelganger(
    "distributions_1",
    plotList$distributions_1
  )
})

test_that("checkBestVsStartParameter returns valid plot structure", {
  suppressPlottingWarnings(plotList <- myRun$checkBestVsStartParameter())

  expect_type(plotList, "list")

  vdiffr::expect_doppelganger(
    "best_vs_start_0",
    plotList$best_vs_start_0
  )
})

test_that("checkParameterValuesVsPrior returns valid plot structure", {
  suppressPlottingWarnings(
    {
      plotList <- myRun$checkParameterValuesVsPrior()

      expect_contains(class(plotList), "gg")

      if (length(plotList) > 0) {
        vdiffr::expect_doppelganger(
          "parameter_values_vs_prior",
          plotList
        )
      }
    }
  )
})

test_that("checkPredictedVsTime returns valid plot structure", {
  plotList <- myRun$checkPredictedVsTime()

  expect_type(plotList, "list")

  if (length(plotList) > 0) {
    vdiffr::expect_doppelganger(
      "predicted_vs_time",
      plotList$Plasma_BMLM_po
    )
  }
})

test_that("checkResidualsAsQQ returns valid plot structure", {
  plotList <- myRun$checkResidualsAsQQ()

  expect_type(plotList, "list")
  expect_true(length(plotList) > 0)

  vdiffr::expect_doppelganger(
    "residuals_qq",
    plotList$Plasma
  )
})

test_that("checkPredictedVsObserved returns valid plot structure", {
  suppressPlottingWarnings({
    plotList <- myRun$checkPredictedVsObserved()

    expect_type(plotList, "list")
    expect_true(length(plotList) > 0)

    vdiffr::expect_doppelganger(
      "predicted_vs_observed",
      plotList$Plasma
    )
  })
})

test_that("checkCorrelations returns valid plot structure", {
  plotList <- myRun$checkCorrelations(
    corCut = 0.5,
    pValueCut = 0.1
  )

  expect_type(plotList, "list")

  if ("correlation_fitparameter" %in% names(plotList)) {
    vdiffr::expect_doppelganger(
      "correlations",
      plotList$correlation_fitparameter
    )
  }
})

#xy SCALES ------------------------------
# Test scale parameters for plotting functions
test_that("checkPredictedVsTime with yScale parameter returns valid plot", {
  # Test with log scale
  plotList_log <- suppressPlottingWarnings(myRun$checkPredictedVsTime(
    yScale = "log"
  ))
  expect_type(plotList_log, "list")
  expect_true(length(plotList_log) > 0)
  expect_contains(class(plotList_log[[1]]), "gg")

  # Test with linear scale
  plotList_lin <- suppressPlottingWarnings(myRun$checkPredictedVsTime(
    yScale = "linear"
  ))
  expect_type(plotList_lin, "list")
  expect_true(length(plotList_lin) > 0)
  expect_contains(class(plotList_lin[[1]]), "gg")

  # Verify that log and linear plots are different (proving scale parameter works)
  # Build both plots to verify they were created
  pb_log <- ggplot_build(plotList_log[[1]])
  pb_lin <- ggplot_build(plotList_lin[[1]])

  # Compare the y-axis data - log and linear scales produce different transformed values
  log_data <- pb_log$data[[1]]
  lin_data <- pb_lin$data[[1]]

  # Check that the plots have different data ranges due to scale transformation
  # Log scale compresses large values more than linear scale
  log_y_range <- diff(range(log_data$y, na.rm = TRUE))
  lin_y_range <- diff(range(lin_data$y, na.rm = TRUE))

  # Ranges should be different - this proves the scale parameter affected the plot
  expect_false(isTRUE(all.equal(log_y_range, lin_y_range, tolerance = 1e-6)))
})

test_that("checkPredictedVsObserved with xyScale parameter returns valid plot", {
  suppressPlottingWarnings(
    {
      # Test with log scale
      plotList_log <- myRun$checkPredictedVsObserved(xyScale = "log")
      expect_type(plotList_log, "list")
      expect_true(length(plotList_log) > 0)
      expect_contains(class(plotList_log[[1]]), "gg")

      # Test with linear scale
      plotList_lin <- suppressPlottingWarnings(myRun$checkPredictedVsObserved(
        xyScale = "linear"
      ))
      expect_type(plotList_lin, "list")
      expect_true(length(plotList_lin) > 0)
      expect_contains(class(plotList_lin[[1]]), "gg")

      # Verify that log and linear plots are different (scale parameter affects both axes)
      pb_log <- ggplot_build(plotList_log[[1]])
      pb_lin <- ggplot_build(plotList_lin[[1]])

      # Compare data ranges for both x and y axes/ first layer is identity line
      log_data <- pb_log$data[[2]]
      lin_data <- pb_lin$data[[2]]

      # Log scale should compress both x and y ranges differently than linear
      log_range_sum <- diff(range(log_data$x, na.rm = TRUE)) +
        diff(range(log_data$y, na.rm = TRUE))
      lin_range_sum <- diff(range(lin_data$x, na.rm = TRUE)) +
        diff(range(lin_data$y, na.rm = TRUE))

      # Ranges should be different - this proves the scale parameter affected the plot
      expect_false(isTRUE(all.equal(
        log_range_sum,
        lin_range_sum,
        tolerance = 1e-6
      )))
    }
  )
})

test_that("checkParameterValuesVsPrior with xScale parameter returns valid plot", {
  suppressPlottingWarnings({
    # Test with log scale
    plotList_log <- myRun$checkParameterValuesVsPrior(
      xScale = "log"
    )
    expect_contains(class(plotList_log), "gg")

    # Test with linear scale
    plotList_lin <- myRun$checkParameterValuesVsPrior(
      xScale = "linear"
    )
    expect_contains(class(plotList_lin), "gg")

    # Verify that log and linear plots are different (proving scale parameter works)
    pb_log <- ggplot_build(plotList_log)
    pb_lin <- ggplot_build(plotList_lin)

    # Compare data ranges for x axis
    log_data <- pb_log$data[[1]]
    lin_data <- pb_lin$data[[1]]

    # Log scale should compress x ranges differently than linear
    log_x_range <- diff(range(log_data$x, na.rm = TRUE))
    lin_x_range <- diff(range(lin_data$x, na.rm = TRUE))

    # Ranges should be different - this proves the scale parameter affected the plot
    expect_false(isTRUE(all.equal(log_x_range, lin_x_range, tolerance = 1e-6)))
  })
})

test_that("checkBestVsStartParameter with xyScale parameter returns valid plot", {
  suppressPlottingWarnings({
    # Test with log scale
    plotList_log <- myRun$checkBestVsStartParameter(
      xyScale = "log"
    )
    expect_type(plotList_log, "list")
    expect_true(length(plotList_log) > 0)
    expect_contains(class(plotList_log[[1]]), "gg")

    # Test with linear scale
    plotList_lin <- myRun$checkBestVsStartParameter(
      xyScale = "linear"
    )
    expect_type(plotList_lin, "list")
    expect_true(length(plotList_lin) > 0)
    expect_contains(class(plotList_lin[[1]]), "gg")

    # Verify that log and linear plots are different (proving scale parameter works)
    pb_log <- ggplot_build(plotList_log[[1]])
    pb_lin <- ggplot_build(plotList_lin[[1]])

    # Compare data ranges for both x and y axes
    # first data entry is line of identity
    log_data <- pb_log$data[[2]]
    lin_data <- pb_lin$data[[2]]

    # Log scale should compress both x and y ranges differently than linear
    log_range_sum <- diff(range(log_data$x, na.rm = TRUE)) +
      diff(range(log_data$y, na.rm = TRUE))
    lin_range_sum <- diff(range(lin_data$x, na.rm = TRUE)) +
      diff(range(lin_data$y, na.rm = TRUE))

    # Ranges should be different - this proves the scale parameter affected the plot
    expect_false(isTRUE(all.equal(
      log_range_sum,
      lin_range_sum,
      tolerance = 1e-6
    )))
  })
})


# ===== INVALID PARAMETER TESTS =====
test_that("checkPredictedVsTime with invalid yScale parameter errors", {
  expect_error(
    myRun$checkPredictedVsTime(yScale = "invalid"),
    'should be one of "log", "linear"'
  )
})

test_that("checkPredictedVsObserved with invalid xyScale parameter errors", {
  expect_error(
    myRun$checkPredictedVsObserved(xyScale = "invalid"),
    'should be one of "log", "linear"'
  )
})

test_that("checkParameterValuesVsPrior with invalid xScale parameter errors", {
  expect_error(
    myRun$checkParameterValuesVsPrior(xScale = "invalid"),
    'should be one of "log", "linear"'
  )
})

test_that("checkBestVsStartParameter with invalid xyScale parameter errors", {
  expect_error(
    myRun$checkBestVsStartParameter(xyScale = "invalid"),
    'should be one of "log", "linear"'
  )
})


# ===== LAYOUT PARAMETER TESTS =====
test_that("checkParameterLimits with nRows parameter adjusts layout", {
  plotList <- myRun$checkParameterLimits(nRows = 1)
  pb <- ggplot_build(plotList[[1]])
  expect_equal(max(pb$layout$layout$COL), 2)
})

test_that("checkDistributions with nCols and nRows parameters adjusts layout", {
  plotList <- myRun$checkDistributions(nCols = 1, nRows = 2)
  expect_true(length(plotList) > 0)
  if (length(plotList) > 0) {
    pb <- ggplot_build(plotList[[1]])
    expect_equal(max(pb$layout$layout$COL), 1)
  }
})

test_that("checkBestVsStartParameter with nCols and nRows parameters adjusts layout", {
  plotList <- myRun$checkBestVsStartParameter(nCols = 1, nRows = 2)
  expect_true(length(plotList) > 0)
  if (length(plotList) > 0) {
    pb <- ggplot_build(plotList[[1]])
    expect_equal(max(pb$layout$layout$COL), 1)
  }
})

test_that("checkPredictedVsTime with nCols parameter adjusts layout", {
  plotList <- myRun$checkPredictedVsTime(nCols = 1)
  expect_true(length(plotList) > 0)
  if (length(plotList) > 0) {
    pb <- ggplot_build(plotList[[1]])
    expect_equal(max(pb$layout$layout$COL), 1)
  }
})

test_that("checkPredictedVsObserved with nCols parameter adjusts layout", {
  suppressPlottingWarnings({
    plotList <- myRun$checkPredictedVsObserved(nCols = 1)
    expect_true(length(plotList) > 0)
    if (length(plotList) > 0) {
      pb <- ggplot_build(plotList[[1]])
      expect_equal(max(pb$layout$layout$COL), 1)
    }
  })
})

test_that("checkResidualsAsQQ with nCols parameter adjusts layout", {
  suppressPlottingWarnings({
    plotList <- myRun$checkResidualsAsQQ(nCols = 1)
    expect_true(length(plotList) > 0)
    if (length(plotList) > 0) {
      pb <- ggplot_build(plotList[[1]])
      expect_equal(max(pb$layout$layout$COL), 1)
    }
  })
})

# ===== FILTERING PARAMETER TESTS =====
test_that("checkPredictedVsTime with filterOutputPathId reduces results", {
  plotList_all <- myRun$checkPredictedVsTime()
  plotList_filtered <- myRun$checkPredictedVsTime(filterOutputPathId = "Plasma")

  expect_true(length(plotList_filtered) <= length(plotList_all))
  expect_true(
    "Plasma" %in%
      names(plotList_filtered) ||
      length(plotList_filtered) == 0 ||
      grepl("Plasma", names(plotList_filtered)[1])
  )
})

test_that("checkPredictedVsObserved with filterOutputPathId reduces results", {
  suppressPlottingWarnings({
    plotList_all <- myRun$checkPredictedVsObserved()
    plotList_filtered <- myRun$checkPredictedVsObserved(
      filterOutputPathId = "Plasma"
    )

    expect_true(length(plotList_filtered) <= length(plotList_all))
  })
})

test_that("checkResidualsAsQQ with filterOutputPathId reduces results", {
  plotList_all <- myRun$checkResidualsAsQQ()
  plotList_filtered <- myRun$checkResidualsAsQQ(filterOutputPathId = "Plasma")

  expect_true(length(plotList_filtered) <= length(plotList_all))
})

test_that("checkDistributions with parameterFilter for global parameter errors", {
  # Lipophilicity is a global parameter (not distributed)
  expect_error(
    myRun$checkDistributions(parameterFilter = "Lipophilicity"),
    "No distributed parameters"
  )
})

test_that("checkDistributions with parameterFilter for distributed parameter returns results", {
  # Ontogeny factor is a distributed individual parameter
  plotList_filtered <- myRun$checkDistributions(
    parameterFilter = "Ontogeny factor"
  )

  expect_true(length(plotList_filtered) > 0)
  expect_contains(class(plotList_filtered[[1]]), "gg")
})

test_that("checkBestVsStartParameter with parameterFilter reduces results", {
  plotList_all <- myRun$checkBestVsStartParameter()
  plotList_filtered <- myRun$checkBestVsStartParameter(
    parameterFilter = "Lipophilicity"
  )

  expect_true(length(plotList_filtered) <= length(plotList_all))
})

# ===== DISPLAY/BOOLEAN PARAMETER TESTS =====
test_that("checkPredictedVsObserved with addRegression parameter affects plot layers", {
  suppressPlottingWarnings({
    plotList_with <- myRun$checkPredictedVsObserved(addRegression = TRUE)
    expect_true(length(plotList_with) > 0)
    expect_contains(class(plotList_with[[1]]), "gg")

    pb_with <- ggplot_build(plotList_with$Plasma)

    plotList_without <- myRun$checkPredictedVsObserved(addRegression = FALSE)
    expect_true(length(plotList_without) > 0)
    expect_contains(class(plotList_without[[1]]), "gg")

    pb_without <- ggplot_build(plotList_without$Plasma)

    # plot with has one data layer more
    expect_true(length(pb_with@data) > length(pb_without@data))
  })
})

test_that("checkResidualsAsQQ with excludeCensored parameter affects data", {
  plotList_all <- myRun$checkResidualsAsQQ(excludeCensored = FALSE)
  expect_true(length(plotList_all) > 0)

  pb_all <- ggplot_build(plotList_all$Plasma)

  plotList_excluded <- myRun$checkResidualsAsQQ(excludeCensored = TRUE)
  expect_true(length(plotList_excluded) > 0)

  pb_excluded <- ggplot_build(plotList_excluded$Plasma)

  expect_true(nrow(pb_all@data[[1]]) > nrow(pb_excluded@data[[2]]))
})

test_that("checkDistributions with zoomOnData parameter affects axis limits", {
  plotList_zoom_off <- suppressPlottingWarnings(myRun$checkDistributions(
    zoomOnData = FALSE
  ))
  expect_true(length(plotList_zoom_off) > 0)

  pb_off <- ggplot_build(plotList_zoom_off[[1]])
  range_off <- pb_off@layout$panel_scales_x[[1]]$range$range

  plotList_zoom_on <- suppressPlottingWarnings(myRun$checkDistributions(
    zoomOnData = TRUE
  ))
  expect_true(length(plotList_zoom_on) > 0)

  pb_on <- ggplot_build(plotList_zoom_on[[1]])
  range_on <- pb_on@layout$panel_scales_x[[1]]$range$range

  expect_all_false(range_off == range_on)
})

# ===== SELECTION/NUMERIC PARAMETER TESTS =====

test_that("checkConvergence with selectionMode parameter returns valid plot", {
  plotList_last <- myRun$checkConvergence(selectionMode = "last")
  expect_type(plotList_last, "list")
  expect_true(length(plotList_last) > 0)

  plotList_first <- myRun$checkConvergence(selectionMode = "first")
  expect_type(plotList_first, "list")
  expect_true(length(plotList_first) > 0)

  plotList_random <- myRun$checkConvergence(selectionMode = "random")
  expect_type(plotList_random, "list")
  expect_true(length(plotList_random) > 0)

  expect_error(
    plotList_invalid <- myRun$checkConvergence(selectionMode = "invalid"),
    "should be one of"
  )
})


test_that("checkCorrelations with method parameter returns valid results", {
  plotList_spearman <- suppressPlottingWarnings(myRun$checkCorrelations(
    method = "spearman"
  ))
  expect_type(plotList_spearman, "list")

  plotList_pearson <- suppressPlottingWarnings(myRun$checkCorrelations(
    method = "pearson"
  ))
  expect_type(plotList_pearson, "list")
})

test_that("checkCorrelations with statusToShow parameter affects results", {
  plotList_best <- myRun$checkCorrelations(
    statusToShow = "best"
  )
  expect_type(plotList_best, "list")

  data_best <- plotList_best$correlation_fitparameter@data

  plotList_current <- myRun$checkCorrelations(
    statusToShow = "current"
  )
  expect_type(plotList_current, "list")

  data_current <- plotList_current$correlation_fitparameter@data

  expect_all_false(
    data_best[['Ontogeny factor']] == data_current[['Ontogeny factor']]
  )

  expect_error(
    myRun$checkCorrelations(statusToShow = "invalid"),
    "should be one of"
  )
})

test_that("checkCorrelations with corCut and pValueCut parameters filters results", {
  plotList_loose <- myRun$checkCorrelations(
    corCut = 0.1,
    pValueCut = 0.5
  )
  expect_type(plotList_loose, "list")

  plotList_strict <- myRun$checkCorrelations(
    corCut = 0.9,
    pValueCut = 0.01
  )
  expect_type(plotList_strict, "list")

  expect_true(length(plotList_strict) < length(plotList_loose))
})


test_that("preparePopulationForCorrelationCheck returns valid structure", {
  result <- preparePopulationForCorrelationCheck(
    scenarioList = testProj$scenarioList,
    dtMappedPaths = data.table(linkedParameters = character(0))
  )

  expect_contains(names(result), c("numerics", "factors"))
})
