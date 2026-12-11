#' @title BMLMOptimization
#' @docType class
#' @description Manage Bayesian Mixed-effects population PKPD optimization workflows.
#' This class encapsulates the complete functionality for performing BMLM (Bayesian
#' Mixed-effects population) optimization. It manages project configuration, output
#' directories, logging, and optimization processes from initialization through results
#' export.
#'
#' @details
#' ## Workflow
#' Typical usage follows this sequence:
#' 1. **Initialize**: Create instance with `BMLMOptimization$new()`
#' 2. **Evaluate**: Call `evaluateInitialValues()` to test initial parameter values
#' 3. **Optimize**: Call `startOptimization()` to run the optimization
#' 4. **Check**: Use `check*()` methods to visualize results (e.g., `checkPredictedVsTime()`,
#'    `checkResidualsAsQQ()`, `checkCorrelations()`)
#' 5. **Export**: Call `export*()` or `reconstruct*()` methods to save results (e.g., `exportModelParametersToConfigTables()`,
#'    `exportIndividualValuesToConfigTable()`, `reconstructBMLMConfiguration()`)
#'
#' ## Outputs
#' Results are saved to `$outputDir`:
#' - `.csv` files: data tables (prior, start values, mapped paths)
#' - `.RDS` files: optimization status and results
#' - `.txt` files: optimization log
#' - Plots (via check* methods): printed to console/viewer
#'
#' @examples
#' \dontrun{
#' # Initialize optimization run
#' myRun <- BMLMOptimization$new(
#'   projectConfiguration = config,
#'   runName = "MyOptimization",
#'   scenarioList = scenarios,
#'   dataObserved = observed_data,
#'   seed = 1234
#' )
#'
#' # Evaluate initial values
#' myRun$evaluateInitialValues()
#'
#' # Run optimization in background
#' myRun$startOptimization(projectConfiguration = config)
#'
#' # Check results with plots
#' myRun$checkPredictedVsTime()
#' myRun$checkResidualsAsQQ()
#' myRun$checkCorrelations()
#'
#' # Export optimized population
#' myRun$exportResultAsPopulation(projectConfiguration = config)
#' }
#'
#' @export
BMLMOptimization <- R6::R6Class(
  "BMLMOptimization",
  cloneable = FALSE,
  # active---------------
  active = list(
    #' @field runName Identifier of optimization run.
    runName = function() {
      return(private$.runName)
    },
    #' @field outputDir Output directory for optimization results.
    outputDir = function() {
      return(private$.outputDir)
    },
    #' @field status Status of the optimization run.
    status = function() {
      return(private$.status)
    },
    #' @field dtList Data list containing prior, start values, and mapped paths.
    dtList = function() {
      return(private$.dtList)
    }
  ),
  # public---------------
  public = list(
    #' Initialize BMLMOptimization
    #'
    #' Creates a new BMLMOptimization object and sets up the optimization environment.
    #' This validates all inputs and prepares directories and data structures for optimization.
    #'
    #' @param projectConfiguration A ProjectConfiguration object from ospsuite.reportingframework
    #'   containing project paths and configuration file locations. Must have a valid BMLM
    #'   configuration file.
    #' @param runName A character string identifying this optimization run (e.g., "Run1", "Opt_v2").
    #'   Used as folder name in output directory and default name for exported scenarios/populations.
    #' @param scenarioList A named list of Scenario objects from ospsuite package representing
    #'   the model scenarios to optimize (e.g., different dose levels, formulations).
    #' @param dataObserved A data.table containing the observed data to fit. Must have columns:
    #'   scenario, outputPathId, group, individualId, xValues, yValues, isCensored, etc.
    #' @param seed A numeric value to initialize the random number generator for reproducibility
    #'   (default = 1234).
    #'
    #' @return An invisible reference to the BMLMOptimization object.
    #'
    #' @details
    #' The initialize method performs several checks:
    #' - Validates that project has BMLM configuration
    #' - Checks scenario list is valid and non-empty
    #' - Verifies output directory (creates if needed, recovers from previous runs if present)
    #' - Loads or creates parameter definitions (prior, start values, mapped paths)
    #'
    #' On first run, it generates initial parameter values and configuration tables.
    #' On subsequent runs with same `runName`, it recovers the previous state.
    #'
    #' @examples
    #' \dontrun{
    #' myRun <- BMLMOptimization$new(
    #'   projectConfiguration = config,
    #'   runName = "FirstOptimization",
    #'   scenarioList = my_scenarios,
    #'   dataObserved = my_data
    #' )
    #' }
    initialize = function(
      projectConfiguration,
      runName,
      scenarioList,
      dataObserved,
      filename = "BMLMConfiguration.xlsx",
      seed = 1234
    ) {
      # Check output directory status to determine if we need configuration file
      private$.runName <- runName
      private$.scenarioList <- scenarioList
      private$.validateScenarioList()
      private$.manageOutputDirectory(projectConfiguration)

      dirStatus <- private$.checkOutputDirectory()

      # Only use filename if directory is new or empty
      if (dirStatus %in% c("new", "empty")) {
        # Validate that configuration file exists in configurations folder
        configPath <- file.path(
          projectConfiguration$configurationsFolder,
          basename(filename)
        )
        if (!file.exists(configPath)) {
          stop(
            messages$errorNoBMLMConfigurationAtPath(configPath),
          )
        }

        # Prepare dtList BEFORE creating directory (fail-fast)
        callDetails <- paste(
          "Configuration Call:\n",
          "      BMLM Configuration file: ",
          filename,
          "\n",
          "      scenarios: ",
          paste(names(scenarioList), collapse = ", "),
          "\n",
          "      dataObserved: ",
          deparse(substitute(dataObserved)),
          "\n",
          "      seed: ",
          seed,
          "\n",
          sep = ""
        )

        dtList <- .createDtList(
          projectConfiguration = projectConfiguration,
          bMLMConfigurationFile = configPath,
          scenarioList = scenarioList,
          dataObserved = dataObserved,
          seed = seed
        )
      } else if (dirStatus == "valid") {
        # Warn if filename provided but using existing directory
        if (!is.null(filename)) {
          warning(messages$warningBMLMConfigurationIgnored(self$outputDir))
        }
        # Reload from existing directory
        dtList <- loadListsForRun(self$outputDir, self$runName)
      } else if (dirStatus == "corrupt") {
        # Crash on corrupt directory
        stop(messages$errorOutputDirectoryCorrupt(self$outputDir))
      }

      # NOW create output directory (after dtList preparation)
      private$.createOutputDirectory(projectConfiguration)

      # Save data and set status (only if fresh)
      if (dirStatus != "valid") {
        private$.logToOutputDirectory(
          message = callDetails
        )
        .saveDataTablesAsCSV(dtList = dtList, outputDir = self$outputDir)
        private$.setStatus(RUNSTATUS$initialized)

        # Create version file in output directory
        private$.stampBMLMVersionToOutputDir()

        # Save initial configuration as JSON for reconstruction
        private$.saveInitialConfigAsJson(configPath)
      }

      # Process dtList
      for (iList in names(dtList)) {
        if ("categoricCovariate" %in% names(dtList[[iList]])) {
          dtList[[iList]][,
            categoricCovariate := as.character(categoricCovariate)
          ]
          dtList[[iList]][is.na(categoricCovariate), categoricCovariate := ""]
        }
      }
      private$.dtList <- dtList
    },
    #' Clean up the status of the optimization run
    #'
    #' This method checks the status of the optimization run and updates it accordingly.
    #'
    #' @return An invisible reference to the BMLMOptimization object.
    cleanUpStatus = function() {
      # initialized ?
      necessaryFiles <- c(
        "data.csv",
        "mappedPaths.csv",
        "prior.csv",
        "startValues.csv"
      )
      if (any(!file.exists(file.path(self$outputDir, necessaryFiles)))) {
        message(messages$statusRunCorrupt())
        private$.setStatus("corrupt")
        return(invisible())
      }

      # does it run in the background ?
      if (!is.null(private$.jobId)) {
        jobStatus <- rstudioapi::jobGetState(private$.jobId)
        if (jobStatus %in% c("running", "queued")) {
          message(messages$statusRunning())
          private$.setStatus(RUNSTATUS$running)
          return(invisible())
        }
      }

      # check if final result exist
      if (file.exists(file.path(self$outputDir, "result.RDS"))) {
        message(messages$statusFinalized())
        private$.setStatus("finalized")
        return(invisible())
      }

      # check if temporary result exist
      if (file.exists(file.path(self$outputDir, "convergence.csv"))) {
        message(messages$statusPartialResults())
        message(
          "Before restarting the optimization please ensure that the job is not still running."
        )
        private$.setStatus(RUNSTATUS$stopped)
        return(invisible())
      }

      # if nothing else it must be Initialized
      message(messages$statusInitialized())
      private$.setStatus(RUNSTATUS$initialized)
      return(invisible())
    },
    #' Print properties and status of the BMLMOptimization object
    #'
    #' @description  This method prints the current properties and status of the BMLMOptimization object to the console.
    print = function() {
      ospsuite.utils::ospPrintClass(self)

      status <- NULL
      tryCatch(
        {
          status <- private$.loadStatus()
        },
        error = function(e) {
          # Status file may not exist yet, ignore
        }
      )

      ospsuite.utils::ospPrintItems(list(
        Run = self$runName,
        Status = status,
        OutputDirectory = self$outputDir
      ))
      invisible(self)
    },
    #' This function exports individual results to a PKML file for a specified individual ID across scenarios.
    #'
    #' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including paths for saving PKML files.
    #' @param individualId A string representing the ID of the individual whose results will be exported.
    exportIndividualResultsToPkml = function(
      projectConfiguration,
      individualId
    ) {
      individualId <- as.character(individualId)
      checkmate::assertCharacter(individualId, len = 1)
      checkmate::assertNames(
        individualId,
        subset.of = unique(private$.dtList$data$individualId)
      )

      statusList <- private$.loadOptimStatusList(statusTypes = "best")
      if (is.null(statusList)) {
        message(messages$messageExportInitialValues())
        scalingMethod <- SCALINGMETHOD$hardBounds
        params <- .getParams(
          dtPrior = private$.dtList$prior,
          dtStartValues = private$.dtList$startValues,
          optimizationGroup = "both",
          scalingMethod = scalingMethod
        )
      } else {
        params <- statusList$best$params
        scalingMethod <- statusList$best$scalingMethod
      }
      private$.dtList <- .setParameterToTables(
        dtList = private$.dtList,
        params = params,
        scalingMethod = scalingMethod
      )

      .exportIndividualResultsToPkml(
        projectConfiguration = projectConfiguration,
        scenarioList = private$.scenarioList,
        dtList = private$.dtList,
        outputDir = self$outputDir,
        individualId = individualId
      )

      return(invisible())
    },
    #' Export Individual Values to Configuration Table
    #'
    #' Creates a run-specific Individuals.xlsx file containing optimized individual parameter values.
    #' Preserves original individual IDs while maintaining links to observed data, and filters
    #' to include only individuals used in this optimization run.
    #'
    #' @param projectConfiguration A ProjectConfiguration object containing project paths.
    #'
    #' @return Path to the new `Individuals_<runName>.xlsx` file (invisibly).
    #'
    #' @details
    #' This function creates a separate file named `Individuals_<runName>.xlsx` in the same
    #' directory as the original Individuals.xlsx. The new file contains:
    #' - Individual parameter sheets with original IDs (e.g., "Ind1", "Ind2") preserving observedData links
    #' - Filtered IndividualBiometrics sheet with only optimized individuals
    #' - Updated VirtualTwinPopulation sheet with run-specific population names
    #'
    #' Original individuals and files remain unchanged.
    #'
    #' For complete export workflow and scenario configuration examples, see the
    #' "Exporting Optimization Results" vignette: `vignette("05-exporting-results")`
    exportIndividualValuesToConfigTable = function(projectConfiguration) {
      private$.logToOutputDirectory(
        message = "Starting: Export Individual Values to Individuals File"
      )

      statusList <- private$.loadOptimStatusList(statusTypes = "best")
      if (is.null(statusList)) {
        private$.logToOutputDirectory(
          message = "  No optimization results found, skipping export"
        )
        return(invisible())
      }

      private$.dtList <- .setParameterToTables(
        dtList = private$.dtList,
        params = statusList$best$params,
        scalingMethod = statusList$best$scalingMethod
      )

      newFile <- .exportIndividualValuesToConfigTable(
        projectConfiguration = projectConfiguration,
        scenarioList = private$.scenarioList,
        dtList = private$.dtList,
        runName = self$runName
      )

      private$.logToOutputDirectory(
        message = sprintf(
          "Completed: Individual file created at %s",
          newFile
        )
      )

      return(invisible(newFile))
    },
    #' Export Model Parameters to Configuration Tables
    #'
    #' Exports optimized global parameters, hyperparameter medians, and hyperparameter distributions
    #' to ModelParameters.xlsx and Populations.xlsx. These exports support multiple use cases including
    #' creating representative individuals and populations with fitted variability.
    #'
    #' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including the path to the model parameters file.
    #' @param overwrite A boolean indicating whether to overwrite an existing sheet (default: FALSE).
    #'
    #' @details
    #' This function creates three types of sheets in the configuration files:
    #' - Global parameters sheet: Fixed parameters applied to all individuals
    #' - Median parameters sheet: Typical (50th percentile) values for creating representative individuals
    #' - Distribution sheet: Complete hyperparameter distributions for population sampling
    #'
    #' For complete export workflow and scenario configuration examples, see the
    #' "Exporting Optimization Results" vignette: `vignette("05-exporting-results")`
    exportModelParametersToConfigTables = function(
      projectConfiguration,
      overwrite = FALSE
    ) {
      private$.logToOutputDirectory(
        message = "Starting: Export Model Parameters (Global, Medians, Distributions)"
      )

      statusList <- private$.loadOptimStatusList(statusTypes = "best")
      if (is.null(statusList)) {
        private$.logToOutputDirectory(
          message = "  No optimization results found, skipping export"
        )
        return(invisible())
      }

      private$.dtList <- .setParameterToTables(
        dtList = private$.dtList,
        params = statusList$best$params,
        scalingMethod = statusList$best$scalingMethod
      )

      .exportModelParametersToConfigTables(
        projectConfiguration = projectConfiguration,
        dtList = private$.dtList,
        sheetName = self$runName,
        overwrite = overwrite
      )

      private$.logToOutputDirectory(
        message = "Completed: Model parameters exported to ModelParameters.xlsx and Populations.xlsx"
      )

      return(invisible(NULL))
    },
    #' This function exports global parameters from the provided data table to a new sheet in the model parameters Excel file.
    #'
    #' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including the path to the model parameters file.
    #' @param dtList A list of data.tables containing the prior values.
    #' @param runName A string representing the name of the run.
    #' @param overwrite A boolean indicating whether to overwrite an existing sheet.
    exportHyperParametersToConfigTables = function(
      projectConfiguration,
      overwrite = FALSE
    ) {
      statusList <- private$.loadOptimStatusList(statusTypes = "best")
      if (is.null(statusList)) {
        return(invisible())
      }

      private$.dtList <- .setParameterToTables(
        dtList = private$.dtList,
        params = statusList$best$params,
        scalingMethod = statusList$best$scalingMethod
      )

      exportHyperParametersToConfigTables(
        projectConfiguration = projectConfiguration,
        dtList = private$.dtList,
        runName = self$runName,
        overwrite = overwrite
      )

      return(invisible(NULL))
    },
    #' Reconstruct BMLM Configuration from Optimization Results
    #'
    #' Reconstructs a BMLMConfiguration.xlsx file from optimization results stored in the output directory.
    #' This creates a new configuration file with final optimized parameter values that can be used
    #' as a template for subsequent optimizations.
    #'
    #' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including paths to Excel files.
    #' @param filename Character string specifying the name of the BMLMConfiguration.xlsx file to create (default: "BMLMConfiguration.xlsx").
    #' @param overwrite Logical indicating whether to overwrite an existing BMLMConfiguration.xlsx file (default: FALSE).
    #'
    #' @details
    #' This function:
    #' 1. Creates/refreshes BMLMConfiguration.xlsx in the configurations folder via addBMLMPConfiguration()
    #' 2. Loads configuration from optimization output directory (CSV files)
    #' 3. Retrieves best optimization results
    #' 4. Updates the configuration file with final optimized parameter values
    #' 5. Saves Prior and IndividualStartValues sheets with final values
    #'
    #' The outputDir is the source of truth for run state; the configuration file is derived from it.
    #'
    #' For complete export workflow information, see the
    #' "Exporting Optimization Results" vignette: `vignette("05-exporting-results")`
    #'
    #' @return Invisible NULL. Creates/updates BMLMConfiguration.xlsx in projectConfiguration$configurationsFolder.
    #'
    #' @examples
    #' \dontrun{
    #' # After optimization completes
    #' myRun$reconstructBMLMConfiguration(projectConfiguration)
    #' # Now BMLMConfiguration.xlsx has final optimized values
    #' # and can be used as template for next optimization
    #' }
    reconstructBMLMConfiguration = function(
      projectConfiguration,
      filename = "BMLMConfiguration.xlsx",
      overwrite = FALSE
    ) {
      # Setup target configuration file path
      configPath <- file.path(
        projectConfiguration$configurationsFolder,
        filename
      )
      if (!overwrite && file.exists(configPath)) {
        stop('File exists, use different `filename` or set `overwrite` TRUE')
      }

      # Check if initial config JSON snapshot exists
      jsonPath <- file.path(self$outputDir, BMLM_INITIAL_CONFIG_FILENAME)
      if (!file.exists(jsonPath)) {
        private$.logToOutputDirectory(
          message = "  No initial configuration snapshot found, skipping reconstruction"
        )
        return(invisible())
      }

      tryCatch(
        {
          # Load initial config JSON snapshot (preserves all columns, comments, definitions)
          configStructure <- jsonlite::fromJSON(
            jsonPath,
            simplifyVector = FALSE
          )

          # Convert JSON structure to dataframes
          configDataFrames <- ospsuite.reportingframework:::.rfWorkbookListStructureToDataFrames(
            configStructure
          )

          # Get best optimization results
          statusList <- private$.loadOptimStatusList(statusTypes = "best")
          if (is.null(statusList)) {
            warning(messages$warningNoOptimizationResultsForReconstruction())
          } else {
            # Load current configuration from outputDir CSVs
            dtList <- loadListsForRun(self$outputDir, self$runName)

            # Update dtList with best parameters
            dtList <- .setParameterToTables(
              dtList = dtList,
              params = statusList$best$params,
              scalingMethod = statusList$best$scalingMethod
            )

            # Update dataframes with final values while preserving structure
            if ("Prior" %in% names(configDataFrames)) {
              configDataFrames$Prior <- .updateDataFrameWithFinalValues(
                originalDf = configDataFrames$Prior,
                dtValues = dtList$prior
              )
            }

            if ("IndividualStartValues" %in% names(configDataFrames)) {
              configDataFrames$IndividualStartValues <- .updateDataFrameWithFinalValues(
                originalDf = configDataFrames$IndividualStartValues,
                dtValues = dtList$startValues
              )
            }
          }

          # Copy empty template to target (pristine formatting)
          file.copy(
            BMLM_CONFIG_TEMPLATE_PATH,
            configPath,
            overwrite = overwrite
          )

          # Load template workbook and update with reconstructed data
          wb <- openxlsx::loadWorkbook(configPath)

          for (sheetName in names(configDataFrames)) {
            if (sheetName %in% wb$sheet_names) {
              ospsuite.reportingframework::xlsxWriteData(
                wb = wb,
                sheetName = sheetName,
                dt = configDataFrames[[sheetName]]
              )
            }
          }

          # Save updated workbook
          openxlsx::saveWorkbook(wb, configPath, overwrite = TRUE)
        },
        error = function(e) {
          private$.logToOutputDirectory(
            message = paste0(
              "Error reconstructing configuration: ",
              e$message
            )
          )
        }
      )

      return(invisible(NULL))
    },
    #' Get Current Configuration Table
    #'
    #' Retrieves the current parameter configuration from the BMLM configuration Excel file,
    #' including final optimized values if optimization has completed.
    #'
    #' @param projectConfiguration A ProjectConfiguration object containing project paths.
    #' @param sheetName A character string specifying which sheet to retrieve: "Prior" or "IndividualStartValues"
    #'   (default = "Prior").
    #'
    #' @return A data.table containing the configuration data with columns for parameter name,
    #'   distribution, value, and other configuration details.
    #'
    #' @details
    #' This method reads configuration from the BMLM configuration file and merges it with
    #' final optimized values from the most recent optimization run (if available).
    #' Useful for reviewing parameter estimates after optimization.
    getCurrentConfigTable = function(
      projectConfiguration,
      sheetName = c("Prior", "IndividualStartValues")
    ) {
      sheetName <- match.arg(sheetName)

      statusList <- private$.loadOptimStatusList(statusTypes = "best")
      if (is.null(statusList)) {
        return(invisible())
      }

      private$.dtList <- .setParameterToTables(
        dtList = private$.dtList,
        params = statusList$best$params,
        scalingMethod = statusList$best$scalingMethod
      )

      dt <- getCurrentConfigTable(
        projectConfiguration = projectConfiguration,
        dtList = private$.dtList,
        sheetName = sheetName
      )

      return(dt)
    },
    #' Check Residuals as QQ Plot
    #'
    #' Generates Q-Q plots to assess normality of residuals. Points should follow
    #' the diagonal line if residuals are normally distributed.
    #' Plots are displayed in the viewer and printed to the console.
    #'
    #' @param nCols An integer specifying the number of columns for the plot grid (default = 2).
    #' @param filterOutputPathId Optional character vector of output path IDs to include.
    #'   If NULL (default), all paths are plotted.
    #' @param filterScenarioName Optional character vector of scenario names to include.
    #'   If NULL (default), all scenarios are plotted.
    #' @param excludeCensored A logical indicating whether to exclude censored observations
    #'   (default = TRUE).
    #' @param ... Additional arguments passed to underlying plotting functions.
    #'
    #' @return Invisibly returns a list of ggplot objects (one per output path).
    #'
    #' @details
    #' Q-Q plots are useful for diagnosing deviations from normality in model residuals.
    #' Censored data are excluded by default since they cannot have residuals.
    checkResidualsAsQQ = function(
      nCols = 2,
      excludeCensored = TRUE,
      filterOutputPathId = NULL,
      filterScenarioName = NULL,
      ...
    ) {
      private$.checkResiduals(
        plotFunction = plotResidualsAsQQ,
        nCols = nCols,
        excludeCensored = excludeCensored,
        filterOutputPathId = filterOutputPathId,
        filterScenarioName = filterScenarioName,
        ...
      )
    },
    #' Check Residuals vs Time
    #'
    #' This method generates residuals vs time plots to visualize the residuals over time.
    #'
    #' @param nCols An integer specifying the number of columns for the facet wrap. (Default = 2)
    #' @param filterOutputPathId vector with outputPathIds to plot, if NULL (default) all are selected
    #' @param filterScenarioName vector with scenarios to plot, if NULL (default) all are selected
    #' @param excludeCensored A logical value indicating whether to exclude censored data (default is FALSE).
    #' @param ... Additional arguments passed to the plot function.
    #'
    #' @return An invisible reference to the BMLMOptimization object.
    checkResidualsVsTime = function(
      nCols = 2,
      excludeCensored = TRUE,
      filterOutputPathId = NULL,
      filterScenarioName = NULL,
      ...
    ) {
      private$.checkResiduals(
        plotFunction = plotResidualsVsTime,
        nCols = nCols,
        excludeCensored = excludeCensored,
        filterOutputPathId = filterOutputPathId,
        filterScenarioName = filterScenarioName,
        ...
      )
    },
    #' Check Residuals as Distribution
    #'
    #' This method generates histogram plots of the residuals to visualize their distribution.
    #'
    #' @param nCols An integer specifying the number of columns for the facet wrap. (Default = 2)
    #' @param filterOutputPathId vector with outputPathIds to plot, if NULL (default) all are selected
    #' @param filterScenarioName vector with scenarios to plot, if NULL (default) all are selected
    #' @param excludeCensored A logical value indicating whether to exclude censored data (default is FALSE).
    #' @param ... Additional arguments passed to the plot function.
    #'
    #' @return An invisible reference to the BMLMOptimization object.
    checkResidualDistribution = function(
      nCols = 2,
      excludeCensored = TRUE,
      filterOutputPathId = NULL,
      filterScenarioName = NULL,
      ...
    ) {
      private$.checkResiduals(
        plotFunction = plotResidualsDistribution,
        nCols = nCols,
        excludeCensored = excludeCensored,
        filterOutputPathId = filterOutputPathId,
        filterScenarioName = filterScenarioName,
        ...
      )
    },
    #' Check Residuals as Histogram
    #'
    #' This method generates histogram plots of the residuals to visualize their distribution.
    #'
    #' @param nCols An integer specifying the number of columns for the facet wrap. (Default = 2)
    #' @param filterOutputPathId vector with outputPathIds to plot, if NULL (default) all are selected
    #' @param filterScenarioName vector with scenarios to plot, if NULL (default) all are selected
    #' @param excludeCensored A logical value indicating whether to exclude censored data (default is FALSE).
    #' @param ... Additional arguments passed to the plot function.
    #'
    #' @return An invisible reference to the BMLMOptimization object.
    checkResidualsAsHistogram = function(
      nCols = 2,
      excludeCensored = TRUE,
      filterOutputPathId = NULL,
      filterScenarioName = NULL,
      ...
    ) {
      private$.checkResiduals(
        plotFunction = plotResidualsAsHistogram,
        nCols = nCols,
        excludeCensored = excludeCensored,
        filterOutputPathId = filterOutputPathId,
        filterScenarioName = filterScenarioName,
        ...
      )
    },
    #' Check Predicted vs Observed
    #'
    #' Generates scatter plots of predicted versus observed values with optional regression lines.
    #' Plots are displayed in the viewer and printed to the console.
    #'
    #' @param addRegression A logical indicating whether to include regression lines (default = TRUE).
    #' @param xyScale A character string specifying the scale for x and y axes.
    #'   Options: "log", "lin" (default is based on SCALING options).
    #' @param nCols An integer specifying the number of columns for the plot grid (default = 2).
    #' @param filterOutputPathId Optional character vector of output path IDs to include.
    #'   If NULL (default), all paths are plotted.
    #' @param filterScenarioName Optional character vector of scenario names to include.
    #'   If NULL (default), all scenarios are plotted.
    #' @param excludeCensored A logical indicating whether to exclude censored observations
    #'   (default = FALSE).
    #' @param ... Additional arguments passed to underlying plotting functions.
    #'
    #' @return Invisibly returns a list of ggplot objects (one per output path).
    #'
    #' @details
    #' This method automatically loads predicted values and updates them based on the
    #' optimization results. Use after `startOptimization()` completes to assess model
    #' fit quality to observed data.
    checkPredictedVsObserved = function(
      addRegression = TRUE,
      xyScale = unlist(SCALING),
      nCols = 2,
      excludeCensored = FALSE,
      filterOutputPathId = NULL,
      filterScenarioName = NULL,
      ...
    ) {
      private$.checkResiduals(
        plotFunction = plotPredictedVsObserved,
        nCols = nCols,
        excludeCensored = excludeCensored,
        filterOutputPathId = filterOutputPathId,
        filterScenarioName = filterScenarioName,
        addRegression = addRegression,
        xyScale = xyScale,
        ...
      )
    },
    #' Check Predicted vs Time
    #'
    #' Check Predicted vs Time
    #'
    #' Generates plots comparing predicted values against time for each output path.
    #' Plots are displayed in the viewer and printed to the console.
    #'
    #' @param yScale A character string specifying the scale for the y-axis.
    #'   Options: "log", "lin" (default is based on SCALING options).
    #' @param nCols An integer specifying the number of columns for the plot grid (default = 4).
    #' @param filterOutputPathId Optional character vector of output path IDs to include.
    #'   If NULL (default), all paths are plotted.
    #' @param filterScenarioName Optional character vector of scenario names to include.
    #'   If NULL (default), all scenarios are plotted.
    #' @param ... Additional arguments passed to underlying plotting functions.
    #'
    #' @return Invisibly returns a list of ggplot objects (one per output path).
    #'
    #' @details
    #' This method automatically loads predicted values and updates them based on the
    #' optimization results. Use after `startOptimization()` completes to visualize
    #' how well predictions match the time-course data.
    checkPredictedVsTime = function(
      yScale = unlist(SCALING),
      nCols = 4,
      filterOutputPathId = NULL,
      filterScenarioName = NULL,
      ...
    ) {
      dtRes <- private$.updatePredictedValues(
        filterOutputPathId = filterOutputPathId,
        filterScenarioName = filterScenarioName
      )
      if (is.null(dtRes)) {
        return(invisible(list()))
      }
      plotList <- plotPredictedVsTime(
        dtRes = dtRes,
        yScale = yScale,
        nCols = nCols,
        title = self$runName,
        ...
      )

      print(plotList)

      return(invisible(plotList))
    },
    #' Plot Correlations
    #' This function generates a correlation matrix plot for the specified status and checks
    #' for relevant columns in the population data.
    #'
    #' @param dtList A list containing prior and start values data tables.
    #' @param statusList A list containing the current and best parameter values.
    #' @param title A string to include in the plot title.
    #' @param method A character string specifying the correlation method to use (default is 'spearman').
    #' @param statusToShow A character string indicating which status to show. Options are 'best', 'current', and 'start'.
    #' @param scenarioList A list of scenarios to analyze.
    #' @param corCut A numeric value for the correlation cutoff threshold. Default is 0.5.
    #' @param pValueCut A numeric value for the Kruskal-Wallis test cutoff threshold. Default is 0.1.
    #' @param nPlotsPopulation Number of plots in one figure for correlations with population
    checkCorrelations = function(
      method = "spearman",
      statusToShow = c("best", "current", "start"),
      corCut = 0.5,
      pValueCut = 0.1,
      nPlotsPopulation = 12
    ) {
      statusList <- private$.loadOptimStatusList()
      if (is.null(statusList)) {
        return(invisible(list()))
      }

      plotList <- plotCorrelations(
        dtList = private$.dtList,
        statusList = statusList,
        title = self$runName,
        statusToShow = statusToShow,
        scenarioList = private$.scenarioList,
        corCut = corCut,
        pValueCut = pValueCut
      )

      if (is.null(sys.call(-1))) {
        print(plotList[[1]])
        iPlot <- 2
        while (iPlot <= length(plotList)) {
          maxPlot <- min(length(plotList), iPlot + nPlotsPopulation - 1)
          print(addWatermark(cowplot::plot_grid(
            plotlist = plotList[seq(iPlot, maxPlot)]
          )))
          iPlot <- iPlot + nPlotsPopulation
        }
      }
      return(invisible(plotList))
    },
    #' This function creates ggplot objects to display the parameter Values vs the prior distributions.
    #'
    #' @param xScale character 'linear' or 'log', scale of x axis
    #' @param ... additional arguments passed on to plotParameterValuesVsPrior
    checkParameterValuesVsPrior = function(xScale = unlist(SCALING), ...) {
      xScale <- match.arg(xScale)

      statusList <- private$.loadOptimStatusList()
      if (is.null(statusList)) {
        return(invisible(list()))
      }

      plotObject <- plotParameterValuesVsPrior(
        dtList = private$.dtList[c("prior", "startValues")],
        statusList,
        xScale = xScale,
        title = self$runName,
        ...
      )

      print(plotObject)
      return(invisible(plotObject))
    },
    #' This function creates ggplot objects to display the parameter Values vs the prior distributions.
    #'
    #' @param nCols An integer specifying the number of columns for faceting. Default is 2.
    #' @param nRows An integer specifying the maximum number of rows for faceting. Default is 3.
    #' @param xyScale A character string specifying the scale of the x- and y-axis. Default is 'log'.
    #' @param parameterFilter A character vector for filtering parameter names. Default is NULL.
    #' @param ... additional arguments passed on to plotBestVsStartParameter
    checkBestVsStartParameter = function(
      xyScale = unlist(SCALING),
      nCols = 2,
      nRows = 3,
      parameterFilter,
      ...
    ) {
      xyScale <- match.arg(xyScale)

      statusList <- private$.loadOptimStatusList()
      if (is.null(statusList)) {
        return(invisible(list()))
      }

      plotObject <- plotBestVsStartParameter(
        dtList = private$.dtList[c("prior", "startValues")],
        statusList,
        title = self$runName,
        nCols = nCols,
        nRows = nRows,
        xyScale = xyScale,
        parameterFilter = parameterFilter,
        ...
      )

      print(plotObject)
      return(invisible(plotObject))
    },
    #' This function creates ggplot objects to display the current best and start values of the fitted parameter.
    #' all values a display as relative between min and max value using defined scaling
    #'
    #' @param nCols An integer specifying the number of columns for the plot layout.
    #' @param nRows An integer specifying the number of rows for the plot layout.
    #' @param xyScale A character string specifying the scale of the x- and y-axis. Default is 'log'.
    #' @param parameterFilter A character vector for filtering parameter names. Default is NULL.
    #' @param ...  arguments passed on to function plotParameterLimits
    checkParameterLimits = function(nCols = 2, nRows = 3, ...) {
      statusList <- private$.loadOptimStatusList()
      if (is.null(statusList)) {
        return(invisible(list()))
      }

      plotList <- plotParameterLimits(
        dtList = private$.dtList[c("prior", "startValues")],
        statusList = statusList,
        title = self$runName,
        nCols = nCols,
        nRows = nRows,
        ...
      )

      print(plotList)
      return(invisible(plotList))
    },
    #' This function creates ggplot objects to display the individual Values vs the fitted distributions.
    #'
    #' @param nCols An integer specifying the number of columns for the plot layout.
    #' @param nRows An integer specifying the number of rows for the plot layout.
    #' @param parameterFilter A character vector for filtering parameter names. Default is NULL.
    #' @param zoomOnData A logical value indicating whether to zoom in on data. Default is FALSE.
    #' @param xScale character 'linear' or 'log', scale of x axis
    #' @param ... additional arguments passed on to plotDistributions
    checkDistributions = function(
      nCols = 2,
      nRows = 3,
      xScale = unlist(SCALING),
      parameterFilter = NULL,
      zoomOnData = FALSE,
      ...
    ) {
      xScale <- match.arg(xScale)

      statusList <- private$.loadOptimStatusList()
      if (is.null(statusList)) {
        return(invisible(list()))
      }

      plotList <- plotDistributions(
        dtList = private$.dtList[c("prior", "startValues")],
        statusList = statusList,
        nCols = nCols,
        nRows = nRows,
        xScale = xScale,
        title = self$runName,
        parameterFilter = parameterFilter,
        zoomOnData = zoomOnData,
        ...
      )

      print(plotList[[1]])
      return(invisible(plotList))
    },

    #' Check Convergence of Model Parameters
    #'
    #' This function checks the convergence of model parameters by reading a CSV file
    #' containing convergence data and visualizing the results using ggplot2.
    #'
    #' @param nPoints An integer specifying the number of points to select for plotting.
    #' Default is 200.
    #' @param selectionMode A character string indicating the mode of selection for points.
    #' Options are 'last'  'random', and 'first' (the first nPoints). Default is 'last'.
    #' @param displayVariablesIndx An integer vector specifying which variables to display.
    #' 1 = 'value of objective function: -loglikelihood',
    #' 2 = '- loglikelihood TimeProfile', 3 = '- loglikelihood HyperParameter',
    #' 4 ='- loglikelihood Prior',  5 = 'percentage of failed iterations' and
    #' 6 = 'percentage of iterations with parameters outside range',
    #' if NULL (default) the columns with entries != 0 are selected.
    checkConvergence = function(
      displayVariablesIndx = NULL,
      nPoints = 200,
      selectionMode = c("last", "random", "first")
    ) {
      # Check if the convergence CSV file exists
      if (!file.exists(file.path(self$outputDir, "convergence.csv"))) {
        message(messages$warningConvergenceNotYetExists())
        return(invisible(list()))
      }

      # Read the convergence data from the CSV file
      dtConvergence <- fread(
        file.path(self$outputDir, "convergence.csv"),
        colClasses = c(
          "integer",
          "double",
          "double",
          "double",
          "integer",
          "integer",
          "character"
        )
      )

      # Print the first few rows of the sorted convergence data
      nPointsAvailable <- nrow(dtConvergence[event == "best"])
      setorderv(dtConvergence, "iteration", -1)
      print(head(
        dtConvergence[event == "best"] %>%
          dplyr::select(!any_of("event")),
        5
      ))

      plotList <- plotConvergence(
        dtConvergence,
        title = self$runName,
        nPoints = nPoints,
        selectionMode = selectionMode,
        displayVariablesIndx = displayVariablesIndx
      )

      print(plotList)
      return(invisible(plotList))
    },
    #' Check Initial Values for Project Configuration
    #'
    #' This function evaluates initial values for a given project configuration by running simulations for specified scenarios.
    #' It logs the progress and results to both the console and a designated log file.
    #'
    #' @return NULL This function does not return any value but logs information to the console and a log file.
    evaluateInitialValues = function() {
      private$.withLogPath({
        .evaluateInitialValues(
          dtList = private$.dtList,
          outputDir = self$outputDir,
          scenarioList = private$.scenarioList
        )
      })
    },
    #' Start Optimization
    #'
    #' Initiates the Bayesian optimization process to fit model parameters to observed data.
    #' The optimization can run in the background (asynchronous) or block the console (synchronous).
    #'
    #' @param projectConfiguration A ProjectConfiguration object containing project configuration details.
    #' @param method A character string specifying the optimization algorithm (default = "BFGS").
    #'   Passed to [stats::optim()].
    #' @param control A list of control parameters for the optimization.
    #'   See [stats::optim()] for available options.
    #' @param simulationRunOptions Optional list of additional simulation run configuration.
    #' @param failValue A numeric value returned as objective function result when evaluation fails
    #'   (default = 1e+10, a large penalty).
    #' @param scalingMethod A character string specifying how to scale parameter values.
    #'   Options: "linear", "logarithmic", "hardBounds" (default based on SCALINGMETHOD).
    #' @param lastStatusSavingIntervalInSecs An integer specifying how often to save status (default = 60 seconds).
    #' @param startInBackground A logical indicating whether to run optimization in background
    #'   as an RStudio job (default = TRUE). Set to FALSE for synchronous execution.
    #' @param withInternalOptimization A logical indicating whether to perform internal optimization
    #'   preprocessing (default = FALSE).
    #' @param ... Additional arguments passed to [stats::optim()].
    #'
    #' @return Invisibly returns the BMLMOptimization object for method chaining.
    #'
    #' @details
    #' When `startInBackground = TRUE`, the optimization runs as an RStudio background job.
    #' Progress can be monitored via `checkOptimizationStatus()` or by opening the log file
    #' with `openLogFile()`.
    #'
    #' The optimization results are saved to `$outputDir` and can be inspected using
    #' the `check*()` methods.
    #'
    #' Recommended: Call `evaluateInitialValues()` before optimization to test initial parameter values.
    startOptimization = function(
      projectConfiguration,
      method = "BFGS",
      control = list(),
      simulationRunOptions = NULL,
      failValue = 1e+10,
      scalingMethod = unlist(SCALINGMETHOD),
      lastStatusSavingIntervalInSecs = 60,
      withInternalOptimization = FALSE,
      startInBackground = TRUE,
      ...
    ) {
      if (private$.status == RUNSTATUS$running) {
        stop(messages$errorStatusIsRunning())
      }

      scalingMethod <- match.arg(scalingMethod)
      scalingMethod <- unname(unlist(scalingMethod))
      startTime <- Sys.time()

      private$.withLogPath({
        private$.logToOutputDirectory("Optimization started.")
        private$.initializeOptimizationState(scalingMethod)
        private$.handleOptimizationRestart()
        private$.setStatus(RUNSTATUS$running)
        private$.logOptimizationCall(
          method,
          control,
          failValue,
          scalingMethod,
          ...
        )

        argListForJob <- private$.buildOptimizationArguments(
          projectConfiguration,
          method,
          control,
          simulationRunOptions,
          failValue,
          lastStatusSavingIntervalInSecs,
          withInternalOptimization,
          startTime,
          ...
        )

        private$.runOptimizationJob(
          projectConfiguration,
          argListForJob,
          startInBackground
        )
      })

      return(invisible(self))
    },
    #' Opens logfile of the BMLMOptimization object
    #'
    #' @description  This method opens the current logfile
    openLogFile = function() {
      logfile <- file.path(self$outputDir, "log.txt")
      if (file.exists(logfile)) {
        file.edit(logfile)
      } else {
        stop(messages$warningNoLogFile())
      }
    }
  ),
  # private-----------------
  private = list(
    .dtList = NULL,
    .scenarioList = NULL,
    .status = NULL,
    .runName = NULL,
    .logFile = NULL,
    .outputDir = NULL,
    .jobId = NULL,
    .manageOutputDirectory = function(projectConfiguration) {
      private$.outputDir <- file.path(
        projectConfiguration$outputFolder,
        "BMLM",
        self$runName
      )
    },
    .checkOutputDirectory = function() {
      # Check if output directory exists and is valid
      # Returns status string:
      #   "valid" - has all mandatory files (previous run exists, can reload)
      #   "empty" - only log file exists (can retry fresh)
      #   "new" - directory doesn't exist (will be created)
      #   "corrupt" - directory exists but missing mandatory files (needs cleanup)

      if (!dir.exists(self$outputDir)) {
        # Directory doesn't exist - will be created fresh
        return("new")
      }

      # Directory exists - check for mandatory files
      mandatoryFiles <- c(
        "data.csv",
        "mappedPaths.csv",
        "prior.csv",
        "startValues.csv",
        "status.RDS"
      )

      filesExist <- file.exists(file.path(self$outputDir, mandatoryFiles))
      logFileExists <- file.exists(file.path(
        self$outputDir,
        "log.txt"
      ))

      # Valid: has ALL mandatory files
      if (all(filesExist)) {
        private$.loadStatus()
        if (private$.status == RUNSTATUS$running) {
          message(
            "Please check if a background job is still running, otherwise reset status with 'cleanUpStatus()'"
          )
        }
        return("valid")
      }

      # Empty: no mandatory file exist (can retry fresh)
      if (!any(filesExist)) {
        return("empty")
      }

      # Corrupt: directory exists but missing mandatory files
      return("corrupt")
    },
    .createOutputDirectory = function(projectConfiguration) {
      private$.outputDir <- file.path(
        projectConfiguration$outputFolder,
        "BMLM",
        self$runName
      )

      if (!dir.exists(self$outputDir)) {
        dir.create(self$outputDir, recursive = TRUE)
        message(messages$messageOutputDirectoryCreated(self$outputDir))
      }

      private$.logToOutputDirectory(
        message = paste("Initialize Run", self$runName)
      )
    },
    .initializeOptimizationState = function(scalingMethod) {
      private$.dtList[["iteration"]] <- 0
      private$.dtList[["bestValue"]] <- Inf
      private$.dtList[["NAcounter"]] <- 0
      private$.dtList[["outsideRangeCounter"]] <- 0
      private$.dtList$scalingMethod <- scalingMethod
    },
    .handleOptimizationRestart = function() {
      if (!(private$.status %in% c("stopped", "finalized"))) {
        return()
      }

      .archivePreviousResults(self$outputDir)
      optimStatus <- readRDS(
        file = file.path(self$outputDir, "bestOptimStatus.RDS")
      )
      private$.dtList <- .setParameterToTables(
        dtList = private$.dtList,
        params = optimStatus$params,
        scalingMethod = optimStatus$scalingMethod
      )
      private$.dtList$iteration <- optimStatus$iteration
      private$.dtList$NAcounter <- optimStatus$NAcounter
      private$.dtList$outsideRangeCounter <- optimStatus$outsideRangeCounter
      private$.dtList$bestValue <- -1 * sum(optimStatus$loglikelihoods)

      fwrite(
        as.data.table(as.list(
          c(
            iteration = optimStatus$iteration,
            c(
              logTimeProfile = NA,
              logHyperParameter = NA,
              logPrior = NA
            ),
            NAcounter = NA,
            outsideRangeCounter = NA,
            event = "restart"
          )
        )),
        file = file.path(self$outputDir, "convergence.csv"),
        append = TRUE
      )
      private$.logToOutputDirectory(
        paste("Restart at best Result at iteration", optimStatus$iteration)
      )
    },
    .logOptimizationCall = function(
      method,
      control,
      failValue,
      scalingMethod,
      ...
    ) {
      additionalArgs <- list(...)
      additionalArgsExpr <- sapply(names(additionalArgs), function(arg) {
        if (is.null(arg)) {
          return(deparse(additionalArgs[[arg]]))
        } else {
          return(paste(arg, "=", deparse(additionalArgs[[arg]]), sep = ""))
        }
      })

      private$.logToOutputDirectory(
        paste(
          "Function call:\n",
          "      method: ",
          method,
          "\n",
          "      control: ",
          deparse(substitute(control)),
          "\n",
          "      failValue: ",
          failValue,
          "\n",
          "      scalingMethod: ",
          scalingMethod,
          sep = ""
        )
      )
      private$.logToOutputDirectory(
        ifelse(
          length(additionalArgsExpr) > 0,
          paste(
            "      Additional arguments: ",
            paste(additionalArgsExpr, collapse = ", "),
            "\n",
            sep = ""
          ),
          "\n"
        )
      )
    },
    .buildOptimizationArguments = function(
      projectConfiguration,
      method,
      control,
      simulationRunOptions,
      failValue,
      lastStatusSavingIntervalInSecs,
      withInternalOptimization,
      startTime,
      ...
    ) {
      c(
        list(
          dtList = private$.dtList,
          scenarioList = private$.scenarioList,
          simulationRunOptions = simulationRunOptions,
          method = method,
          control = control,
          startTime = startTime,
          lastStatusSavingIntervalInSecs = lastStatusSavingIntervalInSecs,
          withInternalOptimization = withInternalOptimization,
          failValue = failValue,
          outputDir = self$outputDir
        ),
        list(...)
      )
    },
    .runOptimizationJob = function(
      projectConfiguration,
      argListForJob,
      startInBackground
    ) {
      if (startInBackground && interactive()) {
        assign("argListForJob", argListForJob, envir = .GlobalEnv)

        private$.jobId <- rstudioapi::jobRunScript(
          path = system.file(
            "templates/runAsBackgroundJob.R",
            package = c("ospsuite.bmlm")
          ),
          name = self$runName,
          encoding = "UTF-8",
          workingDir = projectConfiguration$projectConfigurationDirPath,
          importEnv = TRUE
        )
        rm(argListForJob, envir = .GlobalEnv)
      } else {
        do.call(what = optimizeParameters, args = argListForJob)
        self$cleanUpStatus()
      }
    },
    .setStatus = function(status) {
      private$.status <- status
      saveRDS(object = status, file = file.path(self$outputDir, "status.RDS"))
    },
    .loadStatus = function() {
      status <- readRDS(file = file.path(self$outputDir, "status.RDS"))
      private$.status <- status
    },
    .validateScenarioList = function() {
      # Check for Individual scenario types
      if (
        any(
          lapply(private$.scenarioList, "getElement", "scenarioType") ==
            "Individual"
        )
      ) {
        invalidScenarios <- names(private$.scenarioList)[
          lapply(private$.scenarioList, "getElement", "scenarioType") ==
            "Individual"
        ]
        stop(messages$errorOnlyVirtualTwinPopulations(invalidScenarios))
      }

      # Validate that all populations have ObservedIndividualId covariate
      missingCovariate <- names(private$.scenarioList)[
        !sapply(private$.scenarioList, function(scenario) {
          if (is.null(scenario$population$allCovariateNames)) {
            return(FALSE)
          }
          "ObservedIndividualId" %in% scenario$population$allCovariateNames
        })
      ]
      if (length(missingCovariate) > 0) {
        stop(messages$errorOnlyVirtualTwinPopulations(missingCovariate))
      }
    },
    .checkResiduals = function(
      plotFunction,
      nCols = 2,
      excludeCensored = TRUE,
      filterOutputPathId = NULL,
      filterScenarioName = NULL,
      ...
    ) {
      dtRes <- private$.updatePredictedValues(
        filterOutputPathId = filterOutputPathId,
        filterScenarioName = filterScenarioName
      )
      if (is.null(dtRes)) {
        return(invisible(list()))
      }

      plotList <- .plotResidualLoop(
        dtRes = dtRes,
        plotFunction = plotFunction,
        excludeCensored = excludeCensored,
        nCols = nCols,
        titeltxt = self$runName,
        ...
      )

      print(plotList)
      return(invisible(plotList))
    },
    .loadOptimStatusList = function(statusTypes = c("best", "current")) {
      cat("load results for ", self$runName, "\n")

      statusTypes <- match.arg(statusTypes, several.ok = TRUE)

      statusFiles <- c(
        best = "bestOptimStatus.RDS",
        current = "optimStatus.RDS"
      )

      if (
        any(!file.exists(file.path(self$outputDir, statusFiles[statusTypes])))
      ) {
        message(messages$warningNoResults())
        return(invisible())
      }

      statusList <- list()

      for (type in statusTypes) {
        statusList[[type]] <- readRDS(file.path(
          self$outputDir,
          statusFiles[type]
        ))
        private$.printStatus(statusList[[type]], type)
      }

      return(statusList)
    },
    .updatePredictedValues = function(
      filterOutputPathId = NULL,
      filterScenarioName = NULL
    ) {
      if (!file.exists(file.path(self$outputDir, c("bestPrediction.RDS")))) {
        message(messages$warningNoResultsFile())
        return(invisible())
      }
      bestStatus <- readRDS(file.path(self$outputDir, "bestOptimStatus.RDS"))
      private$.printStatus(bestStatus, "best")

      private$.dtList <- .setParameterToTables(
        dtList = private$.dtList,
        params = bestStatus$params,
        scalingMethod = bestStatus$scalingMethod
      )
      dtRes <- readRDS(file.path(self$outputDir, "bestPrediction.RDS"))
      if (!is.data.frame(dtRes)) {
        dtRes <- rbindlist(dtRes)
      }
      dtRes <- .updateModelError(dtPrior = private$.dtList$prior, dtRes = dtRes)

      dtRes[is.na(lloq), lloq := lowerBound]

      dtRes[, isCensored := !is.na(lloq) & lloq > yValues]

      # Apply the function to calculate likelihood
      dtRes[,
        resNorm := mapply(
          .calculateResidual,
          yValues,
          predicted,
          errorModel,
          sigma,
          isCensored,
          lloq
        )
      ]

      if (!is.null(filterOutputPathId)) {
        checkmate::assertNames(
          filterOutputPathId,
          subset.of = dtRes$outputPathId
        )
      }
      if (!is.null(filterScenarioName)) {
        checkmate::assertNames(
          filterScenarioName,
          subset.of = dtRes$scenarioName
        )
        dtRes <- dtRes[scenarioName %in% filterScenarioName]
      }
      if (!is.null(filterOutputPathId)) {
        dtRes <- dtRes[outputPathId %in% filterOutputPathId]
      }

      return(dtRes)
    },
    .printStatus = function(statusObject, statusName) {
      cat(
        sprintf(
          paste(
            "%s:\n",
            "    iteration: %d\n",
            "    objective function value: %.2f\n",
            "    percentage of failed function evaluations: %.2f\n",
            "    percentage of iterations with parameter outside range: %.2f\n"
          ),
          statusName,
          statusObject$iteration,
          -sum(
            statusObject$loglikelihoods
          ),
          statusObject$NAcounter /
            statusObject$iteration *
            100,
          statusObject$outsideRangeCounter /
            statusObject$iteration *
            100
        )
      )
    },
    .withLogPath = function(expr) {
      oldLogFolder <- ospsuite.utils::getLogFolder()
      tryCatch(
        {
          ospsuite.reportingframework::setLogPath(self$outputDir)
          expr
        },
        finally = {
          ospsuite.reportingframework::setLogPath(oldLogFolder)
        }
      )
    },
    .stampBMLMVersionToOutputDir = function() {
      if (!dir.exists(self$outputDir)) {
        return(invisible(NULL))
      }

      versionFile <- file.path(self$outputDir, "BMLM_VERSION.yaml")

      # Get current git branch
      currentBranch <- tryCatch(
        {
          system("git rev-parse --abbrev-ref HEAD", intern = TRUE)
        },
        error = function(e) {
          "unknown"
        }
      )

      currentVersion <- as.character(utils::packageVersion("ospsuite.bmlm"))
      versionChanged <- TRUE

      # Check if version file exists and read previous version
      if (file.exists(versionFile)) {
        tryCatch(
          {
            previousContent <- readLines(versionFile)
            previousVersion <- grep("release:", previousContent, value = TRUE)
            previousVersion <- trimws(gsub("release:", "", previousVersion))
            previousBranch <- grep("branch:", previousContent, value = TRUE)
            previousBranch <- trimws(gsub("branch:", "", previousBranch))

            if (
              previousVersion == currentVersion &&
                previousBranch == currentBranch
            ) {
              versionChanged <- FALSE
            }
          },
          error = function(e) {
            # If we can't read the file, treat it as a version change
            versionChanged <<- TRUE
          }
        )
      }

      # Create YAML content
      versionContent <- paste0(
        "version:\n",
        "  package: ospsuite.bmlm\n",
        "  release: ",
        currentVersion,
        "\n",
        "  timestamp: ",
        format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ"),
        "\n",
        "  branch: ",
        currentBranch
      )

      writeLines(versionContent, versionFile)

      # Log version update only if version changed
      if (versionChanged) {
        private$.logToOutputDirectory(
          message = paste0(
            "BMLM version: ",
            currentVersion,
            " (branch: ",
            currentBranch,
            ")"
          )
        )
      }

      return(invisible(NULL))
    },
    .saveInitialConfigAsJson = function(configPath) {
      if (!file.exists(configPath)) {
        return(invisible(NULL))
      }

      tryCatch(
        {
          # Convert Excel config to JSON-compatible list structure
          configStructure <- ospsuite.reportingframework:::.rfExcelFileToListStructure(
            configPath
          )

          # Save to outputDir as JSON
          jsonPath <- file.path(self$outputDir, BMLM_INITIAL_CONFIG_FILENAME)
          jsonContent <- jsonlite::toJSON(
            configStructure,
            pretty = TRUE,
            auto_unbox = TRUE
          )
          writeLines(jsonContent, jsonPath)

          private$.logToOutputDirectory(
            message = paste0(
              "Initial configuration snapshot saved to ",
              BMLM_INITIAL_CONFIG_FILENAME
            )
          )
        },
        error = function(e) {
          warning(
            "Failed to save initial configuration JSON: ",
            e$message
          )
        }
      )

      return(invisible(NULL))
    },
    .logToOutputDirectory = function(message) {
      private$.withLogPath({
        ospsuite.reportingframework::addMessageToLog(message)
      })
    }
  )
)
