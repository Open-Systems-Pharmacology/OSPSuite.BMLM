#' Create Data List for BMLM Optimization
#'
#' This helper function creates a list of data.tables (`dtList`) required for the BMLM optimization process.
#'
#' @param projectConfiguration An object of class ProjectConfiguration containing project configuration details.
#' @param scenarioList A list of scenarios to be used in the optimization.
#' @param dataObserved A data.table containing observed data.
#' @param seed A numeric seed for random number generation.
#'
#' @return A list of data.tables required for the BMLM optimization process.
#' @keywords internal
#' @noRd
.createDtList <- function(
  projectConfiguration,
  bMLMConfigurationFile,
  scenarioList,
  dataObserved,
  seed
) {
  checkmate::assertFileExists(bMLMConfigurationFile)
  dtList <- list()

  set.seed(seed)

  dtList$data <- .prepareDataForMatch(
    projectConfiguration = projectConfiguration,
    dataObserved = dataObserved,
    scenarioList = scenarioList
  )

  # reduce list to match available data
  scenarioList <- scenarioList[unique(dtList$data$scenario)]

  dtList$prior <- .validatePriorDefinition(
    dtPrior = xlsxReadData(
      bMLMConfigurationFile,
      sheetName = "Prior",
      skipDescriptionRow = TRUE,
      alwaysCharacter = c("P1_type", "P2_type", "P3_type")
    ),
    dtDefinition = xlsxReadData(
      bMLMConfigurationFile,
      sheetName = "ParameterDefinition",
      skipDescriptionRow = TRUE
    )
  )

  dtList$startValues <- .validateIndividualStartValues(
    dtStartValues = xlsxReadData(
      bMLMConfigurationFile,
      sheetName = "IndividualStartValues",
      skipDescriptionRow = TRUE
    ),
    dtDefinition = xlsxReadData(
      bMLMConfigurationFile,
      sheetName = "ParameterDefinition",
      skipDescriptionRow = TRUE
    ),
    dtHyperParameter = .getHyperParameter(dtPrior = dtList$prior),
    dataObserved = dtList$data
  )

  dtList$prior <- .adjustHyperParameter(
    dtPrior = dtList$prior,
    dtStartValues = dtList$startValues
  )

  dtList$mappedPaths <-
    .validateMappedPaths(
      dtMappedPaths = xlsxReadData(
        bMLMConfigurationFile,
        sheetName = "ParameterMappedPaths",
        skipDescriptionRow = TRUE
      ),
      dtPrior = dtList$prior,
      dtStartValues = dtList$startValues,
      scenarioList = scenarioList
    )

  dtErrorModel <- xlsxReadData(
    bMLMConfigurationFile,
    sheetName = "ModelError",
    skipDescriptionRow = TRUE
  )

  dtList$data <- .addAndValidateErrorModel(
    dtErrorModel = dtErrorModel,
    dtPrior = dtList$prior,
    dataObservedForMatch = dtList$data
  )

  return(dtList)
}


# observed data -------------

#' Prepare Data for Matching
#'
#' This function prepares observed data for matching with simulation results based on project configuration and scenario definitions.
#'
#' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including data groups and output paths.
#' @param dataObserved A data.table containing observed data. It must include columns for 'group', 'yValues', and 'yUnit'.
#' @param scenarioList A list of scenarios, each containing simulation details relevant to the observed data.
#'
#' @return A data.table containing the prepared observed data, with adjusted values and units for matching with simulation results.
#'
#' @details The function checks for valid scenarios, merges data tables, calculates conversion factors, and ensures that the data class matches the expected format.
#'
#' @keywords internal
#' @noRd
.prepareDataForMatch <- function(
  projectConfiguration,
  dataObserved,
  scenarioList
) {
  # make sure not to change dataObserved outside function
  dataObservedForMatch <- data.table::copy(dataObserved)

  # Retrieve data groups and output paths
  dtDataGroups <- getDataGroups(projectConfiguration$addOns$reportsFile)
  dtOutputs <- getOutputPathIds(projectConfiguration$addOns$reportsFile)
  scenarioNames <- names(scenarioList)

  # Check if all scenario names are in the default scenarios
  if (!all(scenarioNames %in% dtDataGroups$defaultScenario)) {
    stop(messages$errorScenariosNotDefaultScenario(
      setdiff(scenarioNames, dtDataGroups$defaultScenario)
    ))
  }

  # Clean up observed data columns
  if ("scenario" %in% names(dataObservedForMatch)) {
    dataObservedForMatch[, scenario := NULL]
  }
  if ("outputPath" %in% names(dataObservedForMatch)) {
    dataObservedForMatch[, outputPath := NULL]
  }

  # Merge data tables
  dataObservedForMatch <- dataObservedForMatch %>%
    merge(
      unique(dtDataGroups[, c("group", "defaultScenario")]),
      by = "group"
    ) %>%
    data.table::setnames(old = "defaultScenario", "scenario") %>%
    merge(dtOutputs[, c("outputPathId", "outputPath")], by = "outputPathId")

  # reduce data for selected scenarios
  dataObservedForMatch <- dataObservedForMatch[
    scenario %in% names(scenarioList)
  ]

  dataObservedForMatch <- .calculateUnitFactors(
    dataObservedForMatch,
    dtOutputs,
    scenarioList
  )

  # Check data class
  if (!all(dataObservedForMatch$dataClass == DATACLASS$tpIndividual)) {
    stop(messages$errorNonIndividualDataClass(
      unique(dataObservedForMatch[dataClass != DATACLASS$tpIndividual]$group)
    ))
  }

  return(dataObservedForMatch)
}

#' Calculate Unit Factors and Adjust Observed Data
#'
#' This function calculates unit conversion factors for observed data and adjusts the observed data accordingly.
#'
#' @param dataObserved A data.table containing observed data. It must include columns for 'scenario', 'outputPathId', 'yUnit', and 'yValues'.
#' @param dtOutputs A data.table containing output path information, including 'outputPathId' and 'displayUnit'.
#' @param scenarioList A list of scenarios, each containing simulation details relevant to the observed data.
#'
#' @return A data.table containing the updated observed data with adjusted yValues, unit factors, and units.
#'
#' @details The function merges unit conversion factors into the observed data, adjusts the yValues based on the calculated data factors,
#' and computes the unit factor for time.
#'
#' @keywords internal
#' @noRd
.calculateUnitFactors <- function(dataObserved, dtOutputs, scenarioList) {
  # Get unit conversion factors
  dtUnit <- unique(dataObserved[, c("scenario", "outputPathId", "yUnit")]) %>%
    merge(dtOutputs, by = "outputPathId")

  # Calculate unit factor for x
  dtUnit[,
    unitFactorX := ospsuite::toUnit(
      quantityOrDimension = "Time",
      values = 1,
      targetUnit = dataObserved$xUnit[1]
    )
  ]

  # Initialize conversion factors
  dtUnit[, dataFactor := NA_real_]
  dtUnit[, unitFactorY := NA_real_]
  dtUnit[, endTimeSimulation := NA_real_]

  # Calculate conversion factors
  for (iRow in seq_len(nrow(dtUnit))) {
    sim <- scenarioList[[dtUnit$scenario[iRow]]]$simulation

    quantity <- ospsuite::getQuantity(
      path = dtUnit$outputPath[iRow],
      container = sim
    )

    dtUnit$dataFactor[iRow] <- ospsuite::toUnit(
      quantityOrDimension = quantity$dimension,
      values = 1,
      targetUnit = dtUnit$displayUnit[iRow],
      sourceUnit = dtUnit$yUnit[iRow],
      molWeight = sim$molWeightFor(dtUnit$outputPath[iRow])
    )

    dtUnit$unitFactorY[iRow] <- ospsuite::toUnit(
      quantityOrDimension = quantity$dimension,
      values = 1,
      targetUnit = dtUnit$displayUnit[iRow],
      sourceUnit = quantity$unit,
      molWeight = sim$molWeightFor(dtUnit$outputPath[iRow])
    )

    dtUnit$endTimeSimulation[iRow] <- sim$outputSchema$endTime *
      dtUnit$unitFactorX[iRow]
  }

  # Merge conversion factors back to observed data
  dataObserved <- dataObserved %>%
    merge(
      dtUnit[, c(
        "scenario",
        "outputPathId",
        "unitFactorX",
        "unitFactorY",
        "dataFactor",
        "displayUnit",
        "endTimeSimulation"
      )],
      by = c("scenario", "outputPathId")
    )

  # Adjust yValues and units
  dataObserved[, yValues := yValues * dataFactor]
  dataObserved[, dataFactor := NULL]
  dataObserved[, yUnit := displayUnit]
  dataObserved[, displayUnit := NULL]

  if (any(dataObserved$xValues < 0)) {
    warning(messages$warningDataBeforeSimulationRange())
    dataObserved <- dataObserved[xValues >= 0]
  }
  if (any(dataObserved$xValues > dataObserved$endTimeSimulation)) {
    writeTableToLog(
      dataObserved[xValues > endTimeSimulation] %>%
        dplyr::select(any_of(c(
          ospsuite.reportingframework:::.getColumnsForColumnType(
            dataObserved,
            "identifier"
          ),
          "xValues",
          "endTimeSimulation",
          "timeUnit"
        )))
    )
    warning(messages$warningDataOutsideSimulationRange())
    dataObserved <- dataObserved[xValues <= endTimeSimulation]
  }
  dataObserved[, endTimeSimulation := NULL]

  return(dataObserved)
}

#' Add and Validate Error Model
#'
#' This function adds and validates the error model based on provided data.
#'
#' @param dtErrorModel A data.table containing error model definitions from configuration.
#' @param dtPrior A data.table containing prior definitions.
#' @param dataObservedForMatch A data.table containing observed data for matching.
#'
#' @return The data.table `dataObservedForMatch` with merged error model information.
#' @keywords internal
#' @noRd
.addAndValidateErrorModel <- function(
  dtErrorModel,
  dtPrior,
  dataObservedForMatch
) {
  # initialize variables to avoid linter messages
  lowerBound <- yValues <- lloq <- errorModel <- NULL

  checkmate::assertNames(
    dtErrorModel$outputPathId,
    must.include = unique(dataObservedForMatch$outputPathId)
  )
  checkmate::assertNames(
    dtErrorModel$modelErrorId,
    must.include = dtPrior[valueMode == PARAMETERTYPE$outputError, ]$name
  )
  checkmate::assertNames(
    dtErrorModel$errorModel,
    subset.of = unlist(ERRORMODEL)
  )
  checkmate::assertNumeric(dtErrorModel$lowerBound)

  dtErrorModel[is.na(lowerBound), lowerBound := 0]

  dataObservedForMatch <- dataObservedForMatch %>%
    merge(dtErrorModel, by = "outputPathId")

  if (nrow(dataObservedForMatch[yValues < lloq / 2]) > 0) {
    warning(messages$warningDataBelowLLOQ())
    writeTableToLog(
      dt = dataObservedForMatch[
        yValues < lloq,
        c("outputPathId", "group", "individualId", "xValues", "yValues", "lloq")
      ]
    )
    dataObservedForMatch[yValues < lloq, yValues := lloq / 2]
  }

  tmp <- dataObservedForMatch[
    errorModel %in%
      c(ERRORMODEL$proportional, ERRORMODEL$log_absolute) &
      yValues <= 0,
  ]

  if (nrow(tmp) > 0) {
    writeTableToLog(
      dt = tmp[, c(
        "outputPathId",
        "group",
        "individualId",
        "xValues",
        "yValues",
        "lloq",
        "errorModel"
      )]
    )
    stop(messages$errorValuesNotAllowedForErrorModel())
  }

  return(dataObservedForMatch)
}

# Prior --------------------
#' Validate Prior Definition
#'
#' This function validates and processes prior definitions from configuration data.
#'
#' @param dtPrior A data.table containing prior data from configuration.
#' @param dtDefinition A data.table containing parameter definitions from configuration.
#'
#' @return A data.table with validated and processed prior definitions.
#' @keywords internal
#' @noRd
.validatePriorDefinition <- function(dtPrior, dtDefinition) {
  # initialize variables to avoid linter messages
  probability <- startValue <- scaling <- valueMode <- minValue <- maxValue <- NULL

  if (nrow(dtPrior) == 0) {
    stop(messages$errorEmptyPriorSheet())
  }

  checkmate::assertCharacter(dtPrior$name, any.missing = FALSE)
  checkmate::assertNames(dtPrior$valueMode, subset.of = unlist(PARAMETERTYPE))

  .checkDuplicates(
    dt = dtPrior,
    identifierCols = c("name", "categoricCovariate", "hyperParameter"),
    sheetName = "Prior"
  )

  # check consistency with definitions
  .checkConsistencyWithDefinition(
    dtDefinition[valueMode == PARAMETERTYPE$individual],
    colNamesDefiniton = c("distribution", "unit", "useAsFactor"),
    dtPrior[valueMode == PARAMETERTYPE$hyperParameter],
    colNamesTable = c("hyperDistribution", "unit", "useAsFactor"),
    tableName = "Prior"
  )
  .checkConsistencyWithDefinition(
    dtDefinition[valueMode == PARAMETERTYPE$global],
    colNamesDefiniton = c(
      "unit",
      "startValue",
      "minValue",
      "maxValue",
      "scaling",
      "useAsFactor"
    ),
    dtPrior[valueMode == PARAMETERTYPE$global],
    colNamesTable = c(
      "unit",
      "startValue",
      "minValue",
      "maxValue",
      "scaling",
      "useAsFactor"
    ),
    tableName = "Prior"
  )

  if (any(dtPrior$valueMode == PARAMETERTYPE$hyperParameter)) {
    checkmate::assertNames(
      dtPrior[valueMode == PARAMETERTYPE$hyperParameter][["hyperDistribution"]],
      subset.of = c("flat", getAllDistributions())
    )
  }

  validateGroupConsistency(
    dt = dtPrior[valueMode == PARAMETERTYPE$hyperParameter],
    valueColumns = c("hyperDistribution"),
    groupingColumns = c("name", "categoricCovariate")
  )

  validateGroupConsistency(
    dt = dtPrior[valueMode == PARAMETERTYPE$hyperParameter],
    valueColumns = c("unit"),
    groupingColumns = c("name")
  )

  checkmate::assertNumeric(dtPrior$minValue, any.missing = FALSE)
  checkmate::assertNumeric(dtPrior$maxValue, any.missing = FALSE)

  if (any(is.na(dtPrior$startValue))) {
    dtPrior[
      is.na(startValue),
      startValue := runif(1, min = minValue, max = maxValue),
      by = c("name", "categoricCovariate", "hyperParameter")
    ]
  }

  checkmate::assertNumeric(dtPrior$startValue, any.missing = FALSE)

  dtPrior <- .checkMinMaxValues(dtPrior)

  checkmate::assertNames(
    tolower(dtPrior[valueMode != PARAMETERTYPE$outputError]$scaling),
    subset.of = unlist(SCALING)
  )
  checkmate::assertLogical(
    as.logical(dtPrior[valueMode != PARAMETERTYPE$outputError]$useAsFactor),
    any.missing = FALSE
  )
  checkmate::assertNames(
    dtPrior$distribution,
    subset.of = c("flat", getAllDistributions())
  )

  .validateHyperParameterDefinition(dtPrior)
  .validateDistributionParameterDefinition(dtPrior)

  dtPrior[, probability := apply(.SD, 1, calculateProbability)]

  if (any(is.na(dtPrior$probability))) {
    stop(messages$errorProbabilityOfStartValueNA(
      dtPrior[is.na(probability)]$name
    ))
  }

  if (any(dtPrior$probability == 0)) {
    stop(messages$errorStartValueOutsideDistribution(
      dtPrior[probability < 0 | probability > 1]$name
    ))
  }

  dtPrior[, id := paste0("P", .I)]

  return(dtPrior)
}

.validateHyperParameterDefinition <- function(dtPrior) {
  dtHyperParam <- dtPrior[valueMode == PARAMETERTYPE$hyperParameter]
  if (nrow(dtHyperParam) == 0) return(invisible())

  for (i in seq_len(nrow(dtHyperParam))) {
    row <- dtHyperParam[i]
    dist_params <- getDistributionParameters(row$hyperDistribution)
    if (!row$hyperParameter %in% dist_params) {
      row_num <- which(dtPrior$name == row$name & dtPrior$hyperParameter == row$hyperParameter)[1]
      stop(messages$errorInvalidHyperParameter(
        row_num, row$name, row$hyperParameter, row$hyperDistribution, dist_params
      ))
    }
  }
}

.validateDistributionParameterDefinition <- function(dtPrior) {
  for (i in seq_len(nrow(dtPrior))) {
    row <- dtPrior[i]
    dist_params <- getDistributionParameters(row$distribution)
    .validateParameterTypeValue(i, row, dist_params, "p1")
    .validateParameterTypeValue(i, row, dist_params, "p2")
    .validateParameterTypeValue(i, row, dist_params, "p3")
  }
}

.validateParameterTypeValue <- function(rowNum, row, distParams, param) {
  paramType <- paste0(param, "_type")
  paramValue <- paste0(param, "_value")
  typeValue <- row[[paramType]]

  if (is.na(typeValue) || typeValue == "") return(invisible())

  if (!typeValue %in% distParams) {
    stop(messages$errorInvalidDistributionParameter(
      rowNum, row$name, paramType, typeValue, row$distribution, distParams
    ))
  }

  valueContent <- row[[paramValue]]
  if (is.na(valueContent) || valueContent == "") {
    stop(messages$errorMissingDistributionParameterValue(
      rowNum, row$name, paramType, typeValue
    ))
  }
}


#' Adjust Hyperparameters
#'
#' This function adjusts hyperparameters based on prior data and specified start values.
#' It filters out non-hyperparameter entries not available in startValues, and calculates
#' the log truncation offset for hyperparameters.
#'
#' @param dtPrior A data.table containing prior data, which includes hyperparameters
#'                and their associated values.
#' @param dtStartValues A data.table containing individual starting values for hyperparameters,
#'                      including names, categorical covariates, and minimum and maximum values.
#'
#' @return A data.table containing adjusted hyperparameters with calculated log truncation offsets.
#'
#' @keywords internal
#' @noRd
.adjustHyperParameter <- function(dtPrior, dtStartValues) {
  # Keep non-hyperParameter rows
  dtPriorNew <- dtPrior[valueMode != PARAMETERTYPE$hyperParameter]

  # Reduce hyperparameter to match available data
  dtHyperParameter <- dtPrior[valueMode == PARAMETERTYPE$hyperParameter] %>%
    merge(
      unique(dtStartValues[, .(name, categoricCovariate)]),
      by = c("name", "categoricCovariate")
    )

  dtPriorNew <- rbind(dtPriorNew, dtHyperParameter)

  return(dtPriorNew)
}

#' Get Hyper Parameters
#'
#' This function retrieves hyperparameters from the prior definition.
#'
#' @param dtPrior A data.table containing prior definitions.
#'
#' @return A data.table containing hyperparameters and their distributions.
#' @keywords internal
#' @noRd
.getHyperParameter <- function(dtPrior) {
  # initialize variable to avoid linter message
  valueMode <- NULL

  dtHyperParameter <-
    dtPrior[valueMode == PARAMETERTYPE$hyperParameter] %>%
    dplyr::select(any_of(c(
      "name",
      "hyperParameter",
      "categoricCovariate",
      "value",
      "hyperDistribution",
      "scaling"
    )))

  return(dtHyperParameter)
}

# Individual StartValue s-----------------

#' Validate Individual Start Values
#'
#' This function validates and processes individual start values based on configuration data.
#'
#' @param dtStartValues A data.table containing individual start values from configuration.
#' @param dtDefinition A data.table containing parameter definitions from configuration.
#' @param dtHyperParameter A data.table containing hyperparameters and their distributions.
#' @param dataObserved A data.table containing observed data.
#'
#' @return A data.table with validated and processed start values.
#' @keywords internal
#' @noRd
.validateIndividualStartValues <-
  function(dtStartValues, dtDefinition, dtHyperParameter, dataObserved) {
    # initialize variables to avoid linter messages
    value <- startValue <- NULL

    # use only values available in observed data
    dtStartValues <- dtStartValues[
      individualId %in% unique(dataObserved$individualId)
    ]

    # validate
    if (nrow(dtStartValues) == 0) {
      return(dtStartValues)
    }

    checkmate::assertNames(
      tolower(dtStartValues$scaling),
      subset.of = unlist(SCALING)
    )
    checkmate::assertLogical(
      as.logical(dtStartValues$useAsFactor),
      any.missing = FALSE
    )
    validateGroupConsistency(
      dt = dtStartValues,
      valueColumns = c("minValue", "maxValue", "scaling", "useAsFactor"),
      groupingColumns = c("name", "categoricCovariate")
    )

    # check consistency with definitions
    .checkConsistencyWithDefinition(
      dtDefinition[valueMode == PARAMETERTYPE$individual],
      colNamesDefiniton = c("minValue", "maxValue", "scaling", "useAsFactor"),
      dtStartValues,
      colNamesTable = c("minValue", "maxValue", "scaling", "useAsFactor"),
      tableName = "Prior"
    )

    .checkDuplicates(
      dt = dtStartValues,
      identifierCols = c("name", "categoricCovariate", "individualId"),
      sheetName = "StartValues"
    )

    checkmate::assertNumeric(dtStartValues$minValue, any.missing = FALSE)
    checkmate::assertNumeric(dtStartValues$maxValue, any.missing = FALSE)

    dtStartValues <- .checkMinMaxValues(dtStartValues)

    # Randomize startValues
    dtStartValuesNew <- data.table::rbindlist(
      lapply(
        split(dtStartValues, by = c("name", "categoricCovariate")),
        .randomizeIndividualStartValues,
        dtHyperParameter = dtHyperParameter
      )
    )

    dtStartValuesNew[, startValue := value]

    dtStartValuesNew[, id := paste0("S", .I)]

    return(dtStartValuesNew)
  }


#' Randomize Start Values
#'
#' This function processes a single group of start values, merging with hyperparameters and generating new values.
#'
#' @param indGroup A data.table containing a subset of start values for a specific individual group.
#' @param dtHyperParameter A data.table containing hyperparameters and their distributions.
#'
#' @return A data.table with updated start values for the individual group.
#' @keywords internal
#' @noRd
.randomizeIndividualStartValues <-
  function(indGroup, dtHyperParameter) {
    # initialize variable to avoid linter message
    name <- categoricCovariate <- scaling <- value <- minValue <- maxValue <- NULL

    # Merge with hyperparameters
    tmp <- data.table()
    if (nrow(dtHyperParameter) > 0) {
      tmp <-
        merge(
          dtHyperParameter,
          unique(indGroup[, .(name, categoricCovariate)]),
          by = c("name", "categoricCovariate")
        )
    }

    if (nrow(tmp) > 0) {
      hyperDistribution <- tmp$hyperDistribution[1]
      # Create a list of parameters for the distribution function
      paramList <- stats::setNames(tmp$value, tmp$hyperParameter)
    } else {
      hyperDistribution <- "unif"
      paramList <- list(
        min = indGroup$minValue[1],
        max = indGroup$maxValue[1]
      )
    }

    # Generate new values based on the distribution
    trials <- 0
    nNew <- sum(is.na(indGroup$value))

    while (nNew > 0 & trials < 10) {
      values <-
        do.call(paste0("r", hyperDistribution), c(list(n = nNew), paramList))
      indGroup[is.na(indGroup$value), value := values]

      # set Values outside limits to limits
      indGroup[value <= minValue, value := NA]
      indGroup[value >= maxValue, value := NA]

      nNew <- sum(is.na(indGroup$value))
      trials <- trials + 1
    }
    if (nNew > 0) {
      stop(messages$errorRandomStartValuesNotPossible(indGroup$name[1]))
    }

    # Check if all values are within the distribution range
    probs <-
      do.call(
        paste0("d", hyperDistribution),
        c(list(x = indGroup$value), paramList)
      )

    if (any(is.na(probs)) | any(probs <= 0)) {
      writeTableToLog(indGroup[which(is.na(probs) | probs <= 0)])
      stop(messages$errorStartValuesOutsideDistributionRange())
    }

    return(indGroup)
  }


# Mapped Paths ---------
#' Validate and Process Mapped Paths
#'
#' This function validates and processes mapped paths for parameter mapping.
#'
#' @param dtMappedPaths A data.table containing mapped parameter paths from configuration.
#' @param dtPrior A data.table containing prior definitions.
#' @param dtStartValues A data.table containing start values.
#' @param scenarioList A list of scenarios to be used in the optimization.
#'
#' @return A data.table containing processed mapped paths for parameters.
#' @keywords internal
#' @noRd
.validateMappedPaths <- # nolint indentation
  function(dtMappedPaths, dtPrior, dtStartValues, scenarioList) {
    # initialize variable to avoid linter message
    scenarioName <- linkedParameters <- NULL

    if (any(dtPrior$valueMode == PARAMETERTYPE$global)) {
      dtDefinition <-
        dtPrior[
          valueMode %in% PARAMETERTYPE$global,
          c("name", "unit", "useAsFactor")
        ]
    } else {
      dtDefinition <- data.table()
    }
    if (any(dtPrior$valueMode == PARAMETERTYPE$hyperParameter)) {
      dtDefinition <-
        rbind(
          dtDefinition,
          dtPrior[
            valueMode %in% PARAMETERTYPE$hyperParameter,
            c("name", "unit")
          ] %>%
            unique() %>%
            merge(
              dtStartValues[, c("name", "useAsFactor")] %>% unique(),
              by = c("name")
            ) %>%
            unique()
        )
    }

    .checkDuplicates(
      dt = dtMappedPaths,
      identifierCols = c("name", "linkedParameters"),
      sheetName = "MappedPaths"
    )

    checkmate::assertNames(
      unique(dtMappedPaths$name),
      must.include = unique(dtDefinition$name)
    )

    dtMappedPaths <- dtMappedPaths %>%
      merge(
        dtDefinition[, c("name", "unit", "useAsFactor")],
        by = "name",
        sort = FALSE
      )
    dtMappedPaths[is.na(unit), unit := ""]

    for (scenarioName in names(scenarioList)) {
      scenario <- scenarioList[[scenarioName]]

      sim <- scenario$simulation
      dtMappedPaths[, (scenarioName) := NA_real_]

      for (dp in split(dtMappedPaths, by = "linkedParameters")) {
        if (
          is.na(dp$scenarios) ||
            grepl(scenarioName, splitInputs(dp$scenarios))
        ) {
          par <-
            ospsuite::getParameter(
              path = dp$linkedParameters,
              container = sim,
              stopIfNotFound = FALSE
            )
          if (is.null(par)) {
            multiplicator <- NA
          } else if (as.logical(dp$useAsFactor)) {
            multiplicator <- par$value
          } else {
            multiplicator <-
              ospsuite::toBaseUnit(
                quantityOrDimension = par$dimension,
                values = 1,
                unit = dp$unit
              )
          }
          dtMappedPaths[
            linkedParameters == dp$linkedParameters,
            (scenarioName) := as.numeric(multiplicator)
          ]

          if (
            !(dp$linkedParameters %in% scenario$population$allParameterPaths) &
              !is.na(multiplicator)
          ) {
            scenario$population$setParameterValues(
              parameterOrPath = dp$linkedParameters,
              values = rep(par$value, scenario$population$count)
            )
          }
        }
      }
    }

    return(dtMappedPaths)
  }


# get Tables -----------

#' Get Current Configuration Table
#'
#' This function retrieves the current configuration table from the specified sheet in the Excel workbook.
#'
#' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including paths to Excel files.
#' @param dtList A list of data.tables containing the values.
#' @param sheetName A character string specifying the name of the sheet to retrieve data from. Options are 'Prior' or 'IndividualStartValues'.
#'
#' @return A data.table containing the current configuration values.
#' @export
#' @family configuration
getCurrentConfigTable <- function(
  projectConfiguration,
  dtList,
  bMLMConfigFile = "BMLMConfiguration.xlsx",
  sheetName = c("Prior", "IndividualStartValues")
) {
  sheetName <- match.arg(sheetName)

  if (sheetName == "IndividualStartValues" & nrow(dtList$startValues) == 0) {
    warning(messages$warningNoIndividualStartValues())
    return(data.table())
  }

  identifier <- switch(
    sheetName,
    Prior = c("name", "hyperParameter", "categoricCovariate"),
    IndividualStartValues = c("name", "individualId", "categoricCovariate")
  )

  dtOld <- switch(
    sheetName,
    Prior = dtList$prior,
    IndividualStartValues = dtList$startValues
  )

  bMLMConfigFileTotalPath <- file.path(
    projectConfiguration$configurationsFolder,
    bMLMConfigFile
  )

  if (!file.exists(bMLMConfigFileTotalPath)) {
    stop(
      bMLMConfigFile,
      " not found in configurations folder: ",
      projectConfiguration$configurationsFolder,
      "\n",
      "Please create it using addBMLMPConfiguration() first."
    )
  }

  wb <- openxlsx::loadWorkbook(
    file = bMLMConfigFileTotalPath
  )

  dtNew <- .addFinalValue(
    wb,
    sheetName = sheetName,
    identifier = identifier,
    newTable = dtOld
  )

  return(dtNew[-1, ])
}

# auxiliaries --------------
#' Check Consistency with Parameter Definition
#'
#' Verifies that parameter specifications are consistent with their definitions.
#'
#' @param dtDefinition A data.table containing parameter definitions.
#' @param colNamesDefiniton Column names from definition (note: parameter name has typo in variable name).
#' @param dt A data.table to check.
#' @param colNamesTable Column names from table to check.
#' @param tableName Name of table for error messages.
#'
#' @return NULL (invisibly). Warns if inconsistencies are found.
#' @keywords internal
#' @noRd
.checkConsistencyWithDefinition <- function(
  dtDefinition,
  colNamesDefiniton,
  dt,
  colNamesTable,
  tableName
) {
  tmp <- merge(
    dtDefinition %>%
      dplyr::select(any_of(c("name", colNamesDefiniton))) %>%
      unique(),
    dt %>%
      dplyr::select(any_of(c("name", colNamesTable))) %>%
      unique() %>%
      setnames(old = colNamesTable, new = colNamesDefiniton),
    by = "name",
    all.y = TRUE,
    suffixes = c("", paste0(".", tableName))
  )

  if (nrow(tmp) > 0) {
    for (col in colNamesDefiniton) {
      tmpInconsistent <- tmp[get(col) != get(paste0(col, ".", tableName))]
      if (nrow(tmpInconsistent) > 0) {
        print(tmpInconsistent)
        warning(messages$warningInconsistentDefinition(
          tableName,
          col,
          tmpInconsistent$name
        ))
      }
    }
  }
  return(invisible())
}


#' Add Min and Max Values
#'
#' This function merges a data.table with min and max values from a definition data.table.
#'
#' @param dt A data.table to which minValue and maxValue will be added.
#'
#' @return A data.table with minValue and maxValue added.
#' @keywords internal
#' @noRd
.checkMinMaxValues <- function(dt) {
  # initialize variables to avoid linter messages
  minValue <- value <- maxValue <- valueMode <- scaling <- startValue <- NULL

  dt[, value := startValue]

  tmpFailing <- dt[value > maxValue | value < minValue]
  if (nrow(tmpFailing) > 0) {
    writeTableToLog(tmpFailing)
    stop(messages$errorValuesNotSatisfyCondition())
  }

  if ("scaling" %in% names(dt)) {
    tmpFailing <- dt[
      scaling == SCALING$log &
        (value <= 0 | minValue < 0 | maxValue < 0)
    ]
    if ("valueMode" %in% names(dt)) {
      tmpFailing <- tmpFailing[valueMode != PARAMETERTYPE$hyperParameter]
    }

    if (nrow(tmpFailing) > 0) {
      writeTableToLog(tmpFailing)
      stop(messages$errorColumnsNotPositiveForLogScaling())
    }
  }

  return(dt)
}
#' Check for Duplicates in Data Frames
#'
#' This function checks for duplicates in specified columns of a data frame
#' and throws an error if duplicates are found. It generates a descriptive
#' error message indicating which parameters are duplicated.
#'
#' @param dt A data.table to check for duplicates.
#' @param identifierCols A character vector of column names to check for uniqueness.
#' @param sheetName A character string representing the name of the sheet for error messages.
#'
#' @return NULL (invisibly). Stops execution if duplicates are found.
#'
#' @keywords internal
#' @noRd
.checkDuplicates <- function(dt, identifierCols, sheetName) {
  if (any(duplicated(dt[, ..identifierCols]))) {
    duplicateNames <- unique(dt[duplicated(dt[, ..identifierCols]), ]$name)
    stop(messages$errorDuplicateNames(
      sheetName,
      identifierCols,
      duplicateNames
    ))
  }
  return(invisible(NULL))
}


#' Save Data Tables as CSV
#'
#' **DEPRECATED**: This function is no longer used. Configuration is now saved as a JSON snapshot only.
#' Kept for backward compatibility with existing tests and workflows.
#'
#' Saves the provided data tables to CSV files in the specified output directory.
#'
#' @param dtList A list containing data tables to be saved.
#' @param outputDir A character string representing the path to the output directory.
#'
#' @return NULL (invisibly).
#' @keywords internal
#' @noRd
.saveDataTablesAsCSV <- function(dtList, outputDir) {
  for (name in csvFiles <-
    c("data", "mappedPaths", "prior", "startValues")) {
    filePath <- file.path(outputDir, paste0(name, ".csv"))
    write.csv(
      dtList[[name]],
      file = filePath,
      row.names = FALSE,
      fileEncoding = "UTF-8"
    )
  }
  return(invisible(NULL))
}


#' Load Lists for Run
#'
#' This function loads the JSON configuration snapshot and data.csv from the output directory
#' and returns them as a list of data.tables. The JSON snapshot contains configuration data
#' (prior, startValues, mappedPaths), while data.csv contains the observed data snapshot
#' specific to this run.
#'
#' @param outputDir A character string representing the path to the output directory.
#' @param runName A character string representing the name of the run (not used currently,
#'                 kept for API compatibility).
#'
#' @return A list of data.tables (data, mappedPaths, prior, startValues) loaded
#'         from the JSON configuration snapshot and data.csv.
#'
#' @export
#' @family configuration
loadListsForRun <- function(outputDir, runName) {
  jsonPath <- file.path(outputDir, BMLM_INITIAL_CONFIG_FILENAME)
  dataPath <- file.path(outputDir, "data.csv")

  if (!file.exists(jsonPath)) {
    stop("Configuration snapshot not found at: ", jsonPath,
         "\nUnable to load run configuration.")
  }

  if (!file.exists(dataPath)) {
    stop("Data snapshot not found at: ", dataPath,
         "\nUnable to load run data.")
  }

  tryCatch(
    {
      # Load JSON snapshot (configuration only)
      configStructure <- jsonlite::fromJSON(
        jsonPath,
        simplifyVector = FALSE
      )

      # Convert to dataframes using ReportingFramework utility
      dtList <- ospsuite.reportingframework:::.rfWorkbookListStructureToDataFrames(
        configStructure
      )

      # Load data.csv (observed data specific to this run)
      dtData <- data.table::fread(
        dataPath,
        colClasses = "character"
      )
      dtList$data <- dtData

      # Convert all to data.table format and ensure required columns are properly typed
      dtList <- lapply(dtList, function(df) {
        dt <- data.table::as.data.table(df)

        # Ensure character columns
        if ("individualId" %in% names(dt)) {
          dt[, individualId := as.character(individualId)]
        }

        # Add parameter column for backward compatibility (name gets confused in some applications)
        if ("name" %in% names(dt)) {
          dt[, parameter := name]
        }

        return(dt)
      })

      return(dtList)
    },
    error = function(e) {
      stop("Failed to load run configuration from snapshots: ", e$message)
    }
  )
}
