#' Save Final Values to Tables
#'
#' This function saves final values from a provided data table to specified sheets in an Excel workbook.
#'
#' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including paths to Excel files.
#' @param dtList A list of data.tables containing the final values to be saved.
#'
#' @return An updated workbook object.
#' @keywords internal
#' @noRd
.saveFinalValuesToTables <- function(projectConfiguration, dtList) {
  wb <- openxlsx::loadWorkbook(
    file = projectConfiguration$addOns$bMLMConfigurationFile
  )

  dtNew <- .addFinalValue(
    wb,
    sheetName = "Prior",
    identifier = c("name", "hyperParameter", "categoricCovariate"),
    newTable = dtList$prior
  )
  xlsxWriteData(wb, sheetName = "Prior", dtNew)

  dtNew <- .addFinalValue(
    wb,
    sheetName = "IndividualStartValues",
    identifier = c("name", "individualId", "categoricCovariate"),
    newTable = dtList$startValues
  )
  xlsxWriteData(wb, sheetName = "IndividualStartValues", dtNew)

  openxlsx::saveWorkbook(
    wb = wb,
    file = projectConfiguration$addOns$bMLMConfigurationFile,
    overwrite = TRUE
  )

  return(invisible())
}
#' Create Individuals File for Optimization Run
#'
#' Creates a new Individuals.xlsx file for a specific optimization run by:
#' - Copying the original Individuals.xlsx
#' - Filtering to keep only individuals used in this optimization
#' - Updating virtual population names with run suffix
#'
#' @param individualsFile Path to the original Individuals.xlsx file.
#' @param outputDir Output directory for the new file.
#' @param runName Name of the optimization run.
#' @param individualIds Character vector of individual IDs in this optimization.
#'
#' @return Path to the new Individuals_<runName>.xlsx file.
#' @keywords internal
#' @noRd
.createIndividualsFileForRun <- function(
  individualsFile,
  outputDir,
  runName,
  individualIds
) {
  newFileName <- paste0("Individuals_", runName, ".xlsx")
  newFilePath <- file.path(outputDir, newFileName)

  # Copy original file
  file.copy(individualsFile, newFilePath, overwrite = TRUE)

  # Load the new copy
  wb <- openxlsx::loadWorkbook(newFilePath)

  # Update IndividualBiometrics - keep only individuals from this run
  if ("IndividualBiometrics" %in% wb$sheet_names) {
    dtBiometrics <- xlsxReadData(wb, sheetName = "IndividualBiometrics")
    dtBiometrics <- dtBiometrics[individualId %in% individualIds]
    xlsxWriteData(
      wb = wb,
      sheetName = "IndividualBiometrics",
      dt = dtBiometrics
    )
  }

  # Update VirtualTwinPopulation - filter by individualId and add run suffix to populationName
  if ("VirtualTwinPopulation" %in% wb$sheet_names) {
    dtVirtual <- xlsxReadData(wb, sheetName = "VirtualTwinPopulation")
    dtVirtual <- dtVirtual[individualId %in% individualIds]
    if (nrow(dtVirtual) > 0 && "populationName" %in% names(dtVirtual)) {
      dtVirtual[, populationName := paste0(populationName, "_", runName)]
    }
    xlsxWriteData(wb = wb, sheetName = "VirtualTwinPopulation", dt = dtVirtual)
  }

  # Delete individual sheets not in this run
  sheetsToDelete <- setdiff(
    wb$sheet_names,
    c(
      "IndividualBiometrics",
      "VirtualTwinPopulation",
      "template_Ind",
      "ParameterDefinition"
    )
  )

  # Keep only individuals from this run
  sheetsToDelete <- sheetsToDelete[
    !(sheetsToDelete %in% paste0(individualIds, "_", runName))
  ]

  for (sheet in sheetsToDelete) {
    # Only delete if it looks like an individual sheet (contains underscore and is not template/special)
    if (grepl("_", sheet) && !grepl("^template|^Parameter", sheet)) {
      tryCatch(
        openxlsx::removeWorksheet(wb, sheet),
        error = function(e) NULL
      )
    }
  }

  # Save the modified workbook
  openxlsx::saveWorkbook(wb = wb, file = newFilePath, overwrite = TRUE)

  return(newFilePath)
}

#' Export Individual Values to Configuration Table
#'
#' Exports optimized individual parameter values by creating a new Individuals.xlsx file
#' (named `Individuals_<runName>.xlsx`) containing:
#' - Only individuals used in this optimization
#' - Updated individual parameter sheets with optimized values
#' - Filtered VirtualTwinPopulation with updated population names
#'
#' This preserves the original Individuals.xlsx and allows easy switching between
#' different optimization configurations.
#'
#' @param projectConfiguration A ProjectConfiguration object containing project configuration details.
#' @param scenarioList A list of scenarios, each containing simulation parameters.
#' @param dtList A data.table containing BMLM configuration tables.
#' @param runName A character string identifying the optimization run.
#'
#' @return Path to the new Individuals_<runName>.xlsx file (invisibly).
#' @keywords internal
#' @noRd
.exportIndividualValuesToConfigTable <- function(
  projectConfiguration,
  scenarioList,
  dtList,
  runName
) {
  individualIds <- unique(dtList$startValues$individualId)

  # Create new Individuals file for this run
  newIndividualsFile <- .createIndividualsFileForRun(
    individualsFile = projectConfiguration$individualsFile,
    outputDir = dirname(projectConfiguration$individualsFile),
    runName = runName,
    individualIds = individualIds
  )

  # Open the new file
  wb <- openxlsx::loadWorkbook(newIndividualsFile)

  # Process each individual
  invisible(lapply(individualIds, function(indId) {
    message(paste(
      "export values for",
      indId,
      "to",
      basename(newIndividualsFile)
    ))

    # Prepare parameter data for this individual
    dtAdd <- .prepareIndividualParametersForExport(
      dtList,
      indId,
      scenarioList
    )

    # Update units for factor parameters
    dtAdd <- .updateParameterUnitsForFactors(
      dtAdd,
      scenarioList,
      dtList$data,
      indId
    )

    # Merge with existing sheet and save
    .mergeAndSaveIndividualSheet(
      wb,
      dtAdd,
      indId,
      "",
      projectConfiguration
    )
  }))

  openxlsx::saveWorkbook(
    wb = wb,
    file = newIndividualsFile,
    overwrite = TRUE
  )

  message(paste("Individuals exported to:", newIndividualsFile))
  message(paste(
    "Switch configuration with: projectConfiguration$individualsFile <- '",
    basename(newIndividualsFile),
    "'",
    sep = ""
  ))

  return(invisible(newIndividualsFile))
}


#' Export Individual Results to PKML
#'
#' This function exports individual results to a PKML file for a specified individual ID across scenarios.
#'
#' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including paths for saving PKML files.
#' @param scenarioList A list of scenarios, each containing simulation parameters.
#' @param dtList A list of data.tables containing prior, start values, and mapped paths.
#' @param outputDir A string representing the directory where the PKML files will be saved.
#' @param individualId A string representing the ID of the individual whose results will be exported.
#'
#' @return NULL
#' @keywords internal
#' @noRd
.exportIndividualResultsToPkml <- function(
  projectConfiguration,
  scenarioList,
  dtList,
  outputDir,
  individualId
) {
  invisible(lapply(names(scenarioList), function(scenarioName) {
    .updateParameterValues(
      scenarioName = scenarioName,
      scenario = scenarioList[[scenarioName]],
      dtPrior = dtList$prior,
      dtStartValues = dtList$startValues,
      dtMappedPaths = dtList$mappedPaths
    )
  }))

  for (scenarioName in names(scenarioList)) {
    if (
      individualId %in%
        scenarioList[[scenarioName]]$population$getCovariateValues(
          "ObservedIndividualId"
        )
    ) {
      population <-
        ospsuite::populationToDataFrame(
          scenarioList[[scenarioName]]$population
        ) %>%
        setDT()
      individual <-
        population[ObservedIndividualId == individualId] %>%
        dplyr::select(
          !any_of(
            c(
              "IndividualId",
              scenarioList[[scenarioName]]$population$allCovariateNames
            )
          )
        )
      sourceFile <-
        scenarioList[[scenarioName]]$simulation$sourceFile
      simNew <- ospsuite::loadSimulation(sourceFile)
      ospsuite::setParameterValuesByPath(
        parameterPaths = names(individual),
        values = unname(unlist(individual[1, ])),
        simulation = simNew,
        stopIfNotFound = FALSE
      )
      ospsuite::saveSimulation(
        simulation = simNew,
        filePath = file.path(
          outputDir,
          gsub(
            "\\.pkml",
            paste0("_", individualId, ".pkml"),
            basename(sourceFile)
          )
        )
      )
    }
  }

  return(invisible())
}

#' Export Optimized Population
#'
#' This function exports optimized population data to CSV files for each scenario in the scenario list.
#'
#' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including paths for saving population files.
#' @param dtList A list of data.tables containing the prior, start values, and mapped paths.
#' @param scenarioList A list of scenarios, each containing simulation parameters.
#' @param runName A string representing the name of the run.
#' @param addAsNewScenarios A boolean indicating whether to add new scenarios to the workbook.
#' @param overwrite A boolean indicating whether to overwrite existing files.
#'
#' @return NULL
#' @keywords internal
#' @noRd
.exportOptimizedPopulation <-
  function(
    projectConfiguration,
    dtList,
    scenarioList,
    runName,
    addAsNewScenarios = TRUE,
    overwrite = FALSE
  ) {
    # initialize variable to avoid linter message
    scenario_name <- populationId <- NULL # nolint camelCase, variable is derived by column name esqlabR

    invisible(lapply(names(scenarioList), function(scenarioName) {
      .updateParameterValues(
        scenarioName = scenarioName,
        scenario = scenarioList[[scenarioName]],
        dtPrior = dtList$prior,
        dtStartValues = dtList$startValues,
        dtMappedPaths = dtList$mappedPaths
      )
    }))

    for (scenarioName in names(scenarioList)) {
      newPopName <- paste0(
        scenarioList[[scenarioName]]$scenarioConfiguration$populationId,
        "_",
        runName,
        ".csv"
      )
      if (
        file.exists(file.path(
          projectConfiguration$populationsFolder,
          newPopName
        )) &
          !overwrite
      ) {
        message(paste("no export of", newPopName, "file already exists."))
      } else {
        message(paste("export", newPopName))
        ospsuite::exportPopulationToCSV(
          population = scenarioList[[scenarioName]]$population,
          filePath = file.path(
            projectConfiguration$populationsFolder,
            newPopName
          )
        )
      }
    }

    if (addAsNewScenarios) {
      wb <- openxlsx::loadWorkbook(projectConfiguration$scenariosFile)
      dt <- xlsxReadData(wb, sheetName = "Scenarios")

      dtSc <- dt[scenario_name %in% names(scenarioList)]
      dtSc[, scenario_name := paste0(scenario_name, "_", runName)]
      dtSc[, populationId := paste0(populationId, "_", runName)]

      if (overwrite) {
        dt <- dt[!(scenario_name %in% dtSc$scenario_name)]
      } else {
        dtSc <- dtSc[!(scenario_name %in% dt$scenario_name)]
      }

      xlsxWriteData(wb, sheetName = "Scenarios", dt = rbind(dt, dtSc))

      openxlsx::saveWorkbook(
        wb = wb,
        file = projectConfiguration$scenariosFile,
        overwrite = TRUE
      )
    }

    return(invisible())
  }


#' Export Global and HyperParameter Parameters to Configuration Tables
#'
#' This function exports global parameters from the provided data table to a new sheet in the model parameters Excel file.
#' Factor parameters are included in export; only ambiguous factors are excluded.
#'
#' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including the path to the model parameters file.
#' @param dtList A list of data.tables containing the prior values.
#' @param sheetName A string representing the name of exported sheet.
#' @param overwrite A boolean indicating whether to overwrite an existing sheet.
#'
#' @return NULL
#' @keywords internal
#' @noRd
.exportModelParametersToConfigTables <- function(
  projectConfiguration,
  dtList,
  sheetName,
  overwrite = FALSE
) {
  dtExport <- dtList$prior[
    valueMode != PARAMETERTYPE$outputError
  ]

  if (nrow(dtExport) == 0) {
    message("no parameters to export")
    return(invisible())
  }

  # Detect and handle ambiguous factor parameters
  factorResult <- .detectAndHandleAmbiguousFactors(
    dtExport,
    dtList$mappedPaths[, c("name", "linkedParameters")]
  )
  dtExport <- factorResult$dtExport

  if (nrow(dtExport) == 0) {
    message("no parameters to export")
    return(invisible())
  }

  wbMP <- openxlsx::loadWorkbook(projectConfiguration$modelParamsFile)
  wbPop <- openxlsx::loadWorkbook(projectConfiguration$populationsFile)

  for (covariate in unique(dtExport$categoricCovariate)) {
    exportSheets <- .extractParameterValues(
      dtExport = dtExport[categoricCovariate == covariate],
      dtMappedPaths = dtList$mappedPaths[, c("name", "linkedParameters")]
    )

    wbMP <- .addExportSheet(
      wb = wbMP,
      dt = exportSheets$global,
      covariate = covariate,
      overwrite = overwrite,
      suffix = "global",
      sheetName = sheetName
    )
    wbMP <- .addExportSheet(
      wb = wbMP,
      dt = exportSheets$median,
      covariate = covariate,
      overwrite = overwrite,
      suffix = "median",
      sheetName = sheetName
    )
    wbPop <- .addExportSheet(
      wb = wbPop,
      dt = exportSheets$population,
      covariate = covariate,
      overwrite = overwrite,
      suffix = "",
      sheetName = sheetName,
      toModelParameters = FALSE
    )
  }
  openxlsx::saveWorkbook(
    wb = wbMP,
    file = projectConfiguration$modelParamsFile,
    overwrite = TRUE
  )
  openxlsx::saveWorkbook(
    wb = wbPop,
    file = projectConfiguration$populationsFile,
    overwrite = TRUE
  )

  return(invisible())
}
# auxiliaries ------------
#' Export Global and HyperParameter Parameters to Configuration Tables
#'
#' This function exports global parameters from the provided data table to a new sheet in the model parameters Excel file.
#'
#' @param projectConfiguration A ProjectConfiguration object containing project configuration details, including the path to the model parameters file.
#' @param dtList A list of data.tables containing the prior values.
#' @param sheetName A string representing the name of exported sheet.
#' @param overwrite A boolean indicating whether to overwrite an existing sheet.
#'
#' @return NULL
#' @keywords internal
#' @noRd
#' Detect and Handle Ambiguous Factor Parameters
#'
#' Checks if factor parameters have conflicting values for the same linkedParameter.
#' Only truly ambiguous cases (same parameter + linkedParameter with different values) are flagged.
#'
#' @param dtExport A data.table with parameters including linkedParameters.
#' @param dtMappedPaths A data.table with parameter name to linkedParameters mapping.
#'
#' @return A list with:
#'   - dtExport: data.table with ambiguous factors removed
#'   - ambiguousNames: character vector of removed parameter names (for warning)
#' @keywords internal
#' @noRd
.detectAndHandleAmbiguousFactors <- function(dtExport, dtMappedPaths) {
  # Get factor parameters with their linked paths
  dtFactors <- dtExport[useAsFactor == TRUE]

  if (nrow(dtFactors) == 0) {
    return(list(dtExport = dtExport, ambiguousNames = character()))
  }

  # Merge to get linkedParameters for each factor
  dtFactorsWithPaths <- merge(
    dtFactors[, c("name", "value", "hyperParameter")],
    dtMappedPaths[, c("name", "linkedParameters")],
    by = "name",
    allow.cartesian = TRUE
  )

  # Check for conflicting values: same parameter + same linkedParameter with different values
  dtFactorsWithPaths[,
    .SD[.N > 1 & uniqueN(value) > 1],
    by = c("name", "linkedParameters")
  ]

  ambiguous <- dtFactorsWithPaths[,
    if (.N > 1 && uniqueN(value) > 1) {
      name
    } else {
      character()
    },
    by = c("name", "linkedParameters")
  ]

  ambiguousNames <- unique(ambiguous$V1)

  if (length(ambiguousNames) > 0) {
    warning(messages$warningFactorParametersNotExported(ambiguousNames))
    dtExport <- dtExport[!(name %in% ambiguousNames & useAsFactor == TRUE)]
  }

  return(list(dtExport = dtExport, ambiguousNames = ambiguousNames))
}
#' Update Individual Biometrics Sheet
#'
#' Copies biometric data for selected individuals and adds them with run suffix.
#'
#' @param wb An openxlsx workbook object.
#' @param dtList A list containing startValues data.table.
#' @param runName A character string for the run name suffix.
#'
#' @return The updated workbook object.
#' @keywords internal
#' @noRd

#' Prepare Individual Parameters for Export
#'
#' Extracts, transforms, and validates parameter data for a single individual.
#'
#' @param dtList A list containing startValues, mappedPaths, and data tables.
#' @param indId A character string for the individual ID.
#' @param scenarioList A list of scenarios.
#'
#' @return A data.table with prepared parameters.
#' @keywords internal
#' @noRd
.prepareIndividualParametersForExport <- function(
  dtList,
  indId,
  scenarioList
) {
  # Get optimized values for this individual
  dtInd <- dtList$startValues[
    individualId == indId,
    c("name", "categoricCovariate", "value")
  ]

  dtAdd <- .addContainerAndParameterPath(
    dtExport = dtInd,
    dtMappedPaths = dtList$mappedPaths
  ) %>%
    setnames(old = c("unit"), new = c("units"))

  # Get scenarios for this individual
  scenarios <- unique(dtList$data[individualId == indId]$scenario)

  # Melt scenario columns
  dtAdd <- dtAdd[, !c("scenarios"), with = FALSE] %>%
    melt(
      value.name = "multiplicator",
      variable.name = "scenario",
      measure.vars = scenarios
    )

  # Remove duplicates and validate
  dtAdd <- unique(dtAdd[, !c("scenario"), with = FALSE])
  if (any(duplicated(dtAdd$linkedParameters))) {
    stop(messages$errorExportAmbiguousValues())
  }

  # Apply multiplicators for factor parameters
  dtAdd[useAsFactor == 1, value := value * multiplicator]

  return(dtAdd)
}

#' Update Parameter Units for Factors
#'
#' Updates parameter units for factor parameters based on simulation definitions.
#'
#' @param dtAdd A data.table with parameters.
#' @param scenarioList A list of scenarios.
#' @param dtData A data.table containing scenario information.
#' @param individualId A character string for the individual ID.
#'
#' @return The data.table with updated units.
#' @keywords internal
#' @noRd
.updateParameterUnitsForFactors <- function(
  dtAdd,
  scenarioList,
  dtData,
  individualId
) {
  scenarios <- unique(dtData[individualId == individualId]$scenario)

  for (iRow in which(dtAdd$useAsFactor == 1)) {
    p <- getParameter(
      container = scenarioList[[scenarios[[1]]]]$simulation,
      path = dtAdd$linkedParameters[iRow]
    )
    dtAdd$units[iRow] <- p$unit
  }

  return(dtAdd)
}

#' Merge and Save Individual Sheet
#'
#' Creates or loads individual sheet, merges with new parameters, and saves to workbook.
#'
#' @param wb An openxlsx workbook object.
#' @param dtAdd A data.table with new parameters.
#' @param individualId A character string for the individual ID.
#' @param runName A character string for the run name suffix.
#' @param projectConfiguration A ProjectConfiguration object.
#'
#' @return NULL (invisibly). Updates workbook in place.
#' @keywords internal
#' @noRd
.mergeAndSaveIndividualSheet <- function(
  wb,
  dtAdd,
  individualId,
  runName,
  projectConfiguration
) {
  # Use original ID if runName is empty, otherwise append suffix
  newSheetName <- if (nchar(runName) > 0) {
    paste0(individualId, "_", runName)
  } else {
    individualId
  }

  # Get existing sheet or create new template
  if (newSheetName %in% wb$sheet_names) {
    dt <- xlsxReadData(wb, sheetName = newSheetName)
  } else {
    dt <- data.table(
      "container Path" = character(),
      "parameter Name" = character(),
      value = numeric(),
      units = character()
    )
  }

  # Merge new parameters with existing
  dtAdd <- dtAdd[, names(dt), with = FALSE]
  dt <- rbind(dt, dtAdd)

  # Keep latest values for duplicates
  dt <- dt[
    !duplicated(dt[, c("container Path", "parameter Name")], fromLast = TRUE)
  ]

  # Add or update sheet in workbook
  xlsxAddDataUsingTemplate(
    wb = wb,
    templateSheet = "template_Ind",
    sheetName = newSheetName,
    dtNewData = dt,
    templateXlsx = "Individuals.xlsx"
  )

  return(invisible())
}
#' Load Aliases Sheet
#'
#' Loads the .aliases sheet from workbook if it exists.
#'
#' @param wb An openxlsx workbook object.
#'
#' @return A data.table with columns 'alias' and 'longName', or NULL if .aliases sheet doesn't exist.
#' @keywords internal
#' @noRd
.loadAliasesSheet <- function(wb) {
  if (!(".aliases" %in% wb$sheet_names)) {
    return(NULL)
  }

  dt <- xlsxReadData(wb, sheetName = ".aliases")
  return(dt)
}

#' Validate Aliases Sheet
#'
#' Validates the .aliases sheet structure and content.
#'
#' @param dtAliases A data.table with aliases sheet data.
#' @param wb An openxlsx workbook object.
#'
#' @return NULL (invisibly). Throws error if validation fails.
#' @keywords internal
#' @noRd
.validateAliasesSheet <- function(dtAliases, wb) {
  if (is.null(dtAliases)) {
    return(invisible())
  }

  # Check required columns
  if (!all(c("alias", "longName") %in% names(dtAliases))) {
    stop(messages$errorAliasesSheetMissingColumns())
  }

  # Check for duplicate longNames
  if (anyDuplicated(dtAliases$longName) > 0) {
    stop(messages$errorAliasesSheetDuplicateLongNames())
  }

  # Check that longNames don't match existing sheet names (except .aliases itself)
  invalidSheets <- intersect(
    dtAliases$longName,
    setdiff(wb$sheet_names, ".aliases")
  )
  if (length(invalidSheets) > 0) {
    stop(messages$errorAliasesSheetConflictWithExistingSheets(invalidSheets))
  }

  return(invisible())
}

#' Save Aliases Sheet
#'
#' Saves the aliases sheet to workbook.
#'
#' @param wb An openxlsx workbook object.
#' @param dtAliases A data.table with aliases data.
#'
#' @return The updated workbook object (invisibly).
#' @keywords internal
#' @noRd
.saveAliasesSheet <- function(wb, dtAliases) {
  if (".aliases" %in% wb$sheet_names) {
    openxlsx::removeWorksheet(wb, ".aliases")
  }

  openxlsx::addWorksheet(wb, ".aliases")
  openxlsx::writeData(wb, sheet = ".aliases", x = dtAliases)

  return(invisible(wb))
}

#' Get Alias for Sheet Name
#'
#' Returns the alias for a sheet name, creating one if needed for long names.
#'
#' @param fullName The full desired sheet name.
#' @param dtAliases A data.table with existing aliases, or NULL.
#'
#' @return A list with elements: actualName (name to use), dtAliases (updated aliases), isNew (logical).
#' @keywords internal
#' @noRd
.getAliasForSheetName <- function(fullName, dtAliases) {
  # If name is short enough, no alias needed
  if (nchar(fullName) <= 31) {
    # Check if it already has an alias (shouldn't happen, but be safe)
    if (!is.null(dtAliases) && fullName %in% dtAliases$longName) {
      return(list(
        actualName = dtAliases[longName == fullName, alias],
        dtAliases = dtAliases,
        isNew = FALSE
      ))
    }

    return(list(
      actualName = fullName,
      dtAliases = dtAliases,
      isNew = FALSE
    ))
  }

  # Name is too long, need an alias
  if (!is.null(dtAliases) && fullName %in% dtAliases$longName) {
    # Alias already exists for this long name
    return(list(
      actualName = dtAliases[longName == fullName, alias],
      dtAliases = dtAliases,
      isNew = FALSE
    ))
  }

  # Need to create a new alias
  if (is.null(dtAliases)) {
    dtAliases <- data.table::data.table(
      alias = character(),
      longName = character()
    )
  }

  # Generate new alias: S001, S002, etc.
  existingAliases <- dtAliases$alias
  counter <- 1
  while (paste0("S", sprintf("%03d", counter)) %in% existingAliases) {
    counter <- counter + 1
  }
  newAlias <- paste0("S", sprintf("%03d", counter))

  # Add new alias
  dtAliases <- rbind(
    dtAliases,
    data.table::data.table(alias = newAlias, longName = fullName)
  )

  warning(messages$warningSheetNameExceedsExcelLimit(fullName, newAlias))

  return(list(
    actualName = newAlias,
    dtAliases = dtAliases,
    isNew = TRUE
  ))
}

#' Resolve Sheet Name with Alias Management
#'
#' Constructs sheet name, loads/validates aliases, and returns actual sheet name to use.
#'
#' @param wb An openxlsx workbook object.
#' @param sheetName A character string for the base sheet name.
#' @param covariate A character string for covariate.
#' @param suffix A character string suffix.
#'
#' @return A list with elements: actualName, fullName, dtAliases.
#' @keywords internal
#' @noRd
.resolveSheetName <- function(wb, sheetName, covariate, suffix) {
  # Construct the full sheet name
  sheetNameParts <- c(sheetName, covariate, suffix)
  fullSheetName <- paste(
    sheetNameParts[trimws(sheetNameParts) != ""],
    collapse = "_"
  )

  # Load and validate aliases sheet
  dtAliases <- .loadAliasesSheet(wb)
  if (!is.null(dtAliases)) {
    .validateAliasesSheet(dtAliases, wb)
  }

  # Get alias if needed
  aliasResult <- .getAliasForSheetName(fullSheetName, dtAliases)
  actualSheetName <- aliasResult$actualName
  dtAliases <- aliasResult$dtAliases

  return(list(
    actualName = actualSheetName,
    fullName = fullSheetName,
    dtAliases = dtAliases
  ))
}

#' Add Export Sheet
#'
#' Helper function to create or update export sheets in workbook.
#' Handles long sheet names by creating aliases when needed.
#'
#' @param wb An openxlsx workbook object.
#' @param dt A data.table with export data.
#' @param sheetName A character string for the sheet name.
#' @param covariate A character string for covariate handling.
#' @param overwrite A logical indicating whether to overwrite existing sheet.
#' @param suffix A character string suffix to append to sheet name.
#' @param toModelParameters A logical indicating target sheet type (default = TRUE).
#'
#' @return The updated workbook object (invisibly).
#' @keywords internal
#' @noRd
.addExportSheet <- function(
  wb,
  dt,
  sheetName,
  covariate,
  overwrite,
  suffix,
  toModelParameters = TRUE
) {
  if (nrow(dt) == 0) {
    return(wb)
  }

  # Resolve sheet name with alias management
  resolution <- .resolveSheetName(wb, sheetName, covariate, suffix)
  actualSheetName <- resolution$actualName
  fullSheetName <- resolution$fullName
  dtAliases <- resolution$dtAliases

  # Check if sheet already exists
  if (actualSheetName %in% wb$sheet_names & !overwrite) {
    warning(messages$errorSheetAlreadyExists(actualSheetName))
    # Save updated aliases if needed
    if (!is.null(dtAliases)) {
      wb <- .saveAliasesSheet(wb, dtAliases)
    }
    return(wb)
  }

  message(paste("export parameters to", actualSheetName))
  if (actualSheetName != fullSheetName) {
    message(paste("  (long name: '", fullSheetName, "')", sep = ""))
  }

  if (toModelParameters) {
    ospsuite.reportingframework::xlsxAddDataUsingTemplate(
      wb = wb,
      templateSheet = wb$sheet_names[1],
      sheetName = actualSheetName,
      dtNewData = dt,
      templateXlsx = "ModelParameters.xlsx"
    )
  } else {
    ospsuite.reportingframework::xlsxAddDataUsingTemplate(
      wb = wb,
      templateSheet = "Template_Variability",
      sheetName = actualSheetName,
      dtNewData = dt,
      templateXlsx = "Populations.xlsx"
    )
  }

  # Save updated aliases if needed
  if (!is.null(dtAliases)) {
    wb <- .saveAliasesSheet(wb, dtAliases)
  }

  return(wb)
}

#' Extract Parameter Values
#'
#' This function extracts the optimized  parameter values and merges them with mapped paths.
#'
#' @param dtExport A data.table containing identifier and parametertype of parameters to be exported
#' @param dtMappedPaths A data.tables containing mapped parameter paths.
#'
#' @return A list of data.table containing extracted sheet inputs for export
#' @keywords internal
#' @noRd
.extractParameterValues <- function(dtExport, dtMappedPaths) {
  exportSheets <- list(
    global = data.table(),
    median = data.table(),
    population = data.table(),
    individuals = data.table()
  )
  if (nrow(dtExport) == 0) {
    return(exportSheets)
  }

  dtExport <- .addContainerAndParameterPath(
    dtExport = dtExport,
    dtMappedPaths = dtMappedPaths
  )

  # Rename 'unit' column to 'units' for consistency
  setnames(dtExport, old = c("unit"), new = c("units"))

  # filter global values
  exportSheets[["global"]] <-
    dtExport[
      valueMode == PARAMETERTYPE$global,
      c("container Path", "parameter Name", "value", "units")
    ]

  # evaluate hyperParameters
  dtExport <- dtExport[
    valueMode != PARAMETERTYPE$global,
    c(
      "container Path",
      "parameter Name",
      "name",
      "units",
      "hyperDistribution",
      "hyperParameter",
      "value"
    )
  ]
  if (nrow(dtExport) > 0) {
    dtExport[,
      index := seq(1, .N),
      by = c(
        "container Path",
        "parameter Name",
        "name",
        "units",
        "hyperDistribution"
      )
    ]

    dtExport <- dcast(
      dtExport,
      `container Path` +
        `parameter Name` +
        name +
        units +
        hyperDistribution ~ index,
      value.var = c("hyperParameter", "value")
    ) %>%
      setnames(
        old = c(
          "name",
          "hyperDistribution",
          paste("hyperParameter", seq(1, 3), sep = "_"),
          paste("value", seq(1, 3), sep = "_")
        ),
        new = c(
          "parameter Group",
          "distribution",
          paste0("p", seq(1, 3), "_type"),
          paste0("p", seq(1, 3), "_value")
        ),
        skip_absent = TRUE
      )
    exportSheets[["population"]] <- copy(dtExport)

    dtExport[,
      value := apply(
        .SD,
        1,
        .calculateValueOfDistributionRow,
        value = 0.5,
        type = "Q",
        log = FALSE
      )
    ]
    exportSheets[["median"]] <- dtExport[, c(
      "container Path",
      "parameter Name",
      "value",
      "units"
    )]
  }

  return(exportSheets)
}
#' Add Final Value
#'
#' Helper function to add final optimized values to configuration sheets.
#'
#' @param wb An openxlsx workbook object.
#' @param sheetName A character string for the sheet name.
#' @param identifier A character vector of column names to use as identifiers.
#' @param newTable A data.table with new values to add.
#'
#' @return A data.table with merged values.
#' @keywords internal
#' @noRd
.addFinalValue <- function(wb, sheetName, identifier, newTable) {
  dt <- xlsxReadData(wb, sheetName = sheetName)
  headers <- names(dt)
  dtHeaders <- dt[1]
  dt <- dt[-1]

  dt[,
    (identifier) := lapply(.SD, function(x) ifelse(is.na(x), "", x)),
    .SDcols = identifier
  ]
  newTable[,
    (identifier) := lapply(.SD, function(x) ifelse(is.na(x), "", x)),
    .SDcols = identifier
  ]

  dt <- dt %>%
    dplyr::select(-dplyr::any_of(c("startValue", "finalValue"))) %>%
    merge(
      newTable %>%
        dplyr::select(dplyr::all_of(c(identifier, "startValue", "value"))) %>%
        data.table::setnames("value", "finalValue"),
      by = identifier,
      sort = FALSE
    )

  dt <- rbind(dtHeaders, dt, fill = TRUE) %>%
    setcolorder(c(
      headers[seq(1, which(headers == "startValue"))],
      "finalValue"
    ))

  return(dt)
}
#' Add Container and Parameter Path
#'
#' This function merges a data.table containing parameter values with mapped paths to extract respective container and parameter names.
#'
#' @param dtExport A data.table containing identifier and parameter type of parameters to be merged with mapped paths.
#' @param dtMappedPaths A data.table containing mapped parameter paths.
#'
#' @return A data.table that includes the mapped container paths and parameter names.
#' @keywords internal
#' @noRd
.addContainerAndParameterPath <- function(dtExport, dtMappedPaths) {
  dtExport <- merge(dtMappedPaths, dtExport, by = "name")

  dtExport[,
    `container Path` := sapply(strsplit(linkedParameters, "\\|"), function(x) {
      paste(x[-length(x)], collapse = "|")
    })
  ]
  dtExport[,
    `parameter Name` := sapply(strsplit(linkedParameters, "\\|"), function(x) {
      tail(x, n = 1)
    })
  ]

  return(dtExport)
}

#' Apply Variability to Parameter Group
#'
#' Applies variability to all parameters in a group with strict correlation.
#'
#' @param dtGroup A data.table with parameters in the group.
#' @param dtPopulation A data.table with population data.
#' @param nIndividuals An integer with number of individuals.
#'
#' @return The updated dtPopulation.
#' @keywords internal
#' @noRd
.applyVariabilityToGroup <- function(dtGroup, dtPopulation, nIndividuals) {
  nParams <- nrow(dtGroup)
  randomQuantiles <- runif(nIndividuals)

  for (i in seq_len(nParams)) {
    row <- dtGroup[i, ]
    paramPath <- row$parameterPath

    if (!(paramPath %in% names(dtPopulation))) {
      warning(messages$warningParameterNotFoundInPopulation(paramPath))
      next
    }

    newValues <- sapply(randomQuantiles, function(q) {
      .calculateValueOfDistributionRow(
        row = unlist(row[1]),
        type = "Q",
        value = q,
        log = FALSE
      )
    })

    if (any(is.na(newValues))) {
      stop(paste(
        "Parameter generation for",
        paramPath,
        "failed. Distributed parameter contains NA."
      ))
    }

    dtPopulation[[paramPath]] <- newValues
  }

  return(dtPopulation)
}

# exportPopulationWithVariability --------------
#' Export Population with Variability
#'
#' This function loads an existing population CSV file and generates new random parameter values
#' according to the distributions defined in a variability sheet. Parameters with the same
#' parameter group are strictly correlated.
#'
#' @param projectConfiguration A ProjectConfiguration object containing project configuration details,
#'   including the path to the populations folder and populations file.
#' @param populationName A string representing the name of the population (without .csv extension).
#' @param variabilitySheetName A string representing the name of the variability sheet in the
#'   Populations.xlsx file.
#' @param newName An optional string for the new population name. If NULL, defaults to
#'   paste(populationName, variabilitySheetName, sep = '_').
#' @param overwrite A logical indicating whether to overwrite an existing population file with the same name.
#'   Default is FALSE.
#'
#' @return NULL (invisible). The function saves a new population CSV file.
#' @export
#' @family export
exportPopulationWithVariability <- function(
  projectConfiguration,
  populationName,
  variabilitySheetName,
  newName = NULL,
  overwrite = FALSE
) {
  # Validate inputs
  checkmate::assertClass(projectConfiguration, "ProjectConfigurationRF")
  checkmate::assertString(populationName)
  checkmate::assertString(variabilitySheetName)
  checkmate::assertString(newName, null.ok = TRUE)
  checkmate::assertFlag(overwrite)

  # Set default newName if not provided
  if (is.null(newName)) {
    newName <- paste(populationName, variabilitySheetName, sep = "_")
  }

  # new population
  newPopulationFile <- file.path(
    projectConfiguration$populationsFolder,
    paste0(newName, ".csv")
  )

  # Check if file already exists
  if (file.exists(newPopulationFile) && !overwrite) {
    message(messages$messagePopulationFileExists(newPopulationFile))
    return(invisible())
  }

  # Load existing population file
  populationFile <- file.path(
    projectConfiguration$populationsFolder,
    paste0(populationName, ".csv")
  )
  checkmate::assertFileExists(populationFile)
  message(messages$messageLoadingPopulation(populationFile))

  dtPopulation <- data.table::fread(populationFile)

  # Load variability sheet from Populations.xlsx
  wbPop <- openxlsx::loadWorkbook(projectConfiguration$populationsFile)

  if (!(variabilitySheetName %in% wbPop$sheet_names)) {
    stop(messages$errorVariabilitySheetNotFound(
      variabilitySheetName,
      projectConfiguration$populationsFile
    ))
  }

  message(messages$messageLoadingVariabilitySheet(variabilitySheetName))
  dtVariability <- xlsxReadData(
    wb = wbPop,
    sheetName = variabilitySheetName,
    skipDescriptionRow = TRUE
  )

  # Validate variability sheet has required columns
  requiredCols <- c(
    "container Path",
    "parameter Name",
    "parameter Group",
    "distribution"
  )
  missingCols <- setdiff(requiredCols, names(dtVariability))
  if (length(missingCols) > 0) {
    stop(messages$errorVariabilitySheetMissingColumns(missingCols))
  }

  # Create full parameter paths for matching
  dtVariability[,
    parameterPath := paste(`container Path`, `parameter Name`, sep = "|")
  ]

  # Get number of individuals
  nIndividuals <- nrow(dtPopulation)
  message(messages$messageGeneratingVariability(nIndividuals))

  # Group parameters by parameter Group for correlation
  uniqueGroups <- unique(dtVariability$`parameter Group`)

  # Generate random values for each group
  for (group in uniqueGroups) {
    dtGroup <- dtVariability[`parameter Group` == group]
    nParams <- nrow(dtGroup)

    message(messages$messageProcessingParameterGroup(group, nParams))

    # Apply variability to this group
    dtPopulation <- .applyVariabilityToGroup(
      dtGroup,
      dtPopulation,
      nIndividuals
    )
  }

  # Save new population
  message(messages$messageSavingPopulation(newPopulationFile))
  data.table::fwrite(dtPopulation, newPopulationFile)

  message(messages$messagePopulationCreated(newName))
  return(invisible())
}
