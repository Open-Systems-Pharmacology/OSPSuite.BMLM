## projectConfiguration ------------------

#' Create BMLM Project Configuration
#'
#' This function creates and initializes a project configuration for BMLM (Biologically-Based Modeling and Learning Model).
#' It sets up the necessary configuration table and updates parameters based on a provided snapshot file.
#'
#' @param projectConfiguration An object of class `ProjectConfiguration`, which contains configuration details for the project.
#' This object should include paths to necessary folders and files for the BMLM project.
#'
#' @param nameOfParameterIdentification A string representing the name of the parameter identification to be read from the snapshot.
#' This should match one of the names specified in the snapshot file. If NULL, the function will not attempt to read any parameters.
#'
#' @param snapshotFile A string representing the path to the snapshot file. This file contains parameter identifications
#' that will be read and potentially used to update the project configuration. If NULL, no updates from a snapshot will occur.
#'
#' @param overwrite A logical indicating whether to overwrite existing data in the configuration file if it already exists.
#' Default is FALSE, meaning existing data will not be overwritten unless specified.
#'
#' @return An object of class `ProjectConfiguration`, which includes the updated configuration details after processing.
#'
#' @export
#' @family configuration
#'
addBMLMPConfiguration <- function(
  projectConfiguration,
  nameOfParameterIdentification = NULL,
  snapshotFile = NULL,
  overwrite = FALSE
) {
  checkmate::assertClass(
    projectConfiguration,
    classes = "ProjectConfigurationRF"
  )
  checkmate::assertString(nameOfParameterIdentification)
  if (!is.null(snapshotFile)) {
    checkmate::assertFileExists(snapshotFile)
  }
  checkmate::assertFlag(overwrite)
  bMLMConfigurationFile <- paste0(
    "BMLMConfiguration_",
    nameOfParameterIdentification,
    ".xlsx"
  )

  projectConfiguration$addAddOnFileToConfiguration(
    property = "bMLMConfigurationFile",
    value = bMLMConfigurationFile,
    description = "Configuration file for Baysian Multi Level Parameteridentification",
    templatePath = system.file(
      "templates",
      "BMLMConfiguration.xlsx",
      package = "ospsuite.bmlm"
    )
  )

  if (!is.null(snapshotFile) && !is.null(nameOfParameterIdentification)) {
    .readIdentificationParameterFromSnapshot(
      snapshotFile = snapshotFile,
      nameOfParameterIdentification = nameOfParameterIdentification,
      projectConfiguration = projectConfiguration,
      overwrite = overwrite
    )
  }

  copyConfigSheet(
    targetFile = projectConfiguration$populationsFile,
    targetSheetName = "Template_Variability",
    sourceSheetName = "Template_Variability",
    sourceFile = system.file(
      "templates",
      "Populations.xlsx",
      package = "ospsuite.bmlm"
    ),
    overwrite = overwrite
  )

  return(projectConfiguration)
}

## read snapshot -------------------

#' Read Identification Parameter From Snapshot
#'
#' This function reads specified identification parameters from a snapshot file and updates the BMLM project configuration accordingly.
#' It performs checks to ensure the validity of the snapshot and the specified parameter identification.
#'
#' @param snapshotFile A string representing the path to the snapshot file. This file should be in JSON format and contain
#' parameter identifications that can be extracted and used to update the project configuration.
#'
#' @param nameOfParameterIdentification A string representing the name of the parameter identification to be read from the snapshot.
#' This should correspond to a valid entry under `ParameterIdentifications` in the snapshot file.
#'
#' @param projectConfiguration An object of class `ProjectConfigurationBMLM`, which contains configuration details for the project.
#' This object will be modified to incorporate the new identification parameters extracted from the snapshot.
#'
#' @param overwrite A logical indicating whether to overwrite existing data in the ParameterDefinition sheet of the configuration file.
#' Default is FALSE. If TRUE, existing data will be replaced with the new values from the snapshot.
#'
#' @return NULL (invisible), as the function performs side effects by modifying the configuration file directly.
#'
#' @keywords internal
#' @noRd
#'
.readIdentificationParameterFromSnapshot <- function(
  snapshotFile,
  nameOfParameterIdentification,
  projectConfiguration,
  overwrite = FALSE
) {
  bMLMConfigurationFile <- file.path(
    projectConfiguration$addOns$bMLMConfigurationFile
  )
  checkmate::assertFileExists(fs::path_abs(bMLMConfigurationFile))
  wb <- openxlsx::loadWorkbook(bMLMConfigurationFile)

  definitionDTHeader <- xlsxReadData(wb = wb, sheetName = "ParameterDefinition") # nolint

  if (nrow(definitionDTHeader) == 1 || overwrite) {
    checkmate::assertFileExists(fs::path_abs(snapshotFile))
    snp <- jsonlite::fromJSON(fs::path_abs(snapshotFile))
    checkmate::assertChoice(
      nameOfParameterIdentification,
      snp$ParameterIdentifications$Name
    )

    selectedPI <- which(
      snp$ParameterIdentifications$Name == nameOfParameterIdentification
    )

    linkedParameter <- snp$ParameterIdentifications$IdentificationParameters[[
      selectedPI
    ]]
    linkedParameterDT <- .extractIdentificationParameter(linkedParameter)

    .updateDefinitionDT(
      linkedParameterDT = linkedParameterDT,
      definitionDTHeader = definitionDTHeader,
      wb = wb
    )
    .updateMappedPaths(
      wb = wb,
      linkedParameter = linkedParameter,
      projectConfiguration = projectConfiguration
    )
    .updateOutputMappings(
      projectConfiguration = projectConfiguration,
      snp = snp,
      selectedPI = selectedPI,
      wb = wb
    )

    openxlsx::saveWorkbook(
      wb,
      projectConfiguration$addOns$bMLMConfigurationFile,
      overwrite = TRUE
    )

    if (any(linkedParameterDT$isFixed)) {
      .updateFixedParameters(
        linkedParameterDT = linkedParameterDT,
        projectConfiguration = projectConfiguration,
        nameOfParameterIdentification = nameOfParameterIdentification
      )
    }

    message(paste0(
      "Add '",
      nameOfParameterIdentification,
      " from snapshot to Configurationfile"
    ))
  }

  return(invisible())
}

#' Update Definition Data Table
#'
#' This helper function prepares and updates the definition data table by filtering and modifying the linked parameter data.
#'
#' @param linkedParameterDT A data.table containing linked parameters, including their fixed status and values.
#' @param definitionDTHeader A data.table containing the header for the definition data.
#' @param wb A workbook object to write the updated data table.
#'
#' @return NULL (invisible), as the function performs side effects by writing to a workbook.
#' @keywords internal
#' @noRd
.updateDefinitionDT <- function(linkedParameterDT, definitionDTHeader, wb) {
  # Initialize variables to NULL to avoid linter messages
  isFixed <- useAsFactor <- NULL

  definitionDT <- xlsxReadData(wb = wb, sheetName = "ParameterDefinition")

  if ("isFixed" %in% names(linkedParameterDT)) {
    definitionDT[, isFixed := as.logical(isFixed)]
    definitionDT <- linkedParameterDT[is.na(isFixed) | isFixed == FALSE]
    definitionDT[, isFixed := NULL]
  } else {
    definitionDT <- linkedParameterDT
  }

  if ("useAsFactor" %in% names(definitionDT)) {
    set(definitionDT, which(is.na(definitionDT$useAsFactor)), "useAsFactor", 0)
  } else {
    definitionDT$useAsFactor <- 0
  }
  definitionDT[, useAsFactor := as.numeric(useAsFactor)]

  xlsxWriteData(
    wb = wb,
    sheetName = "ParameterDefinition",
    dt = rbind(definitionDTHeader, definitionDT, fill = TRUE)
  )

  return(invisible(NULL))
}

#' Update Mapped Paths
#'
#' This helper function updates the mapped paths in the workbook based on the linked parameters.
#'
#' @param wb The workbook object to be updated.
#' @param linkedParameter A list of linked parameters.
#' @param projectConfiguration An object of class `ProjectConfigurationBMLM`, which contains configuration details for the project.
#'
#' @return NULL (invisible), as the function performs side effects by writing to a workbook.
#' @keywords internal
#' @noRd
.updateMappedPaths <- function(wb, linkedParameter, projectConfiguration) {
  # Initialize variables to NULL to avoid linter messages
  LinkedParameters <- NULL # nolint object_name

  dtMappedPaths <- tidyr::unnest(
    linkedParameter %>%
      dplyr::select(c("Name", "LinkedParameters")),
    "LinkedParameters"
  ) %>% # nolint identation
    data.table::setDT()

  dtMappedPaths[,
    LinkedParameters := .replaceModelPath(LinkedParameters),
    by = "LinkedParameters"
  ]
  dtMappedPaths <- unique(dtMappedPaths)

  dtMappedPaths <-
    rbind(
      xlsxReadData(
        wb = wb,
        sheetName = "ParameterMappedPaths",
        convertHeaders = FALSE
      ),
      dtMappedPaths,
      fill = TRUE
    )

  xlsxWriteData(wb = wb, sheetName = "ParameterMappedPaths", dt = dtMappedPaths)

  return(invisible())
}

#' Update Output Mappings
#'
#' This helper function updates the output mappings in the workbook based on the project configuration and snapshot.
#'
#' @param projectConfiguration An object of class `ProjectConfigurationBMLM`, which contains configuration details for the project.
#' @param snp A list representing the snapshot data.
#' @param selectedPI An integer representing the selected parameter identification index.
#' @param wb The workbook object to be updated.
#'
#' @return NULL (invisible), as the function performs side effects by writing to a workbook.
#' @keywords internal
#' @noRd
.updateOutputMappings <- function(projectConfiguration, snp, selectedPI, wb) {
  # Initialize variables to NULL to avoid linter messages
  path <- errorModel <- scaling <- modelErrorId <- outputPathId <- NULL

  dtOutputPathIds <- getOutputPathIds(projectConfiguration$addOns$reportsFile)

  if (
    is.null(snp$ParameterIdentifications$OutputMappings) ||
      is.null(snp$ParameterIdentifications$OutputMappings[[selectedPI]])
  ) {
    dtOutputMappings <- data.table(
      outputPathId = dtOutputPathIds$outputPathId,
      scaling = SCALING$log
    )
  } else {
    dtOutputMappings <- data.table::copy(snp$ParameterIdentifications$OutputMappings[[
      selectedPI
    ]]) %>%
      data.table::setDT() %>%
      setHeadersToLowerCase()

    dtOutputMappings[, path := .replaceModelPath(path), by = "path"]
    dtOutputMappings <- dtOutputMappings %>%
      setDT() %>%
      dplyr::select(c("path", "scaling")) %>%
      unique()

    dtOutputMappings <- dtOutputMappings %>%
      merge(
        dtOutputPathIds %>%
          dplyr::select(c("outputPathId", "outputPath")),
        by.x = "path",
        by.y = "outputPath",
        all.x = TRUE
      )

    if (any(is.na(dtOutputMappings$outputPathId))) {
      stop(messages$errorMissingOutputIdentifier(
        dtOutputMappings[is.na(outputPathId)]$path
      ))
    }

    dtOutputMappings[, path := NULL]
  }

  dtOutputMappings[,
    errorModel := ifelse(
      tolower(scaling) == SCALING$log,
      ERRORMODEL$log_absolute,
      ERRORMODEL$absolute
    ),
    by = "outputPathId"
  ]

  dtOutputMappings[, scaling := NULL]

  dtOutputMappings[,
    modelErrorId := paste0("sigma_", outputPathId),
    by = "outputPathId"
  ]

  dtOutputMappingsHeader <- xlsxReadData(wb = wb, sheetName = "ModelError")
  dtOutputMappings <-
    rbind(dtOutputMappingsHeader, dtOutputMappings, fill = TRUE)

  xlsxWriteData(wb = wb, sheetName = "ModelError", dt = dtOutputMappings)

  return(invisible(NULL))
}

#' Update Fixed Parameters
#'
#' This helper function updates fixed parameters in the project configuration by writing them to the appropriate sheet.
#'
#' @param linkedParameterDT A data.table containing linked parameters, including their fixed status and values.
#' @param projectConfiguration An object of class `ProjectConfigurationBMLM`, which contains configuration details for the project.
#' @param nameOfParameterIdentification A string representing the name of the parameter identification.
#'
#' @return NULL (invisible), as the function performs side effects by writing to a workbook.
#' @keywords internal
#' @noRd
.updateFixedParameters <- function(
  linkedParameterDT,
  projectConfiguration,
  nameOfParameterIdentification
) {
  # Initialize variables to NULL to avoid linter messages
  linkedParameters <- isFixed <- NULL

  dtMappedPaths <- xlsxReadData(
    wb = projectConfiguration$addOns$bMLMConfigurationFile,
    sheetName = "ParameterMappedPaths"
  )

  getContainerPath <- function(pathName) {
    x <- strsplit(x = pathName, split = "\\|")[[1]]
    return(paste(x[seq(2, length(x) - 1)], collapse = "|"))
  }

  dtMappedPaths[,
    ("containerPath") := getContainerPath(pathName = linkedParameters),
    by = "linkedParameters"
  ]
  dtMappedPaths[,
    ("parameterName") := utils::tail(
      strsplit(x = linkedParameters, split = "\\|")[[1]],
      1
    ),
    by = "linkedParameters"
  ]

  dtMappedPaths <- dtMappedPaths %>%
    dplyr::select(c("name", "containerPath", "parameterName")) %>%
    unique()

  modelParameters <- dtMappedPaths %>%
    merge(
      linkedParameterDT[isFixed == TRUE] %>%
        dplyr::select(c("name", "startValue", "unit")) %>%
        data.table::setnames(
          old = c("startValue", "unit"),
          new = c("value", "units")
        ),
      by = "name"
    ) %>%
    dplyr::select(-"name")

  checkmate::assertFileExists(projectConfiguration$modelParamsFile)

  if (
    !(nameOfParameterIdentification %in%
      openxlsx::getSheetNames(projectConfiguration$modelParamsFile))
  ) {
    wbP <- openxlsx::loadWorkbook(projectConfiguration$modelParamsFile)
    xlsxCloneAndSet(
      wb = wbP,
      clonedSheet = "Template",
      sheetName = nameOfParameterIdentification,
      dt = modelParameters
    )
    openxlsx::saveWorkbook(
      wb = wbP,
      projectConfiguration$modelParamsFile,
      overwrite = TRUE
    )
  } else {
    warning(messages$warningSheetExists(
      nameOfParameterIdentification,
      projectConfiguration$modelParamsFile
    ))
  }

  return(invisible(NULL))
}

#' Extract Identification Parameter
#'
#' This function extracts identification parameters from linked parameters.
#'
#' @param linkedParameter A list of linked parameters.
#'
#' @return A data.table containing the extracted parameters, including columns for parameter names, values, and their configurations.
#' @keywords internal
#' @noRd
.extractIdentificationParameter <- function(linkedParameter) {
  # Initialize variables to NULL to avoid linter messages
  Name <- Value <- NULL # nolint object_name
  linkedParameterDT <-
    cbind(
      linkedParameter %>%
        dplyr::select(!c("Parameters", "LinkedParameters")) %>%
        setDT(),
      data.table::rbindlist(
        lapply(
          seq_len(nrow(linkedParameter)),
          function(iRow) {
            linkedParameter$Parameters[[iRow]] %>%
              tidyr::pivot_wider(names_from = "Name", values_from = "Value") %>%
              data.table::setDT() %>%
              data.table::setnames(
                old = c("Start value", "Start.value"),
                new = c("startValue", "startValue"),
                skip_absent = TRUE
              )
          }
        ),
        fill = TRUE
      )
    ) %>%
    dplyr::mutate(valueMode = "global") %>%
    dplyr::mutate(distribution = "")

  data.table::setDT(linkedParameterDT)

  data.table::setnames(
    linkedParameterDT,
    sapply(
      names(linkedParameterDT),
      function(x) {
        paste0(tolower(substring(x, 1, 1)), substring(x, 2))
      }
    )
  )

  return(linkedParameterDT)
}


## configuratePriors ---------------------

#' Configure Priors
#'
#' This function configures priors based on the project configuration and observed data.
#'
#' @param projectConfiguration An object of class `ProjectConfigurationBMLM`.
#' @param dataObserved A data.table of observed data.
#' @param overwrite A logical indicating whether to overwrite existing data. Default is FALSE.
#'
#' @return NULL (invisible).
#' @export
#' @family configuration
configurePriors <- function(
  projectConfiguration,
  dataObserved,
  overwrite = FALSE
) {
  wb <- openxlsx::loadWorkbook(
    projectConfiguration$addOns$bMLMConfigurationFile
  )
  dtPrior <- .loadPriorData(wb, overwrite)
  dtDefinition <- xlsxReadData(
    wb = wb,
    sheetName = "ParameterDefinition",
    skipDescriptionRow = TRUE
  )
  dtDefinition[, categoricCovariate := as.character(categoricCovariate)]
  dtDefinition[is.na(categoricCovariate), categoricCovariate := ""]

  .validateParameterDefinition(
    dtDefinition = dtDefinition,
    dataObserved = dataObserved
  )
  isEdited <- FALSE

  if (nrow(dtPrior) == 1 | overwrite) {
    dtPrior <-
      .updatePriorParameters(
        dtPrior = dtPrior,
        dtDefinition = dtDefinition,
        dataObserved = dataObserved,
        wb = wb
      )
    isEdited <- TRUE
  } else {
    warning(messages$warningPriorSheetAlreadyEdited())
  }

  dtStartValuesHeaders <- .loadStartValuesHeader(wb, overwrite)

  if (nrow(dtStartValuesHeaders) == 1 | overwrite) {
    dtStartValues <- .createStartValues(dtDefinition, dataObserved)
    dtStartValues <- rbind(dtStartValuesHeaders, dtStartValues, fill = TRUE)

    xlsxWriteData(
      wb = wb,
      sheetName = "IndividualStartValues",
      dt = dtStartValues
    )
    isEdited <- TRUE
  } else {
    warning(messages$warningStartValueSheetAlreadyEdited())
  }

  if (isEdited) {
    openxlsx::saveWorkbook(
      wb = wb,
      projectConfiguration$addOns$bMLMConfigurationFile,
      overwrite = TRUE
    )
  }

  return(invisible())
}

#' Load Prior Data
#'
#' This function loads the prior data from the specified workbook and handles
#' the logic for overwriting the existing data if necessary.
#'
#' @param wb An open workbook object from which to read the prior data.
#' @param overwrite A logical indicating whether to overwrite existing data.
#'                  Default is FALSE.
#'
#' @return A data.table containing the prior data.
#' @keywords internal
#' @noRd
.loadPriorData <- function(wb, overwrite) {
  dtPrior <- xlsxReadData(wb = wb, sheetName = "Prior")
  if (overwrite & nrow(dtPrior) > 1) {
    dtPrior <- dtPrior[1]
  }
  return(dtPrior)
}


#' Validate Parameter Definition
#'
#' This function validates the parameter definitions to ensure that the
#' required columns are present and contain valid data.
#'
#' @param dtDefinition A data.table containing parameter definitions to be validated.
#' @param dataObserved A data.table of observed data.
#'
#' @return invisible(NULL). This function is called for its side effects (validation).
#' @keywords internal
#' @noRd
.validateParameterDefinition <- function(dtDefinition, dataObserved) {
  checkmate::assertCharacter(
    dtDefinition$name,
    unique = TRUE,
    any.missing = FALSE,
    .var.name = paste("column 'Name' in", "ParameterDefinition")
  )

  if (any(dtDefinition$valueMode == PARAMETERTYPE$individual)) {
    checkmate::assertNames(
      unique(dtDefinition[valueMode == PARAMETERTYPE$individual]$distribution),
      subset.of = getAllDistributions(),
      .var.name = paste("column 'Distribution' in", "ParameterDefinition")
    )
  }

  checkmate::assertNames(
    unique(
      dtDefinition[
        !is.na(categoricCovariate) & categoricCovariate != ""
      ]$categoricCovariate
    ),
    subset.of = names(dataObserved),
    .var.name = paste("column 'CategoricCovariate' in", "ParameterDefinition")
  )

  return(invisible())
}

#' Update Prior Parameters
#'
#' This function updates the prior parameters by adding global and hyper prior
#' parameters and model error parameters, then writes the updated data back
#' to the workbook.
#'
#' @param dtPrior A data.table containing the existing prior parameters.
#' @param dtDefinition A data.table containing parameter definitions.
#' @param dataObserved A data.table of observed data.
#' @param wb An open workbook object where the updated prior parameters will be written.
#'
#' @return A data.table containing the updated prior parameters.
#' @keywords internal
#' @noRd
.updatePriorParameters <- function(dtPrior, dtDefinition, dataObserved, wb) {
  # Initialize variables to NULL to avoid linter messages
  valueMode <- startValue <- hyperParameter <- NULL

  dtPrior <- .addGlobalPriorParameter(
    dtPrior = dtPrior,
    dtDefinition = dtDefinition
  )
  dtPrior <- .addHyperPriorParameter(
    dtPrior = dtPrior,
    dtDefinition = dtDefinition,
    dataObserved = dataObserved
  )

  dtPrior <- .addModelErrorParameter(dtPrior, wb)

  xlsxWriteData(wb = wb, sheetName = "Prior", dt = dtPrior)

  return(dtPrior)
}

#' Load Start Values Header
#'
#' This function loads the start values header from the specified workbook and
#' handles the logic for overwriting the existing header if necessary.
#'
#' @param wb An open workbook object from which to read the start values header.
#' @param overwrite A logical indicating whether to overwrite existing data.
#'                  Default is FALSE.
#'
#' @return A data.table containing the start values header.
#' @keywords internal
#' @noRd
.loadStartValuesHeader <- function(wb, overwrite) {
  dtStartValuesHeaders <- xlsxReadData(
    wb = wb,
    sheetName = "IndividualStartValues"
  )
  if (overwrite & nrow(dtStartValuesHeaders) > 1) {
    dtStartValuesHeaders <- dtStartValuesHeaders[1]
  }

  return(dtStartValuesHeaders)
}

#' Create Start Values
#'
#' This function generates start values for individual parameters based on the
#' parameter definitions and unique individual IDs from the observed data.
#'
#' @param dtDefinition A data.table containing parameter definitions, including
#'                     names and units for individual parameters.
#' @param dataObserved A data.table of observed data.
#'
#' @return A data.table containing start values for each individual parameter.
#' @keywords internal
#' @noRd
.createStartValues <- function(dtDefinition, dataObserved) {
  dtStartValues <- data.table()

  for (iRow in which(dtDefinition$valueMode == PARAMETERTYPE$individual)) {
    covariates <- dtDefinition$categoricCovariate[iRow]
    if (is.na(covariates) | covariates == "") {
      covariates <- NULL
    }

    tmpStartValues <- dataObserved %>%
      dplyr::select(dplyr::any_of(c("individualId", covariates))) %>%
      unique() %>%
      data.table::setDT()
    tmpStartValues <- cbind(
      tmpStartValues,
      dtDefinition[
        iRow,
        c("name", "minValue", "maxValue", "scaling", "useAsFactor", "unit")
      ]
    )

    if (!is.null(covariates)) {
      tmpStartValues[,
        categoricCovariate := paste(.SD),
        by = c("individualId", "name"),
        .SDcols = covariates
      ]
      tmpStartValues <- tmpStartValues %>% dplyr::select(!all_of(covariates))
    }

    dtStartValues <- rbind(
      dtStartValues,
      tmpStartValues,
      fill = TRUE
    )
  }

  return(dtStartValues)
}

#' Add Global Prior Parameter
#'
#' This function adds global prior parameters based on the parameter definition.
#'
#' @param dtPrior A data.table containing prior parameters.
#' @param dtDefinition A data.table containing parameter definitions.
#'
#' @return A data.table containing updated prior parameters.
#' @keywords internal
#' @noRd
.addGlobalPriorParameter <- function(dtPrior, dtDefinition) {
  # Initialize variables to NULL to avoid linter messages
  valueMode <- startValue <- NULL

  globalParams <- dtDefinition[valueMode == PARAMETERTYPE$global] %>%
    dplyr::mutate(distribution = "flat")

  dtPrior <-
    rbind(
      dtPrior,
      globalParams %>%
        dplyr::select(dplyr::any_of(names(dtPrior))),
      fill = TRUE
    )

  return(dtPrior)
}

#' Add Hyper Prior Parameter
#'
#' This function adds hyper prior parameters based on the parameter definition and observed data.
#'
#' @details
#' This function processes individual-level parameters and creates hyper-priors for
#' distributions other than flat. It handles categorical covariates by creating separate
#' rows for each covariate level and distribution parameter type.
#'
#' @param dtPrior A data.table containing prior parameters.
#' @param dtDefinition A data.table containing parameter definitions.
#' @param dataObserved A data.frame of observed data.
#'
#' @return A data.table containing updated prior parameters.
#' @keywords internal
#' @noRd
.addHyperPriorParameter <- function(dtPrior, dtDefinition, dataObserved) {
  # Initialize a list to store new rows
  newRows <- list()

  # Process each parameter row
  for (iRow in which(
    dtDefinition$valueMode == "individual" & dtDefinition$distribution != "flat"
  )) {
    par <- dtDefinition[iRow, ]

    # Determine subgroups
    if (!is.na(par$categoricCovariate) && par$categoricCovariate != "") {
      subGroups <- unique(dataObserved[[par$categoricCovariate]])
    } else {
      subGroups <- ""
    }

    # Create rows for each subgroup
    for (sG in subGroups) {
      for (parType in getDistributionParameters(
        distributionName = par$distribution
      )) {
        # Prepare common values to pass
        commonValues <- list(
          name = par$name,
          categoricCovariate = sG,
          hyperParameter = parType,
          hyperDistribution = par$distribution,
          unit = par$unit,
          scaling = tolower(par$scaling),
          useAsFactor = par$useAsFactor
        )

        # Prepare specific values based on parameter type
        distributionRow <- getDistributionRow(
          distributionName = par$distribution,
          distributionParameter = parType
        )

        valueNames <- c("minValue", "maxValue", "startValue", "scaling")
        specificValues <- stats::setNames(
          lapply(valueNames, function(name) {
            newValue <- distributionRow[[name]]
            if (newValue %in% names(par)) {
              return(par[[name]])
            } else {
              return(newValue)
            }
          }),
          valueNames
        )

        # Create the hyperparameter row with common and specific values
        newRows[[length(newRows) + 1]] <-
          stats::setNames(as.list(rep(NA, ncol(dtPrior))), names(dtPrior)) %>%
          utils::modifyList(list(
            valueMode = PARAMETERTYPE$hyperParameter,
            distribution = "flat",
            hyperParameter = parType
          )) %>%
          utils::modifyList(commonValues) %>%
          utils::modifyList(specificValues)
      }
    }
  }

  # Combine all new rows into dtPrior
  dtPrior <- rbind(dtPrior, data.table::rbindlist(newRows))

  return(dtPrior)
}

#' Add Model Error Parameter
#'
#' This function adds model error parameters based on output mappings.
#'
#' @param dtPrior A data.table containing prior parameters.
#' @param wb The open workbook with the BMLM configurations
#'
#' @return A data.table containing updated prior parameters.
#' @keywords internal
#' @noRd
.addModelErrorParameter <- function(dtPrior, wb) {
  # Initialize variables to NULL to avoid linter messages
  errorModel <- NULL

  dtOutputMappings <- xlsxReadData(
    wb = wb,
    sheetName = "ModelError",
    skipDescriptionRow = TRUE
  )

  modelErrorParams <-
    dtOutputMappings[,
      .(
        valueMode = PARAMETERTYPE$outputError,
        startValue = 1,
        minValue = 0,
        maxValue = 4,
        distribution = "flat",
        scaling = SCALING$linear
      ),
      by = "modelErrorId"
    ] %>%
    data.table::setnames("modelErrorId", "name")

  dtPrior <- rbind(dtPrior, modelErrorParams, fill = TRUE)

  return(dtPrior)
}

# auxiliaries -------
#' Replace Model Path
#'
#' Helper function to remove the first element from a pipe-separated path string.
#' This function is used internally to transform model paths during configuration.
#'
#' @param pathName A character string containing pipe-separated path elements
#'                 (e.g., "model|container|parameter")
#'
#' @return A character string with the first path element removed
#'         (e.g., "container|parameter")
#' @keywords internal
#' @noRd
.replaceModelPath <- function(pathName) {
  x <- strsplit(x = pathName, split = "\\|")[[1]]
  return(paste(x[seq(2, length(x))], collapse = "|"))
}
