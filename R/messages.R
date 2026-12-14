messages <- ospsuite.utils::messages

# Data Preparation Messages ----

messages$errorScenariosNotDefaultScenario <- function(missingScenarios) {
  paste(
    'There are scenarios which are not selected as "DefaultScenario" in sheet "DataGroups" "Report.xlsx".',
    "This is mandatory to connect data and simulations:",
    paste(missingScenarios, collapse = ", ")
  )
}

messages$errorNonIndividualDataClass <- function(dataGroups) {
  paste(
    "Data must be classified as individual time profile data (tpIndividual).",
    "The following data groups have invalid data class and must be corrected:",
    paste(dataGroups, collapse = ", ")
  )
}

messages$errorValuesNotAllowedForErrorModel <- function() {
  "values <= 0 not allowed for this error model"
}

messages$errorEmptyPriorSheet <- function() {
  "empty Prior sheet"
}

messages$errorProbabilityOfStartValueNA <- function(parameterNames) {
  paste(
    "Probability of startvalue is NA, check priors",
    paste(parameterNames, collapse = ", ")
  )
}

messages$errorStartValueOutsideDistribution <- function(parameterNames) {
  paste(
    "Start value outside distribution range, check",
    paste(parameterNames, collapse = ", ")
  )
}

messages$errorRandomStartValuesNotPossible <- function(groupName) {
  paste(
    "Not possible to generate random startValues in boundarys for",
    groupName
  )
}

messages$errorStartValuesOutsideDistributionRange <- function() {
  "There are start values outside the distribution range"
}

messages$errorValuesNotSatisfyCondition <- function() {
  "Some values do not satisfy the condition minValue <= value <= maxValue"
}

messages$errorColumnsNotPositiveForLogScaling <- function() {
  "Columns 'value', 'minValue', and 'maxValue' must be greater than 0, for Scaling log"
}

messages$errorDuplicateNames <- function(
  sheetName,
  identifierCols,
  duplicateNames
) {
  paste0(
    "Sheet ",
    sheetName,
    " must be unique in columns '",
    paste(identifierCols, collapse = "', '"),
    "' ",
    "\nCheck parameters with name: '",
    paste(duplicateNames, collapse = "', '"),
    "'"
  )
}

messages$warningDataBeforeSimulationRange <- function() {
  "data with time < 0 is outside simulation range will be ignored"
}

messages$warningDataOutsideSimulationRange <- function() {
  "data with time outside simulation range will be ignored"
}

messages$warningDataBelowLLOQ <- function() {
  "Set Data Values below lloq to lloq/2"
}

messages$warningNoIndividualStartValues <- function() {
  "No individual start values available"
}

messages$warningInconsistentDefinition <- function(
  tableName,
  col,
  parameterNames
) {
  paste0(
    "Sheet '",
    tableName,
    "' is not consistent with sheet 'ParameterDefinition' for column '",
    col,
    "' for parameter(s): '",
    paste(parameterNames, collapse = "', '"),
    ".",
    " Settings defined in 'ParameterDefinition' are ignored!"
  )
}

# Convergence Plot Messages ----

messages$errorConvergenceTableMissingColumns <- function(requiredCols) {
  paste(
    "Convergence table must contain the following columns:",
    paste(requiredCols, collapse = ", ")
  )
}

messages$errorUnknownSectionMode <- function() {
  "unknown sectionMode"
}

# Export Result Messages ----

messages$errorExportAmbiguousValues <- function() {
  "Export not possible. There are ambiguous values."
}

messages$errorSheetAlreadyExists <- function(sheetName) {
  paste(
    sheetName,
    "already exists. Please set overwrite to `TRUE` if you want to overwrite existing values."
  )
}

messages$warningFactorParametersNotExported <- function(parameterNames) {
  paste(
    "Parameters defined with `useAsFactors = TRUE` are not exported. Please check",
    paste(parameterNames, collapse = ", ")
  )
}

messages$errorVariabilitySheetNotFound <- function(sheetName, fileName) {
  paste("Variability sheet", sheetName, "not found in", fileName)
}

messages$errorVariabilitySheetMissingColumns <- function(missingCols) {
  paste(
    "Variability sheet missing required columns:",
    paste(missingCols, collapse = ", ")
  )
}

messages$errorAliasesSheetMissingColumns <- function() {
  "Invalid .aliases sheet: must have 'alias' and 'longName' columns"
}

messages$errorAliasesSheetDuplicateLongNames <- function() {
  "Invalid .aliases sheet: duplicate longName entries found"
}

messages$errorAliasesSheetConflictWithExistingSheets <- function(
  conflictingSheets
) {
  paste(
    "Invalid .aliases sheet: longName entries conflict with existing sheets:",
    paste(conflictingSheets, collapse = ", ")
  )
}

messages$warningSheetNameExceedsExcelLimit <- function(fullName, alias) {
  paste0(
    "Sheet name '",
    fullName,
    "' exceeds Excel limit (31 chars). ",
    "Using alias '",
    alias,
    "' instead. See '.aliases' sheet for mapping."
  )
}

messages$warningParameterNotFoundInPopulation <- function(paramPath) {
  paste("Parameter", paramPath, "not found in population CSV, skipping")
}

messages$messagePopulationFileExists <- function(fileName) {
  paste(
    "Population file",
    fileName,
    "already exists. Use overwrite=TRUE to replace it."
  )
}

messages$messageLoadingPopulation <- function(filePath) {
  paste("Loading population from:", filePath)
}

messages$messageLoadingVariabilitySheet <- function(sheetName) {
  paste("Loading variability sheet:", sheetName)
}

messages$messageGeneratingVariability <- function(nIndividuals) {
  paste("Generating variability for", nIndividuals, "individuals")
}

messages$messageProcessingParameterGroup <- function(group, nParams) {
  paste("Processing parameter group:", group, "with", nParams, "parameters")
}

messages$messageSavingPopulation <- function(filePath) {
  paste("Saving new population to:", filePath)
}

messages$messagePopulationCreated <- function(newName) {
  paste("Successfully created population with variability:", newName)
}

# BMLM Optimization Messages ----

messages$errorOnlyVirtualTwinPopulations <- function(invalidScenarios) {
  paste0(
    "Please use only scenarios for virtual twin populations! Check scenario(s) '",
    paste(invalidScenarios, collapse = "', '"),
    "'"
  )
}

messages$errorStatusIsRunning <- function() {
  "Status is running! Please check if a background job is still running, otherwise reset status with 'cleanUpStatus()'"
}

messages$errorExecutionStoppedByUser <- function() {
  "Execution stopped by user."
}

messages$errorStrangeLikelihood <- function() {
  "strange loglikelihood"
}

messages$errorFirstLikelihoodEvaluationFailed <- function() {
  "First likelihood evaluation must not fail"
}

# Scaling Messages ----

messages$errorUnknownScalingMethod <- function() {
  "unknown scaling method"
}

# Config Messages ----

messages$errorMissingOutputIdentifier <- function(paths) {
  paste0(
    "Missing identifier for path(s): ",
    paste(paths, collapse = ","),
    ". Please update Plotconfiguration 'Outputs'"
  )
}

messages$warningSheetExists <- function(sheetName, fileName) {
  paste("Sheet", sheetName, "exists already in", fileName)
}

messages$warningPriorSheetAlreadyEdited <- function() {
  "sheet 'Prior' is already edited"
}

messages$warningStartValueSheetAlreadyEdited <- function() {
  "StartValue sheet is already edited"
}

# Correlation Plot Messages ----

messages$errorNoDistributedParameters <- function() {
  "No distributed parameters available"
}

# Parameter Plot Messages ----

messages$errorNoParametersWithPrior <- function() {
  "No parameters with prior information available"
}

messages$errorMinMaxValuesMustBeUnique <- function() {
  "min and max Values must be unique for each group in startValues"
}

messages$errorNoParametersForLogScale <- function() {
  "No parameters left for log-scale display."
}

messages$warningSkippingParametersForLogScale <- function(parameterNames) {
  sprintf(
    "Skipping parameters with display ranges less than or equal to zero for log-scale display: %s",
    paste(parameterNames, collapse = ", ")
  )
}

messages$errorBMLMConfigurationFileNotSet <- function() {
  "BMLM configuration file not set. Run addBMLMPConfiguration first."
}

messages$errorBMLMConfigurationFileNotFound <- function(filePath) {
  paste("BMLM configuration file not found:", filePath)
}

messages$errorBMLMConfigurationFileAlreadyExists <- function(filePath) {
  paste(
    "BMLM configuration file already exists at:", filePath,
    "\nPlease use a different filename or set overwrite = TRUE"
  )
}

messages$errorInvalidModelPath <- function(pathName) {
  paste(
    "Invalid model path. Path must contain at least 2 segments separated by pipe (|). Got:",
    pathName
  )
}

# BMLMOptimization Status Messages ----

messages$statusRunCorrupt <- function() {
  "Run is corrupt, as configuration is incomplete!"
}

messages$statusRunning <- function() {
  "Run is running as background job"
}

messages$statusFinalized <- function() {
  'Status of run is "finalized".'
}

messages$statusPartialResults <- function() {
  "Run has temporary results but was not finalized!"
}

messages$statusInitialized <- function() {
  'Status of run is "initialized".'
}

messages$warningNoResults <- function() {
  "No results yet, did you start the job?"
}

messages$warningNoResultsFile <- function() {
  "No results yet."
}

messages$warningNoLogFile <- function() {
  "no Log file exists"
}

# Directory Management Messages ----

messages$errorOutputDirectoryNotExist <- function(outputDir) {
  paste("Output directory does not exist:", outputDir)
}

messages$messageDeletionCancelled <- function() {
  "Deletion cancelled."
}

messages$messageNoFilesToDelete <- function() {
  "No files to delete (only log file exists)"
}

messages$messageOutputDirectoryCreated <- function(outputDir) {
  paste("Output directory created:", outputDir)
}

messages$messageDeletedFiles <- function(count) {
  paste("Deleted", count, "files. Log file preserved.")
}

# Convergence Messages ----

messages$warningConvergenceNotYetExists <- function() {
  "convergence.csv does not exist yet, please wait"
}

messages$messageOnlyOnePointAvailable <- function() {
  "only one point available, please wait for plots"
}

messages$messageRestartIndicator <- function() {
  "vertical lines indicate restart of algorithm"
}

# Plotting Messages ----

messages$errorConvergenceTableMissingColumns <- function(requiredCols) {
  paste(
    "Convergence table must contain the following columns:",
    paste(requiredCols, collapse = ", ")
  )
}

messages$errorUnknownSectionMode <- function() {
  "unknown sectionMode"
}

messages$errorNoDistributedParameters <- function() {
  "No distributed parameters available"
}

messages$errorNoParametersWithPrior <- function() {
  "No parameters with prior distribution found"
}

messages$errorMinMaxValuesMustBeUnique <- function() {
  "minValue and maxValue must be unique for each parameter and categorical covariate combination"
}

messages$warningSkippingParametersForLogScale <- function(skippedParameters) {
  paste(
    "The following parameters are skipped for log scale (displayMin/Max <= 0):",
    paste(skippedParameters, collapse = ", ")
  )
}

messages$errorNoParametersForLogScale <- function() {
  "No parameters available for log scale plotting"
}

messages$messagePredictedTimeRasterMatched <- function() {
  "time raster of predicted is matched to time raster of observed"
}

messages$messageNoCorrelatedColumnsFound <- function(
  maxCorrelation,
  corCut,
  minPvalue,
  pValueCut
) {
  paste0(
    "No correlated columns found in population.\n",
    "maximal Correlation: ",
    round(maxCorrelation, 2),
    " (cut: ",
    corCut,
    ")\n",
    "minimal pValue of Chisquare test: ",
    signif(minPvalue, 2),
    " (cut: ",
    pValueCut,
    ")"
  )
}

# Export Messages ----

messages$messageExportInitialValues <- function() {
  "Export is done with initial values."
}

messages$warningCorruptOutputDirectory <- function(outputDir) {
  paste(
    "Output directory is corrupt (missing status.RDS and no log file).\n",
    "Use resetOutputDirectory() to clean it up, or manually remove the directory:\n",
    outputDir
  )
}

messages$errorNoBMLMConfigurationAtPath <- function(configPath) {
  paste(
    "Expected configuration file at: ",
    configPath,
    "\n",
    "Please create it using addBMLMPConfiguration().",
    sep = ""
  )
}

messages$warningBMLMConfigurationIgnored <- function(outputDir) {
  paste(
    "BMLMConfiguration file ignored; using existing configuration from ",
    outputDir,
    sep = ""
  )
}

messages$errorOutputDirectoryCorrupt <- function(outputDir) {
  paste(
    "Output directory is corrupt (missing required files): ",
    outputDir,
    "\n",
    "Use resetOutputDirectory() to reset and restart optimization, or ",
    "choose a different output directory.",
    sep = ""
  )
}

messages$messageResetWarning <- function(runName) {
  paste0(
    "WARNING: You are about to reset the output directory for run '",
    runName,
    "'\n"
  )
}

messages$messageResetWillArchive <- function() {
  "This will:\n  - Archive the following files:"
}

messages$messageResetWillDelete <- function() {
  "  - Delete (without archiving) the following files:"
}

messages$messageResetPreserveData <- function() {
  "\nYou can reinitialize a new optimization in this directory after reset."
}

messages$messageResetCancelled <- function() {
  "Reset cancelled."
}

messages$messageResetComplete <- function() {
  "Reset complete. Output directory is ready for new optimization."
}

messages$errorCopyVariabilitySheetExists <- function(sheetName, fileName) {
  paste0(
    "Sheet '",
    sheetName,
    "' already exists in ",
    basename(fileName),
    ". Remove it first or use a different sheet name."
  )
}

messages$warningNoOptimizationResultsForReconstruction <- function() {
  "No optimization results found, reconstructing configuration from initial snapshot."
}

messages$errorInvalidHyperParameter <- function(rowNum, name, hyperParam, distribution, validParams) {
  sprintf(
    "Row %d (name='%s', hyperParameter='%s'): hyperParameter must be a valid parameter of hyperDistribution '%s'. Valid parameters are: %s",
    rowNum,
    name,
    hyperParam,
    distribution,
    paste(validParams, collapse = ", ")
  )
}

messages$errorInvalidDistributionParameter <- function(rowNum, name, paramType, paramValue, distribution, validParams) {
  sprintf(
    "Row %d (name='%s'): %s='%s' is not a valid parameter of distribution '%s'. Valid parameters are: %s",
    rowNum,
    name,
    paramType,
    paramValue,
    distribution,
    paste(validParams, collapse = ", ")
  )
}

messages$errorMissingDistributionParameterValue <- function(rowNum, name, paramType, paramValue) {
  sprintf(
    "Row %d (name='%s'): %s_value must be filled when %s='%s' is specified",
    rowNum,
    name,
    sub("_type$", "", paramType),
    paramType,
    paramValue
  )
}
