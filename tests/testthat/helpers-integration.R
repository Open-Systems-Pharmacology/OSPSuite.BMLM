# Helper functions for integration tests
# Sets up BMLM test project environment using ReportingFramework material

#' Set up BMLM project for integration tests
#'
#' Copies ReportingFramework tutorial files and customizes them for BMLM workflow.
#' Configures scenarios, populations, and data paths.
#'
#' @param projectConfiguration Project configuration object from createProjectConfiguration
#' @param scenarioNames Character vector of scenario names to set up. Default: c("BMLM_iv", "BMLM_po")
#'
#' @return Invisibly returns projectConfiguration with setup complete
#' @keywords internal
#' @noRd
setupInitialConfiguration <- function(
  projectConfiguration,
  scenarioNames = c("BMLM_iv", "BMLM_po")
) {
  # Get tutorial directory from ReportingFramework
  tutorialDir <- system.file(
    "extdata",
    "Tutorial",
    package = "ospsuite.reportingframework"
  )

  # Copy configuration files (.xlsx)
  for (f in list.files(path = tutorialDir, pattern = ".xlsx$")) {
    file.copy(
      from = system.file(
        "extdata",
        "Tutorial",
        f,
        package = "ospsuite.reportingframework"
      ),
      to = file.path(projectConfiguration$configurationsFolder, f),
      overwrite = TRUE
    )
  }

  # Copy model files (.pkml)
  for (f in list.files(path = tutorialDir, pattern = ".pkml$")) {
    file.copy(
      from = system.file(
        "extdata",
        "Tutorial",
        f,
        package = "ospsuite.reportingframework"
      ),
      to = file.path(
        projectConfiguration$configurationsFolder,
        "..",
        "..",
        "Models",
        f
      ),
      overwrite = TRUE
    )
  }

  # Copy snapshot file
  f <- "PI_UC1.json"
  file.copy(
    from = system.file(
      "extdata",
      f,
      package = "ospsuite.bmlm"
    ),
    to = file.path(
      projectConfiguration$configurationsFolder,
      "..",
      "..",
      "Models",
      f
    ),
    overwrite = TRUE
  )

  # Copy population files
  for (f in c("adults.csv", "study_1234_population.csv")) {
    file.copy(
      from = system.file(
        "extdata",
        "Tutorial",
        f,
        package = "ospsuite.reportingframework"
      ),
      to = file.path(
        projectConfiguration$configurationsFolder,
        "..",
        "..",
        "Models",
        "Populations",
        f
      ),
      overwrite = TRUE
    )
  }

  # Copy observed data files
  dir.create(
    file.path(
      projectConfiguration$configurationsFolder,
      "..",
      "..",
      "Data"
    ),
    showWarnings = FALSE
  )

  for (f in list.files(
    path = tutorialDir,
    pattern = "timeprofiles_study1234"
  )) {
    file.copy(
      from = system.file(
        "extdata",
        "Tutorial",
        f,
        package = "ospsuite.reportingframework"
      ),
      to = file.path(
        projectConfiguration$configurationsFolder,
        "..",
        "..",
        "Data",
        f
      ),
      overwrite = TRUE
    )
  }

  # Define scenarios for BMLM
  wb <- openxlsx::loadWorkbook(projectConfiguration$scenariosFile)
  dt <- xlsxReadData(
    wb = wb,
    sheetName = "Scenarios",
    skipDescriptionRow = FALSE
  )

  dtNew <- data.table(
    scenario_name = scenarioNames,
    populationId = "study_1234_population",
    readPopulationFromCSV = 1,
    modelFile = c("iv_1_mg_5_min.pkml", "po_3_mg_solution.pkml")[
      1:length(scenarioNames)
    ],
    outputPathsIds = "Plasma, CYP3A4total, CYP3A4Liver"
  )

  xlsxWriteData(
    wb = wb,
    dt = unique(rbind(dt, dtNew, fill = TRUE)),
    sheetName = "Scenarios"
  )

  openxlsx::saveWorkbook(
    wb = wb,
    file = projectConfiguration$scenariosFile,
    overwrite = TRUE
  )

  # Set scenarios as default in reports
  wb <- openxlsx::loadWorkbook(projectConfiguration$addOns$reportsFile)
  dt <- xlsxReadData(
    wb = wb,
    sheetName = "DataGroups",
    skipDescriptionRow = FALSE
  )

  dt[
    group %chin% c("1234_iv", "1234_po"),
    defaultScenario := gsub("1234", "BMLM", group)
  ]

  xlsxWriteData(
    wb = wb,
    dt = dt,
    sheetName = "DataGroups"
  )

  openxlsx::saveWorkbook(
    wb = wb,
    file = projectConfiguration$addOns$reportsFile,
    overwrite = TRUE
  )

  return(invisible(projectConfiguration))
}
#' Create BMLM test project
#'
#' Flexible setup for integration testing with control over what gets loaded.
#' Creates directories, initializes project, copies files. Can optionally load
#' data and create scenarios (which are time-consuming).
#'
#' @param analysisSubfolderName Subfolder name for analysis (default: "UC1")
#' @param scenarioNames Scenario names to set up (default: c("BMLM_iv", "BMLM_po"))
#' @param loadData Load observed data (default: TRUE). Set to FALSE for fast config-only tests
#' @param createScenarios Create scenarios (default: TRUE). Set to FALSE if not needed
#' @param configStatus Configuration status level (default: 0). When > 0, adds BMLM configuration
#'   and modifies parameter definitions with distributions and ontogeny settings
#' @param logThreshold Logger threshold level (default: logger::WARN). Set to logger::DEBUG or
#'   logger::INFO to show more detailed logging, or logger::ERROR to suppress warnings
#'
#' @return List containing:
#'   - projectConfiguration: Project configuration object (always returned)
#'   - dataObserved: Observed data (NULL if loadData=FALSE)
#'   - scenarioList: List of scenarios (NULL if createScenarios=FALSE)
#'
#' @details
#' This function provides flexible control over test project setup:
#'
#' Fast config-only tests (no data, no scenarios):
#'   testProj <- createBMLMTestProject(loadData=FALSE, createScenarios=FALSE)
#'   # ~2 seconds
#'
#' Config with data (no scenarios):
#'   testProj <- createBMLMTestProject(loadData=TRUE, createScenarios=FALSE)
#'   # ~5 seconds
#'
#' Config with scenarios (no data):
#'   testProj <- createBMLMTestProject(loadData=FALSE, createScenarios=TRUE)
#'   # ~12 seconds
#'
#' Full setup (data and scenarios):
#'   testProj <- createBMLMTestProject(loadData=TRUE, createScenarios=TRUE)
#'   # ~15-20 seconds
#'
#' Note: The logThreshold parameter sets the logger level for all subsequent tests.
#' It persists after function completion and applies to all logging within the test session.
#'
#' @keywords internal
#' @noRd
createBMLMTestProject <- function(
  analysisSubfolderName = "UC1",
  scenarioNames = c("BMLM_iv", "BMLM_po"),
  loadData = TRUE,
  createScenarios = TRUE,
  configStatus = 0,
  logThreshold = logger::WARN
) {
  # Create directory structure
  rootDir <- file.path(tempdir(), "root")
  configDir <- file.path(rootDir, "Scripts", analysisSubfolderName)
  dir.create(configDir, recursive = TRUE, showWarnings = FALSE)

  # Set workflow options
  setWorkflowOptions(isValidRun = FALSE)

  # Initialize project structure
  initProject(
    projectDirectory = rootDir,
    configurationDirectory = configDir,
    analysisSubfolderName = analysisSubfolderName,
    overwrite = TRUE,
    keepEsqlabsRStructure = FALSE,
    createSnapshot = FALSE
  )

  # Load project configuration
  projectConfiguration <- ospsuite.reportingframework::createProjectConfiguration(
    path = file.path(configDir, "ProjectConfiguration.xlsx")
  )

  # Set up initial configuration with tutorial files
  setupInitialConfiguration(
    projectConfiguration = projectConfiguration,
    scenarioNames = scenarioNames
  )

  # Initialize logging
  setLogPath(
    logFolder = file.path(projectConfiguration$outputFolder, "logs"),
    logFileName = "workflow.log"
  )
  logger::log_threshold(logThreshold)

  # Initialize return list
  result <- list(
    projectConfiguration = projectConfiguration,
    dataObserved = NULL,
    scenarioList = NULL
  )

  # Load observed data only if requested (time-consuming)
  if (loadData) {
    result$dataObserved <- readObservedDataByDictionary(
      projectConfiguration = projectConfiguration,
      dataClassType = "timeprofile",
      fileIds = NULL
    )
  }

  # Create scenarios only if requested (time-consuming)
  if (createScenarios) {
    result$scenarioList <- createScenariosWrapped(
      projectConfiguration = projectConfiguration,
      scenarioNames = scenarioNames
    )
  }

  if (configStatus > 0) {
    snapshotFile <- file.path(projectConfiguration$modelFolder, "PI_UC1.json")

    configFilename <- addBMLMPConfiguration(
      projectConfiguration,
      snapshotFile = snapshotFile,
      nameOfParameterIdentification = "UC1",
      overwrite = FALSE
    )

    bmlmConfigFile <- file.path(
      projectConfiguration$configurationsFolder,
      configFilename
    )
    wb <- openxlsx::loadWorkbook(bmlmConfigFile)

    dt <- xlsxReadData(
      wb = wb,
      sheetName = "ParameterDefinition",
      skipDescriptionRow = FALSE
    )

    dt[
      grep('Ontogeny', name),
      ":="(
        valueMode = ospsuite.bmlm::PARAMETERTYPE$individual,
        distribution = "lnorm_geomean"
      )
    ]
    dt[valueMode == "global", ":="(distribution = "flat")]

    xlsxWriteData(wb = wb, dt = dt, sheetName = "ParameterDefinition")
    openxlsx::saveWorkbook(wb = wb, file = bmlmConfigFile, overwrite = TRUE)
  }

  if (configStatus > 1) {
    configurePriors(
      projectConfiguration = projectConfiguration,
      dataObserved = result$dataObserved,
      bMLMConfigFile = bmlmConfigFile,
      overwrite = FALSE
    )

    wb <- openxlsx::loadWorkbook(bmlmConfigFile)
    dt <- xlsxReadData(
      wb = wb,
      sheetName = "Prior",
      skipDescriptionRow = FALSE
    )

    dt <- dt[!(valueMode == 'hyperParameter' & hyperParameter == 'geomean')]
    dt[hyperParameter == 'geosd', maxValue := 4]

    dt[
      name == 'Lipophilicity',
      `:=`(
        distribution = 'norm',
        p1_type = 'mean',
        p1_value = 3,
        p2_type = 'sd',
        p2_value = 1
      )
    ]

    xlsxWriteData(wb = wb, dt = dt, sheetName = "Prior")
    openxlsx::saveWorkbook(wb = wb, file = bmlmConfigFile, overwrite = TRUE)
  }

  return(result)
}

#' Copy optimization results files
#'
#' Copies pre-computed optimization result files (.RDS, .csv, .txt) from the
#' package extdata to the specified output directory for testing purposes.
#'
#' @param outputDir Target directory where result files will be copied
#'
#' @return Invisibly copies files to outputDir
#' @keywords internal
#' @noRd
copyOptimizationResults <- function(outputDir) {
  filesToCopy <-
    c(
      "bestOptimStatus.RDS",
      "bestPrediction.RDS",
      "convergence.csv",
      "optimization_log.txt",
      "optimStatus.RDS",
      "result.RDS",
      "status.RDS"
    )

  for (f in filesToCopy) {
    file.copy(
      from = system.file(
        "extdata",
        f,
        package = "ospsuite.bmlm"
      ),
      to = file.path(outputDir, f),
      overwrite = TRUE
    )
  }
}
