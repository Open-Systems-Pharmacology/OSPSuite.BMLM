# nolint start: camelCase
#' @title Parameter types
#' @export
#' @family enum helpers
PARAMETERTYPE <- ospsuite.utils::enum(c(
  "global",
  "hyperParameter",
  "outputError",
  "individual"
))


#' @title Error Model
#' @export
#' @family enum helpers
ERRORMODEL <- ospsuite.utils::enum(c(
  "proportional",
  "absolute",
  "log_absolute"
))

#' @title Scalings
#' @export
#' @family enum helpers
SCALING <- ospsuite.utils::enum(c(
  log = "log",
  linear = "linear"
))

#' @title Status of optimization Runs
#' @family enum helpers
RUNSTATUS <- ospsuite.utils::enum(c(
  initialized = "initialized",
  running = "running",
  stopped = "stopped",
  corrupt = "corrupt"
))

#' @title Methods to scale parameters
#' @export
#' @family enum helpers
SCALINGMETHOD <- ospsuite.utils::enum(c(
  logsig = "logsig",
  hardBounds = "hardBounds"
))

#' BMLM version property name used in configuration files
#' @keywords internal
#' @noRd
BMLM_VERSION_PROPERTY <- "ospsuite.bmlm version"

#' Initial configuration JSON snapshot filename
#' @keywords internal
#' @noRd
BMLM_INITIAL_CONFIG_FILENAME <- "BMLM_CONFIG.json"

#' Path to BMLM configuration template Excel file
#' @keywords internal
#' @noRd
.getBMLMConfigTemplatePath <- function() {
  system.file(
    "templates",
    "BMLMConfiguration.xlsx",
    package = "ospsuite.bmlm"
  )
}
# nolint end: camelCase
