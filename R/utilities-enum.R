#' @title Parameter types
#' @export
#' @family enum helpers
PARAMETERTYPE <- ospsuite.utils::enum(c( # nolint camelCase
  "global",
  "hyperParameter",
  "outputError",
  "individual"
))


#' @title Error Model
#' @export
#' @family enum helpers
ERRORMODEL <- ospsuite.utils::enum(c( # nolint camelCase
  "proportional",
  "absolute",
  "log_absolute"
))

#' @title Scalings
#' @export
#' @family enum helpers
SCALING <- ospsuite.utils::enum(c( # nolint camelCase
  log = "log",
  linear = "linear"
))

#' @title Status of optimization Runs
#' @family enum helpers
RUNSTATUS <- ospsuite.utils::enum(c( # nolint camelCase
  initialized = "initialized",
  running = "running",
  stopped = "stopped",
  corrupt = "corrupt"
))

#' @title Methods to scale parameters
#' @export
#' @family enum helpers
SCALINGMETHOD <- ospsuite.utils::enum(c( # nolint camelCase
  logsig = "logsig",
  hardBounds = "hardBounds"
))

#' BMLM version property name used in configuration files
#' @keywords internal
#' @noRd
BMLM_VERSION_PROPERTY <- "ospsuite.bmlm version"
