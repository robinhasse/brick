#' Read Next configs
#'
#' Read all configs of scenarios that should run next. In the given directory,
#' subfolders are expected named after the respective scenario. In each
#' subfolder, we expect the original and the compiled config yaml files for the
#' respective scenario. This structure can be nested further by lower level
#' subfolders.
#'
#' @author Robin Hasse
#'
#' @param path, character, directory to scan for next configs.
#' @returns a cascade of next run configs

readNextConfigs <- function(path) {
  nextScens <- list.dirs(path, recursive = FALSE, full.names = FALSE)
  if (length(nextScens) == 0) {
    return(NULL)
  }
  configs <- lapply(stats::setNames(nm = nextScens), function(scen) {
    scenPath <- file.path(path, scen)
    yamls <- list.files(scenPath, "\\.yaml$")
    if (length(yamls) == 2 && CONFIG_COMPILED %in% yamls) {
      config <- readConfig(file.path(scenPath, CONFIG_COMPILED), readDirect = TRUE)
    } else {
      stop("Can't read next config from here: ", scenPath,
           "\nUnexpected yaml files found: ", paste(yamls, collapse = ", "))
    }
    # recursive reading of next configs
    nextConfigs <- readNextConfigs(scenPath)
    attr(config, "nextConfigs") <- nextConfigs
    config
  })
  attr(configs, "isCascade") <- TRUE
  configs
}
