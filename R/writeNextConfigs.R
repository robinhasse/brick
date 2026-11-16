#' Write next configs
#'
#' Write configs of the rund to start next into a subfolder structure.
#'
#' @author Robin Hasse
#'
#' @param configs, cascade of run configs
#' @param path, character, directory where next configs are written.

writeNextConfigs <- function(configs, path) {
  if (is.null(configs)) {
    return(invisible(NULL))
  }
  if (!dir.exists(path)) {
    dir.create(path)
  }
  cfgNames <- names(configs)
  cfgPaths <- setNames(file.path(path, cfgNames), cfgNames)
  Map(saveConfig, configs, cfgPaths)
  # recursive writing of next configs
  for (nm in cfgNames) {
    writeNextConfigs(attr(configs[[nm]], "nextConfigs", exact = TRUE), cfgPaths[[nm]])
  }
}
