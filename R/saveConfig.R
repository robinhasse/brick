#' Save config file
#'
#' write yaml file including attributes as commented yaml file. The original
#' yaml file where the config was read from gets copied to the given path
#' keeping the old file name.
#'
#' @author Robin Hasse
#'
#' @param config, named list with run configuration (as returned from [readConfig])
#' @param path, character, directory to save config in
#' @param fileName, character, name of the yaml file (incl. file extension)
#' @param overwrite, logical, should an existing file be overwritten when
#'   copying the original file?

saveConfig <- function(config, path, fileName = CONFIG_COMPILED, overwrite = FALSE) {
  configFile <- attr(config, "file", exact = TRUE)
  if (!dir.exists(path)) {
    dir.create(path)
  }
  if (file.exists(configFile)) {
    file.copy(configFile, path, overwrite = overwrite)
  }
  yamlConfig <- .asYaml(config)
  yamlAttr <- .asYaml(attributes(config))
  file <- c(yamlConfig, paste("#", yamlAttr))
  writeLines(file, file.path(path, fileName))
}



#' Convert character to yaml
#'
#' @param x character
#' @returns character vector with each line as individual element

.asYaml <- function(x) {
  x <- yaml::as.yaml(x)
  x <- strsplit(x, "\n")[[1]]
  x[nzchar(x)] # remove empty lines
}
