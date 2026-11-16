#' Update bundle of scenario runs
#'
#' Run a bundle of scenario runs or update selected runs. This function requires
#' local configs and a bundle setting file. The settings file serves two
#' purposes: First, it holds the settings that control which scenarios should be
#' updated when running this function. Second, it holds the run paths to the
#' most recent runs that should be used by post processing, reporting or
#' plotting routines.
#'
#' This function provides convenient features for scenario studies but it
#' assumes a specific setup that is advised to follow and might not perform
#' otherwise:
#' \itemize{
#'   \item Choose one central directory from where you call this function.
#'   \item Place a bundle settings file in this directory. You can use this
#'     function to create a template.
#'   \item Place a config folder and an output folder inside the central
#'     directory and reference both as relative paths in the settings file.
#' }
#' Mind that this function changes the config files. This should only affect the
#' starting point and historic. But it is advisable to commit the config files
#' to git before to avoid loosing information.
#'
#' @author Robin Hasse
#'
#' @param settingsPath character, path to settings file. If the file doesn't
#'   exist, a new file is written as a template.
#' @returns path to the started runs
#'
#' @export

updateScenarioRuns <- function(settingsPath) {

  if (!identical(normalizePath(getwd()),
                 normalizePath(dirname(settingsPath)))) {
    warning("Working directory and settings file location are not identical. ",
            "This can lead to unexpected behaviour.")
  }

  if (!file.exists(settingsPath)) {
    .createNewSettings(settingsPath)
    message("Bundle settings file did not exist so a new template was written: ",
            settingsPath,
            "\nAdapt the template and rerun.")
    return(invisible(NULL))
  }

  settings <- .readSettings(settingsPath)
  configs <- .getConfigs(settings)

  settings <- .initialiseScenarios(settings, settingsPath)
  settings <- .updateRefScens(configs, settings, "startingPoint", allowSelfRef = FALSE)
  settings <- .updateRefScens(configs, settings, "historic")

  yaml::write_yaml(settings, settingsPath)
  startScens <- names(settings$newRunNext[which(unlist(settings$newRunNext))])

  runPaths <- if (length(startScens) > 0) {
    message("starting the following scenarios as bundle: ",
            paste(startScens, collapse = ", "))
    do.call(initModel,
            c(list(config = configs[startScens],
                   configFolder = .getSettingsPath(settings, "configFolder"),
                   outputFolder = .getSettingsPath(settings, "outputFolder"),
                   sendToSlurm = settings$sendToSlurm,
                   .settingsPath = normalizePath(settingsPath)),
              settings[intersect(names(settings),
                                 .getSettingsKeys("optional"))]))
  } else {
    NULL
  }

  return(invisible(runPaths))

}





#' Get (potential) keys in a settings file
#'
#' @param what, kcharacter, key type
#' @returns charcter vector with keys

.getSettingsKeys <- function(what) {
  requiredKeys <- c("newRunAlways", "run", "newRunNext", "runGroup", "configFolder", "outputFolder")
  initModelArgs <- names(formals(initModel))
  forbiddenInitModelKeys <- c("config", "path", "restart", ".settingsPath")
  switch(what,
         required = requiredKeys,
         optional = setdiff(initModelArgs, c(forbiddenInitModelKeys, requiredKeys)),
         stop("Unknown settings key type"))
}





#' Read bundle settings
#'
#' This function also checks that the settings contain all required keys and
#' only arguments to \code{initModel} as further arguments.
#'
#' @param path character, path to bundle settings file
#' @returns named list with settings

.readSettings <- function(path) {
  settings <- yaml::read_yaml(path)
  keys <- names(settings)

  # check settings file
  requiredKeys <- .getSettingsKeys("required")
  missingKeys <- setdiff(requiredKeys, keys)
  if (length(missingKeys) > 0) {
    stop("Missing keys in settings file ", path, " detected: ",
         paste(missingKeys, collapse = ", "))
  }

  furtherAllowedKeys <- .getSettingsKeys("optional")
  wrongKeys <- setdiff(keys, union(requiredKeys, furtherAllowedKeys))
  if (length(wrongKeys) > 0) {
    stop("Unallowed keys in settings file ", path, " detected: ",
         paste(wrongKeys, collapse = ", "))
  }

  for (rg in names(settings$runGroup)) {
    unknownRunNames <- setdiff(settings$runGroup[[rg]], names(settings$run))
    if (length(unknownRunNames) > 0) {
      stop("Unknown run name in the settings file ", path, " detected: ",
           paste(unknownRunNames, collapse = ", "), " in ", rg)
    }
  }

  # save file location as attribute
  attr(settings, "dirname") <- dirname(path)

  return(settings)
}





#' Change config parameter
#'
#' Reset value of specified parameter in given config. If the parameter has not
#' been found in the config before, it is appended at the end to avoid
#' disturbing the nesting of the yaml file.
#'
#' @param configPath character, file path to config
#' @param param character, name of parameter
#' @param value value of parameter
#' @param comment character, comment behind parameter value

.changeConfig <- function(configPath, param, value, comment = NULL) {
  cfg <- readLines(configPath)
  pattern <- paste0("^", param, ":")
  pos <- grep(pattern, cfg)
  cfg <- cfg[!grepl(pattern, cfg)]
  newLine <- yaml::as.yaml(setNames(list(value), param))
  newLine <- strsplit(newLine, "\n")[[1]]
  if (!is.null(comment)) {
    newLine <- paste(newLine, "#", comment)
  }
  cfg <- append(cfg, newLine, after = if (length(pos) == 1) pos - 1 else length(cfg))
  writeLines(cfg, configPath)
}





#' Get configs
#'
#' @param settings named list with bundle settings
#' @returns named list of selected config files

.getConfigs <- function(settings) {
  configFolder <- .getSettingsPath(settings, "configFolder")
  if (!dir.exists(configFolder)) {
    stop("Config folder doesn't exist: ", configFolder)
  }
  configs <- list.files(configFolder, "^.+\\.yaml$", full.names = TRUE)
  configNames <- .getFileName(configs)
  selectedConfigs <- names(settings$run)
  missingConfigs <- setdiff(selectedConfigs, configNames)
  if (length(missingConfigs) > 0) {
    stop("Can't find the following configs in the config folder: ",
         paste(missingConfigs, collapse = ", "),
         if (all(missingConfigs %in% .getPlaceholderConfigNames())) {
           "\nYou might need to specify placeholder config names in the settings."
         } else {
           ""
         })
  }
  setNames(configs, configNames)[selectedConfigs]
}





#' Get placeholder config names
#'
#' @returns vector of config names

.getPlaceholderConfigNames <- function() {
  paste0("<config", 1:3, ">")
}





#' Create new scenario bundle settings file
#'
#' Writes template for settings file to given path. The file might have to be
#' revisited to specify place holders.
#'
#' @param path character, path of file to be written
#' @param configFolderName,outputFolderName character, config and output folders
#'   to look for next to settings file to be written. It is advised to have the
#'   folders and the settings file in the same directory but any sub directory
#'   relative to the settings file is accepted.
#' @returns template (invisibly)
#'
#' @author Robin Hasse

.createNewSettings <- function(path,
                               configFolderName = "config",
                               outputFolderName = "output") {

  configFolder <- file.path(dirname(path), configFolderName)
  configFolderRel <- if (dir.exists(configFolder)) {
    configFolderName
  } else {
    warning("No config folder found. ",
            "Please revisit config folder path in the template.")
    paste0("<", configFolderName, ">")
  }

  configs <- sub("\\..*$", "", list.files(configFolder, "\\.yaml$"))
  if (length(configs) == 0) {
    configs <- .getPlaceholderConfigNames()
    warning("No potential config files found. ",
            "Please revisit run names in the template.")
  }

  template <- c(
    "newRunAlways: no",
    "run:",
    paste0("  ", configs, ": ~"),
    "newRunNext:",
    paste0("  ", configs, ": no"),
    "runGroup: ~",
    paste0("configFolder: ", configFolderRel),
    paste0("outputFolder: ", outputFolderName)
  )

  writeLines(template, path)
  return(invisible(template))
}





#' Get run paths from settings file
#'
#' @param settings named list with bundle settings
#' @returns named vector of run paths

.getBundleRunPaths <- function(settings) {
  setNames(
    file.path(.getSettingsPath(settings, "outputFolder"), settings$run),
    names(settings$run)
  )
}





#' Get path from settings file
#'
#' Relative paths are assumed to relate to the directory of the settings file.
#'
#' @param settings named list with bundle settings
#' @param pathName character, name of path in settings file
#' @returns absolute path
#'
#' @author Robin Hasse

.getSettingsPath <- function(settings, pathName) {
  path <- settings[[pathName]]
  if (xfun::is_rel_path(path)) {
    path <- file.path(normalizePath(attr(settings, "dirname")), path)
  }
  path
}





#' Initialise scenarios
#'
#' @param settings named list with bundle settings
#' @param settingsPath character, path to settings file. If the file doesn't
#'   exist, a new file is written as a template.
#' @returns updated settings
#'
#' @author Robin Hasse

.initialiseScenarios <- function(settings, settingsPath) {

  if (isTRUE(settings$newRunAlways)) {
    settings$newRunNext[] <- TRUE
    return(settings)
  }

  runs <- .getBundleRunPaths(settings)

  settings$newRunAlways <- FALSE
  settings$newRunNext[!unlist(lapply(runs, .fileExists))] <- TRUE
  yaml::write_yaml(settings, settingsPath)

  return(settings)
}





#' Read config Parameter
#'
#' @param configPath character, path to config file
#' @param param character, name of config parameter
#' @returns named list with param value and comment. \code{NULL} if param is
#'   missing in config

.readConfigParam <- function(configPath, param) {
  pattern <- paste0("^", param, ": ([^#]+)#?(.*)$")

  cfg <- readLines(configPath)
  pos <- grep(pattern, cfg)

  if (length(pos) == 0) {
    return(NULL)
  }

  txt <- cfg[pos]
  value <- yaml::yaml.load(cfg)[[param]]

  if (is.null(value)) {
    return(NULL)
  }

  comment <- sub(pattern, "\\2", txt)
  comment <- trimws(comment)

  return(list(value = value, comment = comment))
}





#' Update referenced scenario
#'
#' @param configs named character vector of config file paths
#' @param settings named list with bundle settings
#' @param param character, name of config parameter
#' @param allowSelfRef logical, if TRUE, the config parameter can reference
#'   itself
#' @returns update settings

.updateRefScens <- function(configs, settings, param, allowSelfRef = TRUE) {
  .changeMsg <- function(x) {
    paste0("changed according to bundle settings [", x, "]")
  }

  scens <- names(settings$run)
  startScens <- names(settings$newRunNext[which(unlist(settings$newRunNext))])
  scensToUpdate <- startScens

  while (length(scensToUpdate) > 0) {
    scen <- scensToUpdate[[1]]
    config <- configs[[scen]]
    prm <- .readConfigParam(config, param)

    if (is.null(prm)) {
      scensToUpdate <- setdiff(scensToUpdate, scen)
      next
    }

    previousRun <- settings$run[[prm$value]]
    if (is.null(previousRun)) {
      previousGdx <- NULL
    } else {
      previousRun <- file.path(.getSettingsPath(settings, "outputFolder"), previousRun)
      previousGdx <- file.path(previousRun, "output.gdx")
    }

    ref <- sub("^.*\\[(.*)\\]$", "\\1", prm$comment)

    if (prm$value == scen) {
      if (.fileExists(previousGdx)) {
        .changeConfig(config, param, previousRun, .changeMsg(prm$value))
      } else {
        message(scen, ": removed self-referencing", param, ".")
        .changeConfig(config, param, NULL, .changeMsg(prm$value))
      }
    } else if (prm$value %in% startScens) {
      .changeConfig(config, param, prm$value, .changeMsg(prm$value))
    } else if (allowSelfRef && ref %in% startScens) {
      # dynamic link to a scenario within start bundle
      .changeConfig(config, param, ref, .changeMsg(ref))
      if (ref != prm$value) {
        message(scen, ": changed ", param, " to run that is started in this bundle: ", ref)
      }
    } else if (prm$value %in% scens) {
      # dynamic link to a scenario outside start bundle
      if (.fileExists(previousGdx)) {
        # make explicit link to previous run
        .changeConfig(config, param, previousRun, .changeMsg(prm$value))
        message(scen, ": changed ", param, " to previous run: ", previousRun)
      } else if (ref %in% scens) {
        # add linked scenario to start bundle
        startScens <- c(startScens, ref)
        scensToUpdate <- c(scensToUpdate, ref)
        settings$run[ref] <- list(NULL)
        message("Added ", ref, " to set of started runs as ", param, " for ", scen)

        .changeConfig(config, param, ref, .changeMsg(ref))

      }
    }
    scensToUpdate <- setdiff(scensToUpdate, scen)
  }

  # update start scenarios
  settings$newRunNext[startScens] <- TRUE

  return(settings)
}
