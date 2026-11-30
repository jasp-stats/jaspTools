#' Setup the jaspTools package.
#'
#' Ensures that analyses can be run, tested and debugged locally by fetching all of the basic dependencies.
#' This includes fetching the data library and html files and installing jaspBase and jaspGraphs.
#' If no parameters are supplied the function will interactively ask for the location of these dependencies.
#'
#' @param pathJaspDesktop (optional) Character path to the root of jasp-desktop if present on the system.
#' @param installJaspModules (optional) Boolean. Should jaspTools install all the JASP analysis modules as R packages (e.g., jaspAnova, jaspFrequencies)?
#' @param installJaspCorePkgs (optional) Boolean. Should jaspTools install jaspBase and jaspGraphs?
#' @param quiet (optional) Boolean. Should the installation of R packages produce output?
#' @param force (optional) Boolean. Should a fresh installation of jaspBase, jaspGraphs and the JASP analysis modules proceed if they are already installed on your system? This is ignored if installJaspCorePkgs = FALSE.
#' @param jaspVersion (optional) Character. The JASP version to run the analyses with: \code{"development"} (the default),
#'   \code{"release"} (the current JASP release, with the jaspSyntax of the jasp-stats R-universe), or the tag of a jaspSyntax
#'   release built from a JASP version, e.g. \code{"v0.99.1"}. Defaults to the environment variable
#'   \code{JASPTOOLS_JASP_VERSION} when that is set, so CI can choose it.
#'
#' @details
#' With \code{jaspVersion = "development"} jaspTools uses jasp-desktop's development branch and the jaspSyntax that is
#' installed: jaspSyntax development, which jaspTools brings along (its Remotes).
#'
#' With \code{jaspVersion = "release"} jaspTools uses the jaspSyntax that is installed, which should be the one of the
#' jasp-stats R-universe (built from jaspSyntax master, which follows the JASP releases), and takes the html files and
#' data sets from the jasp-desktop commit its library was built from. Install it first with
#' \code{install.packages("jaspSyntax", repos = "https://jasp-stats.r-universe.dev")}.
#'
#' With the tag of a JASP version, jaspTools installs, also on CI, jaspSyntax at that tag with the SyntaxInterface library
#' of that release, and takes the html files and data sets from the jasp-desktop commit that library was built from.
#'
#' jaspBase is not part of a JASP version: jaspSyntax does not use it, so the module's own jaspBase (on CI, that of its
#' lockfile) runs the analyses with any JASP version.
#' Call it in a fresh R session: an installed package that is already loaded keeps running its old code.
#'
#' @export setupJaspTools
setupJaspTools <- function(pathJaspDesktop = NULL, installJaspModules = FALSE, installJaspCorePkgs = TRUE, quiet = FALSE, force = TRUE, jaspVersion = defaultJaspVersion()) {

  argsMissing <- FALSE
  if (interactive()) {

    if (.isSetupComplete()) {
      continue <- menu(c("Yes", "No"), title = "You have previously completed the setup procedure, are you sure you want to do it again?")
      if (continue != 1) return(message("Setup aborted."))
    }

    if (missing(installJaspModules) || missing(pathJaspDesktop))
      argsMissing <- TRUE

    if (argsMissing)
      message("To fetch the dependencies correctly please answer the following:\n")

    if (missing(pathJaspDesktop)) {
      hasJaspdesktop <- menu(c("Yes", "No"), title = "- Do you have an up-to-date clone of jasp-stats/jasp-desktop on your system (note that this is not a requirement)?")
      if (hasJaspdesktop == 0) return(message("Setup aborted."))

      if (hasJaspdesktop == 1)
        pathJaspDesktop <- validateJaspResourceDir(readline(prompt = "Please provide path/to/jasp-desktop: \n"), isJaspDesktopDir, "jasp-desktop")
    }

    if (missing(installJaspModules)) {
      wantsInstallJaspModules  <- menu(c("Yes", "No"), title = "- Would you like jaspTools to install all the JASP analysis modules located at github.com/jasp-stats? This is useful if the module(s) you are working on requires functions from other JASP analysis modules.")
      if (wantsInstallJaspModules == 0) return(message("Setup aborted."))

      installJaspModules <- wantsInstallJaspModules == 1
    }

    if (missing(installJaspCorePkgs)) {
      wantsInstallJaspCorePkgs <- menu(c("Yes", "No"), title = "- Would you like jaspTools to install jaspBase and jaspGraphs? If you opt no, you must install them yourself.")
      if (wantsInstallJaspCorePkgs == 0) return(message("Setup aborted."))

      installJaspCorePkgs <- wantsInstallJaspCorePkgs == 1
    }
  }

  .setupJaspTools(pathJaspDesktop, installJaspModules, installJaspCorePkgs, quiet, force, jaspVersion)

  if (argsMissing)
    printSetupArgs(pathJaspDesktop, installJaspModules, installJaspCorePkgs, quiet, force, jaspVersion)
}

.setupJaspTools <- function(pathJaspDesktop, installJaspModules, installJaspCorePkgs, quiet, force, jaspVersion = "development") {
  pathJaspDesktop <- validateJaspResourceDir(pathJaspDesktop, isJaspDesktopDir, "jasp-desktop")

  # Before anything is changed, so a JASP version that does not exist leaves the setup as it was.
  version <- readJaspVersion(jaspVersion)

  if (.isSetupComplete()) # in case the setup is performed multiple times
    .removeCompletedSetupFiles()

  if (isInstalledReleaseJaspVersion(version)) {
    # The html files and data sets of the jasp-desktop commit that the installed (R-universe) library was built from.
    version[["jaspDesktop"]] <- list(ref = installedJaspSyntaxDesktopSha())
    message("Using the installed jaspSyntax, with the SyntaxInterface library of release ",
            installedJaspSyntaxProvenance()[["release_tag"]], "\n")
  } else if (!isDevelopmentJaspVersion(version)) {
    message("Installing jaspSyntax of JASP ", version[["jaspVersion"]], "...\n")
    installJaspVersionSyntax(version, quiet = quiet, force = force)
    # The html files and data sets of the jasp-desktop commit that this jaspSyntax library was built from.
    version[["jaspDesktop"]] <- list(ref = installedJaspSyntaxDesktopSha(version))
  }

  message("Fetching resources...\n")

  depsOK <- fetchJaspDesktopDependencies(pathJaspDesktop, branch = version[["jaspDesktop"]][["ref"]], quiet = quiet, force = force)
  if (!depsOK)
    stop("jaspTools setup could not be completed. Reason: could not fetch the jasp-stats/jasp-desktop repo and as a result the required dependencies are not installed.\n
            If this problem persists clone jasp-stats/jasp-desktop manually.")

  if (on_ci() || on_github_actions()) {
    message("Skipping installation of jaspBase and jaspGraphs on CI.\n")
  } else {

    if (isTRUE(installJaspCorePkgs)) {
      installJaspPkg(c("jaspBase", "jaspGraphs"), quiet = quiet, force = force)

    }

    if (isTRUE(installJaspModules))
      installJaspModules(force = force, quiet = quiet)

  }

  .finalizeSetup()
}

printSetupArgs <- function(pathJaspDesktop, installJaspModules, installJaspCorePkgs, quiet, force, jaspVersion = "development") {
  if (is.character(pathJaspDesktop))
    showPathJasp <- paste0("\"", pathJaspDesktop, "\"")
  else
    showPathJasp <- "NULL"

  message("\nIn the future you can skip the interactive part of the setup by calling `setupJaspTools(pathJaspDesktop = ", showPathJasp, ", installJaspModules = ", installJaspModules, ", installJaspCorePkgs = ", installJaspCorePkgs, ", quiet = ", quiet, ", force = ", force, ", jaspVersion = \"", jaspVersion, "\")`")
}

# ---- JASP versions ----
#
# A JASP version is a release of jaspSyntax built from a jasp-desktop tag (its Build SyntaxInterface Libraries workflow):
# jaspSyntax is installed at that tag, with the SyntaxInterface library of that release. Its configure records in the
# installed package (libs/SyntaxInterface.provenance) the jasp-desktop commit the library was built from; the html
# files and data sets are taken from that commit.
# "development" is no release: jasp-desktop's development branch with the jaspSyntax that is installed (jaspSyntax
# development, the Remotes of jaspTools).
# "release" is the current JASP release: the jaspSyntax that is installed, from the R-universe (jaspSyntax master), with
# the html files and data sets of the jasp-desktop commit its library was built from.
# jaspBase is not part of it: jaspSyntax does not use it, the module's own jaspBase runs the analyses.

jaspSyntaxReleaseRepo <- "jasp-stats/jaspSyntax"

defaultJaspVersion <- function() {
  version <- Sys.getenv("JASPTOOLS_JASP_VERSION", unset = "")
  if (nzchar(version)) version else "development"
}

isDevelopmentJaspVersion <- function(version) {
  identical(version[["jaspVersion"]], "development")
}

isInstalledReleaseJaspVersion <- function(version) {
  identical(version[["jaspVersion"]], "release")
}

readJaspVersion <- function(jaspVersion) {
  if (!is.character(jaspVersion) || length(jaspVersion) != 1L || is.na(jaspVersion) || !nzchar(jaspVersion))
    stop("`jaspVersion` must be \"development\", \"release\" or the tag of a JASP version, e.g. \"v0.99.1\".", call. = FALSE)

  if (identical(jaspVersion, "development"))
    return(list(jaspVersion = "development", jaspDesktop = list(ref = "development")))

  if (identical(jaspVersion, "release"))
    return(list(jaspVersion = "release"))

  # The tag ends up in URLs and in an environment variable of the configure script of jaspSyntax.
  if (!grepl("^[A-Za-z0-9._-]+$", jaspVersion))
    stop("`jaspVersion` \"", jaspVersion, "\" is not a tag: only letters, digits, '.', '_' and '-' are allowed.", call. = FALSE)

  if (!jaspSyntaxReleaseExists(jaspVersion))
    stop(jaspSyntaxReleaseRepo, " has no release ", jaspVersion, " with SyntaxInterface libraries. Use \"development\", \"release\" or ",
         "the tag of one of its releases (see https://github.com/", jaspSyntaxReleaseRepo, "/releases).", call. = FALSE)

  list(jaspVersion = jaspVersion)
}

# Every full build of the release workflow uploads SHA256SUMS next to the libraries.
jaspSyntaxReleaseExists <- function(jaspVersion) {
  url  <- sprintf("https://github.com/%s/releases/download/%s/SHA256SUMS", jaspSyntaxReleaseRepo, jaspVersion)
  file <- tempfile()
  on.exit(unlink(file))
  res <- suppressWarnings(try(utils::download.file(url, destfile = file, quiet = TRUE, mode = "wb"), silent = TRUE))
  !inherits(res, "try-error") && identical(as.integer(res), 0L) && file.exists(file)
}

# The jasp-desktop commit that the SyntaxInterface library of the installed jaspSyntax was built from.
# With a version, that library must be of its release; without, any release will do ("release": the R-universe one).
installedJaspSyntaxDesktopSha <- function(version = NULL) {
  prov <- installedJaspSyntaxProvenance()
  if (is.null(version)) {
    tag <- unname(prov["release_tag"])
    if (is.na(tag) || !nzchar(tag))
      stop("The installed jaspSyntax does not record the release of its SyntaxInterface library. With jaspVersion = \"release\", ",
           "install jaspSyntax from the R-universe first: install.packages(\"jaspSyntax\", repos = \"https://jasp-stats.r-universe.dev\").",
           call. = FALSE)
  } else {
    tag <- version[["jaspVersion"]]
    if (!identical(unname(prov["release_tag"]), tag))
      stop("The installed jaspSyntax has the SyntaxInterface library of release ",
           if (is.na(prov["release_tag"])) "<unknown>" else prov["release_tag"], ", not of ", tag, ".", call. = FALSE)
  }

  sha <- unname(prov["source_bundle_jasp_desktop_sha"])
  if (is.na(sha) || !grepl("^[0-9a-f]{40}$", sha))
    stop("The installed jaspSyntax does not record which jasp-desktop commit release ", tag, " was built from.", call. = FALSE)

  sha
}

# The key=value lines that configure writes, read without loading jaspSyntax.
installedJaspSyntaxProvenance <- function() {
  pkgPath <- find.package("jaspSyntax", quiet = TRUE)
  if (length(pkgPath) == 0L)
    return(c(release_tag = NA_character_))

  rArch <- sub("^/", "", .Platform$r_arch)
  paths <- file.path(pkgPath[1L], "libs", c(rArch, ""), "SyntaxInterface.provenance")
  path  <- paths[file.exists(paths)][1L]
  if (is.na(path))
    return(c(release_tag = NA_character_))

  lines <- trimws(readLines(path, warn = FALSE))
  lines <- lines[grepl("=", lines, fixed = TRUE) & !startsWith(lines, "#")]
  stats::setNames(sub("^[^=]*=", "", lines), sub("=.*$", "", lines))
}

installJaspVersionSyntax <- function(version, quiet = FALSE, force = TRUE) {
  tag <- version[["jaspVersion"]]
  if (isPkgLoaded("jaspSyntax"))
    stop("jaspSyntax is already loaded in this R session, which would keep running the code that is installed now. ",
         "Restart R and call setupJaspTools(jaspVersion = \"", tag, "\") before anything else.", call. = FALSE)

  # configure downloads the SyntaxInterface library of this release, also when the configure at the tag names another one.
  withEnvVars(c(JASPSYNTAX_RELEASE_TAG = tag),
    installGithubPkg(paste0(jaspSyntaxReleaseRepo, "@", tag), quiet = quiet, force = force)
  )

  invisible(TRUE)
}

isPkgLoaded <- function(pkg) isNamespaceLoaded(pkg)

installGithubPkg <- function(repo, quiet = FALSE, force = TRUE) {
  remotes::install_github(repo, upgrade = "never", force = force, quiet = quiet, auth_token = getGithubPAT(), INSTALL_opts = "--no-multiarch")
}

# Sets the environment variables while `code` runs, and restores them afterwards.
withEnvVars <- function(vars, code) {
  old <- Sys.getenv(names(vars), unset = NA, names = TRUE)
  on.exit({
    unset <- is.na(old)
    if (any(unset))  Sys.unsetenv(names(old)[unset])
    if (any(!unset)) do.call(Sys.setenv, as.list(old[!unset]))
  })
  do.call(Sys.setenv, as.list(vars))
  force(code)
}

validateJaspResourceDir <- function(path, validationFn, title) {
  if (!is.null(path)) {
    if (is.character(path))
      path <- normalizePath(gsub("[\"']", "", path))

    if (!is.character(path) || !do.call(validationFn, list(path = path)))
      stop("Invalid path provided for ", title, "; could not find the correct resources within: ", path)
  }
  return(path)
}

isJaspDesktopDir <- function(path) {
  dirs <- list.dirs(path, full.names = FALSE, recursive = FALSE)
  return(all(
    c("Common", "Desktop", "Engine", "Modules", "R-Interface") %in% dirs
  ))
}

getJaspToolsDir <- function() {
  return(.pkgenv[["internal"]][["jaspToolsPath"]])
}

getSetupCompleteFileName <- function() {
  jaspToolsDir <- getJaspToolsDir()
  file <- file.path(jaspToolsDir, "setup_complete.txt")
  return(file)
}

.isSetupComplete <- function() {
  return(file.exists(getSetupCompleteFileName()))
}

.finalizeSetup <- function() {
  .setSetupComplete()

  .initInternalPaths()
  .initOutputDirs()

  message("jaspTools setup complete")
}

.setSetupComplete <- function() {
  file <- getSetupCompleteFileName()
  fileConn <- file(file)
  on.exit(close(fileConn))
  writeLines("", fileConn)
}

.removeCompletedSetupFiles <- function() {
  unlink(getSetupCompleteFileName())
  unlink(getJavascriptLocation(), recursive = TRUE)
  unlink(getDatasetsLocations(jaspOnly = TRUE), recursive = TRUE)
  message("Removed files from previous jaspTools setup")
}

# javascript and datasets
fetchJaspDesktopDependencies <- function(jaspdesktopLoc = NULL, branch = "development", quiet = FALSE, force = FALSE) {
  if (is.null(jaspdesktopLoc) || !isJaspDesktopDir(jaspdesktopLoc)) {
    baseLoc <- tempdir()
    jaspdesktopLoc <- file.path(baseLoc, paste0("jasp-desktop-", branch))
    if (!dir.exists(jaspdesktopLoc)) {
      zipFile <- file.path(baseLoc, "jasp-desktop.zip")
      url <- sprintf("https://github.com/jasp-stats/jasp-desktop/archive/%s.zip", branch)

      # increase the timeout because this sometimes fails on GitHub actions
      oldTimeout <- getOption("timeout") # defaults to 60 seconds
      on.exit({options(timeout = oldTimeout)})
      options(timeout = 300) # 5 minutes
      res <- try(download.file(url = url, destfile = zipFile, quiet = quiet), silent = quiet)
      if (inherits(res, "try-error") || res != 0)
        return(invisible(FALSE))

      if (file.exists(zipFile)) {
        unzip(zipfile = zipFile, exdir = baseLoc)
        unlink(zipFile)
      }
    }
  }

  if (!isJaspDesktopDir(jaspdesktopLoc))
    return(invisible(FALSE))

  fetchJavaScript(jaspdesktopLoc)
  fetchDatasets(jaspdesktopLoc)

  return(invisible(TRUE))
}

getJavascriptLocation <- function(rootOnly = FALSE) {
  jaspToolsDir <- getJaspToolsDir()
  htmlDir <- file.path(jaspToolsDir, "html")
  if (!rootOnly)
    htmlDir <- file.path(htmlDir, "jasp-html")

  return(htmlDir)
}

getDatasetsLocations <- function(jaspOnly = FALSE) {
  jaspToolsDir <- getJaspToolsDir()
  dataDirs <- file.path(jaspToolsDir, "jaspData")
  if (!jaspOnly)
    dataDirs <- c(dataDirs, file.path(jaspToolsDir, "extdata"))

  return(dataDirs)
}

fetchJavaScript <- function(path) {
  destDir <- getJavascriptLocation(rootOnly = TRUE)
  if (!dir.exists(destDir))
    dir.create(destDir)

  htmlDir <- file.path(path, "Desktop", "html")
  if (!dir.exists(htmlDir))
    stop("Could not move html files from jasp-desktop, is the path correct? ", path)

  file.copy(from = htmlDir, to = destDir, overwrite = TRUE, recursive = TRUE)
  file.rename(file.path(destDir, "html"), getJavascriptLocation())
  message("Moved html files to jaspTools")
}

fetchDatasets <- function(path) {
  destDir <- getDatasetsLocations(jaspOnly = TRUE)
  if (!dir.exists(destDir))
    dir.create(destDir)

  dataDir <- file.path(path, "Resources", "Data Sets")
  if (!dir.exists(dataDir))
    stop("Could not move datasets from jasp-desktop, is the path correct? ", path)

  dataFilePaths <- list.files(dataDir, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
  if (length(dataFilePaths) > 0) {
    dataFiles <- basename(dataFilePaths)
    for (i in seq_along(dataFilePaths))
      file.copy(dataFilePaths[i], file.path(destDir, dataFiles[i]), overwrite = TRUE)

    message("Moved datasets to jaspTools")
  }
}

# installJaspModules <- function(quiet = TRUE) {
#   repos <- getJaspGithubRepos()
#   for (repo in repos) {
#     if (!is.null(names(repo)) && c("name", "full_name") %in% names(repo)) {
#       if (isRepoJaspRPackage(repo[["name"]]) && !repo[["name"]] %in% installed.packages()) {
#         cat("Installing package:", paste0(repo[["full_name"]], "..."))
#         res <- try(remotes::install_github(repo[["full_name"]], auth_token = getGithubPAT(), upgrade = "never", quiet = quiet), silent = quiet)
#         if (inherits(res, "try-error"))
#           cat(" failed\n")
#         else
#           cat(" succeeded\n")
#       }
#     }
#   }
# }

#' Install a JASP R package from jasp-stats
#'
#' Thin wrapper around remotes::install_github.
#'
#' @param pkg Name of the JASP module (e.g., "jaspBase").
#' @param force Boolean. Should the installation overwrite an existing installation if it hasn't changed?
#' @param auth_token To install from a private repo, generate a personal access token (PAT) in "https://github.com/settings/tokens" and supply to this argument. This is safer than using a password because you can easily delete a PAT without affecting any others. Defaults to the GITHUB_PAT environment variable.
#' @param ... Passed on to \code{remotes::install_github}
installJaspPkg <- function(pkg, force = FALSE, auth_token = NULL, ...) {
  if (is.null(auth_token))
    auth_token <- getGithubPAT()

  remotes::install_github(paste("jasp-stats", pkg, sep = "/"), upgrade = "never", force = force, auth_token = auth_token, INSTALL_opts = "--no-multiarch", ...)
}

#' Install all JASP analysis modules from jasp-stats
#'
#' This function downloads all JASP modules locally and then installs them, to ensure all dependencies between JASP modules are resolved correctly.
#' Useful if you're working on modules that have dependencies on other modules.
#'
#' @param force Boolean. Should JASP reinstall everything or should it only install packages that are not installed on your system?
#' @param quiet Boolean. Should the installation procedure produce output?
#'
#' @export installJaspModules
installJaspModules <- function(force = FALSE, quiet = FALSE) {
  res <- downloadAllJaspModules(force, quiet)
  if (length(res[["success"]]) > 0) {
    pkgs <- list.files(getTempJaspModulesLocation(), full.names = TRUE)
    failed <- NULL
    for (pkg in pkgs) {
      res <- try(silent = quiet, {
        remotes::install_local(pkg, upgrade = "never", dependencies = TRUE, quiet = quiet, force = force, INSTALL_opts = "--no-multiarch")
      })

      if (inherits(res, "try-error"))
        failed <- c(failed, basename(pkg))
    }
    if (length(failed) > 0)
      warning("Installation failed for ", paste(failed, collapse = ", "))
  }

}

getTempJaspModulesLocation <- function() {
  file.path(tempdir(), "JaspModules")
}

downloadAllJaspModules <- function(force = FALSE, quiet = FALSE) {
  repos <- getJaspGithubRepos()
  result <- list(success = NULL, fail = NULL)
  for (repo in repos) {
    if (!is.null(names(repo)) && all(c("name", "default_branch") %in% names(repo))) {
      if (isRepoJaspModule(repo[["name"]], repo[["default_branch"]]) && (force || !force && !repo[["name"]] %in% installed.packages())) {
        success <- downloadJaspPkg(repo[["name"]], repo[["default_branch"]], quiet)
        if (success)
          result[["success"]] <- c(result[["success"]], repo[["name"]])
        else
          result[["fail"]] <- c(result[["fail"]], repo[["name"]])
      }
    }
  }
  message("Successful downloads: ", paste(result[["success"]], collapse = ", "), "\n")
  if (length(result[["fail"]]) > 0)
    message("The following packages could not be downloaded: ", paste(result[["fail"]], collapse = ", "), "\n")
  invisible(result)
}

downloadJaspPkg <- function(repo, branch, quiet) {
  url <- sprintf("https://github.com/jasp-stats/%1$s/archive/%2$s.zip", repo, branch)
  baseLoc <- getTempJaspModulesLocation()
  pkgLoc <- file.path(baseLoc, repo)
  zipFile <- file.path(baseLoc, paste0(repo, ".zip"))

  if (!dir.exists(baseLoc))
    dir.create(baseLoc)

  if (!dir.exists(pkgLoc)) {
    res <- try(download.file(url = url, destfile = zipFile, quiet = quiet), silent = quiet)
    if (inherits(res, "try-error") || res != 0) {
      return(FALSE)
    }

    unzip(zipfile = zipFile, exdir = baseLoc)

    if (dir.exists(paste0(pkgLoc, "-", branch)))
      file.rename(paste0(pkgLoc, "-", branch), pkgLoc)

    if (file.exists(zipFile))
      unlink(zipFile)
  }

  return(TRUE)
}

isRepoJaspModule <- function(repo, branch) {
  repoTree <- githubGET(asGithubReposUrl("jasp-stats", repo, c("git", "trees", branch), params = list(recursive = "false")))
  if (length(names(repoTree)) > 0 && "tree" %in% names(repoTree)) {
    pathNames <- unlist(lapply(repoTree[["tree"]], `[[`, "path"))
    return(all(moduleRequisites(sep = "/") %in% pathNames))
  }

  return(FALSE)
}
