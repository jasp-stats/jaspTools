#' Create test files from JASP example files
#'
#' \code{makeTestsFromExamples} transforms JASP example files into unit test files.
#'
#' @param path Optional string path to a directory containing JASP example files.
#'   If provided, the JASP files at this path will be copied to the module's
#'   \code{tests/testthat/jaspfiles/other/} folder and test files named
#'   \code{test-other-{name}.R} are generated. The \code{source} argument is
#'   ignored when \code{path} is provided.
#' @param module.dir String path to the module directory. If missing, uses the current
#'   working directory.
#' @param source Character vector specifying which example sources to process. Allowed values are
#'   \code{"library"}, \code{"verified"}, and \code{"other"}. Defaults to all
#'   three when \code{overwrite = FALSE} and to \code{c("library", "other")}
#'   when \code{overwrite = TRUE}. If \code{"verified"} is included and
#'   \code{overwrite = TRUE}, the user is prompted for confirmation.
#' @param sanitize Logical. If TRUE, sanitizes test filenames by replacing non-word characters
#'   with hyphens. If FALSE (default), preserves original spacing and characters in filenames.
#' @param overwrite Logical. If TRUE, overwrites existing test files. If FALSE (default),
#'   skips existing tests and refuses to replace a different imported fixture.
#'
#' @details
#' This function processes the JASP example files of a module and generates corresponding
#' test files in the module's \code{tests/testthat} directory. Each JASP file becomes a
#' single test file named \code{test-{source}-{basename}.R}, where \code{{source}} is the
#' source folder name (\code{library}, \code{verified}, or \code{other}) and \code{{basename}}
#' is the original JASP filename without the .jasp extension.
#'
#' The \code{"library"} source is the module's Data Library examples in \code{inst/examples/};
#' the \code{"verified"} and \code{"other"} sources are the files in
#' \code{tests/testthat/jaspfiles/verified/} and \code{tests/testthat/jaspfiles/other/}.
#' Generated tests use \code{\link{examplePath}} with the exact source name.
#'
#' If a JASP file contains multiple analyses, they are included as separate \code{test_that()}
#' blocks within the same test file.
#'
#' Each test runs the R syntax of its analysis: the call of the R wrapper of the analysis, as JASP
#' shows it, with the options saved in the file upgraded to the version of the module. It runs
#' with \code{\link{runAnalysisSyntax}} on the data of the file. Its tables and HTML output
#' are recorded in the test file's \code{_snaps} folder. Generating the tests again stages
#' changes to existing references for review. If a generated test file has custom table
#' tolerances or refresh settings, rerun that test file to stage changes under its
#' settings. Regeneration stops before overwriting these customizations.
#' Plots use \code{\link{expect_equal_plots}}.
#' When the tables differ from the results JASP saved in the file
#' (see \code{\link{expect_equal_jasp_file}}), a warning says what differs. An analysis without
#' R wrapper is run with \code{\link{runAnalysisFromJaspFile}} instead.
#'
#' **Prerequisites:**
#' - \code{setupJaspTools()} must be run before using this function
#'
#' @return Invisibly returns a character vector of created/processed test file paths.
#'
#' @examples
#' \dontrun{
#' # Setup jaspTools first
#' library(jaspTools)
#' setupJaspTools()
#'
#' # Create tests from all source folders (library, verified, other)
#' makeTestsFromExamples()
#'
#' # Specify the module directory explicitly
#' makeTestsFromExamples(module.dir = "path/to/your/module")
#'
#' # Only generate tests from the Data Library examples in inst/examples/
#' makeTestsFromExamples(source = "library")
#'
#' # Import JASP files from another directory (copies to jaspfiles/other/)
#' makeTestsFromExamples(path = "path/to/jasp/files", module.dir = "path/to/module")
#'
#' # Overwrite existing test files (skips verified by default)
#' makeTestsFromExamples(overwrite = TRUE)

#' }
#'
#' @export makeTestsFromExamples
makeTestsFromExamples <- function(path, module.dir, source, sanitize = FALSE,
                                  overwrite = FALSE) {
  if (missing(path)) {
    if (missing(source))
      source <- if (overwrite) c("library", "other") else exampleSources
    checkExampleSources(source)
    source <- unique(source)
  }

  # Determine module directory
  if (missing(module.dir)) {
    module.dir <- getwd()
    cli::cli_inform("Using working directory as module: {.path {module.dir}}")
  }

  if (!dir.exists(module.dir)) {
    cli::cli_abort("Module directory does not exist: {.path {module.dir}}")
  }

  pkgAnalyses <- NULL
  if (isBinaryPackage(module.dir)) {
    qmlPath <- file.path(module.dir, "Description.qml")
  } else {
    qmlPath <- file.path(module.dir, "inst", "Description.qml")
  }

  if (file.exists(qmlPath)) {
    pkgAnalyses <- names(jaspSyntax::parseModuleDescription(module.dir)$analyses)
  } else {
    cli::cli_abort(c(
      "{.file Description.qml} not found at path: {.path {qmlPath}}.",
      "i" = "Make sure the module contains {.file inst/Description.qml} (source) or {.file Description.qml} (installed)."
    ))
  }

  # When path is provided, always target "other" and ignore source
  if (!missing(path)) {
    if (!dir.exists(path)) {
      cli::cli_abort("Directory does not exist: {.path {path}}")
    }

    jaspFiles <- list.files(path, pattern = "\\.jasp$", full.names = TRUE)
    if (length(jaspFiles) == 0) {
      cli::cli_abort("No {.file .jasp} files found in directory: {.path {path}}")
    }

    cli::cli_h2("Copying JASP files to {.path tests/testthat/jaspfiles/other/} and generating tests")

    result <- .processJaspFiles(jaspFiles,
      module.dir      = module.dir,
      sourceFolder    = "other",
      sanitize        = sanitize,
      overwrite       = overwrite,
      copyToJaspfiles = TRUE,
      pkgAnalyses     = pkgAnalyses
    )

    .printTestGenerationSummary(result$created, result$skipped, result$copied, "other")
    return(invisible(result$created))
  }

  # Warn if overwriting verified tests
  if (overwrite && "verified" %in% source) {
    if (interactive()) {
      answer <- utils::menu(
        choices = c("Yes", "No"),
        title   = "WARNING: You are about to overwrite verified test files. Are you sure?"
      )
      if (answer != 1) {
        cli::cli_alert_danger("Aborted. Remove {.val verified} from {.arg source} or set {.code overwrite = FALSE}.")
        return(invisible(character(0)))
      }
    } else {
      cli::cli_warn("Overwriting verified test files in non-interactive mode.")
    }
  }

  createdFiles <- character(0)
  skippedFiles <- character(0)

  for (src in source) {
    srcDir <- exampleSourceDir(src, module.dir)

    if (!dir.exists(srcDir)) {
      cli::cli_alert_info("Source folder does not exist, skipping: {.path {srcDir}}")
      next
    }

    jaspFiles <- list.files(srcDir, pattern = "\\.jasp$", full.names = TRUE)
    if (length(jaspFiles) == 0) {
      cli::cli_alert_info("No .jasp files found in: {.path {srcDir}}")
      next
    }

    cli::cli_h2("Processing source: {.val {src}} ({length(jaspFiles)} file{?s})")

    result <- .processJaspFiles(jaspFiles,
      module.dir      = module.dir,
      sourceFolder    = src,
      sanitize        = sanitize,
      overwrite       = overwrite,
      copyToJaspfiles = FALSE,
      pkgAnalyses     = pkgAnalyses
    )
    createdFiles <- c(createdFiles, result$created)
    skippedFiles <- c(skippedFiles, result$skipped)
  }

  .printTestGenerationSummary(createdFiles, skippedFiles, character(0), source)
  invisible(createdFiles)
}

exampleSources <- c("library", "verified", "other")

checkExampleSources <- function(source) {
  if (!is.character(source) || !length(source) || !all(source %in% exampleSources))
    stop("Use exact example source names: ", paste(exampleSources, collapse = ", "), ".", call. = FALSE)
}

# Generation targets a specific module. Tests may run from a separate copy of
# tests/testthat, so only Data Library examples depend on the installed package.
exampleSourceDir <- function(source, module.dir = NULL) {
  if (missing(source) || length(source) != 1L)
    stop("Specify one example source: library, verified or other.", call. = FALSE)
  checkExampleSources(source)
  if (is.null(module.dir)) {
    if (source != "library" && testthat::is_testing())
      return(testthat::test_path("jaspfiles", source))

    # A detached test directory can be inside an unrelated checkout.
    package <- testthat::testing_package()
    if (nzchar(package)) {
      # pkgload's system.file() can return the inst/ directory for a source package.
      module.dir <- base::find.package(package, quiet = TRUE)
      if (!length(module.dir))
        stop("Cannot locate the package under test: ", package, call. = FALSE)
    } else {
      module.dir <- getValidModuleRoot(getwd())
      if (is.null(module.dir))
        stop("Cannot identify the module. Run from its checkout or its tests.", call. = FALSE)
    }
  }

  if (source != "library")
    return(file.path(module.dir, "tests", "testthat", "jaspfiles", source))

  # Choose the layout before checking the file to avoid using stale copies.
  if (isBinaryPackage(module.dir))
    return(file.path(module.dir, "examples"))
  file.path(module.dir, "inst", "examples")
}

#' Find an example in the module under test
#'
#' Run from the module root or its tests. The Data Library is in
#' \code{inst/examples/} in a checkout and \code{examples/} after installation.
#' Verified and other fixtures are in \code{jaspfiles/verified/} and
#' \code{jaspfiles/other/} relative to the testthat directory. Only the requested
#' source is searched, even when another source contains a file of the same name.
#'
#' @param filename Name of the example file, including its extension.
#' @param source One exact source name: \code{"library"}, \code{"verified"} or \code{"other"}.
#' @return The absolute path to the example. A missing file raises an error.
#' @examples
#' \dontrun{
#' # From the jaspSurvival checkout or its tests
#' jaspFile <- examplePath("Leukemia.jasp", source = "library")
#' examplePath("vassiliou2003-1.jasp", source = "verified")
#' examplePath("flexsurv-lung.jasp", source = "other")
#' }
#' @export
examplePath <- function(filename, source) {
  if (missing(filename) || !is.character(filename) || length(filename) != 1L || is.na(filename) ||
      !nzchar(filename) || grepl("[/\\\\]", filename) || filename %in% c(".", ".."))
    stop("Supply a single example filename without a directory.", call. = FALSE)

  path <- file.path(exampleSourceDir(source), filename)
  if (!file.exists(path) || dir.exists(path))
    stop("Example not found in source '", source, "': ", path, call. = FALSE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

.printTestGenerationSummary <- function(createdFiles, skippedFiles, copiedFiles, sources) {
  if (length(createdFiles) == 0 && length(skippedFiles) == 0) {
    cli::cli_warn("No test files were created.")
  } else {
    cli::cli_h3("Summary")
    bullets <- character(0)
    if (length(copiedFiles) > 0) {
      paths <- unique(dirname(copiedFiles))
      bullets <- c(bullets, stats::setNames(
        paste0("Copied ", length(copiedFiles), " JASP file(s) to {.path ", paths, "}."),
        "v"
      ))
    }
    if (length(createdFiles) > 0) {
      bullets <- c(bullets, stats::setNames(
        paste0("Created ", length(createdFiles), " test file(s) from source{?s}: ",
               "{.val {sources}}."),
        "v"
      ))
    }
    if (length(skippedFiles) > 0) {
      bullets <- c(bullets, stats::setNames(
        paste0("Skipped ", length(skippedFiles), " existing test file(s). Use {.code overwrite = TRUE} to regenerate."),
        "!"
      ))
    }
    cli::cli_bullets(bullets)
  }
}

exampleTestFilename <- function(baseName, sourceFolder, sanitize) {
  if (sanitize)
    baseName <- gsub("^-+|-+$", "", gsub("\\W+", "-", baseName))
  paste0("test-", sourceFolder, "-", baseName, ".R")
}

generatedExampleMarker <- "# This test file was auto-generated from a JASP example file."

# The generated context retains the original name even when the test filename
# was sanitized on a previous run. Read it without evaluating the test.
generatedExampleName <- function(path) {
  header <- readLines(path, n = 3L, warn = FALSE, encoding = "UTF-8")
  if (!identical(header[3L], generatedExampleMarker))
    return(NULL)
  title <- parse(text = header[1L], keep.source = FALSE)[[1L]]
  if (is.call(title) && identical(title[[1L]], quote(context)) && length(title) == 2L &&
      is.character(title[[2L]]))
    return(paste0(sub("^[^:]+: ", "", title[[2L]]), ".jasp"))
}

# Process a vector of JASP files: call makeTestsFromSingleJASPFile on each,
# collect created/skipped/copied paths, and report per-file progress.
# Returns a list with components $created, $skipped, $copied.
.processJaspFiles <- function(jaspFiles, module.dir, sourceFolder, sanitize,
                              overwrite, copyToJaspfiles, pkgAnalyses) {
  # Include existing fixtures during imports. A repeat import of the same name is fine.
  batch <- basename(jaspFiles)
  inputs <- batch
  if (copyToJaspfiles) {
    existing <- list.files(exampleSourceDir(sourceFolder, module.dir), pattern = "\\.jasp$")
    inputs <- c(batch, setdiff(existing, batch))
  }
  # Tests and snapshots must be portable to case-insensitive filesystems.
  # Only block collisions that involve a file in this batch.
  filenames <- exampleTestFilename(tools::file_path_sans_ext(inputs), sourceFolder, sanitize)
  keys <- tolower(filenames)
  dup <- which(duplicated(keys, fromLast = TRUE)[seq_along(batch)])
  if (length(dup)) {
    conflict <- keys == keys[dup[1L]]
    stop("Examples ", paste(inputs[conflict], collapse = ", "), " generate conflicting test names: ",
         paste(unique(filenames[conflict]), collapse = ", "), ". Rename the inputs.", call. = FALSE)
  }

  testDir <- file.path(module.dir, "tests", "testthat")
  tests <- list.files(testDir, pattern = "^test-.*[.]R$", ignore.case = TRUE)
  targets <- match(tolower(tests), keys[seq_along(batch)])
  for (j in which(!is.na(targets))) {
    i <- targets[j]
    owner <- generatedExampleName(file.path(testDir, tests[j]))
    if (!is.null(owner) && owner != batch[i])
      stop(tests[j], " already belongs to ", owner, ". Rename ", batch[i], ".", call. = FALSE)
  }

  createdFiles <- character(0)
  skippedFiles <- character(0)
  copiedFiles  <- character(0)

  for (jaspFile in jaspFiles) {
    cli::cli_inform("Processing: {.file {basename(jaspFile)}}")

    tryCatch(
      {
        result <- makeTestsFromSingleJASPFile(jaspFile,
          module.dir      = module.dir,
          sourceFolder    = sourceFolder,
          sanitize        = sanitize,
          overwrite       = overwrite,
          copyToJaspfiles = copyToJaspfiles,
          pkgAnalyses     = pkgAnalyses
        )
        if (!is.null(result)) {
          if (!is.null(attr(result, "copiedTo"))) {
            copiedFiles <- c(copiedFiles, attr(result, "copiedTo"))
          }
          if (isTRUE(attr(result, "skipped"))) {
            skippedFiles <- c(skippedFiles, result)
            cli::cli_alert_info("Skipped (already exists): {.file {result}}")
          } else {
            createdFiles <- c(createdFiles, result)
            cli::cli_alert_success("Created: {.file {result}}")
          }
        } else {
          cli::cli_alert_warning("No tests created (all analyses were skipped)")
        }
      },
      error = function(e) {
        cli::cli_warn("Failed to process {.file {basename(jaspFile)}}: {e$message}")
      }
    )
  }

  list(created = createdFiles, skipped = skippedFiles, copied = copiedFiles)
}


checkFixtureImport <- function(jaspFile, copiedTo, existing = snapshotFileHash(copiedTo)) {
  if (!file.exists(jaspFile) || dir.exists(jaspFile))
    stop("JASP file not found: ", jaspFile, call. = FALSE)
  if (!is.null(existing) && !is.na(existing) && !identical(existing, snapshotFileHash(jaspFile)))
    stop("A different example already exists at ", copiedTo, ". Use overwrite = TRUE to replace it.", call. = FALSE)
}

#' Create a test file from a single JASP file
#'
#' Internal function that processes a single JASP file and generates a test file.
#'
#' @param jaspFile Path to the .jasp file.
#' @param module.dir Path to the module directory.
#' @param sourceFolder String indicating the source folder: \code{"library"},
#'   \code{"verified"}, or \code{"other"}.
#' @param sanitize Whether to sanitize the filename.
#' @param overwrite Whether to overwrite existing test files.
#' @param copyToJaspfiles Whether to copy the JASP file to
#'   \code{tests/testthat/jaspfiles/{sourceFolder}/}.
#' @param pkgAnalyses Optional character vector of allowed analysis names for this module.
#'   If provided, analyses not in this list will be skipped.
#'
#' @return The path to the created test file (with attr "skipped" if skipped,
#'   and attr "copiedTo" if copied), or NULL if no tests were generated
#'   (e.g., all analyses were skipped or processing failed).
#' @keywords internal
makeTestsFromSingleJASPFile <- function(jaspFile, module.dir, sourceFolder,
                                        sanitize = FALSE, overwrite = FALSE,
                                        copyToJaspfiles = FALSE,
                                        pkgAnalyses = NULL) {
  if (copyToJaspfiles && sourceFolder == "library")
    stop("Cannot import fixtures into the Data Library.", call. = FALSE)

  # Get the base name for the test file
  baseName <- tools::file_path_sans_ext(basename(jaspFile))

  # Create tests/testthat directory if needed
  testDir <- file.path(module.dir, "tests", "testthat")

  if (!dir.exists(testDir)) {
    dir.create(testDir, recursive = TRUE)
    cli::cli_alert_info("Created directory: {.path {testDir}}")
  }

  # Determine test file path using "test-{sourceFolder}-Name.R" format
  testFileName <- exampleTestFilename(baseName, sourceFolder, sanitize)
  testFilePath <- file.path(testDir, testFileName)
  copiedTo <- if (copyToJaspfiles) file.path(exampleSourceDir(sourceFolder, module.dir), basename(jaspFile))

  # Check if file already exists
  originalTestHash <- snapshotFileHash(testFilePath)
  if (!is.null(originalTestHash) && !overwrite) {
    result <- testFilePath
    attr(result, "skipped") <- TRUE
    if (copyToJaspfiles && !file.exists(copiedTo)) {
      if (publishGeneratedTest(testFilePath, jaspFile, copiedTo, overwriteFixture = FALSE))
        attr(result, "copiedTo") <- copiedTo
    }
    return(result)
  }
  if (!overwrite && copyToJaspfiles)
    checkFixtureImport(jaspFile, copiedTo)

  analyses <- jaspSyntax::readAnalysisResultsFromJaspFile(jaspFile)
  previous <- if (!is.null(originalTestHash))
    generatedSnapshotCalls(parse(testFilePath, keep.source = FALSE), regenerating = testFileName)

  # Run each analysis and generate test expectations
  testBlocks <- list()
  snapshots <- list()

  # The R syntax of an analysis is made with the QML form of the installed module
  if (hasModuleDirs())
    reinstallChangedModules()

  for (i in seq_along(analyses)) {
    analysisName <- analyses[[i]]$name

    if (is.null(analysisName)) {
      cli::cli_warn("Analysis {i} has no name, skipping.")
      next
    }

    if (!is.null(pkgAnalyses) && !analysisName %in% pkgAnalyses) {
      cli::cli_alert_info("Analysis {.val {analysisName}} skipped (not exported from the current module).")
      next
    }

    cli::cli_inform("Running analysis {i}/{length(analyses)}: {.val {analysisName}}")

    # The R syntax of the analysis, with the options of the file: the test runs it
    syntax <- tryCatch(
      jaspFileAnalysisSyntax(jaspFile, i),
      error = function(e) {
        cli::cli_warn("No R syntax for analysis {.val {analysisName}}, the test runs it with runAnalysisFromJaspFile(): {e$message}")
        NULL
      }
    )

    # Run the analysis again with the options and data of the file, as the test does
    results <- tryCatch({
      set.seed(1)
      result <- if (is.null(syntax)) runAnalysisFromJaspFile(jaspFile, i, view = FALSE, quiet = TRUE)
                else                 runJaspFileAnalysisSyntax(syntax, jaspFile)
      if (isTRUE(result$status %in% c("error", "fatalError", "validationError")))
        stop(paste(c(result$status, result$results$errorMessage), collapse = ": "), call. = FALSE)
      result
    }, error = function(e) {
      if (file.exists(testFilePath))
        stop("Could not regenerate ", testFileName, " because analysis ", i, " (", analysisName,
             ") failed: ", conditionMessage(e), call. = FALSE)
      cli::cli_warn("Failed to run analysis {.val {analysisName}}: {e$message}")
      NULL
    })

    tests <- list()
    if (!is.null(results)) {
      mismatches <- jaspFileMismatches(results, analyses[[i]])
      if (length(mismatches) > 0)
        warnJaspFileMismatches(i, analysisName, jaspFile, mismatches)

      tests <- getTests(results$results, analysisIndex = i, multipleAnalyses = length(analyses) > 1L,
                        previous = previous, description = generatedTestDescription(analysisName, i, length(analyses)))
      snapshots <- c(snapshots, Filter(function(test) test$type != "plot", tests))
    }
    testBlocks[[length(testBlocks) + 1L]] <- generateExampleTestBlock(
      analysisName, i, length(analyses), basename(jaspFile), sourceFolder, results, syntax, tests)
  }

  # Check if any tests were generated (all analyses might have been skipped)
  if (length(testBlocks) == 0) {
    return(NULL)
  }

  # Generate the test file content
  testContent <- generateExampleTestFileContent(baseName, sourceFolder, testBlocks)

  if (NROW(previous) > 0L) {
    current <- generatedSnapshotCalls(parse(text = testContent, keep.source = FALSE))
    removed <- setdiff(paste(previous$type, previous$name), paste(current$type, current$name))
    if (length(removed))
      stop("Regenerating ", testFileName, " would remove snapshot expectations: ", paste(removed, collapse = ", "),
           ". Review these references and remove their expectations from the existing test file ",
           "if you intend to retire them, then run generation again.", call. = FALSE)
  }

  copied <- publishGeneratedTest(testFilePath, jaspFile, copiedTo, testContent, snapshots, originalTestHash,
                                 overwriteFixture = overwrite)
  if (copied)
    attr(testFilePath, "copiedTo") <- copiedTo

  return(testFilePath)
}

# Stage a whole generated test against copies of its reviewed files, then publish
# the fixture, test, references and candidate replacements or deletions together.
publishGeneratedTest <- function(testFile, jaspFile, copiedTo, content = NULL, snapshots = list(),
                                 originalTestHash = snapshotFileHash(testFile), overwriteFixture = TRUE) {
  root <- normalizePath(dirname(testFile), winslash = "/", mustWork = TRUE)
  testFile <- file.path(root, basename(testFile))
  copyExample <- !is.null(copiedTo) &&
    normalizePath(jaspFile, winslash = "/", mustWork = FALSE) != normalizePath(copiedTo, winslash = "/", mustWork = FALSE)
  if (copyExample)
    copiedTo <- file.path(root, "jaspfiles", basename(dirname(copiedTo)), basename(copiedTo))

  context <- sub("^test-", "", tools::file_path_sans_ext(basename(testFile)))
  files <- vapply(snapshots, function(test) snapshotFilename(test$name, test$type), "")
  refs <- file.path(root, "_snaps", context, files)
  snapshotFiles <- c(refs, snapshotCandidatePath(refs))
  destinations <- c(snapshotFiles, if (copyExample) copiedTo, if (!is.null(content)) testFile)
  if (!length(destinations)) return(invisible(FALSE))
  before <- snapshotDecisionHashes(root, destinations)
  if (copyExample && !overwriteFixture)
    checkFixtureImport(jaspFile, copiedTo, before[[copiedTo]])
  if (!is.null(content)) {
    expected <- if (is.null(originalTestHash)) NA_character_ else originalTestHash
    if (!identical(before[[testFile]], expected))
      stop("Test file changed during generation: ", testFile, call. = FALSE)
  }

  snapRoot <- file.path(root, "_snaps")
  dir.create(snapRoot, showWarnings = FALSE)
  localSnapshotReviewLock(snapRoot)
  stage <- file.path(root, basename(tempfile(".jaspTools-generate-", tmpdir = root)))
  if (!dir.create(stage))
    stop("Could not stage the generated test in ", stage, call. = FALSE)
  on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
  existing <- snapshotFiles[file.exists(snapshotFiles)]
  if (length(existing) && !all(file.copy(existing, stage, copy.mode = FALSE)))
    stop("Could not stage the existing snapshots for ", testFile, call. = FALSE)
  for (test in snapshots)
    stageGeneratedSnapshot(test$node, test$name, test$type, stage)
  if (copyExample && !file.copy(jaspFile, file.path(stage, basename(copiedTo)), copy.mode = FALSE))
    stop("Could not copy the JASP example to ", copiedTo, call. = FALSE)
  if (!is.null(content))
    writeLines(content, file.path(stage, basename(testFile)))

  staged <- file.path(stage, basename(destinations))
  after <- unname(snapshotDecisionHashes(root, staged))
  changes <- list()
  for (i in seq_along(destinations)) {
    if (identical(before[[i]], after[[i]])) next
    dest <- destinations[[i]]
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    changes[[length(changes) + 1L]] <- list(
      paths = c(dest, if (is.na(after[[i]])) NA_character_ else staged[[i]]),
      hashes = c(before[[i]], after[[i]])
    )
  }
  final <- list(list(id = basename(testFile), paths = destinations, hashes = stats::setNames(after, destinations)))
  commitSnapshotDecisions(root, changes, final)
  copied <- copyExample && !identical(before[[copiedTo]], after[[match(copiedTo, destinations)]])
  if (copied) cli::cli_alert_success("Copied to: {.file {copiedTo}}")
  invisible(copied)
}

# Inspect generated R code without evaluating a module's test file or its settings.
generatedSnapshotCalls <- function(code, regenerating = NULL) {
  calls <- data.frame(type = character(), name = character(), description = character(), node = character())
  types <- c(expect_equal_plots = "plot", expect_snapshot_table = "table", expect_snapshot_html = "html")
  customSettings <- function() {
    stop("Regenerating ", regenerating, " would overwrite custom table snapshot settings. ",
         "Run the existing test file to stage changes with its settings.", call. = FALSE)
  }
  nodeSource <- function(node, block, position) {
    if (!is.symbol(node) || is.null(block) || position <= 2L) return(node)
    assignment <- block[[position - 1L]]
    # Migration can retain the original table rows alongside the complete node.
    if (position > 3L && !identical(node, quote(table)) &&
        identical(assignment, substitute(table <- alias[["data"]], list(alias = node))))
      assignment <- block[[position - 2L]]
    if (is.call(assignment) && length(assignment) == 3L &&
        (identical(assignment[[1L]], quote(`<-`)) || identical(assignment[[1L]], quote(`=`))) &&
        identical(assignment[[2L]], node) && is.call(assignment[[3L]]))
      return(assignment[[3L]])
    node
  }
  visit <- function(expr, description = "", block = NULL, position = 0L) {
    if (is.call(expr)) {
      fun <- expr[[1L]]
      if (identical(fun, quote(testthat::test_that))) fun <- quote(test_that)
      if (is.call(fun) && identical(fun[[1L]], quote(`::`)) && identical(fun[[2L]], quote(jaspTools)))
        fun <- fun[[3L]]
      if (is.symbol(fun)) {
        name <- as.character(fun)
        if (name == "test_that" && length(expr) >= 3L && is.character(expr[[2L]]))
          description <- expr[[2L]]
        if (!is.null(regenerating) && name == "local_table_snapshot_tolerance")
          customSettings()
        if (name %in% names(types)) {
          signature <- switch(name, expect_equal_plots = expect_equal_plots,
                              expect_snapshot_html = expect_snapshot_html, expect_snapshot_table)
          args <- match.call(signature, expr)
          if (!is.null(regenerating) && name == "expect_snapshot_table" &&
              any(c("rtol", "atol", "columns", "refresh") %in% names(args)))
            customSettings()
          id <- args[["name"]]
          if (is.character(id) && length(id) == 1L) {
            node <- nodeSource(args[["node"]], block, position)
            calls[nrow(calls) + 1L, ] <<- list(types[[name]], id, description, deparse1(node))
          }
        }
      }
    }
    if (is.call(expr) || is.expression(expr)) {
      block <- if (is.call(expr) && identical(expr[[1L]], quote(`{`))) expr
      for (i in seq_along(expr))
        visit(expr[[i]], description, block, i)
    }
  }
  visit(code)
  if (!is.null(regenerating)) {
    repeated <- duplicated(calls[c("type", "name")]) & calls$type != "plot"
    if (any(repeated))
      stop("Regenerating ", regenerating, " would reuse a snapshot name: ", calls$name[which(repeated)[1L]],
           ". Give the outputs distinct names before regenerating.", call. = FALSE)
  }
  calls
}


#' Generate test file content for source-based tests
#'
#' @param baseName Original JASP file name without extension.
#' @param sourceFolder String indicating the source folder: \code{"library"},
#'   \code{"verified"}, or \code{"other"}.
#' @param testBlocks List of test block strings.
#'
#' @return Character string with complete test file content.
#' @keywords internal
generateExampleTestFileContent <- function(baseName, sourceFolder, testBlocks) {
  lines <- character(0)

  # Header
  sourceLabelCap <- paste0(toupper(substring(sourceFolder, 1, 1)), substring(sourceFolder, 2))
  title <- encodeString(paste0(sourceLabelCap, ": ", baseName), quote = '"')
  lines <- c(lines, paste0("context(", title, ")"))
  lines <- c(lines, "")

  # Helper comment
  lines <- c(lines, generatedExampleMarker)
  if (sourceFolder == "library") {
    lines <- c(lines, "# The JASP file is stored in inst/examples/.")
  } else {
    lines <- c(lines, paste0("# The JASP file is stored in tests/testthat/jaspfiles/", sourceFolder, "/."))
  }
  lines <- c(lines, "")

  # Add each test block
  for (block in testBlocks) {
    lines <- c(lines, block, "")
  }

  return(paste(lines, collapse = "\n"))
}


# The messages are not cli format strings: their braces (R code in an error, a table cell) are doubled so cli shows them.
warnJaspFileMismatches <- function(index, analysisName, jaspFile, mismatches) {
  cli::cli_warn(c(
    "Analysis {index} ({.val {analysisName}}) does not give the results saved in {.file {basename(jaspFile)}}; the test expects the new results:",
    stats::setNames(gsub("([{}])", "\\1\\1", mismatches), rep("*", length(mismatches)))
  ))
}

#' Generate a test block with expectations from analysis results
#'
#' @param analysisName Name of the analysis function.
#' @param analysisIndex Index of this analysis in the JASP file.
#' @param totalAnalyses Total number of analyses in the file.
#' @param jaspFileName Name of the JASP file.
#' @param sourceFolder String indicating the source folder: \code{"library"},
#'   \code{"verified"}, or \code{"other"}.
#' @param results The analysis results, or NULL if the analysis failed during generation.
#' @param syntax The R syntax the test runs, or NULL to run the analysis with
#'   \code{runAnalysisFromJaspFile()}.
#' @param tests Output nodes collected from the analysis results.
#'
#' @return Character string with the test_that block.
#' @keywords internal
generateExampleTestBlock <- function(analysisName, analysisIndex, totalAnalyses, jaspFileName,
                                     sourceFolder, results, syntax = NULL,
                                     tests = getTests(results$results, analysisIndex, totalAnalyses > 1L)) {
  desc <- generatedTestDescription(analysisName, analysisIndex, totalAnalyses, is.null(results))
  preamble <- runFromJaspFileLines(sourceFolder, jaspFileName, analysisIndex, syntax)
  generatedResultTestBlock(tests, analysisName, desc, preamble)
}

generatedTestDescription <- function(analysisName, analysisIndex, totalAnalyses, failed = FALSE) {
  label <- if (totalAnalyses > 1) paste0(analysisName, " (analysis ", analysisIndex, ")") else analysisName
  paste(label, if (failed) "runs without error" else "results match")
}


# The lines of a generated test that run analysis `analysisIndex` of a JASP file of the module again: its R syntax
# (the call of its R wrapper) on the data of the file, or without `syntax` the analysis as the file saved it.
runFromJaspFileLines <- function(sourceFolder, jaspFileName, analysisIndex, syntax = NULL) {
  filename <- encodeString(jaspFileName, quote = '"')
  jaspFileLine <- paste0("  jaspFile <- jaspTools::examplePath(", filename, ", source = ",
                         encodeString(sourceFolder, quote = '"'), ")")

  if (is.null(syntax))
    return(c(
      "  # Run the analysis again with the options and data of the JASP example file",
      jaspFileLine,
      "  set.seed(1)",
      paste0("  results <- jaspTools::runAnalysisFromJaspFile(jaspFile, ", analysisIndex, ")"),
      ""
    ))

  c(
    paste0("  # Run the R syntax of analysis ", analysisIndex, " of the JASP example file on the data of the file"),
    jaspFileLine,
    "  set.seed(1)",
    paste0("  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, ", syntax, ")"),
    ""
  )
}


makeUnitTestsFromResults <- function(results, name, dataset, options, datasets = NULL) {
  if (!is.list(results) || is.null(names(results)) || isTRUE(results$status %in% c("error", "fatalError", "validationError"))) {
    stop("Can't make unit test from results: not a results list")
  }

  tests <- getTests(results$results)
  if (length(tests) == 0) {
    stop("Could not identify any tables, HTML output, or plots to test")
  }

  output <- makeExpectations(tests, name, options, dataset, datasets)
  cat(output)
}

getTests <- function(results, analysisIndex = NULL, multipleAnalyses = !is.null(analysisIndex),
                     previous = NULL, description = "") {
  tests <- list()
  figureNumber <- 0L

  visit <- function(node, path, meta = NULL) {
    declared <- meta[["type"]]
    type <- switch(if (is.null(declared)) "" else declared,
                   table = "table", image = "plot", htmlNode = "html", reportNode = "html", NULL)

    # Results from older analyses can omit metadata. Recognise the node itself in that case.
    if (is.null(declared) && is.list(node)) {
      fields <- names(node)
      if (isResultsTable(node))
        type <- "table"
      else if (all(c("data", "width", "height") %in% fields))
        type <- "plot"
      else if (all(c("rawtext", "text") %in% fields) || all(c("html", "topHtml") %in% fields))
        type <- "html"
    }

    if (!is.null(type)) {
      if (is.null(node) || !is.list(node))
        stop("Missing ", type, " result at ", paste(path, collapse = "/"), call. = FALSE)
      if (type == "plot") {
        figureNumber <<- figureNumber + 1L
        # Keep the names of the SVG and structural references used by existing plot tests.
        title <- node[["title"]]
        if (!is.null(analysisIndex)) {
          name <- gsub("-+", "-", gsub("\\W", "-", tolower(title)))
          name <- paste0("analysis-", analysisIndex, "_figure-", figureNumber, "_", name)
        } else {
          if (!is.character(title) || length(title) != 1L || is.na(title) || !nzchar(title))
            title <- if (length(path)) as.character(path[[length(path)]]) else type
          name <- gsub("-+", "-", gsub("\\W", "-", tolower(title)))
          plots <- Filter(function(test) test$type == "plot", tests)
          used <- vapply(plots, function(test) str_standardise_snapshot_name(test$name), character(1L))
          if (!nzchar(str_standardise_snapshot_name(name)) || str_standardise_snapshot_name(name) %in% used)
            name <- duplicatePlotSnapshotName(path)
        }
      } else {
        title <- node[["title"]]
        name <- if (is.character(title) && length(title) == 1L && !is.na(title) && title != "hide me")
          snapshotNameSlug(title) else ""
        if (!nzchar(name) && length(path))
          name <- snapshotKeySlug(path[[length(path)]])
        if (!nzchar(name)) name <- type
      }
      tests[[length(tests) + 1L]] <<- list(type = type, path = path, node = node, name = name)
      return()
    }

    if (!is.list(node) || (!is.null(declared) && !declared %in% c("collection", "object")))
      return()

    children <- node
    childrenMeta <- if (is.null(declared)) node[[".meta"]] else meta[["meta"]]
    if (identical(declared, "collection")) {
      children <- node[["collection"]]
      path <- c(path, list("collection"))
    }
    if (length(childrenMeta)) {
      names(childrenMeta) <- vapply(childrenMeta, "[[", character(1L), "name")
    }
    # Retain the result-map order used to number existing plots. Older unnamed
    # collections can be indexed by position; a literal key such as "1" stays a string.
    keys <- names(children)
    for (i in seq_along(children)) {
      key <- if (!is.null(keys) && nzchar(keys[i])) keys[i] else i
      if (!identical(key, ".meta"))
        visit(children[[i]], c(path, list(key)), if (is.character(key)) childrenMeta[[key]])
    }
    for (key in setdiff(names(childrenMeta), keys))
      visit(NULL, c(path, list(key)), childrenMeta[[key]])
  }

  visit(results, list())
  for (type in c("table", "html")) {
    indices <- which(vapply(tests, function(test) test$type == type, logical(1)))
    stems <- vapply(tests[indices], "[[", "", "name")
    repeated <- duplicated(stems) | duplicated(stems, fromLast = TRUE)
    known <- previous[previous$type == type, , drop = FALSE]
    used <- known$name
    for (i in seq_along(indices)) {
      test <- tests[[indices[i]]]
      # A reviewed reference belongs to this output even when its title or a
      # neighbouring result changes. This also retains older hash-based names.
      prior <- known$name[known$description == description & known$node == resultNodeCode(test$path)]
      if (length(prior) == 1L) {
        test$name <- prior
      } else {
        stem <- stems[[i]]
        if (repeated[i]) {
          keys <- vapply(test$path, snapshotKeySlug, "")
          stem <- paste(c(stem, setdiff(keys, c("", "collection", stem))), collapse = "-")
        }
        if (multipleAnalyses) stem <- paste("analysis", analysisIndex, stem, sep = "-")
        test$name <- uniqueSnapshotName(stem, used)
      }
      used <- c(used, test$name)
      tests[[indices[i]]] <- test
    }
  }
  tests
}

# This is the established fallback for manually generated duplicate plot titles.
duplicatePlotSnapshotName <- function(path) {
  parts <- vapply(path, function(key) {
    if (is.numeric(key)) return(paste0("#", key))
    key <- enc2utf8(key)
    paste0(nchar(key, type = "bytes"), ":", key)
  }, character(1L))
  key <- paste(parts, collapse = "/")
  hash <- digest::digest(enc2utf8(key), algo = "xxhash64", serialize = FALSE)
  leaf <- if (length(path)) as.character(path[[length(path)]]) else ""
  leaf <- chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", leaf)
  leaf <- gsub("[^a-z0-9]+", "-", leaf, perl = TRUE)
  leaf <- gsub("^-|-$", "", substr(leaf, 1L, 40L))
  paste(c("analysis", "plot", leaf[nzchar(leaf)], hash), collapse = "-")
}

resultNodeCode <- function(path) {
  index <- paste(vapply(path, function(key) {
    paste0("[[", if (is.numeric(key)) key else encodeString(key, quote = '"'), "]]")
  }, character(1L)), collapse = "")
  paste0('results[["results"]]', index)
}

snapshotExpectationLines <- function(test) {
  node <- resultNodeCode(test$path)
  name <- encodeString(test$name, quote = '"')
  if (test$type == "plot")
    return(c(paste0('  plotName <- ', node, '[["data"]]'),
             '  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]',
             paste0("  jaspTools::expect_equal_plots(testPlot, ", name, ")")))

  paste0("  jaspTools::expect_snapshot_", test$type, "(", node, ", ", name, ")")
}

resultExpectationLines <- function(tests = list(), shareResults = FALSE) {
  lines <- c('  analysisFailed <- results[["status"]] %in% c("error", "fatalError", "validationError")',
             '  expect_false(analysisFailed, info = results[["results"]][["errorMessage"]])')
  if (!length(tests))
    return(lines)

  # A plot backend can skip the remainder of this test block.
  plots <- vapply(tests, function(test) test$type == "plot", logical(1))
  ordered <- c(tests[!plots], tests[plots])
  output <- unlist(lapply(ordered, snapshotExpectationLines), use.names = FALSE)
  c(lines, "", "  if (isFALSE(analysisFailed)) {",
    if (shareResults) "    shared$results <- results", paste0("  ", output), "  }")
}

makeExpectations <- function(tests, name, options, dataset, datasets = NULL) {
  preamble <- strsplit(addPreambleLines(name, options, dataset, datasets), "\n", fixed = TRUE)[[1L]]
  generatedResultTestBlock(tests, name, paste(name, "results match"), c(paste0("  ", preamble), ""))
}

generatedResultTestBlock <- function(tests, name, description, preamble) {
  opening <- paste0("test_that(", encodeString(description, quote = '"'), ", {")
  plots <- which(vapply(tests, function(test) test$type == "plot", logical(1)))
  laterPlots <- plots[-1L]
  # Keep the status check in the first plot block so plot-only runs also report failed analyses.
  shareResults <- length(laterPlots) > 0L
  firstTests <- if (shareResults) tests[-laterPlots] else tests
  lines <- c(opening, preamble, resultExpectationLines(firstTests, shareResults), "})")
  if (!shareResults) return(paste(lines, collapse = "\n"))

  lines <- c("shared <- new.env(parent = emptyenv())", "", lines, "",
             "results <- shared$results", "if (!is.null(results)) {")
  for (i in laterPlots) {
    plot <- tests[[i]]
    desc <- encodeString(paste(name, "plot", plot$name, "matches"), quote = '"')
    lines <- c(lines, paste0("  test_that(", desc, ", {"), paste0("  ", snapshotExpectationLines(plot)), "  })")
  }
  lines <- c(lines, "}")
  paste(c("local({", ifelse(nzchar(lines), paste0("  ", lines), ""), "})"), collapse = "\n")
}

addPreambleLines <- function(name, options, dataset, datasets = NULL) {
  literal <- function(x) paste(deparse(x, backtick = TRUE, control = c("keepNA", "keepInteger", "niceNames",
                                                                      "showAttributes", "digits17")), collapse = "\n")
  # runAnalysis has already resolved which options the caller set, including explicitly set defaults.
  optionsLine <- if (length(options)) paste0("options <- ", literal(options)) else
    paste0("options <- analysisOptions(", literal(name), ")")
  # data.table's internal pointer cannot be reconstructed from printed R code.
  replayDataset <- function(x) if (data.table::is.data.table(x)) as.data.frame(x) else x
  dataArg <- if (is.null(datasets)) "dataset" else "datasets"
  data <- if (is.null(datasets)) replayDataset(dataset) else lapply(datasets, replayDataset)
  dataLine <- paste0(dataArg, " <- ", literal(data))
  run <- sprintf("results <- runAnalysis(%s, %s = %s, options = options)", literal(name), dataArg, dataArg)
  paste(optionsLine, dataLine, "set.seed(1)", run, sep = "\n")
}
