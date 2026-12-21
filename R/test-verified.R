#' Create a verified test from independent reference values
#'
#' Writes `tests/testthat/test-verified-<name>.R` in a module: a test that
#' runs an analysis and compares cells of its tables with reference values
#' obtained elsewhere (R, SPSS, SAS, Minitab, a textbook), with
#' [expect_reference_values()]. Unlike the tests of [makeTestsFromExamples()],
#' which record what the analysis gives now, such a test shows that the
#' results are right.
#'
#' The analysis is run first, exactly as the test will run it. No file is
#' written when a value is not found or differs from its reference.
#'
#' There are two ways to say what to run:
#' * `analysis`, `dataset` and `options`: the test sets the options that differ
#'   from the defaults of the analysis and calls [runAnalysis()]. A data frame
#'   or csv file is stored next to the test as `<name>.csv`.
#' * `jaspFile`: the test runs an analysis of a .jasp file with the data and
#'   options saved in it, with [runAnalysisFromJaspFile()]. The file is copied
#'   to `tests/testthat/jaspfiles/verified/`.
#'
#' A test of the first kind names its options, so it must be made again (or
#' edited) when the module renames or restructures one of them; an option the
#' module adds later gets its default. A test from a .jasp file keeps running
#' then: the form of the analysis upgrades the saved options from the module
#' version that saved the file.
#'
#' @param analysis Name of the analysis, as in [runAnalysis()]. With
#'   `jaspFile`: which analysis of the file, its position or its name
#'   (default: the first).
#' @param dataset A data frame, the path to a csv file, the name of a dataset
#'   that comes with JASP (such as `"debug.csv"`; no copy is stored), or `NULL`
#'   for an analysis without data.
#' @param options The options of the analysis: those of [analysisOptions()]
#'   with the options of this test set, or a complete named list such as the
#'   options of a .jasp file.
#' @param values The reference values, as in [expect_reference_values()].
#' @param name Name of the test, used in the file names. Default: the name of
#'   the .jasp file, or else of the analysis.
#' @param module.dir Path to the module (or to any folder that should get the
#'   `tests/testthat` files). Default: the working directory.
#' @param tolerance Numerical tolerance, as in [expect_reference_values()].
#' @param reference Optional text saying where the reference values come from
#'   (a citation or URL). It becomes a comment in the test.
#' @param title Optional text for the title of the test. Default: `name`.
#' @param seed The seed set before the analysis runs.
#' @param overwrite If `FALSE` (default), an existing test with this name, or
#'   a different data or .jasp file under its name, is an error.
#' @param jaspFile Path to a .jasp file with the analysis, in place of
#'   `dataset` and `options`.
#'
#' @details A csv file is read by [runAnalysis()] with the defaults of
#' [utils::read.csv()]: `.` and `nan` stay text and an empty cell in a text
#' column is an empty level, where JASP reads missing values. The function
#' warns about such columns.
#'
#' @return The paths of the test file and of the data or .jasp file it stored,
#'   invisibly.
#' @seealso [expect_reference_values()], [tableValue()]
#' @examples
#' \dontrun{
#' options <- analysisOptions("TTestOneSample")
#' options$dependent <- "V1"
#' options$testValue <- 3
#'
#' makeVerifiedTest("TTestOneSample", "OSTT.csv", options, name = "ostt",
#'   reference = "https://jasp-stats.github.io/jasp-verification-project/t-tests.html",
#'   values = list(
#'     list(name = "t",  table = "ttest", row = list(v = "V1"), col = "t",  ref = 20, sources = c("R", "SPSS")),
#'     list(name = "df", table = "ttest", row = list(v = "V1"), col = "df", ref = 99)
#'   ))
#'
#' # From a .jasp file: keeps running when the module renames an option
#' makeVerifiedTest(jaspFile = "OSTT.jasp", values = data.frame(table = "ttest", col = "t", ref = 20))
#' }
#' @export
makeVerifiedTest <- function(analysis, dataset = NULL, options = NULL, values, name, module.dir,
                             tolerance = 1e-6, reference = NULL, title = name, seed = 1,
                             overwrite = FALSE, jaspFile = NULL) {
  values <- referenceValues(values)
  if (!is.numeric(tolerance) || length(tolerance) != 1L || is.na(tolerance) || tolerance < 0)
    stop("`tolerance` must be a single number that is not negative.", call. = FALSE)
  if (!is.numeric(seed) || length(seed) != 1L || is.na(seed))
    stop("`seed` must be a single number.", call. = FALSE)

  fromJaspFile <- !is.null(jaspFile)
  if (fromJaspFile) {
    if (!is.null(dataset) || !is.null(options))
      stop("Give either `jaspFile` or `dataset` and `options`: a .jasp file holds its own data and options.",
           call. = FALSE)
    if (!isSingleString(jaspFile) || !grepl("[.]jasp$", jaspFile, ignore.case = TRUE) ||
        !file.exists(jaspFile) || dir.exists(jaspFile))
      stop("JASP file not found: ", paste(format(jaspFile), collapse = " "), call. = FALSE)
    if (missing(analysis)) analysis <- 1L
    if (missing(name)) name <- tools::file_path_sans_ext(basename(jaspFile))
  } else {
    if (missing(analysis) || !isSingleString(analysis))
      stop("`analysis` must be the name of an analysis.", call. = FALSE)
    if (!is.list(options) || is.null(names(options)))
      stop("`options` must be a named list (see `analysisOptions()`).", call. = FALSE)
    if (missing(name)) name <- analysis
  }
  checkVerifiedTestName(name)
  force(title)

  if (missing(module.dir)) {
    module.dir <- getwd()
    cli::cli_inform("Using working directory as module: {.path {module.dir}}")
  }
  if (!dir.exists(module.dir))
    cli::cli_abort("Module directory does not exist: {.path {module.dir}}")

  testDir  <- file.path(module.dir, "tests", "testthat")
  testFile <- file.path(testDir, paste0("test-verified-", name, ".R"))
  if (file.exists(testFile) && !overwrite)
    stop("The verified test ", testFile, " already exists. Use overwrite = TRUE to replace it.", call. = FALSE)

  stage <- tempfile("jaspTools-verified-")
  dir.create(stage)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  # What the test runs: `run` gives the results here, `lines` is the same run as code of the test
  if (fromJaspFile) {
    fixture <- file.path(testDir, "jaspfiles", "verified", basename(jaspFile))
    staged  <- jaspFile
    records <- jaspFileAnalysisRecords(jaspFile)
    analysisName <- selectJaspFileAnalysis(records, analysis)$name
    index   <- if (is.character(analysis)) match(analysis, vapply(records, function(record)
      if (is.null(record$name)) NA_character_ else record$name, "")) else as.integer(analysis)
    run <- function() runAnalysisFromJaspFile(jaspFile, index, view = FALSE, quiet = TRUE)
    lines <- c(
      "  # Run the analysis again with the options and data of the JASP file",
      paste0("  jaspFile <- jaspTools::examplePath(", rString(basename(jaspFile)), ", source = \"verified\")"),
      paste0("  set.seed(", rLiteral(seed), ")"),
      paste0("  results <- jaspTools::runAnalysisFromJaspFile(jaspFile, ", index, ")"))
  } else {
    analysisName <- analysis
    data <- stageVerifiedDataset(dataset, paste0(name, ".csv"), stage)
    fixture <- if (!is.null(data$staged)) file.path(testDir, basename(data$staged))
    staged  <- data$staged
    set <- verifiedTestOptions(analysis, options)
    run <- function() {
      testOptions <- analysisOptions(analysis)
      for (option in names(set))
        testOptions[[option]] <- set[[option]]
      runAnalysis(analysis, if (is.null(staged)) data$argument else staged, testOptions, view = FALSE, quiet = TRUE)
    }
    lines <- c(
      paste0("  options <- jaspTools::analysisOptions(", rString(analysis), ")"),
      optionLines(set),
      "",
      paste0("  set.seed(", rLiteral(seed), ")"),
      paste0("  results <- jaspTools::runAnalysis(", rString(analysis), ", ", rLiteral(data$argument), ", options)"))
  }

  if (!is.null(fixture) && !overwrite) {
    existing <- snapshotFileHash(fixture)
    if (!is.null(existing) && !identical(existing, snapshotFileHash(staged)))
      stop("A different file already exists at ", fixture, ". Use overwrite = TRUE to replace it, or another `name`.",
           call. = FALSE)
  }

  # The test must pass as it is written
  cli::cli_inform("Running analysis {.val {analysisName}}")
  set.seed(seed)
  results <- run()
  if (isTRUE(results[["status"]] %in% c("error", "fatalError", "validationError")))
    stop("No test was written: the analysis failed: ",
         paste(c(results[["status"]], results[["results"]][["errorMessage"]]), collapse = ": "), call. = FALSE)
  checks <- checkReferenceValues(results, values, tolerance)
  failed <- Filter(function(check) !check$ok, checks)
  if (length(failed))
    stop("No test was written: ", length(failed), " of ", length(checks),
         " reference value(s) do not match the results.\n",
         paste0("  ", vapply(failed, "[[", "", "message"), collapse = "\n"), call. = FALSE)

  content <- verifiedTestContent(analysisName, title, reference, lines, values, tolerance)

  if (!is.null(fixture)) {
    dir.create(dirname(fixture), recursive = TRUE, showWarnings = FALSE)
    if (normalizePath(staged, winslash = "/") != normalizePath(fixture, winslash = "/", mustWork = FALSE) &&
        !file.copy(staged, fixture, overwrite = TRUE, copy.mode = FALSE))
      stop("Could not write ", fixture, call. = FALSE)
  }
  dir.create(testDir, recursive = TRUE, showWarnings = FALSE)
  con <- file(testFile, open = "wb", encoding = "UTF-8")
  on.exit(close(con), add = TRUE, after = FALSE)
  writeLines(enc2utf8(content), con, useBytes = TRUE)

  cli::cli_alert_success("Created: {.file {testFile}} ({length(values)} reference value{?s})")
  invisible(c(testFile, fixture))
}

# ---- the name and the data ------------------------------------------------------

# The name is part of file names in repositories that are also checked out on Windows.
checkVerifiedTestName <- function(name) {
  if (!isSingleString(name) || grepl("[/\\\\:*?\"<>|]", name) || grepl("^[ .]|[ .]$", name))
    stop("`name` must be a single name that can be part of a file name: without / \\ : * ? \" < > | and ",
         "without a space or dot at its start or end.", call. = FALSE)
}

jaspFileAnalysisRecords <- function(jaspFile) jaspSyntax::readAnalysisResultsFromJaspFile(jaspFile)

# list(argument, staged): the dataset argument of runAnalysis() in the test, and the csv file to store next to the
# test (NULL when the test needs none).
stageVerifiedDataset <- function(dataset, csvName, stage) {
  if (is.null(dataset))
    return(list(argument = NULL, staged = NULL))

  staged <- file.path(stage, csvName)
  if (is.matrix(dataset) || is.data.frame(dataset)) {
    utils::write.csv(as.data.frame(dataset), staged, row.names = FALSE, fileEncoding = "UTF-8")
    return(list(argument = csvName, staged = staged))
  }
  if (!isSingleString(dataset))
    stop("`dataset` must be a data frame, the path to a csv file or the name of a JASP dataset.", call. = FALSE)

  if (file.exists(dataset) && !dir.exists(dataset)) {
    if (!grepl("[.]csv$", dataset))
      stop("The dataset file must be a .csv file: ", dataset, call. = FALSE)
    file.copy(dataset, staged, copy.mode = FALSE)
    differ <- csvColumnsReadDifferently(staged)
    if (length(differ))
      cli::cli_warn(c(
        "jaspTools reads {length(differ)} column{?s} of the data differently from JASP: {.val {differ}}.",
        "i" = "{.val .}, {.val nan} or empty text cells are missing values in JASP. If the test uses these columns, write missing values as {.val NA}."))
    return(list(argument = csvName, staged = staged))
  }

  # A dataset that comes with JASP is found by its name
  if (grepl("[/\\\\]", dataset))
    stop("Dataset file not found: ", dataset, call. = FALSE)
  list(argument = dataset, staged = NULL)
}

# The columns of a csv file that utils::read.csv() reads differently from JASP: "." and "nan" stay text (JASP:
# missing) and an empty cell in a text column is a "" level instead of a missing value.
csvColumnsReadDifferently <- function(path) {
  data <- tryCatch(
    utils::read.csv(path, header = TRUE, check.names = FALSE, colClasses = "character", na.strings = character(0),
                    fileEncoding = "UTF-8-BOM"),
    error = function(e) NULL)
  if (is.null(data) || !nrow(data))
    return(character(0))

  isNumber <- function(x) !is.na(suppressWarnings(as.numeric(x)))
  differs <- vapply(data, function(cells) {
    texty <- any(!cells %in% c("", "NA", ".", "nan") & !isNumber(cells))
    any(cells %in% c(".", "nan")) || (texty && any(cells == ""))
  }, logical(1L))
  columns <- names(data)[differs]
  columns[!nzchar(columns)] <- paste("column", which(differs))[!nzchar(columns)]
  columns
}

# ---- the options ------------------------------------------------------------------

# The options the test sets on analysisOptions(analysis). Options from analysisOptions() remember which were set;
# of a complete list (a .jasp file, a json string) those that differ from the defaults of the form.
verifiedTestOptions <- function(analysis, options) {
  if (inherits(options, "jaspFormOptions"))
    return(formOptionsAsList(options))

  defaults <- formOptionsAsList(analysisOptions(analysis), onlySet = FALSE)
  options <- options[names(options) != ".meta" & nzchar(names(options)) & !vapply(options, is.null, logical(1L))]
  attributes(options) <- list(names = names(options))
  # The defaults leave out empty lists, and hold whole numbers as integers where a file holds 320.0
  same <- function(default, option) {
    identical(default, option) || (is.null(default) && is.list(option) && length(option) == 0L) ||
      (is.numeric(default) && is.numeric(option) && is.null(names(default)) && is.null(names(option)) &&
         length(default) == length(option) && !anyNA(default) && !anyNA(option) && all(default == option))
  }
  options[!vapply(names(options), function(option) same(defaults[[option]], options[[option]]), logical(1L))]
}

optionLines <- function(options) {
  vapply(names(options), function(option) {
    target <- if (make.names(option) == option) paste0("options$", option) else paste0("options[[", rString(option), "]]")
    paste0("  ", target, " <- ", rLiteral(options[[option]]))
  }, character(1L), USE.NAMES = FALSE)
}

# R code for a value, on one line. Numbers are written with 15 significant digits when that gives the same number
# back (0.95, not 0.94999999999999996), else with 17.
rLiteral <- function(x) {
  code <- function(control) paste(deparse(x, width.cutoff = 500L, backtick = TRUE, control = control), collapse = " ")
  short <- code(c("keepNA", "keepInteger", "niceNames", "showAttributes"))
  same <- tryCatch(identical(eval(parse(text = short, keep.source = FALSE), baseenv()), x), error = function(e) FALSE)
  if (same) short else code(c("keepNA", "keepInteger", "niceNames", "showAttributes", "digits17"))
}

rString <- function(x) encodeString(enc2utf8(x), quote = '"')

# ---- the test file ------------------------------------------------------------------

verifiedTestMarker <- "# This verified test was generated by jaspTools::makeVerifiedTest()."

verifiedTestContent <- function(analysisName, title, reference, runLines, values, tolerance) {
  oneLine <- function(x) gsub("[[:space:]]+", " ", paste(x, collapse = " "))
  valueLines <- vapply(values, function(value) {
    fields <- c(name = rString(value$name), table = rString(value$table),
                if (length(value$row)) c(row = rLiteral(value$row)),
                col = rString(value$col), ref = rLiteral(value$ref),
                if (length(value$sources)) c(sources = rLiteral(value$sources)),
                if (!is.null(value$tolerance)) c(tolerance = rLiteral(value$tolerance)))
    paste0("    list(", paste(names(fields), fields, sep = " = ", collapse = ", "), ")")
  }, character(1L))
  valueLines[-length(valueLines)] <- paste0(valueLines[-length(valueLines)], ",")

  description <- paste0(analysisName, " matches independent reference values",
                        if (isSingleString(title)) paste0(" (", oneLine(title), ")"))
  paste(c(
    verifiedTestMarker,
    "# It compares the results of the analysis with reference values obtained elsewhere.",
    if (length(reference) && any(nzchar(reference))) paste("# Reference:", oneLine(reference)),
    "",
    paste0("test_that(", rString(description), ", {"),
    runLines,
    "",
    paste0("  jaspTools::expect_reference_values(results, tolerance = ", rLiteral(tolerance), ", values = list("),
    valueLines,
    "  ))",
    "})"
  ), collapse = "\n")
}
