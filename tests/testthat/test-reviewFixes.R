context("run helpers, .jasp file selection and test lookup")

test_that("a quiet run keeps the warnings of the option parse and hides the others", {
  # The option parse of jaspSyntax, as jaspBase::runWrappedAnalysis calls it
  loadQmlAndParseOptions <- function() warning("unknown option: `foo`")
  analysis <- function() {
    loadQmlAndParseOptions()
    warning("a warning of the analysis")
    cat("output of the analysis\n")
    "done"
  }

  seen <- character(0)
  result <- withCallingHandlers(
    runQuietly(analysis, list(), quiet = TRUE),
    warning = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_identical(result, "done")
  expect_identical(seen, "unknown option: `foo`")
})

test_that("whileParsingOptions recognises the option parse of jaspSyntax, also called with ::", {
  expect_true(whileParsingOptions(list(quote(f()), quote(jaspSyntax::loadQmlAndParseOptions(a, b)))))
  expect_true(whileParsingOptions(list(quote(loadQmlAndParseOptionsStatus(a)))))
  expect_false(whileParsingOptions(list(quote(f()), quote(jaspBase::runWrappedAnalysis(a)))))
  expect_false(whileParsingOptions(list(quote((function() 1)()))))
})

test_that("runAnalysis runs through runWrappedAnalysis from jaspBase 0.20.6 on, and as before with an older one", {
  expect_true(jaspBaseRunsWrappedAnalyses(package_version("0.20.6")))
  expect_true(jaspBaseRunsWrappedAnalyses(package_version("0.21.0")))
  expect_false(jaspBaseRunsWrappedAnalyses(package_version("0.20.5")))
  expect_false(jaspBaseRunsWrappedAnalyses(package_version("0.20.4")))

  # runAnalysisFromJaspFile() has no other way to run
  expect_invisible(checkJaspBaseVersion("runAnalysisFromJaspFile()", package_version("0.20.6")))
  expect_error(checkJaspBaseVersion("runAnalysisFromJaspFile()", package_version("0.20.4")),
               "runAnalysisFromJaspFile\\(\\) needs jaspBase 0.20.6 or later \\(installed: 0.20.4\\)")
})

test_that("a generated test runs the R syntax of the analysis, or the analysis of the file without R wrapper", {
  syntax <- 'jaspTTests::TTestOneSample(\n          data = NULL,\n          version = "0.96.5",\n          dependent = ~ Weight)'

  lines <- runFromJaspFileLines("library", "Weight Gain.jasp", 2, syntax)
  expect_identical(lines[[2]], '  jaspFile <- libraryExamplePath("Weight Gain.jasp")')
  expect_identical(lines[[4]], paste0("  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, ", syntax, ")"))
  expect_length(parse(text = lines), 3L)

  lines <- runFromJaspFileLines("other", "Weight Gain.jasp", 2)
  expect_identical(lines[[2]], '  jaspFile <- testthat::test_path("jaspfiles", "other", "Weight Gain.jasp")')
  expect_identical(lines[[4]], "  results <- jaspTools::runAnalysisFromJaspFile(jaspFile, 2)")
})

test_that("generated library tests look for examples in inst/examples of the checkout, then in the installed module", {
  modulePath <- withr::local_tempdir()
  testDir <- file.path(modulePath, "tests", "testthat")
  dir.create(testDir, recursive = TRUE)
  withr::local_dir(testDir)

  filename <- "Weight Gain.jasp"
  installedExample <- file.path(modulePath, "installed", "examples", filename)
  generated <- new.env(parent = baseenv())
  generated$context <- identity
  generated$system.file <- function(..., package, mustWork) {
    expect_identical(c(...), c("examples", filename))
    expect_identical(package, "jaspTTests")
    expect_true(mustWork)
    installedExample
  }
  text <- generateExampleTestFileContent("Weight Gain", "library", list(), "jaspTTests")
  eval(parse(text = text), generated)
  expect_identical(generated$libraryExamplePath(filename), installedExample)

  # Only inst/examples/ of the checkout counts: the old locations are not looked at
  for (oldLocation in c("tests/testthat/jaspfiles/library", "examples")) {
    dir.create(file.path(modulePath, oldLocation), recursive = TRUE)
    file.create(file.path(modulePath, oldLocation, filename))
  }
  expect_identical(generated$libraryExamplePath(filename), installedExample)

  checkoutExample <- file.path(modulePath, "inst", "examples", filename)
  dir.create(dirname(checkoutExample), recursive = TRUE)
  file.create(checkoutExample)
  expect_identical(normalizePath(generated$libraryExamplePath(filename)), normalizePath(checkoutExample))
})

test_that("runAnalysisSyntax refuses what is not a call of an R wrapper", {
  skip_if_not_installed("jaspBase")
  skip_if_not(jaspTools:::.isSetupComplete(), "jaspTools is not configured")
  expect_error(runAnalysisSyntax(1 + 1, view = FALSE, quiet = TRUE), "must be a call of the R wrapper of an analysis")
})

test_that("the QML files of a source module count for its reinstall", {
  modulePath <- tempfile("jaspToolsModule")
  dir.create(file.path(modulePath, "inst", "qml", "common"), recursive = TRUE)
  dir.create(file.path(modulePath, "R"))
  on.exit(unlink(modulePath, recursive = TRUE))
  for (file in c("DESCRIPTION", "NAMESPACE", "R/analysis.R", "inst/Description.qml", "inst/qml/Analysis.qml",
                 "inst/qml/common/Shared.qml", "inst/qml/notes.txt"))
    writeLines("x", file.path(modulePath, file))

  files <- sub(paste0(modulePath, "/"), "", moduleSourceFiles(modulePath), fixed = TRUE)
  expect_setequal(files, c("DESCRIPTION", "NAMESPACE", "R/analysis.R", "inst/Description.qml", "inst/qml/Analysis.qml",
                           "inst/qml/common/Shared.qml"))
})

test_that("an analysis of a .jasp file is selected by position or name, and NA is refused", {
  records <- list(list(name = "Anova"), list(name = NULL), list(name = "Ancova"))

  expect_identical(selectJaspFileAnalysis(records, 3)$name, "Ancova")
  expect_identical(selectJaspFileAnalysis(records, "Ancova")$name, "Ancova")
  expect_error(selectJaspFileAnalysis(records, NA_real_), "must be the name of an analysis")
  expect_error(selectJaspFileAnalysis(records, NA_character_), "must be the name of an analysis")
  expect_error(selectJaspFileAnalysis(records, c(1, 2)), "must be the name of an analysis")
  expect_error(selectJaspFileAnalysis(records, "Ttest"), "has no analysis `Ttest`")
  expect_error(selectJaspFileAnalysis(records, 4), "position from 1 to 3")
})

test_that("expect_equal_jasp_file fails when the file saved no table for the analysis", {
  local_mocked_bindings(
    readAnalysisResultsFromJaspFile = function(jaspFilePath) list(Anova = list(name = "Anova", status = "running", results = NULL)),
    .package = "jaspSyntax"
  )

  expect_failure(
    expect_equal_jasp_file(list(status = "fatalError", results = list(errorMessage = "boom")), "saved.jasp"),
    "nothing to compare"
  )
})

test_that("the mismatch warning of the generator shows braces instead of reading them as cli code", {
  expect_warning(
    warnJaspFileMismatches(2, "Anova", "file.jasp", c("Table `a` is missing", "error in function(x) { stop(x) }")),
    "function\\(x\\) \\{ stop\\(x\\) \\}"
  )
})

test_that("the generated example tests are found by the name of their analysis", {
  modulePath <- tempfile("jaspToolsModule")
  testsDir   <- file.path(modulePath, "tests", "testthat")
  dir.create(testsDir, recursive = TRUE)
  on.exit(unlink(modulePath, recursive = TRUE))

  writeLines(c('test_that("Descriptives results match", {',
               '  results <- jaspTools::runAnalysisFromJaspFile(jaspFile, 1)', '})'),
             file.path(testsDir, "test-library-Exam Scores.R"))
  writeLines(c('test_that("Descriptives (analysis 2) runs without error", {',
               '  results <- jaspTools::runAnalysisFromJaspFile(jaspFile, 2)', '})'),
             file.path(testsDir, "test-other-Big Five.R"))
  writeLines(c('test_that("DescriptivesExtra results match", {', '})'),
             file.path(testsDir, "test-other-Extra.R"))
  writeLines(c('results <- jaspTools::runAnalysis("Descriptives", "debug.csv", options)'),
             file.path(testsDir, "test-verified-Old.R"))

  expect_setequal(getTestFilesMatchingName("Descriptives", modulePath),
                  c("test-library-Exam Scores.R", "test-other-Big Five.R", "test-verified-Old.R"))
})

test_that("tests written for encodeOptionsAndDataset() still run", {
  options <- list(variables = list(value = "contNormal", types = "scale"))
  dataset <- data.frame(contNormal = c(1.5, 2.5))

  encoded <- encodeOptionsAndDataset(options, dataset)
  expect_identical(encoded$options, options)
  expect_identical(encoded$dataset, dataset)
  expect_identical(encodeOptionsAndDataset(options, "debug.csv", forceEncode = "variables")$dataset, "debug.csv")

  expect_true("encodedDataset" %in% names(formals(runAnalysis)))
})

test_that("the results json is read from what runWrappedAnalysis gives, with any jaspBase", {
  # jaspBase 0.20.8 and later: the results as R objects, with the json in attribute "json"
  rObjects <- structure(list(table = data.frame(x = 1)), json = '{"results":{}}',
                        class = c("jaspContainerWrapper", "jaspWrapper"))
  expect_true(isWrappedAnalysisResult(rObjects))
  expect_identical(getJsonResultsFromJaspResults(rObjects), '{"results":{}}')

  # an older jaspBase: jaspResults itself
  jaspResults <- structure(list(), class = c("jaspResultsR", "R6"))
  expect_true(isWrappedAnalysisResult(jaspResults))

  expect_false(isWrappedAnalysisResult(list(table = data.frame(x = 1))))
  expect_false(isWrappedAnalysisResult("done"))
})
