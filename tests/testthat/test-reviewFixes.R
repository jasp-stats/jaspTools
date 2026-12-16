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
  expect_identical(lines[[2]], '  jaspFile <- jaspTools::examplePath("Weight Gain.jasp", source = "library")')
  expect_identical(lines[[4]], paste0("  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, ", syntax, ")"))
  expect_length(parse(text = lines), 3L)

  lines <- runFromJaspFileLines("other", "Weight Gain.jasp", 2)
  expect_identical(lines[[2]], '  jaspFile <- jaspTools::examplePath("Weight Gain.jasp", source = "other")')
  expect_identical(lines[[4]], "  results <- jaspTools::runAnalysisFromJaspFile(jaspFile, 2)")
})

test_that("generated tests share one resolver for both ways of running an analysis", {
  lines <- runFromJaspFileLines("library", "Weight Gain.jasp", 1)
  code <- generateExampleTestFileContent("Weight Gain", "library", list(lines))
  expect_match(code, 'jaspTools::examplePath("Weight Gain.jasp", source = "library")', fixed = TRUE)
  expect_false(grepl("function\\(|system.file\\(", code))
  expect_identical(runFromJaspFileLines("verified", "Weight Gain.jasp", 1)[[2]],
                   '  jaspFile <- jaspTools::examplePath("Weight Gain.jasp", source = "verified")')
})

test_that("the checkout and installed module each use their own Data Library", {
  withr::local_envvar(TESTTHAT_PKG = "")
  filename <- "Weight Gain.jasp"
  for (installed in c(FALSE, TRUE)) {
    module <- withr::local_tempdir()
    testDir <- file.path(module, "tests", "testthat")
    dir.create(testDir, recursive = TRUE)
    if (installed) {
      dir.create(file.path(module, "Meta"))
      dir.create(file.path(module, "qml"))
      file.create(file.path(module, "Meta", "package.rds"))
      examples <- file.path(module, "examples")
      other <- file.path(module, "inst", "examples")
      file.create(file.path(module, "Description.qml"))
    } else {
      dir.create(file.path(module, "inst"))
      examples <- file.path(module, "inst", "examples")
      other <- file.path(module, "examples")
      file.create(file.path(module, "inst", "Description.qml"))
    }
    file.create(file.path(module, c("NAMESPACE", "DESCRIPTION")))
    dir.create(other, recursive = TRUE)
    file.create(file.path(other, filename))
    withr::local_dir(module)
    expect_error(examplePath(filename, source = "library"), "not found in source 'library'")
    dir.create(examples)
    file.create(file.path(examples, filename))
    expected <- normalizePath(file.path(examples, filename))
    expect_identical(normalizePath(examplePath(filename, source = "library")), expected)
    withr::with_dir(testDir, {
      for (src in c("verified", "other")) {
        dir.create(file.path("jaspfiles", src), recursive = TRUE)
        writeLines(src, file.path("jaspfiles", src, filename))
      }
      for (src in exampleSources) {
        line <- runFromJaspFileLines(src, filename, 1)[[2]]
        eval(parse(text = line))
        expect_identical(normalizePath(jaspFile), normalizePath(file.path(exampleSourceDir(src, module), filename)))
      }
      expect_identical(readLines(examplePath(filename, source = "verified")), "verified")
      expect_identical(readLines(examplePath(filename, source = "other")), "other")
      withr::with_envvar(c(TESTTHAT = "false"), {
        expect_identical(readLines(examplePath(filename, source = "verified")), "verified")
        expect_identical(readLines(examplePath(filename, source = "other")), "other")
      })
      file.create(file.path("jaspfiles", "other", "only.jasp"))
      expect_error(examplePath("only.jasp", source = "verified"), "not found in source 'verified'")
    })
    withr::with_envvar(c(TESTTHAT = "false"), {
      for (src in exampleSources)
        expect_identical(normalizePath(examplePath(filename, src)), normalizePath(file.path(exampleSourceDir(src, module), filename)))
    })
  }
})

test_that("a development package resolves examples from the root loaded by pkgload", {
  module <- withr::local_tempdir()
  dir.create(file.path(module, "inst", "examples"), recursive = TRUE)
  dir.create(file.path(module, "R"))
  file.create(file.path(module, c("NAMESPACE", "inst/Description.qml")))
  writeLines(c("Package: jaspToolsPathProbe", "Version: 1.0", "Title: Example", "Description: Example.", "License: MIT"),
             file.path(module, "DESCRIPTION"))
  writeLines("checkout", file.path(module, "inst", "examples", "same.jasp"))
  pkgload::load_all(module, attach = FALSE, quiet = TRUE)
  withr::defer(pkgload::unload("jaspToolsPathProbe", quiet = TRUE))
  withr::local_envvar(TESTTHAT_PKG = "jaspToolsPathProbe")
  expect_identical(readLines(examplePath("same.jasp", source = "library")), "checkout")
})

test_that("a detached test uses its own package even inside another module", {
  module <- withr::local_tempdir()
  dir.create(file.path(module, "inst", "examples"), recursive = TRUE)
  file.create(file.path(module, c("NAMESPACE", "DESCRIPTION", "inst/Description.qml")))
  writeLines("wrong", file.path(module, "inst", "examples", "same.jasp"))
  detached <- file.path(module, "probe.Rcheck", "tests", "testthat")
  dir.create(detached, recursive = TRUE)
  withr::local_dir(module)
  expect_identical(getValidModuleRoot("probe.Rcheck/tests/testthat"), normalizePath(getwd(), winslash = "/"))
  withr::local_dir(detached)
  withr::local_envvar(TESTTHAT_PKG = "probe")
  lib <- withr::local_tempdir()
  installed <- file.path(lib, "probe")
  dir.create(file.path(installed, "Meta"), recursive = TRUE)
  saveRDS(list(DESCRIPTION = c(Package = "probe", Version = "1.0")), file.path(installed, "Meta", "package.rds"))
  writeLines(c("Package: probe", "Version: 1.0"), file.path(installed, "DESCRIPTION"))
  dir.create(file.path(installed, "examples"))
  writeLines("right", file.path(installed, "examples", "same.jasp"))
  withr::local_libpaths(lib, action = "prefix")
  expect_identical(readLines(examplePath("same.jasp", source = "library")), "right")
  for (src in c("verified", "other")) {
    dir.create(file.path("jaspfiles", src), recursive = TRUE)
    writeLines(src, file.path("jaspfiles", src, "same.jasp"))
    expect_identical(readLines(examplePath("same.jasp", src)), src)
  }
  withr::local_envvar(TESTTHAT_PKG = "jaspToolsMissingModule")
  expect_error(examplePath("same.jasp", "library"), "Cannot locate the package under test: jaspToolsMissingModule")
})

test_that("example names and sources are explicit and cannot change directories", {
  expect_error(examplePath("x.jasp"), "Specify one")
  expect_error(examplePath("x.jasp", c("verified", "other")), "Specify one")
  for (source in list("lib", "Verified", "../other", NA_character_, 1))
    expect_error(examplePath("x.jasp", source), "exact example source")
  for (name in list("", NA_character_, "..", "../x.jasp", "a\\x.jasp", c("a", "b")))
    expect_error(examplePath(name, "library"), "without a directory")
  expect_error(makeTestsFromExamples(source = c("verified", "oops")), "exact example source")
})

test_that("a batch cannot collapse two examples into a single sanitized test", {
  module <- withr::local_tempdir()
  files <- c("A B.jasp", "A-B.jasp")
  expect_error(.processJaspFiles(files, module, "other", sanitize = TRUE, overwrite = TRUE,
                                 copyToJaspfiles = FALSE, pkgAnalyses = NULL),
               "A B.jasp, A-B.jasp generate conflicting test names: test-other-A-B.R", fixed = TRUE)
  expect_error(.processJaspFiles(c("A B.jasp", "a-b.jasp"), module, "other", TRUE, TRUE, FALSE, NULL),
               "test-other-A-B.R, test-other-a-b.R", fixed = TRUE)
  expect_length(list.files(module), 0L)
  expect_identical(exampleTestFilename(c("A B", "A-B"), "other", FALSE),
                   c("test-other-A B.R", "test-other-A-B.R"))
})

test_that("a single import cannot collide with an existing fixture after sanitization", {
  module <- withr::local_tempdir()
  dir <- exampleSourceDir("other", module)
  dir.create(dir, recursive = TRUE)
  writeLines("original", file.path(dir, "A B.jasp"))
  testFile <- file.path(module, "tests", "testthat", "test-other-A-B.R")
  writeLines("original test", testFile)
  for (overwrite in c(FALSE, TRUE)) {
    expect_error(.processJaspFiles("A-B.jasp", module, "other", sanitize = TRUE, overwrite = overwrite,
                                   copyToJaspfiles = TRUE, pkgAnalyses = NULL),
                 "A-B.jasp, A B.jasp generate conflicting test names", fixed = TRUE)
  }
  expect_identical(list.files(dir), "A B.jasp")
  expect_identical(readLines(testFile), "original test")
})

test_that("changing sanitize between imports cannot reuse another example's test", {
  module <- withr::local_tempdir()
  fixtures <- exampleSourceDir("other", module)
  dir.create(fixtures, recursive = TRUE)
  writeLines("original", file.path(fixtures, "A B.jasp"))
  testFile <- file.path(module, "tests", "testthat", exampleTestFilename("A B", "other", TRUE))
  block <- runFromJaspFileLines("other", "A B.jasp", 1)
  writeLines(generateExampleTestFileContent("A B", "other", list(block)), testFile)
  original <- readLines(testFile)
  incoming <- file.path(module, "A-B.jasp")
  writeLines("new", incoming)

  for (overwrite in c(FALSE, TRUE)) {
    expect_error(.processJaspFiles(incoming, module, "other", sanitize = FALSE, overwrite = overwrite,
                                   copyToJaspfiles = TRUE, pkgAnalyses = NULL),
                 "test-other-A-B.R already belongs to A B.jasp", fixed = TRUE)
    expect_identical(list.files(fixtures), "A B.jasp")
    expect_identical(readLines(testFile), original)
  }
  expect_error(.processJaspFiles("a-b.jasp", module, "other", FALSE, TRUE, TRUE, NULL),
               "test-other-A-B.R already belongs to A B.jasp", fixed = TRUE)
  repeatImport <- .processJaspFiles(file.path(fixtures, "A B.jasp"), module, "other", TRUE, FALSE, TRUE, NULL)
  expect_identical(repeatImport$skipped, testFile)
})

test_that("skipping generation leaves an existing imported example intact", {
  module <- withr::local_tempdir()
  testDir <- file.path(module, "tests", "testthat")
  copy <- file.path(testDir, "jaspfiles", "other", "case.jasp")
  dir.create(dirname(copy), recursive = TRUE)
  incoming <- file.path(module, "case.jasp")
  writeLines("original", copy)
  writeLines("new", incoming)
  generate <- function() makeTestsFromSingleJASPFile(incoming, module, "other", sanitize = FALSE,
                                                     overwrite = FALSE, copyToJaspfiles = TRUE)
  expect_error(generate(), "different example")
  expect_error(makeTestsFromSingleJASPFile(incoming, module, "library", copyToJaspfiles = TRUE),
               "Cannot import fixtures into the Data Library")
  expect_error(checkFixtureImport(file.path(module, "missing.jasp"), copy), "JASP file not found")
  expect_false(publishGeneratedTest(file.path(testDir, "test-other-case.R"), copy, copy))
  writeLines("old test", file.path(testDir, "test-other-case.R"))
  result <- generate()
  expect_true(attr(result, "skipped"))
  expect_null(attr(result, "copiedTo"))
  expect_identical(readLines(copy), "original")
  expect_error(publishGeneratedTest(result, incoming, copy, overwriteFixture = FALSE), "different example")
  expect_identical(readLines(copy), "original")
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
