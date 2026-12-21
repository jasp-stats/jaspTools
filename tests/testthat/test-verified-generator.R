# A module folder, a one-sample t-test that gives fixed results, and a record of how it was run
verifiedSetup <- function(env = parent.frame()) {
  module <- withr::local_tempdir(.local_envir = env)
  runs <- new.env()
  results <- list(status = "complete", results = list(ttest = list(data = list(
    list(v = "V1", t = 20, df = 99, p = 1.50644485946017e-36),
    list(v = "V2", t = 0.1 + 0.2, df = 99, p = 0.5)))))
  local_mocked_bindings(
    analysisOptions = function(source) {
      formDefaultOptions(structure(list(dependent = "", testValue = 0, effectSize = FALSE, plotWidth = 480L,
                                        ciLevel = 0.95), analysisName = source))
    },
    runAnalysis = function(name, dataset, options, view = TRUE, quiet = FALSE, ...) {
      runs$name <- name
      runs$options <- formOptionsAsList(options)
      runs$data <- if (is.character(dataset) && file.exists(dataset)) utils::read.csv(dataset) else dataset
      runs$seeded <- identical(.Random.seed, { set.seed(7); .Random.seed })
      runs$count <- (if (is.null(runs$count)) 0L else runs$count) + 1L
      results
    },
    .env = env
  )
  list(module = module, runs = runs, results = results)
}

verifiedValues <- function() {
  list(list(name = "t", table = "ttest", row = list(v = "V1"), col = "t", ref = 20, sources = c("R", "SPSS")),
       list(table = "ttest", row = list(v = "V1"), col = "p", ref = 1.50644485946017e-36, tolerance = 1e-8),
       list(name = "t2", table = "ttest", row = list(v = "V2"), col = "t", ref = 0.1 + 0.2))
}

test_that("a verified test is written with its options, data and reference values, and passes", {
  setup <- verifiedSetup()
  options <- analysisOptions("TTestOneSample")
  options$dependent <- "V1"
  options$testValue <- 3
  options[["odd name"]] <- list(value = "V1", types = "scale")
  data <- data.frame(V1 = c(1.5, 2, NA), g = c("a", "b", "a"))

  made <- suppressMessages(makeVerifiedTest("TTestOneSample", data, options, verifiedValues(), name = "ostt",
                                            module.dir = setup$module, seed = 7, title = "OSTT \"data\"",
                                            reference = "Moore et al.\n(2012), Example 7.14"))
  testDir <- file.path(setup$module, "tests", "testthat")
  expect_identical(made, file.path(testDir, c("test-verified-ostt.R", "ostt.csv")))
  expect_true(all(file.exists(made)))

  # The analysis ran as the test runs it
  expect_identical(setup$runs$name, "TTestOneSample")
  expect_identical(setup$runs$options, list(dependent = "V1", testValue = 3,
                                            "odd name" = list(value = "V1", types = "scale")))
  expect_identical(setup$runs$data, utils::read.csv(made[2L]))
  expect_equal(setup$runs$data$V1, data$V1)
  expect_true(setup$runs$seeded)

  code <- readLines(made[1L], encoding = "UTF-8")
  expect_identical(code[1L], verifiedTestMarker)
  expect_false(code[1L] == generatedExampleMarker)
  expect_true("# Reference: Moore et al. (2012), Example 7.14" %in% code)
  expect_true('test_that("TTestOneSample matches independent reference values (OSTT \\"data\\")", {' %in% code)
  expect_true('  options <- jaspTools::analysisOptions("TTestOneSample")' %in% code)
  expect_true('  options$dependent <- "V1"' %in% code)
  expect_true('  options$testValue <- 3' %in% code)
  expect_true('  options[["odd name"]] <- list(value = "V1", types = "scale")' %in% code)
  expect_true('  set.seed(7)' %in% code)
  expect_true('  results <- jaspTools::runAnalysis("TTestOneSample", "ostt.csv", options)' %in% code)
  expect_true(paste0('    list(name = "t", table = "ttest", row = list(v = "V1"), col = "t", ref = 20, ',
                     'sources = c("R", "SPSS")),') %in% code)
  expect_true(any(grepl("ref = 1.50644485946017e-36, tolerance = 1e-08),", code, fixed = TRUE)))
  # 0.1 + 0.2 is not 0.3: the reference keeps every digit
  expect_true(any(grepl("ref = 0.30000000000000004)", code, fixed = TRUE)))

  # The file runs as a test of the module: with the same options and data, and it passes
  setup$runs$count <- 0L
  check <- withr::with_dir(testDir, as.data.frame(testthat::test_file(
    made[1L], reporter = "silent", env = new.env(parent = asNamespace("jaspTools")), load_package = "none")))
  expect_identical(c(check$nb, check$failed, as.integer(check$error)), c(3L, 0L, 0L))
  expect_identical(setup$runs$count, 1L)
  expect_identical(setup$runs$options, list(dependent = "V1", testValue = 3,
                                            "odd name" = list(value = "V1", types = "scale")))
  expect_identical(setup$runs$data, utils::read.csv(made[2L]))
  expect_true(setup$runs$seeded)
})

test_that("verified tests keep explicit options even when they match the empty form's defaults", {
  setup <- verifiedSetup()
  complete <- list(.meta = list(dependent = list(shouldEncode = TRUE)),
                   dependent = list(value = "V1", types = "scale"), testValue = 3, effectSize = FALSE,
                   plotWidth = 480, ciLevel = 0.95, tests = list(), added = "x")
  made <- suppressMessages(makeVerifiedTest("TTestOneSample", NULL, complete, verifiedValues(),
                                            module.dir = setup$module))
  expected <- complete
  expected$.meta <- NULL
  expect_identical(setup$runs$options, expected)

  setup$runs$options <- NULL
  check <- testthat::test_file(made[1L], reporter = "silent", load_package = "none",
                               env = new.env(parent = asNamespace("jaspTools")))
  expect_false(any(as.data.frame(check)$error))
  expect_identical(setup$runs$options, expected)

  set <- analysisOptions("TTestOneSample")
  set$effectSize <- FALSE # set to its default: kept, as runAnalysis() gives it to the form
  expect_identical(verifiedTestOptions(set), list(effectSize = FALSE))

  expect_identical(optionLines(list(a = 0.95, "b c" = 1:2, d = c(x = 1/3))),
                   c("  options$a <- 0.95", '  options[["b c"]] <- 1:2', "  options$d <- c(x = 0.33333333333333331)"))
})

test_that("no test is written when a reference value does not match or the analysis fails", {
  setup <- verifiedSetup()
  options <- list(dependent = "V1")
  values <- verifiedValues()
  values[[1L]]$ref <- 21
  values[[2L]]$table <- "nope"
  expect_error(suppressMessages(makeVerifiedTest("TTestOneSample", NULL, options, values, module.dir = setup$module)),
               "No test was written: 2 of 3 reference value\\(s\\) do not match.*is 20; the reference value is 21.*no table nope")
  expect_false(dir.exists(file.path(setup$module, "tests")))

  local_mocked_bindings(runAnalysis = function(...) list(status = "validationError",
                                                         results = list(errorMessage = "Invalid input")))
  expect_error(suppressMessages(makeVerifiedTest("TTestOneSample", NULL, options, verifiedValues(),
                                                 module.dir = setup$module)),
               "the analysis failed: validationError: Invalid input")
  expect_false(dir.exists(file.path(setup$module, "tests")))
})

test_that("existing tests and data are kept unless overwrite is set", {
  setup <- verifiedSetup()
  options <- list(dependent = "V1")
  make <- function(data, ...) suppressMessages(makeVerifiedTest(
    "TTestOneSample", data, options, verifiedValues()[1L], module.dir = setup$module, ...))

  made <- make(data.frame(V1 = 1:3))
  expect_identical(basename(made), c("test-verified-TTestOneSample.R", "TTestOneSample.csv"))
  expect_error(make(data.frame(V1 = 1:3)), "already exists. Use overwrite = TRUE")

  # Another test may not replace the data stored under its name
  file.copy(made[2L], file.path(dirname(made[2L]), "other.csv"))
  expect_error(make(data.frame(V1 = 4:6), name = "other"), "A different file already exists")
  expect_false(file.exists(file.path(dirname(made[1L]), "test-verified-other.R")))
  expect_length(make(data.frame(V1 = 1:3), name = "other"), 2L)

  expect_length(make(data.frame(V1 = 4:6), overwrite = TRUE), 2L)
  expect_identical(utils::read.csv(made[2L])$V1, 4:6)
})

test_that("the dataset is a csv file, a JASP dataset by name, or absent", {
  setup <- verifiedSetup()
  make <- function(data, name) suppressMessages(makeVerifiedTest(
    "TTestOneSample", data, list(dependent = "V1"), verifiedValues()[1L], name = name, module.dir = setup$module))
  runLine <- function(made) grep("runAnalysis", readLines(made[1L]), value = TRUE)

  csv <- file.path(withr::local_tempdir(), "source data.csv")
  writeLines(c("V1,g,h,", "1,a,.,x", "2,,3,y", "nan,b,4,z"), csv)
  expect_warning(made <- make(csv, "fromfile"), "reads 3 columns of the data differently")
  expect_identical(basename(made), c("test-verified-fromfile.R", "fromfile.csv"))
  expect_identical(readLines(made[2L]), readLines(csv))
  expect_match(runLine(made), '"TTestOneSample", "fromfile.csv", options', fixed = TRUE)
  expect_identical(csvColumnsReadDifferently(csv), c("V1", "g", "h"))
  writeLines(c("V1,g", "1,a", ",b", "NA,NA"), csv)
  expect_identical(csvColumnsReadDifferently(csv), character(0))

  made <- make("debug.csv", "bundled")
  expect_length(made, 1L)
  expect_identical(setup$runs$data, "debug.csv")
  expect_match(runLine(made), '"TTestOneSample", "debug.csv", options', fixed = TRUE)

  made <- make(NULL, "nodata")
  expect_length(made, 1L)
  expect_match(runLine(made), '"TTestOneSample", NULL, options', fixed = TRUE)

  expect_error(make("missing/data.csv", "x"), "Dataset file not found")
  expect_error(make(csv, "a/b"), "`name` must be a single name")
  expect_error(make(csv, "x."), "`name` must be a single name")
})

test_that("a verified test from a JASP file runs the analysis of the file", {
  setup <- verifiedSetup()
  jaspFile <- file.path(withr::local_tempdir(), "OSTT data.jasp")
  writeLines("not a real file", jaspFile)
  ran <- list()
  local_mocked_bindings(
    jaspFileAnalysisRecords = function(jaspFile) list(list(name = "Descriptives"), list(name = "TTestOneSample")),
    runAnalysisFromJaspFile = function(jaspFile, analysis = 1L, view = TRUE, quiet = FALSE) {
      ran[[length(ran) + 1L]] <<- list(file = basename(jaspFile), analysis = analysis)
      setup$results
    }
  )
  make <- function(...) suppressMessages(makeVerifiedTest(values = verifiedValues(), module.dir = setup$module,
                                                          jaspFile = jaspFile, ...))
  made <- make(analysis = "TTestOneSample")
  testDir <- file.path(setup$module, "tests", "testthat")
  expect_identical(made, c(file.path(testDir, "test-verified-OSTT data.R"),
                           file.path(testDir, "jaspfiles", "verified", "OSTT data.jasp")))
  expect_identical(readLines(made[2L]), "not a real file")
  expect_identical(ran, list(list(file = "OSTT data.jasp", analysis = 2L)))

  code <- readLines(made[1L])
  expect_true('test_that("TTestOneSample matches independent reference values (OSTT data)", {' %in% code)
  expect_true('  jaspFile <- jaspTools::examplePath("OSTT data.jasp", source = "verified")' %in% code)
  expect_true('  results <- jaspTools::runAnalysisFromJaspFile(jaspFile, 2)' %in% code)
  expect_false(any(grepl("analysisOptions|runAnalysis\\(", code)))

  check <- withr::with_dir(testDir, as.data.frame(testthat::test_file(
    made[1L], reporter = "silent", env = new.env(parent = asNamespace("jaspTools")), load_package = "none")))
  expect_identical(c(check$nb, check$failed, as.integer(check$error)), c(3L, 0L, 0L))
  expect_equal(ran[[2L]], list(file = "OSTT data.jasp", analysis = 2))

  expect_error(make(analysis = "TTestOneSample"), "already exists")
  expect_error(make(analysis = 3, name = "third"), "position from 1 to 2")
  expect_error(make(analysis = "Anova", name = "anova"), "no analysis `Anova`")
  expect_error(make(dataset = "debug.csv", name = "both"), "either `jaspFile` or `dataset` and `options`")
  expect_error(makeVerifiedTest(values = verifiedValues(), jaspFile = "missing.jasp"), "JASP file not found")
})

test_that("testAnalysis() finds the verified tests of an analysis", {
  module <- withr::local_tempdir()
  testDir <- file.path(module, "tests", "testthat")
  dir.create(testDir, recursive = TRUE)
  content <- verifiedTestContent("TTestOneSample", "OSTT", NULL, "  results <- list()", referenceValues(verifiedValues()), 1e-6)
  expect_length(parse(text = content), 1L)
  writeLines(content, file.path(testDir, "test-verified-ostt.R"))
  writeLines('test_that("other", {})', file.path(testDir, "test-verified-else.R"))
  expect_identical(getTestFilesMatchingName("TTestOneSample", module), "test-verified-ostt.R")
})
