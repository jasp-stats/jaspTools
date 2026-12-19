agentResults <- function(...) {
  structure(list(status = "complete", results = list(.meta = list(), name = "", ...), state = list(figures = list())),
            class = "jaspAgentRunResults", plotFiles = character())
}

mockTable <- function(rows, footnotes = list(), ...) {
  list(title = "My <b>Table</b>", data = rows, footnotes = footnotes, name = "myTable",
       schema = list(fields = list(list(name = "var", type = "string"), list(name = "p", type = "pvalue"))), ...)
}

test_that("the summary shows tables with their path, rows and footnotes", {
  rows <- list(list(p = 0.0123456789, var = "a"), list(p = list(value = 2, type = "integer"), var = "b &lt; c"), list(p = "", var = "d"))
  x <- agentResults(myTable = mockTable(rows, list(list(symbol = "<em>Note.</em>", text = "Careful."))))

  out <- capture.output(print(x, maxRows = 2))
  expect_true('[table] "My Table"  results$results$myTable' %in% out)
  expect_match(out, "^ *a +0.012346$", all = FALSE)
  expect_match(out, "^ *b < c +2$", all = FALSE)
  expect_true("  ... 1 more rows" %in% out)
  expect_true("  Note. Careful." %in% out)
})

test_that("the summary shows the path and errors of elements in containers", {
  x <- agentResults(myContainer = list(
    title = "", error = list(type = "badData", errorMessage = "The model failed<br>badly"),
    collection = list(
      `a-b`   = mockTable(list(), error = list(errorMessage = "no data")),
      myPlot  = list(title = "Plot", data = "plots/1.png", width = 480, height = 320),
      myHtml  = list(title = "", rawtext = "<p>Some text</p>"))))

  out <- capture.output(print(x))
  expect_true(all(c("[container] results$results$myContainer", "  ERROR: The model failed", "badly") %in% out))
  expect_true('[table] "My Table"  results$results$myContainer$collection$`a-b`' %in% out)
  expect_true(all(c("  ERROR: no data", "  (no rows)") %in% out))
  expect_true('[plot] "Plot"  results$results$myContainer$collection$myPlot' %in% out)
  expect_true("Some text" %in% out)
})

test_that("the summary shows why an analysis stopped", {
  x <- agentResults(errorMessage = "Something broke<div class=stack-trace>f(x)</div>")
  x$status <- "fatalError"
  out <- capture.output(print(x))
  expect_identical(out[1], "== Analysis Results == status: fatalError")
  expect_match(out, "Something broke", all = FALSE)
})

manyElements <- function(n, element) {
  collection <- rep(list(element), n)
  names(collection) <- paste0("element", seq_len(n))
  list(title = "", collection = collection)
}

test_that("a large output is cut to the limit, and names what is missing", {
  rows  <- rep(list(list(var = "a", p = 0.5)), 30)
  plot  <- list(title = "Plot", data = "plots/1.png", width = 480, height = 320)
  x     <- agentResults(plots = manyElements(100, plot), tables = manyElements(100, mockTable(rows)),
                        failed = manyElements(100, mockTable(list(), error = list(errorMessage = "no data"))))

  out <- capture.output(print(x))
  expect_lt(sum(nchar(out) + 1), 8000 + 1500)
  # some of each kind, also of the ones that come last
  for (kind in c("plots", "tables", "failed"))
    expect_match(out, paste0("results$results$", kind, "$collection$element1"), fixed = TRUE, all = FALSE)
  expect_match(out, "^  [0-9]+ tables in results\\$results\\$tables\\$collection: element[0-9]+, .*\\.\\.\\.$", all = FALSE)
  expect_match(out, "ERROR in [0-9]+ of them: no data", all = FALSE)

  expect_gt(sum(nchar(capture.output(print(x, maxChars = Inf)))), 30000)
})

test_that("one large element is cut, but always printed", {
  columns <- paste0("column", 1:100)
  row     <- stats::setNames(as.list(rep(strrep("x", 100), 100)), columns)
  table   <- list(title = strrep("t", 500), data = rep(list(row), 50), footnotes = rep(list(list(symbol = "", text = strrep("n", 900))), 20),
                  schema = list(fields = lapply(columns, function(name) list(name = name))))
  html    <- list(title = "", rawtext = strrep("y", 10000))
  out     <- capture.output(print(agentResults(wide = table, html = html)))

  expect_lt(sum(nchar(out) + 1), 8000)
  expect_lt(max(nchar(out)), 600)
  expect_match(out, "more columns: column", all = FALSE)
  expect_match(out, "15 more notes", all = FALSE)

  out <- capture.output(print(agentResults(wide = table), maxChars = 100))
  expect_match(out, "[table]", fixed = TRUE, all = FALSE)

  x <- agentResults(errorMessage = strrep("stack ", 5000))
  expect_lt(sum(nchar(capture.output(print(x)))), 3000)
})

test_that("single elements can be printed by title or path", {
  x   <- agentResults(plots = manyElements(3, list(title = "Density", data = "1.png", width = 1, height = 1)), myTable = mockTable(list()))
  out <- capture.output(print(x, show = "my table"))
  expect_identical(sum(startsWith(out, "[")), 1L)
  expect_identical(sum(startsWith(capture.output(print(x, show = "PLOTS$collection$element2")), "[plot]")), 1L)
  expect_match(capture.output(print(x, show = "nothing")), 'No element has "nothing"', all = FALSE)
})

test_that("messages are printed once each, and not more than ten", {
  path <- withr::local_tempfile()
  out  <- capture.output(value <- withMessagesInFile(path, {
    for (i in rep(1:30, 5)) cat("message ", i, "\n", file = stderr(), sep = "") # testthat keeps those of message()
    try(stop("caught"))
    42
  }, finally = printMessages(path)))

  expect_identical(value, 42)
  expect_identical(out[1:2], c("Messages:", "  message 1"))
  expect_length(out, 12L)
  expect_match(out[12], "21 more")
  expect_match(readMessages(path), "caught", all = FALSE)
  expect_identical(sink.number(type = "message"), 2L)

  expect_output(expect_error(withMessagesInFile(path, stop("refused"), finally = printMessages(path)), "refused"), "message 1")
  expect_identical(sink.number(type = "message"), 2L)
})

test_that("a run restores the caller's message connection on success and error", {
  path <- withr::local_tempfile()
  previous <- getConnection(sink.number(type = "message"))
  outer <- file(withr::local_tempfile(), open = "wt")
  on.exit({
    sink(previous, type = "message")
    close(outer)
  }, add = TRUE)
  sink(outer, type = "message")
  id <- sink.number(type = "message")

  withMessagesInFile(path, invisible(NULL))
  expect_identical(sink.number(type = "message"), id)

  expect_error(withMessagesInFile(path, stop("refused")), "refused")
  expect_identical(sink.number(type = "message"), id)
})

test_that("the summary of the tests prints a limited number of failures", {
  failures <- data.frame(module = "jaspTest", file = rep(c("test-a.R", "test-b.R"), each = 50), test = paste("test", 1:100),
                         message = paste0(strrep("m", 1000), "\nsecond line"))
  x <- structure(list(summary = list(fail = 100L, error = 0L, warn = 0L, skip = 0L, pass = 0L, time = 1), failures = failures,
                      logFile = withr::local_tempfile(fileext = ".json")), class = "jaspAgentTestResults")
  out <- capture.output(print(x))
  expect_lt(sum(nchar(out) + 1), 9000)
  expect_true("  ... 80 more failed tests, all in x$failures: test-a.R (30), test-b.R (50)" %in% out)
})

test_that("plots are saved as files, named by their place in the results", {
  from <- withr::local_tempdir()
  dir.create(file.path(from, "resources"))
  writeLines("a png", file.path(from, "resources", "_0_t1.png"))

  files <- saveResultPlots(c("resources/_0_t1.png", "resources/missing.png"), file.path(from, "plots"), from)
  expect_named(files, "resources/_0_t1.png")
  expect_identical(readLines(files), "a png")

  x <- agentResults(myPlot = list(title = "Plot", data = "resources/_0_t1.png", width = 480, height = 320))
  attr(x, "plotFiles") <- files
  expect_true(paste0("  saved: ", files) %in% capture.output(print(x)))
})

test_that("arguments that contradict each other are refused", {
  expect_error(agentRunAnalysis(options = list(a = 1), syntax = f()), "not both")
  expect_error(agentRunAnalysis(options = list(a = 1), jaspFile = "a.jasp"), "leave out")
  expect_error(agentRunAnalysis(dataset = "debug.csv", jaspFile = "a.jasp"), "leave out")
})

test_that("the tools directory follows the loaded namespace even in a renamed checkout", {
  expect_identical(getJaspToolsDir(), normalizePath(getNamespaceInfo("jaspTools", "path")))
})

test_that("pinned environments can skip the update check", {
  local_mocked_bindings(.isSetupComplete = function() TRUE,
                        .checkUpdatesJaspCorePkgs = function() message("checking"))
  withr::local_options(jaspTools.checkUpdates = FALSE)
  expect_silent(.onAttach(NULL, "jaspTools"))
  options(jaspTools.checkUpdates = TRUE)
  expect_message(.onAttach(NULL, "jaspTools"), "checking")
})

test_that("targeted runs select literal filenames and return failed expectations", {
  path <- withr::local_tempdir()
  files <- c("test-example-A (1).R", "test-regression-a.b.R")
  writeLines('test_that("first", expect_true(FALSE))', file.path(path, files[1]))
  writeLines('test_that("second", expect_true(TRUE))', file.path(path, files[2]))
  writeLines('test_that("unrelated", stop("wrong file"))', file.path(path, "test-regression-axb.R"))
  results <- as.data.frame(runAnalysisTests(path, files, "silent"))
  expect_setequal(results$file, files)
  expect_equal(sum(results$failed), 1L)
})

test_that("regression and legacy example tests are found by analysis", {
  testsDir <- file.path(withr::local_tempdir(), "tests", "testthat")
  dir.create(testsDir, recursive = TRUE)
  writeLines("", file.path(testsDir, "test-regression-correlation.R"))
  writeLines('results <- jaspTools::runAnalysis("Correlation", "debug.csv", options)',
             file.path(testsDir, "test-regression-issue-123.R"))
  writeLines("", file.path(testsDir, "test-regression-other.R"))
  writeLines('jaspTools::runAnalysis("Correlation", data, options)', file.path(testsDir, "test-example-Old.R"))
  writeLines('jaspTools::runAnalysis("CorrelationBayesian", data, options)', file.path(testsDir, "test-example-Other.R"))

  modulePath <- dirname(dirname(testsDir))
  expect_setequal(getTestFilesMatchingName("Correlation", modulePath),
                  c("test-regression-correlation.R", "test-regression-issue-123.R", "test-example-Old.R"))
  expect_identical(getTestFilesMatchingName("Correlation", modulePath, includeAll = FALSE), "test-regression-correlation.R")
})
