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
  expect_match(out, "^ *a +0.012346", all = FALSE)
  expect_match(out, "^ *b < c +2", all = FALSE)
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

test_that("regression tests are found by the name of their analysis", {
  testsDir <- file.path(withr::local_tempdir(), "tests", "testthat")
  dir.create(testsDir, recursive = TRUE)
  writeLines("", file.path(testsDir, "test-regression-correlation.R"))
  writeLines('results <- jaspTools::runAnalysis("Correlation", "debug.csv", options)',
             file.path(testsDir, "test-regression-issue-123.R"))
  writeLines("", file.path(testsDir, "test-regression-other.R"))

  modulePath <- dirname(dirname(testsDir))
  expect_setequal(getTestFilesMatchingName("Correlation", modulePath),
                  c("test-regression-correlation.R", "test-regression-issue-123.R"))
  expect_identical(getTestFilesMatchingName("Correlation", modulePath, includeAll = FALSE), "test-regression-correlation.R")
})
