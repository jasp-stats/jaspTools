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
  expect_true('[table] "My Table"  results$results$myContainer$collection[["a-b"]]' %in% out)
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

  expect_warning(files <- saveResultPlots(c("resources/_0_t1.png", "resources/missing.png"), file.path(from, "plots"), from), "missing.png")
  expect_named(files, "resources/_0_t1.png")
  expect_identical(readLines(files), "a png")

  # an earlier result keeps its file when the folder is used again
  writeLines("another png", file.path(from, "resources", "_1_t2.png"))
  again <- saveResultPlots("resources/_1_t2.png", file.path(from, "plots"), from)
  expect_identical(basename(c(files, again)), c("plot-1.png", "plot-2.png"))
  expect_identical(c(readLines(files), readLines(again)), c("a png", "another png"))
  dir.create(file.path(from, "plots", "plot-3.png"))
  dir.create(file.path(from, "plots", "PLOT-4.PNG")) # the same name on Windows and macOS
  last <- saveResultPlots("resources/_1_t2.png", file.path(from, "plots"), from)
  expect_identical(readLines(last), "another png")
  expect_true(basename(last) %in% c("plot-4.png", "plot-5.png"))

  x <- agentResults(myPlot = list(title = "Plot", data = "resources/_0_t1.png", width = 480, height = 320))
  attr(x, "plotFiles") <- files
  expect_true(paste0("  saved: ", files) %in% capture.output(print(x)))
})

test_that("arguments that contradict each other are refused", {
  expect_error(agentRunAnalysis(options = list(a = 1), syntax = f()), "leave out")
  expect_error(agentRunAnalysis(dataset = "debug.csv", syntax = f()), "leave out")
  expect_error(agentRunAnalysis(datasets = list(a = "debug.csv"), syntax = f()), "leave out")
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
  expect_silent(jaspTools:::.onAttach(NULL, "jaspTools"))
  options(jaspTools.checkUpdates = TRUE)
  expect_message(jaspTools:::.onAttach(NULL, "jaspTools"), "checking")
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

test_that("regression tests are found by their calls, not by their layout or comments", {
  testsDir <- file.path(withr::local_tempdir(), "tests", "testthat")
  dir.create(testsDir, recursive = TRUE)
  add <- function(file, ...) writeLines(c(...), file.path(testsDir, file))
  add("test-regression-lines.R", "results <- jaspTools::runAnalysis( # the analysis", "  'Correlation', data, options)")
  add("test-regression-named.R", 'f <- function(x, y = 1) x[, 1]', 'runAnalysis(options = options, name = "Correlation")')
  add("test-regression-title.R", 'test_that("Correlation (analysis 2) results match", {})')
  add("test-regression-text.R", "x <- 'runAnalysis(\"Correlation\", data, options)'", "runAnalysis", '("Correlation")')
  add("test-regression-comment.R", '# runAnalysis("Correlation", data, options)', 'runAnalysis("Other", data, options)')
  add("test-regression-typo.R", 'runAnalysis("Correlation", data, options, quite = TRUE)')
  add("test-regression-dots.R", 'run <- function(...) runAnalysis("Correlation", ...)')
  # files that R cannot parse: their error should show
  add("test-regression-broken.R", 'runAnalysis("Correlation", data, options', "x <- }")
  add("test-regression-brokenlines.R", "runAnalysis (", '  "Correlation", data, options', "x <- }")
  add("test-library-broken.R", 'test_that("Correlation results match", {', "x <- }")
  add("test-library-brokenother.R", 'test_that("CorrelationBayesian results match", {', "x <- }")

  expect_setequal(getTestFilesMatchingName("Correlation", dirname(dirname(testsDir))),
                  c(paste0("test-regression-", c("lines", "named", "title", "typo", "dots", "broken", "brokenlines"), ".R"), "test-library-broken.R"))
})

test_that("an error without a message does not stop the summary", {
  for (error in list(TRUE, list(type = "badData", errorMessage = ""))) {
    x   <- agentResults(tables = manyElements(200, mockTable(list(), error = error)))
    out <- capture.output(print(x))
    expect_true("  ERROR: (no message)" %in% out)
    expect_match(out, "ERROR in [0-9]+ of them: \\(no message\\)", all = FALSE)
  }
})

test_that("also the first element stays below the limit", {
  x   <- agentResults(myTable = mockTable(rep(list(list(var = "a", p = 0.5)), 10000)))
  out <- capture.output(print(x, maxRows = 10000))
  expect_lt(sum(nchar(out) + 1), 8200)
  expect_match(out, "[0-9]+ more lines. Increase maxChars", all = FALSE)
  expect_length(capture.output(print(x, maxRows = 10000, maxChars = Inf)), 10004L)

  long <- mockTable(list(list(var = "a", p = 0.5)))
  long$schema$fields[[1]]$name <- strrep("column", 2000)
  expect_lt(sum(nchar(capture.output(print(agentResults(long = long)))) + 1), 8200)

  x <- agentResults()
  x$results[paste0(strrep("key", 4000), 1:8)] <- rep(list(mockTable(list())), 8)
  expect_lt(sum(nchar(capture.output(print(x))) + 1), 9000)
})

test_that("only HTML tags are removed from the text", {
  expect_identical(htmlToText("<group>"), "<group>")
  expect_identical(htmlToText("a <b and c> d"), "a <b and c> d")
  expect_identical(htmlToText("<em>p</em><sub>adj</sub> &lt; .05"), "padj < .05")
  expect_identical(htmlToText("<div class=stack-trace>f(x)</div><a href=\"x.html\">link</a><BR/>"), "f(x)\nlink")

  # cells stay as they are
  out <- capture.output(print(agentResults(myTable = mockTable(list(list(var = "<b>", p = 1), list(var = "<group>", p = 2))))))
  expect_match(out, "^ *<b> +1$", all = FALSE)
  expect_match(out, "^ *<group> +2$", all = FALSE)
})

test_that("show finds titles of containers, the end of long titles, and several texts", {
  plots <- manyElements(2, list(title = paste(strrep("long ", 30), "ending"), data = "1.png", width = 1, height = 1))
  plots$title <- "Distribution Plots"
  x     <- agentResults(plots = plots, first = mockTable(list()), second = mockTable(list()))
  shown <- function(show) sum(startsWith(capture.output(print(x, show = show)), "["))

  expect_identical(shown("distribution plots"), 2L)
  expect_identical(shown("ending"), 2L)
  expect_identical(shown(c("$first", "$second")), 2L)
  expect_match(capture.output(print(x, show = c("none", "nothing"))), 'No element has "none" or "nothing"', all = FALSE)
})

test_that("maxChars = Inf prints all notes, and the printed paths are R code", {
  notes <- lapply(1:7, function(i) list(symbol = "", text = paste("note", i)))
  x     <- agentResults(`a\`b "c"\n` = mockTable(list(list(var = "a", p = 1)), notes))
  expect_true("  note 7" %in% capture.output(print(x, maxChars = Inf)))

  results <- x
  path    <- sub(".*\"  ", "", grep("^\\[table\\]", capture.output(print(x)), value = TRUE))
  expect_identical(eval(str2lang(path)), x$results[[3]])
})

test_that("an analysis can use jaspBase without importing it, as in JASP", {
  skip_if_not_installed("jaspBase")
  if ("package:jaspBase" %in% search())
    detach("package:jaspBase", character.only = TRUE)
  else
    withr::defer(detach("package:jaspBase", character.only = TRUE))

  expect_silent(initializeCoreJaspPackages())
  expect_true("package:jaspBase" %in% search())
  expect_silent(initializeCoreJaspPackages())
})

test_that("messages of an analysis reach the file in both editions of testthat", {
  for (edition in 2:3) {
    testthat::local_edition(edition)
    path <- withr::local_tempfile()
    withMessagesInFile(path, runQuietly(function() message("from the analysis"), list(), quiet = TRUE))
    expect_identical(readLines(path), "from the analysis")
    expect_null(getOption("jaspTools.messagesFile"))
  }

  # also when the test captures what goes to stderr()
  testthat::local_edition(2)
  path <- withr::local_tempfile()
  withMessagesInFile(path, captured <- capture.output(
    runQuietly(function() message("from the analysis"), list(), quiet = TRUE), type = "message"))
  expect_identical(captured, character())
  expect_identical(readLines(path), "from the analysis")
})

test_that("an ordinary test run does not get the messages that testthat discards", {
  testthat::local_edition(2)
  path     <- withr::local_tempfile()
  previous <- getConnection(sink.number(type = "message"))
  outer    <- file(path, open = "wt")
  sink(outer, type = "message")
  tryCatch(suppressMessages(runQuietly(function() message("from the analysis"), list(), quiet = TRUE)),
           finally = { sink(previous, type = "message"); close(outer) })
  expect_identical(readLines(path), character())
})

test_that("a log file that is used again has only the messages of the last run", {
  module <- file.path(withr::local_tempdir(), "jaspTest")
  dir.create(file.path(module, "tests", "testthat"), recursive = TRUE)
  local_mocked_bindings(getModulePathFromRFunction = function(...) module, getModulePathsForTesting = function() module)
  log <- file.path(withr::local_tempdir(), "log.json")

  for (run in list(agentTestAll, function(logFile) agentTestAnalysis("demo", logFile))) {
    for (text in c("first", "second")) {
      writeLines(sprintf('test_that("demo", { cat("%s\\n", file = stderr()); expect_true(TRUE) })', text),
                 file.path(module, "tests", "testthat", "test-demo.R"))
      capture.output(run(logFile = log))
    }
    expect_identical(readLines(agentMessagesFile(log)), "second")
  }

  # a run that does not start keeps the files of the last one
  expect_error(agentTestAnalysis("mistyped", log), "Could not locate test file")
  expect_identical(readLines(agentMessagesFile(log)), "second")
})

test_that("the failure list shows the message of every kind of error", {
  failures <- data.frame(module = "jaspTest", file = "test-a.R", test = paste("test", 1:3),
                         message = c("<Rcpp::exception/C++Error/error/condition>\nError: no such option\nmore", "Error: plain", "1 is not 2\nmore"))
  x <- structure(list(summary = list(fail = 1L, error = 2L, warn = 0L, skip = 0L, pass = 0L, time = 1), failures = failures,
                      logFile = withr::local_tempfile(fileext = ".json")), class = "jaspAgentTestResults")
  out <- capture.output(print(x))
  expect_true(all(c("    Error: no such option", "    Error: plain", "    1 is not 2") %in% out))
})

test_that("a run prints its results, opens no browser, and view() shows its plots", {
  skip_if_not_installed("jaspBase")
  root <- withr::local_tempdir()
  html <- withr::local_tempdir()
  page <- withr::local_tempdir()
  plot <- "resources/_0_t1.png"
  dir.create(file.path(root, "resources"))
  writeLines("a png", file.path(root, plot))
  writeLines("<html><body></body></html>", file.path(html, "index-jasp.html"))

  local_mocked_bindings(.fromRCPP = function(...) list(root = root), .package = "jaspBase")
  local_mocked_bindings(initAnalysisRuntime = function(...) NULL, hasModuleDirs = function() FALSE,
                        insideTestEnvironment = function() FALSE, # nothing is viewed in a test
                        getTempOutputLocation = function(dir = NULL) page,
                        getPkgOption = function(name, ...) switch(name, html.dir = html, view.in.rstudio = FALSE))
  opened <- character()
  withr::local_options(browser = function(url) opened <<- c(opened, url))

  # what jaspBase::runWrappedAnalysis() gives
  run <- function() {
    .setInternal("state", list(figures = stats::setNames(list(list()), plot)))
    content <- list(status = "complete", results = list(
      myTable = mockTable(list(list(var = "a", p = 0.5))),
      myPlot  = list(title = "Plot", data = plot, width = 480, height = 320)))
    structure(list(), json = as.character(jsonlite::toJSON(content, auto_unbox = TRUE)))
  }
  out <- capture.output(results <- agentRunAnalysis(syntax = run(), plotDir = file.path(page, "saved")))

  expect_length(opened, 0L)
  expect_identical(out[1], "== Analysis Results == status: complete")
  expect_match(out, "^ *a +0.5$", all = FALSE)
  expect_match(out, "  saved: .*/saved/plot-1.png$", all = FALSE)
  expect_identical(readLines(attr(results, "plotFiles")), "a png")

  view(results)
  expect_length(opened, 1L)
  expect_identical(readLines(file.path(dirname(opened), plot)), "a png")
  expect_match(paste(readLines(opened, warn = FALSE), collapse = ""), paste0("window.analysisChanged\\(.*", plot))
})

test_that("agentRunAnalysis runs an analysis of an installed module", {
  skip_on_cran()
  skip_if_not(jaspTools:::.isSetupComplete(), "jaspTools is not configured")
  skip_if_not_installed("jaspDescriptives")

  before  <- list.files(tempdir(), "^messages-")
  plotDir <- withr::local_tempdir()
  data    <- data.frame(x = 1:20 / 2)
  out     <- capture.output(results <- agentRunAnalysis(
    syntax = jaspDescriptives::Descriptives(data = data, variables = ~ x, distributionPlots = TRUE), plotDir = plotDir))

  expect_identical(results$status, "complete")
  expect_equal(results$results$stats$data[[1]]$MeanArithmetic, 5.25)
  expect_match(out, "results$results$stats", fixed = TRUE, all = FALSE)
  expect_identical(readBin(attr(results, "plotFiles")[[1]], "raw", 4), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  expect_identical(list.files(tempdir(), "^messages-"), before)
})
