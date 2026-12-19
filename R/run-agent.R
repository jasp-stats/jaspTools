#' Run an analysis and print a short text summary
#'
#' Runs an analysis the way an agent or a script needs it: no HTML output is made, no browser opens,
#' and the messages of the analysis are hidden. The status, errors, tables and plots are printed as
#' short text instead.
#'
#' @param name,dataset,options,datasets The analysis, its data and its options, as in [runAnalysis()].
#' @param jaspFile Optional path to a .jasp file. Without `syntax`, its analysis number `analysis` is
#'   run with the data and options saved in it, as in [runAnalysisFromJaspFile()]. With `syntax`, the
#'   file gives the data.
#' @param analysis Which analysis of `jaspFile`: its position or its name.
#' @param syntax Optional call of the R wrapper of an analysis, as in [runAnalysisSyntax()].
#' @param plotDir Optional folder to save the plots in as PNG files, to look at them.
#' @param maxRows How many rows of each table to print.
#'
#' @return The results, as [runAnalysis()] gives them, invisibly. Print them to see the summary again.
#'   To show the results to a person, as JASP shows them, call [view()] on them.
#' @seealso [agentTestAnalysis()] to run the tests of an analysis.
#' @examples
#' \dontrun{
#' options <- analysisOptions("BinomialTest")
#' options$variables <- "contBinom"
#' results <- agentRunAnalysis("BinomialTest", "debug.csv", options)
#'
#' agentRunAnalysis(jaspFile = examplePath("Kitchen Rolls.jasp", source = "library"))
#' agentRunAnalysis(syntax = jaspTTests::TTestOneSample(data = mtcars, dependent = ~ mpg))
#'
#' view(results) # opens the output for a person
#' }
#' @export
agentRunAnalysis <- function(name, dataset = NULL, options, datasets = NULL, jaspFile = NULL, analysis = 1L,
                             syntax, plotDir = NULL, maxRows = 10L) {
  fromFile <- !is.null(jaspFile)
  if (!missing(syntax) && !missing(options))
    stop("Give either `syntax` or `options`, not both", call. = FALSE)
  if (fromFile && (!missing(options) || !is.null(dataset) || !is.null(datasets)))
    stop("`jaspFile` gives the data and the options, so leave out `options`, `dataset` and `datasets`", call. = FALSE)

  results <- if (!missing(syntax))
    runAnalysisSyntax(syntax, jaspFile = jaspFile, view = FALSE, quiet = TRUE)
  else if (fromFile)
    runAnalysisFromJaspFile(jaspFile, analysis, view = FALSE, quiet = TRUE)
  else # runAnalysis() takes a missing name from the options
    runAnalysis(name, dataset, options, view = FALSE, quiet = TRUE, datasets = datasets)

  files <- if (is.null(plotDir)) character() else saveResultPlots(names(results$state$figures), plotDir)
  results <- structure(results, class = "jaspAgentRunResults", plotFiles = files)
  print(results, maxRows = maxRows)
  invisible(results)
}

#' @param x Results from [agentRunAnalysis()].
#' @param ... Not used.
#' @rdname agentRunAnalysis
#' @export
print.jaspAgentRunResults <- function(x, maxRows = 10L, ...) {
  cat("== Analysis Results == status: ", x$status, "\n", sep = "")
  if (!is.null(x$results$errorMessage))
    cat(htmlToText(x$results$errorMessage), "\n", sep = "")

  printResultElements(x$results, "results$results", attr(x, "plotFiles"), maxRows)
  invisible(x)
}

# Prints every table, plot and HTML element below `elements`, each with the path to it in the results.
printResultElements <- function(elements, path, plotFiles, maxRows) {
  for (name in setdiff(names(elements), c(".meta", "name", "errorMessage"))) {
    element <- elements[[name]]
    if (!is.list(element)) next
    at <- paste0(path, "$", if (make.names(name) == name) name else paste0("`", name, "`"))

    if (!is.null(element[["collection"]])) {
      printResultError(element, at)
      printResultElements(element[["collection"]], paste0(at, "$collection"), plotFiles, maxRows)
    } else if (!is.null(element[["schema"]])) {
      cat("\n[table] ", elementTitle(element), "  ", at, "\n", sep = "")
      printResultError(element)
      printResultTable(element, maxRows)
    } else if (!is.null(element[["rawtext"]])) {
      cat("\n[text] ", at, "\n", htmlToText(element[["rawtext"]]), "\n", sep = "")
    } else if (!is.null(element[["width"]])) {
      file <- plotFiles[as.character(element[["data"]])]
      cat("\n[plot] ", elementTitle(element), "  ", at, "\n", sep = "")
      printResultError(element)
      if (length(file) && !is.na(file)) cat("  saved: ", file, "\n", sep = "")
    } else {
      cat("\n[other] ", at, "\n", sep = "")
    }
  }
}

elementTitle <- function(element)
  if (length(element[["title"]]) && nzchar(element[["title"]])) paste0('"', htmlToText(element[["title"]]), '"') else "(no title)"

printResultError <- function(element, at = NULL) {
  error <- element[["error"]] # exact, because plots also have fields that start with "error"
  if (is.list(error) || isTRUE(error))
    cat(if (!is.null(at)) paste0("\n[container] ", at, "\n"), "  ERROR: ", htmlToText(if (is.list(error)) error$errorMessage), "\n", sep = "")
}

printResultTable <- function(table, maxRows) {
  rows    <- table[["data"]]
  columns <- vapply(table[["schema"]]$fields, `[[`, "", "name")
  if (length(rows) && length(columns)) {
    shown <- rows[seq_len(min(length(rows), maxRows))]
    cells <- lapply(columns, function(column) vapply(shown, function(row) cellText(row[[column]]), ""))
    out   <- as.data.frame(cells, col.names = columns, check.names = FALSE, fix.empty.names = FALSE)
    print(out, row.names = FALSE, right = FALSE)
    if (length(rows) > length(shown))
      cat("  ... ", length(rows) - length(shown), " more rows\n", sep = "")
  } else {
    cat("  (no rows)\n")
  }
  for (note in table[["footnotes"]])
    cat("  ", trimws(paste(htmlToText(note$symbol), htmlToText(note$text))), "\n", sep = "")
}

cellText <- function(value) {
  if (is.list(value) && "value" %in% names(value)) # a typed cell of a mixed column
    value <- value$value
  if (is.numeric(value))
    return(format(value, digits = 5))
  htmlToText(paste(unlist(value), collapse = ", "))
}

htmlToText <- function(x) {
  x <- gsub("<br ?/?>|</div>|</p>|</li>", "\n", paste(x, collapse = ""))
  x <- gsub("<[A-Za-z/][^>]*>", "", x)
  for (entity in list(c("&nbsp;", " "), c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"), c("&amp;", "&")))
    x <- gsub(entity[1L], entity[2L], x, fixed = TRUE)
  trimws(x)
}

# The PNG files of the plots, as JASP draws them, by the name of each plot in the results. R deletes the originals when
# it ends.
saveResultPlots <- function(plots, plotDir, from = getTempOutputLocation("html")) {
  plots <- plots[file.exists(file.path(from, plots))]
  dir.create(plotDir, recursive = TRUE, showWarnings = FALSE)
  files <- file.path(normalizePath(plotDir, winslash = "/", mustWork = TRUE), sprintf("plot-%d.png", seq_along(plots)))
  file.copy(file.path(from, plots), files, overwrite = TRUE)
  stats::setNames(files, plots)
}
