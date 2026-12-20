#' Run an analysis and print a short text summary
#'
#' Runs an analysis the way an agent or a script needs it: no HTML output is made and no browser opens.
#' The status, errors, tables and plots are printed as short text instead.
#'
#' @details The text stays below about `maxChars` characters, however large the output is, so that it does
#'   not fill the context of an agent. If not everything fits, some elements of each kind are printed, and
#'   the others are counted and named, with their errors. Long cells, notes and texts are cut, and so are
#'   the columns of very wide tables. Use `show` to print only the elements you need. Messages of the
#'   analysis are printed once each, at most ten; `attr(results, "messages")` has all of them.
#'
#' @param name,dataset,options,datasets The analysis, its data and its options, as in [runAnalysis()].
#' @param jaspFile Optional path to a .jasp file. Without `syntax`, its analysis number `analysis` is
#'   run with the data and options saved in it, as in [runAnalysisFromJaspFile()]. With `syntax`, the
#'   file gives the data.
#' @param analysis Which analysis of `jaspFile`: its position or its name.
#' @param syntax Optional call of the R wrapper of an analysis, as in [runAnalysisSyntax()]. The data are
#'   given in this call, or come from `jaspFile`.
#' @param plotDir Optional folder to save the plots in as PNG files, to look at them. Files that are already in
#'   the folder are kept.
#' @param show Print only the elements with this text in their path, their title or the title of a container they
#'   are in, for example `"descriptives"`. With several texts, the elements that have any of them.
#' @param maxRows How many rows of each table to print.
#' @param maxChars How many characters to print, approximately. `Inf` prints everything in full, except for
#'   the rows beyond `maxRows`. Numbers always have five significant digits.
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
#' print(results, show = "descriptives", maxRows = 50)
#'
#' agentRunAnalysis(jaspFile = examplePath("Kitchen Rolls.jasp", source = "library"))
#' agentRunAnalysis(syntax = jaspTTests::TTestOneSample(data = mtcars, dependent = ~ mpg))
#'
#' view(results) # opens the output for a person
#' }
#' @export
agentRunAnalysis <- function(name, dataset = NULL, options, datasets = NULL, jaspFile = NULL, analysis = 1L,
                             syntax, plotDir = NULL, show = NULL, maxRows = 10L, maxChars = 8000L) {
  fromFile <- !is.null(jaspFile)
  if (!missing(syntax) && (!missing(options) || !is.null(dataset) || !is.null(datasets)))
    stop("`syntax` gives the options and the data (or `jaspFile` the data), so leave out `options`, `dataset` and `datasets`", call. = FALSE)
  if (fromFile && (!missing(options) || !is.null(dataset) || !is.null(datasets)))
    stop("`jaspFile` gives the data and the options, so leave out `options`, `dataset` and `datasets`", call. = FALSE)

  messages <- withr::local_tempfile(pattern = "messages-")
  results <- withMessagesInFile(messages, {
    if (!missing(syntax))
      runAnalysisSyntax(syntax, jaspFile = jaspFile, view = FALSE, quiet = TRUE)
    else if (fromFile)
      runAnalysisFromJaspFile(jaspFile, analysis, view = FALSE, quiet = TRUE)
    else # runAnalysis() takes a missing name from the options
      runAnalysis(name, dataset, options, view = FALSE, quiet = TRUE, datasets = datasets)
  }, finally = printMessages(messages))

  files <- if (is.null(plotDir)) character() else saveResultPlots(names(results$state$figures), plotDir)
  results <- structure(results, class = "jaspAgentRunResults", plotFiles = files, messages = readMessages(messages))
  print(results, show = show, maxRows = maxRows, maxChars = maxChars)
  invisible(results)
}

# Runs `code` while messages, and the errors that try() prints, go to a file. `finally` runs in any case.
withMessagesInFile <- function(path, code, finally = NULL) {
  withr::local_options(jaspTools.messagesInFile = TRUE) # for runQuietly()
  connection <- file(path, open = "a", encoding = "UTF-8")
  previous <- getConnection(sink.number(type = "message"))
  sink(connection, type = "message")
  on.exit({
    sink(previous, type = "message")
    close(connection)
    finally
  }, add = TRUE)
  force(code)
}

readMessages <- function(path) {
  lines <- trimws(readLines(path, warn = FALSE, encoding = "UTF-8"), "right")
  unique(lines[nzchar(lines)])
}

printMessages <- function(path, max = 10L) {
  lines <- readMessages(path)
  if (!length(lines)) return()
  cat("Messages:", paste0("  ", shorten(utils::head(lines, max), 200L)), sep = "\n")
  if (length(lines) > max)
    cat("  ... ", length(lines) - max, " more\n", sep = "")
}

#' @param x Results from [agentRunAnalysis()].
#' @param ... Not used.
#' @rdname agentRunAnalysis
#' @export
print.jaspAgentRunResults <- function(x, show = NULL, maxRows = 10L, maxChars = 8000L, ...) {
  cat("== Analysis Results == status: ", x$status, "\n", sep = "")
  if (!is.null(x$results$errorMessage))
    cat(shorten(htmlToText(x$results$errorMessage), maxChars / 4), "\n", sep = "")

  elements <- describeResultElements(x$results, "results$results", attr(x, "plotFiles"), maxRows, cut = is.finite(maxChars))
  if (!is.null(show)) {
    matches  <- function(element) any(unlist(lapply(tolower(show), grepl, tolower(element$searched), fixed = TRUE)))
    elements <- Filter(matches, elements)
    if (!length(elements)) cat("No element has \"", paste(show, collapse = "\" or \""), "\" in its title or path.\n", sep = "")
  }

  shown <- fitsInto(elements, maxChars)
  for (element in elements[shown]) cat("", cutLines(element$text, maxChars), sep = "\n")
  printOmittedElements(elements[!shown])
  invisible(x)
}

# Which elements to print with at most `maxChars` characters: the first of each kind in every container, then the
# second ones, and so on, as long as they fit. One element is always printed, if necessary cut by cutLines().
fitsInto <- function(elements, maxChars) {
  size  <- vapply(elements, function(element) sum(nchar(element$text) + 1), 0)
  if (sum(size) <= maxChars) return(rep(TRUE, length(elements)))

  kind  <- vapply(elements, function(element) paste(element$parent, element$type), "")
  place <- stats::ave(seq_along(kind), kind, FUN = seq_along)
  shown <- logical(length(elements))
  for (i in order(place)) {
    if (!any(shown) || sum(size[shown]) + size[i] <= maxChars)
      shown[i] <- TRUE
  }
  shown
}

# The first lines of `text` with at most `maxChars` characters, but at least the start of its first line.
cutLines <- function(text, maxChars) {
  fits <- cumsum(nchar(text) + 1) <= maxChars
  if (all(fits)) return(text)

  fits[1L] <- TRUE
  c(shorten(text[fits], maxChars), if (!all(fits)) paste0("  ... ", sum(!fits), " more lines. Increase maxChars to print them"))
}

printOmittedElements <- function(elements) {
  if (!length(elements)) return()

  cat("\nNot printed, because the output is large. Use show = \"<part of a title or path>\" to print these:\n")
  kinds <- split(elements, factor(vapply(elements, function(element) paste0(element$type, "s in ", element$parent), "")))
  for (kind in utils::head(names(kinds), 10L)) {
    keys <- vapply(kinds[[kind]], `[[`, "", "name")
    cat("  ", length(keys), " ", shorten(kind, 200L), ": ", shorten(paste(utils::head(keys, 3L), collapse = ", "), 200L),
        if (length(keys) > 3L) ", ...", "\n", sep = "")
  }
  if (length(kinds) > 10L)
    cat("  ", sum(lengths(kinds[-(1:10)])), " more in ", length(kinds) - 10L, " other places\n", sep = "")

  errors <- sort(table(unlist(lapply(elements, `[[`, "error"))), decreasing = TRUE)
  for (message in utils::head(names(errors), 5L))
    cat("  ERROR in ", errors[[message]], " of them: ", shorten(message, 200L), "\n", sep = "")
  if (length(errors) > 5L)
    cat("  and ", length(errors) - 5L, " other errors\n", sep = "")
}

# A flat list with every table, plot and text below `elements`: its type, path, error, the text to print, and the texts
# that `show` searches: its path, its title and the titles of the containers it is in.
describeResultElements <- function(elements, path, plotFiles, maxRows, cut = TRUE, containers = character()) {
  limit <- function(x, max) if (cut) shorten(x, max) else x
  out   <- list()
  for (name in setdiff(names(elements), c(".meta", "name", "errorMessage"))) {
    element <- elements[[name]]
    if (!is.list(element)) next
    at    <- paste0(path, "$", if (make.names(name) == name) name else paste0("`", gsub("([`\\\\])", "\\\\\\1", name), "`"))
    full  <- htmlToText(element[["title"]])
    title <- limit(full, 80L)
    error <- element[["error"]] # exact, because plots also have fields that start with "error"
    error <- if (is.list(error) || isTRUE(error)) limit(htmlToText(if (is.list(error)) error$errorMessage), 500L)
    if (identical(error, "")) error <- "(no message)"
    inner <- if (!is.null(element[["collection"]]))
      describeResultElements(element[["collection"]], paste0(at, "$collection"), plotFiles, maxRows, cut, c(containers, full))

    if (!is.null(inner) && is.null(error)) {
      out <- c(out, inner)
      next
    }
    type <- if (!is.null(inner)) "container"
      else if (!is.null(element[["schema"]])) "table"
      else if (!is.null(element[["rawtext"]])) "text"
      else if (!is.null(element[["width"]])) "plot"
      else "other"
    file <- if (type == "plot") plotFiles[as.character(element[["data"]])]
    text <- c(
      paste0("[", type, "] ", if (nzchar(title)) paste0("\"", title, "\"  "), at),
      if (!is.null(error)) paste0("  ERROR: ", error),
      switch(type,
        table = describeResultTable(element, maxRows, limit, maxWidth = if (cut) 200L else Inf, maxNotes = if (cut) 5L else Inf),
        text  = limit(htmlToText(element[["rawtext"]]), 500L),
        plot  = if (length(file) && !is.na(file)) paste0("  saved: ", file))
    )
    out <- c(out, list(list(type = type, name = name, parent = path, error = error, text = text, searched = c(at, full, containers))), inner)
  }
  out
}

describeResultTable <- function(table, maxRows, limit, maxWidth, maxNotes) {
  rows    <- table[["data"]]
  columns <- vapply(table[["schema"]]$fields, `[[`, "", "name")
  notes   <- vapply(table[["footnotes"]], function(note) trimws(paste(htmlToText(note$symbol), htmlToText(note$text))), "")
  notes   <- c(limit(utils::head(notes, maxNotes), 300L), if (length(notes) > maxNotes) paste("...", length(notes) - maxNotes, "more notes"))
  if (!length(rows) || !length(columns))
    return(paste0("  ", c("(no rows)", notes)))

  shown <- utils::head(rows, maxRows)
  cells <- lapply(columns, function(column) format(c(column, vapply(shown, function(row) limit(cellText(row[[column]]), 40L), ""))))
  fits  <- cumsum(nchar(vapply(cells, `[[`, "", 1L), "width") + 1L) <= maxWidth
  fits[1L] <- TRUE
  below <- c(
    if (length(rows) > length(shown)) paste("...", length(rows) - length(shown), "more rows"),
    if (!all(fits)) paste0("... ", sum(!fits), " more columns: ", limit(paste(columns[!fits], collapse = ", "), 200L)),
    notes
  )
  c(trimws(paste0("  ", do.call(paste, cells[fits])), "right"), if (length(below)) paste0("  ", below))
}

cellText <- function(value) {
  if (is.list(value) && "value" %in% names(value)) # a typed cell of a mixed column
    value <- value$value
  if (is.numeric(value) && length(value) == 1L)
    return(format(value, digits = 5))
  # with its tags, because <b> can also be the name of a column
  gsub("\n", " ", decodeEntities(paste(unlist(value), collapse = ", ")), fixed = TRUE)
}

shorten <- function(x, max) ifelse(nchar(x) > max, paste0(substr(x, 1L, max - 3L), "..."), x)

# The HTML tags that analyses use, with their attributes. Other text in angle brackets can be the name of a column.
htmlTag <- paste0("</?(a|b|br|center|code|div|em|font|h[1-6]|hr|i|img|li|ol|p|pre|small|span|strong|sub|sup|table|tbody|td|th|thead|tr|tt|u|ul)",
                  "(\\s+[a-z-]+\\s*=\\s*(\"[^\"]*\"|'[^']*'|[^\\s\"'>]+))*\\s*/?>")

htmlToText <- function(x) {
  x <- gsub("<br ?/?>|</div>|</p>|</li>", "\n", paste(x, collapse = ""))
  trimws(decodeEntities(gsub(htmlTag, "", x, perl = TRUE, ignore.case = TRUE)))
}

decodeEntities <- function(x) {
  for (entity in list(c("&nbsp;", " "), c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"), c("&amp;", "&")))
    x <- gsub(entity[1L], entity[2L], x, fixed = TRUE)
  x
}

# The PNG files of the plots, as JASP draws them, by the name of each plot in the results. R deletes the originals when
# it ends. They get numbers that are free in the folder, so that the files of an earlier run stay as they are.
saveResultPlots <- function(plots, plotDir, from = getTempOutputLocation("html")) {
  dir.create(plotDir, recursive = TRUE, showWarnings = FALSE)
  plotDir <- normalizePath(plotDir, winslash = "/", mustWork = TRUE)
  files   <- file.path(plotDir, sprintf("plot-%d.png", seq_len(length(plots) + length(list.files(plotDir)))))
  files   <- utils::head(files[!file.exists(files)], length(plots))
  saved   <- file.copy(file.path(from, plots), files)
  if (!all(saved))
    warning("Could not save these plots in ", plotDir, ": ", paste(plots[!saved], collapse = ", "), call. = FALSE)
  stats::setNames(files[saved], plots[saved])
}
