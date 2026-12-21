#' Read one cell of a results table
#'
#' Finds a table in the results of an analysis by its name and gives the value
#' of one cell. The name is the one the analysis gave the table
#' (`jaspResults[["ttest"]]` is `"ttest"`), wherever it is nested in containers.
#'
#' The row is chosen by its cells:
#' * without `row`, the table must have exactly one row;
#' * a blank cell of a column in `row` takes the value of the row above, as
#'   JASP shows grouped rows. `list(v1 = "contNormal", test = "Wilcoxon")`
#'   finds the Wilcoxon row under the Student row of that variable;
#' * a cell and a value that both read as numbers are compared as numbers, so
#'   `list(df = 49)` matches `49.0`.
#'
#' @param results The results of an analysis, as [runAnalysis()] returns them,
#'   or their `results` element.
#' @param table Name of the table.
#' @param row Named list or vector of cell values that together identify one
#'   row, for example `list(v = "contNormal")`. Leave out for a table with one
#'   row.
#' @param col Name of the column.
#' @return The value of the cell. An error when the table, the column or a
#'   single matching row is not found.
#' @seealso [expect_reference_values()]
#' @examples
#' \dontrun{
#' options <- analysisOptions("TTestOneSample")
#' options$dependent <- "contNormal"
#' results <- runAnalysis("TTestOneSample", "debug.csv", options, view = FALSE)
#' tableValue(results, "ttest", row = list(v = "contNormal"), col = "t")
#' }
#' @export
tableValue <- function(results, table, row = NULL, col) {
  found <- findTableValue(results, list(table = table, row = row, col = col))
  if (!is.null(found$problem))
    stop(found$problem, call. = FALSE)
  found$value
}

#' Compare results with independent reference values
#'
#' Checks cells of the tables of an analysis against reference values that
#' were obtained elsewhere (R, SPSS, SAS, Minitab, a textbook). Each value is
#' its own expectation, so a failure names the value that differs.
#' [makeVerifiedTest()] writes tests that use this expectation.
#'
#' @param results The results of an analysis, as [runAnalysis()] returns them.
#' @param values The reference values: a list with one named list per value,
#'   or a data frame with one row per value. The fields are
#'   * `table`, `col` and optionally `row`: the cell, as in [tableValue()];
#'   * `ref`: the reference value, a number;
#'   * `name` (optional): a label for the value in failure messages;
#'   * `sources` (optional): where the reference comes from, for example
#'     `c("R", "SPSS")`;
#'   * `tolerance` (optional): a tolerance for this value alone.
#' @param tolerance Numerical tolerance, as in [all.equal()]: the difference
#'   relative to the reference value, or the absolute difference for a
#'   reference value of zero.
#' @return `results`, invisibly.
#' @examples
#' \dontrun{
#' options <- analysisOptions("TTestOneSample")
#' options$dependent <- "V1"
#' options$testValue <- 3
#' results <- runAnalysis("TTestOneSample", "OSTT.csv", options)
#' expect_reference_values(results, list(
#'   list(name = "t",  table = "ttest", row = list(v = "V1"), col = "t",  ref = 20, sources = c("R", "SPSS")),
#'   list(name = "df", table = "ttest", row = list(v = "V1"), col = "df", ref = 99)
#' ))
#' }
#' @export
expect_reference_values <- function(results, values, tolerance = 1e-6) {
  values <- referenceValues(values)
  if (isTRUE(results[["status"]] %in% c("error", "fatalError", "validationError")))
    testthat::fail(paste(c("The analysis failed:", results[["results"]][["errorMessage"]]), collapse = " "))
  else
    for (check in checkReferenceValues(results, values, tolerance))
      testthat::expect(check$ok, check$message)
  invisible(results)
}

# ---- the reference values ----------------------------------------------------

# The values as a list of list(name, table, row, col, ref, sources, tolerance), checked.
referenceValues <- function(values) {
  if (is.data.frame(values))
    values <- lapply(seq_len(nrow(values)), function(i) lapply(as.list(values), function(column) {
      cell <- column[[i]]
      if (is.factor(cell)) as.character(cell) else cell
    }))
  # A single value given as list(table = ..., col = ..., ref = ...)
  if (is.list(values) && !is.null(names(values)) && all(c("table", "col", "ref") %in% names(values)))
    values <- list(values)
  if (!is.list(values) || !length(values))
    stop("`values` must hold at least one reference value: a list of lists or a data frame with the fields ",
         "table, col and ref.", call. = FALSE)

  lapply(seq_along(values), function(i) {
    value <- values[[i]]
    label <- function() if (isSingleString(value[["name"]])) paste0('"', value[["name"]], '"') else as.character(i)
    bad <- function(...) stop("Reference value ", label(), ": ", ..., call. = FALSE)
    if (!is.list(value) || is.null(names(value)))
      bad("must be a named list")
    unknown <- setdiff(names(value), c("name", "table", "row", "col", "ref", "sources", "tolerance"))
    if (length(unknown))
      bad("unknown field ", paste(unknown, collapse = ", "))
    for (field in c("table", "col"))
      if (!isSingleString(value[[field]]))
        bad("`", field, "` must be a single name")

    ref <- unlist(value[["ref"]])
    if (!is.numeric(ref) || length(ref) != 1L || is.na(ref))
      bad("`ref` must be a single number")

    row <- value[["row"]]
    if (length(row) == 1L && is.null(names(row)) && is.list(row) && is.list(row[[1L]]))
      row <- row[[1L]] # the cell of a data frame list column
    row <- if (length(row) && !all(is.na(unlist(row)))) as.list(row)
    if (length(row) && (is.null(names(row)) || any(!nzchar(names(row))) || any(lengths(row) != 1L)))
      bad("`row` must name one value per column, such as list(v = \"V1\"); leave it out for a table with one row")

    tolerance <- unlist(value[["tolerance"]])
    tolerance <- if (length(tolerance) && !all(is.na(tolerance))) tolerance
    if (!is.null(tolerance) && (!is.numeric(tolerance) || length(tolerance) != 1L || tolerance < 0))
      bad("`tolerance` must be a single number that is not negative")

    sources <- as.character(unlist(value[["sources"]]))
    name <- value[["name"]]
    list(name = if (isSingleString(name)) as.character(name) else value[["col"]], table = as.character(value[["table"]]),
         row = row, col = as.character(value[["col"]]), ref = as.numeric(ref),
         sources = sources[!is.na(sources) & nzchar(sources)], tolerance = tolerance)
  })
}

isSingleString <- function(x) {
  (is.character(x) || is.factor(x)) && length(x) == 1L && !is.na(x) && nzchar(as.character(x))
}

# Per value list(ok, message, value): does the cell hold the reference value?
checkReferenceValues <- function(results, values, tolerance = 1e-6) {
  if (!is.numeric(tolerance) || length(tolerance) != 1L || is.na(tolerance) || tolerance < 0)
    stop("`tolerance` must be a single number that is not negative.", call. = FALSE)

  lapply(values, function(value) {
    tol <- if (is.null(value$tolerance)) tolerance else value$tolerance
    sources <- if (length(value$sources)) paste0(" (", paste(value$sources, collapse = ", "), ")") else ""
    where <- paste0(value$name, " [", describeTableCell(value), "]")
    found <- findTableValue(results, value)
    if (!is.null(found$problem))
      return(list(ok = FALSE, value = NA_real_, message = paste0(where, ": ", found$problem)))

    cell <- found$value
    number <- if (length(cell) == 1L) suppressWarnings(as.numeric(cell)) else NA_real_
    if (is.na(number))
      return(list(ok = FALSE, value = NA_real_, message = paste0(
        where, " is ", paste(format(cell), collapse = ", "), ", not a number; the reference value is ",
        formatReference(value$ref), sources, ".")))

    ok <- isTRUE(all.equal(value$ref, number, tolerance = tol))
    list(ok = ok, value = number, message = paste0(
      where, " is ", formatReference(number), "; the reference value is ", formatReference(value$ref), sources,
      " (tolerance ", format(tol), ")."))
  })
}

formatReference <- function(x) format(x, digits = 15L)

describeTableCell <- function(value) {
  row <- if (length(value$row))
    paste0(", row ", paste(names(value$row), vapply(value$row, format, ""), sep = " = ", collapse = ", "))
  paste0("table ", value$table, row, ", column ", value$col)
}

# ---- the cell ------------------------------------------------------------------

# list(value, problem) for list(table, row, col); problem is NULL when one cell was found.
findTableValue <- function(results, value) {
  if (!isSingleString(value$table) || !isSingleString(value$col))
    stop("`table` and `col` must each be a single name.", call. = FALSE)
  # runAnalysis() gives list(status, results, state, ...); the tables are in `results`
  if (is.list(results) && is.list(results[["results"]]) && !is.null(results[["status"]]))
    results <- results[["results"]]

  node <- findResultsElement(results, value$table)
  if (is.null(node))
    return(list(value = NULL, problem = sprintf("the results have no table %s.", value$table)))
  if (!is.list(node) || !"data" %in% names(node))
    return(list(value = NULL, problem = sprintf("the element %s of the results is not a table.", value$table)))

  rows <- tableRows(node[["data"]])
  keys <- names(value$row)
  rows <- fillDownRowKeys(rows, keys)
  hits <- Filter(function(row) all(vapply(keys, function(key) sameCell(row[[key]], value$row[[key]]), logical(1L))),
                 rows)
  if (length(hits) != 1L)
    return(list(value = NULL, problem = if (length(keys))
      sprintf("%d rows of table %s match %s.", length(hits), value$table,
              paste(keys, vapply(value$row, format, ""), sep = " = ", collapse = ", "))
      else sprintf("table %s has %d rows; give `row` to pick one.", value$table, length(rows))))

  if (!value$col %in% names(hits[[1L]]))
    return(list(value = NULL, problem = sprintf(
      "table %s has no column %s; its columns are %s.", value$table, value$col,
      paste(names(hits[[1L]]), collapse = ", "))))
  list(value = cellValue(hits[[1L]][[value$col]]), problem = NULL)
}

# The element with this name: at the top level, else the first one in the containers, depth first.
findResultsElement <- function(results, name) {
  if (!is.list(results) || identical(name, ".meta"))
    return(NULL)
  if (!is.null(results[[name]]))
    return(results[[name]])
  for (key in setdiff(names(results), ".meta")) {
    child <- results[[key]]
    if (!is.list(child) || !is.list(child[["collection"]]))
      next
    hit <- findResultsElement(child[["collection"]], name)
    if (!is.null(hit))
      return(hit)
  }
  NULL
}

# The rows of a table as a list of named lists, whether the data are rows or a data frame.
tableRows <- function(data) {
  if (is.data.frame(data))
    return(lapply(seq_len(nrow(data)), function(i) lapply(as.list(data), function(column) column[[i]])))
  Filter(is.list, as.list(data))
}

# A cell of a mixed column is list(value, format, ...)
cellValue <- function(cell) {
  if (is.list(cell) && "value" %in% names(cell))
    cell <- cell[["value"]]
  unlist(cell)
}

isBlankCell <- function(cell) {
  cell <- cellValue(cell)
  length(cell) == 0L || (length(cell) == 1L && (is.na(cell) || identical(as.character(cell), "")))
}

fillDownRowKeys <- function(rows, keys) {
  last <- list()
  for (i in seq_along(rows)) for (key in keys) {
    if (isBlankCell(rows[[i]][[key]])) rows[[i]][key] <- list(last[[key]])
    else last[[key]] <- rows[[i]][[key]]
  }
  rows
}

sameCell <- function(cell, value) {
  cell <- cellValue(cell)
  value <- unlist(value)
  if (length(cell) != 1L || length(value) != 1L || is.na(cell) || is.na(value))
    return(FALSE)
  a <- suppressWarnings(as.numeric(cell))
  b <- suppressWarnings(as.numeric(value))
  if (!is.na(a) && !is.na(b))
    return(isTRUE(all.equal(a, b)))
  identical(as.character(cell), as.character(value))
}
