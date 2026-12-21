rowTables <- function() {
  list(
    .meta = list(list(name = "ttest", type = "table")),
    ttest = list(data = list(
      list(v1 = "a", v2 = "b", test = "Student", Statistic = -1.8, df = 99),
      list(v1 = "", v2 = "", test = "Wilcoxon", Statistic = 2006, df = ""),
      list(v1 = "c", v2 = "b", test = "Student", Statistic = 0.2, df = 99),
      list(v1 = NULL, v2 = NULL, test = "Wilcoxon", Statistic = 2651, df = NULL))),
    one = list(data = list(list(df = 49, t = 0.909))),
    group = list(title = "Group", collection = list(
      group_outer = list(collection = list(
        group_inner = list(data = list(list(k = "x", val = 1.5), list(k = "y", val = 2.5))))))),
    text = list(rawtext = "note", text = "<p>note</p>")
  )
}

# The cell each lookup picks, or NA when it must not pick one
rowCases <- function() {
  list(
    list(list(table = "ttest", row = list(v1 = "c", test = "Wilcoxon"), col = "Statistic"), 2651), # NULL keys filled down
    list(list(table = "ttest", row = list(v1 = "a", test = "Wilcoxon"), col = "Statistic"), 2006), # "" keys filled down
    list(list(table = "ttest", row = list(v1 = "a", test = "Student"), col = "Statistic"), -1.8),
    list(list(table = "ttest", row = list(test = "Wilcoxon"), col = "Statistic"), NA),             # two rows
    list(list(table = "ttest", row = list(test = "Student", v2 = "b"), col = "Statistic"), NA),    # two rows
    list(list(table = "ttest", row = list(v1 = "c", v2 = "b", df = 99), col = "Statistic"), NA),   # df filled down too
    list(list(table = "ttest", row = list(v1 = "C"), col = "Statistic"), NA),                      # text compares exactly
    list(list(table = "ttest", col = "Statistic"), NA),                                            # no row: four rows
    list(list(table = "one", col = "t"), 0.909),                                                   # no row: the only row
    list(list(table = "one", row = list(df = 49L), col = "t"), 0.909),
    list(list(table = "one", row = list(df = "49"), col = "t"), 0.909),                            # "49" = 49.0
    list(list(table = "one", row = list(df = 48.9999), col = "t"), NA),
    list(list(table = "group_inner", row = list(k = "y"), col = "val"), 2.5),                      # in nested containers
    list(list(table = "one", col = "nope"), NA),                                                   # no such column
    list(list(table = "text", col = "t"), NA),                                                     # not a table
    list(list(table = "nope", col = "t"), NA),                                                     # no such table
    list(list(table = ".meta", col = "name"), NA)
  )
}

# Per value: did its expectation pass?
passed <- function(...) {
  outcomes <- logical(0)
  withCallingHandlers(expect_reference_values(...), expectation = function(e) {
    outcomes <<- c(outcomes, inherits(e, "expectation_success"))
    invokeRestart("continue_test")
  })
  outcomes
}

test_that("a cell is found by its table, row and column, in both shapes of table data", {
  rows <- rowTables()
  # jsonlite gives table data as a data frame, with NA for missing cells
  frames <- jsonlite::fromJSON(jsonlite::toJSON(rows, auto_unbox = TRUE, null = "null"), simplifyVector = TRUE)
  expect_s3_class(frames$ttest$data, "data.frame")

  for (results in list(rows, frames, list(status = "complete", results = rows))) {
    for (case in rowCases()) {
      found <- findTableValue(results, case[[1L]])
      info <- paste(names(unlist(case[[1L]])), unlist(case[[1L]]), collapse = " ")
      if (is.na(case[[2L]])) {
        expect_null(found$value, info = info)
        expect_type(found$problem, "character")
      } else {
        expect_null(found$problem, info = info)
        expect_equal(found$value, case[[2L]], info = info)
      }
    }
  }
})

test_that("tableValue gives the cell or says why there is none", {
  results <- list(status = "complete", results = rowTables())
  expect_identical(tableValue(results, "one", col = "t"), 0.909)
  expect_identical(tableValue(results, "ttest", c(v1 = "a", test = "Student"), "test"), "Student")
  expect_error(tableValue(results, "ttest", col = "Statistic"), "has 4 rows; give `row`")
  expect_error(tableValue(results, "ttest", list(test = "Wilcoxon"), "Statistic"), "2 rows of table ttest match test = Wilcoxon")
  expect_error(tableValue(results, "nope", col = "t"), "no table nope")
  expect_error(tableValue(results, "one", col = "nope"), "no column nope; its columns are df, t")
  expect_error(tableValue(results, c("one", "ttest"), col = "t"), "single name")
})

test_that("the value of a mixed cell is read", {
  results <- list(stats = list(data = list(
    list(Variable = list(value = "Data", format = ""), Mean = list(value = 3, format = "sf:4")))))
  expect_identical(tableValue(results, "stats", list(Variable = "Data"), "Mean"), 3)
})

test_that("reference values are compared one by one within the tolerance", {
  results <- list(status = "complete", results = rowTables())
  values <- list(
    list(name = "t", table = "one", col = "t", ref = 0.909, sources = c("R", "SPSS")),
    list(table = "one", col = "df", ref = 49),
    list(name = "W", table = "ttest", row = list(v1 = "a", test = "Wilcoxon"), col = "Statistic", ref = 2006.01))
  expect_identical(passed(results, values[1:2]), c(TRUE, TRUE))
  expect_identical(suppressMessages(expect_reference_values(results, values[1:2])), results)
  expect_identical(passed(results, values), c(TRUE, TRUE, FALSE))
  expect_failure(expect_reference_values(results, values[3L]),
                 "W [table ttest, row v1 = a, test = Wilcoxon, column Statistic] is 2006; the reference value is 2006.01",
                 fixed = TRUE)
  expect_identical(passed(results, values, tolerance = 1e-5), c(TRUE, TRUE, TRUE))
  values[[3L]]$tolerance <- 1e-5
  expect_identical(passed(results, values), c(TRUE, TRUE, TRUE))

  checks <- checkReferenceValues(results, referenceValues(values), 0)
  expect_identical(vapply(checks, "[[", NA, "ok"), c(TRUE, TRUE, TRUE))
  expect_identical(vapply(checks, "[[", 0, "value"), c(0.909, 49, 2006))
  expect_match(checks[[1L]]$message, "(R, SPSS)", fixed = TRUE)
  expect_match(checks[[2L]]$message, "^df \\[table one, column df\\]")

  # A reference of zero is compared by the absolute difference
  zero <- list(list(data = list(list(x = 1e-9))))
  names(zero) <- "z"
  expect_success(expect_reference_values(zero, list(table = "z", col = "x", ref = 0)))
  expect_failure(expect_reference_values(zero, list(table = "z", col = "x", ref = 0), tolerance = 1e-12))
})

test_that("a missing cell, a text cell and a failed analysis fail the expectation", {
  results <- list(status = "complete", results = rowTables())
  expect_failure(expect_reference_values(results, list(table = "nope", col = "t", ref = 1)), "no table nope")
  expect_failure(expect_reference_values(results, list(table = "ttest", row = list(v1 = "a", test = "Student"),
                                                       col = "test", ref = 1)), "is Student, not a number")
  expect_failure(expect_reference_values(results, list(table = "ttest", row = list(v1 = "a", test = "Wilcoxon"),
                                                       col = "df", ref = 1)), "not a number")
  failed <- list(status = "validationError", results = list(errorMessage = "Invalid input"))
  expect_failure(expect_reference_values(failed, list(table = "one", col = "t", ref = 1)),
                 "The analysis failed: Invalid input")
})

test_that("reference values are read from lists and data frames and checked", {
  frame <- data.frame(name = c("t", "W"), table = c("one", "ttest"), col = c("t", "Statistic"), ref = c(0.909, 2006),
                      stringsAsFactors = TRUE)
  frame$row <- list(NULL, list(v1 = "a", test = "Wilcoxon"))
  frame$sources <- list(c("R", "SAS"), NA)
  values <- referenceValues(frame)
  expect_identical(values[[1L]], list(name = "t", table = "one", row = NULL, col = "t", ref = 0.909,
                                      sources = c("R", "SAS"), tolerance = NULL))
  expect_identical(values[[2L]]$row, list(v1 = "a", test = "Wilcoxon"))
  expect_identical(values[[2L]]$sources, character(0))
  expect_identical(passed(rowTables(), frame), c(TRUE, TRUE))
  expect_success(expect_reference_values(rowTables(), data.frame(table = "one", col = "t", ref = 0.909)))

  expect_error(referenceValues(list()), "at least one reference value")
  expect_error(referenceValues(list(list(table = "one", col = "t", ref = "a"))), "Reference value 1: `ref` must be a single number")
  expect_error(referenceValues(list(list(name = "t", table = "one", ref = 1))), "Reference value \"t\": `col`")
  expect_error(referenceValues(list(list(table = "one", col = "t", ref = 1, reference = 2))), "unknown field reference")
  expect_error(referenceValues(list(list(table = "one", col = "t", ref = 1, row = list("a")))), "`row` must name")
  expect_error(referenceValues(list(list(table = "one", col = "t", ref = 1, tolerance = -1))), "`tolerance`")
  expect_error(expect_reference_values(rowTables(), list(table = "one", col = "t", ref = 1), tolerance = NA), "`tolerance`")
})
