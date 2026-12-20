# Development version

* Agent test summaries and JSON logs retain test errors, including errors after a
  failed assertion. Analysis and test runs restore the caller's message connection.
* Set `options(jaspTools.checkUpdates = FALSE)` before loading jaspTools to skip
  GitHub version checks in pinned or offline environments.

* New `agentRunAnalysis()` runs an analysis for an agent or a script: it opens no
  browser, writes no HTML, and prints the status, errors, tables and plots with their
  path in the results as short text. `plotDir` saves the plots as PNG files and keeps
  those of earlier runs. The text stays below about 8,000 characters (`maxChars`),
  however large the output is, and `show` selects elements by their path or title.
* `agentTestAll()` and `agentTestAnalysis()` write the messages of the analyses to a file
  next to the log, also with the second edition of testthat, and print at most 20
  failed tests.
* New `acceptSnapshots()` accepts named snapshots without the review page, for an agent
  that is explicitly asked to accept changes.
* `agentTestAnalysis()` and `testAnalysis()` also find the regression tests of an
  analysis in `test-regression-*.R` and legacy examples in `test-example-*.R`.
* `view()` and `runAnalysis()` show the plots again: their PNG files, which jaspSyntax
  writes to its own folder, are copied next to the HTML page.
* Generated tests now call `examplePath(filename, source)` with an explicit
  source of `"library"`, `"verified"` or `"other"`. Existing tests can use
  the same call without regenerating their expected results.
* `makeTestsFromExamples()` requires exact source names and protects existing
  imported fixtures when `overwrite = FALSE`. It also stops if two inputs
  in the same source would generate the same test filename.
* `analysisOptions()` reports a missing `.jasp` file directly.
* `migrateSnapshotTests()` previews existing inline table tests across modules
  and converts supported comparisons after checking the original expectation
  and rerunning the rewritten file against its full-precision references.
* Generated table and HTML tests use external JSON and HTML snapshots.
  `expect_snapshot_table()` checks the complete JASP table, including typed
  cells, column order and footnotes. Existing inline tests remain supported.
  Continuous results use configurable per-cell numerical tolerances.
  Passing reruns retain the accepted values, including in unchanged cells
  of a table with other changes under review.
* `reviewSnapshots()` shows table, HTML and figure changes together.
  Tables open with JASP's default number formatting. Click once for
  full-precision differences, then cycle through the candidate and baseline.
  `agentTestAnalysis()` and `agentTestAll()` link the report from their results
  and logs. `applySnapshotReview()` applies exported decisions and returns
  comments for each reviewed snapshot.
* On the first local run, `expect_equal_plots()` fails and stages a
  `.new.svg` and, when available, a `.new.rds` plot structure for
  `reviewSnapshots()`. `manageTestPlots()` now opens the offline figure
  reviewer in place of `testthat::snapshot_review()`. Export decisions
  from the page and apply them with `applySnapshotReview()` to accept figures.
* jaspTools disables testthat snapshot pruning during module test runs.
  Delete obsolete references explicitly. When a module has accepted `.md`
  snapshots, `runModuleTestDir()` sets `TESTTHAT_PARALLEL=false` for that run
  to preserve the Markdown references.
* `runAnalysis()`, `runAnalysisFromJaspFile()` and `runAnalysisSyntax()` also
  work with a jaspBase whose `runWrappedAnalysis()` gives the results as R
  objects (with the results JSON in `jaspBase::resultsJson()`) instead of
  `jaspResults`.

# jaspTools 0.21.0

## Running analyses

* `runAnalysis()` runs the analysis through `jaspBase::runWrappedAnalysis()`, the function every R wrapper calls: the
  QML form of the analysis checks and encodes the options, and jaspBase gives the results back with the plain column
  names. jaspTools no longer encodes options or decodes results itself.
* New `runAnalysisFromJaspFile()` runs an analysis of a .jasp file again with the data and options saved in it, its
  options upgraded from the module version that saved the file. New `expect_equal_jasp_file()` compares the tables of
  such a run with the results saved in the file.
* New `runAnalysisSyntax()` runs a call of the R wrapper of an analysis (its R syntax, as JASP shows it), optionally on
  the data of a .jasp file, and gives the results as `runAnalysis()` does.
* `makeTestsFromExamples()` generates tests that run the R syntax of each analysis with `runAnalysisSyntax()` on the
  data of its .jasp file: the call of its R wrapper, with the options of the file upgraded to the version of the module
  (`jaspSyntax::analysisSyntax()`). An analysis without R wrapper is run with `runAnalysisFromJaspFile()` instead. The
  generator warns when an analysis no longer gives the results saved in its file.
* With a jaspBase before 0.20.6 (which the `renv.lock` of a module may still pin), `runAnalysis()` runs the analysis as
  before: jaspTools parses the options through the QML form, calls `jaspBase::runJaspResults()` and decodes the
  results. `runAnalysisSyntax()` decodes the results of the R wrapper itself then. `runAnalysisFromJaspFile()` needs
  jaspBase 0.20.6 or later. jaspBase is in `Suggests`, so installing
  jaspTools never replaces the jaspBase a module pins. The code for jaspBase before 0.16.4 (the separate jaspResults
  package) is removed.
* A module of `module.dirs` is also reinstalled when one of its QML files changes, as the analysis reads the form of
  the installed module.
* With `quiet = TRUE` (always inside tests) the warnings the QML form gives while it parses the options (an unknown
  option, the upgrade of options of an older module version) are no longer hidden.

## Breaking changes for module tests

* `analysisOptions(<file>.jasp)` gives the options as JASP saved them: a variables option is
  `list(value = ..., types = ...)` (with `optionKey` for the rows of a list), and there are no `x.types` options next to
  it any more. Tests that load options from a .jasp file and then set `options[["x.types"]]`, read `x.types`, or append
  to a variables option need updating; regenerating them with `makeTestsFromExamples()` gives tests that run
  the R syntax of the analysis instead. Options from `analysisOptions("<analysis>")` are not affected, and a test may
  still set `x.types` on those.
* `extractDatasetFromJASPFile()` gives nominal columns as factors and ordinal columns as ordered factors, with their
  levels in the order of the file (from jaspSyntax 1.4.3; character vectors before).
* `encodeOptionsAndDataset()` is deprecated: it gives the options and the dataset back unchanged, and `runAnalysis()`
  ignores its `encodedDataset` argument, so tests written as
  `encoded <- encodeOptionsAndDataset(options, dataset); runAnalysis(name, encoded$dataset, encoded$options, encodedDataset = TRUE)`
  still run. New tests call `runAnalysis(name, dataset, options)`.
* The unused internals `approxMatch()`, `fixRNGForTesting()`, `getFilename()` and `devcat()` are removed.
