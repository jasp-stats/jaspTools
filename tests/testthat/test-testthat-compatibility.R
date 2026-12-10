test_that("testthat exposes the snapshot file hooks used by preserveSnapshotReferences", {
  # write_snaps and read_snaps are called positionally. New optional arguments
  # after these are compatible. snapshot_cleanup is replaced by a variadic hook.
  ns <- asNamespace("testthat")
  expect_type(ns[["snapshot_cleanup"]], "closure")
  expect_identical(utils::head(names(formals(ns[["write_snaps"]])), 3L), c("snaps", "path", "delete"))
  expect_identical(utils::head(names(formals(ns[["read_snaps"]])), 1L), "path")
  path <- file.path(withr::local_tempdir(), "example.md")
  entries <- list(Example = "Output\n  1")
  ns[["write_snaps"]](entries, path, FALSE)
  expect_identical(ns[["read_snaps"]](path), entries)
})

test_that("testthat exposes the reporter hooks used by plot-only runs and snapshot expectations", {
  reporter <- utils::getFromNamespace("SnapshotReporter", "testthat")
  expect_s3_class(reporter, "R6ClassGenerator")
  expect_type(reporter$public_methods$end_file, "closure")
  instance <- reporter$new(snap_dir = withr::local_tempdir())
  expect_type(instance$is_active, "closure")
  expect_true(all(c("snap_dir", "file", "cur_snaps") %in% names(instance)))
})
