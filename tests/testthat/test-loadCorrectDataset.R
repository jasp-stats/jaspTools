# Data Library csv files moved from jasp-desktop's Resources/Data Sets into the modules (jasp-desktop#6213), so a
# dataset a test names is looked up in the examples of the module too.

localModule <- function(name = "jaspFakeModule", envir = parent.frame()) {
  modulePath <- file.path(withr::local_tempdir(.local_envir = envir), name)
  dir.create(file.path(modulePath, "inst", "examples"), recursive = TRUE)
  writeLines(c(paste("Package:", name), "Version: 0.1"), file.path(modulePath, "DESCRIPTION"))
  file.create(file.path(modulePath, "NAMESPACE"))
  file.create(file.path(modulePath, "inst", "Description.qml"))
  modulePath
}

localPkgOptions <- function(..., envir = parent.frame()) {
  options <- list(...)
  local_mocked_bindings(getPkgOption = function(name) options[[name]], .env = envir)
}

test_that("a dataset name is found in inst/examples of the module of module.dirs, before the data.dirs", {
  modulePath <- localModule()
  dataDir    <- withr::local_tempdir()
  utils::write.csv(data.frame(x = 1:3), file.path(modulePath, "inst", "examples", "Moved Data.csv"), row.names = FALSE)
  utils::write.csv(data.frame(y = 1:2), file.path(dataDir, "Moved Data.csv"), row.names = FALSE)
  utils::write.csv(data.frame(z = 4:5), file.path(dataDir, "Other Data.csv"), row.names = FALSE)
  localPkgOptions(module.dirs = modulePath, data.dirs = dataDir)
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(TESTTHAT_PKG = "")

  expect_identical(loadCorrectDataset("Moved Data.csv"), data.frame(x = 1:3))
  expect_identical(loadCorrectDataset("Moved Data"),     data.frame(x = 1:3))
  expect_identical(loadCorrectDataset("Other Data.csv"), data.frame(z = 4:5))
  expect_error(utils::capture.output(loadCorrectDataset("Missing Data.csv")), "Missing Data.csv not found")
})

test_that("without module.dirs the module of the working directory gives its examples", {
  modulePath <- localModule()
  utils::write.csv(data.frame(x = 1:3), file.path(modulePath, "inst", "examples", "Moved Data.csv"), row.names = FALSE)
  dir.create(file.path(modulePath, "tests", "testthat"), recursive = TRUE)
  localPkgOptions(module.dirs = "", data.dirs = "")
  withr::local_dir(file.path(modulePath, "tests", "testthat"))
  withr::local_envvar(TESTTHAT_PKG = "")

  expect_identical(moduleExampleDirs(), normalizePath(file.path(modulePath, "inst", "examples"), winslash = "/"))
  expect_identical(loadCorrectDataset("Moved Data.csv"), data.frame(x = 1:3))
})

test_that("the examples of the installed package that testthat tests count, as when covr runs the tests", {
  libPath <- withr::local_tempdir()
  installed <- file.path(libPath, "jaspFakeInstalled")
  dir.create(file.path(installed, "examples"), recursive = TRUE)
  writeLines(c("Package: jaspFakeInstalled", "Version: 0.1"), file.path(installed, "DESCRIPTION"))
  withr::local_libpaths(libPath, action = "prefix")
  localPkgOptions(module.dirs = "", data.dirs = "")
  withr::local_dir(withr::local_tempdir())

  withr::local_envvar(TESTTHAT_PKG = "")
  expect_identical(moduleExampleDirs(), character(0))

  withr::local_envvar(TESTTHAT_PKG = "jaspFakeInstalled")
  expect_identical(moduleExampleDirs(), normalizePath(file.path(installed, "examples"), winslash = "/"))
})
