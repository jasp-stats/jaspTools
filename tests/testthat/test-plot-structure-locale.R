context("structural plot snapshots are locale-independent")

skipIfCollateUnavailable <- function(locale) {
  old <- Sys.getlocale("LC_COLLATE")
  on.exit(suppressWarnings(Sys.setlocale("LC_COLLATE", old)), add = TRUE)
  ok <- suppressWarnings(Sys.setlocale("LC_COLLATE", locale)) != ""
  if (!ok)
    skip(paste0("Locale '", locale, "' is not available"))
}

localePlot <- function() {
  ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, colour = factor(cyl))) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_point() +
    ggplot2::facet_wrap(~ am)
}

buildStructureUnder <- function(locale, plot) {
  withr::local_collate(locale)
  jaspTools:::extract_ggplot_structure(plot)
}

compareStructuresUnder <- function(locale, old, new) {
  oldPath <- tempfile(fileext = ".rds")
  newPath <- tempfile(fileext = ".rds")
  on.exit(unlink(c(oldPath, newPath)), add = TRUE)
  saveRDS(old, oldPath)
  saveRDS(new, newPath)

  withr::local_collate(locale)
  jaspTools:::compare_ggplot_structure_snapshot(oldPath, newPath)
}

# Reorders a structure the way the previous code did: plain sort() under the
# given collation. Used to simulate snapshots that were recorded before the
# ordering became locale-independent.
reorderWithCollation <- function(x, locale) {
  withr::local_collate(locale)
  reorder <- function(x, name = NULL) {
    if (is.data.frame(x))
      return(x[, sort(names(x)), drop = FALSE])
    if (is.character(x) && !is.null(name) && name %in% c("mapping", "aesthetics"))
      return(sort(x))
    if (!is.list(x))
      return(x)
    if (!is.null(names(x))) {
      x <- x[sort(names(x))]
      for (nm in names(x))
        if (!is.null(x[[nm]])) x[[nm]] <- reorder(x[[nm]], nm)
    } else {
      for (i in seq_along(x))
        if (!is.null(x[[i]])) x[[i]] <- reorder(x[[i]])
    }
    x
  }
  reorder(x)
}

test_that("en_US and C collation order the snapshot columns differently", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("withr")
  skipIfCollateUnavailable("en_US.UTF-8")

  cols <- c("linewidth", "PANEL", "width", "colour")
  expect_false(identical(
    withr::with_collate("C",           sort(cols)),
    withr::with_collate("en_US.UTF-8", sort(cols))
  ))
})

test_that("a snapshot built under C matches the same plot built under en_US.UTF-8", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("withr")
  skipIfCollateUnavailable("en_US.UTF-8")

  p <- localePlot()
  builtInC    <- buildStructureUnder("C", p)
  builtInEnUS <- buildStructureUnder("en_US.UTF-8", p)

  expect_identical(builtInC, builtInEnUS)
  expect_identical(names(builtInC$layer_data[[1]]), sort(names(builtInC$layer_data[[1]]), method = "radix"))

  expect_true(compareStructuresUnder("en_US.UTF-8", builtInC, builtInEnUS))
  expect_true(compareStructuresUnder("C", builtInEnUS, builtInC))
})

test_that("snapshots recorded in the old, collation-dependent order still match", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("withr")
  skipIfCollateUnavailable("en_US.UTF-8")

  p <- localePlot()
  current <- buildStructureUnder("C", p)

  # Recorded on macOS (en_US) with the old code, compared on a Linux runner (C)
  recordedInEnUS <- reorderWithCollation(current, "en_US.UTF-8")
  expect_false(identical(names(recordedInEnUS$layer_data[[1]]), names(current$layer_data[[1]])))
  expect_true(compareStructuresUnder("C", recordedInEnUS, current))

  # Recorded in C with the old code, compared on a machine using en_US
  recordedInC <- reorderWithCollation(current, "C")
  expect_true(compareStructuresUnder("en_US.UTF-8", recordedInC, buildStructureUnder("en_US.UTF-8", p)))
})

test_that("the structural comparison still fails on a real data difference", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("withr")
  skipIfCollateUnavailable("en_US.UTF-8")

  current <- buildStructureUnder("C", localePlot())
  changed <- reorderWithCollation(current, "en_US.UTF-8")
  changed$layer_data[[1]]$y <- changed$layer_data[[1]]$y + 1

  expect_false(compareStructuresUnder("C", changed, current))
})
