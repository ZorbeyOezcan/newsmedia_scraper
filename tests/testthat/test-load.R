# Tests for core/load.R: every function name is defined once, and loading works.

test_that("every function name in core/ and pipeline/ is defined exactly once", {
  defs <- project_defined_functions(c(here::here("core", "load.R"), project_code_files()))
  expect_gt(nrow(defs), 0)
  expect_equal(defs$name[duplicated(defs$name)], character())
})

test_that("the loader refuses a duplicate function name", {
  root <- file.path(tempdir(), "load_test")
  unlink(root, recursive = TRUE)
  dir.create(file.path(root, "core"), recursive = TRUE)
  dir.create(file.path(root, "pipeline", "1_links"), recursive = TRUE)
  file.copy(here::here("core", "load.R"), file.path(root, "core", "load.R"))
  writeLines("same_name <- function() 1", file.path(root, "core", "a.R"))
  writeLines("same_name <- function() 2", file.path(root, "pipeline", "1_links", "b.R"))
  expect_error(project_load(envir = new.env(), root = root), "defined more than once")
})
