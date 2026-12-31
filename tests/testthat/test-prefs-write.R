test_that("invalid and directory destinations fail without being moved", {
  expect_error(
    prefs_user_write(list(), path = c("one", "two")),
    "single string"
  )
  expect_error(prefs_user_write(list(), path = NA_character_), "NA")

  path <- tempfile("rsprefs-directory-")
  dir.create(path)
  expect_error(
    prefs_user_write(list(), path = path),
    "is a directory",
    fixed = TRUE
  )
  expect_true(dir.exists(path))
  expect_identical(list.files(path), character())
  expect_length(
    list.files(dirname(path), pattern = "rsprefs-recovery"),
    0
  )
})

test_that("first default local snapshot creates its parent directories", {
  path <- file.path(
    tempfile("rsprefs-default-"),
    "fresh",
    "config",
    "user-prefs.json"
  )
  prefs <- list(workbench = list(editor_theme = "Merbivore", font_size = 12L))

  local_mocked_bindings(
    prefs_gist_default = function() NULL,
    prefs_user_path_default = function() path
  )

  expect_invisible(prefs_user_write(prefs))
  expect_true(file.exists(path))
  expect_identical(prefs_user_read(path), prefs)
})

test_that("custom nested destinations round trip and replace existing files", {
  path <- file.path(tempfile("rsprefs-nested-"), "one", "two", "snapshot.json")
  original <- list(workbench = list(editor_theme = "Merbivore"))
  replacement <- list(
    workbench = list(editor_theme = "Dracula", word_wrap = TRUE)
  )

  prefs_user_write(original, path)
  expect_identical(prefs_user_read(path), original)

  prefs_user_write(replacement, path)
  expect_identical(prefs_user_read(path), replacement)
  expect_identical(list.files(dirname(path)), basename(path))
})

test_that("a serialization failure preserves the original and cleans up", {
  path <- file.path(tempfile("rsprefs-write-error-"), "snapshot.json")
  original <- list(workbench = list(editor_theme = "Merbivore"))
  prefs_user_write(original, path)
  before <- readBin(path, "raw", n = file.info(path)$size)

  expect_error(
    prefs_user_write(list(workbench = list(invalid = new.env())), path),
    "No method asJSON S3 class: environment",
    fixed = TRUE
  )

  expect_identical(readBin(path, "raw", n = file.info(path)$size), before)
  expect_identical(prefs_user_read(path), original)
  expect_identical(list.files(dirname(path)), basename(path))
})

test_that("a replacement failure restores the original and cleans up", {
  path <- file.path(tempfile("rsprefs-move-error-"), "snapshot.json")
  original <- list(workbench = list(editor_theme = "Merbivore"))
  replacement <- list(workbench = list(editor_theme = "Dracula"))
  prefs_user_write(original, path)
  before <- readBin(path, "raw", n = file.info(path)$size)
  moves <- 0L

  local_mocked_bindings(
    prefs_file_move = function(path, new_path) {
      moves <<- moves + 1L
      if (moves == 2L) {
        stop("simulated replacement failure")
      }
      fs::file_move(path, new_path)
    }
  )

  expect_error(
    prefs_user_write(replacement, path),
    "simulated replacement failure",
    fixed = TRUE
  )

  expect_identical(readBin(path, "raw", n = file.info(path)$size), before)
  expect_identical(prefs_user_read(path), original)
  expect_identical(list.files(dirname(path)), basename(path))
})

test_that("recovery failure preserves the original error and recovery file", {
  path <- file.path(tempfile("rsprefs-recovery-error-"), "snapshot.json")
  original <- list(workbench = list(editor_theme = "Merbivore"))
  prefs_user_write(original, path)
  before <- readBin(path, "raw", n = file.info(path)$size)
  moves <- 0L

  local_mocked_bindings(
    prefs_file_move = function(path, new_path) {
      moves <<- moves + 1L
      if (moves == 2L) {
        stop("simulated replacement failure")
      }
      if (moves == 3L) {
        stop("simulated recovery failure")
      }
      fs::file_move(path, new_path)
    }
  )

  err <- expect_error(
    prefs_user_write(list(workbench = list(editor_theme = "Dracula")), path),
    "Could not restore the previous snapshot: simulated recovery failure",
    fixed = TRUE
  )

  expect_identical(
    conditionMessage(err$parent),
    "simulated replacement failure"
  )
  recovery <- list.files(dirname(path), full.names = TRUE)
  expect_length(recovery, 1)
  expect_identical(
    readBin(recovery, "raw", n = file.info(recovery)$size),
    before
  )
})
