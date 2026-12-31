local_fake_pref_writer <- function(
  current = list(editor_theme = "Merbivore", font_size = 12, word_wrap = TRUE),
  fail = character(),
  env = parent.frame()
) {
  calls <- new.env(parent = emptyenv())
  calls$values <- list()
  local_mocked_bindings(
    requires_rstudioapi = function(...) invisible(NULL),
    prefs_schema = function(...) {
      list(
        editor_theme = list(type = "string"),
        font_size = list(type = "integer"),
        word_wrap = list(type = "boolean")
      )
    },
    prefs_rstudio_read = function(include) current[include],
    rs_write_rstudio_preference = function(name, value, ...) {
      calls$values[[name]] <- value
      if (name %in% fail) {
        stop("simulated preference failure")
      }
    },
    .env = env
  )
  calls
}

test_that("successful writes return structured outcomes", {
  calls <- local_fake_pref_writer()

  expect_invisible(
    results <- prefs_rstudio_write(
      list(font_size = 14L, word_wrap = FALSE),
      with_undo = FALSE
    )
  )
  expect_s3_class(results, c("rsprefs_results", "data.frame"))
  expect_identical(results$status, c("updated", "updated"))
  expect_identical(calls$values, list(font_size = 14L, word_wrap = FALSE))
  expect_identical(results$current[[1]], 12)
  expect_identical(results$incoming[[1]], 14L)
})

test_that("mixed outcomes retain errors and skip unsupported writes", {
  calls <- local_fake_pref_writer(fail = "font_size")
  messages <- capture_messages(
    results <- prefs_rstudio_write(
      list(
        editor_theme = "Merbivore",
        font_size = 14L,
        future_pref = TRUE,
        word_wrap = FALSE
      ),
      with_undo = FALSE
    )
  )

  expect_identical(
    results$status,
    c("unchanged", "failed", "unsupported", "updated")
  )
  expect_identical(
    calls$values,
    list(font_size = 14L, word_wrap = FALSE)
  )
  expect_s3_class(results$error[[2]], "simpleError")
  expect_identical(results$reason[[2]], "simulated preference failure")
  expect_identical(results$reason[[3]], "Not supported by this RStudio version")
  expect_true(any(grepl(
    "1 updated, 1 unchanged, 1 unsupported, 1 failed",
    messages,
    fixed = TRUE
  )))
  expect_true(any(grepl("future_pref", messages, fixed = TRUE)))
})

test_that("numeric JSON representations can be unchanged", {
  calls <- local_fake_pref_writer()

  capture_messages(
    results <- prefs_rstudio_write(list(font_size = 12L), with_undo = FALSE)
  )
  expect_identical(results$status, "unchanged")
  expect_identical(calls$values, list())
})

test_that("empty inputs return an empty result without reading a schema", {
  local_mocked_bindings(
    requires_rstudioapi = function(...) invisible(NULL),
    prefs_schema = function(...) stop("schema should not be read")
  )

  expect_message(results <- prefs_rstudio_write(list()), "No preferences")
  expect_identical(nrow(results), 0L)
  expect_identical(
    names(results),
    c("preference", "status", "reason", "current", "incoming", "error")
  )
})

test_that("verbose progress does not report failed writes as done", {
  local_fake_pref_writer(fail = "font_size")

  events <- character()
  local_mocked_bindings(
    cli_process_start = function(...) "progress",
    cli_process_done = function(...) events <<- c(events, "done"),
    cli_process_failed = function(...) events <<- c(events, "failed")
  )

  capture_messages(
    prefs_rstudio_write(
      list(font_size = 14L),
      verbose = TRUE,
      with_undo = FALSE
    )
  )
  expect_identical(events, "failed")
})

test_that("consecutive undo pushes have unique ordered keys", {
  first <- prefs_undo_push(list(font_size = 10L))
  second <- prefs_undo_push(list(font_size = 12L))
  on.exit(
    rm(list = c(first, second), envir = .prefs_undo),
    add = TRUE
  )

  expect_false(identical(first, second))
  expect_identical(sort(c(first, second), decreasing = TRUE)[1], second)
})

test_that("failed undo keeps its recovery entry", {
  assign("undo-failure", list(font_size = 12L), envir = .prefs_undo)
  on.exit(
    if (exists("undo-failure", envir = .prefs_undo, inherits = FALSE)) {
      rm("undo-failure", envir = .prefs_undo)
    }
  )
  local_mocked_bindings(
    prefs_rstudio_write = function(...) stop("simulated undo failure")
  )

  expect_error(snapshot_prefs_undo(), "simulated undo failure")
  expect_true(exists("undo-failure", envir = .prefs_undo, inherits = FALSE))
})

test_that("undo forwards verbosity and disables nested undo", {
  observed <- list()
  local_mocked_bindings(
    prefs_rstudio_write = function(prefs, verbose, with_undo) {
      observed$prefs <<- prefs
      observed$verbose <<- verbose
      observed$with_undo <<- with_undo
    }
  )
  assign("undo-test", list(font_size = 12L), envir = .prefs_undo)
  on.exit(
    if (exists("undo-test", envir = .prefs_undo, inherits = FALSE)) {
      rm("undo-test", envir = .prefs_undo)
    }
  )

  snapshot_prefs_undo(verbose = TRUE)
  expect_identical(observed$prefs, list(font_size = 12L))
  expect_true(observed$verbose)
  expect_false(observed$with_undo)
})
