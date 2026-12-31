local_snapshot_preview <- function(env = parent.frame()) {
  path <- tempfile(fileext = ".json")
  prefs_user_write(
    list(
      example = list(
        editor_theme = "Dracula",
        font_size = 12L,
        future_pref = TRUE,
        git_exe_path = "/opt/git",
        `$rstudio_version` = "2026.1.0"
      )
    ),
    path
  )

  local_mocked_bindings(
    requires_rstudioapi = function(...) invisible(NULL),
    rstudio_version_info = function() list(version = "2026.1.0"),
    prefs_schema = function(...) {
      list(
        editor_theme = list(type = "string"),
        font_size = list(type = "integer"),
        git_exe_path = list(type = "string")
      )
    },
    prefs_rstudio_read = function(include) {
      list(
        editor_theme = "Merbivore",
        font_size = 12,
        git_exe_path = "/usr/bin/git"
      )[include]
    },
    prefs_rstudio_write = function(...) stop("preview must not write"),
    .env = env
  )
  path
}

test_that("restore previews report a read-only preference diff", {
  path <- local_snapshot_preview()

  preview <- expect_visible(
    snapshot_prefs_use("example", path, preview = TRUE)
  )
  expect_s3_class(preview, c("rsprefs_preview", "data.frame"))
  expect_identical(
    preview$status,
    c("changed", "unchanged", "unsupported", "excluded")
  )
  expect_identical(preview$current[[1]], "Merbivore")
  expect_identical(preview$incoming[[1]], "Dracula")
  expect_identical(preview$reason[[3]], "Not supported by this RStudio version")
  expect_match(preview$reason[[4]], "machine-specific")
})

test_that("previews can include machine-specific preferences", {
  path <- local_snapshot_preview()

  preview <- snapshot_prefs_use(
    "example",
    path,
    exclude_os_prefs = FALSE,
    preview = TRUE
  )
  expect_identical(preview$status[[4]], "changed")
  expect_identical(preview$current[[4]], "/usr/bin/git")
  expect_identical(preview$incoming[[4]], "/opt/git")
})

test_that("preference equality normalizes JSON and R value types", {
  expect_true(pref_values_equal(12L, 12))
  expect_true(pref_values_equal(
    list(a = 1L, b = list(TRUE, NULL)),
    list(a = 1, b = list(TRUE, NULL))
  ))
  expect_true(pref_values_equal(NULL, NULL))
  expect_false(pref_values_equal("a", list("a")))
  expect_false(pref_values_equal(list(a = 1L), list(a = 2L)))
  expect_false(pref_values_equal(1.000001, 1.000002))
})

test_that("preview printing is compact and reports old and new values", {
  preview <- pref_results(
    preference = c("editor_theme", "nested"),
    status = c("changed", "changed"),
    current = list("Merbivore", list(value = strrep("x", 200))),
    incoming = list("Dracula", list(value = strrep("y", 200))),
    reason = c("", ""),
    error = list(NULL, NULL),
    class = "rsprefs_preview"
  )

  output <- capture.output(print(preview), type = "message")
  expect_true(any(grepl("editor_theme", output, fixed = TRUE)))
  expect_true(any(grepl("Merbivore", output, fixed = TRUE)))
  expect_true(any(grepl("Dracula", output, fixed = TRUE)))
  expect_false(any(grepl(strrep("x", 100), output, fixed = TRUE)))
  expect_false(any(grepl(strrep("y", 100), output, fixed = TRUE)))
  expect_error(print(preview, n = -1L), "larger than or equal to 0")

  output <- capture.output(print(preview, n = 1L), type = "message")
  expect_false(any(grepl("nested", output, fixed = TRUE)))
  expect_true(any(grepl("and 1 more", output, fixed = TRUE)))
})

test_that("empty snapshot previews return an empty diff", {
  path <- local_snapshot_preview()
  snaps <- prefs_user_read(path)
  snaps$example <- list(`$rstudio_version` = "2026.1.0")
  prefs_user_write(snaps, path)

  preview <- snapshot_prefs_use("example", path, preview = TRUE)
  expect_identical(nrow(preview), 0L)
  output <- capture.output(print(preview), type = "message")
  expect_identical(output, "Snapshot restore preview:")
})
