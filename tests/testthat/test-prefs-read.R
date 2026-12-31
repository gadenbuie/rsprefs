test_that("preview names and source arguments are validated", {
  local_fake_rstudio_prefs()

  expect_error(
    snapshot_prefs_save(name = 1, preview = TRUE),
    "single string"
  )
  expect_error(
    prefs_rstudio_read(include = "editor_theme", source = "bogus"),
    "arg"
  )
})

test_that("include wins over exclude", {
  local_fake_rstudio_prefs()

  expect_warning(
    prefs <- prefs_rstudio_read(
      include = "editor_theme",
      exclude = "editor_theme",
      source = "default"
    ),
    "include.*takes precedence"
  )
  expect_identical(prefs, list(editor_theme = "Merbivore"))
})

test_that("include wins over source and OS exclusions", {
  local_fake_rstudio_prefs()

  expect_identical(
    prefs_rstudio_read(include = "font_size", source = "user"),
    list(font_size = 12L)
  )
  expect_identical(
    prefs_rstudio_read(include = "git_exe_path", exclude_os_prefs = TRUE),
    list(git_exe_path = "/usr/bin/git")
  )
})

test_that("source, exclude, and OS exclusions apply without include", {
  local_fake_rstudio_prefs()

  expect_identical(
    prefs_rstudio_read(
      source = c("user", "project", "computed"),
      exclude = "editor_theme",
      exclude_os_prefs = TRUE
    ),
    list(font_size = 12L)
  )
})

test_that("unknown included names warn and are omitted", {
  local_fake_rstudio_prefs()

  expect_warning(
    prefs <- prefs_rstudio_read(include = c("editor_theme", "editor_themes")),
    "Unknown RStudio preference.*editor_themes"
  )
  expect_identical(prefs, list(editor_theme = "Merbivore"))
})

test_that("save preview and save honor include precedence", {
  local_fake_rstudio_prefs()
  local_mocked_bindings(
    rstudio_version_info = function() list(version = "2026.1.0")
  )

  preview <- snapshot_prefs_save(
    name = NULL,
    include = "git_exe_path",
    source = "user",
    exclude_os_prefs = TRUE
  )
  expect_s3_class(preview, "rs_pref_list")
  expect_identical(unclass(preview), list(git_exe_path = "/usr/bin/git"))

  path <- tempfile(fileext = ".json")
  snapshot_prefs_save(
    "included",
    path = path,
    include = "font_size",
    source = "user"
  )
  saved <- prefs_user_read(path)
  expect_identical(saved$included$font_size, 12L)
  expect_identical(saved$included$`$rstudio_version`, "2026.1.0")
  expect_identical(names(saved$included), c("font_size", "$rstudio_version"))
})

test_that("save previews apply the same OS exclusions as saves", {
  local_fake_rstudio_prefs()

  excluded <- snapshot_prefs_save(
    name = NULL,
    source = "computed",
    exclude_os_prefs = TRUE,
    preview = TRUE
  )
  included <- snapshot_prefs_save(
    name = NULL,
    source = "computed",
    exclude_os_prefs = FALSE,
    preview = TRUE
  )
  expect_length(excluded, 0)
  expect_identical(included[["git_exe_path"]], "/usr/bin/git")
})

test_that("public gist previews expose values only by explicit request", {
  local_fake_rstudio_prefs()
  local_mocked_bindings(
    gist_prefs_create = function(...) stop("preview must not create a gist")
  )

  preview <- snapshot_prefs_save(
    "preview",
    path = "new gist",
    include = "editor_theme",
    preview = TRUE
  )
  expect_length(preview, 1)
  expect_named(preview, "editor_theme")
  expect_identical(preview[["editor_theme"]], "Merbivore")
})

test_that("use call path restores included snapshot values", {
  local_fake_rstudio_prefs()
  written <- NULL
  local_mocked_bindings(
    rstudio_version_info = function() list(version = "2026.1.0"),
    prefs_rstudio_write = function(prefs, ...) written <<- prefs
  )
  path <- tempfile(fileext = ".json")
  prefs_user_write(
    list(
      included = list(
        font_size = 12L,
        git_exe_path = "/usr/bin/git",
        `$rstudio_version` = "2026.1.0"
      )
    ),
    path
  )

  snapshot_prefs_use("included", path = path, exclude_os_prefs = FALSE)
  expect_identical(
    written,
    list(font_size = 12L, git_exe_path = "/usr/bin/git")
  )
})
