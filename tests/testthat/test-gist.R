gist_fixture <- function(
  content = '{"workbench":{"editor_theme":"Merbivore"}}',
  truncated = FALSE
) {
  list(
    files = list(
      `user-prefs.json` = list(
        type = "application/json",
        content = content,
        truncated = truncated,
        raw_url = "https://gist.githubusercontent.com/example/raw/user-prefs.json"
      )
    )
  )
}

local_gist_response <- function(response, env = parent.frame()) {
  local_mocked_bindings(
    gist_get = function(...) response,
    gh_has_gist_scope = function(...) {
      stop("public reads must not require auth")
    },
    .env = env
  )
}

test_that("inline public gist snapshots read without authorization", {
  local_gist_response(gist_fixture())

  expect_identical(
    gist_prefs_read(gist("abcdef12")),
    list(workbench = list(editor_theme = "Merbivore"))
  )
})

test_that("truncated gist files use their raw URL", {
  local_gist_response(gist_fixture(content = "truncated", truncated = TRUE))
  raw_url <- NULL
  local_mocked_bindings(
    gist_read_raw = function(url) {
      raw_url <<- url
      '{"workbench":{"font_size":12}}'
    }
  )

  expect_identical(
    gist_prefs_read(gist("abcdef12")),
    list(workbench = list(font_size = 12L))
  )
  expect_identical(
    raw_url,
    "https://gist.githubusercontent.com/example/raw/user-prefs.json"
  )
})

test_that("missing and malformed gist content have clear errors", {
  local_gist_response(list(files = list()))
  expect_error(
    gist_prefs_read(gist("abcdef12")),
    "user-prefs.json.*is not a file"
  )

  local_gist_response(gist_fixture(content = NULL))
  expect_error(
    gist_prefs_read(gist("abcdef12")),
    "malformed or missing content"
  )

  local_gist_response(gist_fixture(content = "{not json"))
  expect_error(
    gist_prefs_read(gist("abcdef12")),
    "does not contain valid JSON"
  )
})

test_that("raw download failures preserve the original error", {
  local_gist_response(gist_fixture(truncated = TRUE))
  local_mocked_bindings(
    gist_read_raw = function(...) stop("simulated raw download failure")
  )

  err <- expect_error(
    gist_prefs_read(gist("abcdef12")),
    "Could not download raw gist file"
  )
  expect_identical(
    conditionMessage(err$parent),
    "simulated raw download failure"
  )
})

test_that("public gist creation warns while private creation stays quiet", {
  public <- NULL
  local_mocked_bindings(
    gist_prefs_create = function(prefs, public, ...) {
      public <<- public
      invisible(list())
    }
  )

  expect_warning(
    prefs_user_write(list(), path = "new gist"),
    "public.*visible to anyone"
  )
  expect_true(public)
  expect_no_warning(prefs_user_write(list(), path = "new private gist"))
  expect_false(public)
})

test_that("gist token and scope come from one whoami result", {
  calls <- 0L
  local_mocked_bindings(
    gh_whoami = function() {
      calls <<- calls + 1L
      list(token = "token-source", scopes = "repo, gist")
    }
  )

  expect_true(gh_has_gist_scope())
  expect_identical(calls, 1L)
})
