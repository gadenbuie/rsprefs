local_schema_fallback <- function(env = parent.frame()) {
  local_mocked_bindings(
    prefs_schema_cache_dir = function() tempfile("rsprefs-schema-cache-"),
    prefs_schema_prepare = function(...) stop("offline schema test"),
    augment_prefs_rstudio = identity,
    .env = env
  )
}

test_that("exact bundled schema versions return directly", {
  local_mocked_bindings(
    prefs_schema_prepare = function(...) stop("download should not happen")
  )

  schema <- prefs_schema("1.3.959")
  expect_s3_class(schema, "rs_pref_list")
  expect_identical(names(schema), names(rsprefs::prefs_rstudio_v[["1.3.959"]]))
  expect_true(is.function(schema[[1]]$get))
  expect_true(is.function(schema[[1]]$set))
})

test_that("closest release uses the requested version and semantic order", {
  local_schema_fallback()

  expect_identical(
    names(rstudio_closest_release("1.3.1060")),
    "1.3.1056"
  )
  expect_identical(
    prefs_schema("1.3.1060", quiet = TRUE),
    rsprefs::prefs_rstudio_v[["1.3.1056"]]
  )
})

test_that("normalized exact versions use the bundled schema", {
  local_mocked_bindings(
    prefs_schema_prepare = function(...) stop("download should not happen"),
    augment_prefs_rstudio = identity
  )

  expect_identical(
    prefs_schema("1.3.959.0", quiet = TRUE),
    rsprefs::prefs_rstudio_v[["1.3.959"]]
  )
})

test_that("running RStudio is used only when version is absent", {
  local_schema_fallback()
  local_mocked_bindings(
    rstudio_version_info = function() list(version = "1.3.1060")
  )

  expect_identical(
    prefs_schema(quiet = TRUE),
    rsprefs::prefs_rstudio_v[["1.3.1056"]]
  )
})

test_that("versions older than all bundled schemas fail clearly", {
  expect_error(
    prefs_schema("1.2.500", quiet = TRUE),
    "1.3.959 or later",
    fixed = TRUE
  )
})

test_that("an unreadable schema cache is replaced by a fresh download", {
  cache_dir <- tempfile("rsprefs-corrupt-cache-")
  dir.create(cache_dir)
  version <- "1.3.1060"
  cache_path <- fs::path(cache_dir, version, ext = "rds")
  writeBin(charToRaw("not an RDS file"), cache_path)
  downloaded <- list(
    example = structure(list(name = "example"), class = "rs_pref")
  )
  downloads <- 0L

  local_mocked_bindings(
    prefs_schema_cache_dir = function() cache_dir,
    prefs_schema_prepare = function(...) {
      downloads <<- downloads + 1L
      downloaded
    },
    augment_prefs_rstudio = identity
  )

  expect_identical(prefs_schema(version, quiet = TRUE), downloaded)
  expect_identical(downloads, 1L)
  expect_identical(readRDS(cache_path), downloaded)

  expect_identical(prefs_schema(version, quiet = TRUE), downloaded)
  expect_identical(downloads, 1L)
})

test_that("schema fallback tolerates errors without calls", {
  local_mocked_bindings(
    prefs_schema_cache_dir = function() tempfile("rsprefs-schema-cache-"),
    prefs_schema_prepare = function(...) {
      rlang::abort("download failed without a call", call = NULL)
    },
    augment_prefs_rstudio = identity
  )

  messages <- capture_messages(
    schema <- prefs_schema("1.3.1060", quiet = FALSE)
  )
  expect_identical(schema, rsprefs::prefs_rstudio_v[["1.3.1056"]])
  expect_true(any(grepl("Using preference schema", messages, fixed = TRUE)))
})

test_that("an unremovable cache does not block a fresh schema", {
  cache_dir <- tempfile("rsprefs-locked-cache-")
  dir.create(cache_dir)
  version <- "1.3.1060"
  cache_path <- fs::path(cache_dir, version, ext = "rds")
  original <- charToRaw("not an RDS file")
  writeBin(original, cache_path)
  downloaded <- list(
    example = structure(list(name = "example"), class = "rs_pref")
  )

  local_mocked_bindings(
    prefs_schema_cache_dir = function() cache_dir,
    prefs_schema_cache_delete = function(...) stop("simulated locked cache"),
    prefs_schema_prepare = function(...) downloaded,
    augment_prefs_rstudio = identity
  )

  expect_warning(
    schema <- prefs_schema(version, quiet = TRUE),
    "Could not remove invalid schema cache"
  )
  expect_identical(schema, downloaded)
  expect_identical(readBin(cache_path, "raw", n = length(original)), original)
  expect_identical(list.files(cache_dir), basename(cache_path))
})

test_that("equivalent version suffixes share a cache entry", {
  cache_dir <- tempfile("rsprefs-version-cache-")
  downloads <- 0L
  downloaded <- list(
    example = structure(list(name = "example"), class = "rs_pref")
  )
  local_mocked_bindings(
    prefs_schema_cache_dir = function() cache_dir,
    prefs_schema_prepare = function(...) {
      downloads <<- downloads + 1L
      downloaded
    },
    augment_prefs_rstudio = identity
  )

  prefs_schema("1.3.1060-daily+1", quiet = TRUE)
  prefs_schema("1.3.1060.1", quiet = TRUE)
  expect_identical(downloads, 1L)
  expect_identical(list.files(cache_dir), "1.3.1060.1.rds")
})

test_that("daily, build, and pro suffixes normalize consistently", {
  expected <- rstudio_version("2021.09.0+351")
  expect_identical(rstudio_version("2021.09.0-daily+351"), expected)
  expect_identical(rstudio_version("2021.09.0.351.pro1"), expected)
  expect_identical(rstudio_version("2021_09_0_351"), expected)
})
