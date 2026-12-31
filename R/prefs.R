#' Snapshot RStudio Preferences
#'
#' @description
#' Save named snapshots of your RStudio preferences that you can apply later.
#'
#' * `snapshot_prefs_save()`: Save your RStudio user preferences with a name that
#'   you can later use to identify these particular settings.
#' * `snapshot_prefs_use()`: Apply a saved snapshot.
#' * `snapshot_prefs_list()`: List available snapshots.
#' * `snapshot_prefs_undo()`: Undo the last applied snapshot.
#'
#' @param name The name of the snapshot to save or apply.
#'
#'   - In `snapshot_prefs_save()`, set to `NULL` to show the preferences that
#'     would be included in the snapshot.
#'   - In `snapshot_prefs_use()`, set to `NULL` to list available snapshots.
#' @param path A GitHub gist ID or local path where the snapshot should be
#'   saved. For a new private gist (recommended), use
#'   `path = "new private gist"`. To create a public gist, set
#'   `path = "new gist"` or `"new public gist"`.
#' @param include Exact names of RStudio preferences to include. Explicit
#'   inclusion takes precedence over `source`, `exclude`, and
#'   `exclude_os_prefs`. Included names are kept regardless of their source,
#'   even when also excluded or machine-specific. Unknown names warn and are
#'   omitted. See [prefs_rstudio] for preference names.
#' @param exclude Exact names of RStudio preferences to exclude from the
#'   snapshot. Names also supplied to `include` are retained. See
#'   [prefs_rstudio] for all of the preference names.
#' @param source The source of the current preference value. Preferences are set
#'   at different levels, from lowest to highest precedence:
#'
#'   - `"default"` are RStudio's built-in defaults
#'   - `"computed"` are detected or supplied from external sources, e.g. the
#'     path to `git` on your system
#'   - `"system"` are derived from system-wide `rstudio-prefs.json`
#'   - `"user"` are set by the user for all sessions (global options)
#'   - `"project"` are set by the current project session
#'
#'   The default is `"user"`, since these are the settings you set yourself for
#'   all projects. You can include any number of sources, or `"all"` to include
#'   all preferences regardless of source.
#' @param overwrite If the snapshot exists, should it be overwritten?
#' @param verbose Prints or suppress informative output
#' @param preview When `TRUE`, previews the preferences that will be or are
#'   included in the snapshot, but does not save or apply them.
#'
#' @return `snapshot_prefs_use()` and `snapshot_prefs_undo()` invisibly return
#'   a data frame with one row per preference and columns `preference`,
#'   `status`, `reason`, `current`, `incoming`, and `error`. Status is one of
#'   `updated`, `unchanged`, `unsupported`, or `failed`; failed outcomes retain
#'   the original condition in `error`. With `preview = TRUE`,
#'   `snapshot_prefs_use()` visibly returns this data frame without applying
#'   preferences, using statuses `changed`, `unchanged`, `unsupported`, and
#'   `excluded`.
#' @param exclude_os_prefs Excludes operating-system or machine-dependent
#'   system preferences from the snapshot or the snapshot restore. This improves
#'   portability but is not a privacy filter and does not guarantee removal of
#'   secrets, local paths, or other machine details.
#'
#' @examples
#' if (interactive()) {
#'   tmpfile <- tempfile(fileext = ".json")
#'   snapshot_prefs_save("example", path = tmpfile)
#'   snapshot_prefs_list(tmpfile)
#' }
#'
#' @name snapshot_prefs
NULL

#' @rdname snapshot_prefs
#' @export
snapshot_prefs_save <- function(
  name,
  path = NULL,
  include = NULL,
  exclude = NULL,
  source = "user",
  exclude_os_prefs = TRUE,
  overwrite = FALSE,
  preview = FALSE
) {
  requires_rstudioapi(has_fun = "readRStudioPreference")
  checkmate::assert_character(
    name,
    len = 1,
    any.missing = FALSE,
    null.ok = TRUE
  )

  if (isTRUE(preview) || is.null(name)) {
    prefs <- prefs_rstudio_read(
      source = source,
      include = include,
      exclude = exclude,
      exclude_os_prefs = exclude_os_prefs
    )
    return(as_rs_pref_list(prefs, name = if (!missing(name)) name))
  }

  if (is_url(path)) {
    cli::cli_abort(
      "Cannot snapshot to a URL, please provide a local {.code path} or a {.emph gist id}"
    )
  }

  path <- path %||% prefs_gist_default() %||% prefs_user_path_default()
  path <- maybe_gist(path)

  snaps_all <-
    if (is_gist(path) || fs::file_exists(path)) {
      prefs_user_read(path)
    } else {
      list()
    }

  if (name %in% names(snaps_all) && !isTRUE(overwrite)) {
    cli::cli_abort(
      "Snapshot {.field {name}} exists and {.code overwrite} is not {.code TRUE}"
    )
  }

  prefs_snap <- prefs_rstudio_read(
    source = source,
    include = include,
    exclude = exclude,
    exclude_os_prefs = exclude_os_prefs
  )
  prefs_snap[["$rstudio_version"]] <- as.character(
    rstudio_version_info()$version
  )

  if (is_gist(path)) {
    cli::cli_process_start(
      "Writing snapshot {.field {name}} to gist {.url {path}}"
    )
  } else {
    cli::cli_process_start("Writing snapshot {.field {name}} to {.path {path}}")
  }
  snaps_all[[name]] <- prefs_snap
  prefs_user_write(snaps_all, path = path)
}

#' @rdname snapshot_prefs
#' @export
snapshot_prefs_use <- function(
  name = NULL,
  path = NULL,
  exclude_os_prefs = TRUE,
  verbose = FALSE,
  preview = FALSE
) {
  requires_rstudioapi(has_fun = "writeRStudioPreference")
  snaps <- prefs_user_read(path)

  if (is.null(name)) {
    return(snapshot_prefs_list(path, verbose = missing(verbose) || verbose))
  }

  checkmate::assert_character(name, len = 1, any.missing = FALSE)

  if (!name %in% names(snaps)) {
    cli::cli_abort(c(
      "Snapshot {.field {name}} isn't the name of an available snapshot.",
      "*" = "Snapshots: {names(snaps)}"
    ))
  }

  snap <- snaps[[name]]
  this_version <- as.character(rstudio_version_info()$version)
  snap_version <- snap[["$rstudio_version"]] %||% "unknown version"
  if (!identical(snap_version, this_version)) {
    cli::cli_warn(c(
      "Snapshot {.field {name}} is for a different version of RStudio",
      "*" = "Snapshot: {snap_version}",
      "*" = "Current: {this_version}"
    ))
  }

  snap <- snap[!grepl("^[$]", names(snap))]

  if (isTRUE(preview)) {
    return(prefs_preview_diff(snap, exclude_os_prefs = exclude_os_prefs))
  }

  if (isTRUE(exclude_os_prefs)) {
    snap <- prefs_exclude_os_prefs(snap)
  }

  prefs_rstudio_write(snap, verbose = verbose)
}

#' @rdname snapshot_prefs
#' @export
snapshot_prefs_list <- function(path = NULL, verbose = TRUE) {
  path <- path %||% prefs_gist_default() %||% prefs_user_path_default()
  path <- maybe_gist(path)

  snaps <- prefs_user_read(path)

  if (verbose) {
    if (is_gist(path)) {
      cli::cli_text("Snapshot: {.url {path}}")
    } else {
      cli::cli_text("Snapshot: {.path {path}}")
    }
    cli::cli_ul(names(snaps))
    invisible(names(snaps))
  } else {
    names(snaps)
  }
}

#' @rdname snapshot_prefs
#' @export
snapshot_prefs_undo <- function(verbose = TRUE) {
  stack <- ls(.prefs_undo)
  if (!length(stack)) {
    cli::cli_alert_warning("Nothing to undo.")
    return(invisible())
  }
  stack <- sort(stack, decreasing = TRUE)
  last <- .prefs_undo[[stack[[1]]]]
  result <- prefs_rstudio_write(last, verbose = verbose, with_undo = FALSE)
  rm(list = stack[[1]], envir = .prefs_undo)
  invisible(result)
}

#' Reset Preferences to the RStudio Default
#'
#' Returns currently set preferences to RStudio's original, built-in default.
#'
#' @examples
#' \dontrun{
#' prefs_reset_defaults()
#' }
#'
#' @inheritParams snapshot_prefs_save
#' @inheritDotParams snapshot_prefs_save include exclude exclude_os_prefs
#'
#' @return Resets preferences to their built-in defaults, returning the current
#'   preferences invisibly as a list. You can also return to the preferences
#'   prior to `prefs_reset_defaults()` with [snapshot_prefs_undo()].
#'
#' @export
prefs_reset_defaults <- function(
  source = c("project", "user"),
  verbose = FALSE,
  ...
) {
  requires_rstudioapi(has_fun = "writeRStudioPreference")

  # it doesn't make sense to reset things that are currently defaults
  source <- setdiff(source, "default")

  old <- prefs_rstudio_read(source = source, ...)

  schema <- prefs_schema(quiet = !verbose)

  defaults <- purrr::map(
    purrr::set_names(names(old)),
    ~ schema[[.x]]$default
  )

  defaults <- purrr::compact(defaults)

  prefs_rstudio_write(defaults, verbose = verbose)

  invisible(old)
}


prefs_user_path_default <- function() {
  fs::path(
    rappdirs::user_config_dir("rsprefs"),
    "user-prefs.json"
  )
}

prefs_gist_default <- function() {
  getOption("rsprefs.gist_id", NULL)
}

prefs_user_write <- function(
  prefs = prefs_user_read(),
  path = NULL
) {
  path <- path %||% prefs_gist_default() %||% prefs_user_path_default()
  if (!is_gist(path)) {
    checkmate::assert_character(path, len = 1, any.missing = FALSE)
  }

  gist <- maybe_gist(path)
  if (is_gist(gist)) {
    gist_prefs_write(prefs, gist)
    return(invisible(prefs))
  }

  if (identical(path, "new gist") || identical(path, "new public gist")) {
    cli::cli_warn(
      c(
        "Creating a {.strong public} gist will make these preferences visible to anyone.",
        "i" = "Use {.code path = \"new private gist\"} for private synchronization."
      )
    )
    gist_prefs_create(prefs, public = TRUE)
    return(invisible(prefs))
  }
  if (identical(path, "new private gist")) {
    gist_prefs_create(prefs, public = FALSE)
    return(invisible(prefs))
  }

  if (is_url(path)) {
    cli::cli_abort("Cannot write to a URL, please provide a local {.code path}")
  }

  path <- fs::path_norm(fs::path_expand(path))
  if (fs::dir_exists(path)) {
    cli::cli_abort("Snapshot destination {.path {path}} is a directory.")
  }
  fs::dir_create(fs::path_dir(path), recurse = TRUE)

  prefs_user_write_json(prefs, path)
}

prefs_user_write_json <- function(prefs, path) {
  dir <- fs::path_dir(path)
  temporary <- fs::file_temp(pattern = "rsprefs-", tmp_dir = dir, ext = "json")
  recovery <- NULL
  keep_recovery <- FALSE

  on.exit(
    {
      if (fs::file_exists(temporary)) {
        try(fs::file_delete(temporary), silent = TRUE)
      }
      if (
        !keep_recovery &&
          !is.null(recovery) &&
          fs::file_exists(recovery)
      ) {
        try(fs::file_delete(recovery), silent = TRUE)
      }
    },
    add = TRUE
  )

  jsonlite::write_json(
    prefs,
    temporary,
    null = "null",
    auto_unbox = TRUE,
    pretty = 2
  )

  if (fs::file_exists(path)) {
    recovery <- fs::file_temp(
      pattern = "rsprefs-recovery-",
      tmp_dir = dir,
      ext = "json"
    )
    prefs_file_move(path, recovery)
  }

  tryCatch(
    prefs_file_move(temporary, path),
    error = function(err) {
      if (is.null(recovery)) {
        stop(err)
      }

      recovery_error <- tryCatch(
        {
          prefs_file_move(recovery, path)
          NULL
        },
        error = identity
      )

      if (!is.null(recovery_error)) {
        keep_recovery <<- TRUE
        cli::cli_abort(
          c(
            "Could not replace local snapshot {.path {path}}.",
            "x" = "Could not restore the previous snapshot: {conditionMessage(recovery_error)}",
            "i" = "The previous snapshot is preserved at {.path {recovery}}."
          ),
          parent = err
        )
      }

      stop(err)
    }
  )

  invisible(prefs)
}

prefs_file_move <- function(...) {
  fs::file_move(...)
}

prefs_user_read <- function(path = NULL) {
  path <- path %||% prefs_gist_default() %||% prefs_user_path_default()

  gist <- maybe_gist(path)
  if (is_gist(gist)) {
    return(gist_prefs_read(gist))
  }

  checkmate::assert_character(path, len = 1, any.missing = FALSE)
  if (!is_url(path) && !fs::file_exists(path)) {
    cli::cli_abort("{.path {path}} does not exist")
  }

  jsonlite::read_json(path)
}

rstudio_version_info <- function() {
  rstudioapi::versionInfo()
}

rstudio_all_prefs <- function() {
  requires_rstudioapi()
  tryCatch(
    {
      rs_allPrefs <- get(".rs.allPrefs", pos = "tools:rstudio")
      x <- rs_allPrefs()
      class(x) <- c("tbl_df", "tbl", "data.frame")
      names(x) <- tolower(names(x))
      x$value <- purrr::map(
        x$value,
        jsonlite::fromJSON,
        simplifyDataFrame = FALSE
      )
      x
    },
    error = function(err) {
      cli::cli_abort("Could not list RStudio preferences", parent = err)
    }
  )
}

prefs_rstudio_read <- function(
  source = "user",
  exclude = NULL,
  include = NULL,
  exclude_os_prefs = TRUE
) {
  requires_rstudioapi(has_fun = "readRStudioPreference")
  checkmate::assert_character(
    include,
    min.len = 1,
    any.missing = FALSE,
    null.ok = TRUE
  )
  checkmate::assert_character(
    exclude,
    min.len = 1,
    any.missing = FALSE,
    null.ok = TRUE
  )

  source <- match.arg(
    source %||% "all",
    c("all", "project", "user", "system", "computed", "default"),
    several.ok = TRUE
  )

  prefs <- rstudio_all_prefs()

  finalize_prefs <- function(prefs) {
    purrr::set_names(prefs$value, prefs$preference)
  }

  if (!is.null(include)) {
    unknown <- setdiff(include, prefs$preference)
    if (length(unknown)) {
      cli::cli_warn(
        "Unknown RStudio preference{?s} in {.arg include}: {.val {unknown}}."
      )
    }

    conflicts <- intersect(include, exclude)
    if (length(conflicts)) {
      cli::cli_warn(
        c(
          "Preference{?s} in both {.arg include} and {.arg exclude}: {.val {conflicts}}.",
          "i" = "{.arg include} takes precedence."
        )
      )
    }

    prefs <- finalize_prefs(prefs[prefs$preference %in% include, ])
    return(prefs)
  }

  all_prefs <- prefs[["preference"]]

  if ("all" %in% source) {
    source <- NULL
  }

  if (!is.null(source)) {
    source_prefs <- prefs[prefs$source %in% source, ][["preference"]]
    all_prefs <- intersect(all_prefs, source_prefs)
  }

  all_prefs <- setdiff(all_prefs, exclude)

  if (isTRUE(exclude_os_prefs)) {
    all_prefs <- prefs_exclude_os_prefs(all_prefs)
  }

  finalize_prefs(prefs[prefs$preference %in% all_prefs, ])
}


.prefs_undo <- new.env(parent = emptyenv())

prefs_undo_push <- function(prefs) {
  base <- sprintf("%.6f", as.numeric(Sys.time()))
  key <- base
  suffix <- 0L
  while (exists(key, envir = .prefs_undo, inherits = FALSE)) {
    suffix <- suffix + 1L
    key <- paste0(base, ".", sprintf("%03d", suffix))
  }
  assign(key, prefs, envir = .prefs_undo)
  invisible(key)
}

cli_process_start <- function(...) {
  cli::cli_process_start(...)
}

cli_process_done <- function(...) {
  cli::cli_process_done(...)
}

cli_process_failed <- function(...) {
  cli::cli_process_failed(...)
}

prefs_preview_diff <- function(prefs, exclude_os_prefs = TRUE) {
  schema <- prefs_schema(quiet = TRUE)
  supported <- intersect(names(prefs), names(schema))
  current <- if (length(supported)) {
    prefs_rstudio_read(include = supported)
  } else {
    list()
  }

  status <- character(length(prefs))
  reason <- character(length(prefs))
  current_values <- vector("list", length(prefs))
  incoming_values <- vector("list", length(prefs))

  for (i in seq_along(prefs)) {
    name <- names(prefs)[[i]]
    current_values[i] <- current[name]
    incoming_values[i] <- prefs[i]

    if (!name %in% names(schema)) {
      status[[i]] <- "unsupported"
      reason[[i]] <- "Not supported by this RStudio version"
    } else if (
      isTRUE(exclude_os_prefs) && !name %in% prefs_exclude_os_prefs(name)
    ) {
      status[[i]] <- "excluded"
      reason[[i]] <- "Excluded as operating-system or machine-specific"
    } else if (pref_values_equal(current_values[[i]], incoming_values[[i]])) {
      status[[i]] <- "unchanged"
    } else {
      status[[i]] <- "changed"
    }
  }

  pref_results(
    preference = names(prefs),
    status = status,
    current = current_values,
    incoming = incoming_values,
    reason = reason,
    error = vector("list", length(prefs)),
    class = "rsprefs_preview"
  )
}

#' @export
print.rsprefs_preview <- function(x, ..., n = 20L) {
  checkmate::assert_int(n, lower = 0, null.ok = TRUE)
  total <- nrow(x)
  if (!is.null(n) && total > n) {
    x <- x[seq_len(n), ]
  }

  cli::cli_text("Snapshot restore preview:")
  for (i in seq_len(nrow(x))) {
    name <- x$preference[[i]]
    status <- x$status[[i]]
    width <- max(
      10,
      floor((cli::console_width() - nchar(name) - nchar(status) - 10) / 2)
    )
    current <- cli::ansi_strtrim(pref_value_label(x$current[[i]]), width)
    incoming <- cli::ansi_strtrim(pref_value_label(x$incoming[[i]]), width)
    cli::cli_text(
      "{.strong {name}} [{status}]: {current} -> {incoming}"
    )
  }
  if (total > nrow(x)) {
    cli::cli_text("... and {total - nrow(x)} more")
  }
  invisible(x)
}

pref_value_label <- function(x) {
  as.character(
    jsonlite::toJSON(x, null = "null", auto_unbox = TRUE, digits = NA)
  )
}

prefs_rstudio_write <- function(prefs, verbose = FALSE, with_undo = TRUE) {
  requires_rstudioapi(has_fun = "writeRStudioPreference")

  if (!length(prefs)) {
    results <- pref_results()
    cli::cli_alert_info("No preferences to update.")
    return(invisible(results))
  }

  schema <- prefs_schema(quiet = TRUE)
  supported <- intersect(names(prefs), names(schema))
  old <- if (length(supported)) {
    prefs_rstudio_read(include = supported)
  } else {
    list()
  }
  if (with_undo) {
    prefs_undo_push(old)
  }

  status <- character(length(prefs))
  reason <- character(length(prefs))
  current <- vector("list", length(prefs))
  incoming <- vector("list", length(prefs))
  errors <- vector("list", length(prefs))

  for (i in seq_along(prefs)) {
    name <- names(prefs)[[i]]
    current[i] <- old[name]
    incoming[i] <- prefs[i]

    if (!name %in% names(schema)) {
      status[[i]] <- "unsupported"
      reason[[i]] <- "Not supported by this RStudio version"
      next
    }

    if (pref_values_equal(current[[i]], incoming[[i]])) {
      status[[i]] <- "unchanged"
      if (verbose) {
        cli::cli_alert_info("{.strong {name}} is unchanged")
      }
      next
    }

    if (verbose) {
      id <- cli_process_start("{name}")
    }
    err <- tryCatch(
      {
        rs_write_rstudio_preference(
          name,
          incoming[[i]],
          type = schema[[name]]$type
        )
        NULL
      },
      error = identity
    )

    if (is.null(err)) {
      status[[i]] <- "updated"
      if (verbose) {
        cli_process_done(id, "+ {name}", done_class = "")
      }
    } else {
      status[[i]] <- "failed"
      reason[[i]] <- conditionMessage(err)
      errors[i] <- list(err)
      if (verbose) {
        cli_process_failed(
          id,
          "{.strong {name}} could not update preference"
        )
      }
      cli::cli_alert_danger(
        "Could not update {.strong {name}}: {conditionMessage(err)}"
      )
    }
  }

  results <- pref_results(
    preference = names(prefs),
    status = status,
    current = current,
    incoming = incoming,
    reason = reason,
    error = errors
  )
  prefs_report_outcomes(results)
  invisible(results)
}

pref_values_equal <- function(current, incoming) {
  normalize <- function(x) {
    json <- jsonlite::toJSON(
      x,
      null = "null",
      auto_unbox = TRUE,
      digits = NA
    )
    jsonlite::fromJSON(json, simplifyVector = FALSE)
  }
  identical(normalize(current), normalize(incoming))
}

pref_results <- function(
  preference = character(),
  status = character(),
  current = list(),
  incoming = list(),
  reason = character(),
  error = list(),
  class = "rsprefs_results"
) {
  results <- data.frame(
    preference = preference,
    status = status,
    reason = reason,
    stringsAsFactors = FALSE
  )
  results$current <- current
  results$incoming <- incoming
  results$error <- error
  class(results) <- c(class, "data.frame")
  results
}

prefs_report_outcomes <- function(results) {
  counts <- vapply(
    c("updated", "unchanged", "unsupported", "failed"),
    function(status) sum(results$status == status),
    integer(1)
  )
  cli::cli_alert_info(
    "Preferences: {counts[['updated']]} updated, {counts[['unchanged']]} unchanged, {counts[['unsupported']]} unsupported, {counts[['failed']]} failed."
  )

  unsupported <- results$preference[results$status == "unsupported"]
  if (length(unsupported)) {
    cli::cli_alert_warning(
      "Unsupported preference{?s}: {.strong {unsupported}}"
    )
  }
  failed <- results$preference[results$status == "failed"]
  if (length(failed)) {
    cli::cli_alert_danger("Failed preference{?s}: {.strong {failed}}")
  }
}

rs_write_rstudio_preference <- function(
  name,
  value,
  type = NULL,
  try_again = 2L
) {
  cast <- switch(
    type %||% prefs_schema(quiet = TRUE)[[name]][["type"]],
    integer = as.integer,
    real = ,
    number = as.double,
    string = as.character,
    boolean = as.logical,
    identity
  )
  if (identical(name, "editor_theme")) {
    rstudioapi::applyTheme(value)
    return()
  }
  tryCatch(
    rstudioapi::writeRStudioPreference(name, cast(value)),
    error = function(err) {
      is_type_mismatch <- grepl("type mismatch", tolower(err$message))
      if (try_again <= 0L || !is_type_mismatch) {
        rlang::abort(err$message)
      }
      expected <- sub("^.+expected <(.+?)>.+$", "\\1", tolower(err$message))
      rs_write_rstudio_preference(
        name,
        value,
        type = expected,
        try_again = try_again - 1L
      )
    }
  )
}

prefs_exclude_os_prefs <- function(pref_names) {
  if (is.list(pref_names)) {
    prefs <- pref_names
    pref_names <- names(prefs)
    return(prefs[prefs_exclude_os_prefs(pref_names)])
  }

  # We might want to exclude preferences that are generally system-specific
  ignored <- c(
    "initial_working_directory",
    "posix_terminal_shell",
    "custom_shell_command",
    "default_project_location",
    "rmd_preferred_template_path",
    "knit_working_dir",
    "git_exe_path",
    "svn_exe_path",
    "terminal_path",
    "rsa_key_path",
    "terminal_initial_directory",
    "file_monitor_ignored_components",
    "python_path"
  )
  setdiff(pref_names, ignored)
}

as_rs_pref <- function(x) {
  structure(x, class = "rs_pref")
}

#' @export
print.rs_pref <- function(x, ...) {
  parent <- if (!is.null(x$parent)) {
    paste0(paste(x$parent, collapse = "$"), "$")
  } else {
    ""
  }

  cli::cli_text("<rspref: {parent}{.strong {x$name}}>")
  cli::cli_text("{.emph {x$description}}")
  cli::cli_div(
    theme = list(
      span.dt = list(color = "yellow"),
      ".default span.dt" = list(color = "blue"),
      ".current span.dt" = list(color = "cyan"),
      ".type" = list(color = "silver"),
      ".type span.dd" = list("font-style" = "italic")
    )
  )
  cli::cli_dl()
  if ("type" %in% names(x)) {
    cli::cli_li(c(Type = x$type), class = "type")
  }
  if ("enum" %in% names(x)) {
    cli::cli_li(c(Options = "{jsonlite::toJSON(x$enum, auto_unbox = TRUE)}"))
  }
  if ("properties" %in% names(x)) {
    cli::cli_li(c(Properties = "{.pkg {names(x$properties)}}"))
  }
  default <- jsonlite::toJSON(x$default, auto_unbox = TRUE)
  default <- cli::ansi_strtrim(default, width = cli::console_width() - 14)
  cli::cli_li(
    c(Default = "{default}"),
    class = "default"
  )

  if (in_rstudio(has_fun = "readRStudioPreference")) {
    missing <- structure(list(), class = "missing")
    current <- rstudioapi::readRStudioPreference(x$name, missing)
    if (!identical(current, missing)) {
      current <- jsonlite::toJSON(current, auto_unbox = TRUE)
      current <- cli::ansi_strtrim(current, width = cli::console_width() - 14)
      cli::cli_li(c(Current = "{current}"), class = "current")
    }
  }

  invisible(x)
}

as_rs_pref_list <- function(x, name = NULL) {
  structure(x, class = "rs_pref_list", snap_name = name)
}

#' @export
print.rs_pref_list <- function(x, ..., n = NULL) {
  snap_name <- attr(x, "snap_name", exact = TRUE)
  if (!is.infinite(n %||% 1)) {
    checkmate::assert_int(n, null.ok = TRUE)
  }
  total <- length(x)
  if (is.null(n)) {
    if (total > 20) {
      x <- x[1:10]
    }
  } else {
    if (n < total) {
      x <- x[seq_len(n)]
    }
  }
  if (!is.null(snap_name)) {
    cli::cli_div(
      class = "hdr",
      theme = list(.hdr = list("font-style" = "italic"))
    )
    cli::cli_text('<snapshot {.field "{snap_name}"}>')
    cli::cli_end()
  }
  purrr::iwalk(x, function(pref, name) {
    if (inherits(pref, "rs_pref")) {
      pref_json <- jsonlite::toJSON(
        pref$default,
        auto_unbox = TRUE,
        force = TRUE
      )
    } else {
      pref_json <- jsonlite::toJSON(pref, auto_unbox = TRUE, force = TRUE)
      if (is.logical(pref)) {
        if (isTRUE(pref)) {
          pref_json <- cli::col_yellow(pref_json)
        } else {
          pref_json <- cli::col_red(pref_json)
        }
      }
      if (is.character(pref)) {
        pref_json <- cli::col_cyan(pref_json)
      }
      if (!is.list(pref)) {
        pref_json <- cli::col_magenta(pref_json)
      }
    }
    pref_json <- cli::ansi_strtrim(
      pref_json,
      width = cli::console_width() - nchar(name) - 4
    )
    name <- cli::col_blue(name)
    cli::cli_text("{name}: {pref_json}")
  })
  if (total > length(x)) {
    cli::cli_text(
      cli::col_silver(sprintf("... and %s more", total - length(x)))
    )
  }
}
