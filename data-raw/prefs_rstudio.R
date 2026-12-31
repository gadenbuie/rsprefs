pkgload::load_all(here::here())
library(purrr)

tags_gh <- gh::gh(
  "/repos/rstudio/rstudio/git/refs/tags"
)

tags <-
  tags_gh %>%
  map_dfr(
    ~ list(
      tag = .x$ref,
      sha = .x$object$sha %||% NA_character_,
      tag_url = .x$url
    )
  )

# Tags are released versions of RStudio IDE. The prefs schema JSON was added in 1.3.
tags$version <- map_chr(tags$tag, function(tag) {
  tag <- sub("refs/tags/v?", "", tag)
  tryCatch(as.character(rstudio_version(tag)), error = function(...) NA_character_)
})
tags <- tags[
  !is.na(tags$version) & package_version(tags$version) >= package_version("1.3"),
]
tags <- tags[order(package_version(tags$version)), ]

tags_names <- sub("refs/tags/v?", "", tags$tag)
tags_ref <- c(set_names(tags$tag, tags_names), latest = "main")

revisions <- map(tags_ref, function(ref) {
  gh::gh(
    "/repos/rstudio/rstudio/contents/{file_path}",
    file_path = "src/cpp/session/resources/schema/user-prefs-schema.json",
    ref = ref
  )
})

versions <- revisions %>% map_dfr(`[`, "content", .id = "ref")
versions$digest <- map_chr(versions$content, digest::digest)
versions <- versions[!duplicated(versions$digest) | versions$ref == "latest", ]

validate_prefs_schema <- function(schema, ref) {
  valid <-
    inherits(schema, "rs_pref_list") &&
    length(schema) > 0 &&
    !is.null(names(schema)) &&
    all(nzchar(names(schema))) &&
    all(map_lgl(schema, ~ inherits(.x, "rs_pref")))
  if (!valid) {
    stop("Preference schema for ", ref, " is not a named preference list.")
  }
  schema
}

rstudio_prefs <-
  versions[c("content", "ref")] %>%
  reduce(set_names) %>%
  imap(function(content, ref) {
    content <- base64enc::base64decode(content)
    content <- rawToChar(content)
    validate_prefs_schema(prefs_schema_prepare(content), ref)
  })

previous_prefs <- readRDS(here::here("inst", "prefs_rstudio.rds"))
latest_prefs <- rstudio_prefs$latest
pref_signature <- function(pref) {
  as.character(jsonlite::toJSON(pref, auto_unbox = TRUE, null = "null", digits = NA))
}
added <- setdiff(names(latest_prefs), names(previous_prefs))
removed <- setdiff(names(previous_prefs), names(latest_prefs))
common <- intersect(names(previous_prefs), names(latest_prefs))
changed <- common[
  !map_lgl(common, ~ identical(
    pref_signature(previous_prefs[[.x]]),
    pref_signature(latest_prefs[[.x]])
  ))
]

summary_details <- function(title, names, cap = 20L) {
  if (!length(names)) {
    return(character())
  }
  shown <- head(names, cap)
  c(
    "",
    paste0("### ", title),
    paste0("- `", shown, "`"),
    if (length(names) > cap) paste0("- ... and ", length(names) - cap, " more")
  )
}
summary_lines <- c(
  "Weekly refresh of RStudio preference data from `data-raw/prefs_rstudio.R`.",
  "",
  sprintf("- Added preferences: %d", length(added)),
  sprintf("- Removed preferences: %d", length(removed)),
  sprintf("- Changed preferences: %d", length(changed)),
  "",
  "Please review the changes before merging.",
  summary_details("Added", added),
  summary_details("Removed", removed),
  summary_details("Changed", changed)
)
writeLines(
  summary_lines,
  file.path(Sys.getenv("RUNNER_TEMP", tempdir()), "rstudio-prefs-pr.md")
)

# Write a JSON version of prefs for better diffs
jsonlite::write_json(
  rstudio_prefs,
  here::here("data-raw/rstudio_prefs.json"),
  pretty = TRUE,
  auto_unbox = TRUE,
  null = "null",
  force = TRUE
)

prefs_rstudio_v <- rstudio_prefs[setdiff(names(rstudio_prefs), "latest")]
prefs_rstudio <- rstudio_prefs$latest

saveRDS(prefs_rstudio, here::here("inst", "prefs_rstudio.rds"), version = 3)
usethis::use_data(prefs_rstudio_v, overwrite = TRUE)
