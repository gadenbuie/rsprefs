local_fake_rstudio_prefs <- function(env = parent.frame()) {
  prefs <- data.frame(
    preference = c("editor_theme", "font_size", "git_exe_path", "word_wrap"),
    source = c("user", "project", "computed", "default"),
    stringsAsFactors = FALSE
  )
  prefs$value <- list("Merbivore", 12L, "/usr/bin/git", TRUE)

  local_mocked_bindings(
    requires_rstudioapi = function(...) invisible(NULL),
    rstudio_all_prefs = function() prefs,
    .env = env
  )

  invisible(prefs)
}
