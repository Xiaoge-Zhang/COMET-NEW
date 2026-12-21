# Both the Shiny tab and the command-line demo embed the same standalone report.
cas_report_html <- function(result, app_dir) {
  stopifnot(inherits(result, "cas_search"))
  template <- readLines(file.path(app_dir, "surrogate_report.html"), encoding = "UTF-8", warn = FALSE)
  marker <- which(template == "<!-- SEARCH_DATA -->")
  script <- which(template == "<!-- TRAJECTORY_SCRIPT -->")
  stopifnot(length(marker) == 1L, length(script) == 1L)
  # Inline the plot so downloaded reports remain usable offline.
  template[script] <- paste(readLines(file.path(app_dir, "surrogate_trajectory.js"),
                                     encoding = "UTF-8", warn = FALSE), collapse = "\n")
  payload <- jsonlite::toJSON(unclass(result), dataframe = "rows", auto_unbox = TRUE,
                            digits = 12, na = "null", null = "null")
  # Do not allow a source label or an ID to terminate the script element.
  template[marker] <- gsub("<", "\\u003c", payload, fixed = TRUE)
  paste(template, collapse = "\n")
}
