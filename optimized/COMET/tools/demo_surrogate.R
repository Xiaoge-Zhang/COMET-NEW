# From the repository root: Rscript optimized/COMET/tools/demo_surrogate.R
# From the COMETopt RStudio project: source("tools/demo_surrogate.R")
local({
  # source() and Rscript supply the script path in different places.
  files <- unlist(lapply(sys.frames(), function(frame) frame$ofile), use.names = FALSE)
  sourced <- length(files) > 0L
  script <- if (sourced) utils::tail(files, 1L) else
    sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1L])
  root <- dirname(dirname(normalizePath(script, mustWork = TRUE)))
  app_dir <- file.path(root, "shiny_app")
  args <- if (sourced) character() else commandArgs(trailingOnly = TRUE)
  help <- paste(
    "Rscript demo_surrogate.R [--seed INTEGER] [--out DIRECTORY]",
    "Run a synthetic Amended-CAS replay using the checked-out COMET source.",
    "Default output is a new timestamped directory under the system temporary folder.",
    "Existing output files are never overwritten.", sep = "\n")

  demo <- function() {
    if (any(args %in% c("-h", "--help"))) {
      cat(help, "\n")
      return(invisible(NULL))
    }
    settings <- list()
    out <- tempfile(paste0("COMET-", format(Sys.time(), "%Y%m%d-%H%M%S"), "-"),
                    tmpdir = dirname(tempdir()))
    while (length(args)) {
      flag <- sub("=.*", "", args[1L])
      if (!flag %in% c("--out", "--seed")) stop(help, call. = FALSE)
      if (grepl("=", args[1L], fixed = TRUE)) {
        value <- sub("^[^=]*=", "", args[1L])
        args <- args[-1L]
      } else {
        value <- args[2L]
        args <- args[-c(1L, 2L)]
      }
      if (is.na(value) || !nzchar(value) || startsWith(value, "--")) stop(help, call. = FALSE)
      if (flag == "--out") {
        out <- value
      } else {
        seed <- suppressWarnings(as.numeric(value))
        if (!is.finite(seed) || seed < 0 || seed != floor(seed) || seed > .Machine$integer.max)
          stop("Choose a seed from 0 to 2147483647.", call. = FALSE)
        settings$seed <- seed
      }
    }
    targets <- c("run.log", "policy_log.csv", "replications.csv", "stages.csv", "report.html")
    if (any(file.exists(file.path(out, targets))))
      stop("Report files already exist. Choose another --out directory.", call. = FALSE)
    if (!dir.exists(out) && !dir.create(out, recursive = TRUE))
      stop("Cannot create the output directory.", call. = FALSE)
    out <- normalizePath(out, winslash = "/")

    for (name in c("surrogate_data", "surrogate_gp", "surrogate", "surrogate_print")) {
      sys.source(file.path(root, "R", paste0(name, ".R")), envir = environment())
    }
    cat("COMET surrogate demo | Amended CAS historical replay\n")
    settings$source <- cas_replay_source(app_dir)
    settings$progress <- function(title, total, ids, added) {
      cat(sprintf("[%5d completed] %-27s  %3d %-8s  +%d replicates\n",
                  total, title, length(ids), if (length(ids) == 1L) "policy" else "policies", added))
      flush.console()
    }
    result <- do.call(optimize_cas, settings)
    # Call the method directly since the demo can run without package registration.
    print.cas_search(result)
    log <- utils::capture.output(print.cas_search(result, detail = TRUE))
    writeLines(enc2utf8(log), file.path(out, "run.log"), useBytes = TRUE)
    csv <- c(policy_log = "log", replications = "draws", stages = "stages")
    for (name in names(csv)) {
      utils::write.csv(result[[csv[[name]]]], file.path(out, paste0(name, ".csv")), row.names = FALSE,
                       na = "", fileEncoding = "UTF-8")
    }
    cat("\nRun log and CSV files saved in ", out, "\n", sep = "")
    available <- requireNamespace("jsonlite", quietly = TRUE)
    if (!available && .Platform$OS.type == "windows") {
      # A sandboxed Rscript can see a different LOCALAPPDATA from RStudio.
      version <- paste(R.version$major, sub("\\..*", "", R.version$minor), sep = ".")
      lib <- file.path(Sys.getenv("USERPROFILE"), "AppData", "Local", "R", "win-library", version)
      if (dir.exists(lib)) available <- requireNamespace("jsonlite", lib.loc = lib, quietly = TRUE)
    }
    if (available) {
      sys.source(file.path(app_dir, "surrogate_report.R"), envir = environment())
      html <- cas_report_html(result, app_dir)
      path <- file.path(out, "report.html")
      writeLines(enc2utf8(as.character(html)), path, useBytes = TRUE)
      cat("Open the report at ", path, "\n", sep = "")
    } else {
      message("Install jsonlite to include the interactive HTML report.")
    }
    invisible(result)
  }
  demo()
})
