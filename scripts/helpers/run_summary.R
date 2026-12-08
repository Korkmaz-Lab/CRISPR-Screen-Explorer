# scripts/helpers/run_summary.R: part of CRISPR Screen Explorer (GPL-3.0-or-later; see LICENSE and README.md).
suppressPackageStartupMessages({
  library(yaml)
})

invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "en_US.UTF-8")))
if (!l10n_info()$`UTF-8`) warning("Could not switch to a UTF-8 locale; non-ASCII text may be escaped")

project_root <- function() {
  if (!file.exists("config/params.yaml")) {
    stop("Run scripts from the project root (config/params.yaml not found in ", getwd(), ")")
  }
  normalizePath(".")
}

load_params <- function(path = "config/params.yaml") {
  project_root()
  yaml::yaml.load(paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n"))
}

md5 <- function(path) {
  unname(tools::md5sum(path))
}

now_stamp <- function(t = Sys.time()) {
  format(t, "%Y-%m-%d %H:%M:%S %z")
}

Summary <- setRefClass(
  "Summary",
  fields = list(name = "character", params = "list", start = "POSIXct",
                inputs = "character", outputs = "character", numbers = "list", notes = "character"),
  methods = list(
    initialize = function(name = "", params = list(), ...) {
      initFields(name = name, params = params, start = Sys.time(),
                 inputs = character(), outputs = character(), numbers = list(), notes = character(), ...)
    },
    input = function(path) { inputs <<- c(inputs, path); invisible(.self) },
    output = function(path) { outputs <<- c(outputs, path); invisible(.self) },
    number = function(key, value) { numbers[[key]] <<- value; invisible(.self) },
    note = function(text) { notes <<- c(notes, text); invisible(.self) },
    write = function(path) {
      end <- Sys.time()
      fmt_files <- function(x) {
        if (length(x) == 0) return("  (none)")
        vapply(x, function(f) {
          if (file.exists(f)) sprintf("  %s  %s  %.0f bytes", md5(f), f, file.size(f))
          else sprintf("  MISSING  %s", f)
        }, character(1))
      }
      fmt_numbers <- if (length(numbers) == 0) "  (none)" else
        vapply(names(numbers), function(k) paste0("  ", k, ": ", paste(format(numbers[[k]]), collapse = ", ")),
               character(1))
      lines <- c(
        paste0("summary: ", name),
        paste0("start: ", now_stamp(start), " [script output]"),
        paste0("end: ", now_stamp(end), " [script output]"),
        sprintf("run_time_seconds: %.2f", as.numeric(difftime(end, start, units = "secs"))),
        paste0("R: ", R.version.string),
        "parameters:", paste0("  ", strsplit(yaml::as.yaml(params), "\n")[[1]]),
        "inputs:", fmt_files(inputs),
        "numbers:", fmt_numbers,
        "outputs:", fmt_files(outputs),
        if (length(notes)) c("notes:", paste0("  ", notes)) else character()
      )
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      prev <- if (file.exists(path)) sub("^session_info: (\\S+).*$", "\\1", grep("^session_info: ", readLines(path), value = TRUE)) else character()
      others <- setdiff(list.files(dirname(path), pattern = "_summary[.]txt$"), basename(path))
      si_name <- if (length(prev) == 1) prev else if (length(others)) paste0("sessionInfo_", name, ".txt") else "sessionInfo.txt"
      si_path <- file.path(dirname(path), si_name)
      writeLines(capture.output(sessionInfo()), si_path)
      lines <- append(lines, paste0("session_info: ", si_name, "  ", md5(si_path)), after = 5)
      writeLines(lines, path)
      invisible(path)
    }
  )
)
