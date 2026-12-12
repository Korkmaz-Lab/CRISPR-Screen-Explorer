# scripts/helpers/docker_selfcheck.R: part of CRISPR Screen Explorer (GPL-3.0-or-later; see LICENSE and README.md).
.read_params <- function(root = ".")
  yaml::yaml.load(paste(readLines(file.path(root, "config/params.yaml"), encoding = "UTF-8", warn = FALSE), collapse = "\n"))

.app_packages <- function(root = ".") {
  ex <- parse(file.path(root, "app/R/views.R"), keep.source = FALSE)
  hit <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("SOFTWARE_PKGS")), ex)
  if (length(hit) != 1) stop("SOFTWARE_PKGS not found once in app/R/views.R")
  eval(hit[[1]][[3]], baseenv())
}

selfcheck_dependencies <- function(pkgs) {
  db <- utils::installed.packages()
  dep <- tools::package_dependencies(pkgs, db = db, which = c("Depends", "Imports"), recursive = TRUE)
  base <- rownames(db)[db[, "Priority"] %in% "base"]
  sort(setdiff(unique(c(pkgs, unlist(dep))), c(base, "R")))
}

selfcheck_required <- function(root = ".") {
  app <- readLines(file.path(root, "app/app.R"), warn = FALSE)
  app <- app[!grepl("^\\s*#", app)]
  q <- unlist(regmatches(app, gregexpr('"[^"]*"', app)))
  q <- gsub('"', "", q)
  sourced <- grep("^(scripts|app)/.+\\.R$", q, value = TRUE)
  www <- sub("\\?.*$", "", grep("^[A-Za-z0-9_./-]+\\.(js|svg|png|css)(\\?.*)?$", q, value = TRUE))
  www <- ifelse(startsWith(www, "app/www/"), www, file.path("app/www", www))
  named <- unlist(lapply(file.path(root, intersect(sourced, list.files(root, recursive = TRUE))), function(f) {
    x <- readLines(f, warn = FALSE); x <- x[!grepl("^\\s*#", x)]
    gsub('"', "", unlist(regmatches(x, gregexpr('"(config|literature|data)/[^"]+\\.(tsv|yaml|cff|sqlite)"', x))))
  }))
  pr <- .read_params(root)
  unique(c("app/app.R", sourced, "config/params.yaml", pr$app_data$db_file, pr$app_data$wording,
           pr$app_data$sign_conventions, pr$app_data$control_patterns, pr$app_data$gene_id_fixes,
           pr$app_data$direction_references,
           "CITATION.cff", sort(unique(named)), www))
}

selfcheck_allowed <- function(f) {
  !grepl("(^|/)(\\.DS_Store|\\.Rhistory|\\.RData)$", f) &
    (grepl("^app/(app\\.R|README\\.md|R/[^/]+\\.R|www/.+)$", f) | grepl("^config/[^/]+$", f) |
       f == "scripts/helpers/docker_selfcheck.R")
}

selfcheck_main <- function(strict = FALSE) {
  ok <- TRUE
  note <- function(...) cat(sprintf(...), "\n", sep = "")
  fail <- function(...) { ok <<- FALSE; cat("  MISSING: ", sprintf(...), "\n", sep = "") }
  have <- function(f) file.exists(f)

  note("[1] R version")
  pr <- .read_params(".")
  rv <- paste(R.version$major, R.version$minor, sep = ".")
  if (!identical(rv, pr$docker$r_version)) fail("R %s (params docker.r_version), running %s", pr$docker$r_version, rv)
  else note("    R %s", rv)

  req <- selfcheck_required(".")
  groups <- list("[2] R files the app sources" = grep("\\.R$", req, value = TRUE),
                 "[3] config and data files" = req[!grepl("\\.R$", req) & !startsWith(req, "app/www/")],
                 "[4] static files linked by app/app.R" = grep("^app/www/", req, value = TRUE))
  for (g in names(groups)) {
    note(g)
    for (f in groups[[g]]) if (!have(f)) fail("%s", f)
    note("    %d files", length(groups[[g]]))
  }

  note("[5] R packages")
  if (have("app/R/views.R")) {
    pk <- .app_packages(".")
    for (p in pk) {
      v <- tryCatch(as.character(utils::packageVersion(p)), error = function(err) NA_character_)
      if (is.na(v) || !requireNamespace(p, quietly = TRUE)) fail("R package %s", p) else note("    %-11s %s", p, v)
    }
    deps <- selfcheck_dependencies(pk)
    bad <- character(0)
    for (p in deps) {
      msg <- tryCatch({ loadNamespace(p); "" }, error = function(err) conditionMessage(err))
      if (nzchar(msg)) { bad <- c(bad, p); fail("R package %s does not load: %s", p, gsub("\\s+", " ", msg)) }
    }
    if (!length(bad)) note("    %d packages (the app's %d and what they need): all load", length(deps), length(pk))
  }

  note("[6] data file")
  if (have(pr$app_data$db_file) && have("app/R/data_access.R")) {
    e <- new.env()
    suppressMessages(sys.source("app/R/data_access.R", envir = e))
    res <- tryCatch({
      con <- e$orcs_open(pr$app_data$db_file)
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      n <- DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM screens")$n
      if (!"depmap_codep" %in% DBI::dbListTables(con)) stop("no depmap_codep table (rebuild the data file)")
      ref_id <- DBI::dbGetQuery(con, "SELECT MIN(SCREEN_ID) id FROM screens WHERE direction_reference <> ''")$id
      wording <- e$load_wording(pr$app_data$wording); refs <- e$load_references()
      for (id in c(ref_id, 2470L)) {
        dt <- e$direction_text(e$get_screen(con, id), con, wording, refs)
        if (!NROW(dt) && !length(dt)) stop("no direction sentences for screen ", id)
      }
      list(n = n, ref_id = ref_id)
    }, error = function(err) conditionMessage(err))
    if (is.list(res) && res$n > 0) {
      note("    %s opens: %s screens", pr$app_data$db_file, format(res$n, big.mark = ","))
      note("    direction sentences of screen %d (with a reference) and of 2470: made", res$ref_id)
    } else fail("%s does not open, holds no screens, or a screen cannot be shown (%s)", pr$app_data$db_file, res)
  }

  if (strict) {
    note("[7] no stray files")
    all_files <- list.files(".", recursive = TRUE, all.files = TRUE, no.. = TRUE)
    stray <- all_files[!(all_files %in% req) & !selfcheck_allowed(all_files)]
    for (s in stray) { ok <- FALSE; cat("  SHOULD NOT SHIP: ", s, "\n", sep = "") }
    if (!length(stray)) note("    %d files, all on the whitelist", length(all_files))
  }

  if (!ok) { cat("\nFAILED. This tree cannot serve the app (see the lines above).\n"); quit(status = 1L) }
  cat("\nOK. Everything the app opens is present.\n")
}

if (sys.nframe() == 0L) selfcheck_main(strict = "--strict" %in% commandArgs(trailingOnly = TRUE))
