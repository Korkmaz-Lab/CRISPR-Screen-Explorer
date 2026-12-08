# scripts/phase1_intake/read_orcs.R: part of CRISPR Screen Explorer (GPL-3.0-or-later; see LICENSE and README.md).
suppressPackageStartupMessages(library(data.table))

ORCS_MISSING <- "-"
ORCS_N_SCORES <- 5L
GENE_COLS <- c("screen_id", "identifier_id", "identifier_type", "symbol", "aliases", "organism_id",
               "organism", paste0("score_", seq_len(ORCS_N_SCORES)), "hit")

.read_tab <- function(path) {
  dt <- fread(path, sep = "\t", quote = "", colClasses = "character", na.strings = NULL,
              encoding = "UTF-8", showProgress = FALSE, strip.white = FALSE)
  setnames(dt, 1, sub("^#", "", names(dt)[1]))
  dt
}

.na_dash <- function(x) { x[x == ORCS_MISSING | x == ""] <- NA_character_; x }

.to_num <- function(x) {
  x <- .na_dash(x)
  n <- suppressWarnings(as.numeric(x))
  list(value = n, n_bad = sum(!is.na(x) & is.na(n)))
}

HIT_ALLOWED <- c("YES", "NO", "N/A", ORCS_MISSING)
.to_hit <- function(x) {
  out <- rep(NA, length(x))
  out[x == "YES"] <- TRUE
  out[x == "NO"] <- FALSE
  out
}

orcs_file_type <- function(path) {
  first <- readLines(path, n = 1L, encoding = "UTF-8", warn = FALSE)
  cols <- strsplit(sub("^#", "", first), "\t", fixed = TRUE)[[1]]
  if (cols[1] == "SCREEN_ID" && "SOURCE_ID" %in% cols && "SCORE_COL_COUNT" %in% cols) return("index")
  if (cols[1] == "SCREEN_ID" && "SCORE.1" %in% toupper(cols) && "HIT" %in% toupper(cols)) return("screen")
  if (cols[1] == "IDENTIFIER_ID" && any(grepl("^[0-9]+-SCORE\\.1$", cols, ignore.case = TRUE))) return("matrix")
  stop("Not a recognised ORCS file (header starts: ", paste(head(cols, 4), collapse = ", "), "): ", path)
}

read_orcs_index <- function(path) {
  dt <- .read_tab(path)
  for (col in names(dt)) set(dt, j = col, value = .na_dash(dt[[col]]))
  dt[, SCREEN_ID := as.integer(SCREEN_ID)]
  for (col in intersect(c("SCORES_SIZE", "FULL_SIZE", "NUMBER_OF_HITS", "SCORE_COL_COUNT", "ORGANISM_ID"),
                        names(dt))) {
    set(dt, j = col, value = as.integer(dt[[col]]))
  }
  dt[]
}

score_labels <- function(screens) {
  out <- rbindlist(lapply(seq_len(ORCS_N_SCORES), function(i) {
    data.table(screen_id = screens$SCREEN_ID, score = i,
               score_type = screens[[paste0("SCORE.", i, "_TYPE")]],
               in_use = i <= screens$SCORE_COL_COUNT)
  }))
  setorder(out, screen_id, score)
  out[in_use == TRUE, .(screen_id, score, score_type)]
}

.finish_genes <- function(dt, problems, source) {
  out <- dt[, .(screen_id = as.integer(screen_id), identifier_id, identifier_type,
                symbol, aliases = .na_dash(aliases), organism_id = as.integer(organism_id), organism)]
  for (i in seq_len(ORCS_N_SCORES)) {
    r <- .to_num(dt[[paste0("SCORE.", i)]])
    if (r$n_bad > 0) problems[[length(problems) + 1]] <-
      sprintf("%s: SCORE.%d has %d values that are not numbers", source, i, r$n_bad)
    set(out, j = paste0("score_", i), value = r$value)
  }
  bad_hit <- sum(!dt$HIT %in% HIT_ALLOWED)
  if (bad_hit > 0) problems[[length(problems) + 1]] <-
    sprintf("%s: %d HIT values are not YES/NO/N/A", source, bad_hit)
  out[, hit := .to_hit(dt$HIT)]
  dup <- out[, .N, by = .(screen_id, identifier_id)][N > 1]
  if (nrow(dup) > 0) problems[[length(problems) + 1]] <-
    sprintf("%s: %d gene identifiers appear more than once in a screen", source, nrow(dup))
  setcolorder(out, GENE_COLS)
  setorder(out, screen_id, identifier_id)
  list(genes = out[], problems = problems)
}

read_orcs_screen <- function(path, problems = list()) {
  dt <- .read_tab(path)
  setnames(dt, c("SCREEN_ID", "IDENTIFIER_ID", "IDENTIFIER_TYPE", "OFFICIAL_SYMBOL", "ALIASES", "ORGANISM_ID",
                 "ORGANISM_OFFICIAL"),
           c("screen_id", "identifier_id", "identifier_type", "symbol", "aliases", "organism_id", "organism"))
  .finish_genes(dt, problems, basename(path))
}

read_orcs_matrix <- function(path, problems = list()) {
  dt <- .read_tab(path)
  setnames(dt, names(dt), sub("^([0-9]+)-(.*)$", "\\1-\\U\\2", names(dt), perl = TRUE))
  fixed <- c("IDENTIFIER_ID", "IDENTIFIER_TYPE", "OFFICIAL_SYMBOL", "ALIASES", "ORGANISM_ID", "ORGANISM_OFFICIAL")
  ids <- unique(sub("-.*$", "", setdiff(names(dt), fixed)))
  long <- rbindlist(lapply(ids, function(id) {
    cols <- c(paste0(id, "-SCORE.", seq_len(ORCS_N_SCORES)), paste0(id, "-HIT"))
    part <- dt[, c(fixed, cols), with = FALSE]
    setnames(part, cols, c(paste0("SCORE.", seq_len(ORCS_N_SCORES)), "HIT"))
    part[, screen_id := id]
  }))
  all_missing <- Reduce(`&`, lapply(paste0("SCORE.", seq_len(ORCS_N_SCORES)),
                                    function(c) long[[c]] == ORCS_MISSING)) &
    long$HIT %in% c(ORCS_MISSING, "N/A")
  long <- long[!all_missing]
  setnames(long, fixed, c("identifier_id", "identifier_type", "symbol", "aliases", "organism_id", "organism"))
  .finish_genes(long, problems, basename(path))
}

check_against_index <- function(genes, screens, problems = list()) {
  in_data <- sort(unique(genes$screen_id))
  missing_index <- setdiff(in_data, screens$SCREEN_ID)
  if (length(missing_index)) problems[[length(problems) + 1]] <-
    sprintf("screens in the data file but not in the index: %s", paste(missing_index, collapse = ", "))

  for (sid in intersect(in_data, screens$SCREEN_ID)) {
    k <- screens[SCREEN_ID == sid, SCORE_COL_COUNT]
    g <- genes[screen_id == sid]
    for (i in seq_len(ORCS_N_SCORES)) {
      n_val <- sum(!is.na(g[[paste0("score_", i)]]))
      if (i <= k && n_val == 0) problems[[length(problems) + 1]] <-
        sprintf("screen %d: SCORE.%d is listed in the index but empty in the data", sid, i)
      if (i > k && n_val > 0) problems[[length(problems) + 1]] <-
        sprintf("screen %d: SCORE.%d has %d values but the index lists only %d score columns", sid, i, n_val, k)
    }
    n_hits_data <- sum(g$hit, na.rm = TRUE)
    n_hits_index <- screens[SCREEN_ID == sid, NUMBER_OF_HITS]
    if (!is.na(n_hits_index) && n_hits_data != n_hits_index) problems[[length(problems) + 1]] <-
      sprintf("screen %d: %d hits in the data, %d in the index", sid, n_hits_data, n_hits_index)
    n_genes_index <- screens[SCREEN_ID == sid, SCORES_SIZE]
    if (!is.na(n_genes_index) && nrow(g) != n_genes_index) problems[[length(problems) + 1]] <-
      sprintf("screen %d: %d genes in the data, %d in the index (SCORES_SIZE)", sid, nrow(g), n_genes_index)
  }
  problems
}

read_orcs <- function(data_path, index_path) {
  type <- orcs_file_type(data_path)
  if (type == "index") stop("Give the screen or matrix file as data_path, the index as index_path")
  if (orcs_file_type(index_path) != "index") stop("index_path is not an ORCS index file: ", index_path)
  screens <- read_orcs_index(index_path)
  res <- if (type == "screen") read_orcs_screen(data_path) else read_orcs_matrix(data_path)
  genes <- res$genes
  problems <- res$problems

  problems <- check_against_index(genes, screens, problems)
  in_data <- sort(unique(genes$screen_id))
  list(screens = screens[SCREEN_ID %in% in_data], genes = genes,
       problems = unlist(problems), file_type = type)
}
