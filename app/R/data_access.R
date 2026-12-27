# app/R/data_access.R: part of CRISPR Screen Explorer (GPL-3.0-or-later; see LICENSE and README.md).
suppressPackageStartupMessages({ library(data.table); library(DBI); library(RSQLite) })

ORCS_TABLES <- c("genes", "gene_info", "screens", "score_labels", "sign_conventions", "depmap_essentials",
                 "depmap_effect", "id_fixes", "release")

orcs_open <- function(path) {
  if (!file.exists(path)) stop("app data file not found: ", path)
  con <- dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  missing <- setdiff(ORCS_TABLES, dbListTables(con))
  if (length(missing)) { dbDisconnect(con); stop("app data file lacks tables: ", paste(missing, collapse = ", ")) }
  con
}

orcs_release <- function(con) {
  r <- dbGetQuery(con, "SELECT name, value FROM release")
  setNames(r$value, r$name)
}

get_screen <- function(con, id) {
  meta <- as.data.table(dbGetQuery(con, "SELECT * FROM screens WHERE SCREEN_ID = ?", params = list(id)))
  if (nrow(meta) != 1) stop("no screen with id ", id)
  scores <- as.data.table(dbGetQuery(con, "SELECT score, score_type FROM score_labels WHERE screen_id = ? ORDER BY score",
                                     params = list(id)))
  genes <- as.data.table(dbGetQuery(con, paste(
    "SELECT g.row_in_screen, g.gene_key, i.identifier_id, i.identifier_type, i.symbol, i.aliases,",
    "g.score_1, g.score_2, g.score_3, g.score_4, g.score_5, g.hit, g.direction, i.control, i.control_kind",
    "FROM genes g JOIN gene_info i ON g.gene_key = i.gene_key WHERE g.screen_id = ? ORDER BY g.row_in_screen"),
    params = list(id)))
  genes[, hit := as.logical(hit)]
  genes[, direction := as.integer(direction)]
  controls <- genes[control %in% 1L][, control := NULL]
  genes <- genes[!control %in% 1L][, c("control", "control_kind") := NULL]
  genes[, `:=`(n_rows_gene = .N, rows_disagree_hit = uniqueN(hit) > 1), by = identifier_id]
  id_fixes <- as.data.table(dbGetQuery(con, "SELECT from_id, to_id, symbol, ncbi_name, rows FROM id_fixes WHERE screen_id = ?
    ORDER BY symbol", params = list(id)))
  list(meta = meta, scores = scores, genes = genes[], controls = controls[], id_fixes = id_fixes)
}

load_wording <- function(path = "config/wording.tsv") {
  fread(path, sep = "\t", quote = "", colClasses = "character", na.strings = NULL)
}

screen_convention <- function(con, meta) {
  if (meta$direction_class != "per_gene_signed") return(data.table())
  cv <- as.data.table(dbGetQuery(con, "SELECT * FROM sign_conventions WHERE signed_type = ? AND analysis = ?",
                                 params = list(meta$signed_type, meta$ANALYSIS)))
  exact <- cv[source_id == meta$SOURCE_ID]
  out <- if (nrow(exact)) exact else cv[source_id == "*"]
  if (nrow(out) > 1) stop("more than one sign convention for screen ", meta$SCREEN_ID)
  out
}

.COUNT_KEYS <- c("n", "m", "k", "h", "N", "M", "a", "b", "c", "P", "Q", "R")
.fill <- function(text, values) {
  for (k in names(values)) {
    v <- values[[k]]
    if (length(v) == 1 && !is.na(v)) {
      num <- suppressWarnings(as.numeric(gsub(",", "", as.character(v), fixed = TRUE)))
      if (!is.na(num)) text <- gsub(paste0("\\{", k, "\\|([^|}]*)\\|([^}]*)\\}"), if (num == 1) "\\1" else "\\2", text)
      if (k %in% .COUNT_KEYS && is.numeric(v) && v == round(v)) v <- format(v, big.mark = ",", scientific = FALSE, trim = TRUE)
    }
    text <- gsub(paste0("{", k, "}"), v, text, fixed = TRUE)
  }
  text
}
.fill_rows <- function(text, values) {
  n <- if (any(lengths(values) == 0)) 0L else max(lengths(values)); text <- rep(text, n)
  for (k in names(values)) {
    v <- rep(values[[k]], length.out = n); ok <- !is.na(v); s <- as.character(v)
    if (any(grepl(paste0("{", k, "|"), text, fixed = TRUE))) {
      num <- suppressWarnings(as.numeric(gsub(",", "", s, fixed = TRUE)))
      for (one in c(TRUE, FALSE)) {
        i <- which(ok & !is.na(num) & (num == 1) == one)
        text[i] <- gsub(paste0("\\{", k, "\\|([^|}]*)\\|([^}]*)\\}"), if (one) "\\1" else "\\2", text[i])
      }
    }
    if (k %in% .COUNT_KEYS && is.numeric(v)) {
      i <- which(ok & v == round(v)); s[i] <- format(v[i], big.mark = ",", scientific = FALSE, trim = TRUE)
    }
    same <- unique(text); group <- match(text, same)
    for (j in seq_along(same)) {
      part <- strsplit(paste0(same[j], "\r"), paste0("{", k, "}"), fixed = TRUE)[[1]]
      if (length(part) < 2) next
      i <- which(group == j); x <- part[1]
      for (after in part[-1]) x <- paste0(x, s[i], after)
      x <- substr(x, 1, nchar(x) - 1); x[is.na(s[i])] <- NA; text[i] <- x
    }
  }
  text
}

load_references <- function(path = "config/direction_references.tsv") {
  fread(path, sep = "\t", quote = "", colClasses = "character", na.strings = "")
}
reference_text <- function(key, refs) {
  wanted <- key
  r <- refs[refs$key == wanted]
  if (nrow(r) != 1) return(key)
  first <- sub(",.*$", "", r$citation)
  year <- regmatches(r$citation, regexpr("(?<=\\. )(19|20)[0-9]{2}(?=[;.: ])", r$citation, perl = TRUE))
  if (!length(year)) year <- regmatches(r$citation, regexpr("(19|20)[0-9]{2}", r$citation))
  paste0(first, " et al. (", year, ")", if (!is.na(r$doi) && nzchar(r$doi)) paste0(", doi:", r$doi))
}

direction_text <- function(screen, con, wording, refs = load_references()) {
  m <- screen$meta
  w <- function(k, applies = NULL) {
    r <- wording[wording$key == k]
    if (!is.null(applies)) {
      r <- r[applies_to == applies]
      if (!nrow(r)) r <- wording[wording$key == k & wording$applies_to == "other library"]
    }
    if (nrow(r) != 1) stop("wording row not found: ", k, if (!is.null(applies)) paste0(" / ", applies))
    r$text
  }
  score_name <- function(col) screen$scores[score == col, score_type]
  cls <- m$direction_class; src <- m$direction_source
  cv <- screen_convention(con, m)
  ref <- if (nrow(cv) && nzchar(cv$reference_key)) cv$reference_key else
         if (!is.na(m$direction_reference) && nzchar(m$direction_reference)) m$direction_reference else NA_character_
  vals <- list(score = if (is.na(m$signed_type)) "" else m$signed_type, method = m$ANALYSIS,
               reference = if (is.na(ref)) "" else reference_text(ref, refs))

  source <- if (src == "screen_design") {
    .fill(w("source_screen_design"), list(`negative / positive` = if (cls == "design_depleted") "negative" else "positive"))
  } else if (src == "tested_on_design_screens") .fill(w("source_tested"), vals)
  else if (src == "method_or_source_paper" && cls == "per_gene_columns") {
    pair <- list(`depletion column` = score_name(m$dep_col), `enrichment column` = score_name(m$enr_col), reference = vals$reference)
    .fill(w(if (is.na(ref)) "source_pair_by_name" else "source_paper_pair"), pair)
  } else if (src == "method_or_source_paper") .fill(w("source_paper"), vals)
  else if (src == "assumed_from_score_type") {
    vals$mid <- if (signed_scale(m$signed_type, screen$genes[[paste0("score_", m$signed_col)]]) == "ratio") "1" else "0"
    n <- regmatches(m$direction_evidence, regexec("^sign check: ([0-9]+) of ([0-9]+) ", m$direction_evidence))[[1]]
    if (length(n) == 3) .fill(w("source_assumed_counts"), c(vals, agreed = n[2], tested = n[3])) else .fill(w("source_assumed"), vals)
  }
  else if (cls == "unknown") w("source_not_given_unsigned")
  else if (nrow(cv)) .fill(w(if (nzchar(vals$reference)) "source_not_given_reviewed_ref" else "source_not_given_reviewed"), vals)
  else .fill(w("source_not_given_unchecked"), vals)

  comparison <- if (cls %in% c("per_gene_signed", "per_gene_columns") && src != "not_given") {
    if (nrow(cv) && nzchar(cv$compared)) .fill(w("comparison_known"), list(compared = cv$compared, reference = vals$reference))
    else w("comparison_unknown")
  } else NA_character_

  lib <- m$LIBRARY_METHODOLOGY
  list(label_depleted = w("label_depleted"), label_enriched = w("label_enriched"), label_not_given = w("label_not_given"),
       meaning_depleted = w("meaning_depleted", lib), meaning_enriched = w("meaning_enriched", lib),
       comparison = comparison, source = source,
       design_note = if (isTRUE(m$design_score_disagrees == 1)) .fill(w("note_design_disagrees"), vals) else NA_character_)
}

find_gene <- function(con, text) {
  text <- trimws(text)
  empty <- data.table(gene_key = integer(), identifier_id = character(), symbol = character(), aliases = character(),
                      organism_id = integer(), matched_on = character())
  if (!nzchar(text)) return(empty)
  cand <- as.data.table(dbGetQuery(con, paste(
    "SELECT gene_key, identifier_id, symbol, aliases, organism_id FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND control = 0",
    "AND (identifier_id = ? OR UPPER(symbol) = UPPER(?) OR INSTR(aliases, ?) > 0)"), params = list(text, text, text)))
  if (!nrow(cand)) return(empty)
  cand[, matched_on := fifelse(identifier_id == text, "entrez_id",
                       fifelse(toupper(symbol) == toupper(text), "symbol",
                       fifelse(vapply(strsplit(fifelse(is.na(aliases), "", aliases), "|", fixed = TRUE),
                                      function(a) text %in% a, logical(1)), "alias", NA_character_)))]
  out <- cand[!is.na(matched_on)]
  out[order(match(matched_on, c("entrez_id", "symbol", "alias")), symbol)][]
}

SCREEN_FILTER_COLS <- c("LIBRARY_METHODOLOGY", "SCREEN_TYPE", "PHENOTYPE", "EXPERIMENTAL_SETUP", "ANALYSIS", "CELL_LINE")

gene_id_fixes <- function(con, identifier_id) {
  as.data.table(dbGetQuery(con, paste("SELECT from_id, symbol, ncbi_name, COUNT(DISTINCT screen_id) AS screens FROM id_fixes",
                                      "WHERE to_id = ? GROUP BY from_id, symbol, ncbi_name ORDER BY from_id"),
                           params = list(as.character(identifier_id))))
}

gene_across_screens <- function(con, gene_key) {
  type <- dbGetQuery(con, "SELECT identifier_type FROM gene_info WHERE gene_key = ?", params = list(gene_key))$identifier_type
  if (length(type) != 1 || type != "ENTREZ_GENE") stop("gene_key ", gene_key, " is not an Entrez gene")
  g <- as.data.table(dbGetQuery(con, "SELECT screen_id, hit, direction FROM genes WHERE gene_key = ?", params = list(gene_key)))
  s <- as.data.table(dbGetQuery(con, paste("SELECT SCREEN_ID AS screen_id, direction_source, view_kind, SOURCE_ID,",
                                           paste(SCREEN_FILTER_COLS, collapse = ", "), "FROM screens")))
  r <- s[g, on = "screen_id", nomatch = NULL]
  r[, hit := as.logical(hit)]
  out <- r[, {
    d <- unique(direction[hit %in% TRUE & !is.na(direction)])
    list(n_rows = .N, hit = any(hit), direction = if (length(d) == 1) as.integer(d) else NA_integer_,
         rows_disagree_hit = uniqueN(hit) > 1, rows_disagree_direction = length(d) > 1)
  }, by = c("screen_id", "direction_source", "view_kind", "SOURCE_ID", SCREEN_FILTER_COLS)]
  setcolorder(out, c("screen_id", "n_rows", "hit", "direction", "rows_disagree_hit", "rows_disagree_direction"))
  out[order(screen_id)][]
}

hit_n_of_m <- function(rows, checked_only = FALSE) {
  tested <- rows[!view_kind %in% c("hits_only", "no_hit_calls")]
  h <- tested[hit %in% TRUE]
  d <- h$direction
  if (checked_only) d[h$direction_source == "assumed_from_score_type"] <- NA_integer_
  per_paper <- if (nrow(h)) h[, .N, by = SOURCE_ID][order(-N, SOURCE_ID)] else data.table(SOURCE_ID = character(), N = integer())
  list(N = nrow(h), M = nrow(tested), depleted = sum(d %in% -1L), enriched = sum(d %in% 1L), not_given = sum(is.na(d)),
       screens_rows_disagree = sum(tested$rows_disagree_hit),
       hits_only_hits = sum(rows[view_kind == "hits_only", hit] %in% TRUE),
       papers_hit = nrow(per_paper), papers_tested = uniqueN(tested$SOURCE_ID),
       top_paper = if (nrow(per_paper)) as.character(per_paper$SOURCE_ID[1]) else NA_character_,
       top_paper_hits = if (nrow(per_paper)) per_paper$N[1] else 0L,
       top_paper_tied = nrow(per_paper) > 1 && per_paper$N[1] == per_paper$N[2])
}

load_setup_groups <- function(path = "config/setup_groups.tsv") {
  fread(path, sep = "\t", quote = "", colClasses = list(character = c("field", "match", "pattern", "group"), integer = "priority"), encoding = "UTF-8")
}
.split_setups <- function(setup) lapply(strsplit(fifelse(is.na(setup), "", setup), "|", fixed = TRUE), trimws)
setup_parts <- function(setup) { x <- unique(unlist(.split_setups(setup))); sort(x[nzchar(x)]) }
setup_group <- function(setup, condition, groups) {
  exact <- groups[groups$field == "EXPERIMENTAL_SETUP"]
  other <- groups$priority[groups$group == "other"][1]
  u <- unique(setup)
  best <- vapply(.split_setups(u), function(p) { r <- exact$priority[match(p, exact$pattern)]; as.integer(min(c(fifelse(is.na(r), other, r), if (!length(p)) other))) }, 0L)
  rank <- best[match(setup, u)]
  starts <- groups[groups$field == "CONDITION_NAME"]
  for (i in seq_len(nrow(starts))) rank <- fifelse(startsWith(fifelse(is.na(condition), "", condition), starts$pattern[i]), pmin(rank, starts$priority[i]), rank)
  groups$group[match(rank, groups$priority)]
}
hits_by_setup <- function(rows, groups) {
  g <- setup_group(rows$EXPERIMENTAL_SETUP, rows$CONDITION_NAME, groups)
  rbindlist(lapply(unique(groups$group), function(k) c(list(group = k), hit_n_of_m(rows[g == k])[c("M", "N", "depleted", "enriched", "not_given")])))
}

FIND_SCREEN_COLS <- c("SCREEN_ID", "AUTHOR", "SOURCE_ID", "SCREEN_NAME", "CELL_LINE", "CONDITION_NAME",
                      "LIBRARY_METHODOLOGY", "PHENOTYPE", "NUMBER_OF_HITS")
find_screens <- function(con, text) {
  text <- trimws(text)
  cols <- paste(FIND_SCREEN_COLS, collapse = ", ")
  if (!nzchar(text)) return(as.data.table(dbGetQuery(con, paste("SELECT", cols, "FROM screens WHERE 0"))))
  out <- if (grepl("^[0-9]+$", text)) {
    id <- if (nchar(text) <= 9) as.integer(text) else NA_integer_
    dbGetQuery(con, paste("SELECT", cols, "FROM screens WHERE SCREEN_ID = ? OR SOURCE_ID = ? ORDER BY SCREEN_ID"),
               params = list(id, text))
  } else {
    like <- paste0("%", gsub("([\\\\%_])", "\\\\\\1", text), "%")
    where <- paste0("UPPER(COALESCE(", c("AUTHOR", "SCREEN_NAME", "CELL_LINE", "CONDITION_NAME", "LIBRARY", "PHENOTYPE"),
                    ", '')) LIKE UPPER(?) ESCAPE '\\'", collapse = " OR ")
    dbGetQuery(con, paste("SELECT", cols, "FROM screens WHERE", where, "ORDER BY SCREEN_ID"), params = as.list(rep(like, 6)))
  }
  as.data.table(out)
}

depmap_gene_effects <- function(con, gene_id) {
  as.data.table(dbGetQuery(con, "
    SELECT e.model_id, m.cell_line_name, m.lineage, e.effect, e.prob, COALESCE(n.n_screens, 0) AS n_screens
    FROM depmap_effect e
    JOIN depmap_models m ON m.model_id = e.model_id
    LEFT JOIN (SELECT depmap_model_id, COUNT(*) AS n_screens FROM screens WHERE depmap_match = 'unique'
               GROUP BY depmap_model_id) n ON n.depmap_model_id = e.model_id
    WHERE e.gene_id = ?", params = list(as.character(gene_id))))
}
