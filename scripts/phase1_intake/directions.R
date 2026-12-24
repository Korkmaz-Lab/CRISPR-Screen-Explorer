# scripts/phase1_intake/directions.R: part of CRISPR Screen Explorer (GPL-3.0-or-later; see LICENSE and README.md).
suppressPackageStartupMessages(library(data.table))

SIGNED_SCORE_TYPES <- c("Log2FC", "Log2", "Z-score", "Beta Score", "CRISPR Score (CS)", "CERES score", "CGI",
                        "Rho (Log2e Treated vs. Untreated)", "T-score", "FS (Fitness Score)", "ZLFC",
                        "Gamma (normalized log2e/t)", "Delta", "Differential score",
                        "NES (Normalized enrichment score)", "Nscore", "mean fold change", "CasTLE Effect",
                        "quantitative genetic interaction (qGI)", "CRANKS score", "Gene Score", "Z-score ratio", "StoufferZ")
RATIO_SCORE_TYPES <- c("mean fold change")
signed_scale <- function(type, values) {
  v <- values[!is.na(values)]
  if (is.na(type) || !length(v)) return("zero")
  if (type %in% RATIO_SCORE_TYPES) return(if (all(v >= 0) && any(v > 0)) "ratio" else "zero")
  if (length(v) >= 100 && all(v > 0 & v <= 1)) "unusable" else "zero"
}
signed_sign <- function(values, scale) {
  if (scale == "unusable") return(rep(NA_real_, length(values)))
  sign(if (scale == "ratio") log(values) else values)
}
ONE_SIDED_PAIRS <- list(c("MAGeCK neg score", "MAGeCK pos score"), c("RRA_depletion", "RRA_enrichment"))

classify_screens <- function(screens) {
  type_cols <- paste0("SCORE.", 1:5, "_TYPE")
  rbindlist(lapply(seq_len(nrow(screens)), function(i) {
    row <- screens[i]
    k <- as.integer(row$SCORE_COL_COUNT)
    types <- unlist(row[, ..type_cols])[seq_len(k)]
    signed_pos <- which(types %in% SIGNED_SCORE_TYPES)
    pair_pos <- NULL
    for (pr in ONE_SIDED_PAIRS) if (all(pr %in% types)) { pair_pos <- c(match(pr[1], types), match(pr[2], types)); break }
    cls <- if (row$SCREEN_TYPE == "Negative Selection") "design_depleted" else
           if (row$SCREEN_TYPE == "Positive Selection") "design_enriched" else
           if (length(signed_pos)) "per_gene_signed" else
           if (!is.null(pair_pos)) "per_gene_columns" else "unknown"
    data.table(SCREEN_ID = as.integer(row$SCREEN_ID), direction_class = cls,
               signed_col = if (length(signed_pos)) signed_pos[1] else NA_integer_,
               signed_type = if (length(signed_pos)) types[signed_pos[1]] else NA_character_,
               dep_col = if (!is.null(pair_pos)) pair_pos[1] else NA_integer_,
               enr_col = if (!is.null(pair_pos)) pair_pos[2] else NA_integer_)
  }))
}

add_direction_source <- function(cls, screens, conv) {
  x <- merge(cls, screens[, .(SCREEN_ID = as.integer(SCREEN_ID), ANALYSIS, SOURCE_ID)], by = "SCREEN_ID", sort = FALSE)
  x[, `:=`(direction_source = NA_character_, direction_evidence = NA_character_, direction_reference = NA_character_)]
  x[direction_class %like% "^design", `:=`(direction_source = "screen_design",
     direction_evidence = "negative selection = depleted, positive selection = enriched")]
  x[direction_class == "per_gene_columns", `:=`(direction_source = "method_or_source_paper",
     direction_evidence = "separate depletion and enrichment score columns; the more significant side is the direction")]
  x[direction_class == "unknown", `:=`(direction_source = "not_given",
     direction_evidence = "no signed score and no depletion / enrichment columns")]
  for (i in which(x$direction_class == "per_gene_signed")) {
    m <- conv[signed_type == x$signed_type[i] & analysis == x$ANALYSIS[i]]
    hit <- m[source_id == as.character(x$SOURCE_ID[i])]
    if (nrow(hit) == 0) hit <- m[source_id == "*"]
    if (nrow(hit) != 1) stop("sign_conventions: no single row for screen ", x$SCREEN_ID[i], " (", x$signed_type[i],
                             " / ", x$ANALYSIS[i], ")")
    set(x, i, c("direction_source", "direction_evidence", "direction_reference"),
        list(hit$direction_source, hit$evidence, hit$reference_key))
  }
  stopifnot(!anyNA(x$direction_source))
  x[, c("ANALYSIS", "SOURCE_ID") := NULL]
  x[]
}

DIRECTION_NOT_IN_TABLE <- "score type and method not in the reviewed sign-convention table"
add_direction_source_lenient <- function(cls, screens, conv) {
  src <- setNames(as.character(screens$SOURCE_ID), screens$SCREEN_ID); ana <- setNames(screens$ANALYSIS, screens$SCREEN_ID)
  missing <- vapply(seq_len(nrow(cls)), function(i) {
    if (cls$direction_class[i] != "per_gene_signed") return(FALSE)
    k <- as.character(cls$SCREEN_ID[i])
    m <- conv[signed_type == cls$signed_type[i] & analysis == ana[[k]]]
    !nrow(m[source_id == src[[k]]]) && !nrow(m[source_id == "*"])
  }, logical(1))
  out <- list(if (any(!missing)) add_direction_source(cls[!missing], screens, conv),
              if (any(missing)) copy(cls[missing])[, `:=`(direction_source = "not_given", direction_evidence = DIRECTION_NOT_IN_TABLE,
                                                          direction_reference = NA_character_)])
  x <- rbindlist(out, use.names = TRUE)
  x[order(match(SCREEN_ID, cls$SCREEN_ID))]
}

hit_direction <- function(genes, one) {
  d <- rep(NA_integer_, nrow(genes))
  h <- which(genes$hit %in% TRUE)
  if (!length(h) || one$direction_source == "not_given") return(d)
  if (one$direction_class == "design_depleted") d[h] <- -1L
  else if (one$direction_class == "design_enriched") d[h] <- 1L
  else if (one$direction_class == "per_gene_signed") {
    v <- genes[[paste0("score_", one$signed_col)]]
    sg <- signed_sign(v[h], signed_scale(one$signed_type, v)); sg[sg == 0] <- NA
    d[h] <- as.integer(sg)
  } else if (one$direction_class == "per_gene_columns") {
    dep <- genes[[paste0("score_", one$dep_col)]][h]; enr <- genes[[paste0("score_", one$enr_col)]][h]
    d[h] <- fifelse(dep < enr, -1L, fifelse(enr < dep, 1L, NA_integer_))
  }
  d
}

VIEW_KIND <- c("Score Significance" = "score_threshold", "Column Significance" = "hit_column",
               "All Significant" = "hits_only",
               "No Significance Determined" = "no_hit_calls")

screen_extras <- function(genes, one, agree_share, control = rep(FALSE, nrow(genes))) {
  dup <- genes[, .(n = .N, conflict = any(hit %in% TRUE) & any(hit %in% FALSE)), by = identifier_id][n > 1]
  ctl <- genes[control]; genes <- genes[!control]
  share <- NA_real_
  if (one$direction_class %like% "^design" && !is.na(one$signed_col)) {
    v <- genes[[paste0("score_", one$signed_col)]]
    sc <- signed_scale(one$signed_type, v)
    sg <- signed_sign(v[genes$hit %in% TRUE], if (sc == "unusable") "zero" else sc)
    expected <- if (one$direction_class == "design_depleted") -1 else 1
    if (sum(sg != 0, na.rm = TRUE) > 0) share <- sum(sg == expected, na.rm = TRUE) / sum(sg != 0, na.rm = TRUE)
  }
  out <- data.table(n_rows = nrow(genes), n_hits = sum(genes$hit %in% TRUE),
                    hits_depleted = sum(genes$direction == -1L, na.rm = TRUE),
                    hits_enriched = sum(genes$direction == 1L, na.rm = TRUE),
                    n_dup_ids = nrow(dup), n_dup_ids_hit_conflict = sum(dup$conflict),
                    design_score_share_expected = share,
                    n_control_rows = nrow(ctl), n_control_hits = sum(ctl$hit %in% TRUE))
  out[, hits_direction_not_given := n_hits - hits_depleted - hits_enriched]
  out[, design_score_disagrees := !is.na(design_score_share_expected) & design_score_share_expected < agree_share]
  out[]
}

CONTROL_KINDS <- c("non_targeting", "negative_control", "control_guide", "intergenic_cutting", "safe_harbor_cutting",
                   "reporter", "positive_control", "unnamed_row")
load_control_patterns <- function(path) {
  x <- fread(path, sep = "\t", quote = "", colClasses = "character", na.strings = NULL, encoding = "UTF-8")
  stopifnot(identical(names(x), c("match", "pattern", "kind", "evidence", "reference")), all(x$match %in% c("symbol", "entrez_id")),
            all(x$kind %in% CONTROL_KINDS), !anyDuplicated(x$pattern))
  for (pt in x$pattern) grepl(pt, "", perl = TRUE)
  x
}
control_kind <- function(identifier_type, identifier_id, symbol, table) {
  n <- length(symbol)
  out <- rep(NA_character_, n)
  if (!n) return(out)
  entrez <- identifier_type %in% "ENTREZ_GENE"
  for (i in seq_len(nrow(table))) {
    todo <- is.na(out) & (if (table$match[i] == "symbol") !entrez & !is.na(symbol) else entrez & !is.na(identifier_id))
    if (!any(todo)) next
    val <- if (table$match[i] == "symbol") symbol[todo] else identifier_id[todo]
    out[which(todo)[grepl(table$pattern[i], val, perl = TRUE)]] <- table$kind[i]
  }
  out
}
is_control_row <- function(identifier_type, identifier_id, symbol, table) {
  !is.na(control_kind(identifier_type, identifier_id, symbol, table))
}

load_gene_id_fixes <- function(path) {
  x <- fread(path, sep = "\t", quote = "", colClasses = "character", na.strings = NULL)
  stopifnot(identical(names(x), c("from_id", "to_id", "symbol", "ncbi_name", "read", "organism_id")), !anyDuplicated(x$from_id),
            !any(x$from_id %in% x$to_id), all(grepl("^[0-9]+$", x$organism_id)))
  x
}
apply_gene_id_fixes <- function(genes, fixes) {
  m <- match(genes$identifier_id, fixes$from_id)
  hit <- which(!is.na(m) & genes$identifier_type %in% "ENTREZ_GENE" & genes$symbol == fixes$symbol[m] &
                 as.character(genes$organism_id) == fixes$organism_id[m])
  moved <- fixes[m[hit], .(from_id, to_id, symbol, ncbi_name)][, .(rows = .N), by = .(from_id, to_id, symbol, ncbi_name)]
  if (length(hit)) set(genes, hit, "identifier_id", fixes$to_id[m[hit]])
  moved[]
}
