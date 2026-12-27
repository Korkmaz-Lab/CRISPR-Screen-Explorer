# app/R/views.R: part of CRISPR Screen Explorer (GPL-3.0-or-later; see LICENSE and README.md).
.wtext <- function(wording) {
  keys <- wording$key; texts <- wording$text
  function(k) {
    r <- texts[which(keys == k)]
    if (length(r) != 1) stop("wording row not found: ", k)
    r
  }
}

.present <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(trimws(as.character(x)))
.join <- function(..., sep = ", ") { x <- c(...); x <- x[vapply(x, .present, logical(1))]; paste(x, collapse = sep) }

.hit_text <- function(hit, w) fifelse(hit, w("value_yes"), w("value_no"), na = w("value_no_call"))
.not_hit_legend <- function(pts, w) if (nrow(pts) && all(is.na(pts$hit))) w("value_no_call") else w("label_not_hit")

direction_label <- function(hit, direction, wording) {
  w <- .wtext(wording)
  fifelse(!(hit %in% TRUE), "",
          fifelse(direction %in% -1L, w("label_depleted"), fifelse(direction %in% 1L, w("label_enriched"), w("label_not_given"))))
}

.rule_text <- function(rule) {
  if (length(rule) != 1 || is.na(rule)) return(rule)
  pat <- "Score\\.([0-9]+) \\(((?:[^()]|\\([^()]*\\))*)\\)"
  hits <- regmatches(rule, gregexpr(pat, rule, perl = TRUE))[[1]]
  if (!length(hits)) return(rule)
  num <- sub(pat, "\\1", hits, perl = TRUE); type <- sub(pat, "\\2", hits, perl = TRUE)
  twice <- type[vapply(type, function(t) length(unique(num[type == t])) > 1, logical(1))]
  for (i in seq_along(hits)) rule <- sub(hits[i], if (type[i] %in% twice) paste0(type[i], " (score ", num[i], ")") else type[i], rule, fixed = TRUE)
  rule
}
.big <- function(x) format(as.integer(x), big.mark = ",")
.CONTROL_KIND_ORDER <- c("non_targeting", "negative_control", "control_guide", "intergenic_cutting", "safe_harbor_cutting",
                         "reporter", "positive_control", "unnamed_row")
.controls_text <- function(screen, w) {
  ctl <- screen$controls
  if (is.null(ctl) || !nrow(ctl)) return("")
  h <- sum(ctl$hit %in% TRUE)
  kinds <- intersect(.CONTROL_KIND_ORDER, unique(ctl$control_kind))
  parts <- vapply(kinds, function(k) { x <- ctl[control_kind == k]
    .fill(w(paste0("control_kind_", k)), list(n = nrow(x), example = sort(unique(x$symbol))[1])) }, "")
  .fill(w(if (h > 0) "summary_controls_value" else "summary_controls_value_nohits"), list(parts = paste(parts, collapse = "; "), h = .big(h), n = nrow(ctl)))
}
.id_fix_text <- function(screen, w) {
  fx <- screen$id_fixes
  if (is.null(fx) || !nrow(fx)) return("")
  paste(vapply(seq_len(nrow(fx)), function(i) .fill(w("summary_id_fix_value"),
    list(symbol = fx$symbol[i], from = fx$from_id[i], name = fx$ncbi_name[i], to = fx$to_id[i])), ""), collapse = " ")
}
.num <- function(x) sub("^-", "\u2212", format(x, scientific = FALSE))

.is_human <- function(meta) isTRUE(as.integer(meta$ORGANISM_ID) == 9606L)
BUNDLE_ORGANISMS <- c(9606L, 10090L)
.click_species <- function(meta) isTRUE(as.integer(meta$ORGANISM_ID) %in% BUNDLE_ORGANISMS)
.species_label <- function(org, w, official = NA) {
  official <- rep_len(official, length(org))
  key <- paste(org, official, sep = "\r")
  u <- which(!duplicated(key))
  lab <- vapply(u, function(i) { x <- tryCatch(w(paste0("species_", org[i])), error = function(e) "")
    if (length(x) == 1 && nzchar(x)) x else if (.present(official[i])) official[i] else as.character(org[i]) }, "")
  unname(lab[match(key, key[u])])
}
.sci <- function(text, wording, extra = NULL) {
  w <- .wtext(wording)
  nm <- unique(c(vapply(BUNDLE_ORGANISMS, function(o) w(paste0("species_", o)), ""), extra))
  htmltools::HTML(.em_names(htmltools::htmlEscape(paste(text, collapse = " ")), nm))
}
.upload_species_text <- function(orgs, shown, wording) {
  w <- .wtext(wording); orgs <- as.integer(orgs)
  other <- orgs[!is.na(orgs) & orgs %in% BUNDLE_ORGANISMS & orgs != as.integer(shown)]
  if (!length(other)) return(character(0))
  tab <- table(other)
  unname(vapply(names(tab), function(o) .fill(w("upload_other_species"), list(n = as.integer(tab[[o]]), species = w(paste0("species_", o)))), ""))
}
LINK_KEYS <- c(species = "species", screen = "screen", gene = "gene")
view_query <- function(species, key, gene) {
  paste0("?", LINK_KEYS[["species"]], "=", as.integer(species),
         if (length(key) == 1 && startsWith(key, "b")) paste0("&", LINK_KEYS[["screen"]], "=", as.integer(substring(key, 2))),
         if (length(gene) == 1 && !is.na(gene) && nzchar(gene)) paste0("&", LINK_KEYS[["gene"]], "=", gene))
}
parse_view_link <- function(con, query) {
  q <- if (length(query) == 1 && !is.na(query) && nzchar(query)) shiny::parseQueryString(query) else list()
  out <- list(species = NA_integer_, screen = NA_integer_, gene = NA_character_, skipped = list())
  skip <- function(what, value, why) out$skipped[[length(out$skipped) + 1L]] <<- list(what = what, value = if (why == "bad") NA_character_ else value, why = why)
  val <- function(k) { v <- q[[LINK_KEYS[[k]]]]; if (is.null(v)) return(NULL)
    v <- as.character(v)[1]; if (!grepl("^[0-9]{1,12}$", v)) { skip(k, v, "bad"); return(NULL) }
    if (nchar(v) > 9) { skip(k, v, "not_found"); return(NULL) }
    v }
  sp <- val("species"); sc <- val("screen"); ge <- val("gene")
  if (!is.null(sp)) { if (as.integer(sp) %in% BUNDLE_ORGANISMS) out$species <- as.integer(sp) else skip("species", sp, "not_found") }
  if (!is.null(sc)) {
    o <- dbGetQuery(con, "SELECT ORGANISM_ID o FROM screens WHERE SCREEN_ID = ?", params = list(as.integer(sc)))$o
    if (!length(o)) skip("screen", sc, "not_found")
    else if (!is.na(out$species) && !identical(as.integer(o), out$species)) skip("screen", sc, "species")
    else { out$screen <- as.integer(sc); out$species <- as.integer(o) }
  }
  if (!is.null(ge)) {
    o <- dbGetQuery(con, "SELECT organism_id o FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND control = 0 AND identifier_id = ?", params = list(ge))$o
    if (!length(o) || !(as.integer(o[1]) %in% BUNDLE_ORGANISMS)) skip("gene", ge, "not_found")
    else if (!is.na(out$species) && !identical(as.integer(o[1]), out$species)) skip("gene", ge, "species")
    else { out$gene <- ge; out$species <- as.integer(o[1]) }
  }
  out
}
link_note_text <- function(skipped, wording) {
  if (!length(skipped)) return(character(0))
  w <- .wtext(wording)
  skipped <- skipped[order(match(vapply(skipped, `[[`, "", "what"), names(LINK_KEYS)))]
  parts <- vapply(skipped, function(x) .fill(w(paste0("link_skip_", x$why)),
                                             list(what = w(paste0("link_what_", x$what)), value = if (is.na(x$value)) "" else x$value)), "")
  .fill(w("link_skip_intro"), list(parts = paste(parts, collapse = "; ")))
}

.em_names <- function(html, names) {
  names <- unique(names[vapply(names, function(x) .present(x) && nchar(x) >= 3, logical(1))])
  names <- names[order(-nchar(names))]
  for (i in seq_along(names)) html <- gsub(paste0("(?<![&[:alnum:]_])\\Q", htmltools::htmlEscape(names[i]), "\\E(?![[:alnum:]_])"),
                                           paste0("\001", i, "\002"), html, perl = TRUE)
  for (i in seq_along(names)) html <- gsub(paste0("\001", i, "\002"), paste0("<em>", htmltools::htmlEscape(names[i]), "</em>"), html, fixed = TRUE)
  html
}

screen_summary <- function(screen, wording, effect_models = NULL, orcs_url = NULL, paper_screens = NULL) {
  w <- .wtext(wording); m <- screen$meta
  dm <- switch(as.character(m$depmap_match),
               unique = paste0(.fill(w("depmap_unique"), list(model = m$depmap_model_id)),
                               if (!is.null(effect_models) && !(m$depmap_model_id %in% effect_models)) paste0(" (", w("depmap_no_effect_note"), ")")),
               ambiguous = w("depmap_ambiguous"), none = w("depmap_none"), w("depmap_not_matched"))
  if (!.is_human(m)) dm <- w("depmap_not_matched_not_human")
  hits <- if (identical(m$view_kind, "no_hit_calls")) w("summary_hits_no_calls")
          else if (isTRUE(m$n_hits == 0)) w("summary_hits_none")
          else .fill(w("summary_hits_value"), list(n = m$n_hits, a = m$hits_depleted, b = m$hits_enriched, c = m$hits_direction_not_given))
  rows <- list(
    summary_author    = .join(m$AUTHOR),
    summary_pmid      = .join(m$SOURCE_ID),
    summary_screen    = .join(m$SCREEN_ID),
    summary_screen_in_paper = .screen_in_paper(m$SCREEN_NAME, paper_screens, w),
    summary_organism  = if (.is_human(m)) "" else paste0(.species_label(m$ORGANISM_ID, w, m$ORGANISM_OFFICIAL), ". ", w("not_human_note"),
                                                         if (!.click_species(m)) paste0(" ", w("not_bundled_species_note"))),
    summary_cell_line = .join(m$CELL_LINE, if (.present(m$CELL_TYPE)) paste0("(", m$CELL_TYPE, ")"), sep = " "),
    summary_library   = .join(m$LIBRARY, .join(m$LIBRARY_TYPE, m$LIBRARY_METHODOLOGY, m$ENZYME, sep = " ")),
    summary_design    = .join(m$SCREEN_TYPE, m$EXPERIMENTAL_SETUP, m$PHENOTYPE),
    summary_condition = .join(m$CONDITION_NAME, m$CONDITION_DOSAGE, m$DURATION),
    summary_analysis  = .join(m$ANALYSIS),
    summary_hit_rule  = .hit_rule_text(screen, w),
    summary_hits      = hits,
    summary_controls  = .controls_text(screen, w),
    summary_id_fix    = .id_fix_text(screen, w),
    summary_depmap    = dm,
    label_orcs_notes  = .join(m$NOTES))
  out <- data.table(field = vapply(names(rows), w, ""), value = unlist(rows, use.names = FALSE), url = NA_character_)
  if (.present(orcs_url) && .present(m$SCREEN_ID)) out[names(rows) == "summary_screen", url := paste0(orcs_url, "/Screen/", m$SCREEN_ID)]
  out[nzchar(value)]
}

.screen_in_paper <- function(name, paper_screens, w) {
  if (!.present(name)) return("")
  if (!grepl("^[0-9]+-.", name)) return(name)
  paste0(.fill(w("summary_screen_in_paper_value"), list(k = sub("-.*$", "", name), name = name)),
         if (length(paper_screens) == 1 && !is.na(paper_screens)) .fill(w("summary_screen_in_paper_count"), list(m = as.integer(paper_screens))) else "")
}

.hit_rule_text <- function(screen, w) {
  m <- screen$meta
  switch(as.character(m$SIGNIFICANCE_INDICATOR),
         "All Significant" = { n <- nrow(screen$genes); full <- .full_size(m, n)
           if (is.na(full)) .fill(w("summary_rule_all_nofull"), list(n = n))
           else .fill(w("summary_rule_all"), list(n = n, full = format(full, big.mark = ","))) },
         "Column Significance" = w("summary_rule_column"),
         .join(.rule_text(m$SIGNIFICANCE_CRITERIA)))
}

.full_size <- function(m, n) {
  f <- suppressWarnings(as.integer(m$FULL_SIZE))
  ctl <- suppressWarnings(as.integer(m$n_control_rows))
  if (length(ctl) == 1 && !is.na(ctl)) f <- f - ctl
  if (length(f) != 1 || is.na(f) || f < n) NA_integer_ else f
}

.hits_only_count <- function(screen, wording) {
  w <- .wtext(wording); n <- nrow(screen$genes); full <- .full_size(screen$meta, n)
  if (is.na(full)) .fill(w("hits_only_count_nofull"), list(n = n))
  else .fill(w("hits_only_count"), list(n = n, full = format(full, big.mark = ",")))
}

.score_names <- function(scores) {
  nm <- scores$score_type
  d <- nm %in% nm[duplicated(nm)]
  nm[d] <- paste0(nm[d], " (score ", scores$score[d], ")")
  nm
}

gene_table <- function(screen, wording, essentials = character(), hide = FALSE, list_ids = character()) {
  g <- copy(screen$genes)
  if (hide) g <- g[!(identifier_id %in% essentials)]
  sc <- screen$scores[order(score)]
  score_cols <- paste0("score_", sc$score)
  out <- g[, c("row_in_screen", "symbol", "identifier_id", score_cols, "hit", "direction", "n_rows_gene", "rows_disagree_hit"),
           with = FALSE]
  setnames(out, score_cols, .score_names(sc))
  out[, direction_label := direction_label(hit, direction, wording)]
  if (length(essentials)) out[, common_essential := identifier_id %in% essentials]
  if (length(list_ids)) out[, in_list := identifier_id %in% list_ids]
  out[, `:=`(gene_hit = any(hit %in% TRUE), gene_first = min(row_in_screen)), by = identifier_id]
  setorderv(out, c("gene_hit", "gene_first", "row_in_screen"), order = c(-1L, 1L, 1L))
  out[, c("direction", "gene_hit", "gene_first") := NULL][]
}

common_essential_ids <- function(con) {
  dbGetQuery(con, "SELECT gene_id FROM depmap_essentials WHERE inferred_common_essential = 1")$gene_id
}

.not_tested_text <- function(screen, symbol, gene_id, wording) {
  w <- .wtext(wording); lib <- screen$meta$LIBRARY
  n <- format(data.table::uniqueN(screen$genes, by = c("identifier_type", "identifier_id")), big.mark = ",")
  sym <- if (.present(symbol)) symbol else as.character(gene_id)
  if (.present(lib) && !identical(trimws(lib), "-")) .fill(w("page_gene_not_tested"), list(symbol = sym, library = lib, n = n))
  else .fill(w("page_gene_not_tested_nolib"), list(symbol = sym, n = n))
}
gene_in_screen <- function(screen, identifier_id) {
  keep <- screen$genes$identifier_id == as.character(identifier_id)
  screen$genes[keep]
}

gene_overview <- function(con, identifier_id, wording, setup_groups = load_setup_groups()) {
  w <- .wtext(wording)
  gi <- dbGetQuery(con, "SELECT gene_key, symbol FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND identifier_id = ?",
                   params = list(as.character(identifier_id)))
  key <- gi$gene_key
  if (length(key) != 1) stop("no Entrez gene ", identifier_id, " in the bundled release")
  sym <- if (.present(gi$symbol[1])) gi$symbol[1] else as.character(identifier_id)
  rows <- gene_across_screens(con, key)
  nm <- hit_n_of_m(rows)
  count_text <- .fill(w("cross_screen_count"), list(N = nm$N, M = nm$M, a = nm$depleted, b = nm$enriched, c = nm$not_given))
  notes <- character()
  if (nm$N > 0) {
    pk <- if (nm$N == 1) "cross_screen_papers_one_hit" else if (nm$papers_hit == 1) "cross_screen_papers_one_paper" else "cross_screen_papers"
    notes <- c(notes, .fill(w(pk), list(N = nm$N, P = nm$papers_hit, Q = nm$papers_tested, symbol = sym)))
    if (nm$papers_hit < nm$N) notes <- c(notes, w("cross_screen_papers_shared"))
    if (nm$papers_hit > 1 && nm$top_paper_hits > 1 && !nm$top_paper_tied) {
      au <- dbGetQuery(con, "SELECT MIN(AUTHOR) AS a FROM screens WHERE SOURCE_ID = ?", params = list(nm$top_paper))$a
      notes <- c(notes, .fill(w("cross_screen_papers_top"), list(R = nm$top_paper_hits, author = au)))
    }
  }
  if (nm$screens_rows_disagree > 0) notes <- c(notes, .fill(w("cross_screen_rows_disagree"), list(k = nm$screens_rows_disagree, symbol = sym)))
  if (nm$hits_only_hits > 0) notes <- c(notes, .fill(w("cross_screen_hits_only"), list(h = nm$hits_only_hits)))
  fx <- gene_id_fixes(con, identifier_id)
  for (i in seq_len(nrow(fx))) notes <- c(notes, .fill(w("gene_id_fix_note"),
    list(n = fx$screens[i], symbol = fx$symbol[i], from = fx$from_id[i], name = fx$ncbi_name[i])))
  info <- as.data.table(dbGetQuery(con, paste("SELECT s.SCREEN_ID AS screen_id, s.AUTHOR, s.CELL_TYPE, s.CONDITION_NAME, d.lineage",
    "FROM screens s LEFT JOIN depmap_models d ON d.model_id = s.depmap_model_id AND s.depmap_match = 'unique'")))
  scr <- merge(rows, info, by = "screen_id", all.x = TRUE, sort = FALSE)
  scr[, direction_label := direction_label(hit, direction, wording)]
  scr[, note := fifelse(rows_disagree_hit, w("note_rows_disagree_hit"), fifelse(rows_disagree_direction %in% TRUE, w("note_rows_disagree_direction"), ""))]
  scr[, setup_group := factor(setup_group(EXPERIMENTAL_SETUP, CONDITION_NAME, setup_groups), unique(setup_groups$group))]
  by_setup <- hits_by_setup(scr, setup_groups)
  setorderv(scr, c("hit", "screen_id"), order = c(-1L, 1L), na.last = TRUE)
  list(n_of_m = nm, by_setup = by_setup, text = paste(c(count_text, notes), collapse = " "), count_text = count_text, notes = notes, screens = scr[], symbol = sym)
}

gene_screen_table <- function(screens, wording, human = TRUE) {
  w <- .wtext(wording); s <- screens
  txt <- function(x) fifelse(is.na(x) | x %in% c("-", ""), "", as.character(x))
  out <- data.table(screen = s$screen_id, authors = txt(s$AUTHOR), cell_line = txt(s$CELL_LINE),
                    tissue = factor(s$lineage), cell_type = txt(s$CELL_TYPE),
                    library = txt(s$LIBRARY_METHODOLOGY),
                    screen_type = txt(s$SCREEN_TYPE), phenotype = txt(s$PHENOTYPE),
                    setup_group = droplevels(factor(s$setup_group, levels(s$setup_group), vapply(paste0("setup_group_", levels(s$setup_group)), w, ""))),
                    setup = txt(s$EXPERIMENTAL_SETUP), condition = txt(s$CONDITION_NAME),
                    hit = .hit_text(s$hit, w), direction = s$direction_label, note = s$note)
  if (!human) out[, tissue := NULL]
  for (col in c("condition", "note")) if (!any(nzchar(out[[col]]) & !is.na(out[[col]]))) out[, (col) := NULL]
  keys <- c(screen = "col_orcs_screen_id", authors = "col_authors", cell_line = "col_cell_line", tissue = "col_tissue_depmap",
            cell_type = "col_cell_type_orcs", library = "col_library", screen_type = "col_screen_type", phenotype = "col_phenotype",
            setup_group = "col_setup_group", setup = "col_setup_orcs", condition = "col_condition", hit = "col_hit", direction = "col_direction", note = "col_note")
  setnames(out, names(out), vapply(keys[names(out)], w, ""))[]
}

.pct_text <- function(n, m) { x <- if (m > 0) 100 * n / m else 0; if (x > 0 && x < 1) "<1" else as.character(round(x)) }
gene_summary <- function(con, gene, n_of_m, wording, essentials = character(), human = TRUE) {
  w <- .wtext(wording); nm <- n_of_m
  parts <- data.table(group = c("depleted", "enriched", "not_given"), n = c(nm$depleted, nm$enriched, nm$not_given))
  parts[, label := vapply(paste0("label_", group), w, "", USE.NAMES = FALSE)]
  line <- .fill(w("gene_hits_line"), list(N = nm$N, M = nm$M, pct = .pct_text(nm$N, nm$M)))
  facts <- character()
  if (human) { p <- depmap_gene_effects(con, gene)
    if (nrow(p)) facts <- c(facts, w(if (as.character(gene) %in% essentials) "gene_fact_ce_yes" else "gene_fact_ce_no"),
                            .fill(w("gene_fact_depmap_median"), list(median = .num(signif(stats::median(p$effect), 3)), n = nrow(p)))) }
  list(parts = parts[], N = nm$N, M = nm$M, line = line, facts = facts)
}

setup_rows <- function(by_setup, wording) {
  w <- .wtext(wording); x <- copy(as.data.table(by_setup))
  if (!sum(x$N)) return(x[0])
  x[, label := vapply(paste0("setup_group_", group), w, "", USE.NAMES = FALSE)]
  x[, line := mapply(function(n, m) if (m == 0) w("setup_not_tested") else .fill(w("setup_hits_line"), list(N = n, M = m, pct = .pct_text(n, m))), N, M)]
  x[, title := mapply(function(g, n, m, a, b, c) .fill(w("setup_row_title"), list(group = g, N = n, M = m, a = a, b = b, c = c)), label, N, M, depleted, enriched, not_given)]
  share <- function(n) fifelse(x$M > 0, n / pmax(x$M, 1), 0)
  top <- max(share(x$depleted), share(x$enriched))
  x[, `:=`(bar_depleted = if (top > 0) share(depleted) / top else 0, bar_enriched = if (top > 0) share(enriched) / top else 0)][]
}
setup_note <- function(setup_groups, wording) {
  w <- .wtext(wording)
  one <- function(field, pattern) if (field == "CONDITION_NAME") .fill(w("setup_note_condition"), list(pattern = pattern)) else pattern
  g <- setup_groups[, .(setups = paste(mapply(one, field, pattern), collapse = ", ")), by = group]
  g[, label := vapply(paste0("setup_group_", group), w, "", USE.NAMES = FALSE)]
  list(text = w("setup_note"), mutated = .fill(w("setup_note_mutated"), list(group = w("setup_group_mutated"))), groups = g[])
}

codep_view <- function(con, gene, wording, depmap) {
  w <- .wtext(wording); gene <- as.character(gene)
  sym <- dbGetQuery(con, "SELECT symbol FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND identifier_id = ? LIMIT 1", params = list(gene))$symbol
  sym <- if (length(sym) && .present(sym[1])) sym[1] else gene
  x <- as.data.table(dbGetQuery(con, "SELECT partner_id, partner_symbol, side, rank, r, n_lines FROM depmap_codep WHERE gene_id = ? ORDER BY side, rank", params = list(gene)))
  if (!nrow(x)) return(list(available = FALSE))
  gi <- as.data.table(dbGetQuery(con, sprintf("SELECT identifier_id AS partner_id, symbol FROM gene_info WHERE identifier_type = 'ENTREZ_GENE'
    AND organism_id = 9606 AND control = 0 AND identifier_id IN (%s)", paste0("'", unique(x$partner_id), "'", collapse = ","))))
  gi <- unique(gi, by = "partner_id")
  x <- merge(x, gi, by = "partner_id", all.x = TRUE, sort = FALSE)
  x[, in_app := !is.na(symbol)][is.na(symbol) | !nzchar(symbol), symbol := partner_symbol]
  x[is.na(symbol) | !nzchar(symbol), symbol := vapply(partner_id, function(i) .fill(w("gene_card_entrez"), list(id = i)), "")]
  side <- function(s) x[side == s][order(rank), .(partner_id, symbol, r, in_app)]
  list(available = TRUE, symbol = sym, same = side("same"), opposite = side("opposite"),
       caption = .fill(w("codep_caption"), list(n = max(x$n_lines), depmap = depmap)))
}

tab_title <- function(symbol, screen_id, wording) {
  w <- .wtext(wording)
  paste(c(if (length(symbol) && .present(symbol)) symbol, if (length(screen_id) && !is.na(screen_id[1])) .fill(w("tab_title_screen"), list(id = screen_id[1])),
          w("page_title")), collapse = " \u00b7 ")
}

SOFTWARE_PKGS <- c("shiny", "bslib", "DT", "plotly", "data.table", "DBI", "RSQLite", "yaml", "writexl", "htmltools")

JS_LIBS <- data.table(name = c("jsPDF", "svg2pdf.js"), version = c("2.5.1", "2.2.3"), wkey = c("cite_jspdf", "cite_svg2pdf"),
                      url = c("https://github.com/parallax/jsPDF", "https://github.com/yWorks/svg2pdf.js"))

software_citations <- function(pkgs = SOFTWARE_PKGS, js = JS_LIBS, wording = load_wording()) {
  w <- .wtext(wording)
  one <- function(name, version, cit) data.table(name = name, version = version,
                                                 citation = paste(format(cit, style = "html"), collapse = "\n"))
  jsl <- js[, .(name, version, citation = paste0("<p>", htmltools::htmlEscape(vapply(wkey, w, "")), " <a href=\"", url, "\">", url, "</a></p>"))]
  rbind(one("R", as.character(getRversion()), utils::citation()),
        rbindlist(lapply(pkgs, function(p) one(p, as.character(utils::packageVersion(p)), utils::citation(p)))),
        jsl)
}

squash_text <- function(x) { x <- tolower(as.character(x)); x[is.na(x)] <- ""; gsub("[^a-z0-9]", "", x) }
loose_match <- function(x, q) {
  x <- as.character(x); low <- tolower(x); low[is.na(low)] <- ""; sq <- squash_text(x)
  ok <- rep(TRUE, length(x))
  for (wd in strsplit(trimws(q), "\\s+")[[1]]) {
    ws <- squash_text(wd); if (!nzchar(ws)) next
    ok <- ok & (grepl(tolower(wd), low, fixed = TRUE) | grepl(ws, sq, fixed = TRUE))
  }
  ok
}
.squashed <- function(...) { v <- squash_text(c(...)); paste(v[nzchar(v)], collapse = " ") }

screen_choices <- function(con, wording, organism = NULL) {
  s <- as.data.table(dbGetQuery(con, paste("SELECT SCREEN_ID, SOURCE_ID, AUTHOR, SCREEN_NAME, CELL_LINE, CELL_TYPE, CONDITION_NAME,",
                                           "LIBRARY, LIBRARY_TYPE, LIBRARY_METHODOLOGY, PHENOTYPE, EXPERIMENTAL_SETUP, ORGANISM_ID, ORGANISM_OFFICIAL",
                                           "FROM screens", if (!is.null(organism)) "WHERE ORGANISM_ID = ?", "ORDER BY SCREEN_ID"),
                                params = if (!is.null(organism)) list(as.integer(organism)) else NULL))
  screen_choice_rows(s, wording)
}

SCREEN_SEARCH_FIELDS <- c(SOURCE_ID = "field_source", SCREEN_NAME = "field_screen_name", CELL_TYPE = "field_cell_type",
                          LIBRARY = "field_library", LIBRARY_TYPE = "field_library_type", PHENOTYPE = "field_phenotype",
                          EXPERIMENTAL_SETUP = "field_setup")
screen_choice_rows <- function(s, wording, prefix = "b", suffix = NULL) {
  w <- .wtext(wording); s <- as.data.table(s)
  if (!nrow(s)) return(data.table(value = character(), label = character(), search = character(), fields = character()))
  for (f in setdiff(c("AUTHOR", "CELL_LINE", "CONDITION_NAME", "LIBRARY_METHODOLOGY", "ORGANISM_OFFICIAL", names(SCREEN_SEARCH_FIELDS)), names(s))) s[, (f) := NA_character_]
  if (!"ORGANISM_ID" %in% names(s)) s[, ORGANISM_ID := NA_integer_]
  sp <- ifelse(is.na(s$ORGANISM_ID) | s$ORGANISM_ID %in% BUNDLE_ORGANISMS, NA_character_, .species_label(s$ORGANISM_ID, w, s$ORGANISM_OFFICIAL))
  lab <- mapply(function(...) paste(c(.join(..., sep = " · "), suffix), collapse = " · "),
                s$SCREEN_ID, sp, s$AUTHOR, s$CELL_LINE, s$CONDITION_NAME, s$LIBRARY_METHODOLOGY)
  v <- lapply(seq_len(nrow(s)), function(i)
    vapply(names(SCREEN_SEARCH_FIELDS), function(f) { x <- s[[f]][i]; if (.present(x)) gsub("[\t\n]", " ", as.character(x)) else "" }, ""))
  fld <- vapply(v, function(x) { keep <- nzchar(x); paste(paste0(vapply(SCREEN_SEARCH_FIELDS[keep], w, ""), "\t", x[keep]), collapse = "\n") }, "")
  vals <- vapply(v, function(x) paste(x[nzchar(x)], collapse = " "), "")
  sq <- vapply(seq_len(nrow(s)), function(i) .squashed(s$AUTHOR[i], s$CELL_LINE[i], s$CONDITION_NAME[i], s$LIBRARY_METHODOLOGY[i], v[[i]]), "")
  data.table(value = paste0(prefix, s$SCREEN_ID), label = unname(lab),
             search = paste(unname(lab), vals, sq), fields = fld)
}

screen_browse_table <- function(s, wording, prefix = "b") {
  w <- .wtext(wording); s <- as.data.table(s)
  for (f in c("AUTHOR", "CELL_LINE", "CELL_TYPE", "LIBRARY_METHODOLOGY", "LIBRARY_TYPE", "SCREEN_TYPE", "PHENOTYPE", "CONDITION_NAME", "ORGANISM_OFFICIAL")) if (!f %in% names(s)) s[, (f) := NA_character_]
  if (!"n_hits" %in% names(s)) s[, n_hits := NA_integer_]
  if ("view_kind" %in% names(s)) s[view_kind %in% "no_hit_calls", n_hits := NA_integer_]
  if (!"ORGANISM_ID" %in% names(s)) s[, ORGANISM_ID := NA_integer_]
  s[, species := ifelse(is.na(ORGANISM_ID), NA_character_, .species_label(ORGANISM_ID, w, ORGANISM_OFFICIAL))]
  out <- s[order(as.integer(SCREEN_ID)), .(value = paste0(prefix, SCREEN_ID), a = as.integer(SCREEN_ID), j = species, b = AUTHOR, c = CELL_LINE,
                                           d = CELL_TYPE, e = mapply(function(...) .join(..., sep = " "), LIBRARY_METHODOLOGY, LIBRARY_TYPE),
                                           f = SCREEN_TYPE, g = PHENOTYPE, h = CONDITION_NAME, i = as.integer(n_hits))]
  setnames(out, c("a", "j", "b", "c", "d", "e", "f", "g", "h", "i"),
           vapply(c("col_screen", "col_species", "col_authors", "col_cell_line", "col_cell_type", "col_library", "col_screen_type",
                    "col_phenotype", "col_condition", "col_hits"), w, ""))
  out[]
}

.fill_plain <- function(text, values) {
  t <- gsub("%", "%%", text, fixed = TRUE)
  for (i in seq_along(values)) t <- gsub(paste0("{", names(values)[i], "}"), paste0("%", i, "$s"), t, fixed = TRUE)
  do.call(sprintf, c(list(t), lapply(values, as.character)))
}
gene_choices <- function(con, wording = load_wording(), organism = NULL) {
  w <- .wtext(wording)
  g <- as.data.table(dbGetQuery(con, paste("SELECT identifier_id, symbol, aliases, organism_id FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND control = 0",
                                           if (!is.null(organism)) "AND organism_id = ?"),
                                params = if (!is.null(organism)) list(as.integer(organism)) else NULL))
  g[, label := .fill_plain(w("page_gene_option"), list(symbol = symbol, id = identifier_id))]
  al <- fifelse(is.na(g$aliases), "", gsub("|", " ", g$aliases, fixed = TRUE))
  sq <- squash_text(g$symbol); asq <- gsub("[^a-z0-9 ]", "", tolower(al))
  g[, search := trimws(paste(al, fifelse(sq == tolower(symbol), "", sq), fifelse(asq == tolower(al), "", asq)))]
  out <- g[, .(value = identifier_id, label, search)]
  out[order(toupper(label))]
}

app_citation <- function(path = "CITATION.cff", wording = load_wording()) {
  w <- .wtext(wording); cff <- yaml::read_yaml(path)
  initials <- function(g) paste(substr(strsplit(g, " ")[[1]], 1, 1), collapse = "")
  authors <- paste(vapply(cff$authors, function(a) paste(a[["family-names"]], initials(a[["given-names"]])), ""), collapse = ", ")
  cite <- .fill(w("cite_app"), list(authors = authors, title = cff$title, version = cff$version, license = cff$license))
  if (is.null(cff$doi)) cite else paste(cite, .fill(w("cite_app_doi"), list(doi = cff$doi)))
}

.ns <- function(n, org) if (org %in% names(n)) as.integer(n[[org]]) else 0L
about_content <- function(wording, release, n_screens, depmap, app_params, allow_upload, built) {
  w <- .wtext(wording); h <- htmltools::tags
  htmltools::tagList(
    h$p(w("about_independent")),
    h$h6(class = "fw-bold mt-3", w("about_h_data")),
    h$p(.sci(.fill(w("about_orcs"), list(release = release, n = sum(n_screens), h = .ns(n_screens, "9606"), m = .ns(n_screens, "10090"))), wording)), h$p(w("about_orcs_terms")),
    h$p(.sci(.fill(w("about_depmap"), list(depmap = depmap)), wording)), h$p(.sci(w("about_codep"), wording)), h$p(w("about_depmap_terms")),
    h$h6(class = "fw-bold mt-3", w("about_h_orcs_diff")),
    h$p(w("about_diff_intro")),
    h$ul(lapply(c("direction", "controls", "ids", "repeated", "added"), function(k)
      h$li(h$strong(w(paste0("about_diff_l_", k))), " ", w(if (k == "controls") "about_controls" else paste0("about_diff_", k))))),
    h$h6(class = "fw-bold mt-3", w("about_h_reading")),
    h$p(.fill(w("about_labels"), list(dep = w("label_depleted"), enr = w("label_enriched"), ng = w("label_not_given")))),
    h$p(w("about_names")),
    if (allow_upload) htmltools::tagList(h$h6(class = "fw-bold mt-3", w("about_h_upload")), h$p(w("about_upload"))),
    about_people(app_params, wording),
    if (length(app_params$contact) && nzchar(app_params$contact)) h$p(.fill(w("about_contact"), list(contact = app_params$contact))),
    h$p(class = "small text-muted", .fill(w("about_version"), list(version = app_params$version, built = built))))
}

cite_content <- function(wording, sw, app_cite) {
  w <- .wtext(wording); h <- htmltools::tags
  one <- function(label, text) h$p(h$strong(paste0(w(label), ":")), " ", text)
  htmltools::tagList(
    one("cite_app_label", app_cite), one("cite_orcs_label", w("cite_orcs")), one("cite_depmap_label", w("cite_depmap")),
    h$p(w("cite_software")),
    h$ul(lapply(seq_len(nrow(sw)), function(i) h$li(h$strong(sw$name[i], " ", sw$version[i]), h$br(),
                                                    h$div(class = "small", htmltools::HTML(sw$citation[i]))))))
}

about_people <- function(app_params, wording) {
  w <- .wtext(wording)
  aff <- unlist(app_params$affiliations)
  people <- lapply(app_params$people, function(m) htmltools::tags$li(
    htmltools::tags$strong(m$name, .noWS = "after"), ", ", m$role, htmltools::tags$sup(paste(unlist(m$affil), collapse = ","))))
  links <- app_params$links
  htmltools::tagList(
    htmltools::tags$h6(class = "fw-bold mt-3", w("about_people")),
    htmltools::tags$ul(people),
    htmltools::tags$ol(class = "small text-muted", lapply(aff, htmltools::tags$li)),
    if (length(links)) htmltools::tags$p(lapply(seq_along(links), function(i) htmltools::tagList(
      if (i > 1) " · ", htmltools::tags$a(href = links[[i]], target = "_blank", rel = "noopener noreferrer", names(links)[i])))))
}

.plot_group <- function(hit, direction, essential = FALSE) {
  fifelse(essential, "essential",
          fifelse(!(hit %in% TRUE), "not_hit", fifelse(direction %in% -1L, "depleted", fifelse(direction %in% 1L, "enriched", "not_given"))))
}
.plot_hover <- function(p, sc, wording) {
  w <- .wtext(wording); nm <- .score_names(sc)
  vals <- do.call(paste, c(lapply(seq_along(nm), function(k)
    paste0(nm[k], ": ", as.character(signif(p[[paste0("score_", sc$score[k])]], 4)))), sep = "<br>"))
  paste0("<b>", p$symbol, "</b> (", p$identifier_id, ")<br>", vals, "<br>", w("col_hit"), ": ",
         .hit_text(p$hit, w),
         fifelse(nzchar(p$direction_label), paste0(", ", p$direction_label), ""),
         fifelse(p$essential, paste0("<br>", w("col_common_essential")), ""))
}

rank_plot_base <- function(screen, wording, n_labels = 10L, essentials = character(), ess_mode = "show") {
  w <- .wtext(wording); m <- screen$meta
  sc <- screen$scores[order(score)]
  hits_only <- identical(m$view_kind, "hits_only")
  if (hits_only) {
    count <- .hits_only_count(screen, wording)
    if (is.na(m$signed_col) || !(m$signed_col %in% sc$score))
      return(list(available = FALSE, text = .fill(w("rank_hits_only_no_effect"), list(count = count))))
    sv <- screen$genes[[paste0("score_", m$signed_col)]]; sv <- sv[!is.na(sv)]
    if (signed_scale(m$signed_type, sv) == "unusable" ||
        (!(m$signed_type %in% RATIO_SCORE_TYPES) && length(sv) && all(sv > 0 & sv <= 1)))
      return(list(available = FALSE, text = .fill(w("rank_hits_only_unusable"), list(count = count, score = m$signed_type))))
  }
  rule_all <- unique(as.integer(sub("Score\\.", "", regmatches(m$SIGNIFICANCE_CRITERIA,
                                                                gregexpr("Score\\.[1-5]", m$SIGNIFICANCE_CRITERIA))[[1]])))
  rule_all <- rule_all[rule_all %in% sc$score]
  has_signed <- !is.na(m$signed_col) && m$signed_col %in% sc$score
  scale <- if (has_signed) signed_scale(m$signed_type, screen$genes[[paste0("score_", m$signed_col)]]) else "zero"
  pick <- if (has_signed && scale != "unusable") list(col = m$signed_col, why = "rank_reason_signed")
          else if (has_signed) list(col = c(setdiff(rule_all, m$signed_col), setdiff(sc$score, m$signed_col))[1], why = "rank_effect_unusable")
          else if (length(rule_all)) list(col = rule_all[1], why = if (length(rule_all) > 1) "rank_reason_rule_first" else "rank_reason_rule")
          else list(col = sc$score[1], why = "rank_reason_first")
  if (is.na(pick$col)) return(list(available = FALSE, text = .fill(w("rank_effect_unusable_only"), list(score = m$signed_type))))
  score_log <- pick$why == "rank_reason_signed" && scale == "ratio"
  score_name <- .score_names(sc)[sc$score == pick$col]
  g <- copy(screen$genes)
  g[, score := g[[paste0("score_", pick$col)]]]
  hidden <- if (ess_mode == "hide") g[identifier_id %in% essentials, .(identifier_id, symbol)] else g[0, .(identifier_id, symbol)]
  if (ess_mode == "hide") g <- g[!(identifier_id %in% essentials)]
  if (score_log) g[score <= 0, score := NA_real_]
  n_missing <- sum(is.na(g$score))
  p <- g[!is.na(score)][order(score, row_in_screen)]
  if (!nrow(p)) return(list(available = FALSE, text = w("rank_no_values")))
  p[, essential := identifier_id %in% essentials]
  p[, rank := seq_len(.N)]
  p[, group := .plot_group(hit, direction, essential)]
  p[, direction_label := direction_label(hit, direction, wording)]
  p[, ss := if (score_log) log10(score) else score]
  mid <- if (hits_only) 0 else if (nrow(p)) stats::median(p$ss) else 0
  hits <- p[hit %in% TRUE][order(-abs(ss - mid))]
  rk <- if (nrow(p)) max(1, diff(range(p$rank))) else 1
  sr <- if (nrow(p)) max(.Machine$double.eps, diff(range(p$ss))) else 1
  keep <- integer()
  for (i in seq_len(nrow(hits))) {
    if (length(keep) >= n_labels) break
    near <- abs(hits$rank[i] - hits$rank[keep]) <= rk / 40 & abs(hits$ss[i] - hits$ss[keep]) <= sr / 12
    if (!any(near)) keep <- c(keep, i)
  }
  p[, label := rank %in% hits$rank[keep]]
  p[, hover := .plot_hover(p, sc, wording)]
  caption <- paste(if (hits_only) .fill(w("rank_hits_only_note"), list(count = count)) else NULL,
                   if (pick$why == "rank_effect_unusable") .fill(w(pick$why), list(score = m$signed_type, other = score_name))
                   else .fill(w(pick$why), list(score = score_name)),
                   if (score_log) .fill(w("plot_ratio_note"), list(score = score_name)) else NULL,
                   if (n_missing > 0) .fill(w("rank_caption_rows"), list(n = nrow(p), m = n_missing, score = score_name))
                   else .fill(w("rank_caption_rows_all"), list(n = nrow(p))),
                   w(if (.click_species(m)) "caption_hover_click" else "caption_hover"),
                   if (nrow(hidden) > 0) .fill(w("rank_caption_hidden"), list(h = nrow(hidden))) else NULL)
  list(available = TRUE, points = p[, .(rank, score, symbol, identifier_id, hit, group, direction_label, label, essential, hover)],
       score_name = score_name, score_col = pick$col, reason_key = pick$why, score_log = score_log, n_missing = n_missing, n_hidden = nrow(hidden),
       hidden = hidden, caption = caption)
}

gene_rank_view <- function(screen, base, gene, symbol, wording) {
  w <- .wtext(wording); out <- list(chips = character(), lines = character(), note = NULL, text = NULL)
  gene <- as.character(gene); listed <- gene %in% as.character(screen$genes$identifier_id)
  if (!isTRUE(base$available)) { if (listed) out$text <- w("gene_rank_none"); return(out) }
  g <- screen$genes[, .(identifier_id = as.character(identifier_id), row_in_screen, s = get(paste0("score_", base$score_col)))]
  if (isTRUE(base$score_log)) g[s <= 0, s := NA_real_]
  g <- g[!is.na(s)][order(s, row_in_screen)][, r := seq_len(.N)]
  mine <- g[identifier_id == gene]
  if (!nrow(mine)) { if (listed) out$text <- .fill(w("gene_rank_no_score"), list(symbol = symbol, score = base$score_name)); return(out) }
  m <- screen$meta; n <- nrow(g)
  depl <- identical(base$reason_key, "rank_reason_signed") && identical(m$direction_class, "per_gene_signed") &&
          !identical(m$direction_source, "not_given")
  pct <- function(f) { x <- 100 * f; if (x > 0 && x < 1) "<1" else if (x > 99 && x < 100) ">99" else as.character(round(x)) }
  who <- w(if (identical(m$view_kind, "hits_only")) "gene_rank_who_hits" else "gene_rank_who_all")
  out$chips <- vapply(mine$r, function(r) .fill(w(if (identical(m$view_kind, "hits_only")) "gene_rank_chip_hits_only" else "gene_rank_chip"),
                     list(rank = format(r, big.mark = ","), n = format(n, big.mark = ","), score = base$score_name)), "")
  out$lines <- vapply(seq_len(nrow(mine)), function(i) {
    v <- mine$s[i]; below <- mean(g$s < v); above <- mean(g$s > v); low_half <- mine$r[i] <= n / 2
    key <- if (depl) (if (low_half) "gene_rank_more_depleted" else "gene_rank_more_enriched")
           else (if (low_half) "gene_rank_lower" else "gene_rank_higher")
    .fill(w(key), list(pct = pct(if (low_half) above else below), score = base$score_name, who = who))
  }, "")
  out$in_plot <- gene %in% base$points$identifier_id
  if (isTRUE(base$n_hidden > 0) && !out$in_plot) out$note <- .fill(w("gene_rank_plot_hidden"), list(symbol = symbol))
  out
}

RANK_POSITION_TYPES <- c("Rank", "RRA rank")
rank_position_text <- function(v, col, hits_only = FALSE) {
  x <- col[!is.na(col)]
  if (!hits_only && length(x) && all(x >= 1 & x == round(x)))
    paste0(format(round(v), big.mark = ","), "/", format(round(max(x)), big.mark = ","))
  else format(v, digits = 4, drop0trailing = TRUE, big.mark = ",")
}

rank_plot_mark <- function(base, wording, gene = NULL, list_ids = character(), n_names = 30L) {
  if (!isTRUE(base$available)) return(base)
  w <- .wtext(wording)
  hl_id <- if (length(gene) == 1 && !is.na(gene)) as.character(gene) else NA_character_
  pts <- copy(base$points)
  pts[, highlight := !is.na(hl_id) & identifier_id == hl_id]
  lm <- .list_mark(pts, w, list_ids, n_names, abs(pts$rank - stats::median(pts$rank)),
                   pts$rank, if (isTRUE(base$score_log)) log10(pts$score) else pts$score); pts <- lm$pts
  setcolorder(pts, c("rank", "score", "symbol", "identifier_id", "hit", "group", "direction_label", "label", "highlight", "essential", "hover"))
  if (isTRUE(base$n_hidden > 0)) pts[highlight == TRUE, hover := paste0(hover, "<br>", .fill(w("rank_hover_plot_rank"),
    list(rank = format(rank, big.mark = ","), n = format(nrow(pts), big.mark = ","))))]
  gone <- if (!is.na(hl_id)) base$hidden[identifier_id == hl_id, symbol] else character()
  caption <- paste(c(base$caption, if (length(gone)) .fill(w("rank_caption_gene_hidden"), list(symbol = gone[1])), lm$caption), collapse = " ")
  list(available = TRUE, points = pts, score_name = base$score_name, reason_key = base$reason_key, score_log = base$score_log,
       n_missing = base$n_missing, n_hidden = base$n_hidden, caption = caption)
}

rank_plot_data <- function(screen, wording, gene = NULL, n_labels = 10L, essentials = character(), ess_mode = "show") {
  rank_plot_mark(rank_plot_base(screen, wording, n_labels, essentials, ess_mode), wording, gene)
}

VOLCANO_SIG_ORDER <- c("FDR", "q-Value", "p-Value", "Log10 (Corrected p-Value)", "Log10 (p-value)", "-log (p-value)")
VOLCANO_LOG_TYPES <- c("Log10 (Corrected p-Value)", "Log10 (p-value)", "-log (p-value)")

.volcano_column_class <- function(v, col, type, rule) {
  if (type %in% VOLCANO_LOG_TYPES) return("log")
  v <- v[!is.na(v)]; if (!length(v)) return("unclear")
  rule <- if (is.na(rule)) "" else rule
  at <- paste0("Score\\.", col, " \\(", gsub("([().-])", "\\\\\\1", type), "\\) *")
  if (grepl(paste0(at, "(=|==)[^=]"), rule) || grepl(paste0(at, "=$"), rule)) return("unclear")
  if (grepl(paste0(at, ">"), rule) || min(v) < 0 || max(v) > 1.5) return("log")
  if (mean(v == 0) > 0.5) return("unclear")
  "raw"
}

volcano_plot_base <- function(screen, wording, n_labels = 10L, essentials = character(), ess_mode = "show") {
  w <- .wtext(wording); m <- screen$meta; sc <- screen$scores[order(score)]
  if (identical(m$view_kind, "hits_only"))
    return(list(available = FALSE, text = .fill(w("volcano_hits_only"), list(count = .hits_only_count(screen, wording)))))
  if (is.na(m$signed_col) || !(m$signed_col %in% sc$score)) return(list(available = FALSE, text = w("volcano_no_effect")))
  x_scale <- signed_scale(m$signed_type, screen$genes[[paste0("score_", m$signed_col)]])
  if (x_scale == "unusable") return(list(available = FALSE, text = .fill(w("volcano_effect_unusable"), list(score = m$signed_type))))
  x_log <- x_scale == "ratio"
  x0 <- if (x_log) 1 else 0
  present <- VOLCANO_SIG_ORDER[VOLCANO_SIG_ORDER %in% sc$score_type]
  if (!length(present)) return(list(available = FALSE, text = w("volcano_no_sig")))
  esc <- function(t) gsub("([().-])", "\\\\\\1", t)
  rule <- if (is.na(m$SIGNIFICANCE_CRITERIA)) "" else m$SIGNIFICANCE_CRITERIA
  usual <- present
  by_rule <- present[vapply(present, function(t) grepl(paste0("\\(", esc(t), "\\) *(<=|<|>=|>)"), rule), logical(1))]
  if (length(by_rule) == 1) present <- c(by_rule, setdiff(present, by_rule))
  pick_from <- function(order) {
    for (t in order) {
      cols <- sc[score_type == t, score]
      cls <- vapply(cols, function(k) .volcano_column_class(screen$genes[[paste0("score_", k)]], k, t, m$SIGNIFICANCE_CRITERIA), "")
      if (all(cls == "raw") || all(cls == "log")) return(list(type = t, cols = cols, scale = cls[1]))
    }
    NULL
  }
  pick <- pick_from(present)
  usual_pick <- if (identical(present, usual)) pick else pick_from(usual)
  if (is.null(pick)) return(list(available = FALSE, text = w("volcano_unclear")))
  sig_type <- pick$type; cols <- pick$cols; is_log <- pick$scale == "log"
  nm <- .score_names(sc)
  x_name <- nm[sc$score == m$signed_col]
  g <- copy(screen$genes)
  g[, x := g[[paste0("score_", m$signed_col)]]]
  raw <- as.matrix(g[, paste0("score_", cols), with = FALSE])
  g[, y := if (is_log) apply(abs(raw), 1, function(r) if (all(is.na(r))) NA_real_ else max(r, na.rm = TRUE))
           else -log10(apply(raw, 1, function(r) if (all(is.na(r))) NA_real_ else min(r, na.rm = TRUE)))]
  hidden <- if (ess_mode == "hide") g[identifier_id %in% essentials, .(identifier_id, symbol)] else g[0, .(identifier_id, symbol)]
  if (ess_mode == "hide") g <- g[!(identifier_id %in% essentials)]
  if (x_log) g[x <= 0, x := NA_real_]
  n_missing <- sum(is.na(g$x) | is.na(g$y))
  p <- g[!is.na(x) & !is.na(y)][order(row_in_screen)]
  n_above_one <- if (is_log) 0L else sum(p$y < 0)
  p[, capped := is.infinite(y)]
  top <- if (any(!p$capped)) max(p$y[!p$capped]) else 1
  p[capped == TRUE, y := max(top * 1.05, top + 0.5)]
  p[, essential := identifier_id %in% essentials]
  p[, group := .plot_group(hit, direction, essential)]
  p[, direction_label := direction_label(hit, direction, wording)]
  p[, xs := if (x_log) log10(x) else x]
  xr <- if (nrow(p)) max(.Machine$double.eps, diff(range(p$xs))) else 1
  yr <- if (nrow(p)) max(.Machine$double.eps, diff(range(p$y))) else 1
  mid <- if (nrow(p)) stats::median(p$xs) else 0
  hits <- p[hit %in% TRUE][order(-(abs(xs - mid) / xr + (y - min(p$y)) / yr))]
  keep <- integer()
  for (i in seq_len(nrow(hits))) {
    if (length(keep) >= n_labels) break
    near <- abs(hits$xs[i] - hits$xs[keep]) <= xr / 10 & abs(hits$y[i] - hits$y[keep]) <= yr / 12
    if (!any(near)) keep <- c(keep, i)
  }
  p[, label := row_in_screen %in% hits$row_in_screen[keep]]
  p[, hover := .plot_hover(p, sc, wording)]
  num_re <- "(-?[0-9]*\\.?[0-9]+([eE][-+]?[0-9]+)?)"
  found <- unlist(lapply(cols, function(k) regmatches(rule, gregexpr(paste0("Score\\.", k, " \\(", esc(sig_type), "\\) *(<=|<|>=|>) *", num_re), rule))[[1]]))
  parts <- lapply(found, function(f) regmatches(f, regexec(paste0("(<=|<|>=|>) *", num_re, "$"), f))[[1]])
  ops <- vapply(parts, `[`, "", 2); cuts <- vapply(parts, `[`, "", 3)
  kinds <- unique(paste(ops, cuts))
  other <- setdiff(VOLCANO_SIG_ORDER[vapply(VOLCANO_SIG_ORDER, function(t) grepl(paste0("\\(", esc(t), "\\) *(<=|<|>=|>)"), rule), logical(1))], sig_type)
  cut_y <- NA_real_
  if (length(kinds) == 1) {
    num <- suppressWarnings(as.numeric(cuts[1]))
    cut_y <- if (is.na(num)) NA_real_ else if (is_log) abs(num) else if (num > 0 && num <= 1) -log10(num) else NA_real_
  }
  if (!is.na(cut_y)) {
    rest <- rule; for (f in found) rest <- sub(f, "", rest, fixed = TRUE)
    more <- grepl("(<|>|=)", rest) || (length(cols) > 1 && length(found) > 1 && grepl("\\bAND\\b", rule, ignore.case = TRUE))
    sig <- list(line = cut_y, source = "rule", label = .fill(w("volcano_line_rule"), list(score = sig_type, op = ops[1], cut = cuts[1])),
                caption = c(.fill(w("volcano_caption_line_rule"), list(score = sig_type, op = ops[1], cut = cuts[1], x0 = x0)), if (more) w("volcano_caption_line_more")))
  } else if (length(kinds) > 1) {
    txt <- paste(kinds, collapse = ", ")
    sig <- list(line = NA_real_, source = "none", label = NA_character_, caption = .fill(w("volcano_caption_line_differ_none"), list(score = sig_type, cuts = txt, x0 = x0)))
  } else if (length(other)) {
    sig <- list(line = NA_real_, source = "none", label = NA_character_,
                caption = .fill(w("volcano_caption_line_other"), list(score = sig_type, other = paste(other, collapse = ", "), x0 = x0)))
  } else sig <- list(line = NA_real_, source = "none", label = NA_character_,
                     caption = .fill(w("volcano_caption_line_unstated"), list(score = sig_type, x0 = x0)))
  y_key <- if (is_log && sig_type %in% VOLCANO_LOG_TYPES) "volcano_y_log" else if (is_log) "volcano_y_aslog"
           else if (length(cols) > 1) "volcano_y_two" else "volcano_y_one"
  shade_side <- if (identical(m$direction_class, "design_depleted")) "right" else if (identical(m$direction_class, "design_enriched")) "left" else NULL
  shade_hits <- if (is.null(shade_side)) 0L else if (shade_side == "right") p[hit %in% TRUE & x > x0, .N] else p[hit %in% TRUE & x < x0, .N]
  caption <- paste(c(.fill(w("volcano_x"), list(score = x_name)),
                     if (x_log) .fill(w("plot_ratio_note"), list(score = x_name)),
                     if (!is.null(shade_side)) .fill(w(if (shade_side == "right") "volcano_shade_depleted" else "volcano_shade_enriched"), list(x0 = x0)),
                     if (shade_hits > 0) .fill(w("volcano_shade_hits"), list(k = shade_hits)),
                     .fill(w(y_key), list(score = sig_type)),
                     if (!is.null(usual_pick) && usual_pick$type != sig_type) .fill(w("volcano_y_rule_pick"), list(score = sig_type, other = usual_pick$type)),
                     if (is_log && length(cols) > 1) .fill(w("volcano_y_two_larger"), list(score = sig_type)),
                     if (n_missing > 0) .fill(w("volcano_caption_rows"), list(n = nrow(p), m = n_missing))
                     else .fill(w("rank_caption_rows_all"), list(n = nrow(p))),
                     w(if (.click_species(m)) "caption_hover_click" else "caption_hover"),
                     if (any(p$capped)) .fill(w(if (length(cols) > 1) "volcano_caption_capped_two" else "volcano_caption_capped"), list(k = sum(p$capped), score = sig_type)),
                     if (n_above_one > 0) .fill(w("volcano_caption_above_one"), list(k = n_above_one, score = sig_type)),
                     if (nrow(hidden) > 0) .fill(w("rank_caption_hidden"), list(h = nrow(hidden)))), collapse = " ")
  list(available = TRUE, caption_main = caption, caption_lines = paste(sig$caption, collapse = " "), sig_line = sig$line, sig_source = sig$source, sig_label = sig$label,
       points = p[, .(x, y, capped, symbol, identifier_id, hit, group, direction_label, label, essential, hover)],
       x_name = x_name, x_log = x_log, x_no_change = x0, shade_side = shade_side, shade_hits = shade_hits, y_name = sig_type, y_kind = if (length(cols) > 1) "two" else "one", y_scale = pick$scale,
       y_axis = .fill(w(if (is_log) "volcano_axis_y_log" else "volcano_axis_y"), list(score = sig_type)),
       n_missing = n_missing, n_hidden = nrow(hidden), hidden = hidden, n_capped = sum(p$capped),
       caption = paste(caption, paste(sig$caption, collapse = " ")))
}

volcano_plot_mark <- function(base, wording, gene = NULL, list_ids = character(), n_names = 30L) {
  if (!isTRUE(base$available)) return(base)
  w <- .wtext(wording)
  hl_id <- if (length(gene) == 1 && !is.na(gene)) as.character(gene) else NA_character_
  pts <- copy(base$points)
  pts[, highlight := !is.na(hl_id) & identifier_id == hl_id]
  lm <- .list_mark(pts, w, list_ids, n_names, pts$y, if (isTRUE(base$x_log)) log10(pts$x) else pts$x, pts$y, x_frac = 10); pts <- lm$pts
  gone <- if (!is.na(hl_id)) base$hidden[identifier_id == hl_id, symbol] else character()
  out <- base
  out$points <- pts
  out$caption <- paste(c(base$caption_main, if (length(gone)) .fill(w("rank_caption_gene_hidden"), list(symbol = gone[1])), lm$caption, base$caption_lines), collapse = " ")
  out$hidden <- NULL
  out
}

volcano_plot_data <- function(screen, wording, gene = NULL, n_labels = 10L, essentials = character(), ess_mode = "show") {
  volcano_plot_mark(volcano_plot_base(screen, wording, n_labels, essentials, ess_mode), wording, gene)
}

depmap_plot_data <- function(con, gene, screen, wording, essentials = character(), min_lineage = 5L) {
  w <- .wtext(wording)
  if (!(length(gene) == 1 && !is.na(gene) && nzchar(gene))) return(list(available = FALSE, text = w("depmap_need_gene")))
  if (!is.null(screen) && !.is_human(screen$meta)) return(list(available = FALSE, text = w("depmap_not_human")))
  gene <- as.character(gene)
  p <- depmap_gene_effects(con, gene)
  if (!nrow(p)) {
    org <- dbGetQuery(con, "SELECT organism_id FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND identifier_id = ?", params = list(gene))$organism_id
    return(list(available = FALSE, text = w(if (length(org) && !identical(as.integer(org[1]), 9606L)) "depmap_not_human_gene" else "depmap_no_gene_data")))
  }
  sym <- dbGetQuery(con, "SELECT symbol FROM gene_info WHERE identifier_id = ? AND identifier_type = 'ENTREZ_GENE' LIMIT 1",
                    params = list(gene))$symbol
  sym <- if (length(sym)) sym else gene
  other <- w("depmap_lineage_other")
  small <- p[, .N, by = lineage][N < min_lineage | is.na(lineage), lineage]
  p[, lineage_group := fifelse(lineage %in% small | is.na(lineage), other, lineage)]
  med <- p[, .(m = stats::median(effect)), by = lineage_group][order(lineage_group == other, m, lineage_group)]
  m <- if (is.null(screen)) list(depmap_match = NA_character_) else screen$meta
  model <- if (identical(as.character(m$depmap_match), "unique")) m$depmap_model_id else NA_character_
  p[, this := !is.na(model) & model_id == model]
  p[, dependent := !is.na(prob) & prob > 0.5]
  prob_txt <- function(v) ifelse(is.na(v), w("depmap_prob_missing"), format(round(v, 3), nsmall = 3))
  p[, hover := paste0("<b>", cell_line_name, "</b> (", model_id, ")<br>", fifelse(is.na(lineage), "", paste0(lineage, "<br>")),
                      mapply(function(e, pr, n) paste0(.fill(w("depmap_hover_effect"), list(symbol = sym, effect = e)), "<br>",
                                                       .fill(w("depmap_hover_prob"), list(prob = pr)), "<br>",
                                                       .fill(w("depmap_hover_screens"), list(n = n))),
                             signif(effect, 3), prob_txt(prob), n_screens, USE.NAMES = FALSE))]
  this_txt <- if (any(p$this)) { e <- p[this == TRUE, effect][1]; others <- p[this == FALSE, effect]
                paste(c(.fill(w("depmap_this"), list(cell_line = p[this == TRUE, cell_line_name][1], symbol = sym, effect = .num(signif(e, 3)),
                                                     prob = prob_txt(p[this == TRUE, prob][1]))),
                        if (length(others)) .fill(w("depmap_this_rank"), list(pct = round(100 * mean(others > e))))), collapse = " ") }
              else if (!is.na(model) && nrow(dbGetQuery(con, "SELECT 1 FROM depmap_effect WHERE model_id = ? LIMIT 1", params = list(model))))
                .fill(w("depmap_this_no_gene"), list(cell_line = m$CELL_LINE, symbol = sym))
              else if (!is.na(model)) .fill(w("depmap_this_no_effect"), list(cell_line = m$CELL_LINE))
              else if (identical(as.character(m$depmap_match), "ambiguous")) .fill(w("depmap_this_ambiguous"), list(cell_line = m$CELL_LINE))
              else if (is.null(screen)) ""
              else .fill(w("depmap_this_none"), list(cell_line = m$CELL_LINE))
  caption <- paste(c(.fill(w("depmap_caption"), list(symbol = sym, n = nrow(p), median = .num(signif(stats::median(p$effect), 3)))),
                     .fill(w("depmap_dependent_count"), list(k = sum(p$dependent), n = nrow(p), symbol = sym)),
                     if (gene %in% essentials) w("depmap_is_ce")), collapse = " ")
  setorder(p, lineage_group, effect)
  boxes <- p[, .(q1 = unname(stats::quantile(effect, 0.25)), med = stats::median(effect),
                 q3 = unname(stats::quantile(effect, 0.75)), n = .N), by = lineage_group]
  ord <- match(med$lineage_group, boxes$lineage_group)
  boxes <- boxes[ord]
  list(available = TRUE, symbol = sym, points = p, lineages = med$lineage_group, labels = paste0(boxes$lineage_group, " (", boxes$n, ")"),
       boxes = boxes[, .(lineage_group, q1, med, q3)], caption = caption,
       this_text = if (length(this_txt) && !is.na(this_txt)) this_txt else "")
}

fitness_gene <- function(con, identifier_id, wording, fp, n_human = NULL) {
  w <- .wtext(wording); id <- as.character(identifier_id)
  scr <- as.data.table(dbGetQuery(con, "SELECT SCREEN_ID AS screen_id, AUTHOR, CELL_LINE FROM screens"))
  fs <- scr[as.data.table(dbGetQuery(con, "SELECT screen_id, source_id AS SOURCE_ID, grp FROM fitness_screens")), on = "screen_id", nomatch = NULL]
  rows <- as.data.table(dbGetQuery(con, "SELECT screen_id, pct FROM fitness_pct WHERE identifier_id = ? ORDER BY screen_id", params = list(id)))
  rows <- fs[rows, on = "screen_id", nomatch = NULL][, .(screen_id, pct, SOURCE_ID, grp, AUTHOR, CELL_LINE)]
  if (!nrow(rows)) {
    org <- dbGetQuery(con, "SELECT organism_id FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND identifier_id = ?", params = list(id))$organism_id
    return(list(available = FALSE, text = w(if (length(org) && !identical(as.integer(org[1]), 9606L)) "fitness_not_human" else "fitness_not_available")))
  }
  allp <- fs[, .(AUTHOR = sort(AUTHOR, method = "radix")[1], n_all = .N), keyby = .(SOURCE_ID, grp)]
  pctf <- function(x) .fill(w("fitness_pct_format"), list(x = formatC(100 * x, format = "f", digits = 1)))
  rows[, pct := pct / 10000]
  papers <- rows[, .(n_screens = .N, median_pct = stats::median(pct)), by = .(SOURCE_ID, grp)]
  papers <- merge(papers, allp[, .(SOURCE_ID, AUTHOR)], by = "SOURCE_ID")
  papers[, label := .fill(w(if (grp == "reference") "fitness_reference_row" else "fitness_paper_row"), list(author = AUTHOR, s = n_screens)),
         by = SOURCE_ID]
  setorderv(papers, c("grp", "median_pct", "SOURCE_ID"), order = c(-1L, 1L, 1L))
  n <- papers[grp == "independent", .N]
  not_tested <- allp[!SOURCE_ID %in% papers$SOURCE_ID][order(-(grp == "reference"), AUTHOR), AUTHOR]
  sym <- dbGetQuery(con, "SELECT symbol FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND identifier_id = ? LIMIT 1",
                    params = list(id))$symbol
  sym <- if (length(sym)) sym else id
  if (is.null(n_human)) n_human <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM screens WHERE ORGANISM_ID = 9606")$n
  text <- c(if (!n) .fill(w("fitness_sentence_none"), list(symbol = sym)),
            if (length(not_tested)) paste(w("fitness_not_tested_head"), paste(not_tested, collapse = ", ")))
  pts <- merge(rows, papers[, .(SOURCE_ID, label)], by = "SOURCE_ID")
  pts[, hover := paste0(.fill(w("fitness_hover"), list(author = AUTHOR, id = screen_id, cell = fifelse(is.na(CELL_LINE), "", CELL_LINE), pct = pctf(pct))),
                        "<br><i>", w("fitness_hover_click"), "</i>"), by = screen_id]
  setorder(pts, screen_id)
  list(available = TRUE, symbol = sym, text = paste(text, collapse = " "), n = n, papers = papers[], points = pts[],
       not_tested = not_tested,
       caption = paste(c(.fill(w("fitness_caption"), list(total = format(n_human, big.mark = ","), n = format(sum(allp$n_all), big.mark = ","),
                                                          p = uniqueN(allp$SOURCE_ID), r = uniqueN(allp[grp == "reference", SOURCE_ID]),
                                                          min = format(fp$min_genes, big.mark = ","),
                                                          symbol = sym, k = format(nrow(pts), big.mark = ","))),
                         if (length(fp$exclude_screens)) .fill(w("fitness_caption_left_out"), list(x = length(fp$exclude_screens))),
                         if (papers[grp == "reference", .N]) w("fitness_caption_reference"),
                         w("fitness_caption_hover")), collapse = " "))
}

gene_list_reference <- function(con, organism) {
  as.data.table(dbGetQuery(con, paste("SELECT identifier_id, symbol, aliases FROM gene_info",
                                      "WHERE identifier_type = 'ENTREZ_GENE' AND control = 0 AND organism_id = ?"),
                           params = list(as.integer(organism))))
}

LIST_SEP_UNICODE <- intToUtf8(c(0xA0, 0x2000:0x200B, 0x202F, 0x205F, 0x3000, 0xFEFF), multiple = TRUE)
gene_list_tokens <- function(text, max_chars = Inf) {
  if (is.null(text) || !length(text)) return(structure(character(0), cut = FALSE))
  x <- paste(text, collapse = "\n")
  for (ch in LIST_SEP_UNICODE) x <- gsub(ch, " ", x, fixed = TRUE, useBytes = TRUE)
  cut <- nchar(x, type = "bytes") > max_chars
  if (cut) {
    nxt <- substr(x, max_chars + 1, max_chars + 1)
    x <- substr(x, 1, max_chars)
    if (!grepl("^[,;[:space:]]", nxt, perl = TRUE, useBytes = TRUE))
      x <- sub("[^,;[:space:]]+\\z", "", x, perl = TRUE, useBytes = TRUE)
  }
  out <- strsplit(gsub("[,;[:space:]]+", " ", x, perl = TRUE, useBytes = TRUE), " ", fixed = TRUE, useBytes = TRUE)[[1]]
  out <- out[nzchar(out)]
  Encoding(out) <- "UTF-8"
  out <- iconv(out, "UTF-8", "UTF-8", sub = "")
  structure(out[!is.na(out) & nzchar(out)], cut = cut)
}

match_gene_list <- function(text, screen, reference = NULL, cap = 100L, max_chars = 20000L) {
  tok <- gene_list_tokens(text, max_chars); cut <- isTRUE(attr(tok, "cut"))
  n_repeated <- sum(duplicated(tok)); tok <- unique(tok)
  sg <- unique(screen$genes[, .(identifier_id = as.character(identifier_id), symbol)], by = "identifier_id")
  ref <- if (is.null(reference)) sg[, .(identifier_id, symbol, aliases = NA_character_)]
         else rbind(reference[, .(identifier_id = as.character(identifier_id), symbol, aliases)],
                    sg[!(identifier_id %in% reference$identifier_id), .(identifier_id, symbol, aliases = NA_character_)])
  ref[, sym_up := toupper(symbol)]
  al <- ref[!is.na(aliases) & nzchar(aliases), .(alias = toupper(unlist(strsplit(aliases, "|", fixed = TRUE)))), by = .(identifier_id, symbol)]
  al <- unique(al, by = c("alias", "identifier_id"))
  in_screen <- sg$identifier_id
  found_ids <- character()
  rows <- lapply(seq_along(tok), function(i) NULL)
  for (i in seq_along(tok)) {
    t <- tok[i]; tu <- toupper(t)
    row <- list(input = t, group = "not_recognised", how = NA_character_, identifier_id = NA_character_, symbol = NA_character_,
                candidates = NA_character_, candidate_ids = NA_character_)
    if (i > cap) { row$group <- "over_cap"; rows[[i]] <- row; next }
    hit <- ref[symbol == t]; how <- "symbol"
    if (!nrow(hit)) { hit <- ref[sym_up == tu]; how <- "symbol_case" }
    if (!nrow(hit)) { hit <- ref[identifier_id == t]; how <- "id" }
    if (!nrow(hit) && nrow(al)) { hit <- unique(al[alias == tu, .(identifier_id, symbol)]); how <- "alias" }
    if (nrow(hit) > 1) {
      hit <- unique(hit[, .(identifier_id, symbol)])[order(symbol, identifier_id)]
      row$group <- "ambiguous"
      row$candidates <- paste(hit$symbol, collapse = "\t")
      if (anyDuplicated(toupper(hit$symbol))) row$candidate_ids <- paste(hit$identifier_id, collapse = "\t")
    } else if (nrow(hit) == 1) {
      row$how <- how; row$identifier_id <- hit$identifier_id; row$symbol <- hit$symbol
      row$group <- if (hit$identifier_id %in% found_ids) "same_gene" else if (hit$identifier_id %in% in_screen) "found" else "not_in_screen"
      if (row$group == "found") found_ids <- c(found_ids, hit$identifier_id)
    }
    rows[[i]] <- row
  }
  rows <- if (length(rows)) rbindlist(rows) else
    data.table(input = character(), group = character(), how = character(), identifier_id = character(), symbol = character(),
               candidates = character(), candidate_ids = character())
  list(rows = rows, ids = found_ids, n_repeated = as.integer(n_repeated), n_names = length(tok), n_used = min(length(tok), cap),
       cut = cut, max_chars = max_chars)
}

gene_list_hits <- function(screen, ids) {
  g <- screen$genes[identifier_id %in% ids, .(hit = any(hit %in% TRUE),
                                               dir = { d <- unique(direction[hit %in% TRUE]); if (length(d) == 1 && !is.na(d)) d else NA_integer_ }),
                    by = identifier_id]
  c(found = length(ids), hits = sum(g$hit), depleted = sum(g$hit & g$dir %in% -1L), enriched = sum(g$hit & g$dir %in% 1L),
    not_given = sum(g$hit & !(g$dir %in% c(-1L, 1L))))
}

.list_name <- function(x, w) {
  x <- gsub("[^[:alnum:]._@:/()'+-]", "", x)
  long <- nchar(x) > 30
  if (any(long)) x[long] <- .fill_plain(w("list_name_cut"), list(name = substr(x[long], 1, 30)))
  ifelse(nzchar(x), x, w("list_unreadable"))
}
.list_candidates <- function(sym, ids, w) {
  s <- strsplit(sym, "\t", fixed = TRUE)[[1]]
  if (is.na(ids)) return(paste(s, collapse = ", "))
  paste(.fill_plain(w("list_candidate_id"), list(symbol = s, id = strsplit(ids, "\t", fixed = TRUE)[[1]])), collapse = ", ")
}
.list_items <- function(x, w, max = 20L) {
  more <- length(x) - max
  paste0(paste(head(x, max), collapse = ", "), if (more > 0) paste0(" ", .fill(w("list_more"), list(n = more))) else "")
}

.list_hit_dirs <- function(screen, ids, w) {
  g <- screen$genes[identifier_id %in% ids, .(symbol = if (is.na(symbol[1])) identifier_id[1] else symbol[1], hit = any(hit %in% TRUE),
                                               dir = { d <- unique(direction[hit %in% TRUE]); if (length(d) == 1 && !is.na(d)) d else NA_integer_ }),
                    by = identifier_id][hit == TRUE]
  g <- g[order(match(identifier_id, ids))]
  part <- function(label, x) .fill_plain(w("list_hits_part"), list(label = w(label), items = if (length(x)) paste(x, collapse = ", ") else w("list_hits_none")))
  ng <- g[!(dir %in% c(-1L, 1L)), symbol]
  paste(c(part("label_depleted", g[dir %in% -1L, symbol]), part("label_enriched", g[dir %in% 1L, symbol]),
          if (length(ng)) part("label_not_given", ng)), collapse = "; ")
}

gene_list_text <- function(res, screen, wording, hidden_ids = character()) {
  w <- .wtext(wording); r <- res$rows
  h <- gene_list_hits(screen, res$ids)
  m <- res$n_used - sum(duplicated(r$identifier_id[!is.na(r$identifier_id)]))
  line <- if (!h[["found"]]) .fill(w("list_none_found"), list(m = m))
          else if (identical(screen$meta$view_kind, "no_hit_calls")) .fill(w("list_line_no_calls"), list(f = h[["found"]], m = m))
          else if (!h[["hits"]]) .fill(w("list_line_no_hits"), list(f = h[["found"]], m = m))
          else .fill(w("list_line"), list(f = h[["found"]], m = m, h = h[["hits"]], dirs = .list_hit_dirs(screen, res$ids, w)))
  nm <- .list_name(r$input, w)
  with_ <- function(a, b, key = "list_item_with") if (length(a)) .fill_plain(w(key), list(name = a, with = b)) else character(0)
  gr <- function(g, items) if (length(items)) .fill(w(paste0("list_group_", g)), list(items = .list_items(items, w))) else NULL
  k_hidden <- sum(res$ids %in% hidden_ids)
  details <- c(
    if (k_hidden) .fill(w("list_hidden"), list(k = k_hidden)),
    gr("alias", with_(nm, r$symbol, "list_alias_item")[r$group == "found" & r$how %in% "alias"]),
    gr("same_gene", with_(nm, r$symbol)[r$group == "same_gene"]),
    gr("not_in_screen", nm[r$group == "not_in_screen"]),
    gr("not_recognised", nm[r$group == "not_recognised"]),
    gr("ambiguous", vapply(which(r$group == "ambiguous"), function(i) with_(nm[i], .list_candidates(r$candidates[i], r$candidate_ids[i], w)), "")),
    gr("over_cap", nm[r$group == "over_cap"]),
    if (isTRUE(res$cut)) .fill(w("list_cut"), list(n = res$max_chars)),
    if (res$n_repeated) .fill(w("list_repeated"), list(r = res$n_repeated)))
  list(line = line, details = details)
}

.list_label_rows <- function(pts, strength, xs, ys, n, x_frac = 40) {
  d <- data.table(row = seq_len(nrow(pts)), id = pts$identifier_id, s = strength, x = xs, y = ys)[pts$in_list %in% TRUE & is.finite(xs) & is.finite(ys)]
  d <- d[order(-s)][!duplicated(id)]
  gh <- pts[in_list %in% TRUE, .(gh = any(hit %in% TRUE)), by = identifier_id]
  d[, hit := gh$gh[match(id, gh$identifier_id)]]
  d <- d[order(-hit, -s)]
  fx <- xs[is.finite(xs)]; fy <- ys[is.finite(ys)]
  xr <- if (length(fx)) max(.Machine$double.eps, diff(range(fx))) else 1; yr <- if (length(fy)) max(.Machine$double.eps, diff(range(fy))) else 1
  keep <- integer(); close <- FALSE
  for (i in seq_len(nrow(d))) {
    if (length(keep) >= n) break
    near <- abs(d$x[i] - d$x[keep]) <= xr / x_frac & abs(d$y[i] - d$y[keep]) <= yr / 12
    if (any(near)) close <- TRUE else keep <- c(keep, i)
  }
  structure(d$row[keep], close = close)
}
.list_mark <- function(pts, w, list_ids, n_names, strength, xs, ys, x_frac = 40) {
  pts[, in_list := identifier_id %in% list_ids]
  if (!any(pts$in_list)) return(list(pts = pts, caption = NULL))
  rows <- .list_label_rows(pts, strength, xs, ys, n_names, x_frac)
  pts[, label := FALSE]
  pts[c(rows), label := TRUE]
  k <- pts[in_list == TRUE, uniqueN(identifier_id)]
  cap <- paste(c(.fill(w("list_caption"), list(k = k)),
                 if (k > length(rows)) .fill(w("list_caption_names"), list(n = length(rows))),
                 if (isTRUE(attr(rows, "close"))) w("list_caption_close")), collapse = " ")
  list(pts = pts, caption = cap)
}
