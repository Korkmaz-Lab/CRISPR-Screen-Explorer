# app/app.R: part of CRISPR Screen Explorer (GPL-3.0-or-later; see LICENSE and README.md).
suppressPackageStartupMessages({ library(shiny); library(bslib); library(DT); library(data.table); library(DBI); library(plotly) })

ROOT <- normalizePath(
  if (!is.null(getOption("cse.root"))) getOption("cse.root")
  else if (nzchar(Sys.getenv("CSE_ROOT"))) Sys.getenv("CSE_ROOT")
  else "..", mustWork = TRUE)
setwd(ROOT)
for (f in c("scripts/helpers/run_summary.R", "scripts/phase1_intake/read_orcs.R", "scripts/phase1_intake/directions.R",
            "app/R/data_access.R", "app/R/views.R", "app/R/upload.R")) source(f, local = TRUE)

P <- load_params()
CFG <- list(
  allow_upload = if (!is.null(getOption("orcs.allow_upload"))) isTRUE(getOption("orcs.allow_upload")) else isTRUE(P$app$allow_upload),
  max_mb = P$app$upload_max_mb, max_screens = P$app$upload_max_screens,
  max_session_screens = if (!is.null(getOption("orcs.upload_max_session_screens"))) getOption("orcs.upload_max_session_screens") else P$app$upload_max_session_screens,
  max_server_screens = P$app$upload_max_server_screens,
  list_cap = as.integer(P$app$gene_list_max), list_names = as.integer(P$app$gene_list_names), list_chars = as.integer(P$app$gene_list_max_chars),
  version = P$app$version, contact = P$app$contact, depmap = P$depmap$release,
  examples = vapply(P$app$example_screens, as.integer, 0L),
  example_genes = vapply(P$app$example_genes, as.character, ""))
options(shiny.maxRequestSize = CFG$max_mb * 1024^2)

CON <- orcs_open(P$app_data$db_file)
REL <- orcs_release(CON)
WORDING <- load_wording(P$app_data$wording)
SETUP_GROUPS <- load_setup_groups(P$app_data$setup_groups)
REFS <- load_references()
APP_CITE <- app_citation("CITATION.cff", WORDING)
CONV <- fread(P$app_data$sign_conventions, sep = "\t", quote = "", colClasses = "character", encoding = "UTF-8")
N_SCREENS <- dbGetQuery(CON, "SELECT COUNT(*) n FROM screens")$n
N_BY_ORG <- local({ x <- dbGetQuery(CON, "SELECT ORGANISM_ID AS org, COUNT(*) AS n FROM screens GROUP BY 1"); setNames(x$n, x$org) })
w <- .wtext(WORDING)
onStop(function() dbDisconnect(CON))

SPECIES <- BUNDLE_ORGANISMS
.upload_explain <- function() {
  sp <- vapply(SPECIES, function(o) w(paste0("species_", o)), "")
  sp <- if (length(sp) > 1) paste(paste(head(sp, -1), collapse = ", "), w("word_and"), tail(sp, 1)) else sp
  .fill(w("page_upload_explain"), list(n = format(sum(N_BY_ORG[as.character(SPECIES)], na.rm = TRUE), big.mark = ","),
                                       species = sp, release = REL[["orcs_release"]]))
}
.sp <- function(org) as.character(org)
SCREEN_CHOICES <- setNames(lapply(SPECIES, function(o) screen_choices(CON, WORDING, organism = o)), SPECIES)
GENE_CHOICES <- setNames(lapply(SPECIES, function(o) gene_choices(CON, WORDING, organism = o)), SPECIES)
GENE_REF <- setNames(lapply(SPECIES, function(o) gene_list_reference(CON, o)), SPECIES)
FITNESS_DOT <- "#5b7fa6"
LIST_RING <- "#7b3294"
DM_EFFECT_MODELS <- dbGetQuery(CON, "SELECT DISTINCT model_id FROM depmap_effect")$model_id
SCREEN_SOURCES <- as.data.table(dbGetQuery(CON, "SELECT SCREEN_ID, SOURCE_ID FROM screens"))
BROWSE_SCREENS <- as.data.table(dbGetQuery(CON, paste("SELECT SCREEN_ID, AUTHOR, CELL_LINE, CELL_TYPE, LIBRARY_METHODOLOGY, LIBRARY_TYPE,",
                                                      "SCREEN_TYPE, PHENOTYPE, CONDITION_NAME, n_hits, view_kind, ORGANISM_ID, ORGANISM_OFFICIAL FROM screens")))
EXAMPLE_GENE_SYMBOL <- vapply(CFG$example_genes, function(id) dbGetQuery(CON,
  "SELECT symbol FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND identifier_id = ?", params = list(id))$symbol[1], "")
ESS_IDS <- common_essential_ids(CON)
SERVER_UPLOADS <- new.env(parent = emptyenv())
.server_uploads_set <- function(token, n) {
  if (isTRUE(n > 0)) assign(token, as.integer(n), envir = SERVER_UPLOADS)
  else if (exists(token, envir = SERVER_UPLOADS, inherits = FALSE)) rm(list = token, envir = SERVER_UPLOADS)
}
.server_uploads_total <- function() as.integer(sum(vapply(ls(SERVER_UPLOADS), function(k) get(k, envir = SERVER_UPLOADS), 0L)))
DT_LEFT <- list(list(className = "dt-left", targets = "_all"))

APP_CSS <- "
html { font-size: 70%; }
#shiny-modal .modal-dialog { --bs-modal-margin: 1.5rem; }
#shiny-modal .modal-lg .modal-body { font-size: 1.2rem; }
#shiny-modal .modal-lg .modal-body h6 { font-size: 1.3rem; }
#shiny-modal .btn-close { font-size: 1.3rem; }
.cse-scroll-box { max-height: 560px; overflow-y: auto; }
.cse-gene-symbol { font-size: 1.7rem; font-weight: 600; }
.cse-gene-sub { font-size: 1rem; font-weight: 400; color: #6c757d; }
.cse-donut-row { display: flex; align-items: center; gap: 1.5rem; margin: 1rem 0 0.75rem; }
.cse-gene-sum { display: flex; flex-wrap: wrap; align-items: center; gap: 0 2rem; margin-bottom: 0.75rem; }
.cse-gene-sum > .cse-donut-row { flex: 1 1 470px; min-width: 0; }
.cse-setup { flex: 1 1 440px; min-width: 0; max-width: 560px; font-size: 0.92rem; line-height: 1.2; }
.cse-setup-row { display: grid; grid-template-columns: 9.6rem 9.4rem minmax(0, 1fr) 2.8rem; column-gap: 0.6rem; align-items: center; min-height: 17px; }
.cse-setup-none { color: #6c757d; }
.cse-setup-bars { display: grid; grid-template-columns: 1fr 1fr; }
.cse-setup-bars > span { display: flex; align-items: center; gap: 4px; height: 17px; min-width: 0; }
.cse-setup-bars > span:first-child { justify-content: flex-end; border-right: 1px solid #212529; }
.cse-setup-bars i { flex: none; height: 11px; }
.cse-setup-ng i { display: inline-block; width: 0.7rem; height: 0.7rem; margin-right: 0.3rem; }
@media (max-width: 767.98px) {
  .cse-gene-sum > .cse-donut-row, .cse-setup { flex-basis: 100%; }
  .cse-setup-row { grid-template-columns: minmax(0, 1fr) 6rem 2.8rem; grid-template-areas: 'name line line' 'bars bars ng'; row-gap: 1px; margin-bottom: 0.45rem; }
  .cse-setup-line { text-align: right; }
  .cse-setup-name { grid-area: name; } .cse-setup-line { grid-area: line; } .cse-setup-bars { grid-area: bars; } .cse-setup-ng { grid-area: ng; }
}
.cse-hitline { font-size: 1.2rem; margin-bottom: 0.6rem; }
.cse-info { width: 1.5rem; height: 1.5rem; border-radius: 50%; border: 1px solid #adb5bd; background: #fff; color: #495057;
  font-size: 0.9rem; font-style: italic; font-weight: 600; line-height: 1; margin-left: 0.5rem; padding: 0; vertical-align: 0.15rem; }
.cse-chip-btn { color: #0d6efd; cursor: pointer; }
table.cse-click-rows tbody tr { cursor: pointer; }
.cse-copy-float { float: right; margin-left: 1rem; }
.cse-here-line { margin: 0.9rem 0 0.2rem; font-size: 1.05rem; }
.cse-gene-cols { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); gap: 1.5rem; align-items: start; }
.cse-gene-across-col { border-left: 1px solid #dee2e6; padding-left: 1.5rem; }
@media (max-width: 767.98px) { .cse-gene-cols { grid-template-columns: minmax(0, 1fr); gap: 0.5rem; } .cse-gene-across-col { border-left: 0; padding-left: 0; } }
.cse-rank { margin: 0.6rem 0 0.2rem; }
.cse-rank-chips { margin: 0 0 0.3rem; }
.cse-rank-line { font-size: 0.95rem; margin-bottom: 0.3rem; }
.cse-donut-row-small { gap: 0.9rem; margin: 0.2rem 0; }
.cse-donut-row-small .cse-here-line { margin: 0; }
.cse-path { display: flex; flex-wrap: wrap; align-items: baseline; gap: 0.35rem 0.5rem; margin: 0 0 0.6rem; font-size: 1.05rem; }
.cse-path-sep { color: #6c757d; }
.cse-path-gene { font-weight: 600; color: #1b7f6b; }
.cse-path-screen { color: #6f42c1; }
.cse-kind { display: inline-block; flex: none; margin-right: 0.6rem; padding: 0.12rem 0.5rem; border-radius: 0.3rem;
  font-size: 0.8rem; font-weight: 700; line-height: 1.3; color: #fff; vertical-align: middle; }
.cse-kind-gene { background: #1b7f6b; }
.cse-home { display: inline-flex; align-items: baseline; gap: 1rem; color: inherit; text-decoration: none; }
.cse-home, .cse-home:hover, .cse-home:focus, .cse-home:focus-visible { text-decoration: none !important; }
.btn.cse-btn-gene { background: #1b7f6b; border-color: #1b7f6b; color: #fff; }
.btn.cse-btn-gene:hover, .btn.cse-btn-gene:focus-visible { background: #156553; border-color: #156553; color: #fff; }
.btn.cse-btn-screen { background: #6f42c1; border-color: #6f42c1; color: #fff; }
.btn.cse-btn-screen:hover, .btn.cse-btn-screen:focus-visible { background: #59359a; border-color: #59359a; color: #fff; }
.cse-kind-screen { background: #6f42c1; }
.cse-path-last { margin-left: auto; font-size: 0.95rem; color: #6f42c1; }
.cse-pop-wide { --bs-popover-max-width: 460px; }
.cse-pop-wide .table { margin-bottom: 0.3rem; }
.cse-codep td { padding: 0.1rem 0.9rem 0.1rem 0; }
.cse-codep td.text-end { padding-right: 0; }
.cse-donut { flex: none; }
.cse-sumkey { font-size: 0.875rem; display: flex; flex-wrap: wrap; gap: 0.25rem 1rem; }
.cse-sumkey i { display: inline-block; width: 0.75rem; height: 0.75rem; border-radius: 2px; margin-right: 0.3rem; vertical-align: -1px; }
.cse-chips { display: flex; flex-wrap: wrap; gap: 0.5rem; margin: 0.8rem 0 0; }
.cse-chip { border: 1px solid #ced4da; border-radius: 1rem; padding: 0.1rem 0.7rem; background: #f8f9fa; font-size: 0.9rem; }
.cse-chip-ce { background: #4d4d4d; border-color: #4d4d4d; color: #fff; font-weight: 600; }
.cse-subhead { font-weight: 600; font-size: 1.1rem; border-top: 1px solid #dee2e6; padding-top: 0.6rem; margin: 1rem 0 0.5rem; }
.bslib-page-sidebar > .navbar { background-color: #1f3a5f !important; }
.bslib-page-sidebar > .navbar, .bslib-page-sidebar > .navbar a { color: #ffffff !important; }
.cse-title { font-size: 1.9rem; font-weight: 600; letter-spacing: 0.01em; margin-right: 1.6rem; }
.cse-logo { height: 3.2rem; width: 3.2rem; align-self: center; margin-right: -0.4rem; }
.cse-header-link { font-size: 1.1rem; color: #d6e4f5 !important; text-decoration: underline; }
.cse-header-link:hover { color: #ffffff !important; }
.cse-search-label { font-weight: 600; margin-bottom: 0.3rem; }
.cse-search-sub { font-size: 0.82rem; color: #6c757d; margin-bottom: 0.35rem; }
.cse-search-sublabel { font-weight: 600; font-size: 0.9rem; margin: 0.6rem 0 0.3rem; }
.selectize-control.plugin-clear_button.single .selectize-input { padding-right: 4.25rem !important; }
.cse-option-more { font-size: 0.9em; color: #6c757d; padding-left: 0.8rem; }
.selectize-input, .selectize-input input, .selectize-dropdown { font-size: 1.15rem !important; line-height: 1.4 !important; }
.selectize-dropdown-content { max-height: 360px; }
#main .card, #main .accordion { margin-bottom: 0.9rem !important; }
#main .card-header, #main .accordion-button { font-size: 1.3rem; font-weight: 700; }
#main .card-header-tabs .nav-link { text-decoration: none; font-weight: 600; }
#main .bslib-navs-card-title > span { align-self: flex-end; padding-bottom: 0; }
a.cse-fold-arrow { display: block; width: 100%; height: 1.8rem; margin-top: 0.4rem; background-image: var(--bs-accordion-btn-icon);
  background-repeat: no-repeat; background-size: 1.25rem; background-position: center; transform: rotate(-180deg);
  opacity: 0.8; border-radius: 0.3rem; cursor: pointer; }
a.cse-fold-arrow:hover { opacity: 1; background-color: rgba(0, 0, 0, 0.04); }
.cse-species { margin: 0 1.2rem 0 0 !important; align-self: center; }
.cse-species .shiny-input-container { margin: 0 !important; }
.cse-species label.control-label { position: absolute; width: 1px; height: 1px; overflow: hidden; clip: rect(0 0 0 0); }
.cse-species .shiny-options-group { display: inline-flex; border: 1px solid #d6e4f5; border-radius: 0.4rem; overflow: hidden; }
.cse-species .radio-inline { margin: 0 !important; padding: 0 !important; }
.cse-species input[type=radio] { position: absolute; opacity: 0; pointer-events: none; }
.cse-species input[type=radio] + span { display: inline-block; padding: 0.25rem 0.9rem; cursor: pointer; color: #d6e4f5; font-size: 1.2rem; }
.cse-species input[type=radio]:checked + span { background-color: #ffffff; color: #1f3a5f; font-weight: 600; }
.cse-species input[type=radio]:focus-visible + span { outline: 2px solid #ffffff; outline-offset: -3px; }
"

loose_dt_filter <- function(data, params) {
  n <- nrow(data); keep <- rep(TRUE, n); q <- params
  dec <- function(v) httpuv::decodeURIComponent(as.character(v))
  col_of <- function(nm) { k <- q$columns[[nm]][["name"]]; if (is.character(k) && nzchar(k)) match(k, names(data)) else as.integer(nm) + 1L }
  searchable <- integer()
  for (nm in names(q$columns)) {
    j <- col_of(nm); if (is.na(j) || !identical(q$columns[[nm]][["searchable"]], "true")) next
    searchable <- c(searchable, j)
    v <- q$columns[[nm]][["search"]][["value"]]
    if (is.character(data[[j]]) && length(v) && nzchar(v)) { keep <- keep & loose_match(data[[j]], dec(v)); q$columns[[nm]][["search"]][["value"]] <- "" }
  }
  g <- q$search[["value"]]
  if (length(g) && nzchar(g)) {
    for (wd in strsplit(trimws(dec(g)), "\\s+")[[1]])
      keep <- keep & Reduce(`|`, lapply(searchable, function(j) loose_match(data[[j]], wd)), rep(FALSE, n))
    q$search[["value"]] <- ""
  }
  idx <- which(keep)
  r <- DT:::dataTablesFilter(data[idx, , drop = FALSE], q)
  r$DT_rows_all <- idx[r$DT_rows_all]; r$DT_rows_current <- idx[unlist(r$DT_rows_current)]; r$recordsTotal <- n
  r
}

loose_selectize_json <- function(data, req) {
  query <- shiny::parseQueryString(req$QUERY_STRING)
  var <- c(jsonlite::fromJSON(query$field))
  key <- unique(strsplit(tolower(query$query %||% ""), "\\s+")[[1]]); key <- key[nzchar(key)]
  mop <- as.numeric(query$maxop); vfd <- query$value
  sel <- attr(data, "selected_value", exact = TRUE)
  idx <- logical(nrow(data))
  if (length(key)) for (v in var) {
    m <- vapply(key, function(k) loose_match(data[[v]], k), logical(nrow(data)))
    m <- if (is.matrix(m)) rowSums(m) else sum(m)
    idx <- idx | (if (identical(query$conju, "and")) m == length(key) else m > 0)
  }
  idx <- utils::head(if (length(key)) which(idx) else seq_along(idx), mop)
  if (length(sel)) { i <- stats::na.omit(match(sel, data[[vfd]])); if (length(i)) idx <- sort(utils::head(unique(c(i, idx)), mop)) }
  shiny:::httpResponse(200, "application/json", enc2utf8(shiny:::toJSON(shiny:::columnToRowData(data[idx, , drop = FALSE]))))
}
update_search_box <- function(session, inputId, choices, selected = character()) {
  updateSelectizeInput(session, inputId, choices = choices, selected = selected, server = TRUE)
  d <- as.data.frame(choices, stringsAsFactors = FALSE); attr(d, "selected_value") <- unname(selected)
  session$registerDataObj(inputId, d, loose_selectize_json)
  invisible(NULL)
}

RANK_JS <- I("function(search) {
  var base = this.getScoreFunction(search); var q = search.toLowerCase().trim();
  var squash = function (t) { return t.split(/\\s+/).map(function (k) { return k.replace(/[^a-z0-9]/g, ''); }).filter(function (k) { return k.length; }).join(' '); };
  var sq = squash(q); var base2 = (sq.length && sq !== q) ? this.getScoreFunction(sq) : null;
  return function(item) {
    var sc = base(item); if (base2) sc = Math.max(sc, base2(item)); if (!q.length) return sc;
    var head = String(item.label).split(' · ')[0].toLowerCase();
    if (head === q) return sc + 100; if (head.indexOf(q) === 0) return sc + 10; return sc;
  };
}")
SCREEN_RANK_JS <- I(sub("var base", "this.clearCache('option'); var base", RANK_JS, fixed = TRUE))
SCREEN_OPTION_JS <- I(r"--{function(item, escape) {
  var q = String(this.lastValue || '').toLowerCase().trim(); var lab = String(item.label);
  var out = '<div class="option">' + escape(lab);
  if (q.length && item.fields) {
    var squash = function (t) { return String(t).toLowerCase().replace(/[^a-z0-9]/g, ''); };
    var has = function (t, k) { return t.toLowerCase().indexOf(k) >= 0 || (squash(k).length > 0 && squash(t).indexOf(squash(k)) >= 0); };
    var missing = q.split(/\s+/).filter(function (k) { return !has(lab, k); });
    if (missing.length) {
      var shown = String(item.fields).split('\n').map(function (f) { return f.split('\t'); }).filter(function (f) {
        var t = String(f[1] || '');
        return missing.some(function (k) { return has(t, k); });
      });
      if (shown.length) out += '<div class="cse-option-more">' + shown.map(function (f) { return escape(f[0]) + ': ' + escape(f[1]); }).join(' · ') + '</div>';
    }
  }
  return out + '</div>';
}}--")
SIDEBAR_JS <- "
$(document).on('click', '.cse-gene-link', function (e) {
  e.preventDefault(); Shiny.setInputValue('gene_link', this.dataset.gene, {priority: 'event'});
});
$(document).on('click', '.cse-copy-link', function (e) {
  e.preventDefault(); var b = this;
  var url = b.dataset.query ? window.location.origin + window.location.pathname + b.dataset.query : window.location.href;
  if (!b.dataset.orig) b.dataset.orig = b.innerHTML;
  var done = function () { b.textContent = b.dataset.done; clearTimeout(b._t); b._t = setTimeout(function () { b.innerHTML = b.dataset.orig; }, 2000); };
  var ask = function () { window.prompt(b.dataset.prompt, url); };
  if (navigator.clipboard && window.isSecureContext) navigator.clipboard.writeText(url).then(done, ask); else ask();
});
$(document).on('shiny:connected', function () {
  Shiny.addCustomMessageHandler('cse_title', function (m) { document.title = m.title; });
  Shiny.addCustomMessageHandler('cse_scroll', function (m) {
    var el = document.getElementById(m.id); if (el) el.scrollIntoView({ behavior: 'smooth', block: 'start' }); });
  Shiny.addCustomMessageHandler('orcs_placeholders', function (m) {
    Object.keys(m).forEach(function (id) {
      var el = document.getElementById(id); var sz = el && el.selectize; if (!sz) return;
      sz.settings.placeholder = m[id]; sz.$control_input.attr('placeholder', m[id]); sz.updatePlaceholder();
    });
  });
});
$(document).on('shiny:connected', function () {
  document.querySelectorAll('.bslib-sidebar-layout').forEach(function (el) {
    var sb = window.bslib && window.bslib.Sidebar && window.bslib.Sidebar.getInstance(el);
    if (!sb || !sb.resizeState) return;
    sb.resizeState.minWidth = 260;
    sb.resizeState.maxWidth = function () { return 560; };
  });
});
"
CLEAR_JS <- paste0("
$(document).on('shiny:bound', function () {
  var t = ", jsonlite::toJSON(w("search_clear"), auto_unbox = TRUE), ";
  document.querySelectorAll('.selectize-control .clear').forEach(function (a) {
    a.setAttribute('title', t); a.setAttribute('aria-label', t); a.setAttribute('role', 'button'); a.setAttribute('tabindex', '0');
    if (a.dataset.cseBound) return; a.dataset.cseBound = '1';
    var sel = a.closest('.selectize-control').previousElementSibling;
    a.addEventListener('click', function () { if (sel && sel.id) Shiny.setInputValue(sel.id + '_cleared', Date.now(), {priority: 'event'}); });
  });
});
$(document).on('keydown', '.selectize-control .clear', function (e) {
  if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); this.click(); }
});")

search_box <- function(id, placeholder, extra = list()) selectizeInput(id, NULL, choices = NULL, width = "100%",
  options = modifyList(list(placeholder = placeholder, plugins = list("clear_button"), searchField = c("label", "search"), maxOptions = 50,
                 openOnFocus = FALSE, closeAfterSelect = TRUE, score = RANK_JS,
                 sortField = list(list(field = "$score", direction = "desc"), list(field = "label", direction = "asc"))), extra))

PLOT_COLOURS <- c(depleted = "#2166ac", enriched = "#b2182b", not_given = "#e08214", not_hit = "#c8c8c8",
                  essential = "#4d4d4d")
PICK_COLOUR <- "#1b7f6b"
.pick_label <- function(ax, ay) list(showarrow = TRUE, arrowhead = 6, arrowsize = 1.4, arrowwidth = 2, arrowcolor = PICK_COLOUR,
                                     ax = ax, ay = ay, font = list(size = 13), bgcolor = "rgba(255,255,255,0.95)",
                                     bordercolor = PICK_COLOUR, borderwidth = 1.5, borderpad = 3)

rank_plotly <- function(r, wording, screen_title = NULL) {
  w <- .wtext(wording); pts <- r$points
  legend <- c(depleted = w("label_depleted"), enriched = w("label_enriched"), not_given = w("label_not_given"), not_hit = .not_hit_legend(pts, w), essential = w("col_common_essential"))
  fig <- plot_ly(source = "rank")
  for (g in c("not_hit", "essential", "not_given", "enriched", "depleted")) {
    d <- pts[group == g]; if (!nrow(d)) next
    fig <- add_trace(fig, data = d, x = ~rank, y = ~score, type = "scattergl", mode = "markers", name = legend[[g]],
                     marker = list(color = PLOT_COLOURS[[g]], size = if (g == "not_hit") 4 else if (g == "essential") 5 else 6),
                     text = ~hover, hoverinfo = "text", customdata = ~identifier_id)
  }
  lab <- pts[label | highlight][order(rank)]
  if (nrow(lab)) {
    mid_rank <- stats::median(pts$rank)
    lab[, `:=`(ax = fifelse(rank < mid_rank, 30, -30), ay = rep_len(c(-18, -38), .N))]
    lab <- rbind(lab[!(highlight %in% TRUE)], lab[highlight %in% TRUE])
    if (isTRUE(r$score_log)) lab[, score := log10(score)]
    oth <- lab[!(highlight %in% TRUE)]; pk <- lab[highlight %in% TRUE]
    if (nrow(oth)) fig <- add_annotations(fig, data = oth, x = ~rank, y = ~score, text = ~symbol, showarrow = TRUE, arrowhead = 0,
                                          ax = ~ax, ay = ~ay, font = list(size = 11), bgcolor = "rgba(255,255,255,0.8)")
    if (nrow(pk)) {
      ys <- if (isTRUE(r$score_log)) log10(pts$score) else pts$score; yr <- range(ys, na.rm = TRUE)
      for (i in seq_len(nrow(pk))) {
        low <- pk$rank[i] <= mid_rank; yf <- if (diff(yr) > 0) (pk$score[i] - yr[1]) / diff(yr) else 0.5
        ay <- if (low) (if (yf < 0.1) -50 else 50) else (if (yf > 0.9) 50 else -50)
        fig <- do.call(add_annotations, c(list(fig, data = pk[i], x = ~rank, y = ~score, text = ~paste0("<b>", symbol, "</b>")),
                                          .pick_label(if (low) 70 else -70, ay)))
      }
    }
  }
  fig <- .list_ring(fig, pts, "rank", "score")
  hl <- pts[highlight == TRUE]
  if (nrow(hl)) fig <- add_trace(fig, data = hl, x = ~rank, y = ~score, type = "scatter", mode = "markers", showlegend = FALSE,
                                 marker = list(size = 14, color = "rgba(0,0,0,0)", line = list(color = PICK_COLOUR, width = 2.5)),
                                 text = ~hover, hoverinfo = "text", customdata = ~identifier_id)
  fig <- layout(fig, xaxis = list(title = w("rank_axis_rank"), zeroline = FALSE),
                yaxis = c(list(title = r$score_name), if (isTRUE(r$score_log)) list(type = "log")),
                legend = list(orientation = "h", y = -0.18), margin = list(t = 10),
                meta = .gene_meta(hl, hl$rank, if (isTRUE(r$score_log)) log10(hl$score) else hl$score, screen_title))
  config(fig, displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "toImage"))
}

.gene_meta <- function(hl, x, y, screen_title = NULL) {
  m <- c(if (length(screen_title)) list(cse_screen = screen_title),
         if (!is.null(hl) && nrow(hl)) list(cse_gene = list(symbol = hl$symbol[1], text = hl$hover[1], x = x[1], y = y[1])))
  if (length(m)) m else NULL
}

.list_ring <- function(fig, pts, xcol, ycol) {
  d <- pts[in_list %in% TRUE]
  if (!nrow(d)) return(fig)
  add_trace(fig, x = d[[xcol]], y = d[[ycol]], type = "scatter", mode = "markers", name = w("list_legend"),
            marker = list(size = 11, color = "rgba(0,0,0,0)", line = list(color = LIST_RING, width = 2)),
            text = d$hover, hoverinfo = "text", customdata = d$identifier_id)
}

volcano_plotly <- function(v, wording, screen_title = NULL) {
  w <- .wtext(wording); pts <- v$points
  legend <- c(depleted = w("label_depleted"), enriched = w("label_enriched"), not_given = w("label_not_given"), not_hit = .not_hit_legend(pts, w), essential = w("col_common_essential"))
  fig <- plot_ly(source = "volcano")
  for (g in c("not_hit", "essential", "not_given", "enriched", "depleted")) {
    d <- pts[group == g]; if (!nrow(d)) next
    fig <- add_trace(fig, data = d, x = ~x, y = ~y, type = "scattergl", mode = "markers", name = legend[[g]],
                     marker = list(color = PLOT_COLOURS[[g]], size = if (g == "not_hit") 4 else if (g == "essential") 5 else 6,
                                   symbol = ifelse(d$capped, "triangle-up", "circle")),
                     text = ~hover, hoverinfo = "text", customdata = ~identifier_id)
  }
  lab <- pts[label | highlight][order(x)]
  if (nrow(lab)) {
    mid_x <- stats::median(pts$x)
    yr <- range(pts$y, na.rm = TRUE)
    lab[, `:=`(ax = fifelse(x < mid_x, 30, -30), ay = rep_len(c(-18, -38), .N))]
    lab[y > yr[2] - 0.1 * diff(yr), ay := rep_len(c(22, 42), .N)]
    lab <- rbind(lab[!(highlight %in% TRUE)], lab[highlight %in% TRUE])
  }
  x_at <- function(x) if (isTRUE(v$x_log)) log10(x) else x
  ann <- if (nrow(lab)) lapply(seq_len(nrow(lab)), function(i) {
    a <- list(x = x_at(lab$x[i]), y = lab$y[i], text = lab$symbol[i], showarrow = TRUE, arrowhead = 0, ax = lab$ax[i], ay = lab$ay[i],
              font = list(size = 11), bgcolor = "rgba(255,255,255,0.8)")
    if (isTRUE(lab$highlight[i])) a <- modifyList(a, c(list(text = paste0("<b>", lab$symbol[i], "</b>")),
                                                       .pick_label(2 * lab$ax[i] + sign(lab$ax[i]) * 10, 2 * lab$ay[i] + sign(lab$ay[i]) * 10)))
    a }) else list()
  dash <- list(dash = "dash", color = "#999999", width = 1)
  x0 <- if (is.null(v$x_no_change)) 0 else v$x_no_change
  shapes <- list(list(type = "line", x0 = x0, x1 = x0, y0 = 0, y1 = 1, yref = "paper", line = dash))
  x_range <- NULL
  if (!is.null(v$shade_side)) {
    tr <- if (isTRUE(v$x_log)) log10 else identity
    back <- if (isTRUE(v$x_log)) function(z) 10^z else identity
    lim <- range(c(tr(pts$x), tr(x0)), na.rm = TRUE); pad <- 0.04 * max(diff(lim), 1e-9); lim <- c(lim[1] - pad, lim[2] + pad)
    x_range <- lim
    band <- if (v$shade_side == "right") c(x0, back(lim[2])) else c(back(lim[1]), x0)
    shapes <- c(list(list(type = "rect", layer = "below", x0 = band[1], x1 = band[2], y0 = 0, y1 = 1, yref = "paper",
                          fillcolor = "rgba(0,0,0,0.06)", line = list(width = 0))), shapes)
  }
  if (!is.na(v$sig_line)) {
    shapes <- c(shapes, list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = v$sig_line, y1 = v$sig_line, line = dash)))
    ann <- c(ann, list(list(x = 1, xref = "paper", xanchor = "right", y = v$sig_line, yanchor = "bottom", text = v$sig_label,
                            showarrow = FALSE, font = list(size = 10, color = "#555555"))))
  }
  fig <- .list_ring(fig, pts, "x", "y")
  hl <- pts[highlight == TRUE]
  if (nrow(hl)) fig <- add_trace(fig, data = hl, x = ~x, y = ~y, type = "scatter", mode = "markers", showlegend = FALSE,
                                 marker = list(size = 14, color = "rgba(0,0,0,0)", line = list(color = PICK_COLOUR, width = 2.5)),
                                 text = ~hover, hoverinfo = "text", customdata = ~identifier_id)
  fig <- layout(fig, shapes = shapes, annotations = ann, meta = .gene_meta(hl, x_at(hl$x), hl$y, screen_title),
                xaxis = c(list(title = v$x_name, zeroline = FALSE), if (isTRUE(v$x_log)) list(type = "log"),
                          if (!is.null(x_range)) list(range = x_range)),
                yaxis = list(title = v$y_axis),
                legend = list(orientation = "h", y = -0.18), margin = list(t = 10))
  config(fig, displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "toImage"))
}

depmap_plotly <- function(d, wording, screen_title = NULL) {
  w <- .wtext(wording); pts <- copy(d$points); lev <- d$lineages
  pts[, row := match(lineage_group, rev(lev))]
  pts[, yj := row + ((seq_len(.N) * 0.6180339887) %% 1 - 0.5) * 0.56]
  fig <- plot_ly(source = "depmap")
  for (g in c(FALSE, TRUE)) {
    x <- pts[dependent == g]
    fig <- add_trace(fig, x = if (nrow(x)) x$effect else numeric(0), y = if (nrow(x)) x$yj else numeric(0),
                     text = if (nrow(x)) x$hover else character(0), type = "scattergl", mode = "markers",
                     name = w(if (g) "depmap_legend_dependent" else "depmap_legend_other"),
                     marker = list(color = if (g) PLOT_COLOURS[["depleted"]] else "#7f7f7f", size = 5, opacity = 0.8),
                     hoverinfo = "text")
  }
  me <- pts[this == TRUE]
  if (nrow(me)) {
    fig <- add_trace(fig, data = me, x = ~effect, y = ~yj, type = "scatter", mode = "markers", showlegend = FALSE,
                     marker = list(size = 14, color = "rgba(0,0,0,0)", line = list(color = "#000000", width = 2)),
                     text = ~hover, hoverinfo = "text")
  }
  vline <- function(x) list(type = "line", x0 = x, x1 = x, y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dash", color = "#999999", width = 1))
  b <- d$boxes; b[, row := match(lineage_group, rev(lev))]
  boxes <- unlist(lapply(seq_len(nrow(b)), function(i) list(
    list(type = "rect", layer = "below", x0 = b$q1[i], x1 = b$q3[i], y0 = b$row[i] - 0.32, y1 = b$row[i] + 0.32,
         fillcolor = "rgba(0,0,0,0.06)", line = list(color = "#bdbdbd", width = 0.8)),
    list(type = "line", layer = "below", x0 = b$med[i], x1 = b$med[i], y0 = b$row[i] - 0.32, y1 = b$row[i] + 0.32,
         line = list(color = "#555555", width = 2)))), recursive = FALSE)
  lim <- range(c(pts$effect, 0, -1), na.rm = TRUE); pad <- 0.08 * diff(lim)
  ends <- list(list(text = w("depmap_axis_left"), x = 0, xanchor = "left", yshift = -58),
               list(text = w("depmap_axis_right"), x = 1, xanchor = "right", yshift = -58))
  ends <- lapply(ends, function(a) c(a, list(xref = "paper", yref = "paper", y = 0, yanchor = "top", showarrow = FALSE,
                                             font = list(size = 11, color = "#555555"))))
  ring <- if (nrow(me)) list(list(x = me$effect[1], y = me$yj[1], text = me$cell_line_name[1], showarrow = TRUE, arrowhead = 0,
                                  ax = 35, ay = if (me$yj[1] > length(lev) - 0.5) 22 else -22,
                                  font = list(size = 11), bgcolor = "rgba(255,255,255,0.85)"))
  fig <- layout(fig, shapes = c(list(vline(0), vline(-1)), boxes), annotations = c(ring, ends),
                xaxis = list(title = w("depmap_axis_x"), zeroline = FALSE, range = c(lim[1] - pad, lim[2] + pad)),
                yaxis = list(title = "", tickmode = "array", tickvals = seq_along(lev), ticktext = rev(d$labels), range = c(0.4, length(lev) + 0.6),
                             automargin = TRUE, showgrid = FALSE),
                legend = list(orientation = "h", x = 1, xanchor = "right", y = 1.01, yanchor = "bottom"),
                margin = list(t = 30, r = 30, b = 100), meta = .gene_meta(NULL, NULL, NULL, screen_title))
  config(fig, displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "toImage"))
}

fitness_plotly <- function(f, wording) {
  w <- .wtext(wording); pts <- copy(f$points); lev <- f$papers$label; ids <- f$papers$SOURCE_ID
  pts[, row := match(SOURCE_ID, rev(ids))]
  pts[, yj := row + ((seq_len(.N) * 0.6180339887) %% 1 - 0.5) * 0.56]
  pts[, x := 100 * pct]
  fig <- add_trace(plot_ly(source = "fitness"), x = pts$x, y = pts$yj, text = pts$hover, customdata = as.character(pts$screen_id),
                   type = "scattergl", mode = "markers",
                   marker = list(color = FITNESS_DOT, size = 6, opacity = 0.75), hoverinfo = "text", showlegend = FALSE)
  pp <- copy(f$papers); pp[, row := match(SOURCE_ID, rev(ids))]
  meds <- lapply(seq_len(nrow(pp)), function(i) list(type = "line", x0 = 100 * pp$median_pct[i], x1 = 100 * pp$median_pct[i],
                                                     y0 = pp$row[i] - 0.36, y1 = pp$row[i] + 0.36, line = list(color = "#222222", width = 3)))
  ends <- list(list(text = w("fitness_axis_left"), x = 0, xanchor = "left", yshift = -58),
               list(text = w("fitness_axis_right"), x = 1, xanchor = "right", yshift = -58))
  ends <- lapply(ends, function(a) c(a, list(xref = "paper", yref = "paper", y = 0, yanchor = "top", showarrow = FALSE,
                                             font = list(size = 11, color = "#555555"))))
  fig <- layout(fig, shapes = meds, showlegend = FALSE, annotations = ends,
                xaxis = list(title = list(text = w("fitness_axis_x"), font = list(size = 13)), zeroline = FALSE, range = c(-2, 102),
                             ticksuffix = " %"),
                yaxis = list(title = "", tickmode = "array", tickvals = seq_along(lev), ticktext = rev(lev), range = c(0.4, length(lev) + 0.6),
                             automargin = TRUE, showgrid = FALSE),
                margin = list(t = 10, r = 30, b = 100))
  config(fig, displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "toImage"))
}

plot_download_menu <- function(plot_id, filename, gene = NULL) {
  item <- function(fmt, label) tags$li(tags$a(class = "dropdown-item cse-dl-item", href = "#", `data-plot` = plot_id,
                                              `data-format` = fmt, `data-filename` = filename,
                                              `data-symbol` = if (length(gene)) gsub("[^A-Za-z0-9._-]", "_", gene),
                                              `data-missing` = w("download_pdf_missing"), `data-failed` = w("download_failed"), label))
  view <- function(value, label, checked) div(class = "form-check",
    tags$input(class = "form-check-input", type = "radio", name = paste0(plot_id, "_dl_view"), id = paste0(plot_id, "_dl_view_", value),
               value = value, checked = if (checked) NA),
    tags$label(class = "form-check-label", `for` = paste0(plot_id, "_dl_view_", value), label))
  div(class = "dropdown text-end mb-1",
      tags$button(class = "btn btn-sm btn-outline-secondary dropdown-toggle", type = "button", `data-bs-toggle` = "dropdown",
                  `data-bs-auto-close` = "outside", `aria-expanded` = "false", icon("download"), w("download_plot")),
      tags$ul(class = "dropdown-menu dropdown-menu-end cse-dl-menu",
              if (length(gene)) tags$li(div(class = "dropdown-item-text", div(class = "form-check",
                tags$input(class = "form-check-input cse-dl-gene", type = "checkbox", id = paste0(plot_id, "_dl_gene"), checked = NA),
                tags$label(class = "form-check-label", `for` = paste0(plot_id, "_dl_gene"), .fill(w("download_gene_details"), list(symbol = gene)))))),
              tags$li(class = "cse-dl-zoom", hidden = NA, div(class = "dropdown-item-text",
                view("shown", w("download_view_shown"), TRUE), view("full", w("download_view_full"), FALSE))),
              tags$li(class = "cse-dl-sep", hidden = if (!length(gene)) NA, tags$hr(class = "dropdown-divider")),
              item("png", w("download_png")), item("svg", w("download_svg")), item("pdf", w("download_pdf"))))
}

table_download_menu <- function() {
  div(class = "dropdown",
      tags$button(class = "btn btn-sm btn-outline-secondary dropdown-toggle", type = "button", `data-bs-toggle` = "dropdown",
                  `aria-expanded` = "false", icon("download"), w("download_plot")),
      tags$ul(class = "dropdown-menu dropdown-menu-end",
              tags$li(downloadLink("download_genes", w("download_csv"), class = "dropdown-item")),
              tags$li(downloadLink("download_genes_xlsx", w("download_xlsx"), class = "dropdown-item"))))
}

gene_screens_download_menu <- function() {
  div(class = "dropdown",
      tags$button(class = "btn btn-sm btn-outline-secondary dropdown-toggle", type = "button", `data-bs-toggle` = "dropdown",
                  `aria-expanded` = "false", icon("download"), w("download_plot")),
      tags$ul(class = "dropdown-menu dropdown-menu-end",
              tags$li(downloadLink("download_gene_screens", w("download_csv"), class = "dropdown-item")),
              tags$li(downloadLink("download_gene_screens_xlsx", w("download_xlsx"), class = "dropdown-item"))))
}

source_line <- function() { parts <- strsplit(w("page_find_screen_source"), "{source}", fixed = TRUE)[[1]]
  tagList(parts[1], tags$a(href = ORCS_URL, target = "_blank", rel = "noopener noreferrer", .fill(w("page_release"), list(release = REL[["orcs_release"]]))),
          if (length(parts) > 1) parts[2]) }

example_gene_label <- function(org) .fill(w("page_example_gene"), list(symbol = EXAMPLE_GENE_SYMBOL[[.sp(org)]]))

cse_ui <- function(cfg) {
  page_sidebar(
    title = div(class = "d-flex align-items-baseline flex-wrap gap-3",
      tags$a(id = "home_link", href = "#", class = "action-button cse-home", title = w("home_link_title"),
        tags$img(src = "logo/logo_header.svg", alt = "", class = "cse-logo"),
        span(class = "cse-title", w("page_title"))),
      div(class = "cse-species", radioButtons("species", w("species_switch"), inline = TRUE, selected = .sp(SPECIES[1]),
        choiceNames = lapply(SPECIES, function(o) tags$em(w(paste0("species_", o)))), choiceValues = .sp(SPECIES))),
      actionLink("about", w("page_about"), class = "cse-header-link"),
      actionLink("cite", w("page_cite"), class = "cse-header-link")),
    window_title = w("page_title"),
    theme = bs_theme(version = 5),
    fillable = FALSE,
    tags$head(tags$style(HTML(APP_CSS)), tags$script(HTML(SIDEBAR_JS)), tags$script(HTML(CLEAR_JS)),
              tags$link(rel = "icon", type = "image/svg+xml", href = "logo/logo_tile.svg"),
              tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = "logo/favicon-32.png"),
              tags$link(rel = "icon", type = "image/png", sizes = "16x16", href = "logo/favicon-16.png"),
              tags$link(rel = "apple-touch-icon", href = "logo/apple-touch-icon.png"),
              tags$script(src = "vendor/jspdf.umd.min.js"), tags$script(src = "vendor/svg2pdf.umd.min.js"),
              tags$script(src = paste0("cse_download.js?v=", substr(unname(tools::md5sum("app/www/cse_download.js")), 1, 8)))),
    sidebar = sidebar(width = 260,
 open = "always", bg = "#e8edf3",
      div(class = "cse-search-label mb-0", w("page_find_gene")),
      p(class = "cse-search-sub", w("page_find_gene_help")),
      search_box("gene_pick", .fill(w("page_find_gene_hint"), list(n = format(nrow(GENE_CHOICES[[1]]), big.mark = ",")))),
      actionButton("example_gene", example_gene_label(SPECIES[1]), class = "btn-link btn-sm p-0 text-start mb-2"),
      tags$details(class = "cse-gene-list",
        tags$summary(class = "small", w("page_gene_list"), " ", span(class = "text-muted", .fill(w("gene_list_drawer_hint"), list(cap = cfg$list_cap)))),
        div(class = "mt-2",
          textAreaInput("gene_list", NULL, rows = 4, width = "100%", placeholder = w("gene_list_placeholder"), resize = "vertical"),
          div(class = "d-flex align-items-baseline gap-3",
              actionButton("gene_list_go", w("gene_list_go"), class = "btn-sm btn-outline-primary"),
              actionLink("gene_list_clear", w("gene_list_clear"), class = "small")),
          p(class = "small text-muted mt-1 mb-1", .fill(w("gene_list_help"), list(cap = cfg$list_cap))))),
      hr(),
      div(class = "cse-search-label", w("page_find_screen")),
      p(class = "small text-muted mb-1", source_line()),
      search_box("screen_pick", .fill(w("page_find_screen_hint"), list(n = format(nrow(SCREEN_CHOICES[[1]]), big.mark = ","))),
                 extra = list(maxOptions = N_SCREENS + cfg$max_session_screens, score = SCREEN_RANK_JS,
                              render = I(paste0("{option: ", SCREEN_OPTION_JS, "}")))),
      p(class = "small text-muted mb-1", w("page_find_screen_help")),
      div(class = "d-flex flex-column align-items-start",
        actionButton("example", .fill(w("page_example"), list(id = cfg$examples[[.sp(SPECIES[1])]])), class = "btn-link btn-sm p-0 text-start"),
        actionButton("browse_screens", w("page_browse_screens"), class = "btn-link btn-sm p-0 text-start")),
      conditionalPanel("input.species == '9606'", hr(),
        checkboxInput("ess_hide", w("ess_hide_label"), value = TRUE),
        p(class = "small text-muted", .fill(w("ess_help"), list(n = length(ESS_IDS))))),
      if (cfg$allow_upload) tagList(
        hr(), tags$details(class = "cse-upload",
          tags$summary(class = "small", w("page_upload_link")),
          p(class = "small text-muted mt-2 mb-1", .sci(.upload_explain(), WORDING)),
          fileInput("upload", NULL, multiple = TRUE, accept = c(".zip", ".txt"), width = "100%"),
          p(class = "small text-muted", w("page_upload_hint"))),
        uiOutput("upload_msg"))
    ),
    uiOutput("link_note"),
    uiOutput("main")
  )
}

cse_window <- function(..., title, size) {
  m <- modalDialog(..., title = title, size = size, easyClose = TRUE, footer = NULL)
  q <- htmltools::tagQuery(m)
  q$find(".modal-dialog")$addClass("modal-dialog-centered modal-dialog-scrollable")
  q$find(".modal-header")$append(tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal", `aria-label` = w("page_close"), title = w("page_close")))
  q$allTags()
}

cse_server <- function(cfg) function(input, output, session) {
  uploads <- reactiveVal(list())
  upload_dirs <- reactiveVal(character())
  upload_message <- reactiveVal(NULL)
  current_key <- reactiveVal(NULL)
  current_gene <- reactiveVal(NULL)
  last_key <- reactiveVal(NULL)
  species <- reactiveVal(SPECIES[1])
  gene_list <- reactiveVal(NULL)
  list_only <- reactiveVal(FALSE)
  clear_list <- function() { gene_list(NULL); updateTextAreaInput(session, "gene_list", value = "")
    list_only(FALSE); updateCheckboxInput(session, "list_only", value = FALSE) }
  in_view <- function(org) { org <- suppressWarnings(as.integer(org)); length(org) != 1 || is.na(org) || org == species() || !(org %in% SPECIES) }

  current_screen <- reactive({
    k <- current_key(); req(k)
    if (startsWith(k, "u")) uploads()[[k]] else get_screen(CON, as.integer(substring(k, 2)))
  })

  screen_options <- reactive({
    u <- Filter(function(x) in_view(x$meta$ORGANISM_ID), uploads())
    up <- rbindlist(lapply(names(u), function(k)
      screen_choice_rows(as.data.table(u[[k]]$meta)[1], WORDING, prefix = "u", suffix = w("page_source_uploaded"))))
    rbind(up, SCREEN_CHOICES[[.sp(species())]], fill = TRUE)
  })
  gene_options <- reactive(GENE_CHOICES[[.sp(species())]])
  sync_screen_pick <- function() update_search_box(session, "screen_pick", choices = screen_options(),
                                                   selected = if (is.null(current_key())) character() else current_key())
  observe(sync_screen_pick())
  update_search_box(session, "gene_pick", choices = GENE_CHOICES[[1]], selected = character())
  set_species <- function(org) {
    org <- as.integer(org); if (!length(org) || is.na(org) || !(org %in% SPECIES) || identical(org, species())) return(invisible())
    species(org); current_key(NULL); current_gene(NULL); last_key(NULL); clear_list()
    updateRadioButtons(session, "species", selected = .sp(org))
    update_search_box(session, "gene_pick", choices = GENE_CHOICES[[.sp(org)]], selected = character())
    updateActionButton(session, "example", label = .fill(w("page_example"), list(id = cfg$examples[[.sp(org)]])))
    updateActionButton(session, "example_gene", label = example_gene_label(org))
    session$sendCustomMessage("orcs_placeholders", list(
      screen_pick = .fill(w("page_find_screen_hint"), list(n = format(nrow(SCREEN_CHOICES[[.sp(org)]]), big.mark = ","))),
      gene_pick = .fill(w("page_find_gene_hint"), list(n = format(nrow(GENE_CHOICES[[.sp(org)]]), big.mark = ",")))))
  }
  observeEvent(input$species, set_species(input$species), ignoreInit = TRUE)
  example_key <- function() paste0("b", cfg$examples[[.sp(species())]])

  observeEvent(input$screen_pick, if (nzchar(input$screen_pick) && !identical(input$screen_pick, current_key())) current_key(input$screen_pick))
  observeEvent(input$screen_pick_cleared, current_key(NULL))
  observeEvent(input$example, current_key(example_key()))
  observeEvent(input$example_main, current_key(example_key()))
  open_example_gene <- function() { g <- cfg$example_genes[[.sp(species())]]; current_key(NULL); current_gene(g)
    update_search_box(session, "gene_pick", choices = gene_options(), selected = g) }
  observeEvent(input$example_gene, open_example_gene())
  observeEvent(input$example_gene_main, open_example_gene())
  observeEvent(input$gene_pick, current_gene(if (isTRUE(nzchar(input$gene_pick))) input$gene_pick else NULL), ignoreNULL = FALSE)

  link_note <- reactiveVal(NULL)
  link_done <- reactiveVal(FALSE)
  apply_link <- function(query) {
    x <- parse_view_link(CON, query)
    if (!is.na(x$species)) set_species(x$species)
    if (!is.na(x$screen)) current_key(paste0("b", x$screen))
    if (!is.na(x$gene)) { current_gene(x$gene)
      update_search_box(session, "gene_pick", choices = gene_options(), selected = x$gene) }
    n <- link_note_text(x$skipped, WORDING); link_note(if (length(n)) n else NULL)
    link_view(isolate(view_query_now())); link_done(TRUE)
  }
  link_view <- reactiveVal(NULL)
  observe({ q <- view_query_now(); lv <- isolate(link_view())
    if (!is.null(lv) && !identical(q, lv)) { link_note(NULL); link_view(NULL) } })
  observe(apply_link(isolate(session$clientData$url_search)), priority = -10) |> bindEvent(TRUE, once = TRUE)
  output$link_note <- renderUI({ n <- link_note(); req(n); div(class = "alert alert-warning py-2 small", n) })
  view_query_now <- reactive(view_query(species(), current_key(), current_gene()))
  tab_title_now <- reactive(tab_title(if (is.null(current_gene())) NULL else gene_name(current_gene()),
                                      if (is.null(current_key())) NULL else current_screen()$meta$SCREEN_ID, WORDING))
  observe(session$sendCustomMessage("cse_title", list(title = tab_title_now())))
  observe({ q <- view_query_now(); req(link_done()); updateQueryString(q, mode = "replace") })
  ROW_TIP <- DT::JS(sprintf("function (row) { $(row).attr('title', %s); }", jsonlite::toJSON(w("row_open_screen"), auto_unbox = TRUE)))
  copy_link_button <- function(query) tags$button(type = "button", class = "btn btn-link btn-sm p-0 cse-copy-link", icon("link"),
                                                  `data-query` = query,
                                                  `data-done` = w("copy_link_done"), `data-prompt` = w("copy_link_prompt"), w("copy_link"))

  ess_mode <- reactive(if (isFALSE(input$ess_hide)) "show" else "hide")
  ess_ids <- reactive(if (.is_human(current_screen()$meta)) ESS_IDS else character())
  rank_base <- reactive(rank_plot_base(current_screen(), WORDING, essentials = ess_ids(), ess_mode = ess_mode()))
  rank_data <- reactive(rank_plot_mark(rank_base(), WORDING, gene = current_gene(), list_ids = list_ids(), n_names = cfg$list_names))
  screen_stem <- function() { k <- current_key(); req(k)
    paste0(if (startsWith(k, "u")) "uploaded_", "screen_", current_screen()$meta$SCREEN_ID) }
  hidden_tag <- function() if (ess_mode() == "hide" && length(ess_ids())) "_without_common_essentials" else ""
  list_tag <- function() if (length(list_ids())) "_my_genes" else ""
  marked_symbol <- function(pts) { x <- pts[highlight %in% TRUE, symbol]; if (length(x)) x[1] else NULL }
  output$rank_plot_ui <- renderUI({
    r <- rank_data()
    if (!r$available) return(p(class = "text-muted", r$text))
    tagList(plot_download_menu("rank_plot", paste0("crispr_screen_explorer_rank_plot_", screen_stem(), hidden_tag(), list_tag()),
                               gene = marked_symbol(r$points)),
            plotlyOutput("rank_plot", height = "420px"), p(class = "small text-muted mt-2", r$caption))
  })
  output$rank_plot <- renderPlotly({
    r <- rank_data(); req(r$available)
    rank_plotly(r, WORDING, screen_title = screen_title_now())
  })
  session$userData$plotlyShinyEventIDs <- unique(c(session$userData$plotlyShinyEventIDs, "plotly_click-rank", "plotly_click-volcano",
                                                    "plotly_click-fitness"))
  clicked <- function(src) event_data("plotly_click", source = src, priority = "event")
  open_clicked <- function(id) {
    if (length(id) == 1 && id %in% gene_options()$value) {
      current_gene(id)
      update_search_box(session, "gene_pick", choices = gene_options(), selected = id)
    }
  }
  observeEvent(clicked("rank"), open_clicked(clicked("rank")$customdata))

  volcano_base <- reactive(volcano_plot_base(current_screen(), WORDING, essentials = ess_ids(), ess_mode = ess_mode()))
  volcano_data <- reactive(volcano_plot_mark(volcano_base(), WORDING, gene = current_gene(), list_ids = list_ids(), n_names = cfg$list_names))
  output$volcano_plot_ui <- renderUI({
    v <- volcano_data()
    if (!v$available) return(p(class = "text-muted", v$text))
    tagList(plot_download_menu("volcano_plot", paste0("crispr_screen_explorer_volcano_plot_", screen_stem(), hidden_tag(), list_tag()),
                               gene = marked_symbol(v$points)),
            plotlyOutput("volcano_plot", height = "420px"), p(class = "small text-muted mt-2", v$caption))
  })
  output$volcano_plot <- renderPlotly({
    v <- volcano_data(); req(v$available)
    volcano_plotly(v, WORDING, screen_title = screen_title_now())
  })
  observeEvent(clicked("volcano"), open_clicked(clicked("volcano")$customdata))

  depmap_data <- reactive(depmap_plot_data(CON, current_gene(), current_screen(), WORDING, essentials = ESS_IDS))
  output$depmap_plot_ui <- renderUI({
    d <- depmap_data()
    if (!d$available) return(p(class = "text-muted", .sci(d$text, WORDING)))
    tagList(plot_download_menu("depmap_plot", paste0("crispr_screen_explorer_depmap_", d$symbol, "_", screen_stem())),
            if (isTRUE(nzchar(d$this_text))) p(class = "mb-1", d$this_text),
            plotlyOutput("depmap_plot", height = paste0(max(420, 130 + 24 * length(d$lineages)), "px")),
            p(class = "small text-muted mt-2", d$caption))
  })
  output$depmap_plot <- renderPlotly({ d <- depmap_data(); req(d$available); depmap_plotly(d, WORDING, screen_title = screen_title_now()) })
  gene_info_view <- reactive({ g <- current_gene(); req(g); gene_overview(CON, g, WORDING, SETUP_GROUPS) })
  fitness_data <- reactive({ g <- current_gene(); req(g); fitness_gene(CON, g, WORDING, P$fitness, n_human = N_BY_ORG[["9606"]]) })
  output$fitness_ui <- renderUI({
    f <- fitness_data()
    tagList(p(class = "mt-2", .sci(f$text, WORDING)),
            if (isTRUE(f$available)) tagList(plot_download_menu("fitness_plot", paste0("crispr_screen_explorer_fitness_", f$symbol)),
                                              plotlyOutput("fitness_plot", height = paste0(max(320, 170 + 34 * nrow(f$papers)), "px")),
                                              p(class = "small text-muted mt-2", .sci(f$caption, WORDING))))
  })
  output$fitness_plot <- renderPlotly({ f <- fitness_data(); req(f$available); fitness_plotly(f, WORDING) })
  observeEvent(clicked("fitness"), {
    id <- clicked("fitness")$customdata; f <- fitness_data()
    if (length(id) == 1 && isTRUE(f$available) && id %in% as.character(f$points$screen_id)) current_key(paste0("b", id))
  })

  observeEvent(input$upload, {
    wd <- setwd(ROOT); on.exit(setwd(wd), add = TRUE)
    f <- input$upload
    on.exit({ tmp <- normalizePath(tempdir()); d <- f$datapath[startsWith(normalizePath(dirname(f$datapath), mustWork = FALSE), tmp)]
              if (length(d)) unlink(d) }, add = TRUE)
    if (!length(uploads()) && .server_uploads_total() >= cfg$max_server_screens) { upload_message(w("upload_refused_busy")); return() }
    u <- tryCatch(unpack_upload(f$datapath, f$name, cfg$max_mb, cfg$max_screens),
                  error = function(e) list(ok = FALSE, files = character(), reason = "upload_refused_malformed"))
    if (isTRUE(u$ok)) upload_dirs(unique(c(upload_dirs(), dirname(u$files))))
    r <- tryCatch(read_upload(u, CON, CONV, P$app_data$design_agree_share, REL[["orcs_release"]]),
                  error = function(e) list(ok = FALSE, reason = "upload_refused_malformed"))
    discard_upload(u)
    if (!isTRUE(r$ok)) {
      upload_message(.fill(w(r$reason), list(max_mb = cfg$max_mb, max_screens = cfg$max_screens)))
      return()
    }
    same <- as.character(r$notes[key == "upload_note_in_bundle_same", screen_id])
    if (length(same) && length(same) == length(r$screens)) {
      org <- suppressWarnings(as.integer(r$screens[[same[1]]]$meta$ORGANISM_ID))
      if (length(same) > 1) r$notes[key == "upload_note_in_bundle_same" & screen_id %in% same[-1],
                                    text := vapply(screen_id, function(i) .fill(w("upload_note_in_bundle_same_listed"), list(id = i)), "")]
      switched <- isTRUE(org %in% SPECIES) && org != species()
      if (switched) set_species(org)
      upload_message(paste(c(r$notes$text, if (switched) .fill(w("upload_switched_species"), list(species = w(paste0("species_", org))))),
                           collapse = " "))
      current_key(paste0("b", same[1]))
      return()
    }
    if (length(same)) r$notes[key == "upload_note_in_bundle_same", text := vapply(screen_id, function(i) .fill(w("upload_note_in_bundle_same_listed"), list(id = i)), "")]
    r$screens <- r$screens[setdiff(names(r$screens), same)]
    new <- setNames(r$screens, paste0("u", names(r$screens)))
    if (length(union(names(uploads()), names(new))) > cfg$max_session_screens) {
      upload_message(.fill(w("upload_refused_session"), list(max = cfg$max_session_screens)))
      return()
    }
    if (.server_uploads_total() - length(uploads()) + length(union(names(uploads()), names(new))) > cfg$max_server_screens) {
      upload_message(w("upload_refused_busy"))
      return()
    }
    u <- uploads(); u[names(new)] <- new; uploads(u)
    .server_uploads_set(session$token, length(u))
    org <- as.integer(new[[1]]$meta$ORGANISM_ID); switched <- isTRUE(org %in% SPECIES && org != species())
    if (switched) set_species(org)
    upload_message(paste(c(.fill(w("page_upload_done"), list(n = length(new))), r$notes$text,
                           if (switched) .fill(w("upload_switched_species"), list(species = w(paste0("species_", org)))),
                           .upload_species_text(vapply(new, function(x) { o <- suppressWarnings(as.integer(x$meta$ORGANISM_ID)); if (length(o) == 1) o else NA_integer_ }, 0L),
                                                species(), WORDING)), collapse = " "))
    current_key(names(new)[1])
  })
  output$upload_msg <- renderUI({ m <- upload_message(); req(m)
    p(class = "small", .sci(m, WORDING, extra = unlist(lapply(uploads(), function(x) x$meta$ORGANISM_OFFICIAL)))) })
  session$onSessionEnded(function() {
    d <- isolate(upload_dirs()); if (length(d)) unlink(d, recursive = TRUE)
    .server_uploads_set(session$token, 0L)
  })

  observeEvent(input$gene_list_go, gene_list(if (length(gene_list_tokens(input$gene_list, cfg$list_chars))) input$gene_list else NULL))
  observeEvent(input$gene_list_clear, clear_list())
  list_match <- reactive({
    t <- gene_list(); k <- current_key()
    if (is.null(t) || is.null(k)) return(NULL)
    s <- current_screen(); org <- .sp(s$meta$ORGANISM_ID)
    ref <- if (startsWith(k, "b") && org %in% names(GENE_REF)) GENE_REF[[org]] else NULL
    match_gene_list(t, s, ref, cap = cfg$list_cap, max_chars = cfg$list_chars)
  })
  list_ids <- reactive({ m <- list_match(); if (is.null(m)) character(0) else m$ids })
  output$list_panel <- renderUI({
    if (is.null(gene_list())) return(NULL)
    if (is.null(current_key())) return(card(fill = FALSE, card_body(p(class = "mb-0", w("list_no_screen")))))
    m <- list_match(); req(m)
    hid <- if (ess_mode() == "hide") ess_ids() else character()
    tx <- gene_list_text(m, current_screen(), WORDING, hidden_ids = hid)
    accordion(id = "list_fold", open = TRUE,
      accordion_panel(value = "list", title = w("list_heading"),
        p(class = "fw-semibold mb-1", tx$line), lapply(tx$details, function(d) p(class = "small mb-1", d)),
        actionLink("fold_list", label = NULL, class = "cse-fold-arrow", title = w("list_fold_link"), `aria-label` = w("list_fold_link"))))
  })

  fold_box <- function(id, value, title, link_key, ...) accordion(id = id, open = TRUE,
    accordion_panel(value = value, title = title, ...,
      actionLink(paste0("fold_", value), label = NULL, class = "cse-fold-arrow", title = w(link_key), `aria-label` = w(link_key))))
  gene_name <- function(gid) { x <- dbGetQuery(CON, "SELECT symbol FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND identifier_id = ?", params = list(gid))$symbol[1]
    if (.present(x)) x else as.character(gid) }
  gene_screens_block <- function(human) tagList(
    div(class = "d-flex justify-content-end mb-1", gene_screens_download_menu()),
    div(class = "cse-scroll-box", DTOutput("gene_page_screens")),
    p(class = "small text-muted mt-2", if (human) paste(w("gene_screens_source_depmap"), w("gene_screens_source_orcs"), w("gene_screens_source_setup")) else paste(w("gene_screens_source_orcs"), w("gene_screens_source_setup"))))
  kind_label <- function(kind) span(class = paste0("cse-kind cse-kind-", kind), w(paste0("kind_", kind)))
  donut_svg <- function(s, size = 88) {
    pt <- s$parts; key <- paste(paste0(pt$label, " ", format(pt$n, big.mark = ",", trim = TRUE)), collapse = ", ")
    r <- 24; circ <- 2 * pi * r; start <- c(0, cumsum(pt$n))[seq_len(nrow(pt))]
    rings <- if (s$N == 0) sprintf('<circle cx="32" cy="32" r="%d" stroke="%s"/>', r, PLOT_COLOURS[["not_hit"]])
             else paste(vapply(which(pt$n > 0), function(i) sprintf('<circle cx="32" cy="32" r="%d" stroke="%s" stroke-dasharray="%.2f %.2f" stroke-dashoffset="%.2f"/>',
                          r, PLOT_COLOURS[[pt$group[i]]], circ * pt$n[i] / s$N, circ, -circ * start[i] / s$N), ""), collapse = "")
    sprintf('<svg class="cse-donut%s" width="%d" height="%d" viewBox="0 0 64 64" role="img" aria-label="%s"><g transform="rotate(-90 32 32)" fill="none" stroke-width="10">%s</g><text x="32" y="37" text-anchor="middle" font-size="15" font-weight="600" fill="#212529">%s</text></svg>',
            if (size < 88) " cse-donut-small" else "", size, size, htmltools::htmlEscape(paste0(s$line, ": ", key), attribute = TRUE), rings, format(s$N, big.mark = ","))
  }
  gene_summary_ui <- function(gid, symbol, gi, human) {
    s <- gene_summary(CON, gid, gi$n_of_m, WORDING, essentials = ESS_IDS, human = human); pt <- s$parts
    svg <- donut_svg(s)
    notes <- c(gi$notes, if (!human) w("not_human_note"))
    rows <- setup_rows(gi$by_setup, WORDING)
    info <- if (length(notes) || nrow(rows)) popover(tags$button(id = "gene_notes_info", type = "button", class = "cse-info", `aria-label` = w("gene_notes_label"),
                                                   title = w("gene_notes_label"), "i"),
                                       lapply(notes, function(x) p(class = "mb-2", .sci(x, WORDING))), if (nrow(rows)) setup_note_ui(), placement = "right",
                                       options = list(customClass = "cse-pop-wide"))
    div(class = "cse-gene-sum", div(class = "cse-donut-row", HTML(svg),
      div(div(class = "cse-hitline", s$line, info),
          div(class = "cse-sumkey", `aria-hidden` = "true", lapply(seq_len(nrow(pt)), function(i)
            span(tags$i(style = paste0("background: ", PLOT_COLOURS[[pt$group[i]]], ";")), pt$label[i], " ", strong(format(pt$n[i], big.mark = ","))))),
          if (length(s$facts) || human) div(class = "cse-chips", lapply(s$facts, function(f) span(class = paste0("cse-chip", if (identical(f, w("gene_fact_ce_yes"))) " cse-chip-ce"), f)), if (human) codep_chip(gid)))),
      if (nrow(rows)) setup_rows_ui(rows))
  }
  setup_rows_ui <- function(rows) {
    num <- function(n) if (n > 0) format(n, big.mark = ",")
    bar <- function(x, group) if (x > 0) tags$i(style = sprintf("width: max(2px, calc((100%% - 3.2rem) * %.4f)); background: %s;", x, PLOT_COLOURS[[group]]))
    div(class = "cse-setup", role = "list", `aria-label` = w("setup_rows_label"), lapply(seq_len(nrow(rows)), function(i) { r <- rows[i]
      div(class = paste0("cse-setup-row", if (r$N == 0) " cse-setup-none"), role = "listitem", title = r$title, `aria-label` = r$title,
        span(class = "cse-setup-name", r$label), span(class = "cse-setup-line", r$line),
        span(class = "cse-setup-bars", `aria-hidden` = "true", span(num(r$depleted), bar(r$bar_depleted, "depleted")), span(bar(r$bar_enriched, "enriched"), num(r$enriched))),
        span(class = "cse-setup-ng", `aria-hidden` = "true", if (r$not_given > 0) tagList(tags$i(style = paste0("background: ", PLOT_COLOURS[["not_given"]], ";")), num(r$not_given)))) }))
  }
  setup_note_ui <- function() { n <- setup_note(SETUP_GROUPS, WORDING)
    tagList(p(class = "mb-1", n$text), tags$ul(class = "small mb-2 ps-3", lapply(seq_len(nrow(n$groups)), function(i) tags$li(strong(paste0(n$groups$label[i], ":")), n$groups$setups[i]))), p(class = "mb-0", n$mutated)) }
  codep_chip <- function(gid) {
    v <- codep_view(CON, gid, WORDING, depmap = cfg$depmap); if (!v$available) return(NULL)
    side_list <- function(x, head) div(
      div(class = "fw-bold small mb-1", head),
      if (!nrow(x)) p(class = "text-muted small", w("codep_side_empty"))
      else tags$table(class = "table table-sm small w-auto cse-codep",
        tags$tbody(lapply(seq_len(nrow(x)), function(i) tags$tr(
          tags$td(if (x$in_app[i]) tags$a(href = "#", class = "cse-gene-link", `data-gene` = x$partner_id[i], x$symbol[i]) else x$symbol[i]),
          tags$td(class = "text-end", .num(sprintf("%.2f", x$r[i]))))))))
    popover(tags$button(id = "codep_chip", type = "button", class = "cse-chip cse-chip-btn", w("codep_chip"), " \u25be"),
            div(class = "d-flex gap-4", side_list(v$same, w("codep_same")), side_list(v$opposite, w("codep_opposite"))),
            p(class = "small text-muted mb-0", v$caption), placement = "bottom", options = list(customClass = "cse-pop-wide"))
  }
  gene_page_ui <- function() {
    gid <- current_gene(); gi <- gene_info_view(); human <- species() == 9606L
    g <- dbGetQuery(CON, "SELECT symbol, aliases, organism_id FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND identifier_id = ?", params = list(gid))
    g$symbol[1] <- gene_name(gid)
    al <- if (nrow(g) && .present(g$aliases[1])) .fill(w("gene_card_aliases"), list(aliases = paste(strsplit(g$aliases[1], "|", fixed = TRUE)[[1]], collapse = ", "))) else w("gene_card_no_aliases")
    title <- tagList(kind_label("gene"), span(class = "cse-gene-symbol", g$symbol[1]),
                     span(class = "cse-gene-sub", paste0(" \u00b7 ", .fill(w("gene_card_entrez"), list(id = gid)), " \u00b7 ", al)))
    tagList(
      uiOutput("path_bar"),
      fold_box("gene_card_fold", "gene_card", title, "gene_card_fold_link",
        div(class = "small cse-copy-float", copy_link_button(view_query_now())),
        gene_summary_ui(gid, g$symbol[1], gi, human)),
      fold_box("gene_screens_fold", "gene_screens", .fill(w("gene_screens_heading"), list(symbol = g$symbol[1])), "gene_screens_fold_link",
        gene_screens_block(human)),
      if (human) fold_box("fitness_fold", "fitness", .fill(w("fitness_heading"), list(symbol = g$symbol[1])), "fitness_fold_link", uiOutput("fitness_ui")),
      if (human) fold_box("depmap_fold", "gene_depmap", .fill(w("gene_depmap_heading"), list(symbol = g$symbol[1])), "gene_depmap_fold_link",
                          uiOutput("gene_depmap_ui")),
      uiOutput("list_panel"))
  }
  gene_depmap_data <- reactive({ g <- current_gene(); req(g); depmap_plot_data(CON, g, NULL, WORDING, essentials = ESS_IDS) })
  output$gene_depmap_ui <- renderUI({
    d <- gene_depmap_data()
    if (!d$available) return(p(class = "text-muted", .sci(d$text, WORDING)))
    tagList(plot_download_menu("gene_depmap_plot", paste0("crispr_screen_explorer_depmap_", d$symbol)),
            plotlyOutput("gene_depmap_plot", height = paste0(max(420, 130 + 24 * length(d$lineages)), "px")),
            p(class = "small text-muted mt-2", d$caption))
  })
  output$gene_depmap_plot <- renderPlotly({ d <- gene_depmap_data(); req(d$available); depmap_plotly(d, WORDING) })
  observeEvent(input$fold_gene_depmap, accordion_panel_close("depmap_fold", "gene_depmap"))
  observeEvent(input$gene_link, { g <- input$gene_link; req(isTRUE(nzchar(g))); current_key(NULL); current_gene(g)
    update_search_box(session, "gene_pick", choices = gene_options(), selected = g) })
  gene_page_full <- reactive(gene_screen_table(gene_info_view()$screens, WORDING, human = species() == 9606L))
  gene_page_table <- reactive(gene_page_full())
  output$gene_page_screens <- renderDT(datatable(gene_page_table(), rownames = FALSE, filter = "top", selection = "single", class = "compact hover cse-click-rows",
                                                 options = list(pageLength = 10, scrollX = TRUE, columnDefs = DT_LEFT, rowCallback = ROW_TIP)), server = TRUE)
  observeEvent(input$gene_page_screens_rows_selected, {
    i <- input$gene_page_screens_rows_selected; ids <- gene_info_view()$screens$screen_id
    if (length(i) == 1 && i <= length(ids)) current_key(paste0("b", ids[i]))
  })
  gene_screens_rows <- reactive({ t <- gene_page_table(); r <- input$gene_page_screens_rows_all
    filtered <- any(nzchar(c(input$gene_page_screens_search, unlist(input$gene_page_screens_search_columns))))
    if (is.null(r)) { if (filtered) t[0] else t } else t[r[r >= 1L & r <= nrow(t)]] })
  gene_screens_name <- reactive({ sym <- gene_name(current_gene())
    paste0("crispr_screen_explorer_", gsub("[^A-Za-z0-9._-]", "_", sym), "_screens", if (nrow(gene_screens_rows()) < nrow(gene_page_full())) "_filtered", ".csv") })
  gene_screens_export <- reactive({ x <- copy(gene_screens_rows())
    for (col in names(x)) { v <- as.character(x[[col]]); set(x, j = col, value = v); set(x, which(v == ""), col, NA_character_) }
    x })
  output$download_gene_screens <- downloadHandler(filename = function() gene_screens_name(),
                                                  content = function(file) fwrite(gene_screens_export(), file, bom = TRUE))
  output$download_gene_screens_xlsx <- downloadHandler(filename = function() sub("[.]csv$", ".xlsx", gene_screens_name()),
                                                       content = function(file) writexl::write_xlsx(gene_screens_export(), file))
  observeEvent(input$fold_gene_card, accordion_panel_close("gene_card_fold", "gene_card"))
  observeEvent(input$fold_gene_screens, accordion_panel_close("gene_screens_fold", "gene_screens"))
  observeEvent(input$fold_fitness, accordion_panel_close("fitness_fold", "fitness"))

  output$main <- renderUI({
    if (is.null(current_key()) && !is.null(current_gene())) return(gene_page_ui())
    if (is.null(current_key())) {
      return(tagList(card(fill = FALSE, card_body(p(w("page_hint")),
                            div(class = "d-flex flex-wrap gap-2",
                              actionButton("example_gene_main", example_gene_label(species()), class = "cse-btn-gene"),
                              actionButton("example_main", .fill(w("page_example"), list(id = cfg$examples[[.sp(species())]])), class = "cse-btn-screen")))),
                     uiOutput("list_panel"), uiOutput("gene_panel")))
    }
    s <- current_screen(); m <- s$meta
    dt <- direction_text(s, CON, WORDING, REFS)
    tagList(
      uiOutput("path_bar"),
      uiOutput("gene_panel"),
      accordion(id = "summary_fold", open = TRUE,
        accordion_panel(value = "summary",
          title = tagList(kind_label("screen"),
                          paste(c(w("page_summary_heading"), m$AUTHOR, m$SCREEN_ID, if (startsWith(current_key(), "u")) w("page_source_uploaded")),
                                collapse = " · ")),
          div(class = "text-end small", copy_link_button(view_query(species(), current_key(), NULL)),
              if (startsWith(current_key(), "u")) div(class = "text-muted", w("copy_link_upload"))),
          tableOutput("summary"),
          div(class = "cse-meaning", h6(class = "fw-bold mt-3", w("page_direction_heading")),
              p(strong(paste0(dt$label_depleted, ":")), dt$meaning_depleted), p(strong(paste0(dt$label_enriched, ":")), dt$meaning_enriched),
              p(dt$source), if (!is.na(dt$comparison)) p(dt$comparison), if (!is.na(dt$design_note)) p(class = "text-warning", dt$design_note)),
          actionLink("fold_summary", label = NULL, class = "cse-fold-arrow",
                     title = w("summary_fold_link"), `aria-label` = w("summary_fold_link")))),
      uiOutput("list_panel"),
      accordion(id = "plots_fold", open = TRUE,
        accordion_panel(value = "plots", title = w("page_plots_heading"),
          navset_tab(id = "plot_tabs", selected = isolate(input$plot_tabs),
            nav_panel(w("plot_rank_tab"), uiOutput("rank_plot_ui"), value = "rank"),
            nav_panel(w("plot_volcano_tab"), uiOutput("volcano_plot_ui"), value = "volcano"),
            if (species() == 9606L && .is_human(m)) nav_panel(w("plot_depmap_tab"), uiOutput("depmap_plot_ui"), value = "depmap")),
          actionLink("fold_plots", label = NULL, class = "cse-fold-arrow", title = w("plots_fold_link"), `aria-label` = w("plots_fold_link")))),
      card(fill = FALSE,
           card_header(class = "d-flex justify-content-between align-items-center", w("page_genes_heading"),
                       table_download_menu()),
           card_body(uiOutput("table_note"), uiOutput("list_only_ui"), DTOutput("gene_table")))
    )
  })
  observeEvent(input$fold_summary, accordion_panel_close("summary_fold", "summary"))
  observeEvent(input$fold_plots, accordion_panel_close("plots_fold", "plots"))
  observeEvent(input$fold_list, accordion_panel_close("list_fold", "list"))
  paper_screens <- function(m) {
    up <- vapply(uploads(), function(u) if (.present(m$SOURCE_ID) && identical(as.character(u$meta$SOURCE_ID), as.character(m$SOURCE_ID))) as.character(u$meta$SCREEN_ID) else NA_character_, "")
    length(unique(c(as.character(SCREEN_SOURCES[SOURCE_ID == as.character(m$SOURCE_ID), SCREEN_ID]), up[!is.na(up)])))
  }
  output$summary <- renderTable({
    m <- current_screen()$meta
    sm <- screen_summary(current_screen(), WORDING, effect_models = DM_EFFECT_MODELS, orcs_url = ORCS_URL, paper_screens = paper_screens(m))
    nm <- c(vapply(SPECIES, function(o) w(paste0("species_", o)), ""), if (.present(m$ORGANISM_OFFICIAL)) m$ORGANISM_OFFICIAL)
    sm[, value := ifelse(is.na(url), .em_names(htmltools::htmlEscape(value), nm),
                         sprintf('<a href="%s" target="_blank" rel="noopener noreferrer">%s</a>', htmltools::htmlEscape(url, TRUE), htmltools::htmlEscape(value)))]
    sm[, .(field = htmltools::htmlEscape(field), value)]
  }, colnames = FALSE, striped = TRUE, spacing = "s", width = "100%", sanitize.text.function = function(x) x)

  browse_rows <- reactive({
    u <- Filter(function(x) in_view(x$meta$ORGANISM_ID), uploads())
    up <- rbindlist(lapply(names(u), function(k) screen_browse_table(as.data.table(u[[k]]$meta)[1], WORDING, prefix = "u")))
    b <- rbind(up, screen_browse_table(BROWSE_SCREENS[ORGANISM_ID == species()], WORDING))
    if (all(b[[w("col_species")]] %in% vapply(SPECIES, function(o) w(paste0("species_", o)), ""))) b[, (w("col_species")) := NULL]
    b
  })
  observeEvent(input$browse_screens, showModal(cse_window(
    title = .fill(w("browse_heading"), list(n = format(nrow(browse_rows()), big.mark = ","))), size = "xl",
    DTOutput("browse_table"))))
  output$browse_table <- renderDT(datatable(browse_rows()[, !"value"], rownames = FALSE, filter = "top", selection = "single",
                                            class = "compact hover cse-click-rows", options = list(pageLength = 15, scrollX = TRUE, columnDefs = DT_LEFT, rowCallback = ROW_TIP)),
                                  server = TRUE, funcFilter = loose_dt_filter)
  observeEvent(input$browse_table_rows_selected, {
    i <- input$browse_table_rows_selected; b <- browse_rows()
    if (length(i) == 1 && i <= nrow(b)) { current_key(b$value[i]); removeModal() }
  })
  table_rows <- reactive(gene_table(current_screen(), WORDING, essentials = ess_ids(), hide = ess_mode() == "hide", list_ids = list_ids()))
  output$list_only_ui <- renderUI(if (length(list_ids())) checkboxInput("list_only", w("list_only"), value = isolate(list_only())))
  observeEvent(input$list_only, list_only(isTRUE(input$list_only)))
  list_only_on <- reactive(length(list_ids()) > 0 && list_only())
  output$table_note <- renderUI({
    if (species() != 9606L) return(NULL)
    if (!.is_human(current_screen()$meta)) return(p(class = "small text-muted", .sci(w("ess_not_human"), WORDING)))
    n <- nrow(current_screen()$genes) - nrow(table_rows())
    if (n > 0) p(class = "small text-muted", .fill(w("table_hidden_note"), list(h = n)))
  })
  table_data <- reactive({
    g <- copy(table_rows())
    if ("in_list" %in% names(g)) {
      if (list_only_on()) g <- g[in_list == TRUE]
      g[, in_list := fifelse(in_list, w("value_yes"), "")]
      setnames(g, "in_list", w("col_in_list"))
    }
    if ("common_essential" %in% names(g)) {
      g[, common_essential := fifelse(common_essential, w("value_yes"), "")]
      setnames(g, "common_essential", w("col_common_essential"))
    }
    if (any(g$n_rows_gene > 1)) setnames(g, "n_rows_gene", w("col_rows")) else g[, n_rows_gene := NULL]
    g[, row_in_screen := NULL][, hit := .hit_text(hit, w)]
    g[, rows_disagree_hit := fifelse(rows_disagree_hit, w("note_rows_disagree_hit"), "")]
    setnames(g, c("symbol", "identifier_id", "hit", "direction_label", "rows_disagree_hit"), vapply(c("col_gene", "col_entrez", "col_hit", "col_direction", "col_note"), w, ""))
    if (!any(current_screen()$genes$rows_disagree_hit %in% TRUE)) g[, (w("col_note")) := NULL]
    g[]
  })
  download_name <- reactive(paste0("crispr_screen_explorer_", screen_stem(), "_genes", hidden_tag(), if (list_only_on()) "_my_genes", ".csv"))
  export_data <- reactive({
    x <- copy(table_data())
    for (col in names(x)[vapply(x, is.character, logical(1))]) set(x, which(x[[col]] == ""), col, NA_character_)
    x
  })
  output$download_genes <- downloadHandler(filename = function() download_name(),
                                           content = function(file) fwrite(export_data(), file, bom = TRUE))
  xlsx_name <- reactive(sub("[.]csv$", ".xlsx", download_name()))
  output$download_genes_xlsx <- downloadHandler(filename = function() xlsx_name(),
                                                content = function(file) writexl::write_xlsx(export_data(), file))
  output$gene_table <- renderDT(datatable(table_data(), rownames = FALSE, filter = "top", class = "compact hover",
                                          options = list(pageLength = 25, scrollX = TRUE, columnDefs = DT_LEFT)), server = TRUE)

  screen_path_text <- function(key, meta, word = TRUE) {
    id <- if (startsWith(key, "u")) .fill(w("path_screen_upload"), list(id = meta$SCREEN_ID))
          else if (word) .fill(w("path_screen"), list(id = meta$SCREEN_ID)) else as.character(meta$SCREEN_ID)
    paste(c(id, if (.present(meta$AUTHOR)) meta$AUTHOR), collapse = " \u00b7 ")
  }
  key_meta <- function(key) if (startsWith(key, "u")) uploads()[[key]]$meta
    else dbGetQuery(CON, "SELECT SCREEN_ID, AUTHOR FROM screens WHERE SCREEN_ID = ?", params = list(as.integer(substring(key, 2))))
  screen_title_now <- reactive({ k <- current_key(); req(k); screen_path_text(k, current_screen()$meta) })
  key_held <- function(key) !is.null(key) && (startsWith(key, "b") || key %in% names(uploads()))
  to_gene_page <- function() { last_key(current_key()); current_key(NULL) }
  output$path_bar <- renderUI({
    g <- current_gene(); k <- current_key()
    if (is.null(g) && is.null(k)) return(NULL)
    gene_part <- if (!is.null(g)) {
      if (is.null(k)) span(class = "cse-path-gene", gene_name(g))
      else actionLink("path_gene", gene_name(g), class = "cse-path-gene", title = .fill(w("path_gene_title"), list(symbol = gene_name(g))))
    }
    if (!is.null(k)) {
      scr <- screen_path_text(k, current_screen()$meta)
      return(tags$nav(class = "cse-path", `aria-label` = w("path_label"),
                      gene_part, if (!is.null(gene_part)) span(class = "cse-path-sep", `aria-hidden` = "true", "\u203a"),
                      span(class = "cse-path-screen", `aria-current` = "page", scr)))
    }
    lk <- last_key()
    tags$nav(class = "cse-path", `aria-label` = w("path_label"), gene_part,
             if (key_held(lk)) actionLink("path_last_screen", .fill(w("path_last_screen"), list(screen = screen_path_text(lk, key_meta(lk), word = FALSE))), class = "cse-path-last"))
  })
  observeEvent(input$path_gene, to_gene_page())
  observeEvent(input$home_link, {
    current_key(NULL); current_gene(NULL); last_key(NULL)
    update_search_box(session, "gene_pick", choices = gene_options(), selected = character())
  })
  observeEvent(input$path_last_screen, { lk <- last_key(); if (key_held(lk)) current_key(lk) })
  output$gene_panel <- renderUI({
    gid <- current_gene(); if (is.null(gid)) return(NULL)
    gi <- gene_info_view()
    has_screen <- !is.null(current_key())
    here <- if (has_screen) gene_in_screen(current_screen(), gid) else data.table()
    hits_only <- has_screen && identical(current_screen()$meta$view_kind, "hits_only")
    sym <- dbGetQuery(CON, "SELECT symbol FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND identifier_id = ?", params = list(gid))$symbol
    nm <- gi$n_of_m; x <- if (nm$M > 0) 100 * nm$N / nm$M else 0
    line <- .fill(w("gene_hits_line"), list(N = nm$N, M = nm$M, pct = if (x > 0 && x < 1) "<1" else as.character(round(x))))
    scr <- if (has_screen) { k <- current_key(); .fill(w(if (startsWith(k, "u")) "path_screen_upload" else "path_screen"), list(id = current_screen()$meta$SCREEN_ID)) } else ""
    accordion(id = "gene_fold", open = TRUE,
      accordion_panel(value = "gene", title = tagList(kind_label("gene"), .fill(w("page_gene_heading_screen"), list(symbol = gene_name(gid), id = gid, screen = scr))),
        div(class = "small cse-copy-float", copy_link_button(view_query_now())),
        div(class = "cse-gene-cols",
          div(class = "cse-gene-here-col",
            if (has_screen) {
              if (nrow(here)) tagList(uiOutput("gene_here"), uiOutput("gene_rank"))
              else if (!.click_species(current_screen()$meta)) p(w("page_gene_not_human"))
              else if (hits_only) p(w("page_gene_not_listed_hits_only"))
              else p(.not_tested_text(current_screen(), sym, gid, WORDING))
            }),
          div(class = "cse-gene-across-col",
            div(class = "cse-donut-row cse-donut-row-small",
                HTML(donut_svg(gene_summary(CON, gid, nm, WORDING, essentials = ESS_IDS, human = species() == 9606L), size = 48)),
                div(class = "cse-here-line", paste0(line, ". "),
                    actionLink("open_gene_page", .fill(w("open_gene_page"), list(symbol = gene_name(gid)))))))),
        actionLink("fold_gene", label = NULL, class = "cse-fold-arrow",
                   title = w("gene_fold_link"), `aria-label` = w("gene_fold_link"))))
  })
  observeEvent(input$fold_gene, accordion_panel_close("gene_fold", "gene"))
  observeEvent(input$open_gene_page, to_gene_page())
  output$gene_here <- renderUI({
    h <- gene_in_screen(current_screen(), current_gene()); req(nrow(h))
    sc <- current_screen()$scores[order(score)]; nms <- .score_names(sc)
    lapply(seq_len(nrow(h)), function(i) {
      grp <- if (!isTRUE(h$hit[i])) "not_hit" else if (h$direction[i] %in% -1L) "depleted" else if (h$direction[i] %in% 1L) "enriched" else "not_given"
      val <- if (isTRUE(h$hit[i])) paste0(w("value_yes"), ", ", direction_label(TRUE, h$direction[i], WORDING)) else .hit_text(h$hit[i], w)
      col <- if (grp == "not_hit") "#6c757d" else PLOT_COLOURS[[grp]]
      div(class = "cse-chips",
        span(class = "cse-chip", style = paste0("border-color: ", col, "; color: ", col, "; font-weight: 600;"), .fill(w("gene_here_hit"), list(value = val))),
        lapply(seq_along(nms), function(j) { col_j <- paste0("score_", sc$score[j]); v <- h[[col_j]][i]
          txt <- if (is.na(v)) w("depmap_prob_missing")
                 else if (sc$score_type[j] %in% RANK_POSITION_TYPES)
                   rank_position_text(v, current_screen()$genes[[col_j]], identical(current_screen()$meta$view_kind, "hits_only"))
                 else format(v, digits = 4, drop0trailing = TRUE)
          span(class = "cse-chip", paste(nms[j], txt)) }))
    })
  })
  output$gene_rank <- renderUI({
    g <- current_gene(); req(g, current_key())
    v <- gene_rank_view(current_screen(), rank_base(), g, gene_name(g), WORDING)
    if (!length(v$lines) && is.null(v$text)) return(NULL)
    div(class = "cse-rank",
        lapply(seq_along(v$chips), function(i) tagList(div(class = "cse-chips cse-rank-chips", span(class = "cse-chip", v$chips[i])),
                                                       div(class = "cse-rank-line", v$lines[i]))),
        if (!is.null(v$note)) p(class = "small text-muted mb-1", v$note),
        if (length(v$lines) && isTRUE(v$in_plot)) actionLink("show_rank_plot", w("gene_rank_see_plot"), class = "small"),
        if (!is.null(v$text)) p(class = "text-muted small mb-0", v$text))
  })
  observeEvent(input$show_rank_plot, {
    accordion_panel_open("plots_fold", "plots"); nav_select("plot_tabs", "rank")
    session$sendCustomMessage("cse_scroll", list(id = "plots_fold"))
  })
  observeEvent(input$about, showModal(cse_window(
    title = w("page_about"), size = "l",
    about_content(WORDING, release = REL[["orcs_release"]], n_screens = N_BY_ORG, depmap = cfg$depmap,
                  app_params = P$app, allow_upload = cfg$allow_upload, built = REL[["built"]]))))
  observeEvent(input$cite, showModal(cse_window(
    title = w("page_cite"), size = "l",
    cite_content(WORDING, software_citations(wording = WORDING), app_cite = APP_CITE))))

  invisible(list(last_key, tab_title_now, gene_depmap_data, gene_page_table, gene_screens_rows, gene_screens_name, species, link_note, link_done, apply_link, view_query_now, browse_rows, gene_list, list_match, list_ids, current_screen, current_key, current_gene, uploads, upload_dirs, upload_message, screen_options, gene_info_view, rank_data, volcano_data, depmap_data, fitness_data, table_data, download_name, xlsx_name))
}

shinyApp(cse_ui(CFG), cse_server(CFG))
