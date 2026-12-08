# app/R/upload.R: part of CRISPR Screen Explorer (GPL-3.0-or-later; see LICENSE and README.md).
UPLOAD_MAX_ENTRIES <- 20L
.upload_d031 <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      ad <- yaml::read_yaml("config/params.yaml")$app_data
      cache <<- list(control_patterns = load_control_patterns(ad$control_patterns), fixes = load_gene_id_fixes(ad$gene_id_fixes))
    }
    cache
  }
})

.refuse <- function(reason, dir = NULL) {
  if (!is.null(dir)) unlink(dir, recursive = TRUE)
  list(ok = FALSE, files = character(), types = character(), names = character(), reason = reason)
}

.unzip_capped <- function(zipfile, entry, dest, max_bytes, chunk = 1048576L) {
  con <- NULL; out <- NULL
  res <- tryCatch({
    con <- unz(zipfile, entry, open = "rb"); out <- file(dest, open = "wb")
    total <- 0; over <- FALSE
    repeat {
      b <- readBin(con, "raw", n = chunk)
      if (!length(b)) break
      total <- total + length(b)
      if (total > max_bytes) { over <- TRUE; break }
      writeBin(b, out)
    }
    !over
  }, error = function(e) NA, finally = { if (!is.null(con)) close(con); if (!is.null(out)) close(out) })
  if (!isTRUE(res)) unlink(dest)
  res
}

unpack_upload <- function(paths, names, max_mb, max_screens = Inf) {
  max_bytes <- max_mb * 1024^2
  ext <- tolower(tools::file_ext(names))
  if (!length(paths) || any(!ext %in% c("zip", "txt")) || (any(ext == "zip") && length(paths) > 1))
    return(.refuse("upload_refused_other_files"))
  dir <- tempfile("upload_", tmpdir = tempdir())
  dir.create(dir)

  if (ext[1] == "zip") {
    lst <- tryCatch(utils::unzip(paths[1], list = TRUE), error = function(e) NULL)
    if (is.null(lst) || !nrow(lst)) return(.refuse("upload_refused_not_orcs", dir))
    if (any(grepl("[/\\\\]|\\.\\.", lst$Name)) || anyDuplicated(lst$Name)) return(.refuse("upload_refused_paths", dir))
    if (nrow(lst) > UPLOAD_MAX_ENTRIES || any(tolower(tools::file_ext(lst$Name)) != "txt"))
      return(.refuse("upload_refused_other_files", dir))
    if (sum(as.numeric(lst$Length)) > max_bytes) return(.refuse("upload_refused_size", dir))
    files <- file.path(dir, sprintf("%02d.txt", seq_len(nrow(lst))))
    left <- max_bytes
    for (i in seq_along(files)) {
      r <- .unzip_capped(paths[1], lst$Name[i], files[i], left)
      if (is.na(r)) return(.refuse("upload_refused_not_orcs", dir))
      if (!r) return(.refuse("upload_refused_size", dir))
      left <- left - file.size(files[i])
    }
    orig <- lst$Name
  } else {
    if (length(paths) > UPLOAD_MAX_ENTRIES) return(.refuse("upload_refused_other_files", dir))
    if (sum(as.numeric(file.size(paths))) > max_bytes) return(.refuse("upload_refused_size", dir))
    files <- file.path(dir, sprintf("%02d.txt", seq_along(paths)))
    if (!all(file.copy(paths, files))) return(.refuse("upload_refused_not_orcs", dir))
    orig <- basename(names)
  }
  if (sum(as.numeric(file.size(files))) > max_bytes) return(.refuse("upload_refused_size", dir))
  if (!all(normalizePath(dirname(files)) == normalizePath(dir))) return(.refuse("upload_refused_paths", dir))

  types <- vapply(files, function(f) tryCatch(orcs_file_type(f), error = function(e) NA_character_), "", USE.NAMES = FALSE)
  if (anyNA(types)) return(.refuse("upload_refused_not_orcs", dir))
  if (sum(types == "index") != 1) return(.refuse("upload_refused_index", dir))
  if (!any(types %in% c("screen", "matrix"))) return(.refuse("upload_refused_no_data", dir))
  n_matrix_screens <- sum(vapply(files[types == "matrix"], function(f)
    sum(grepl("^[0-9]+-HIT$", strsplit(readLines(f, n = 1L, warn = FALSE), "\t", fixed = TRUE)[[1]], ignore.case = TRUE)), 0L))
  if (n_matrix_screens > max_screens) return(.refuse("upload_refused_screens", dir))
  list(ok = TRUE, files = files, types = types, names = orig, reason = NA_character_)
}

GENE_VALUE_COLS <- c("identifier_id", "identifier_type", "symbol", "aliases", paste0("score_", 1:5), "hit")

.upload_direction <- function(scr, conv) {
  add_direction_source_lenient(classify_screens(scr), scr, conv)
}

.same_rows <- function(a, b) {
  o <- function(x) as.data.frame(setorderv(copy(x[, ..GENE_VALUE_COLS]), c("identifier_id", "score_1", "score_2"), na.last = TRUE))
  nrow(a) == nrow(b) && isTRUE(all.equal(o(a), o(b), check.attributes = FALSE))
}

read_upload <- function(unpacked, con, conv, agree_share, bundle_release) {
  if (!isTRUE(unpacked$ok)) return(.read_refused(unpacked$reason))
  res <- tryCatch(.read_upload(unpacked, con, conv, agree_share, bundle_release),
                  error = function(e) .read_refused("upload_refused_malformed", conditionMessage(e)))
  if (!res$ok) discard_upload(unpacked)
  res
}

.read_refused <- function(reason, detail = character()) {
  list(ok = FALSE, reason = reason, screens = list(),
       notes = as.data.table(list(screen_id = integer(), key = character(), text = character())), problems = detail)
}

.read_upload <- function(unpacked, con, conv, agree_share, bundle_release) {
  out <- list(ok = FALSE, reason = NA_character_, screens = list(),
              notes = as.data.table(list(screen_id = integer(), key = character(), text = character())), problems = character())
  wording <- load_wording()
  w <- function(k) wording[wording$key == k, text]
  note <- function(sid, key, vals) {
    txt <- w(key); for (k in names(vals)) txt <- gsub(paste0("{", k, "}"), vals[[k]], txt, fixed = TRUE)
    out$notes <<- rbind(out$notes, as.data.table(list(screen_id = as.integer(sid), key = key, text = txt)))
  }

  idx <- read_orcs_index(unpacked$files[unpacked$types == "index"])
  data_files <- unpacked$files[unpacked$types %in% c("screen", "matrix")]
  parts <- lapply(data_files, function(f) if (orcs_file_type(f) == "screen") read_orcs_screen(f) else read_orcs_matrix(f))
  genes <- rbindlist(lapply(parts, `[[`, "genes"))
  ids <- sort(unique(genes$screen_id))
  if (!length(ids) || !all(ids %in% idx$SCREEN_ID) || anyDuplicated(idx$SCREEN_ID)) return(.read_refused("upload_refused_index"))
  by_screen <- split(genes, by = "screen_id", keep.by = TRUE)
  out$problems <- unlist(c(lapply(parts, `[[`, "problems"), check_against_index(genes, idx)))

  rel <- regmatches(unpacked$names, regexpr("[0-9]+\\.[0-9]+\\.[0-9]+", unpacked$names))
  file_release <- if (length(rel)) rel[1] else NA_character_
  bundled <- dbGetQuery(con, "SELECT SCREEN_ID, CELL_LINE, depmap_match, depmap_model_id, ORGANISM_ID FROM screens")
  hum <- as.data.table(bundled)[ORGANISM_ID == 9606L]
  setDT(bundled)

  for (sid in ids) {
    scr <- idx[SCREEN_ID == sid]
    one <- .upload_direction(scr, conv)
    g <- by_screen[[as.character(sid)]]
    id_before <- copy(g$identifier_id)
    fx <- apply_gene_id_fixes(g, .upload_d031()$fixes)
    moved <- which(id_before != g$identifier_id)
    if (length(moved)) {
      al <- dbGetQuery(con, sprintf("SELECT identifier_id, aliases FROM gene_info WHERE identifier_type = 'ENTREZ_GENE' AND identifier_id IN (%s)",
                                    paste0("'", unique(g$identifier_id[moved]), "'", collapse = ",")))
      hit <- match(g$identifier_id[moved], al$identifier_id)
      set(g, moved[!is.na(hit)], "aliases", al$aliases[hit[!is.na(hit)]])
    }
    ctl_kind <- control_kind(g$identifier_type, g$identifier_id, g$symbol, .upload_d031()$control_patterns)
    ctl <- !is.na(ctl_kind)
    g[, direction := hit_direction(g, one)]
    ex <- screen_extras(g, one, agree_share, ctl)
    ex[, design_score_disagrees := as.integer(design_score_disagrees)]

    dm <- hum[CELL_LINE == scr$CELL_LINE][1]
    if (!identical(as.integer(scr$ORGANISM_ID), 9606L)) {
      dm_match <- "not matched"; dm_model <- NA_character_
      note(sid, "upload_note_no_depmap", list(id = sid, reason = w("upload_no_depmap_organism")))
    } else if (!is.na(dm$depmap_match)) {
      dm_match <- dm$depmap_match; dm_model <- dm$depmap_model_id
    } else {
      dm_match <- "not matched"; dm_model <- NA_character_
      note(sid, "upload_note_no_depmap", list(id = sid, reason = w("upload_no_depmap_cell_line")))
    }
    if (is.na(VIEW_KIND[scr$SIGNIFICANCE_INDICATOR])) stop("unknown SIGNIFICANCE_INDICATOR: ", scr$SIGNIFICANCE_INDICATOR)
    meta <- cbind(scr, one[, !"SCREEN_ID"], ex, data.table(depmap_match = dm_match, depmap_model_id = dm_model,
                                                          view_kind = unname(VIEW_KIND[scr$SIGNIFICANCE_INDICATOR])))
    scores <- score_labels(scr)[, .(score, score_type)]
    gg <- g[, c(GENE_VALUE_COLS, "direction"), with = FALSE]
    gg[, `:=`(row_in_screen = seq_len(.N), gene_key = NA_integer_)]
    setcolorder(gg, c("row_in_screen", "gene_key", GENE_VALUE_COLS[1:4], paste0("score_", 1:5), "hit", "direction"))
    controls <- gg[ctl][, control_kind := ctl_kind[ctl]]; gg <- gg[!ctl]
    gg[, `:=`(n_rows_gene = .N, rows_disagree_hit = uniqueN(hit) > 1), by = identifier_id]
    out$screens[[as.character(sid)]] <- list(meta = meta, scores = scores, genes = gg[], controls = controls[],
                                             id_fixes = fx[order(symbol)])

    if (sid %in% bundled$SCREEN_ID) {
      b <- get_screen(con, sid)
      bundle_idx_cols <- setdiff(names(b$meta), c(setdiff(names(one), "SCREEN_ID"), names(ex), "depmap_match", "depmap_model_id", "view_kind"))
      same <- setequal(names(scr), bundle_idx_cols) && .same_rows(gg, b$genes) && .same_rows(controls, b$controls) &&
        isTRUE(all.equal(as.data.frame(scr), as.data.frame(b$meta[, names(scr), with = FALSE]), check.attributes = FALSE))
      note(sid, if (same) "upload_note_in_bundle_same" else "upload_note_in_bundle_differs", list(id = sid))
    }
  }
  if (!is.na(file_release) && file_release != bundle_release)
    note(NA_integer_, "upload_note_release", list(file_release = file_release, release = bundle_release))
  out$ok <- TRUE
  out
}

discard_upload <- function(unpacked) {
  if (length(unpacked$files)) unlink(unique(dirname(unpacked$files)), recursive = TRUE)
  invisible(NULL)
}
