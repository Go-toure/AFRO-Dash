# ==============================================================================
# exec_review_module.R -- "Executive Review" page of the WHO AFRO SIA Dashboard     Author: Gorgui Ba Toure
#
# An interactive view of the SIA executive review, recomputed inside the app from the dashboard inputs (nothing is read outside this folder).
#
#   Filters (apply to every tab):  period, country, campaign type (NID / sNID), vaccine.
#   Tabs:   [Overview - switched off, ER_SHOW_OVERVIEW] (KPI cards, Africa map, ranking, standards, key messages)
#           Standards by round | Campaign geography | Pending admin data | Virus detections | Country profile
#   Drill-down:  click a country on the map or in a chart -> Country profile; click a round (chart or table) -> round detail with its standards, the provinces
#                that did not take part and the districts still pending; click a virus bar -> the provincial timeline of that country.
#
# The computation is the review script itself, copied byte for byte into this folder as sia_review_engine.R (python tools/sync_to_dash.py of the agent
# repository keeps the copy identical) and run in its data-only mode:   run_sia_review(only = "data")   (no file written, no chart drawn).
# It reads input/AFRO_admin_data.rds, AFRO_LQAS_data_c.rds, Scope.rds, AFRO_IM_data.rds, AFRO_polio_viruses.csv and the *_simplified.rds shapefiles. The first
# visit of the page computes it (about 20 seconds); the result is kept for every user of the app until the data files change.
#
# Usage in app.R:  source("exec_review_module.R")   UI: er_ui("er")   server: er_server("er")      Needs: shiny, DT, plotly, dplyr, sf
# ==============================================================================

ER_ENGINE_FILE <- "sia_review_engine.R"
ER_INPUTS <- c("AFRO_admin_data.rds", "AFRO_LQAS_data_c.rds", "AFRO_LQAS_combined.rds", "Scope.rds", "AFRO_IM_data.rds", "AFRO_polio_viruses.csv")
# Precomputed result of the default period, built when the data is refreshed (Rscript tools/build_exec_review_cache.R). The app loads it in a fraction of a
# second instead of computing the review (about 20 seconds and a memory peak) inside the first visitor's session. It is used only while the input files
# and the engine are the ones it was built from and it is not older than ER_CACHE_MAX_DAYS (the review has day-dependent parts, e.g. days since a round started);
# otherwise the page computes live as before.
ER_CACHE_FILE <- file.path("input", "AFRO_exec_review_cache.rds")
ER_CACHE_MAX_DAYS <- 7
.er_cache <- new.env(parent = emptyenv())

er_available <- function() file.exists(ER_ENGINE_FILE) && requireNamespace("DT", quietly = TRUE) && requireNamespace("plotly", quietly = TRUE)

# the engine, sourced once into its own environment (parsed as UTF-8 whatever the locale of the server)
er_engine <- function() {
  if (is.null(.er_cache$engine)) {
    e <- new.env(parent = globalenv())
    # the host app attaches many packages (raster, lubridate, ...) and uses `conflicted`: any name that more than one of them defines stops the engine with
    # "found in 3 packages". The engine gets its own explicit bindings for them, so it runs the same inside any app.
    fix <- list(union = base::union, setdiff = base::setdiff, intersect = base::intersect, filter = dplyr::filter, select = dplyr::select, lag = dplyr::lag, rename = dplyr::rename,
                first = dplyr::first, last = dplyr::last, between = dplyr::between, year = lubridate::year, month = lubridate::month, day = lubridate::day, date = lubridate::date,
                extract = tidyr::extract, discard = purrr::discard, count = dplyr::count, desc = dplyr::desc, recode = dplyr::recode, summarise = dplyr::summarise, mutate = dplyr::mutate, arrange = dplyr::arrange, slice = dplyr::slice)
    for (nm in names(fix)) assign(nm, fix[[nm]], envir = e)
    for (ex in parse(file = ER_ENGINE_FILE, encoding = "UTF-8", keep.source = FALSE)) eval(ex, envir = e)
    .er_cache$engine <- e
  }
  .er_cache$engine
}

# the shapes (countries, provinces), read once
er_shape <- function(what = c("countries", "provinces")) {
  what <- match.arg(what); k <- paste0("shape_", what)
  if (is.null(.er_cache[[k]])) {
    f <- file.path("input", paste0("africa_", what, "_simplified.rds"))
    x <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL
    # plotly draws polygons only: keep the polygonal part of every shape as MULTIPOLYGON
    if (!is.null(x)) x <- tryCatch({ x <- sf::st_make_valid(x); g <- sf::st_geometry(x); cr <- sf::st_crs(g)
      mp <- lapply(g, function(z) if (inherits(z, "POLYGON")) sf::st_multipolygon(list(unclass(z))) else if (inherits(z, "MULTIPOLYGON")) z else sf::st_multipolygon(list()))
      sf::st_geometry(x) <- sf::st_sfc(mp, crs = cr); x }, error = function(e) NULL)
    .er_cache[[k]] <- x
  }
  .er_cache[[k]]
}

# content signature of the files a result depends on: md5 for the binary files, line count + characters for the text files (so a Windows / Linux
# line-ending difference after a git checkout does not change it)
er_file_sig <- function() {
  one <- function(f) {
    if (!file.exists(f)) return("-")
    if (grepl("\\.rds$", f)) return(unname(tools::md5sum(f)))
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    paste(length(x), sum(nchar(x, type = "bytes")), sep = ":")
  }
  paste(vapply(c(file.path("input", ER_INPUTS), ER_ENGINE_FILE), one, ""), collapse = "|")
}
# the precomputed review of the default period, or NULL when it cannot be trusted
er_cache_read <- function() {
  if (!file.exists(ER_CACHE_FILE)) return(NULL)
  x <- tryCatch(readRDS(ER_CACHE_FILE), error = function(e) NULL)
  if (is.null(x) || is.null(x$res) || !inherits(x$at, "POSIXct")) return(NULL)
  if (!identical(x$sig, tryCatch(er_file_sig(), error = function(e) "?"))) { message("[Executive review] cache file ignored: the input files changed"); return(NULL) }
  if (as.numeric(difftime(Sys.time(), x$at, units = "days")) > ER_CACHE_MAX_DAYS) { message("[Executive review] cache file ignored: older than ", ER_CACHE_MAX_DAYS, " days"); return(NULL) }
  x
}

# the review results for a period, kept for every user until an input file changes
er_compute <- function(from = NULL, to = NULL) {
  sig <- paste(vapply(file.path("input", ER_INPUTS), function(f) if (file.exists(f)) as.character(file.info(f)$mtime) else "-", ""), collapse = "|")
  key <- paste(from %||% "default", to %||% "default", sig, sep = "#")
  if (!is.null(.er_cache$res) && identical(.er_cache$key, key)) return(.er_cache$res)
  # default period: use the precomputed file when it is valid (not after a click on Recompute)
  if (is.null(from) && is.null(to)) {
    if (isTRUE(.er_cache$skip_file)) .er_cache$skip_file <- FALSE
    else {
      pre <- er_cache_read()
      if (!is.null(pre)) {
        .er_cache$res <- list(res = pre$res, e = er_engine(), at = pre$at); .er_cache$key <- key
        message("[Executive review] precomputed review loaded (built ", format(pre$at, "%Y-%m-%d %H:%M"), ")")
        return(.er_cache$res)
      }
    }
  }
  e <- er_engine()
  a <- list(only = "data"); if (!is.null(from)) a$from <- as.character(from); if (!is.null(to)) a$to <- as.character(to)
  res <- suppressWarnings(do.call(e$run_sia_review, a))
  .er_cache$res <- list(res = res, e = e, at = Sys.time()); .er_cache$key <- key
  .er_cache$res
}
# one readable, unique label per campaign round: Country | Rnd 1 (Sep 2026), plus the campaign code when two rounds would share the label
er_row_label <- function(country, round, date, campaign = NULL) {
  r <- sub("^(?i)rnd\\s*", "Rnd ", as.character(round), perl = TRUE)
  lab <- paste0(country, " | ", r, " (", format(as.Date(date), "%b %Y"), ")")
  if (!is.null(campaign)) { dup <- duplicated(lab) | duplicated(lab, fromLast = TRUE); lab[dup] <- paste0(lab[dup], " ", campaign[dup]) }
  lab
}
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

ER_COL <- list(red = "#B83B5E", orange = "#D9622B", gold = "#E3B23C", green = "#3D8B6E", navy = "#14454F", blue = "#2F7F9E", grey = "#C9CDC3", muted = "#66737A", text = "#22313A", light = "#EEF2EE")
ER_VIRUS_COL <- c(cVDPV2 = "#3dae8f", VDPV2 = "#9b30e8", aVDPV2 = "#c4c4c4", cVDPV1 = "#e8629f", VDPV1 = "#f0a3c6", cVDPV3 = "#b23ab0", VDPV3 = "#a812a8", WPV1 = "#d94a2b")
ER_VACC_COL <- c(bOPV = "#f5b324", nOPV2 = "#1f77b4", "nOPV2 + bOPV" = "#4cae2b")
# The Overview tab is switched off for now (set to TRUE to bring it back; its code is kept below).
ER_SHOW_OVERVIEW <- FALSE
# Same for the extra views of "Standards by round" (Chart, Table, Country scores, LQAS passed): only "Summary by country" is shown for now.
ER_SHOW_STD_EXTRA <- FALSE
# The Country profile tab is switched off too: "Virus covered" takes its place.
ER_SHOW_PROFILE <- FALSE
# The table at the bottom of Campaign geography is switched off (the bar chart and the map stay).
ER_SHOW_GEO_TABLE <- FALSE
# The table under "Coverage by country" (Virus covered tab) is switched off.
ER_SHOW_VIRUS_TABLE <- FALSE
# The "Detections by province" table under the outbreak maps is switched off.
ER_SHOW_OB_TABLE <- FALSE
er_tab_if <- function(show, ...) if (isTRUE(show)) shiny::tabPanel(...) else NULL
ER_TABS <- c(overview = "Overview", standards = "Standards by round", geography = "Campaign geography", pending = "Pending admin data", virus = "Virus detections", vcovered = "Virus covered", profile = "Country profile")

ER_CSS <- "
.er-wrap { padding: 4px 6px 30px 6px; color: #111827; }
.er-hero { display:flex; flex-wrap:wrap; justify-content:space-between; align-items:flex-end; gap:12px; padding:18px 22px; border-radius:16px; margin-bottom:14px;
  background: linear-gradient(120deg, #009ADE 0%, #0072B2 55%, #00507f 100%); color:#fff; }
.er-hero h2 { margin:0 0 4px 0; font-size:26px; font-weight:700; color:#fff; }
.er-hero p { margin:0; font-size:13px; opacity:.92; }
.er-asof { font-size:12px; opacity:.88; margin-top:6px; }
.er-filters { display:flex; flex-wrap:wrap; gap:14px; align-items:flex-end; padding:12px 16px 2px 16px; margin-bottom:10px; border-radius:14px; background:#fff;
  border:1px solid rgba(37,99,235,.18); }
.er-filters .form-group { margin-bottom:10px; min-width:170px; }
.er-filters label { font-size:11px; letter-spacing:.6px; text-transform:uppercase; color:#6b7280; }
.er-chips { display:flex; flex-wrap:wrap; gap:8px; margin:0 2px 10px 2px; align-items:center; }
.er-chip { display:inline-flex; align-items:center; gap:6px; padding:3px 10px; border-radius:999px; background:#E8F3FA; color:#00507f; font-size:12px; font-weight:600; }
.er-chip a { color:#00507f; cursor:pointer; text-decoration:none; font-weight:700; }
.er-grid { display:grid; grid-template-columns:repeat(auto-fit, minmax(200px, 1fr)); gap:12px; margin-bottom:14px; }
.er-card { position:relative; border-radius:14px; padding:14px 16px 12px 16px; background:#fff; border:1px solid rgba(37,99,235,.18); border-top:4px solid var(--accent,#009ADE);
  min-height:108px; cursor:pointer; transition: box-shadow .15s, transform .15s; }
.er-card:hover { box-shadow:0 6px 18px rgba(0,80,127,.14); transform: translateY(-1px); }
.er-label { font-size:11px; font-weight:700; letter-spacing:.8px; text-transform:uppercase; color:#6b7280; }
.er-value { font-size:30px; line-height:1.15; font-weight:800; margin:4px 0 2px 0; color:#111827; font-variant-numeric:tabular-nums; }
.er-sub { font-size:12px; color:#6b7280; line-height:1.35; }
.er-meter { height:6px; border-radius:99px; margin-top:8px; background:rgba(148,163,184,.28); overflow:hidden; }
.er-meter > span { display:block; height:100%; border-radius:99px; background:var(--accent,#009ADE); }
.er-panel { border-radius:14px; padding:12px 14px; background:#fff; border:1px solid rgba(37,99,235,.18); margin-bottom:14px; }
.er-panel h4 { margin:0 0 2px 0; font-size:14px; font-weight:700; text-transform:uppercase; letter-spacing:.6px; color:#14454F; }
.er-hint { font-size:12px; color:#6b7280; margin:0 0 8px 0; }
.er-split { display:grid; grid-template-columns: minmax(0,1fr) minmax(0,1fr); gap:14px; }
@media (max-width: 1000px) { .er-split { grid-template-columns: 1fr; } }
.er-msg { border-left:4px solid #009ADE; background:#F5FAFD; border-radius:8px; padding:8px 12px; margin-bottom:8px; }
.er-msg b { color:#14454F; } .er-msg span { font-size:13px; color:#22313A; }
.er-badge { display:inline-block; padding:2px 10px; border-radius:999px; color:#fff; font-weight:700; font-size:12px; }
.er-crumb { font-size:13px; margin:2px 2px 10px 2px; color:#6b7280; } .er-crumb a { cursor:pointer; color:#0072B2; font-weight:600; }
.er-std { display:grid; grid-template-columns:repeat(auto-fit, minmax(170px, 1fr)); gap:10px; margin-top:6px; }
.er-stdtile { border-radius:10px; padding:8px 12px; border:1px solid #E3E8E1; border-left:5px solid var(--c,#C9CDC3); background:#fff; }
.er-stdtile .t { font-size:11px; color:#6b7280; text-transform:uppercase; font-weight:700; letter-spacing:.5px; } .er-stdtile .v { font-size:20px; font-weight:800; }
.er-nav-tabs > .nav-tabs { border-bottom:2px solid #E3E8E1; }
.er-dl { display:flex; flex-wrap:wrap; gap:6px; align-items:center; margin-top:8px; }
.er-sumtab { border-collapse:separate; border-spacing:2px; font-size:12px; width:100%; min-width:1100px; }
.er-sumtab th { background:#14454F; color:#fff; text-align:center; padding:6px 4px; font-weight:700; }
.er-sumtab th.rd { background:#fff; color:#22313A; padding:3px 2px; }
.er-sumtab td { text-align:center; padding:2px 4px; height:38px; white-space:nowrap; font-variant-numeric:tabular-nums; }
.er-sumtab td.cn { text-align:left; font-weight:700; color:#14454F; background:#fff; }
.er-sumtab .mo { display:block; font-size:9px; font-style:italic; color:#5A6B68; line-height:1.1; }
.er-empty { padding:40px 10px; text-align:center; color:#6b7280; }
"

# the image button of a plotly chart: the picture of exactly what is on screen (zoom, filters and drill-down included)
ER_JS <- "window.erImg = function(id, name) { var w = document.getElementById(id); if (!w || !window.Plotly) return; var g = w.classList.contains('js-plotly-plot') ? w : w.querySelector('.js-plotly-plot'); if (!g) return;
  Plotly.downloadImage(g, {format: 'png', filename: name, scale: 2, width: Math.max(g.offsetWidth, 800), height: Math.max(g.offsetHeight, 360)}); };"

er_card <- function(ns, label, value, sub = NULL, accent = "#009ADE", go = NULL, meter = NULL) {
  oc <- if (!is.null(go)) sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("go"), go) else NULL
  shiny::div(class = "er-card", style = sprintf("--accent:%s;", accent), onclick = oc,
             shiny::div(class = "er-label", label), shiny::div(class = "er-value", value), if (!is.null(sub)) shiny::div(class = "er-sub", sub),
             if (!is.null(meter) && is.finite(meter)) shiny::div(class = "er-meter", shiny::tags$span(style = sprintf("width:%d%%;", round(max(0, min(100, meter)))))))
}

# one scrolling table (no pages), optional row selection and coloured Yes / No cells
er_dt <- function(df, result_cols = character(0), height = "380px", select = "none", page = FALSE) {
  if (is.null(df) || !NROW(df)) return(DT::datatable(data.frame(Note = "Nothing to show for these filters."), rownames = FALSE, options = list(dom = "t")))
  d <- DT::datatable(as.data.frame(df, check.names = FALSE), rownames = FALSE, filter = "none", extensions = "Scroller", selection = if (select == "none") "none" else list(mode = "single"),
                     options = list(scrollX = TRUE, scrollY = height, scroller = TRUE, deferRender = TRUE, dom = "frti", autoWidth = FALSE))
  for (cc in intersect(result_cols, names(df)))
    d <- DT::formatStyle(d, cc, backgroundColor = DT::styleEqual(c("Yes", "No", "N/E"), c("#DDEFE6", "#F7DCE3", "#EEF0EC")))
  d
}

# ------------------------------------------------------------------------------------------------------------------------------ downloads
# Every output can be taken away twice: as an IMAGE (PNG) and as an EDITABLE file (an Excel workbook with the figures behind it, filters applied).
ER_FILL <- c(Yes = "#CFE6DB", No = "#F3CBD5", `N/E` = "#F2F4F1", Due = "#FDE8E6", `Not due` = "#E8EEF5")
ER_FONT <- c(Yes = "#1E5C45", No = "#8E1F3F", `N/E` = "#8A9693", Due = "#A4261B", `Not due` = "#40566D")

er_dlbar <- function(ns, key, plot = NULL, name = key) {
  img <- if (!is.null(plot)) shiny::tags$button(type = "button", class = "btn btn-default btn-sm", onclick = sprintf("erImg('%s','%s')", ns(plot), name), shiny::icon("image"), " Image (PNG)")
         else shiny::downloadButton(ns(paste0("img_", key)), "Image (PNG)", class = "btn-sm")
  shiny::div(class = "er-dl", shiny::span(class = "er-hint", style = "margin-right:6px;", "Download:"), img, shiny::downloadButton(ns(paste0("xl_", key)), "Editable (Excel)", class = "btn-sm"))
}

# an Excel workbook: one sheet per data frame (a named list) or a single data frame; title, filters, header, filter arrows, frozen header, Yes/No and Due colours
er_xlsx <- function(file, sheets, title, note = NULL) {
  if (is.null(sheets)) sheets <- data.frame()
  if (is.data.frame(sheets)) sheets <- list(Data = sheets)
  wb <- openxlsx::createWorkbook()
  for (nm in names(sheets)) {
    df <- as.data.frame(sheets[[nm]], check.names = FALSE, stringsAsFactors = FALSE); sn <- substr(gsub("[\\[\\]\\*\\?/\\\\:]", " ", nm), 1, 31)
    if (!nrow(df)) df <- data.frame(Note = "Nothing to show for these filters.", check.names = FALSE)
    openxlsx::addWorksheet(wb, sn, tabColour = "#14454F")
    openxlsx::writeData(wb, sn, title, startRow = 1, startCol = 1); openxlsx::addStyle(wb, sn, openxlsx::createStyle(textDecoration = "bold", fontSize = 13, fontColour = "#14454F"), rows = 1, cols = 1)
    openxlsx::writeData(wb, sn, note %||% "", startRow = 2, startCol = 1); openxlsx::addStyle(wb, sn, openxlsx::createStyle(fontColour = "#5A6B68", textDecoration = "italic"), rows = 2, cols = 1)
    hdr <- 4
    openxlsx::writeData(wb, sn, df, startRow = hdr, withFilter = TRUE, headerStyle = openxlsx::createStyle(fontColour = "white", fgFill = "#14454F", textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE, border = "bottom"))
    openxlsx::setRowHeights(wb, sn, rows = hdr, heights = 38)
    w <- vapply(seq_along(df), function(i) { x <- nchar(as.character(df[[i]])); x <- x[is.finite(x)]; max(10, min(48, max(c(x, 0)) + 2), min(24, max(nchar(strsplit(names(df)[i], " ")[[1]])) + 2)) }, 1)
    openxlsx::setColWidths(wb, sn, cols = seq_along(df), widths = w)
    for (ci in seq_along(df)) for (v in names(ER_FILL)) { r <- which(as.character(df[[ci]]) == v); if (length(r))
      openxlsx::addStyle(wb, sn, openxlsx::createStyle(fgFill = ER_FILL[[v]], fontColour = ER_FONT[[v]], textDecoration = "bold", halign = "center"), rows = hdr + r, cols = ci, stack = TRUE) }
    openxlsx::freezePane(wb, sn, firstActiveRow = hdr + 1)
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
}

er_png <- function(plot, file, w, h) ggplot2::ggsave(file, plot, width = w, height = h, dpi = 150, device = ragg::agg_png, bg = "white", limitsize = FALSE)

# a table drawn as a picture (the first 70 rows; the Excel file has all of them)
er_table_gg <- function(df, title, note = NULL, max_rows = 70) {
  df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE); total <- nrow(df)
  if (!total) df <- data.frame(Note = "Nothing to show for these filters.", check.names = FALSE)
  if (nrow(df) > max_rows) df <- df[seq_len(max_rows), , drop = FALSE]
  chr <- as.data.frame(lapply(df, function(x) { y <- if (inherits(x, "Date")) format(x, "%d %b %Y") else if (is.numeric(x)) vapply(x, function(v) if (is.na(v)) "" else format(v, big.mark = ",", scientific = FALSE, trim = TRUE), "") else as.character(x); y[is.na(y)] <- ""; y }), stringsAsFactors = FALSE, check.names = FALSE)
  nc <- ncol(chr); nr <- nrow(chr)
  hw <- vapply(names(chr), function(n) max(nchar(strsplit(n, " ")[[1]])), 1)
  cw <- vapply(seq_len(nc), function(i) { x <- nchar(chr[[i]]); q <- if (length(x)) stats::quantile(x, 0.9, names = FALSE) else 4; max(6, hw[i] + 1, min(36, ceiling(q) + 1)) }, 1)
  x0 <- c(0, cumsum(cw))[seq_len(nc)]
  hl <- vapply(seq_len(nc), function(i) paste(strwrap(names(chr)[i], width = max(cw[i], 10)), collapse = "\n"), "")
  nh <- max(1.4, max(lengths(strsplit(hl, "\n"))) * 0.95)
  trunc_txt <- function(v, w) ifelse(nchar(v) > w, paste0(substr(v, 1, w - 2), ".."), v)
  cells <- data.frame(x = rep(x0, each = nr), w = rep(cw, each = nr), r = rep(seq_len(nr), nc), txt = unlist(lapply(seq_len(nc), function(i) trunc_txt(chr[[i]], cw[i])), use.names = FALSE), raw = unlist(chr, use.names = FALSE), stringsAsFactors = FALSE)
  cells$fill <- ifelse(cells$raw %in% names(ER_FILL), ER_FILL[cells$raw], ifelse(cells$r %% 2 == 0, "#F6F8F9", "white")); cells$fill[is.na(cells$fill)] <- "white"
  cells$col <- ifelse(cells$raw %in% names(ER_FONT), ER_FONT[cells$raw], "#22313A"); cells$col[is.na(cells$col)] <- "#22313A"
  tot <- sum(cw)
  g <- ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = tot, ymin = -nh, ymax = 0, fill = "#14454F") +
    ggplot2::geom_rect(data = cells, ggplot2::aes(xmin = x, xmax = x + w, ymin = -nh - r, ymax = -nh - r + 1, fill = I(fill))) +
    ggplot2::geom_text(data = cells, ggplot2::aes(x = x + 0.4, y = -nh - r + 0.5, label = txt, colour = I(col)), hjust = 0, size = 2.8) +
    ggplot2::geom_text(data = data.frame(x = x0 + 0.4, y = -nh / 2, l = hl), ggplot2::aes(x = x, y = y, label = l), hjust = 0, colour = "white", fontface = "bold", size = 2.8, lineheight = 0.9) +
    ggplot2::scale_x_continuous(limits = c(0, tot), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(-nh - nr, 0), expand = c(0, 0)) +
    ggplot2::labs(title = title, subtitle = note, caption = if (total > nrow(df)) sprintf("First %d of %d rows; the Excel file has all of them.", nrow(df), total) else NULL) +
    ggplot2::theme_void(base_size = 11) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", colour = "#14454F", size = 14, margin = ggplot2::margin(6, 0, 2, 4)),
                                                       plot.subtitle = ggplot2::element_text(colour = "#5A6B68", size = 8.5, margin = ggplot2::margin(0, 0, 8, 4)), plot.caption = ggplot2::element_text(colour = "#5A6B68", size = 8, hjust = 0),
                                                       plot.margin = ggplot2::margin(6, 8, 6, 8), plot.background = ggplot2::element_rect(fill = "white", colour = NA))
  list(plot = g, w = min(30, max(6, tot * 0.072 + 0.4)), h = 0.235 * (nh + nr) + 1.1)
}
er_table_png <- function(df, title, note, file) { g <- er_table_gg(df, title, note); er_png(g$plot, file, g$w, g$h) }

# the "Summary by country" grid (country x round, four blocks) as a picture: the same cells as the screen and as the Excel sheet
er_summary_gg <- function(s, countries, show_month, groups, title, note = NULL) {
  n <- length(countries); s$y <- n - match(s$country, countries) + 1; s$x <- s$col + (s$grp - 1) * 0.5
  s$tyv <- if (show_month) s$y - 0.12 else s$y; s$tym <- s$y + 0.24
  gx <- vapply(1:4, function(g) mean(c((g - 1) * 5 + 1, g * 5) + (g - 1) * 0.5), 1)
  rx <- unlist(lapply(1:4, function(g) (g - 1) * 5 + 1:5 + (g - 1) * 0.5)); rl <- rep(paste("Round", 1:5), 4)
  p <- ggplot2::ggplot() +
    ggplot2::geom_tile(data = s, ggplot2::aes(x = x, y = y, fill = I(fill)), width = 0.97, height = 0.94) +
    ggplot2::geom_text(data = s, ggplot2::aes(x = x, y = tyv, label = text, colour = I(fcol), fontface = ifelse(bold, "bold", "plain")), size = 2.7) +
    (if (show_month) ggplot2::geom_text(data = s, ggplot2::aes(x = x, y = tym, label = month), colour = "#5A6B68", fontface = "italic", size = 2.1) else NULL) +
    ggplot2::annotate("rect", xmin = 0.45, xmax = 20 + 1.5 + 0.5, ymin = n + 1.05, ymax = n + 1.95, fill = "#14454F") +
    ggplot2::annotate("text", x = gx, y = n + 1.5, label = groups, colour = "white", fontface = "bold", size = 3.1) +
    ggplot2::annotate("text", x = rx, y = n + 0.62, label = rl, fontface = "bold", size = 2.7, colour = "#22313A") +
    ggplot2::annotate("text", x = -0.2, y = seq_len(n), label = rev(countries), hjust = 1, fontface = "bold", size = 3.1, colour = "#14454F") +
    ggplot2::annotate("text", x = -0.2, y = n + 1.5, label = "Country", hjust = 1, fontface = "bold", size = 3.1, colour = "#14454F") +
    ggplot2::scale_x_continuous(limits = c(-4, 22.2), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0.4, n + 2.4), expand = c(0, 0)) +
    ggplot2::labs(title = title, subtitle = note, caption = "Target population colour: blue = NID (every province took part), orange = sNID (some provinces). Green = standard met, red = missed, grey = no data or not evaluable.") +
    ggplot2::theme_void(base_size = 11) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", colour = "#14454F", size = 14, margin = ggplot2::margin(6, 0, 2, 6)), plot.subtitle = ggplot2::element_text(colour = "#5A6B68", size = 8.5, margin = ggplot2::margin(0, 0, 6, 6)),
                                                       plot.caption = ggplot2::element_text(colour = "#5A6B68", size = 7.5, hjust = 0, margin = ggplot2::margin(6, 0, 0, 6)), plot.margin = ggplot2::margin(6, 8, 6, 8), plot.background = ggplot2::element_rect(fill = "white", colour = NA))
  list(plot = p, w = 17, h = 0.36 * (n + 2.4) + 1.3)
}

er_empty_plot <- function(msg) plotly::layout(plotly::plot_ly(type = "scatter", mode = "markers"), xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
                                              annotations = list(list(text = msg, showarrow = FALSE, font = list(size = 14, color = ER_COL$muted))))

# ---- labels on the maps (name + value, written on a point inside each area) ----
er_label_xy <- function(s) {
  g <- sf::st_geometry(s)
  pt <- tryCatch(suppressWarnings(suppressMessages(sf::st_point_on_surface(g))), error = function(e) suppressWarnings(suppressMessages(sf::st_centroid(g))))
  m <- sf::st_coordinates(pt); data.frame(x = m[, 1], y = m[, 2])
}
er_text_col <- function(fill) {                                   # white text on dark fills, dark text on light ones
  fill <- as.character(fill); fill[is.na(fill) | !nzchar(fill)] <- "#EEF2EE"
  rgb <- grDevices::col2rgb(fill); ifelse((0.299 * rgb[1, ] + 0.587 * rgb[2, ] + 0.114 * rgb[3, ]) < 140, "#FFFFFF", "#1F2937")
}
er_add_labels <- function(p, s, top, sub = NULL, fill = NULL, size = 9, pos = "middle center") {
  if (!nrow(s)) return(p)
  xy <- er_label_xy(s)
  lab <- paste0("<b>", top, "</b>")
  if (!is.null(sub)) lab <- ifelse(is.na(sub) | !nzchar(sub), lab, paste0(lab, "<br>", sub))
  col <- if (is.null(fill)) rep("#1F2937", nrow(s)) else er_text_col(fill)
  plotly::add_trace(p, x = xy$x, y = xy$y, type = "scatter", mode = "text", text = lab, textposition = pos, textfont = list(size = size, color = col), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
}

# --------------------------------------------------------------------------------------------------------------------------------------------- UI
er_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tags$head(shiny::tags$style(shiny::HTML(ER_CSS)), shiny::tags$script(shiny::HTML(ER_JS))),
    shiny::div(class = "er-wrap",
      shiny::div(class = "er-hero",
        shiny::div(shiny::tags$h2("Executive Review"),
                   shiny::tags$p("WHO AFRO | SIA performance by country and round, campaign geography, pending administrative data and virus detections"),
                   shiny::uiOutput(ns("asof"))),
        shiny::div(shiny::actionButton(ns("refresh"), "Recompute", icon = shiny::icon("sync"), class = "btn-default", style = "border-radius:8px; font-weight:600;"))),
      shiny::div(class = "er-filters",
        shiny::selectInput(ns("period"), "Period", c("Review default" = "default", "Last 3 months" = "3", "Last 6 months" = "6", "Last 12 months" = "12", "This year" = "ytd", "Choose the dates" = "custom"), selected = "default"),
        shiny::conditionalPanel(sprintf("input['%s'] == 'custom'", ns("period")), shiny::dateRangeInput(ns("dates"), "Dates", start = Sys.Date() - 180, end = Sys.Date())),
        shiny::selectizeInput(ns("country"), "Country", choices = NULL, multiple = TRUE, options = list(placeholder = "All countries")),
        shiny::selectInput(ns("type"), "Campaign type", c("All", "NID", "sNID")),
        shiny::selectInput(ns("vaccine"), "Vaccine", "All"),
        shiny::actionButton(ns("reset"), "Reset", icon = shiny::icon("undo"), class = "btn-default", style = "margin-bottom:10px;")),
      shiny::uiOutput(ns("chips")),
      shiny::uiOutput(ns("auto")),
      shiny::uiOutput(ns("body"))))
}

er_body_ui <- function(ns) {
  D <- function(key, plot = NULL, name = key) er_dlbar(ns, key, plot, paste0("executive_review_", name))
  P <- function(title, hint, ...) shiny::div(class = "er-panel", shiny::tags$h4(title), if (!is.null(hint)) shiny::tags$p(class = "er-hint", hint), ...)
  shiny::div(class = "er-nav-tabs",
    shiny::tabsetPanel(id = ns("tabs"), type = "tabs",
      er_tab_if(ER_SHOW_OVERVIEW, ER_TABS[["overview"]], value = "overview", shiny::br(),
        shiny::uiOutput(ns("cards")),
        shiny::div(class = "er-split",
          P("Latest campaign score by country", "Click a country to open its profile. Grey = no scored campaign in the period.", plotly::plotlyOutput(ns("map"), height = "440px"),
            shiny::HTML("<div class='er-sub' style='margin-top:4px'><span style='color:#B83B5E'>&#9632;</span> below 40% &nbsp; <span style='color:#D9622B'>&#9632;</span> 40-54% &nbsp; <span style='color:#E3B23C'>&#9632;</span> 55-74% &nbsp; <span style='color:#3D8B6E'>&#9632;</span> 75% or above</div>"), D("map", "map", "score_map")),
          P("Ranking", "Latest scorable campaign of each country. Click a bar to open the country profile.", shiny::uiOutput(ns("rank_ui")), D("rank", "rank", "ranking"))),
        shiny::div(class = "er-split",
          P("Standards met", "Share of the evaluable campaign rounds that met each standard.", plotly::plotlyOutput(ns("std_bar"), height = "300px"), D("stdbar", "std_bar", "standards_met")),
          P("What the data says", "Regional key messages of the review (shown when no country filter is applied).", shiny::uiOutput(ns("messages"))))),
      shiny::tabPanel(ER_TABS[["standards"]], value = "standards", shiny::br(),
        shiny::div(class = if (!ER_SHOW_STD_EXTRA) "er-single-pill",
        if (!ER_SHOW_STD_EXTRA) shiny::tags$style(shiny::HTML(".er-single-pill > .tabbable > .nav { display: none; }")),
        shiny::tabsetPanel(id = ns("std_sub"), type = "pills",
          shiny::tabPanel("Summary by country", shiny::br(),
            P("Summary by country", "Every campaign round of the period in date order (Round 1 = earliest; at most the 5 most recent per country). Target population colour: blue = NID, orange = sNID. Green = standard met, red = missed, grey = no data.",
              shiny::checkboxInput(ns("sum_month"), "Show month / year above each round", TRUE), shiny::div(style = "overflow-x:auto;", shiny::uiOutput(ns("sum_ui"))), D("sum", NULL, "summary_by_country"))),
          er_tab_if(ER_SHOW_STD_EXTRA, "Chart", shiny::br(),
            P("Where each campaign round stands on every standard", "Dashed line = target. Green = standard met, red = missed, grey = not evaluable. Click a dot to open the round.", shiny::uiOutput(ns("std_ui")), D("stdc", "std_plot", "standards_by_round_chart"))),
          er_tab_if(ER_SHOW_STD_EXTRA, "Table", shiny::br(),
            P("Standards by round", "Click a row to open the round.", DT::DTOutput(ns("std_tbl")), D("std", NULL, "standards_by_round"))),
          er_tab_if(ER_SHOW_STD_EXTRA, "Country scores", shiny::br(),
            P("Latest score by country", "Click a row to open the country profile.", DT::DTOutput(ns("country_tbl")), D("country", NULL, "country_scores"))),
          er_tab_if(ER_SHOW_STD_EXTRA, "LQAS passed", shiny::br(),
            P("Proportion of LQAS districts passed, all campaign rounds", "By quarter of the LQAS result, for the rounds that match the filters.", shiny::plotOutput(ns("lq_all"), height = "380px"), D("lqall", NULL, "lqas_passed_all")),
            P("Proportion of LQAS districts passed, selected countries", "Choose the countries to compare (n = districts tested).",
              shiny::selectizeInput(ns("lq_zoom"), "Countries", choices = NULL, multiple = TRUE, width = "100%"), shiny::plotOutput(ns("lq_zoom_plot"), height = "420px"), D("lqzoom", NULL, "lqas_passed_selected_countries")))))),
      shiny::tabPanel(ER_TABS[["geography"]], value = "geography", shiny::br(),
        shiny::uiOutput(ns("geo_note")),
        shiny::div(class = "er-split",
          P("Share of provinces that took part, by round", "Blue = NID (every province), orange = sNID (some provinces). Click a bar to see which provinces took part.", shiny::uiOutput(ns("geo_ui")), D("geobar", "geo_bar", "geography_by_round")),
          P("Provinces of the selected round", NULL, shiny::uiOutput(ns("geo_round_head")), plotly::plotlyOutput(ns("geo_map"), height = "430px"), D("geomap", "geo_map", "provinces_of_the_round"))),
        if (ER_SHOW_GEO_TABLE) P("Campaign geography", "Click a row to see the provinces on the map.", DT::DTOutput(ns("geo_tbl")), D("geo", NULL, "campaign_geography"))),
      shiny::tabPanel(ER_TABS[["pending"]], value = "pending", shiny::br(),
        shiny::uiOutput(ns("pend_note")),
        shiny::tabsetPanel(id = ns("pend_sub"), type = "pills",
          shiny::tabPanel("Status board", shiny::br(),
            P("Admin data pending", "Rounds started with administrative data still to be received, as of today (only the country filter applies). Due = the round started more than the reporting period ago.", shiny::plotOutput(ns("pend_board"), height = "auto"), D("board", NULL, "admin_data_pending"))),
          shiny::tabPanel("Pending rounds", shiny::br(),
            P("Districts still pending, by round", "Click a bar to list the districts of that round.", shiny::uiOutput(ns("pend_ui")), D("pendbar", "pend_bar", "pending_districts_by_round")),
            P("Districts pending in the selected round", NULL, shiny::uiOutput(ns("pend_dist_head")), DT::DTOutput(ns("pend_dist")), D("pend", NULL, "pending_districts"))),
          shiny::tabPanel("Data completeness", shiny::br(),
            P("What was found for every round", "Target, vaccinated children, IM and LQAS, and data that exist under another code or round.",
              shiny::checkboxInput(ns("compl_check"), "Only the rounds to check", FALSE), DT::DTOutput(ns("compl_tbl")), D("compl", NULL, "data_completeness"))),
          shiny::tabPanel("Rounds left out", shiny::br(),
            P("On hold or not conducted", "Rounds of the scope that are not counted as pending.", DT::DTOutput(ns("pend_nc")), D("pendnc", NULL, "rounds_left_out"))))),
      shiny::tabPanel(ER_TABS[["virus"]], value = "virus", shiny::br(),
        shiny::uiOutput(ns("virus_note")),
        shiny::div(
        shiny::tabsetPanel(id = ns("virus_sub"), type = "pills",
          shiny::tabPanel("Outbreak map", shiny::br(),
            shiny::div(class = "er-filters", style = "padding-bottom:0;",
              shiny::selectInput(ns("ob_metric"), "Colour the map by", c("Number of detections" = "det", "Detections not yet covered by a round" = "notcov", "Detections covered by a round (%)" = "cov"))),
            shiny::div(class = "er-split",
              P("Countries in active outbreak", "Click a country to see its provinces. Hover for the detections by virus type and the coverage.", plotly::plotlyOutput(ns("ob_map"), height = "470px"), shiny::uiOutput(ns("ob_legend")), D("obmap", "ob_map", "outbreak_countries_map")),
              P("Provinces with detections", NULL, shiny::uiOutput(ns("ob_head")), plotly::plotlyOutput(ns("ob_prov"), height = "430px"), D("obprov", "ob_prov", "outbreak_provinces_map"))),
            if (ER_SHOW_OB_TABLE) P("Detections by province", "The selected country, same window as the maps.", DT::DTOutput(ns("ob_tbl")), D("obtbl", NULL, "outbreak_provinces"))),
          shiny::tabPanel("Map over time", shiny::br(),
            shiny::div(class = "er-filters", style = "padding-bottom:0;",
              shiny::selectizeInput(ns("om_virus"), "Virus type", choices = NULL, multiple = TRUE, options = list(placeholder = "All types")),
              shiny::selectInput(ns("om_show"), "Detections shown", c("All up to the date" = "cum", "Last 90 days before the date" = "90", "Last 30 days before the date" = "30")),
              shiny::selectInput(ns("om_zoom"), "Zoom to", choices = "All outbreak countries")),
            P("Detections in the outbreak countries over time", "One bubble per province: size = detections shown, colour = whether a round started in the province after the detection. Move the date or press play; hover a bubble for the rounds that followed; scroll to zoom, drag to move.",
              shiny::div(class = "er-om-slider", shiny::tags$style(shiny::HTML(".er-om-slider .irs-min, .er-om-slider .irs-max, .er-om-slider .irs-single, .er-om-slider .irs-from, .er-om-slider .irs-to { display: none !important; }")),
                shiny::sliderInput(ns("om_wk"), "Date (move the slider or press play, the date is written below)", min = 1, max = 53, value = 53, step = 1, ticks = FALSE, width = "100%", animate = shiny::animationOptions(interval = 1500, loop = FALSE))),
              shiny::uiOutput(ns("om_sum")), plotly::plotlyOutput(ns("om_map"), height = "700px"), D("om", "om_map", "detections_over_time_map")))))),
      shiny::tabPanel(ER_TABS[["vcovered"]], value = "vcovered", shiny::br(),
        shiny::uiOutput(ns("vc_note")),
        shiny::tabsetPanel(id = ns("vc_sub"), type = "pills",
          shiny::tabPanel("Provincial timeline", shiny::br(),
            shiny::div(class = "er-filters", style = "padding-bottom:0;",
              shiny::selectInput(ns("vt_country"), "Country", choices = NULL)),
            P("Provincial distribution of poliovirus detections and SIAs implemented", "Dots = detections by onset date; lines = round start by province and vaccine (the chart of the review report). The interactive version, with filters, is in the next tab.", shiny::uiOutput(ns("vt_ui")), D("vt", NULL, "provincial_timeline_report"))),
          shiny::tabPanel("Interactive timeline", shiny::br(),
            shiny::div(class = "er-filters", style = "padding-bottom:0;",
              shiny::selectInput(ns("tl_country"), "Country", choices = NULL),
              shiny::selectInput(ns("tl_from"), "From year", choices = 2023:as.integer(format(Sys.Date(), "%Y")), selected = 2023),
              shiny::checkboxGroupInput(ns("tl_show"), "Show", c("Detections" = "det", "Rounds" = "rnd"), selected = c("det", "rnd"), inline = TRUE),
              shiny::selectizeInput(ns("tl_virus"), "Virus type", choices = NULL, multiple = TRUE, options = list(placeholder = "All types"))),
            P("Interactive timeline", "Dots = detections by onset date; marks = round starts by province and vaccine. Hover for details, drag to zoom, double-click to reset.", shiny::uiOutput(ns("tl_ui")), D("tl", "tl_plot", "provincial_timeline"))),
          shiny::tabPanel("Coverage by country", shiny::br(),
            P("Virus detections and the rounds that followed", "Click a bar to see the provincial timeline of the country.", shiny::uiOutput(ns("virus_ui")), D("virusbar", "virus_bar", "virus_coverage_by_country")),
            if (ER_SHOW_VIRUS_TABLE) P("Table", NULL, DT::DTOutput(ns("virus_tbl")), D("virus", NULL, "virus_by_country"))))),
      er_tab_if(ER_SHOW_PROFILE, ER_TABS[["profile"]], value = "profile", shiny::br(),
        shiny::uiOutput(ns("profile_head")),
        shiny::selectInput(ns("profile_country"), "Country", choices = NULL),
        shiny::uiOutput(ns("profile_body")))))
}

# --------------------------------------------------------------------------------------------------------------------------------------- server
er_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ev_click <- function(src) suppressWarnings(plotly::event_data("plotly_click", source = ns(src)))
    L <- new.env()                              # lookups of this session only (chart row -> round)
    started <- shiny::reactiveVal(FALSE)
    refresh_n <- shiny::reactiveVal(0)
    focus <- shiny::reactiveVal(NULL)           # the country opened by a click
    sel_round <- shiny::reactiveVal(NULL)       # list(country, campaign, round)
    sel_pend <- shiny::reactiveVal(NULL)

    # the page computes itself the first time it is visible (an output of a hidden tab is only evaluated when the tab is shown)
    output$auto <- shiny::renderUI({ shiny::isolate(started(TRUE)); NULL })
    shiny::observeEvent(input$refresh, { .er_cache$res <- NULL; .er_cache$skip_file <- TRUE; refresh_n(refresh_n() + 1) })

    period_args <- shiny::reactive({
      p <- input$period %||% "default"
      switch(p,
        default = list(), "3" = list(from = Sys.Date() - 92), "6" = list(from = Sys.Date() - 183), "12" = list(from = Sys.Date() - 365),
        ytd = list(from = as.Date(format(Sys.Date(), "%Y-01-01"))),
        custom = if (length(input$dates) == 2 && !anyNA(input$dates)) list(from = input$dates[1], to = input$dates[2]) else list(),
        list())
    })
    base <- shiny::reactive({
      shiny::req(started()); refresh_n()
      a <- period_args()
      out <- NULL
      shiny::withProgress(message = "Executive review", detail = "loading the review (a live computation takes about 20 seconds, once)", value = 0.3, {
        out <- tryCatch(do.call(er_compute, a), error = function(err) list(error = conditionMessage(err)))
      })
      if (!is.null(out$error)) { message("[Executive review] ", out$error); shiny::showNotification(paste("The executive review could not be computed:", out$error), type = "error", duration = 20) }
      out
    })
    ready <- shiny::reactive({ b <- base(); shiny::validate(shiny::need(is.null(b$error), paste("Not computed:", b$error))); b })
    res <- shiny::reactive(ready()$res)
    eng <- shiny::reactive(ready()$e)

    output$body <- shiny::renderUI({ b <- base(); if (is.null(b) || !is.null(b$error)) return(shiny::div(class = "er-empty", if (!is.null(b$error)) paste("Not computed:", b$error) else "Computing the review ...")); er_body_ui(ns) })
    output$asof <- shiny::renderUI({
      b <- tryCatch(base(), error = function(e) NULL); if (is.null(b) || !is.null(b$error)) return(NULL)
      x <- b$res; st <- function(i) tryCatch(x$stamp$Value[x$stamp$Item == i][1], error = function(e) "n/a")
      shiny::div(class = "er-asof", sprintf("Period %s to %s | Admin records to %s | LQAS results to %s | Virus onsets to %s | computed %s",
                                            format(x$from, "%d %b %Y"), format(x$to, "%d %b %Y"), st("Admin records end"), st("LQAS results end"), st("Virus onsets end"), format(b$at, "%d %b %H:%M")))
    })

    # ---- filters: choices follow the data ----
    shiny::observeEvent(base(), {
      b <- base(); if (!is.null(b$error)) return()
      cs <- sort(unique(b$res$camp$country)); shiny::updateSelectizeInput(session, "country", choices = cs, selected = intersect(input$country, cs), server = FALSE)
      vs <- sort(unique(b$res$camp$vaccine[nzchar(b$res$camp$vaccine)])); shiny::updateSelectInput(session, "vaccine", choices = c("All", vs), selected = if (input$vaccine %in% vs) input$vaccine else "All")
      shiny::updateSelectInput(session, "profile_country", choices = cs, selected = focus() %||% cs[1])
      vc <- b$res$virus$Country; shiny::updateSelectInput(session, "tl_country", choices = vc, selected = if (isTRUE(input$tl_country %in% vc)) input$tl_country else vc[1]); shiny::updateSelectInput(session, "vt_country", choices = vc, selected = if (isTRUE(input$vt_country %in% vc)) input$vt_country else vc[1])
      vt <- sort(unique(b$res$vir$virus)); shiny::updateSelectizeInput(session, "tl_virus", choices = vt)
    })
    shiny::observeEvent(input$reset, {
      shiny::updateSelectInput(session, "period", selected = "default"); shiny::updateSelectizeInput(session, "country", selected = character(0))
      shiny::updateSelectInput(session, "type", selected = "All"); shiny::updateSelectInput(session, "vaccine", selected = "All"); focus(NULL); sel_round(NULL)
    })
    output$chips <- shiny::renderUI({
      ch <- list()
      f <- focus(); if (!is.null(f)) ch <- c(ch, list(shiny::span(class = "er-chip", shiny::icon("bullseye"), paste("Focus:", f), shiny::tags$a(onclick = sprintf("Shiny.setInputValue('%s', Math.random(), {priority:'event'})", ns("clear_focus")), shiny::HTML("&times;")))))
      if (length(input$country)) ch <- c(ch, list(shiny::span(class = "er-chip", paste("Countries:", length(input$country)))))
      if (!identical(input$type, "All") && !is.null(input$type)) ch <- c(ch, list(shiny::span(class = "er-chip", paste("Type:", input$type))))
      if (!identical(input$vaccine, "All") && !is.null(input$vaccine)) ch <- c(ch, list(shiny::span(class = "er-chip", paste("Vaccine:", input$vaccine))))
      if (!length(ch)) return(NULL)
      shiny::div(class = "er-chips", shiny::span(class = "er-hint", style = "margin:0;", "Active:"), ch)
    })
    shiny::observeEvent(input$clear_focus, { focus(NULL) })
    open_country <- function(cn) { if (is.null(cn) || !nzchar(cn)) return(); focus(cn); shiny::updateSelectInput(session, "profile_country", selected = cn); if (ER_SHOW_PROFILE) shiny::updateTabsetPanel(session, "tabs", selected = "profile") }
    shiny::observeEvent(input$go, { shiny::updateTabsetPanel(session, "tabs", selected = input$go) })
    shiny::observeEvent(input$profile_country, { if (identical(input$tabs, "profile") && nzchar(input$profile_country %||% "")) focus(input$profile_country) }, ignoreInit = TRUE)

    # ---- the filtered data every tab reads ----
    F <- shiny::reactive({
      x <- res(); cp <- x$camp
      geo <- x$geo; gt <- if (!is.null(geo)) setNames(geo$geo_type, geo$key) else character(0)
      ok <- rep(TRUE, nrow(cp))
      if (length(input$country)) ok <- ok & cp$country %in% input$country
      if (!is.null(input$type) && input$type != "All") ok <- ok & unname(gt[cp$key]) %in% input$type
      if (!is.null(input$vaccine) && input$vaccine != "All") ok <- ok & cp$vaccine %in% input$vaccine
      ok[is.na(ok)] <- FALSE
      keep <- cp$key[ok]
      cp2 <- cp[ok, , drop = FALSE]; lg <- x$long[x$long$key %in% keep, , drop = FALSE]
      tri <- function(d, cc = "Country", cm = "Campaign", rr = "Round") paste(d[[cc]], d[[cm]], d[[rr]])
      rk <- paste(cp2$country, cp2$Response, cp2$Round_Add)
      cf <- function(d) { if (is.null(d) || !NROW(d)) return(d); d[tri(d) %in% rk, , drop = FALSE] }
      geo2 <- if (!is.null(geo)) geo[geo$key %in% keep, , drop = FALSE] else NULL
      pr <- x$pending$rounds; pd <- x$pending$districts; nc <- x$pending$not_conducted
      cc <- function(d) { if (is.null(d) || !NROW(d)) return(d); if (length(input$country)) d <- d[d$Country %in% input$country, , drop = FALSE]; d }
      vr <- x$virus; if (!is.null(vr) && length(input$country)) vr <- vr[vr$Country %in% input$country, , drop = FALSE]
      list(camp = cp2, long = lg, geo = geo2, pend_rounds = cc(pr), pend_dist = cc(pd), not_cond = cc(nc), compl = cf(x$completeness), virus = vr,
           active = length(input$country) > 0 || input$type != "All" || input$vaccine != "All")
    })
    latest <- shiny::reactive({
      e <- eng(); cp <- F()$camp
      d <- dplyr::ungroup(dplyr::slice_max(dplyr::group_by(dplyr::filter(cp, !small, !is.na(score)), country), date, n = 1, with_ties = FALSE))
      if (!nrow(d)) return(d)
      d$band <- e$band_of(d$score)
      ct <- res()$country; m <- match(d$country, ct$country)
      d$trend <- ct$trend[m]; d$change <- ct$change[m]; d$segment <- ct$segment[m]; d$failed <- ct$failed[m]; d$n_campaigns <- ct$n_campaigns[m]
      d
    })
    bandcol <- function(b) c(ER_COL$red, ER_COL$orange, ER_COL$gold, ER_COL$green)[as.integer(b)]

    # ---- Overview ----
    output$cards <- shiny::renderUI({
      cp <- F()$camp; lt <- latest(); vr <- F()$virus; pr <- F()$pend_rounds; gg <- F()$geo
      shiny::validate(shiny::need(nrow(cp) > 0, "No campaign round for these filters."))
      below <- sum(lt$score < 55, na.rm = TRUE); avg <- if (nrow(lt)) mean(lt$score, na.rm = TRUE) else NA_real_
      pend <- if (!is.null(pr) && NROW(pr)) sum(pr$`Pending districts`, na.rm = TRUE) else 0
      nid <- if (!is.null(gg)) sum(gg$geo_type == "NID") else 0; snid <- if (!is.null(gg)) sum(gg$geo_type == "sNID") else 0
      cov <- if (!is.null(vr) && NROW(vr)) { l <- sum(vr$located, na.rm = TRUE); if (l > 0) 100 * sum(vr$cov2 + vr$cov1, na.rm = TRUE) / l else NA_real_ } else NA_real_
      shiny::div(class = "er-grid",
        er_card(ns, "Campaign rounds", format(nrow(cp), big.mark = ","), sprintf("in <b>%d</b> countries", dplyr::n_distinct(cp$country)) |> shiny::HTML(), "#009ADE", go = "standards"),
        er_card(ns, "Average latest score", if (is.na(avg)) "n/a" else sprintf("%.0f%%", avg), shiny::HTML(sprintf("<b>%d</b> of %d countries below 55%%", below, nrow(lt))), if (is.na(avg)) "#C9CDC3" else bandcol(e_band(avg)), go = "overview", meter = avg),
        er_card(ns, "Pending admin data", format(pend, big.mark = ","), shiny::HTML(sprintf("districts in <b>%d</b> rounds", NROW(pr))), "#D9622B", go = "pending"),
        er_card(ns, "Geography", sprintf("%d NID | %d sNID", nid, snid), "rounds by provinces that took part", "#2F7F9E", go = "geography"),
        er_card(ns, "Outbreak countries", format(NROW(vr)), if (is.na(cov)) "no detection located" else shiny::HTML(sprintf("<b>%.0f%%</b> of located detections covered by a round", cov)), "#B83B5E", go = "virus", meter = cov))
    })
    e_band <- function(s) eng()$band_of(s)

    # Africa map: latest score by country; clicking a country opens its profile
    output$map <- plotly::renderPlotly({
      lt <- latest(); sh <- er_shape("countries"); e <- eng()
      shiny::validate(shiny::need(!is.null(sh), "The country shapes are not available."), shiny::need(nrow(lt) > 0, "No campaign for these filters."))
      sh$name <- e$nice_country(toupper(as.character(sh$ADM0_NAME)))
      ws <- toupper(as.character(sh$ADM0_NAME)) == "WESTERN SAHARA"
      sc <- sh[sh$name %in% lt$country & !ws, ]; bg <- sh[!(sh$name %in% lt$country) & !ws, ]
      sc <- sc[match(lt$country[lt$country %in% sc$name], sc$name), ]
      m <- lt[match(sc$name, lt$country), ]
      sc$hover <- sprintf("<b>%s</b><br>Latest score %.0f%% (%s)<br>%s round %s, %s<br>Trend: %s<br>Click to open the profile", sc$name, m$score, as.character(m$band), m$Response, m$Round_Add, format(m$date, "%d %b %Y"), ifelse(is.na(m$trend), "n/a", m$trend))
      sc$fill <- bandcol(m$band)
      p <- plotly::plot_ly(source = ns("map"))
      p <- plotly::add_sf(p, data = bg, color = I("#E6E9E3"), stroke = I("#FFFFFF"), span = I(0.6), hoverinfo = "none", showlegend = FALSE)
      if (any(ws)) p <- plotly::add_sf(p, data = sh[ws, ], color = I("#4D4D4D"), stroke = I("#595959"), span = I(0.6), hoverinfo = "none", showlegend = FALSE)
      for (i in seq_len(nrow(sc))) p <- plotly::add_sf(p, data = sc[i, ], color = I(sc$fill[i]), stroke = I("#FFFFFF"), span = I(0.8), text = sc$hover[i], hoverinfo = "text", hoveron = "fills", name = sc$name[i], showlegend = FALSE)
      p <- plotly::layout(p, xaxis = list(visible = FALSE, fixedrange = FALSE), yaxis = list(visible = FALSE, scaleanchor = "x", scaleratio = 1), margin = list(l = 0, r = 0, t = 0, b = 0), dragmode = "pan",
                          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
      p <- plotly::config(p, displayModeBar = FALSE, scrollZoom = TRUE)
      attr(p, "order") <- sc$name
      L$map_order <- c(rep(NA_character_, 1 + as.integer(any(ws))), sc$name)
      plotly::event_register(p, "plotly_click")
    })
    shiny::observeEvent(ev_click("map"), {
      ev <- ev_click("map"); k <- ev$curveNumber[1]
      cn <- if (!is.null(k) && !is.na(k)) L$map_order[k + 1] else NA
      if (!is.na(cn)) open_country(cn)
    })
    output$rank_ui <- shiny::renderUI({ d <- latest(); n <- nrow(d); plotly::plotlyOutput(ns("rank"), height = sprintf("%dpx", max(320, 60 + 30 * n))) })
    output$rank <- plotly::renderPlotly({
      d <- latest(); shiny::validate(shiny::need(nrow(d) > 0, "No campaign for these filters."))
      d <- d[order(d$score, d$country), ]; d$cf <- factor(d$country, levels = d$country)
      d$tip <- sprintf("<b>%s</b><br>Latest score %.0f%% (%s)<br>%s round %s<br>Trend: %s | Segment: %s<br>Indicators not met: %s", d$country, d$score, as.character(d$band), d$Response, d$Round_Add,
                       ifelse(is.na(d$trend), "n/a", d$trend), ifelse(is.na(d$segment), "n/a", d$segment), ifelse(is.na(d$failed) | !nzchar(d$failed), "none", d$failed))
      p <- plotly::plot_ly(d, x = ~score, y = ~cf, type = "bar", orientation = "h", marker = list(color = bandcol(d$band)), text = ~sprintf("%.0f%%", score), textposition = "outside", hovertext = ~tip, hoverinfo = "text", source = ns("rank"))
      p <- plotly::layout(p, xaxis = list(range = c(0, 112), title = "", ticksuffix = "%", gridcolor = "#EEF2EE", fixedrange = TRUE), yaxis = list(title = "", automargin = TRUE, fixedrange = TRUE),
                          margin = list(l = 10, r = 10, t = 10, b = 30), shapes = lapply(c(40, 55, 75), function(v) list(type = "line", x0 = v, x1 = v, y0 = 0, y1 = 1, yref = "paper", line = list(color = "#B0B8B2", width = 1, dash = "dot"))))
      p <- plotly::config(p, displayModeBar = FALSE)
      plotly::event_register(p, "plotly_click")
    })
    shiny::observeEvent(ev_click("rank"), { ev <- ev_click("rank"); open_country(as.character(ev$y[1])) })

    std_rows <- shiny::reactive({
      lg <- F()$long; lg <- lg[lg$evaluable & !lg$small, , drop = FALSE]; lg
    })
    std_sum <- shiny::reactive({
      e <- eng(); lg <- std_rows(); if (!nrow(lg)) return(NULL)
      lg <- lg[lg$id %in% c("LQ1", "COV1", "LQ2", "DQ1") & lg$result != "N/E", ]
      s <- dplyr::summarise(dplyr::group_by(lg, id), n = dplyr::n(), met = sum(result == "Yes"), .groups = "drop")
      s$label <- e$IND$label[match(s$id, e$IND$id)]; s$pct <- 100 * s$met / s$n; s[order(s$pct), ]
    })
    output$std_bar <- plotly::renderPlotly({
      s <- std_sum(); shiny::validate(shiny::need(!is.null(s) && nrow(s) > 0, "No evaluable round for these filters."))
      s$lf <- factor(s$label, levels = s$label)
      s$tip <- sprintf("<b>%s</b><br>%d of %d rounds met the standard (%.0f%%)", s$label, s$met, s$n, s$pct)
      p <- plotly::plot_ly(s, x = ~pct, y = ~lf, type = "bar", orientation = "h", marker = list(color = ifelse(s$pct >= 75, ER_COL$green, ifelse(s$pct >= 50, ER_COL$gold, ER_COL$red))),
                           text = ~sprintf("%.0f%% (%d/%d)", pct, met, n), textposition = "outside", hovertext = ~tip, hoverinfo = "text")
      p <- plotly::layout(p, xaxis = list(range = c(0, 120), ticksuffix = "%", title = "", gridcolor = "#EEF2EE", fixedrange = TRUE), yaxis = list(title = "", automargin = TRUE, fixedrange = TRUE), margin = list(l = 10, r = 10, t = 10, b = 30))
      plotly::config(p, displayModeBar = FALSE)
    })
    output$messages <- shiny::renderUI({
      if (F()$active) return(shiny::div(class = "er-hint", "Key messages describe the whole region: clear the filters to read them."))
      ms <- res()$messages; if (!length(ms)) return(NULL)
      shiny::tagList(lapply(ms, function(m) shiny::div(class = "er-msg", shiny::tags$b(m$title), shiny::tags$br(), shiny::tags$span(m$body))))
    })

    # ---- Standards by round ----
    rounds_df <- shiny::reactive({
      e <- eng(); d <- std_rows(); if (!nrow(d)) return(NULL)
      base <- dplyr::distinct(d, key, country, Response, Round_Add, date, vac_all)
      w <- tidyr::pivot_wider(dplyr::select(d, key, id, value, result), names_from = id, values_from = c(value, result), names_glue = "{id}_{.value}")
      b <- dplyr::arrange(dplyr::left_join(base, w, by = "key"), country, date)
      g <- function(n) if (n %in% names(b)) b[[n]] else NA
      data.frame(Country = b$country, Campaign = b$Response, Round = b$Round_Add, Date = b$date, `Children vaccinated (admin data)` = b$vac_all,
                 `Districts conducted LQAS based on the scope %` = round(g("LQ1_value"), 1), `LQAS conducted: result` = g("LQ1_result"),
                 `IM districts at 95% or more, %` = round(g("COV1_value"), 1), `IM districts: result` = g("COV1_result"),
                 `LQAS accepted %` = round(g("LQ2_value"), 1), `LQAS accepted: result` = g("LQ2_result"),
                 `Median days to report` = g("DQ1_value"), `Timely reporting: result` = g("DQ1_result"), check.names = FALSE, stringsAsFactors = FALSE)
    })
    output$std_ui <- shiny::renderUI({ n <- NROW(rounds_df()); plotly::plotlyOutput(ns("std_plot"), height = sprintf("%dpx", max(360, 150 + 30 * n))) })
    output$std_plot <- plotly::renderPlotly({
      e <- eng(); d <- std_rows(); shiny::validate(shiny::need(nrow(d) > 0, "No evaluable round for these filters."))
      d$row <- er_row_label(d$country, d$Round_Add, d$date, d$Response)
      rows <- unique(d$row[order(d$country, d$date)])
      cfg <- e$CFG; ids <- c("LQ1", "COV1", "LQ2", "DQ1"); thr <- c(LQ1 = cfg$lqas_scope_min, COV1 = cfg$share_ge95_std, LQ2 = cfg$lqas_pass_std, DQ1 = cfg$delay_max_days)
      ttl <- c(LQ1 = "LQAS conducted vs scope (%)", COV1 = "IM districts at 95%+ (%)", LQ2 = "LQAS accepted (%)", DQ1 = "Median days to report")
      cols <- c(Yes = ER_COL$green, No = ER_COL$red, `N/E` = "#C9CDC3")
      mk <- function(id, first) {
        dd <- d[d$id == id, ]; dd$xv <- if (id == "DQ1") pmin(pmax(dd$value, 0), 60) else dd$value
        dd$tip <- sprintf("<b>%s</b><br>%s<br>%s: %s<br>Result: %s", dd$row, dd$Response, e$IND$label[match(id, e$IND$id)], ifelse(is.na(dd$value), "no data", ifelse(id == "DQ1", paste(round(dd$value), "days"), sprintf("%.0f%%", dd$value))), dd$result)
        dd$rowf <- factor(dd$row, levels = rev(rows)); dd$result <- factor(dd$result, levels = c("Yes", "No", "N/E"))
        p <- plotly::plot_ly(dd, x = ~xv, y = ~rowf, type = "scatter", mode = "markers", color = ~result, colors = cols, marker = list(size = 12, line = list(color = "#fff", width = 1)), hovertext = ~tip, hoverinfo = "text", showlegend = first, legendgroup = "res", source = ns("std"))
        plotly::layout(p, xaxis = list(title = ttl[[id]], range = if (id == "DQ1") c(0, 66) else c(0, 110), gridcolor = "#EEF2EE", zeroline = FALSE, fixedrange = TRUE), yaxis = list(title = "", automargin = TRUE, fixedrange = TRUE, categoryorder = "array", categoryarray = rev(rows)),
                       shapes = list(list(type = "line", x0 = thr[[id]], x1 = thr[[id]], y0 = 0, y1 = 1, yref = "paper", line = list(color = ER_COL$navy, width = 1.5, dash = "dash"))))
      }
      pl <- lapply(seq_along(ids), function(i) mk(ids[i], i == 1))
      vac <- unique(d[, c("row", "vac_all", "Response")]); vac$rowf <- factor(vac$row, levels = rev(rows))
      vp <- plotly::plot_ly(vac, x = ~vac_all, y = ~rowf, type = "bar", orientation = "h", marker = list(color = "#9DB9BE"), hovertext = ~sprintf("<b>%s</b><br>Children vaccinated (admin): %s", row, format(round(vac_all), big.mark = ",")), hoverinfo = "text", showlegend = FALSE)
      vp <- plotly::layout(vp, xaxis = list(title = "Children vaccinated", gridcolor = "#EEF2EE", fixedrange = TRUE), yaxis = list(title = "", categoryorder = "array", categoryarray = rev(rows), fixedrange = TRUE))
      p <- plotly::subplot(c(pl, list(vp)), nrows = 1, shareY = TRUE, titleX = TRUE, margin = 0.012)
      p <- plotly::layout(p, legend = list(orientation = "h", x = 0, y = 1.08), margin = list(l = 10, r = 10, t = 30, b = 50))
      p <- plotly::config(p, displayModeBar = FALSE)
      L$std_lookup <- unique(d[, c("row", "country", "Response", "Round_Add")])
      plotly::event_register(p, "plotly_click")
    })
    shiny::observeEvent(ev_click("std"), {
      ev <- ev_click("std"); lk <- L$std_lookup; i <- match(as.character(ev$y[1]), lk$row)
      if (!is.na(i)) { sel_round(list(country = lk$country[i], campaign = lk$Response[i], round = lk$Round_Add[i])); open_country(lk$country[i]) }
    })
    output$std_tbl <- DT::renderDT(er_dt(rounds_df(), result_cols = grep(": result$", names(rounds_df()), value = TRUE), select = "single"))
    shiny::observeEvent(input$std_tbl_rows_selected, { r <- rounds_df()[input$std_tbl_rows_selected, ]; sel_round(list(country = r$Country, campaign = r$Campaign, round = r$Round)); open_country(r$Country) })
    country_df <- shiny::reactive({ lt <- latest(); if (!nrow(lt)) return(NULL); lt <- lt[order(-lt$score), ]
      data.frame(Country = lt$country, `Latest score` = lt$score, Band = as.character(lt$band), Trend = lt$trend, Change = lt$change, `Latest campaign` = lt$Response, Round = lt$Round_Add, `Latest date` = lt$date,
                 Segment = lt$segment, `Indicators not met (latest)` = lt$failed, check.names = FALSE, stringsAsFactors = FALSE) })
    output$country_tbl <- DT::renderDT(er_dt(country_df(), select = "single"))
    shiny::observeEvent(input$country_tbl_rows_selected, { r <- country_df()[input$country_tbl_rows_selected, ]; open_country(r$Country) })

    # ---- Campaign geography ----
    geo_df <- shiny::reactive({ x <- res(); g <- F()$geo; if (is.null(g) || !NROW(g)) return(NULL); cp <- F()$camp
      d <- dplyr::arrange(dplyr::inner_join(dplyr::select(cp, key, Country = country, Campaign = Response, Round = Round_Add, Start = date), g, by = "key"), Country, Campaign, Round)
      data.frame(Country = d$Country, Campaign = d$Campaign, Round = d$Round, `Round start` = d$Start, `Type (geography)` = ifelse(d$geo_type == "", "not verified", d$geo_type), `Provinces in the country` = d$provinces_total,
                 `Provinces that took part` = d$provinces_took_part, `Share %` = round(100 * d$share), `Districts in the data` = d$districts_in_data, `Districts found on the map` = d$districts_matched,
                 `Type named in the campaign code` = eng()$siatype(d$Campaign), `Provinces not covered` = d$provinces_not_covered, check.names = FALSE, stringsAsFactors = FALSE) })
    output$geo_note <- shiny::renderUI({
      g <- F()$geo; if (is.null(g) || !NROW(g)) return(shiny::div(class = "alert alert-warning", "The geography could not be determined for these filters."))
      shiny::tags$p(class = "er-hint", sprintf("%d rounds: %d NID (every province of the country took part), %d sNID (some provinces), %d not verified. The type is decided from the provinces, not from the campaign code.", nrow(g), sum(g$geo_type == "NID"), sum(g$geo_type == "sNID"), sum(g$geo_type == "")))
    })
    output$geo_ui <- shiny::renderUI({ n <- NROW(geo_df()); plotly::plotlyOutput(ns("geo_bar"), height = sprintf("%dpx", max(330, 80 + 26 * n))) })
    output$geo_bar <- plotly::renderPlotly({
      d <- geo_df(); shiny::validate(shiny::need(!is.null(d), "No geography for these filters."))
      d$row <- er_row_label(d$Country, d$Round, d$`Round start`, d$Campaign); d <- d[order(d$Country, d$`Round start`, decreasing = TRUE), ]; d$rowf <- factor(d$row, levels = unique(d$row))
      d$col <- ifelse(d$`Type (geography)` == "NID", ER_COL$blue, ifelse(d$`Type (geography)` == "sNID", ER_COL$orange, ER_COL$grey))
      d$tip <- sprintf("<b>%s</b><br>%s<br>%s: %d of %d provinces (%s%%)<br>Not covered: %s", d$row, d$Campaign, d$`Type (geography)`, d$`Provinces that took part`, d$`Provinces in the country`, d$`Share %`, ifelse(nzchar(d$`Provinces not covered`), d$`Provinces not covered`, "none"))
      p <- plotly::plot_ly(d, x = ~`Share %`, y = ~rowf, type = "bar", orientation = "h", marker = list(color = d$col), text = ~paste0(`Share %`, "%"), textposition = "outside", hovertext = ~tip, hoverinfo = "text", source = ns("geo"))
      p <- plotly::layout(p, xaxis = list(range = c(0, 115), ticksuffix = "%", title = "", gridcolor = "#EEF2EE", fixedrange = TRUE), yaxis = list(title = "", automargin = TRUE, fixedrange = TRUE), margin = list(l = 10, r = 10, t = 10, b = 30))
      L$geo_lookup <- d[, c("row", "Country", "Campaign", "Round")]
      plotly::event_register(plotly::config(p, displayModeBar = FALSE), "plotly_click")
    })
    shiny::observeEvent(ev_click("geo"), {
      ev <- ev_click("geo"); lk <- L$geo_lookup; i <- match(as.character(ev$y[1]), lk$row)
      if (!is.na(i)) sel_round(list(country = lk$Country[i], campaign = lk$Campaign[i], round = lk$Round[i]))
    })
    output$geo_tbl <- DT::renderDT(er_dt(geo_df(), select = "single"))
    shiny::observeEvent(input$geo_tbl_rows_selected, { r <- geo_df()[input$geo_tbl_rows_selected, ]; sel_round(list(country = r$Country, campaign = r$Campaign, round = r$Round)) })
    # the provinces of one round on a map (took part / not covered)
    prov_map <- function(r, height = NULL) {
      sh <- er_shape("provinces"); e <- eng(); g <- geo_df()
      if (is.null(sh) || is.null(g) || is.null(r)) return(er_empty_plot("Select a round (click a bar or a row)."))
      row <- g[g$Country == r$country & g$Campaign == r$campaign & g$Round == r$round, ]
      if (!nrow(row)) return(er_empty_plot("No geography for this round."))
      sh$cn <- e$nice_country(toupper(as.character(sh$ADM0_NAME))); s <- sh[sh$cn == r$country, ]
      if (!nrow(s)) return(er_empty_plot("Provinces not found on the map."))
      nc <- trimws(strsplit(row$`Provinces not covered`, ";")[[1]]); s$took <- !(as.character(s$ADM1_NAME) %in% nc)
      s$hover <- sprintf("<b>%s</b><br>%s", s$ADM1_NAME, ifelse(s$took, "took part", "did not take part"))
      p <- plotly::plot_ly()
      for (i in seq_len(nrow(s))) p <- plotly::add_sf(p, data = s[i, ], color = I(if (s$took[i]) ER_COL$blue else "#E6E9E3"), stroke = I("#FFFFFF"), span = I(0.8), text = s$hover[i], hoverinfo = "text", hoveron = "fills", showlegend = FALSE)
      p <- er_add_labels(p, s, tools::toTitleCase(tolower(as.character(s$ADM1_NAME))), ifelse(s$took, "took part", "not covered"), fill = ifelse(s$took, ER_COL$blue, "#E6E9E3"), size = 8)
      p <- plotly::layout(p, xaxis = list(visible = FALSE), yaxis = list(visible = FALSE, scaleanchor = "x", scaleratio = 1), margin = list(l = 0, r = 0, t = 0, b = 0), height = height, paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
      plotly::config(p, displayModeBar = FALSE)
    }
    output$geo_round_head <- shiny::renderUI({ r <- sel_round(); if (is.null(r)) shiny::tags$p(class = "er-hint", "Click a bar or a row to choose a round.") else shiny::tags$p(class = "er-hint", shiny::tags$b(paste(r$country, "|", r$round)), paste("|", r$campaign), " (blue = took part, grey = did not take part)") })
    output$geo_map <- plotly::renderPlotly(prov_map(sel_round()))

    # ---- Pending admin data ----
    output$pend_note <- shiny::renderUI({
      p <- res()$pending; if (is.null(p)) return(shiny::div(class = "alert alert-warning", "The pending admin data could not be built."))
      shiny::tags$p(class = "er-hint", sprintf("Districts in the scope of a round that has started (as of %s) with no administrative record, or a record without the number vaccinated.", format(p$asof, "%d %b %Y")))
    })
    pend_df <- shiny::reactive({ d <- F()$pend_rounds; if (is.null(d) || !NROW(d)) NULL else d })
    output$pend_ui <- shiny::renderUI({ n <- NROW(pend_df()); plotly::plotlyOutput(ns("pend_bar"), height = sprintf("%dpx", max(280, 90 + 36 * n))) })
    output$pend_bar <- plotly::renderPlotly({
      d <- pend_df(); shiny::validate(shiny::need(!is.null(d), "No round with pending districts for these filters."))
      d <- d[order(d$`Days since start`), ]; d$row <- er_row_label(d$Country, d$Round, d$`Round start`, d$Campaign); d$rowf <- factor(d$row, levels = d$row)
      mk <- function(p, col, nm, lab) plotly::add_trace(p, x = d[[col]], y = d$rowf, name = nm, type = "bar", orientation = "h", marker = list(color = lab), hovertext = sprintf("<b>%s</b><br>%s<br>%s: %d of %d districts<br>Started %s (%d days ago)", d$row, d$Campaign, nm, d[[col]], d$`Districts in scope`, format(d$`Round start`, "%d %b %Y"), d$`Days since start`), hoverinfo = "text")
      p <- plotly::plot_ly(source = ns("pend")); p <- mk(p, "Reported", "Reported", "#9DB9BE"); p <- mk(p, "Record without vaccinated figure", "Record without vaccinated figure", ER_COL$gold); p <- mk(p, "No admin record", "No admin record", ER_COL$orange)
      p <- plotly::layout(p, barmode = "stack", xaxis = list(title = "Districts in scope", gridcolor = "#EEF2EE", fixedrange = TRUE), yaxis = list(title = "", automargin = TRUE, fixedrange = TRUE), legend = list(orientation = "h", x = 0, y = 1.12), margin = list(l = 10, r = 10, t = 30, b = 40))
      L$pend_lookup <- d[, c("row", "Country", "Campaign", "Round")]
      plotly::event_register(plotly::config(p, displayModeBar = FALSE), "plotly_click")
    })
    shiny::observeEvent(ev_click("pend"), {
      ev <- ev_click("pend"); lk <- L$pend_lookup; i <- match(as.character(ev$y[1]), lk$row)
      if (!is.na(i)) sel_pend(list(country = lk$Country[i], campaign = lk$Campaign[i], round = lk$Round[i]))
    })
    pend_dist_df <- shiny::reactive({
      d <- F()$pend_dist; if (is.null(d) || !NROW(d)) return(NULL); s <- sel_pend()
      if (!is.null(s)) d <- d[d$Country == s$country & d$Campaign == s$campaign & d$Round == s$round, , drop = FALSE]
      d
    })
    output$pend_dist_head <- shiny::renderUI({ s <- sel_pend(); shiny::tags$p(class = "er-hint", if (is.null(s)) "All pending districts of the filtered rounds. Click a bar above to list one round." else shiny::tagList(shiny::tags$b(paste(s$country, "|", s$round)), paste("|", s$campaign), shiny::actionLink(ns("pend_all"), " (show all rounds)"))) })
    shiny::observeEvent(input$pend_all, sel_pend(NULL))
    output$pend_dist <- DT::renderDT(er_dt(pend_dist_df(), height = "320px"))
    compl_df <- shiny::reactive({ d <- F()$compl; if (is.null(d) || !NROW(d)) return(NULL); if (isTRUE(input$compl_check)) d <- d[nzchar(d$`To check`), , drop = FALSE]; d })
    output$compl_tbl <- DT::renderDT(er_dt(compl_df()))
    output$pend_nc <- DT::renderDT(er_dt(F()$not_cond, height = "300px"))

    # ---- Virus detections ----
    output$virus_note <- shiny::renderUI({
      v <- res()$virus; if (is.null(v) || !NROW(v)) return(shiny::div(class = "alert alert-warning", "No virus detection file in the dashboard inputs: the virus view is left out."))
      shiny::tags$p(class = "er-hint", sprintf("%d outbreak countries (a circulating vaccine-derived or wild virus detected from %s to %s). Covered = a round of the right vaccine started in the detection's district after its onset; it does not tell whether the child was reached. Shown beside the scores, not scored. The virus views follow the country filter and the Recompute period; campaign type and vaccine do not apply to them.", nrow(v), format(attr(v, "from_onset") + 1, "%d %b %Y"), format(attr(v, "last_onset"), "%d %b %Y")))
    })
    output$vc_note <- shiny::renderUI({
      v <- res()$virus; if (is.null(v) || !NROW(v)) return(shiny::div(class = "alert alert-warning", "No virus detection file in the dashboard inputs: the virus view is left out."))
      shiny::tags$p(class = "er-hint", sprintf("%d outbreak countries (a circulating vaccine-derived or wild virus detected from %s to %s). Covered = a round of the right vaccine started in the detection's district after its onset; it does not tell whether the child was reached. Shown beside the scores, not scored. The virus views follow the country filter and the Recompute period; campaign type and vaccine do not apply to them.", nrow(v), format(attr(v, "from_onset") + 1, "%d %b %Y"), format(attr(v, "last_onset"), "%d %b %Y")))
    })
    output$virus_ui <- shiny::renderUI({ n <- NROW(F()$virus); plotly::plotlyOutput(ns("virus_bar"), height = sprintf("%dpx", max(300, 110 + 32 * n))) })
    output$virus_bar <- plotly::renderPlotly({
      v <- F()$virus; shiny::validate(shiny::need(!is.null(v) && NROW(v) > 0, "No outbreak country for these filters."))
      v <- v[order(v$det), ]; v$cf <- factor(v$Country, levels = v$Country)
      p <- plotly::plot_ly(source = ns("virus"))
      seg <- list(c("cov2", "Covered by 2 or more rounds", ER_COL$navy), c("cov1", "Covered by 1 round", ER_COL$blue), c("notcov", "Not covered yet", ER_COL$orange), c("unk", "District not found in admin data", ER_COL$grey))
      for (s in seg) p <- plotly::add_trace(p, x = v[[s[1]]], y = v$cf, name = s[2], type = "bar", orientation = "h", marker = list(color = s[3]),
                                           hovertext = sprintf("<b>%s</b><br>%s: %d of %d detections<br>Latest score: %s", v$Country, s[2], v[[s[1]]], v$det, ifelse(is.na(v$score), "n/a", sprintf("%.0f%%", v$score))), hoverinfo = "text")
      p <- plotly::layout(p, barmode = "stack", xaxis = list(title = "Detections", gridcolor = "#EEF2EE", fixedrange = TRUE), yaxis = list(title = "", automargin = TRUE, fixedrange = TRUE), legend = list(orientation = "h", x = 0, y = 1.1), margin = list(l = 10, r = 10, t = 30, b = 40),
                          annotations = lapply(seq_len(nrow(v)), function(i) list(x = v$det[i], y = as.character(v$cf[i]), text = sprintf(" %d", v$det[i]), xanchor = "left", showarrow = FALSE, font = list(size = 12))))
      plotly::event_register(plotly::config(p, displayModeBar = FALSE), "plotly_click")
    })
    shiny::observeEvent(ev_click("virus"), {
      ev <- ev_click("virus"); cn <- as.character(ev$y[1])
      if (nzchar(cn)) { shiny::updateSelectInput(session, "tl_country", selected = cn); shiny::updateTabsetPanel(session, "tabs", selected = "vcovered"); shiny::updateTabsetPanel(session, "vc_sub", selected = "Provincial timeline") }
    })
    virus_df <- shiny::reactive({ v <- F()$virus; if (is.null(v) || !NROW(v)) NULL else eng()$virus_sheet_table(v) })
    output$virus_tbl <- DT::renderDT(er_dt(virus_df(), height = "300px", select = "single"))
    shiny::observeEvent(input$virus_tbl_rows_selected, { r <- virus_df()[input$virus_tbl_rows_selected, ]; shiny::updateSelectInput(session, "tl_country", selected = r$Country); shiny::updateTabsetPanel(session, "tabs", selected = "vcovered"); shiny::updateTabsetPanel(session, "vc_sub", selected = "Provincial timeline") })
    tl_data <- function(cn) { if (is.null(cn) || !nzchar(cn)) return(NULL); tryCatch(eng()$virus_timeline(res()$vir, res()$adm, cn), error = function(e) NULL) }
    timeline_plot <- function(cn, from_year = 2023, show = c("det", "rnd"), viruses = NULL, height = NULL) {
      tl <- tl_data(cn); if (is.null(tl)) return(er_empty_plot("No detection with a province for this country."))
      v <- tl$v; a <- tl$a; provs <- tl$provs; lo <- as.Date(sprintf("%s-01-01", from_year))
      v <- v[v$onset >= lo, , drop = FALSE]; a <- a[a$SIA_date >= lo, , drop = FALSE]
      if (length(viruses)) v <- v[v$virus %in% viruses, , drop = FALSE]
      p <- plotly::plot_ly()
      if ("rnd" %in% show) for (cl in intersect(names(ER_VACC_COL), unique(a$cls))) { z <- a[a$cls == cl, ]
        p <- plotly::add_trace(p, x = z$SIA_date, y = z$prov, type = "scatter", mode = "markers", name = paste("Round:", cl), marker = list(symbol = "line-ns-open", size = 13, color = ER_VACC_COL[[cl]], line = list(width = 2.2, color = ER_VACC_COL[[cl]])),
                               hovertext = sprintf("<b>%s</b><br>Round start %s<br>Vaccine: %s", z$prov, format(z$SIA_date, "%d %b %Y"), cl), hoverinfo = "text") }
      if ("det" %in% show) for (vt in unique(v$virus)) { z <- v[v$virus == vt, ]; col <- if (vt %in% names(ER_VIRUS_COL)) ER_VIRUS_COL[[vt]] else "#7a7a7a"
        p <- plotly::add_trace(p, x = z$onset, y = z$prov, type = "scatter", mode = "markers", name = vt, marker = list(size = 8, color = col, opacity = 0.85, line = list(color = "#fff", width = 0.5)),
                               hovertext = sprintf("<b>%s</b><br>Onset %s<br>%s (%s)<br>Round after the onset: %s", z$prov, format(z$onset, "%d %b %Y"), vt, z$source, ifelse(z$rounds_after == "", "district not found", ifelse(z$rounds_after == "0", "none yet", z$rounds_after))), hoverinfo = "text") }
      yrs <- seq(as.integer(from_year), as.integer(format(max(c(v$onset, a$SIA_date, Sys.Date() - 3650), na.rm = TRUE), "%Y")))
      shp <- lapply(yrs[(yrs %% 2) == (yrs[1] %% 2)], function(y) list(type = "rect", xref = "x", yref = "paper", x0 = sprintf("%d-01-01", y), x1 = sprintf("%d-12-31", y), y0 = 0, y1 = 1, fillcolor = "rgba(150,170,190,0.12)", line = list(width = 0), layer = "below"))
      p <- plotly::layout(p, xaxis = list(title = "", gridcolor = "#EEF2EE", rangeslider = list(visible = FALSE)), yaxis = list(title = "", categoryorder = "array", categoryarray = rev(provs), automargin = TRUE, gridcolor = "#EEF2EE"), shapes = shp,
                          legend = list(orientation = "v"), margin = list(l = 10, r = 10, t = 10, b = 40), height = height, hovermode = "closest")
      plotly::config(p, displaylogo = FALSE, modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"))
    }
    output$tl_ui <- shiny::renderUI({ tl <- tl_data(input$tl_country); n <- if (is.null(tl)) 8 else length(tl$provs); plotly::plotlyOutput(ns("tl_plot"), height = sprintf("%dpx", max(380, 120 + 22 * n))) })
    output$tl_plot <- plotly::renderPlotly({ shiny::req(input$tl_country); timeline_plot(input$tl_country, input$tl_from %||% 2023, input$tl_show, input$tl_virus) })
    # the same chart as in the review report (ggplot), shown first in the Virus covered tab
    vt_gg <- shiny::reactive({ cn <- input$vt_country; shiny::req(cn, nzchar(cn)); tl <- tl_data(cn); if (is.null(tl)) NULL else eng()$ch_virus_timeline(tl, cn) })
    output$vt_ui <- shiny::renderUI({
      cn <- input$vt_country; tl <- if (is.null(cn) || !nzchar(cn)) NULL else tl_data(cn)
      if (is.null(tl)) return(shiny::tags$p(class = "er-hint", "No detection with a province for this country."))
      shiny::plotOutput(ns("vt_plot"), height = sprintf("%dpx", round(max(360, (0.36 * length(tl$provs) + 2.2) * 90))))
    })
    output$vt_plot <- shiny::renderPlot({ g <- vt_gg(); shiny::req(g); g }, res = 96)
    shiny::observeEvent(input$tl_country, { if (!identical(input$vt_country, input$tl_country)) shiny::updateSelectInput(session, "vt_country", selected = input$tl_country) }, ignoreInit = TRUE)
    shiny::observeEvent(input$vt_country, { if (!identical(input$vt_country, input$tl_country)) shiny::updateSelectInput(session, "tl_country", selected = input$vt_country) }, ignoreInit = TRUE)

    # ---- Country profile (the drill-down page) ----
    prof <- shiny::reactive({ cn <- input$profile_country; shiny::req(nzchar(cn %||% "")); cn })
    output$profile_head <- shiny::renderUI({
      shiny::div(class = "er-crumb", shiny::tags$a(onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("go"), if (ER_SHOW_OVERVIEW) "overview" else "standards"), "Region"), shiny::HTML(" &rsaquo; "), shiny::tags$b(input$profile_country %||% "choose a country"))
    })
    output$profile_body <- shiny::renderUI({
      cn <- prof(); lt <- latest(); r <- lt[lt$country == cn, ]
      cp <- F()$camp[F()$camp$country == cn, ]
      if (!nrow(cp)) return(shiny::div(class = "er-empty", "No campaign round of this country for the current filters."))
      geo <- geo_df(); gc <- if (!is.null(geo)) geo[geo$Country == cn, ] else NULL
      pend <- F()$pend_rounds; pend <- if (!is.null(pend)) pend[pend$Country == cn, ] else NULL
      vr <- F()$virus; vr <- if (!is.null(vr)) vr[vr$Country == cn, ] else NULL
      band_html <- if (nrow(r)) shiny::HTML(sprintf("<span class='er-badge' style='background:%s'>%s</span> &nbsp; %s", bandcol(r$band), as.character(r$band), ifelse(is.na(r$trend), "", r$trend))) else ""
      shiny::tagList(
        shiny::div(class = "er-grid",
          er_card(ns, "Latest score", if (nrow(r)) sprintf("%.0f%%", r$score) else "n/a", band_html, if (nrow(r)) bandcol(r$band) else "#C9CDC3", meter = if (nrow(r)) r$score else NULL),
          er_card(ns, "Campaign rounds", nrow(cp), sprintf("%s", paste(unique(cp$Response), collapse = ", ")), "#009ADE"),
          er_card(ns, "Geography", if (!is.null(gc) && nrow(gc)) paste(table(gc$`Type (geography)`)[c("NID", "sNID")][!is.na(table(gc$`Type (geography)`)[c("NID", "sNID")])], names(table(gc$`Type (geography)`))[names(table(gc$`Type (geography)`)) %in% c("NID", "sNID")], collapse = " | ") else "n/a", "rounds by provinces that took part", "#2F7F9E"),
          er_card(ns, "Pending admin data", if (!is.null(pend) && nrow(pend)) format(sum(pend$`Pending districts`)) else "0", "districts still without a record", "#D9622B"),
          er_card(ns, "Virus detections", if (!is.null(vr) && nrow(vr)) format(vr$det) else "none", if (!is.null(vr) && nrow(vr)) shiny::HTML(sprintf("<b>%s</b> covered by a round, <b>%s</b> not yet", vr$cov2 + vr$cov1, vr$notcov)) else "no outbreak in the period", "#B83B5E")),
        shiny::tabsetPanel(id = ns("prof_sub"), type = "pills",
          shiny::tabPanel("Rounds and standards", shiny::br(),
            shiny::div(class = "er-panel", shiny::tags$h4("Rounds of the country"), shiny::tags$p(class = "er-hint", "Click a round to see its standards, its provinces and its pending districts."), DT::DTOutput(ns("prof_rounds")), er_dlbar(ns, "profrounds", NULL, "country_rounds_and_standards")),
            shiny::uiOutput(ns("round_detail"))),
          shiny::tabPanel("Geography", shiny::br(), shiny::div(class = "er-panel", shiny::tags$h4("Provinces that took part"), shiny::tags$p(class = "er-hint", "Choose a round in the previous tab; the latest round is shown by default."), plotly::plotlyOutput(ns("prof_map"), height = "460px"), er_dlbar(ns, "profmap", "prof_map", "country_provinces_map"))),
          shiny::tabPanel("Pending data", shiny::br(), shiny::div(class = "er-panel", shiny::tags$h4("Districts still pending"), DT::DTOutput(ns("prof_pend")), er_dlbar(ns, "profpend", NULL, "country_pending_districts"))),
          shiny::tabPanel("Virus timeline", shiny::br(), shiny::div(class = "er-panel", shiny::tags$h4("Provincial timeline"), plotly::plotlyOutput(ns("prof_tl"), height = "560px"), er_dlbar(ns, "proftl", "prof_tl", "country_provincial_timeline")))))
    })
    prof_rounds_df <- shiny::reactive({ d <- rounds_df(); if (is.null(d)) NULL else d[d$Country == prof(), , drop = FALSE] })
    output$prof_rounds <- DT::renderDT(er_dt(prof_rounds_df(), result_cols = grep(": result$", names(prof_rounds_df() %||% data.frame()), value = TRUE), height = "260px", select = "single"))
    shiny::observeEvent(input$prof_rounds_rows_selected, { r <- prof_rounds_df()[input$prof_rounds_rows_selected, ]; sel_round(list(country = r$Country, campaign = r$Campaign, round = r$Round)) })
    cur_round <- shiny::reactive({
      s <- sel_round(); cn <- prof()
      if (!is.null(s) && identical(s$country, cn)) return(s)
      d <- prof_rounds_df(); if (is.null(d) || !nrow(d)) return(NULL); d <- d[order(d$Date, decreasing = TRUE), ][1, ]; list(country = cn, campaign = d$Campaign, round = d$Round)
    })
    output$round_detail <- shiny::renderUI({
      s <- cur_round(); if (is.null(s)) return(NULL); e <- eng()
      lg <- F()$long; lg <- lg[lg$country == s$country & lg$Response == s$campaign & lg$Round_Add == s$round, , drop = FALSE]
      tiles <- lapply(c("LQ1", "COV1", "LQ2", "DQ1", "DQ2"), function(i) { z <- lg[lg$id == i, ]; if (!nrow(z)) return(NULL)
        col <- c(Yes = ER_COL$green, No = ER_COL$red)[z$result[1]]; if (is.na(col)) col <- "#C9CDC3"
        val <- if (is.na(z$value[1])) "no data" else if (i == "DQ1") paste(round(z$value[1]), "days") else if (i == "DQ2") z$result[1] else sprintf("%.0f%%", z$value[1])
        shiny::div(class = "er-stdtile", style = sprintf("--c:%s;", col), shiny::div(class = "t", e$IND$label[match(i, e$IND$id)]), shiny::div(class = "v", val), shiny::div(class = "er-sub", z$result[1], " | ", z$standard_text[1])) })
      pd <- F()$pend_dist; pd <- if (!is.null(pd)) pd[pd$Country == s$country & pd$Campaign == s$campaign & pd$Round == s$round, ] else NULL
      shiny::div(class = "er-panel", shiny::tags$h4(style = "text-transform:none;", sprintf("Round detail: %s | %s", s$round, s$campaign)), shiny::div(class = "er-std", tiles),
                 shiny::tags$p(class = "er-hint", style = "margin-top:10px;", if (!is.null(pd) && nrow(pd)) sprintf("%d districts of this round are still pending (see the Pending data tab).", nrow(pd)) else "No pending district for this round."))
    })
    output$prof_map <- plotly::renderPlotly(prov_map(cur_round()))
    output$prof_pend <- DT::renderDT({ d <- pend_dist_df_all(); er_dt(if (is.null(d)) NULL else d[d$Country == prof(), , drop = FALSE], height = "340px") })
    pend_dist_df_all <- shiny::reactive(F()$pend_dist)
    output$prof_tl <- plotly::renderPlotly({ cn <- prof(); v <- res()$virus; shiny::validate(shiny::need(!is.null(v) && cn %in% v$Country, "No outbreak detection for this country in the period.")); timeline_plot(cn, 2023, c("det", "rnd"), NULL) })

    # ====================================================================== new views and every download ======================================================================
    filt_note <- shiny::reactive({
      x <- res(); paste0("Period ", format(x$from, "%d %b %Y"), " to ", format(x$to, "%d %b %Y"), " | countries: ", if (length(input$country)) paste(input$country, collapse = ", ") else "all",
                         " | type: ", input$type %||% "All", " | vaccine: ", input$vaccine %||% "All", " | WHO AFRO SIA executive review, exported ", format(Sys.Date(), "%d %b %Y"))
    })

    # ---- Summary by country: the grid of the review workbook (country x round, four blocks) ----
    sum_cells <- shiny::reactive({
      cp <- F()$camp; lg <- F()$long; g <- F()$geo
      b <- cp[!cp$small, , drop = FALSE]; if (!nrow(b)) return(NULL)
      b <- b[order(b$country, b$date, b$Response, b$Round_Add), , drop = FALSE]
      cnt <- stats::ave(seq_len(nrow(b)), b$country, FUN = length); pos <- stats::ave(seq_len(nrow(b)), b$country, FUN = seq_along)
      b <- b[pos > cnt - 5, , drop = FALSE]; b$rnd <- stats::ave(seq_len(nrow(b)), b$country, FUN = seq_along)
      gt <- if (!is.null(g) && NROW(g)) stats::setNames(g$geo_type, g$key) else character(0)
      b$type <- unname(gt[b$key]); b$type[is.na(b$type)] <- ""
      val <- function(i) { z <- lg[lg$id == i, c("key", "value", "result"), drop = FALSE]; z[!duplicated(z$key), , drop = FALSE] }
      im <- val("COV1"); lq <- val("LQ2")
      out <- list()
      for (i in seq_len(nrow(b))) {
        r <- b[i, ]; mon <- if (is.na(r$date)) "" else format(r$date, "%b %Y"); tip <- paste0(r$Response, " | ", r$Round_Add, " | ", format(r$date))
        add <- function(grp, text, fill, fcol, bold) out[[length(out) + 1]] <<- data.frame(country = r$country, grp = grp, rnd = r$rnd, col = (grp - 1) * 5 + r$rnd, text = text, fill = fill, fcol = fcol, bold = bold, month = mon, tip = tip, stringsAsFactors = FALSE)
        tf <- if (r$type == "sNID") "#FCE4D6" else if (r$type == "NID") "#DCE9F2" else "#FFFFFF"
        if (!is.na(r$pop_total) && r$pop_total > 0) add(1, format(round(r$pop_total), big.mark = ",", scientific = FALSE), tf, "#22313A", FALSE)
        if (!is.na(r$vac_all)) add(2, format(round(r$vac_all), big.mark = ",", scientific = FALSE), "#FFFFFF", "#22313A", FALSE)
        for (grp in 3:4) {
          x <- (if (grp == 3) im else lq); x <- x[match(r$key, x$key), ]
          if (!nrow(x) || is.na(x$key) || is.na(x$value) || identical(x$result, "N/E")) add(grp, if (!is.na(x$key[1]) && identical(x$result, "N/E")) "N/E" else "no data", "#F2F4F1", "#8A9693", FALSE)
          else add(grp, sprintf("%.0f%%", x$value), if (identical(x$result, "Yes")) "#CFE6DB" else "#F3CBD5", if (identical(x$result, "Yes")) "#1E5C45" else "#8E1F3F", TRUE)
        }
      }
      do.call(rbind, out)
    })
    sum_groups <- function() { e <- eng(); c("Target population", "Children vaccinated (polio)", sprintf("IM districts at >= 95%% (target >= %g)", e$CFG$share_ge95_std), sprintf("LQAS accepted %% (target >= %g)", e$CFG$lqas_pass_std)) }
    output$sum_ui <- shiny::renderUI({
      s <- sum_cells(); shiny::validate(shiny::need(!is.null(s) && nrow(s) > 0, "No scorable campaign round for these filters."))
      cs <- sort(unique(s$country)); gl <- sum_groups(); gl[3] <- sub(">= 95", "&ge; 95", gl[3], fixed = TRUE); gl[3] <- sub("target >=", "target &ge;", gl[3], fixed = TRUE); gl[4] <- sub("target >=", "target &ge;", gl[4], fixed = TRUE)
      show_m <- isTRUE(input$sum_month)
      shiny::tags$table(class = "er-sumtab",
        shiny::tags$tr(shiny::tags$th("Country"), lapply(1:4, function(g) shiny::tags$th(colspan = 5, shiny::HTML(gl[g])))),
        shiny::tags$tr(shiny::tags$th(class = "rd", ""), lapply(1:20, function(i) shiny::tags$th(class = "rd", paste("Round", ((i - 1) %% 5) + 1)))),
        lapply(cs, function(cn) shiny::tags$tr(shiny::tags$td(class = "cn", cn), lapply(1:20, function(ci) {
          z <- s[s$country == cn & s$col == ci, , drop = FALSE]; if (!nrow(z)) return(shiny::tags$td())
          shiny::tags$td(title = z$tip[1], style = sprintf("background:%s;color:%s;font-weight:%s;", z$fill[1], z$fcol[1], if (z$bold[1]) "700" else "400"), if (show_m && nzchar(z$month[1])) shiny::tags$span(class = "mo", z$month[1]), z$text[1])
        }))))
    })

    # ---- LQAS passed (the two charts of the review), recomputed from the rounds that match the filters ----
    lq_t <- shiny::reactive({
      lt <- res()$lqas_t; shiny::req(!is.null(lt)); bc <- lt$by_campaign; cp <- F()$camp
      keep <- paste(cp$country, toupper(cp$Response), toupper(cp$Round_Add))
      bc <- bc[paste(bc$country, toupper(bc$Response), toupper(bc$Round_Add)) %in% keep, , drop = FALSE]
      pk <- if (nrow(bc)) unique(bc[, c("period", "period_key")]) else data.frame(period = character(), period_key = numeric())
      all <- dplyr::tibble(period = lt$periods); a2 <- if (nrow(bc)) dplyr::summarise(dplyr::group_by(bc, period), lots = sum(lots), passed = sum(passed), campaigns = dplyr::n_distinct(paste(Response, Round_Add)), .groups = "drop") else dplyr::tibble(period = character(), lots = integer(), passed = integer(), campaigns = integer())
      all <- dplyr::left_join(all, a2, by = "period"); for (k in c("lots", "passed", "campaigns")) all[[k]][is.na(all[[k]])] <- 0L
      all$rate <- ifelse(all$lots > 0, 100 * all$passed / all$lots, NA_real_)
      zm <- if (nrow(bc)) dplyr::summarise(dplyr::group_by(bc, country, period, period_key), lots = sum(lots), passed = sum(passed), rate = 100 * sum(passed) / sum(lots), .groups = "drop") else dplyr::tibble(country = character(), period = character(), period_key = numeric(), lots = integer(), passed = integer(), rate = numeric())
      list(all = all, zoom = zm, periods = lt$periods, by_campaign = bc)
    })
    shiny::observe({
      input$tabs; input$std_sub                    # run again once the page body exists and when the tab is opened
      shiny::req(started())
      t <- lq_t(); zm <- res()$zoom; sel <- shiny::isolate(input$lq_zoom); keep_all <- length(input$country) > 0
      # (reactives are read into variables first: with raster / sp attached, an argument of unique() or c() that stops silently is turned into a real error, which ends the session)
      ch <- sort(unique(c(t$by_campaign$country, if (keep_all) character() else zm)))
      def <- intersect(zm, ch); if (!length(def)) def <- utils::head(ch, 6)
      shiny::updateSelectizeInput(session, "lq_zoom", choices = ch, selected = if (length(sel)) intersect(sel, ch) else def, server = FALSE)
    })
    lq_zoom_sel <- shiny::reactive({ z <- input$lq_zoom; if (length(z)) return(z); t <- lq_t(); cs <- sort(unique(t$by_campaign$country)); cs[seq_len(min(6, length(cs)))] })
    lq_all_gg <- function() { g <- eng()$ch_lqas_all(lq_t()); shiny::validate(shiny::need(!is.null(g), "No LQAS result in the period.")); g }
    lq_zoom_gg <- function() { z <- lq_zoom_sel(); shiny::validate(shiny::need(length(z) > 0, "No LQAS result for these filters.")); g <- eng()$ch_lqas_zoom(lq_t(), z); shiny::validate(shiny::need(!is.null(g), "No LQAS result in the period.")); g }
    output$lq_all <- shiny::renderPlot(lq_all_gg(), res = 110)
    output$lq_zoom_plot <- shiny::renderPlot(lq_zoom_gg(), res = 110)
    lq_tables <- function() { t <- lq_t(); z <- lq_zoom_sel()
      list(`All countries` = data.frame(Period = t$all$period, `Districts tested` = t$all$lots, `Districts passed` = t$all$passed, `% passed` = round(t$all$rate, 1), `Campaign rounds` = t$all$campaigns, check.names = FALSE),
           `Selected countries` = { d <- t$zoom[t$zoom$country %in% z, , drop = FALSE]; data.frame(Country = d$country, Period = d$period, `Districts tested` = d$lots, `Districts passed` = d$passed, `% passed` = round(d$rate, 1), check.names = FALSE) },
           `By campaign` = { d <- t$by_campaign; data.frame(Country = d$country, Campaign = d$Response, Round = d$Round_Add, Period = d$period, `Districts tested` = d$lots, `Districts passed` = d$passed, `% passed` = round(100 * d$passed / d$lots, 1), check.names = FALSE) }) }

    # ---- Admin data pending: the status board of the review ----
    board_df <- shiny::reactive({
      d <- pend_df(); if (is.null(d)) return(NULL); d <- d[order(-d$`Days since start`), , drop = FALSE]
      data.frame(Country = d$Country, Campaign = d$Campaign, Round = sub("^[A-Za-z]*", "Round ", d$Round), `Start date` = as.Date(d$`Round start`), `Days since start` = as.integer(d$`Days since start`),
                 `Reporting status` = ifelse(as.integer(d$`Days since start`) > eng()$CFG$delay_max_days, "Due", "Not due"), `Districts pending` = d$`Pending districts`, `Districts in scope` = d$`Districts in scope`,
                 `Pending %` = d$`Pending %`, check.names = FALSE, stringsAsFactors = FALSE)
    })
    board_gg <- function() { g <- eng()$ch_pending_table(pend_df(), res()$pending$asof, feed = res()$pending$feed); shiny::validate(shiny::need(!is.null(g), "No round with pending districts for these filters.")); g }
    output$pend_board <- shiny::renderPlot(board_gg(), height = function() { n <- NROW(pend_df()); w <- session$clientData[[paste0("output_", ns("pend_board"), "_width")]] %||% 1100; max(120, round(w * 0.5 * (n + 5.4) / 13)) }, res = 96)

    # ---- Outbreak map: countries in active outbreak (click a country for its provinces) ----
    ob_sel <- shiny::reactiveVal(NULL)
    ob_cn <- shiny::reactive({ v <- F()$virus; if (is.null(v) || !NROW(v)) return(NULL); s <- ob_sel(); if (!is.null(s) && s %in% v$Country) s else v$Country[which.max(v$det)] })
    ob_pal <- function(metric) if (metric == "cov") c("#D9622B", "#E3B23C", "#3D8B6E") else c("#FBE3E8", "#B83B5E", "#5A1730")
    ob_col <- function(val, metric, lo = NULL, hi = NULL) {
      cr <- grDevices::colorRamp(ob_pal(metric)); if (metric == "cov") { lo <- 0; hi <- 100 } else { lo <- 0; hi <- max(c(val, 1), na.rm = TRUE) }
      t <- pmin(1, pmax(0, (val - lo) / (hi - lo))); t[is.na(t)] <- 0; m <- cr(t); grDevices::rgb(m[, 1], m[, 2], m[, 3], maxColorValue = 255)
    }
    ob_val <- shiny::reactive({
      v <- F()$virus; shiny::validate(shiny::need(!is.null(v) && NROW(v) > 0, "No outbreak country for these filters."))
      m <- input$ob_metric %||% "det"; v$val <- switch(m, det = v$det, notcov = v$notcov, cov = ifelse(v$located > 0, 100 * (v$cov1 + v$cov2) / v$located, NA_real_)); v
    })
    output$ob_legend <- shiny::renderUI({
      m <- input$ob_metric %||% "det"; v <- tryCatch(ob_val(), error = function(e) NULL); if (is.null(v)) return(NULL); p <- ob_pal(m); hi <- if (m == "cov") 100 else max(c(v$val, 1), na.rm = TRUE)
      shiny::HTML(sprintf("<div class='er-sub' style='margin-top:6px'>%s<div style='display:flex;align-items:center;gap:8px;margin-top:2px'><span>0%s</span><span style='flex:0 0 220px;height:10px;border-radius:5px;background:linear-gradient(90deg,%s,%s,%s)'></span><span>%s%s</span></div>Grey = no active outbreak in the period; dark grey = Western Sahara.</div>",
                          c(det = "Number of detections", notcov = "Detections not yet covered by a round", cov = "Detections covered by a round")[[m]], if (m == "cov") "%" else "", p[1], p[2], p[3], format(round(hi)), if (m == "cov") "%" else ""))
    })
    output$ob_map <- plotly::renderPlotly({
      v <- ob_val(); sh <- er_shape("countries"); e <- eng(); sel <- ob_cn(); m <- input$ob_metric %||% "det"
      shiny::validate(shiny::need(!is.null(sh), "The country shapes are not available."))
      sh$name <- e$nice_country(toupper(as.character(sh$ADM0_NAME))); ws <- toupper(as.character(sh$ADM0_NAME)) == "WESTERN SAHARA"
      sc <- sh[sh$name %in% v$Country & !ws, ]; bg <- sh[!(sh$name %in% v$Country) & !ws, ]; mm <- v[match(sc$name, v$Country), ]
      sc$fill <- ob_col(mm$val, m)
      sc$hover <- sprintf("<b>%s</b><br>%d detections (%d human, %d environmental)<br>Virus: %s<br>Covered by 2+ rounds: %d | by 1 round: %d | not yet: %d | district not found: %d<br>Detected %s to %s<br>Click to see the provinces", sc$name, mm$det, mm$human, mm$env, mm$viruses, mm$cov2, mm$cov1, mm$notcov, mm$unk, format(mm$first, "%d %b %Y"), format(mm$last, "%d %b %Y"))
      p <- plotly::plot_ly(source = ns("obmap"))
      p <- plotly::add_sf(p, data = bg, color = I("#E6E9E3"), stroke = I("#FFFFFF"), span = I(0.6), hoverinfo = "none", showlegend = FALSE)
      if (any(ws)) p <- plotly::add_sf(p, data = sh[ws, ], color = I("#4D4D4D"), stroke = I("#595959"), span = I(0.6), hoverinfo = "none", showlegend = FALSE)
      for (i in seq_len(nrow(sc))) p <- plotly::add_sf(p, data = sc[i, ], color = I(sc$fill[i]), stroke = I(if (identical(sc$name[i], sel)) "#111827" else "#FFFFFF"), span = I(if (identical(sc$name[i], sel)) 2.4 else 0.8), text = sc$hover[i], hoverinfo = "text", hoveron = "fills", name = sc$name[i], showlegend = FALSE)
      L$ob_order <- c(rep(NA_character_, 1 + as.integer(any(ws))), sc$name)
      p <- er_add_labels(p, sc, sc$name, ifelse(is.na(mm$val), "", if (m == "cov") sprintf("%.0f%%", mm$val) else sprintf("%d", as.integer(round(mm$val)))), fill = sc$fill, size = 9)
      p <- plotly::layout(p, xaxis = list(visible = FALSE), yaxis = list(visible = FALSE, scaleanchor = "x", scaleratio = 1), margin = list(l = 0, r = 0, t = 0, b = 0), dragmode = "pan", paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
      plotly::event_register(plotly::config(p, displayModeBar = FALSE, scrollZoom = TRUE), "plotly_click")
    })
    shiny::observeEvent(ev_click("obmap"), { ev <- ev_click("obmap"); k <- ev$curveNumber[1]; cn <- if (!is.null(k) && !is.na(k)) L$ob_order[k + 1] else NA; if (!is.na(cn)) ob_sel(cn) })
    ob_prov_df <- shiny::reactive({
      cn <- ob_cn(); if (is.null(cn)) return(NULL); tl <- tl_data(cn); if (is.null(tl)) return(NULL)
      vv <- res()$virus; lo <- attr(vv, "from_onset"); hi <- attr(vv, "last_onset"); d <- tl$v
      if (!is.null(lo) && !is.null(hi)) d <- d[d$onset > lo & d$onset <= hi, , drop = FALSE]
      d <- d[grepl("^(CVDPV|WPV)", toupper(d$virus)), , drop = FALSE]      # the same viruses and window as the country map and the review
      if (!nrow(d)) return(NULL)
      nn <- rep(1L, nrow(d)); ra <- as.character(d$rounds_after)
      d$n <- nn; d$cov <- ra %in% c("2+", "1"); d$notcov <- ra == "0"; d$unk <- ra == ""
      o <- dplyr::summarise(dplyr::group_by(d, province), Detections = sum(n), `Covered by a round` = sum(n[cov]), `Not yet covered` = sum(n[notcov]), `District not found` = sum(n[unk]), `First onset` = min(onset), `Latest onset` = max(onset), `Virus types` = paste(sort(unique(virus)), collapse = ", "), .groups = "drop")
      o <- o[order(-o$Detections, o$province), ]; names(o)[1] <- "Province"; as.data.frame(o, check.names = FALSE)
    })
    output$ob_head <- shiny::renderUI({
      cn <- ob_cn(); d <- ob_prov_df(); if (is.null(cn)) return(shiny::tags$p(class = "er-hint", "No outbreak country for these filters."))
      shiny::tags$p(class = "er-hint", shiny::tags$b(cn), if (!is.null(d)) sprintf(" | %d detections in %d provinces (same window and colour scale as the country map)", sum(d$Detections), nrow(d)) else " | no detection with a province in the window")
    })
    output$ob_prov <- plotly::renderPlotly({
      cn <- ob_cn(); d <- ob_prov_df(); sh <- er_shape("provinces"); e <- eng(); m <- input$ob_metric %||% "det"
      if (is.null(cn) || is.null(d) || is.null(sh)) return(er_empty_plot("No province-level detection for this selection."))
      sh$cn <- e$nice_country(toupper(as.character(sh$ADM0_NAME))); s <- sh[sh$cn == cn, ]; if (!nrow(s)) return(er_empty_plot("The provinces of this country are not on the map."))
      mi <- match(toupper(as.character(s$ADM1_NAME)), toupper(d$Province)); dd <- d[mi, ]
      val <- switch(m, det = dd$Detections, notcov = dd$`Not yet covered`, cov = ifelse(dd$`Covered by a round` + dd$`Not yet covered` > 0, 100 * dd$`Covered by a round` / (dd$`Covered by a round` + dd$`Not yet covered`), NA_real_))
      s$fill <- ifelse(is.na(mi), "#EEF2EE", ob_col(val, m))
      s$hover <- ifelse(is.na(mi), sprintf("<b>%s</b><br>no detection in the window", s$ADM1_NAME),
                        sprintf("<b>%s</b><br>%d detections (%s)<br>Covered by a round: %d | not yet: %d | district not found: %d<br>First onset %s | latest %s", s$ADM1_NAME, dd$Detections, dd$`Virus types`, dd$`Covered by a round`, dd$`Not yet covered`, dd$`District not found`, format(dd$`First onset`, "%d %b %Y"), format(dd$`Latest onset`, "%d %b %Y")))
      p <- plotly::plot_ly()
      for (i in seq_len(nrow(s))) p <- plotly::add_sf(p, data = s[i, ], color = I(s$fill[i]), stroke = I("#FFFFFF"), span = I(0.9), text = s$hover[i], hoverinfo = "text", hoveron = "fills", showlegend = FALSE)
      p <- er_add_labels(p, s, tools::toTitleCase(tolower(as.character(s$ADM1_NAME))), ifelse(is.na(val), "", if (m == "cov") sprintf("%.0f%%", val) else sprintf("%d", as.integer(round(val)))), fill = s$fill, size = 9)
      p <- plotly::layout(p, xaxis = list(visible = FALSE), yaxis = list(visible = FALSE, scaleanchor = "x", scaleratio = 1), margin = list(l = 0, r = 0, t = 0, b = 0), paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
      plotly::config(p, displayModeBar = FALSE)
    })
    output$ob_tbl <- DT::renderDT(er_dt(ob_prov_df(), height = "300px"))

    # ---- map over time: every outbreak country, one bubble per province, a date slider with play ----
    om_window <- shiny::reactive({ vv <- res()$virus; list(lo = as.Date(attr(vv, "from_onset")), hi = as.Date(attr(vv, "last_onset"))) })
    om_nweeks <- shiny::reactive({ w <- om_window(); if (length(w$lo) != 1 || is.na(w$lo)) 1L else max(1L, as.integer(ceiling(as.numeric(w$hi - w$lo) / 7))) })
    om_date <- shiny::reactive({ w <- om_window(); n <- om_nweeks(); k <- min(n, max(1L, as.integer(input$om_wk %||% n))); w$hi - 7 * (n - k) })
    shiny::observe({
      w <- om_window(); if (length(w$lo) != 1 || length(w$hi) != 1 || is.na(w$lo) || is.na(w$hi)) return()
      shiny::updateSliderInput(session, "om_wk", min = 1, max = om_nweeks(), value = om_nweeks())
    })
    om_alias <- function(cn, pk) {            # names that differ between the virus file and the province map
      pk <- sub("COUNTY$", "", pk)
      pk[cn == "Ethiopia" & pk == "GAMBELLA"] <- "GAMBELA"; pk[cn == "Ethiopia" & pk == "OROMIYA"] <- "OROMIA"
      pk[cn == "Uganda" & pk == "KAMPALA"] <- "GREATERKAMPALA"; pk[cn == "Malawi" & pk == "SOUTHERN"] <- "SOUTH"
      pk
    }
    om_all <- shiny::reactive({
      cs <- F()$virus$Country; w <- om_window(); if (is.null(cs) || !length(cs) || is.na(w$lo)) return(NULL)
      out <- list(); arr <- list()
      for (cn in cs) {
        tl <- tl_data(cn); if (is.null(tl)) next
        d <- tl$v; d <- d[d$onset > w$lo & d$onset <= w$hi & grepl("^(CVDPV|WPV)", toupper(d$virus)), , drop = FALSE]
        if (!nrow(d)) next
        out[[cn]] <- data.frame(country = cn, pk = om_alias(cn, d$pk), prov = d$prov, onset = d$onset, virus = d$virus, ra = as.character(d$rounds_after), stringsAsFactors = FALSE)
        if (!is.null(tl$a) && nrow(tl$a)) arr[[cn]] <- data.frame(country = cn, pk = om_alias(cn, eng()$vkey(tl$a$prov)), SIA_date = tl$a$SIA_date, cls = as.character(tl$a$cls), stringsAsFactors = FALSE)
      }
      if (!length(out)) return(NULL)
      list(v = do.call(rbind, out), a = if (length(arr)) do.call(rbind, arr) else NULL)
    })
    om_xy <- shiny::reactive({
      cs <- F()$virus$Country; sh <- er_shape("provinces"); if (is.null(sh) || is.null(cs)) return(NULL)
      sh$cn <- eng()$nice_country(toupper(as.character(sh$ADM0_NAME))); s <- sh[sh$cn %in% cs, ]; if (!nrow(s)) return(NULL)
      xy <- er_label_xy(s); s$lx <- xy$x; s$ly <- xy$y; s$pk <- eng()$vkey(s$ADM1_NAME); s     # not called x / y: plotly reads those names as map coordinates
    })
    shiny::observe({
      a <- om_all(); cs <- F()$virus$Country
      shiny::updateSelectizeInput(session, "om_virus", choices = if (is.null(a)) character(0) else sort(unique(a$v$virus)), selected = shiny::isolate(input$om_virus), server = FALSE)
      shiny::updateSelectInput(session, "om_zoom", choices = c("All outbreak countries", sort(cs)), selected = if (isTRUE(shiny::isolate(input$om_zoom) %in% cs)) shiny::isolate(input$om_zoom) else "All outbreak countries")
    })
    # the provinces with detections at the chosen date
    om_sel <- shiny::reactive({
      a <- om_all(); w <- om_window(); s <- om_xy(); if (is.null(a) || is.null(s)) return(NULL)
      dt <- om_date(); v <- a$v
      if (length(input$om_virus)) v <- v[v$virus %in% input$om_virus, , drop = FALSE]
      from <- switch(input$om_show %||% "cum", cum = w$lo, "90" = dt - 90, "30" = dt - 30, w$lo); from <- max(from, w$lo)
      zc <- input$om_zoom %||% "All outbreak countries"; if (!identical(zc, "All outbreak countries")) v <- v[v$country == zc, , drop = FALSE]   # zooming to a country shows only that country
      v <- v[v$onset > from & v$onset <= dt, , drop = FALSE]
      if (!nrow(v)) return(list(g = NULL, date = dt, lost = 0L))
      g <- dplyr::summarise(dplyr::group_by(v, country, pk, prov), n = dplyr::n(), cov = sum(ra %in% c("2+", "1")), notcov = sum(ra == "0"), unk = sum(ra == ""),
                            first = min(onset), last = max(onset), viruses = paste(sort(unique(virus)), collapse = ", "), .groups = "drop")
      g <- as.data.frame(g, stringsAsFactors = FALSE)
      rr <- lapply(seq_len(nrow(g)), function(i) {
        z <- a$a; if (is.null(z)) return(c(n = 0, last = NA, cls = NA))
        z <- z[z$country == g$country[i] & z$pk == g$pk[i] & z$SIA_date > g$first[i] & z$SIA_date <= dt, , drop = FALSE]
        if (!nrow(z)) c(n = 0, last = NA, cls = NA) else { j <- which.max(z$SIA_date); c(n = nrow(z), last = format(z$SIA_date[j], "%d %b %Y"), cls = z$cls[j]) }
      })
      g$rounds <- vapply(rr, function(x) as.numeric(x[["n"]]), 0); g$last_round <- vapply(rr, function(x) as.character(x[["last"]]), ""); g$last_vacc <- vapply(rr, function(x) as.character(x[["cls"]]), "")
      ix <- match(paste(g$country, g$pk), paste(s$cn, s$pk)); g$x <- s$lx[ix]; g$y <- s$ly[ix]
      g$status <- ifelse(g$notcov > 0, "Not yet covered", ifelse(g$cov > 0, "Covered by a round", "District not found"))
      list(g = g, date = dt, lost = sum(g$n[is.na(ix)]))
    })
    om_table <- shiny::reactive({
      z <- om_sel(); g <- z$g; if (is.null(g)) return(NULL)
      data.frame(Country = g$country, Province = g$prov, Detections = g$n, `Covered by a round` = g$cov, `Not yet covered` = g$notcov, `District not found` = g$unk, `First onset` = g$first, `Latest onset` = g$last,
                 `Virus types` = g$viruses, `Rounds after the first detection` = g$rounds, `Last round` = ifelse(is.na(g$last_round) | g$last_round == "", "", paste(g$last_round, g$last_vacc)), check.names = FALSE, stringsAsFactors = FALSE)
    })
    output$om_sum <- shiny::renderUI({
      z <- om_sel(); if (is.null(z)) return(shiny::tags$p(class = "er-hint", "No detection with a province for these filters."))
      g <- z$g; if (is.null(g)) return(shiny::tags$p(class = "er-hint", sprintf("No detection shown up to %s.", format(z$date, "%d %b %Y"))))
      shiny::tags$p(class = "er-hint", shiny::tags$b(sprintf("Up to %s: ", format(z$date, "%d %b %Y"))),
                    sprintf("%s detections in %d provinces of %d countries | not yet covered: %d provinces | covered: %d | district not found: %d%s", format(sum(g$n), big.mark = ","), nrow(g), length(unique(g$country)),
                            sum(g$status == "Not yet covered"), sum(g$status == "Covered by a round"), sum(g$status == "District not found"),
                            if (z$lost > 0) sprintf(" | %d detections in provinces that could not be placed on the map", z$lost) else ""))
    })
    output$om_map <- plotly::renderPlotly({
      s <- om_xy(); z <- om_sel(); shiny::validate(shiny::need(!is.null(s) && !is.null(z), "No detection with a province for these filters."))
      sh <- er_shape("countries"); e <- eng(); cs <- F()$virus$Country
      sh$name <- e$nice_country(toupper(as.character(sh$ADM0_NAME))); ws <- toupper(as.character(sh$ADM0_NAME)) == "WESTERN SAHARA"
      p <- plotly::plot_ly()
      p <- plotly::add_sf(p, data = sh[!(sh$name %in% cs) & !ws, ], color = I("#E6E9E3"), stroke = I("#FFFFFF"), span = I(0.6), hoverinfo = "none", showlegend = FALSE)
      if (any(ws)) p <- plotly::add_sf(p, data = sh[ws, ], color = I("#4D4D4D"), stroke = I("#595959"), span = I(0.6), hoverinfo = "none", showlegend = FALSE)
      p <- plotly::add_sf(p, data = s, color = I("#D9E5DF"), stroke = I("#FFFFFF"), span = I(0.7), hoverinfo = "none", showlegend = FALSE)
      zoom <- input$om_zoom %||% "All outbreak countries"
      g <- z$g
      if (!is.null(g) && nrow(g)) {
        g <- g[!is.na(g$x), , drop = FALSE]
        if (nrow(g)) {
          g$tip <- sprintf("<b>%s</b>, %s<br>%d detections shown (%s)<br>Covered by a round: %d | not yet: %d | district not found: %d<br>First onset %s | latest %s<br>%s", g$prov, g$country, g$n, g$viruses, g$cov, g$notcov, g$unk,
                           format(g$first, "%d %b %Y"), format(g$last, "%d %b %Y"),
                           ifelse(g$rounds > 0, sprintf("%d round(s) started after the first detection; last: %s, %s", as.integer(g$rounds), g$last_round, g$last_vacc), "No round started after the first detection"))
          cols <- c("Not yet covered" = ER_COL$red, "Covered by a round" = ER_COL$green, "District not found" = "#9AA5A1")
          for (st in names(cols)) { k <- g[g$status == st, , drop = FALSE]; if (!nrow(k)) next
            p <- plotly::add_trace(p, data = k, x = ~x, y = ~y, type = "scatter", mode = "markers", name = st, text = ~tip, hoverinfo = "text",
                                   marker = list(size = pmin(46, 8 + 6 * sqrt(k$n)), color = cols[[st]], opacity = 0.82, line = list(color = "#FFFFFF", width = 1), sizemode = "diameter")) }
        }
      }
      if (identical(zoom, "All outbreak countries")) {
        cc <- sh[sh$name %in% cs & !ws, ]; p <- er_add_labels(p, cc, cc$name, NULL, fill = NULL, size = 8, pos = "top center")
        xr <- NULL; yr <- NULL
      } else {
        ss <- s[s$cn == zoom, ]; bb <- sf::st_bbox(ss); px <- 0.06 * (bb[["xmax"]] - bb[["xmin"]]); py <- 0.06 * (bb[["ymax"]] - bb[["ymin"]])
        xr <- c(bb[["xmin"]] - px, bb[["xmax"]] + px); yr <- c(bb[["ymin"]] - py, bb[["ymax"]] + py)
        p <- er_add_labels(p, ss, tools::toTitleCase(tolower(as.character(ss$ADM1_NAME))), NULL, fill = NULL, size = 8, pos = "bottom center")
      }
      p <- plotly::layout(p, xaxis = list(visible = FALSE, range = xr), yaxis = list(visible = FALSE, scaleanchor = "x", scaleratio = 1, range = yr), margin = list(l = 0, r = 0, t = 0, b = 0), dragmode = "pan",
                          legend = list(orientation = "h", x = 0, y = 0.02), paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
      plotly::config(p, displayModeBar = FALSE, scrollZoom = TRUE)
    })

    # ---- provinces of a round as a table (for the downloads of the maps) ----
    prov_status <- function(r) {
      sh <- er_shape("provinces"); e <- eng(); g <- geo_df(); if (is.null(sh) || is.null(g) || is.null(r)) return(NULL)
      row <- g[g$Country == r$country & g$Campaign == r$campaign & g$Round == r$round, ]; if (!nrow(row)) return(NULL)
      sh$cn <- e$nice_country(toupper(as.character(sh$ADM0_NAME))); s <- sh[sh$cn == r$country, ]; if (!nrow(s)) return(NULL)
      nc <- trimws(strsplit(row$`Provinces not covered`, ";")[[1]])
      data.frame(Country = r$country, Campaign = r$campaign, Round = r$round, Province = as.character(s$ADM1_NAME), Status = ifelse(as.character(s$ADM1_NAME) %in% nc, "Did not take part", "Took part"), stringsAsFactors = FALSE)
    }
    # ---- the timeline as tables (same filters as the chart) ----
    tl_tables <- function(cn, from_year = 2023, viruses = NULL) {
      tl <- tl_data(cn); if (is.null(tl)) return(NULL); lo <- as.Date(sprintf("%s-01-01", from_year)); v <- tl$v[tl$v$onset >= lo, , drop = FALSE]; a <- tl$a[tl$a$SIA_date >= lo, , drop = FALSE]
      if (length(viruses)) v <- v[v$virus %in% viruses, , drop = FALSE]
      list(Detections = data.frame(Country = cn, Province = v$province, `Onset date` = v$onset, Virus = v$virus, Source = v$source, `Rounds after the onset` = ifelse(v$rounds_after == "", "district not found", ifelse(v$rounds_after == "0", "none yet", v$rounds_after)), check.names = FALSE, stringsAsFactors = FALSE),
           Rounds = data.frame(Country = cn, Province = a$prov, `Round start` = a$SIA_date, Vaccine = a$cls, check.names = FALSE, stringsAsFactors = FALSE))
    }
    prof_pend_df <- shiny::reactive({ d <- F()$pend_dist; if (is.null(d)) NULL else d[d$Country == prof(), , drop = FALSE] })
    std_sum_df <- shiny::reactive({ s <- std_sum(); if (is.null(s)) NULL else data.frame(Standard = s$label, `Rounds evaluated` = s$n, `Rounds that met it` = s$met, `% met` = round(s$pct, 1), check.names = FALSE) })

    # ---- downloads: every output as an image (PNG) and as an editable Excel file ----
    stamp <- function(ext) function() paste0("executive_review_", format(Sys.Date(), "%Y%m%d"), ".", ext)
    reg <- function(key, df_fn, file, title, table = FALSE) {
      nm <- function(ext) function() paste0("executive_review_", file, "_", format(Sys.Date(), "%Y%m%d"), ".", ext)
      output[[paste0("xl_", key)]] <- shiny::downloadHandler(filename = nm("xlsx"), content = function(f) er_xlsx(f, df_fn(), title, filt_note()))
      if (table) output[[paste0("img_", key)]] <- shiny::downloadHandler(filename = nm("png"), content = function(f) er_table_png(df_fn(), title, filt_note(), f))
    }
    nmf <- function(file, ext) function() paste0("executive_review_", file, "_", format(Sys.Date(), "%Y%m%d"), ".", ext)
    # charts drawn by plotly: the Excel file holds the figures behind the chart (the image button is in the page)
    reg("map", country_df, "score_map", "Latest campaign score by country"); reg("rank", country_df, "ranking", "Ranking, latest campaign score by country")
    reg("stdbar", std_sum_df, "standards_met", "Standards met"); reg("stdc", rounds_df, "standards_by_round_chart", "Standards by round")
    reg("geobar", geo_df, "geography_by_round", "Share of provinces that took part, by round"); reg("geomap", function() prov_status(sel_round()), "provinces_of_the_round", "Provinces of the selected round")
    reg("pendbar", pend_df, "pending_districts_by_round", "Districts still pending, by round")
    reg("virusbar", virus_df, "virus_coverage_by_country", "Virus detections and the rounds that followed"); reg("obmap", virus_df, "outbreak_countries_map", "Countries in active outbreak")
    reg("obprov", ob_prov_df, "outbreak_provinces_map", "Provinces with detections"); reg("tl", function() tl_tables(input$tl_country, input$tl_from %||% 2023, input$tl_virus), "provincial_timeline", "Provincial timeline")
    reg("om", om_table, "detections_over_time_map", "Detections over time by province")
    reg("vt", function() tl_tables(input$vt_country, 2023, NULL), "provincial_timeline_report", "Provincial timeline")
    output$img_vt <- shiny::downloadHandler(filename = nmf("provincial_timeline_report", "png"), content = function(f) { cn <- input$vt_country; tl <- tl_data(cn); d <- eng()$virus_timeline_dim(tl); er_png(eng()$ch_virus_timeline(tl, cn), f, d[1], d[2]) })
    reg("profmap", function() prov_status(cur_round()), "country_provinces_map", "Provinces that took part"); reg("proftl", function() tl_tables(prof(), 2023, NULL), "country_provincial_timeline", "Provincial timeline")
    # tables: picture and Excel
    reg("std", rounds_df, "standards_by_round", "Standards by round", TRUE); reg("country", country_df, "country_scores", "Latest score by country", TRUE)
    reg("geo", geo_df, "campaign_geography", "Campaign geography", TRUE); reg("pend", pend_dist_df, "pending_districts", "Districts pending", TRUE)
    reg("compl", compl_df, "data_completeness", "What was found for every round", TRUE); reg("pendnc", function() F()$not_cond, "rounds_left_out", "Rounds on hold or not conducted", TRUE)
    reg("virus", virus_df, "virus_by_country", "Virus detections by country", TRUE); reg("obtbl", ob_prov_df, "outbreak_provinces", "Detections by province", TRUE)
    reg("profrounds", prof_rounds_df, "country_rounds_and_standards", "Rounds of the country", TRUE); reg("profpend", prof_pend_df, "country_pending_districts", "Districts still pending", TRUE)
    # the review's own pictures: the same ggplot as the review script, at its size
    output$img_lqall <- shiny::downloadHandler(filename = nmf("lqas_passed_all", "png"), content = function(f) er_png(lq_all_gg(), f, 8.6, 5))
    output$xl_lqall <- shiny::downloadHandler(filename = nmf("lqas_passed_all", "xlsx"), content = function(f) er_xlsx(f, lq_tables(), "Proportion of LQAS districts passed", filt_note()))
    output$img_lqzoom <- shiny::downloadHandler(filename = nmf("lqas_passed_selected_countries", "png"), content = function(f) er_png(lq_zoom_gg(), f, 8.6, 5))
    output$xl_lqzoom <- shiny::downloadHandler(filename = nmf("lqas_passed_selected_countries", "xlsx"), content = function(f) er_xlsx(f, lq_tables(), "Proportion of LQAS districts passed", filt_note()))
    output$img_board <- shiny::downloadHandler(filename = nmf("admin_data_pending", "png"), content = function(f) { n <- NROW(pend_df()); er_png(board_gg(), f, 13, 0.5 * (n + 5.4)) })
    output$xl_board <- shiny::downloadHandler(filename = nmf("admin_data_pending", "xlsx"), content = function(f) er_xlsx(f, board_df(), "Admin data pending", filt_note()))
    output$img_sum <- shiny::downloadHandler(filename = nmf("summary_by_country", "png"), content = function(f) {
      s <- sum_cells(); cs <- sort(unique(s$country)); g <- er_summary_gg(s, cs, isTRUE(input$sum_month), sum_groups(), "Summary by country", filt_note()); er_png(g$plot, f, g$w, g$h) })
    output$xl_sum <- shiny::downloadHandler(filename = nmf("summary_by_country", "xlsx"), content = function(f) {
      wb <- openxlsx::createWorkbook(); ok <- eng()$summary_by_country_sheet(wb, "Summary by country", res()$country, F()$long, F()$camp, F()$geo)
      if (!isTRUE(ok)) openxlsx::addWorksheet(wb, "Summary by country"); openxlsx::saveWorkbook(wb, f, overwrite = TRUE) })
  })
}
