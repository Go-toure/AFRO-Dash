# weekly_deck_builder.R -- the weekly technical meeting deck of the "Generate Slides" tab.   Author: Gorgui Ba Toure
# One click: reload the latest data files, draw the slides of the weekly technical meeting for the LAST 12 MONTHS, all of AFRO, and put them in the
# deck template (www/weekly_technical_template.pptx: the layout of the SIA weekly update, titles and the AFRO-SIA_DASHBOARD link already on the slides).
# The figures are the dashboard's own (slides_modern.R, the same code as the Admin, LQAS, Reasons and IM Overview tabs and as assistant_py/weekly_deck.R).
# A slide that cannot be drawn keeps its place with a note, so the slides never shift.
#
# Needs (loaded by app.R before this file is used): slides_modern.R (SLM_WEEKLY, slm_build, slm_im_df, slm_png), generate_scope_plots_app, find_data_file,
# preprocess_main_data / preprocess_scope_data / preprocess_admin_data, officer, xml2.

WKD_MONTHS   <- 12L
WKD_TEMPLATE <- file.path("www", "weekly_technical_template.pptx")
# where a figure goes on a slide (inches): everything under the title bar and above the AFRO-SIA_DASHBOARD link, edge to edge. Every figure that is taller than this area is DRAWN
# at the shape of the area (not shrunk into it), so it fills the slide with the text at its normal size; a figure that is naturally wider and shorter (the IM key numbers) fills the width.
WKD_BOX      <- list(left = 0.10, top = 0.58, width = 13.13, height = 6.30)
# Text size on the slide. The text of a figure has a fixed size in points, so drawing the figure on a WIDER canvas and fitting that canvas to the slide makes the text
# smaller relative to the figure (18 in instead of 13 = 72% of the size). Every slide, the Independent Monitoring ones included, is on the same canvas, so the text has the same scale on all ten.
# Raise a number to make that slide's text smaller, lower it to make it bigger. WKD_DPI keeps the picture sharp: 200 dpi on a canvas of 18 in is about 275 dpi on the slide.
WKD_CANVAS   <- c(default = 18, scope = 15, m_im_cards = 13)      # one width for all slides; a slide listed here gets its own: the scope maps are on 15 in, so they are 20% bigger on the slide (text kept at about the same size by WKD_SCOPE_TEXT)
WKD_SCOPE_TEXT <- 0.8                            # text scale of the scope slide (1 = the dashboard's original sizes): lower = smaller text next to the maps
WKD_DPI      <- 200
# The scope maps for the slide: the dashboard puts the legend to the right of each map, which leaves a map only as wide as half its panel. On the slide the 12 monthly maps
# are laid out in 6 columns x 2 rows and each legend sits INSIDE its map, in the empty ocean at the bottom left, so every map gets the whole width of its cell.
WKD_SCOPE_COLS <- 6L
# Editable slides (option of the button): a figure is put in the slide as native PowerPoint shapes and text (package rvg) instead of a picture. A figure with more drawing points
# than this stays a picture; the maps (thousands of district outlines) are first reduced to ONE picture inside the editable figure (slm_grob), so they pass.
WKD_VECTOR_MAX_POINTS <- 40000
wkd_vector_available <- function() requireNamespace("rvg", quietly = TRUE) && requireNamespace("cowplot", quietly = TRUE)
# Where the legend of a scope map goes. The legend sits INSIDE the panel, in a corner. The bottom left is the usual free corner (the ocean), but a block with land in that corner (Namibia,
# for East and Southern Africa) would have the legend on top of the map. The four corners of a panel are tried, the legend rectangle is compared with the outline of the selected countries
# (laid out in the panel with the same shape rule as coord_sf); the bottom left is kept whenever it is nearly free (all of AFRO), otherwise the corner that covers the least land is used. When no corner is clear enough (a block that fills
# its whole panel) the legend goes under the map instead. Any problem leaves the bottom left. The same corner is used on all panels (the countries do not change from month to month).
wkd_scope_legend <- function(mp, nc, nr, cw = WKD_CANVAS[["scope"]], ch = cw * WKD_BOX$height / WKD_BOX$width, lw = 0.42, lh = 0.20) {
  default <- list(pos = c(0, 0.03), just = c(0, 0), outside = FALSE, corner = "BL", overlap = NA_real_)
  tryCatch({
    if (!requireNamespace("sf", quietly = TRUE) || !length(mp)) return(default)
    lay <- Filter(function(l) inherits(l$data, "sf") && (identical(l$aes_params$colour, "black") || identical(l$aes_params$color, "black")), mp[[1]]$layers)
    if (!length(lay)) return(default)
    g <- sf::st_make_valid(sf::st_geometry(lay[[1]]$data)); bb <- sf::st_bbox(g)
    dx <- unname(bb["xmax"] - bb["xmin"]); dy <- unname(bb["ymax"] - bb["ymin"])
    if (!is.finite(dx) || !is.finite(dy) || dx <= 0 || dy <= 0) return(default)
    cosf <- if (isTRUE(sf::st_is_longlat(g))) cos(mean(c(bb["ymin"], bb["ymax"])) * pi / 180) else 1
    Am <- dy / (dx * cosf)                                           # height / width of the map
    cell_w <- cw / nc; cell_h <- (ch - 0.6) / nr; Ac <- cell_h / cell_w   # of one panel (0.6 in for the title and the caption)
    if (Am >= Ac) { hf <- 1; wf <- Ac / Am } else { wf <- 1; hf <- Am / Ac }
    wf <- wf / 1.1; hf <- hf / 1.1                                   # coord_sf expands the limits by 5% on each side
    x0 <- (1 - wf) / 2; y0 <- (1 - hf) / 2
    land <- sf::st_union(g)
    land <- (land - c(unname(bb["xmin"]), unname(bb["ymin"]))) * matrix(c(wf / dx, 0, 0, hf / dy), 2) + c(x0, y0)
    sf::st_crs(land) <- NA
    rect <- function(x1, y1, x2, y2) sf::st_sfc(sf::st_polygon(list(matrix(c(x1, y1, x2, y1, x2, y2, x1, y2, x1, y1), ncol = 2, byrow = TRUE))))
    cand <- list(BL = list(r = rect(0, 0.03, lw, 0.03 + lh), pos = c(0, 0.03), just = c(0, 0)),
                 BR = list(r = rect(1 - lw, 0.03, 1, 0.03 + lh), pos = c(0.98, 0.03), just = c(1, 0)),
                 TL = list(r = rect(0, 0.97 - lh, lw, 0.97), pos = c(0, 0.97), just = c(0, 1)),
                 TR = list(r = rect(1 - lw, 0.97 - lh, 1, 0.97), pos = c(0.98, 0.97), just = c(1, 1)))
    ov <- vapply(cand, function(k) { i <- suppressWarnings(sf::st_intersection(land, k$r)); if (!length(i)) 0 else as.numeric(sum(sf::st_area(i))) / (lw * lh) }, numeric(1))
    best <- if (ov[["BL"]] <= 0.04) "BL" else names(ov)[which(ov <= min(ov) + 0.02)[1]]   # the bottom left whenever it is (nearly) free, as before; else the first of BR, TL, TR within 2% of the clearest
    if (min(ov) > 0.25) return(list(pos = "bottom", just = NULL, outside = TRUE, corner = "under", overlap = min(ov)))
    list(pos = cand[[best]]$pos, just = cand[[best]]$just, outside = FALSE, corner = best, overlap = ov[[best]])
  }, error = function(e) default)
}
# The month of a scope panel (its title is "Mar 2026"), or NA.
wkd_panel_month <- function(p) {
  t <- tryCatch(p$labels$title, error = function(e) NULL)
  if (is.null(t) || !length(t)) return(as.Date(NA))
  old <- Sys.getlocale("LC_TIME"); Sys.setlocale("LC_TIME", "C"); on.exit(Sys.setlocale("LC_TIME", old))
  suppressWarnings(as.Date(paste("01", as.character(t[1])), format = "%d %b %Y"))
}
# The scope slide shows EVERY month of the reporting window in time order. The scope function only draws the months that have a campaign, so a month with none gets a panel of its own here:
# the outline of the selected countries, the month as its title and "No campaign" in the middle (same shape and text size as the other panels, so the grid stays regular).
# window = c(first month, last month); NULL = from the first to the last month with a campaign (months in between with none are still added). Panels before the window are left out.
wkd_scope_fill_months <- function(mp, window = NULL) {
  dts <- do.call(c, lapply(mp, wkd_panel_month))
  if (!length(mp) || anyNA(dts)) return(mp)
  lo <- if (length(window) == 2 && !anyNA(window)) window[1] else min(dts)
  hi <- if (length(window) == 2 && !anyNA(window)) max(window[2], max(dts)) else max(dts)
  keep <- dts >= lo; mp <- mp[keep]; dts <- dts[keep]
  if (!length(mp)) return(mp)
  allm <- seq(lo, hi, by = "month")
  if (length(allm) == length(mp) && all(dts == allm)) return(mp)
  lay <- Filter(function(l) inherits(l$data, "sf") && (identical(l$aes_params$colour, "black") || identical(l$aes_params$color, "black")), mp[[1]]$layers)
  if (!length(lay)) return(mp)
  g <- sf::st_geometry(lay[[1]]$data); bb <- sf::st_bbox(g)
  old <- Sys.getlocale("LC_TIME"); Sys.setlocale("LC_TIME", "C"); on.exit(Sys.setlocale("LC_TIME", old), add = TRUE)
  blank <- function(d) {
    b <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = lay[[1]]$data, fill = "grey95", colour = "grey60", linewidth = 0.3, inherit.aes = FALSE) +
      ggplot2::annotate("text", x = mean(unname(bb[c("xmin", "xmax")])), y = mean(unname(bb[c("ymin", "ymax")])), label = "No campaign", colour = "#4F5F67", fontface = "italic", size = tsz(4.2)) +
      ggplot2::coord_sf(datum = NA) + ggplot2::labs(title = format(d, "%b %Y")) + mp[[1]]$theme
    # Western Sahara (disputed area) in dark grey on the empty months too, like on every other map
    if (exists("add_disputed_area", mode = "function")) b <- tryCatch(add_disputed_area(b), error = function(e) b)
    b
  }
  lapply(seq_along(allm), function(i) { j <- match(allm[i], dts); if (is.na(j)) blank(allm[i]) else mp[[j]] })
}
# The takeaway under the scope maps: in how many months of the window there was a campaign (the other months are drawn empty).
wkd_scope_msg <- function(r, window) tryCatch({
  if (length(window) != 2 || anyNA(window)) return(NULL)
  allm <- seq(window[1], window[2], by = "month")
  dts <- do.call(c, lapply(r$month_plots, wkd_panel_month)); n <- sum(unique(dts[!is.na(dts)]) %in% allm)
  if (n == 0) paste0("No SIA campaign in the last ", if (length(allm) == 1) "month" else paste(length(allm), "months"), " for this selection.")
  else paste0("SIA campaigns took place in ", n, " of the last ", length(allm), if (length(allm) == 1) " month" else " months", if (n < length(allm)) paste0("; ", length(allm) - n, if (length(allm) - n == 1) " month has" else " months have", " no campaign.") else ".")
}, error = function(e) NULL)
wkd_scope_plot <- function(r, window = NULL, banner_frac = 0) {
  mp <- r$month_plots
  mp <- tryCatch(wkd_scope_fill_months(mp, window), error = function(e) r$month_plots)
  if (length(mp) < 2) return(r$plot)
  tryCatch({
    n <- length(mp); nc <- if (n <= 3) n else if (n <= 8) 4L else if (n <= 10) 5L else WKD_SCOPE_COLS      # 9 or 10 months: 5 columns x 2 rows (bigger maps than 6 x 2)
    lg <- wkd_scope_legend(mp, nc, ceiling(n / nc), ch = WKD_CANVAS[["scope"]] * WKD_BOX$height / WKD_BOX$width * (1 - banner_frac))      # (a banner under the maps takes part of the height)
    mp <- lapply(mp, function(p) p + ggplot2::theme(legend.position = lg$pos, legend.justification = if (lg$outside) "center" else lg$just, legend.background = ggplot2::element_blank(),
                                                    legend.box.margin = ggplot2::margin(0, 0, 0, 0), plot.margin = ggplot2::margin(0, 0, 0, 0)))
    patchwork::wrap_plots(mp, ncol = nc) +
      patchwork::plot_annotation(
        title = "SIA Scope", caption = paste("Source: PEP SIA Repository | \u00a9 WHO AFRO GIS CENTRE | Production Date:", Sys.Date()),
        theme = ggplot2::theme(plot.title = ggplot2::element_text(size = tsz(14), face = "bold", hjust = 0, margin = ggplot2::margin(b = 2)),
                               plot.caption = ggplot2::element_text(size = tsz(9), hjust = 1, face = "italic", margin = ggplot2::margin(t = 2)),
                               plot.margin = ggplot2::margin(3, 3, 3, 3)))
  }, error = function(e) r$plot)
}
wkd_canvas_w <- function(key) unname(if (!is.na(WKD_CANVAS[key])) WKD_CANVAS[key] else WKD_CANVAS["default"])
wkd_canvas_h <- function(w) w * WKD_BOX$height / WKD_BOX$width        # the shape of the slide area on a canvas of width w

wkd_available <- function() {
  exists("SLM_WEEKLY") && exists("slm_build") && file.exists(WKD_TEMPLATE) &&
    requireNamespace("officer", quietly = TRUE) && requireNamespace("xml2", quietly = TRUE)
}

# ---- 1. the latest data -------------------------------------------------------------------------------------------------
# Re-reads the data files from disk (what the dashboard was last given), with the same preparation functions as at start-up, WITHOUT touching the data
# the other tabs are showing. A file that cannot be read keeps the data the app started with, and the note says so.
wkd_reload <- function() {
  notes <- character(0)
  read_rds <- function(file, prep, current) {
    p <- tryCatch(find_data_file(file), error = function(e) NULL)
    if (is.null(p) || !file.exists(p)) { notes <<- c(notes, paste0(file, ": not found, the data loaded at start-up is used")); return(list(data = current, path = NULL)) }
    out <- tryCatch(prep(readRDS(p)), error = function(e) { notes <<- c(notes, paste0(file, ": ", conditionMessage(e), " (the data loaded at start-up is used)")); NULL })
    if (is.null(out) || !nrow(out)) return(list(data = current, path = NULL))
    list(data = out, path = p)
  }
  l <- read_rds("AFRO_LQAS_data_c.rds", preprocess_main_data, get0("dat"))
  s <- read_rds("Scope.rds", preprocess_scope_data, get0("scope"))

  # administrative data: the same file search and column names as the start-up code
  admin_prep <- function(x) {
    if (!inherits(x, "tbl_df")) x <- tibble::as_tibble(x)
    for (col in c("SIA_date", "Country", "Vaccine_type", "CVPolio", "TotalNbrVaccPolio")) {
      hit <- names(x)[tolower(names(x)) == tolower(col)]
      if (length(hit) && hit[1] != col) names(x)[names(x) == hit[1]] <- col
    }
    preprocess_admin_data(x)
  }
  ap <- {
    fs <- list.files("input", pattern = "admin.*\\.rds$", full.names = TRUE, ignore.case = TRUE)
    if (length(fs)) fs[order(!grepl("^AFRO_admin_data\\.rds$", basename(fs), ignore.case = TRUE), -as.numeric(file.mtime(fs)))][1] else NULL
  }
  a <- if (is.null(ap)) { notes <- c(notes, "administrative data file not found, the data loaded at start-up is used"); list(data = get0("admin_data"), path = NULL) }
       else { out <- tryCatch(admin_prep(readRDS(ap)), error = function(e) { notes <<- c(notes, paste0(basename(ap), ": ", conditionMessage(e), " (the data loaded at start-up is used)")); NULL })
              if (is.null(out) || !nrow(out)) list(data = get0("admin_data"), path = NULL) else list(data = out, path = ap) }
  im_path <- file.path("input", "AFRO_IM_data.rds")    # the IM loader (ims_load) re-reads its file whenever the file changed
  list(dat = l$data, scope = s$data, admin_data = a$data,
       files = list(lqas = l$path, scope = s$path, admin = a$path, im = if (file.exists(im_path)) im_path else NULL), notes = notes)
}

# what the deck is built from: file date and latest record, per source (shown to the user and written in the summary)
wkd_freshness <- function(rl) {
  last_date <- function(x, col) { v <- tryCatch(x[[col]], error = function(e) NULL); if (is.null(v)) return(NA_character_); v <- suppressWarnings(as.Date(v)); if (all(is.na(v))) NA_character_ else format(max(v, na.rm = TRUE), "%d %b %Y") }
  stamp <- function(p) if (is.null(p) || !file.exists(p)) NA_character_ else format(file.mtime(p), "%d %b %Y %H:%M")
  data.frame(
    Source = c("LQAS", "Administrative data", "SIA scope", "Independent Monitoring"),
    `Data file updated` = c(stamp(rl$files$lqas), stamp(rl$files$admin), stamp(rl$files$scope), stamp(rl$files$im)),
    `Latest record` = c(last_date(rl$dat, "round_start_date"), last_date(rl$admin_data, "SIA_date"), NA_character_, NA_character_),
    check.names = FALSE, stringsAsFactors = FALSE)
}

# ---- 2. the ten figures ------------------------------------------------------------------------------------------------
wkd_png <- function(plot, w, h, dpi = WKD_DPI) {
  f <- tempfile(fileext = ".png")
  if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png(f, width = w, height = h, units = "in", res = dpi, background = "white")
  else grDevices::png(f, width = w, height = h, units = "in", res = dpi, bg = "white")
  ok <- tryCatch({ print(plot); TRUE }, error = function(e) e)
  grDevices::dev.off()
  if (!isTRUE(ok)) stop(conditionMessage(ok))
  f
}

# returns list(figs = list of list(title, png, w, h) or NULL per slide, failures = character)
wkd_figures <- function(rl, months = WKD_MONTHS, progress = function(msg, frac) NULL, block = NULL, countries = NULL, editable = FALSE) {
  failures <- character(0); figs <- list(); notes <- character(0)
  keys <- SLM_WEEKLY; n <- length(keys)
  geo_args <- list(block_selection = block, country_selection = countries, province_selection = NULL, district_selection = NULL)
  lookups  <- list(afro_blocks = get0("afro_blocks"), ist_blocks = get0("ist_blocks"), all_countries = get0("all_countries"),
                   all_provinces = get0("all_provinces"), all_districts = get0("all_districts"),
                   ambiguous_district_pairs = get0("AMBIGUOUS_DISTRICT_PAIRS"))
  call_fn <- function(fn, args, keep_null = character(0)) {
    fm <- names(formals(fn))
    if (!("..." %in% fm)) args <- args[names(args) %in% fm]
    nul <- vapply(args, is.null, logical(1)); args <- args[!nul | names(args) %in% keep_null]
    do.call(fn, args)
  }
  ctx <- list(dat = rl$dat, admin_data = rl$admin_data, afro_blocks = get0("afro_blocks"), months = months, years = NULL, block = block, countries = countries,
              provinces = NULL, districts = NULL, geo_args = geo_args, lookups = lookups,
              hmax = wkd_canvas_h(13), canvas = WKD_CANVAS, dpi = WKD_DPI, editable = editable)   # slm_build: canvas width per figure, height of a tall figure = the shape of the slide area, resolution
  label_of <- function(k) if (identical(k, "scope")) "SIA scope" else SLM_LABELS[[k]]
  for (i in seq_along(keys)) {
    k <- keys[i]
    progress(label_of(k), (i - 1) / n)
    fig <- tryCatch({
      if (identical(k, "scope")) {
        # the same text size as the other slides (1 = the dashboard's original sizes; the app itself shows its charts at 1.4, which makes the text of the map legends too big on a slide)
        slm_with_text_scale(WKD_SCOPE_TEXT, {
          r <- call_fn(generate_scope_plots_app, c(list(scope_data = rl$scope), geo_args, list(x_months = months, year_selection = NULL), lookups))
          if (is.null(r$plot)) stop("no scope plot for these data")
          # what the scope function reads as its text size (10 = original size, 14 = the app's 1.4): shown in the notes under the button
          chk <- tryCatch(eval(quote(tsz(10)), environment(generate_scope_plots_app)), error = function(e) NA_real_)
          notes <<- c(notes, sprintf("Scope slide text: the map text was drawn at %s%% of the dashboard's original size (target %d%%)", if (is.na(chk)) "?" else round(10 * chk), round(100 * WKD_SCOPE_TEXT)))
          cw <- wkd_canvas_w("scope")
          win <- slm_window(ctx)
          sp <- wkd_scope_plot(r, win, banner_frac = 0.078)
          sp <- slm_banner(sp, wkd_scope_msg(r, win), 0.085, size = 4.7)       # 4.7 on the scope canvas (15 in) = the size of the banners on the other slides (5.6 on 18 in)
          gg <- if (editable) slm_grob(sp, cw, wkd_canvas_h(cw), WKD_DPI) else NULL
          list(png = wkd_png(sp, cw, wkd_canvas_h(cw)), w = cw, h = wkd_canvas_h(cw), grob = gg$grob, points = gg$points, rasterized = gg$rasterized)       # the 12 maps (6 x 2, legends inside) drawn at the shape of the slide
        })
      } else {
        if (k %in% c("m_im_cards", "m_im_cv95", "m_im_opfail", "m_im_sm") && is.null(ctx$im_df))
          ctx$im_df <- tryCatch(slm_im_df(ctx), error = function(e) NULL)       # once, for the four IM slides
        r <- slm_build(k, ctx)
        list(png = slm_png(r), w = r$w, h = r$h, grob = r$grob, points = r$points, rasterized = r$rasterized, cards = r$cards)
      }
    }, error = function(e) { failures <<- c(failures, paste0(label_of(k), ": ", conditionMessage(e))); NULL })
    if (!is.null(fig)) fig$label <- label_of(k)
    figs[i] <- list(fig)
  }
  progress("Done", 1)
  list(figs = figs, failures = failures, notes = notes)
}

# ---- editable slides: the same proportions as the picture ------------------------------------------------------------------
# A picture is drawn on the canvas (18 in) and shrunk onto the slide, which also shrinks its text (x 13.13 / 18). An editable figure is drawn by rvg at the size it is given, with the
# text at its real point size, so on the slide the text would come out 18 / 13.13 = 1.37 times too big next to the chart. The figure is therefore drawn at the CANVAS size and then the
# group of shapes is shrunk onto the slide: its frame is set to the slide size (the children follow), and every text size, line width, text inset and line spacing in the group is
# multiplied by the same factor, so the editable slide has exactly the proportions of the picture. (Sizes stay normal PowerPoint values: text of 11 pt, 8 pt, ...)
wkd_shrink_group <- function(sl, sc, left, top, w, h, cw, ch) {
  grps <- xml2::xml_find_all(sl, "/p:sld/p:cSld/p:spTree/p:grpSp")
  if (!length(grps)) return(FALSE)
  g <- grps[[length(grps)]]
  x <- xml2::xml_find_first(g, "./*[local-name()='grpSpPr']/*[local-name()='xfrm']")
  if (inherits(x, "xml_missing")) return(FALSE)
  emu <- function(v) as.character(round(v * 914400))
  put <- function(tag, a, b, nm) { nd <- xml2::xml_find_first(x, paste0("./*[local-name()='", tag, "']")); xml2::xml_set_attr(nd, nm[1], emu(a)); xml2::xml_set_attr(nd, nm[2], emu(b)) }
  put("off", left, top, c("x", "y")); put("ext", w, h, c("cx", "cy")); put("chOff", 0, 0, c("x", "y")); put("chExt", cw, ch, c("cx", "cy"))
  scale_attr <- function(xp, attr, minv = 0) for (nd in xml2::xml_find_all(g, xp)) {
    v <- suppressWarnings(as.numeric(xml2::xml_attr(nd, attr)))
    if (!is.na(v)) xml2::xml_set_attr(nd, attr, as.character(max(minv, round(v * sc))))
  }
  scale_attr(".//*[local-name()='rPr' or local-name()='defRPr' or local-name()='endParaRPr'][@sz]", "sz", 100)
  scale_attr(".//*[local-name()='ln'][@w]", "w")
  for (a in c("lIns", "tIns", "rIns", "bIns")) scale_attr(paste0(".//*[local-name()='bodyPr'][@", a, "]"), a)
  scale_attr(".//*[local-name()='spcPts'][@val]", "val")
  TRUE
}

# ---- native cards (editable deck) ---------------------------------------------------------------------------------------
# The cards of an executive figure (spec from lqas_exec_cards()) as native PowerPoint shapes: ONE rectangle per card with its label, value and detail as text paragraphs inside it, and a thin
# coloured bar at its left edge. Placed from the geometry of the chart (the cards row of the cowplot grid: heights `rel`, margins `margin_pt`, card i = x from i - 0.98 to i - 0.02 of the row,
# y from 0.06 to 0.94), then scaled onto the slide like the rest of the figure (sc, left, top). Text sizes: ggplot mm x 72.27 / 25.4 points, times sc.
wkd_xml_esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
wkd_add_native_cards <- function(sl, cs, cw, ch, sc, left, top) {
  tree <- xml2::xml_find_first(sl, "/p:sld/p:cSld/p:spTree")
  if (inherits(tree, "xml_missing")) stop("no shape tree in the slide")
  ids <- suppressWarnings(as.numeric(xml2::xml_attr(xml2::xml_find_all(sl, "//*[local-name()='cNvPr']"), "id"))); nid <- max(c(1, ids), na.rm = TRUE)
  n <- length(cs$label); rel <- cs$rel; m <- cs$margin_pt / 72.27
  row_top <- ch * sum(rel[1]) / sum(rel); row_h <- ch * rel[2] / sum(rel)
  inner_w <- cw - m[["left"]] - m[["right"]]; inner_h <- row_h - m[["top"]] - m[["bottom"]]; u <- inner_w / n
  emu <- function(v) as.character(round(v * sc * 914400)); emu0 <- function(v) as.character(round(v * 914400))
  pt <- function(mm) max(100, round(mm * 72.27 / 25.4 * sc * 100))
  ns <- 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"'
  run <- function(txt, mm, col, bold) sprintf('<a:r><a:rPr lang="en-US" sz="%d" b="%d" dirty="0"><a:solidFill><a:srgbClr val="%s"/></a:solidFill><a:latin typeface="Arial"/><a:cs typeface="Arial"/></a:rPr><a:t>%s</a:t></a:r>',
                                              pt(mm), as.integer(bold), sub("^#", "", col), wkd_xml_esc(txt))
  para <- function(txt, mm, col, bold, bef = 0) sprintf('<a:p><a:pPr algn="l"><a:lnSpc><a:spcPct val="95000"/></a:lnSpc><a:spcBef><a:spcPts val="%d"/></a:spcBef></a:pPr>%s</a:p>', as.integer(round(bef * sc * 100)), run(txt, mm, col, bold))
  for (i in seq_len(n)) {
    x0 <- m[["left"]] + (i - 1 + 0.02) * u; wd <- 0.96 * u
    y0 <- row_top + m[["top"]] + 0.06 * inner_h; hh <- 0.88 * inner_h
    subs <- strsplit(cs$sub[i], "\n", fixed = TRUE)[[1]]; if (!length(subs)) subs <- ""
    body <- paste0(para(toupper(cs$label[i]), cs$size[["label"]], cs$colours[["muted"]], TRUE),
                   para(cs$value[i], cs$size[["value"]], cs$colours[["navy"]], TRUE, bef = 1),
                   paste(vapply(seq_along(subs), function(j) para(subs[j], cs$size[["sub"]], cs$colours[["text"]], FALSE, bef = if (j == 1) 1 else 0), character(1)), collapse = ""))
    lins <- emu0(0.04 * u * sc)
    card <- sprintf('<p:sp %s><p:nvSpPr><p:cNvPr id="%d" name="Card %d: %s"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="%s" y="%s"/><a:ext cx="%s" cy="%s"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom><a:solidFill><a:srgbClr val="FFFFFF"/></a:solidFill><a:ln w="9525"><a:solidFill><a:srgbClr val="E3E8E1"/></a:solidFill></a:ln></p:spPr><p:txBody><a:bodyPr wrap="square" lIns="%s" tIns="18288" rIns="45720" bIns="18288" rtlCol="0" anchor="ctr"><a:noAutofit/></a:bodyPr><a:lstStyle/>%s</p:txBody></p:sp>',
                    ns, nid + 1, i, wkd_xml_esc(cs$label[i]), emu0(left + x0 * sc), emu0(top + y0 * sc), emu(wd), emu(hh), lins, body)
    bar <- sprintf('<p:sp %s><p:nvSpPr><p:cNvPr id="%d" name="Card %d accent"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="%s" y="%s"/><a:ext cx="%s" cy="%s"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom><a:solidFill><a:srgbClr val="%s"/></a:solidFill><a:ln><a:noFill/></a:ln></p:spPr></p:sp>',
                   ns, nid + 2, i, emu0(left + x0 * sc), emu0(top + y0 * sc), emu(0.012 * u), emu(hh), sub("^#", "", cs$col[i]))
    nid <- nid + 2
    xml2::xml_add_child(tree, xml2::read_xml(card)); xml2::xml_add_child(tree, xml2::read_xml(bar))
  }
  TRUE
}

# ---- 3. the deck --------------------------------------------------------------------------------------------------------
# One figure per slide of the template, in order. The slide keeps its title bar and its AFRO-SIA_DASHBOARD link; last week's pictures are removed first.
wkd_assemble <- function(figs, out_file, template = WKD_TEMPLATE, box = WKD_BOX, editable = FALSE, months = NULL) {
  notes <- character(0)
  if (editable && !wkd_vector_available()) {
    notes <- c(notes, "Editable shapes need the R packages rvg and cowplot (install.packages(\"rvg\")): this deck was built with pictures."); editable <- FALSE
  }
  pres <- officer::read_pptx(template)
  slots <- length(pres)
  for (i in seq_len(slots)) {
    fg <- if (i <= length(figs)) figs[[i]] else NULL
    sl <- pres$slide$get_slide(i)$get()
    for (nd in xml2::xml_find_all(sl, "/p:sld/p:cSld/p:spTree/p:pic | /p:sld/p:cSld/p:spTree/p:grpSp")) xml2::xml_remove(nd)
    # the template titles say "last 12 months": say the period that was really asked for ("last 6 months", "last month")
    if (is.numeric(months) && length(months) == 1 && !is.na(months) && months != 12 && months >= 1)
      for (tn in xml2::xml_find_all(sl, "/p:sld/p:cSld/p:spTree/p:sp//a:t")) { tx <- xml2::xml_text(tn)
        if (grepl("12 months", tx, fixed = TRUE)) xml2::xml_text(tn) <- sub("12 months", if (months == 1) "month" else paste(months, "months"), tx, fixed = TRUE) }
    pres <- officer::on_slide(pres, i)
    if (is.null(fg)) {
      pres <- officer::ph_with(pres, "This slide could not be built this time (see the list under the button).", location = officer::ph_location(left = 1, top = 3, width = 11, height = 1))
      next
    }
    sc <- min(box$width / fg$w, box$height / fg$h); w <- fg$w * sc; h <- fg$h * sc
    top_y <- if (h < 0.75 * box$height) box$top + 0.12 else box$top + (box$height - h) / 2      # a short figure (the IM key numbers) sits under the title, not in the middle of an empty slide
    loc <- officer::ph_location(left = box$left + (box$width - w) / 2, top = top_y, width = w, height = h)
    done <- FALSE
    if (editable && !is.null(fg$grob)) {
      lab <- if (!is.null(fg$label)) fg$label else paste("Slide", i)
      if (isTRUE(fg$points > WKD_VECTOR_MAX_POINTS)) {
        notes <- c(notes, sprintf("%s: kept as a picture (%s drawing points, too many for an editable slide; maps stay pictures)", lab, format(round(fg$points), big.mark = ",")))
      } else {
        done <- tryCatch({
          # drawn at the canvas size, then shrunk onto the slide with its text (wkd_shrink_group)
          pres <- officer::ph_with(pres, rvg::dml(ggobj = cowplot::ggdraw(fg$grob)), location = officer::ph_location(left = 0, top = 0, width = fg$w, height = fg$h))
          if (!wkd_shrink_group(pres$slide$get_slide(i)$get(), w / fg$w, box$left + (box$width - w) / 2, top_y, w, h, fg$w, fg$h))
            stop("the editable shapes were not found in the slide")
          # the cards as native shapes (one shape per card, its text inside it); if that fails the whole slide goes back to the picture
          if (!is.null(fg$cards)) {
            ok_c <- tryCatch(wkd_add_native_cards(pres$slide$get_slide(i)$get(), fg$cards, fg$w, fg$h, w / fg$w, box$left + (box$width - w) / 2, top_y), error = function(e) conditionMessage(e))
            if (!isTRUE(ok_c)) {
              for (nd in xml2::xml_find_all(pres$slide$get_slide(i)$get(), "/p:sld/p:cSld/p:spTree/p:grpSp")) xml2::xml_remove(nd)
              stop(paste("native cards failed:", ok_c))
            }
          }
          if (isTRUE(fg$rasterized > 0)) notes <- c(notes, sprintf("%s: each map is its own picture inside the slide (move, resize or replace it); text, bars, legends, axes and cards are editable", lab))
          TRUE },
                         error = function(e) { notes <<- c(notes, sprintf("%s: editable shapes failed (%s), picture used", lab, conditionMessage(e))); FALSE })
      }
    }
    if (!done) pres <- officer::ph_with(pres, officer::external_img(fg$png, width = w, height = h, unit = "in"), location = loc)
  }
  print(pres, target = out_file)
  list(file = out_file, notes = notes, editable = editable)
}

# ---- 4. everything in one call (used by the button) ----------------------------------------------------------------------
# progress(msg, fraction) is called as the work goes on. Returns list(file, built, total, failures, fresh, notes, built_at, months).
wkd_build <- function(out_file = tempfile(fileext = ".pptx"), months = WKD_MONTHS, reload = TRUE, progress = function(msg, frac) NULL, block = NULL, countries = NULL, template = WKD_TEMPLATE, editable = FALSE, both = FALSE) {
  # both = TRUE: the charts are drawn once and put in TWO decks, the picture deck (out_file) and the editable deck (same name + _editable); editable = TRUE alone builds only the editable one
  want_both <- isTRUE(both); both <- want_both && wkd_vector_available()
  both_note <- if (want_both && !both) "The editable deck was not built: it needs the R packages rvg and cowplot, which are not installed here. The picture deck is complete." else character(0)
  if (!wkd_available()) stop("the weekly deck cannot be built here: the template (", WKD_TEMPLATE, "), officer or the slide figures (slides_modern.R) are missing")
  progress("Reading the latest data files", 0)
  rl <- if (isTRUE(reload)) wkd_reload() else list(dat = get("dat"), scope = get0("scope"),
                                                    admin_data = get0("admin_data"), files = list(), notes = character(0))
  fg <- wkd_figures(rl, months = months, progress = function(msg, frac) progress(msg, 0.05 + 0.85 * frac), block = block, countries = countries, editable = editable || both)
  progress("Putting the slides in the deck", 0.92)
  asm <- wkd_assemble(fg$figs, out_file, template = template, editable = editable && !both, months = months)
  file_edit <- NULL; asm_e <- NULL
  if (both) {
    progress("Putting the editable slides in the second deck", 0.96)
    fe <- sub("\\.pptx$", "_editable.pptx", out_file)
    asm_e <- tryCatch(wkd_assemble(fg$figs, fe, template = template, editable = TRUE, months = months), error = function(e) list(editable = FALSE, notes = paste("The editable deck could not be built:", conditionMessage(e))))
    if (isTRUE(asm_e$editable) && file.exists(fe)) file_edit <- fe
  }
  progress("Ready", 1)
  list(file = out_file, built = sum(!vapply(fg$figs, is.null, logical(1))), total = length(fg$figs), failures = fg$failures,
       fresh = wkd_freshness(rl), notes = c(rl$notes, fg$notes, asm$notes, if (!is.null(asm_e)) asm_e$notes, both_note), editable = asm$editable, file_edit = file_edit, built_at = Sys.time(), months = months)
}
