# slides_modern.R -- the dashboard's MODERN views as slide figures.   Author: Gorgui Ba Toure
# One place for the figures of the weekly technical deck and of the "Generate slides" tab: same functions as the Admin, LQAS, Reasons and IM Overview tabs,
# same arguments. Each analysis returns list(plot, w, h) (a ggplot drawn for a 13 in wide page) or stops with the reason.
# Needs (already loaded by app.R): admin_heatmap_modern.R, lqas_summary_modern.R, reasons_refusal_modern.R, im_slides.R, im_slides_modern.R.
#
# ctx = list(dat, admin_data, afro_blocks, months, years, block, countries, provinces, districts, geo_args, lookups, im_df)

SLM_LABELS <- c(
  m_admin_vacc = "Admin: children vaccinated by country and month",
  m_admin_cov  = "Admin: districts reaching 95% coverage by country and month",
  m_lqas_exec  = "LQAS: performance over time (executive view)",
  m_lqas_stack = "LQAS: performance by country, share of results in each band",
  m_reasons    = "LQAS: reasons children are missed (heatmap)",
  m_im_cards   = "IM: intelligence report (key numbers)",
  m_im_cv95    = "IM: districts at 95% coverage",
  m_im_opfail  = "IM: operational failure",
  m_im_sm      = "IM: social mobilisation")
SLM_KEYS <- names(SLM_LABELS)
# the ten slides of the weekly technical deck, in order ("scope" is the existing SIA scope analysis)
# Text size (ggplot mm) of every card on the slides: the size of the LQAS performance cards (label 2.8, value 7, detail 2.7 at the dashboard text scale 1.15 x 1.4).
# One definition so that the cards of all slides read the same.
SLM_CARD_MM <- c(label = 4.51, value = 11.27, sub = 4.35)
# figures that are always drawn as tall as the slide area (their blocks grow with the slide) even when their natural height is under 5 in: the two admin charts
SLM_FILL_KEYS <- c("m_admin_vacc", "m_admin_cov")
# a takeaway banner (dark teal strip, white text) under a figure, like the ones of the LQAS and social mobilisation slides; the text is built from numbers the figure already shows.
# Any problem leaves the figure as it was.
slm_banner <- function(plot, txt, frac = 0.085, size = 5.6) {
  if (is.null(plot) || is.null(txt) || length(txt) != 1 || is.na(txt) || !nzchar(txt) || !requireNamespace("patchwork", quietly = TRUE)) return(plot)
  tryCatch({
    b <- ggplot2::ggplot() + ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1, fill = "#14454F", colour = NA) +
      ggplot2::annotate("text", x = 0.012, y = 0.5, label = txt, hjust = 0, fontface = "bold", size = size, colour = "white") +
      ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + ggplot2::theme_void() +
      ggplot2::theme(plot.margin = ggplot2::margin(2, 14, 8, 10), plot.background = ggplot2::element_rect(fill = "white", colour = NA))
    patchwork::wrap_plots(patchwork::wrap_elements(full = plot), b, ncol = 1, heights = c(1, frac))
  }, error = function(e) plot)
}
slm_msg_vacc <- function(r) tryCatch({
  cd <- admin_vacc_cards(r$doses_df, r$metrics); d <- admin_vacc_data(r$doses_df)
  tot <- tapply(d$m, d$floor_date, sum); pk <- names(tot)[which.max(tot)]
  top <- d[d$floor_date == as.Date(pk), ]; top <- top[which.max(top$m), ]
  paste0(cd[[1]]$value, " doses administered over ", dplyr::n_distinct(d$floor_date), " campaign months; the largest month is ", format(as.Date(pk), "%b %Y"), " with ",
         format(round(max(tot), 1), nsmall = 1), " M (", short_country(tools::toTitleCase(tolower(top$Country))), " ", format(round(top$m, 1), nsmall = 1), " M).")
}, error = function(e) NULL)
slm_msg_cov <- function(r) tryCatch({
  s <- admin_cm_summary(r$dist_df)
  sprintf("%d of %d campaigns reached 95%% coverage in at least 95%% of districts; %d are below 80%% and need follow-up.", s$n_green, s$n_all, s$n_red)
}, error = function(e) NULL)
SLM_WEEKLY <- c("scope", "m_admin_vacc", "m_admin_cov", "m_lqas_exec", "m_lqas_stack", "m_reasons", "m_im_cards", "m_im_cv95", "m_im_opfail", "m_im_sm")

# APP_TEXT_SCALE is read by tsz() from the environment of the tsz() that a chart function sees: the app's own environment when app.R is run by shiny::runApp()
# (app.R defines it there, 1.4) and/or the global one (a tsz() defined by a sourced file, which reads the global value). Which one a given chart function uses depends on
# where its file was sourced, so the scale is set in EVERY environment that may be read: the global one, and each environment (and its parents up to the global one) of tsz(),
# of this file's functions and of the chart functions. The previous values are put back afterwards.
# The text scale of all the OTHER slides (admin, LQAS, reasons, IM): set in the one environment where tsz() lives, as before (the sizes the owner approved). Only the scope slide
# uses the wider slm_set_scale() below.
slm_scale_env <- function() {
  e <- if (exists("tsz", mode = "function")) environment(get("tsz", mode = "function")) else globalenv()
  while (!identical(e, emptyenv())) { if (exists("APP_TEXT_SCALE", envir = e, inherits = FALSE)) return(e); e <- parent.env(e) }
  globalenv()
}
slm_scale_envs <- function() {
  cand <- list(globalenv())
  for (nm in c("tsz", "slm_build", "generate_scope_plots_app", "lq_cards_row_gg", "admin_vacc_with_cards_gg")) {
    f <- get0(nm, mode = "function"); if (!is.null(f)) cand <- c(cand, list(environment(f)))
  }
  envs <- list()
  add <- function(e) { for (x in envs) if (identical(x, e)) return(invisible()); envs[[length(envs) + 1]] <<- e }
  for (e in cand) { while (is.environment(e) && !identical(e, emptyenv())) { add(e); if (identical(e, globalenv())) break; e <- parent.env(e) } }
  Filter(function(e) identical(e, globalenv()) || exists("APP_TEXT_SCALE", envir = e, inherits = FALSE), envs)
}
slm_set_scale <- function(scale) {
  envs <- slm_scale_envs()
  old <- lapply(envs, function(e) get0("APP_TEXT_SCALE", envir = e, inherits = FALSE, ifnotfound = NULL))
  for (e in envs) assign("APP_TEXT_SCALE", scale, envir = e)
  function() for (k in seq_along(envs)) {
    if (is.null(old[[k]])) { if (exists("APP_TEXT_SCALE", envir = envs[[k]], inherits = FALSE)) rm("APP_TEXT_SCALE", envir = envs[[k]]) } else assign("APP_TEXT_SCALE", old[[k]], envir = envs[[k]])
  }
}
# run expr with the text of the charts at `scale` (1 = the dashboard's original sizes), then put the previous values back
slm_with_text_scale <- function(scale, expr) {
  back <- slm_set_scale(scale); on.exit(back(), add = TRUE)
  force(expr)
}

slm_call <- function(fn, args, keep_null = character(0)) {
  fm <- names(formals(fn))
  if (!("..." %in% fm)) args <- args[names(args) %in% fm]
  nul <- vapply(args, is.null, logical(1)); args <- args[!nul | names(args) %in% keep_null]
  do.call(fn, args)
}
slm_fig <- function(plot, h, w = 13) { if (is.null(plot)) stop("nothing to draw for these filters"); list(plot = plot, w = w, h = h) }
slm_period_txt <- function(ctx) if (!is.null(ctx$months)) paste("Last", ctx$months, "months") else if (!is.null(ctx$years)) paste("Year", paste(ctx$years, collapse = ", ")) else "All available data"

# the Independent Monitoring data, filtered like the IM Overview tab (once per generation)
slm_im_df <- function(ctx) {
  ims_prepare(ims_load(), afro_blocks = ctx$afro_blocks, block = ctx$block, countries = ctx$countries,
              provinces = ctx$provinces, districts = ctx$districts, x_months = ctx$months, years = ctx$years)
}

slm_admin_args <- function(ctx) list(admin_data = ctx$admin_data, afro_blocks = ctx$afro_blocks, x_months = ctx$months, year_selection = ctx$years,
                                     block_selection = if (is.null(ctx$block)) "All" else ctx$block, country_selection = ctx$countries)

# the reporting window of the deck: the first and the last month to show (a month with no campaign inside it is shown as empty, not skipped). "Last N months" = the N months ending
# this month; "Year(s)" = January of the first year to December of the last (not past this month); NULL (all available data) = the range of the data, as before.
slm_window <- function(ctx) {
  today <- as.Date(format(Sys.Date(), "%Y-%m-01"))
  if (!is.null(ctx$months) && is.numeric(ctx$months) && ctx$months >= 1) return(c(rev(seq(today, by = "-1 month", length.out = ctx$months))[1], today))
  if (!is.null(ctx$years) && length(ctx$years)) return(c(as.Date(sprintf("%d-01-01", min(ctx$years))), min(as.Date(sprintf("%d-12-01", max(ctx$years))), today)))
  NULL
}

# the figure is drawn to its PNG inside this function, while slide mode is on (ggplot evaluates part of its aesthetics only when it is printed)
slm_build <- function(key, ctx) {
  # slide mode: compact cards, no repeated figure titles, the dashboard's original text size (the slide title says what the figure is)
  senv <- slm_scale_env()
  old_c <- get0("SLM_COMPACT", ifnotfound = NULL); old_t <- get0("APP_TEXT_SCALE", envir = senv, inherits = FALSE, ifnotfound = NULL)
  old_w <- get0("SLM_WINDOW", ifnotfound = NULL)
  assign("SLM_COMPACT", TRUE, envir = globalenv()); assign("APP_TEXT_SCALE", 1, envir = senv)
  w <- slm_window(ctx); if (is.null(w)) { if (exists("SLM_WINDOW", envir = globalenv())) rm("SLM_WINDOW", envir = globalenv()) } else assign("SLM_WINDOW", w, envir = globalenv())
  restore <- function() { if (is.null(old_c)) { if (exists("SLM_COMPACT", envir = globalenv())) rm("SLM_COMPACT", envir = globalenv()) } else assign("SLM_COMPACT", old_c, envir = globalenv())
                          if (is.null(old_w)) { if (exists("SLM_WINDOW", envir = globalenv())) rm("SLM_WINDOW", envir = globalenv()) } else assign("SLM_WINDOW", old_w, envir = globalenv())
                          if (!is.null(old_t)) assign("APP_TEXT_SCALE", old_t, envir = senv) }
  on.exit(restore(), add = TRUE)
  fig <- switch(key,
    m_admin_vacc = {
      r <- slm_call(admin_vaccinated_summary, slm_admin_args(ctx), keep_null = "x_months")
      if (is.null(r$doses_df) || !nrow(r$doses_df)) stop("no administrative data for these filters")
      slm_fig(slm_banner(admin_vacc_with_cards_gg(r$doses_df, r$block_display, r$period_text, r$metrics), slm_msg_vacc(r)), admin_vacc_height_cards(r$doses_df))
    },
    m_admin_cov = {
      r <- slm_call(admin_coverage_summary, slm_admin_args(ctx), keep_null = "x_months")
      if (is.null(r$dist_df) || !nrow(r$dist_df)) stop("no administrative data for these filters")
      slm_fig(slm_banner(admin_cm_with_cards_gg(r$dist_df, r$block_display, r$period_text, r$metrics), slm_msg_cov(r)), admin_country_month_height_cards(r$dist_df))
    },
    m_lqas_exec = {
      single_year <- if (length(ctx$years) == 1) ctx$years else NULL
      lq <- slm_call(generate_lqas_summary_map_optimized,
                     c(list(data = ctx$dat, x = ctx$months, y = single_year, performance_ranges = NULL, show_province_labels = FALSE, block_type = "afro"), ctx$geo_args, ctx$lookups))
      g <- lqas_exec_gg(lq)
      f <- slm_fig(g, lqas_exec_height(lq))
      # editable deck: the cards are drawn as native PowerPoint shapes (one shape per card, text inside it) over an empty strip, so the chart of the slide has a blank cards row
      if (isTRUE(ctx$editable) && exists("lqas_exec_cards", mode = "function")) {
        ge <- tryCatch(lqas_exec_gg(lq, native_cards = TRUE), error = function(e) NULL); cs <- tryCatch(lqas_exec_cards(lq), error = function(e) NULL)
        if (!is.null(ge) && !is.null(cs)) { f$plot_edit <- ge; f$cards <- cs }
      }
      f
    },
    m_lqas_stack = {
      # the stacked bars of the District Performance tab: share of district results in each performance band, one bar per country, dashed line at 80% high
      single_year <- if (length(ctx$years) == 1) ctx$years else NULL
      res <- slm_call(district_lqas_performance,
                      c(list(data = ctx$dat, x_months = if (is.null(single_year)) ctx$months else NULL, year_selection = single_year, block_type = "afro"), ctx$geo_args, ctx$lookups))
      if (is.null(res$filtered_data) || !nrow(res$filtered_data)) stop("no LQAS results for these filters")
      slm_fig(lqas_perf_stack_gg(res$filtered_data, res$selection, by_month = FALSE, period_text = res$period_info, vertical = TRUE),
              lqas_perf_stack_height(res$filtered_data, res$selection, by_month = FALSE, vertical = TRUE))
    },
    m_reasons = {
      single_year <- if (length(ctx$years) == 1) ctx$years else NULL
      filt <- refusal_filter_lqas(ctx$dat, x_months = if (is.null(single_year)) ctx$months else NULL, specific_month = NULL, specific_year = single_year,
                                  block_selection = ctx$block, country_selection = ctx$countries,
                                  province_selection = ctx$provinces, district_selection = ctx$districts, block_definition = ctx$afro_blocks)
      g <- reason_heat_gg(filt, c("traditional", "nc", "absence"), "country", attr(filt, "period_label"))
      slm_fig(g$plot, g$height)
    },
    m_im_cards  = { df <- ctx$im_df; if (is.null(df)) stop("no Independent Monitoring records for these filters"); slm_fig(imw_cards_fig(df, slm_period_txt(ctx)), 5.6) },
    m_im_cv95   = { df <- ctx$im_df; if (is.null(df)) stop("no Independent Monitoring records for these filters"); r <- imw_cv95_fig(df, slm_period_txt(ctx)); slm_fig(slm_banner(r$plot, r$msg), r$height) },
    m_im_opfail = { df <- ctx$im_df; if (is.null(df)) stop("no Independent Monitoring records for these filters"); slm_fig(imw_opfail_fig(df, slm_period_txt(ctx)), 6) },
    m_im_sm     = { df <- ctx$im_df; if (is.null(df)) stop("no Independent Monitoring records for these filters"); slm_fig(imw_sm_fig(df, slm_period_txt(ctx)), 6.4) },
    stop("unknown analysis: ", key))
  # ctx$canvas (optional): named widths in inches ("default" and/or a key). A figure is then drawn on a canvas that wide (13 = the usual page) and, when it is a tall one,
  # as high as the area of the slide allows (ctx$hmax is that height for a 13 in wide canvas): the text keeps its size in points, so on a wider canvas it is smaller
  # relative to the figure once the figure is put on the slide. ctx$dpi (optional) is the resolution of the PNG.
  cw <- NA_real_
  if (!is.null(ctx$canvas)) cw <- unname(if (!is.na(ctx$canvas[key])) ctx$canvas[key] else ctx$canvas["default"])
  if (!is.na(cw) && !is.null(ctx$hmax)) {
    hcap <- ctx$hmax * cw / 13
    fig$h <- if (fig$h >= 5 || key %in% SLM_FILL_KEYS) hcap else min(fig$h, hcap)
    fig$w <- cw
  } else fig$h <- min(fig$h, if (is.null(ctx$hmax)) 6.4 else ctx$hmax)
  fig$png <- slm_png(fig, dpi = if (is.null(ctx$dpi)) 150 else ctx$dpi)
  if (isTRUE(ctx$editable)) {
    gg <- slm_grob(if (!is.null(fig$plot_edit)) fig$plot_edit else fig$plot, fig$w, fig$h, if (is.null(ctx$dpi)) 150 else ctx$dpi)
    if (!is.null(gg)) { fig$grob <- gg$grob; fig$points <- gg$points; fig$rasterized <- gg$rasterized } else fig$cards <- NULL     # no editable chart: the picture (with its cards) is used
  }
  fig
}

# Editable slides: the finished chart as a grob, built NOW (while slide mode and the text scale are on), and the number of drawing points in it (a map holds tens of thousands,
# a bar chart a few hundred). wkd_assemble() puts a grob in the slide as native PowerPoint shapes (package rvg) when the owner asks for editable slides.
slm_grob_points <- function(g) {
  if (inherits(g, "gtable")) return(sum(vapply(g$grobs, slm_grob_points, numeric(1))))
  if (inherits(g, "gTree")) return(sum(vapply(as.list(g$children), slm_grob_points, numeric(1))))
  n <- tryCatch(length(g$x), error = function(e) 0L)
  if (is.numeric(n) && length(n) == 1) as.numeric(n) else 0
}
# A map holds tens of thousands of points and would make an editable slide too heavy. The heavy parts (any branch of the chart with more than `limit` points: the district outlines)
# are drawn once, alone, into a transparent PNG at the size of the figure and put back as ONE picture on top of the rest; everything else (text, bars, legends, axes, cards) stays
# vector. The picture lies exactly where the shapes were, so the figure looks the same as when it is printed whole.
slm_grob_children <- function(g) if (inherits(g, "gtable")) g$grobs else if (inherits(g, "gTree")) as.list(g$children) else list()
# The order in which the children of a container are DRAWN (a gtable draws by layout z, a gTree by its child order)
slm_draw_order <- function(g) {
  n <- length(slm_grob_children(g))
  if (inherits(g, "gtable") && n > 0 && !is.null(g$layout$z) && length(g$layout$z) == n) order(g$layout$z) else seq_len(n)
}
# Splits a chart into what stays vector and what becomes ONE picture, keeping the stacking order:
#   "heavy" = the heavy branches only (the district outlines, they go into the picture)
#   "below" = the light branches drawn BEFORE the last heavy branch of their container (drawn under the picture)
#   "above" = the light branches drawn AFTER the last heavy branch (drawn over the picture: e.g. Western Sahara in dark grey, which the maps add as the last layer;
#             before, it was drawn under the picture and the Africa background of the picture hid it)
# ctx (an environment, optional, "heavy" mode only): the heavy leaves are grouped by the container that holds them (for a map: its panel); ctx$n counts these containers and,
# when ctx$target is set, only the leaves of that container are kept. One picture per map instead of one picture for the whole slide.
slm_walk <- function(g, limit, mode, ctx = NULL) {
  if (isTRUE(mode)) mode <- "heavy" else if (identical(mode, FALSE)) mode <- "below"
  p <- slm_grob_points(g); kids <- slm_grob_children(g)
  if (p <= limit) return(if (mode == "below") g else grid::nullGrob())                # a light branch (its place is decided by its container)
  kp <- if (length(kids)) vapply(kids, slm_grob_points, numeric(1)) else numeric(0)
  if (!length(kids) || !any(kp > limit)) return(if (mode == "heavy") g else grid::nullGrob())   # a heavy branch with nothing lighter inside
  ord <- slm_draw_order(g); pos <- match(seq_along(kids), ord)                            # pos[i] = drawing rank of child i
  last <- max(pos[kp > limit])
  unit_id <- NA_integer_
  if (mode == "heavy" && !is.null(ctx)) {
    leaf <- vapply(seq_along(kids), function(i) kp[i] > limit && (!length(slm_grob_children(kids[[i]])) || !any(vapply(slm_grob_children(kids[[i]]), slm_grob_points, numeric(1)) > limit)), logical(1))
    if (any(leaf)) { ctx$n <- ctx$n + 1L; unit_id <- ctx$n }
  }
  new <- lapply(seq_along(kids), function(i) {
    k <- kids[[i]]
    if (mode == "heavy") {
      if (kp[i] <= limit) return(grid::nullGrob())
      if (!is.null(ctx) && !is.null(ctx$target) && !is.na(unit_id) && unit_id != ctx$target && !any(vapply(slm_grob_children(k), slm_grob_points, numeric(1)) > limit)) return(grid::nullGrob())
      return(slm_walk(k, limit, "heavy", ctx))
    }
    if (mode == "below")  return(if (pos[i] <= last) slm_walk(k, limit, "below") else grid::nullGrob())
    if (pos[i] > last) k else if (kp[i] > limit) slm_walk(k, limit, "above") else grid::nullGrob()     # "above"
  })
  if (inherits(g, "gtable")) g$grobs <- new
  else { names(new) <- names(g$children); g <- grid::setChildren(g, do.call(grid::gList, new)) }
  g
}
# One transparent picture of a heavy grob (or of one map of it): the whole canvas is drawn, then cropped to the part that holds ink, and placed back at the same place
slm_raster_unit <- function(heavy, w, h, dpi) {
  f <- tempfile(fileext = ".png")
  if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png(f, width = w, height = h, units = "in", res = dpi, background = "transparent")
  else grDevices::png(f, width = w, height = h, units = "in", res = dpi, bg = "transparent")
  ok <- tryCatch({ grid::grid.newpage(); grid::grid.draw(heavy); TRUE }, error = function(e) e)
  grDevices::dev.off()
  if (!isTRUE(ok)) stop(conditionMessage(ok))
  img <- png::readPNG(f); H <- dim(img)[1]; W <- dim(img)[2]
  if (dim(img)[3] < 4) return(grid::rasterGrob(img, x = 0.5, y = 0.5, width = grid::unit(1, "npc"), height = grid::unit(1, "npc"), interpolate = TRUE))
  ink <- img[, , 4] > 0
  rr <- which(rowSums(ink) > 0); cc <- which(colSums(ink) > 0)
  if (!length(rr) || !length(cc)) return(grid::nullGrob())
  r0 <- min(rr); r1 <- max(rr); c0 <- min(cc); c1 <- max(cc)
  grid::rasterGrob(img[r0:r1, c0:c1, , drop = FALSE], x = grid::unit((c0 - 1) / W, "npc"), y = grid::unit(1 - r1 / H, "npc"), width = grid::unit((c1 - c0 + 1) / W, "npc"),
                   height = grid::unit((r1 - r0 + 1) / H, "npc"), just = c("left", "bottom"), interpolate = TRUE)
}
slm_grob <- function(plot, w = NULL, h = NULL, dpi = 200, limit = 3000) {
  g <- tryCatch(if (inherits(plot, "patchwork")) patchwork::patchworkGrob(plot) else ggplot2::ggplotGrob(plot), error = function(e) NULL)
  if (is.null(g)) return(NULL)
  pts <- tryCatch(slm_grob_points(g), error = function(e) 0)
  if (pts <= limit) return(list(grob = g, points = pts, rasterized = 0))
  if (is.null(w) || is.null(h) || !requireNamespace("png", quietly = TRUE)) return(list(grob = g, points = pts, rasterized = 0))
  tryCatch({
    below <- slm_walk(g, limit, "below"); above <- slm_walk(g, limit, "above")
    cx <- new.env(); cx$n <- 0L; cx$target <- 0L; invisible(slm_walk(g, limit, "heavy", cx))     # how many maps (containers of heavy layers) are there
    pics <- if (cx$n >= 2) lapply(seq_len(cx$n), function(k) { cx$n <- 0L; cx$target <- k; slm_raster_unit(slm_walk(g, limit, "heavy", cx), w, h, dpi) })
            else list(slm_raster_unit(slm_walk(g, limit, "heavy"), w, h, dpi))
    vec <- slm_grob_points(below) + slm_grob_points(above)
    below$name <- "slm_below"; above$name <- "slm_above"       # two copies of the same chart must not share a name (a gTree keeps one child per name)
    for (k in seq_along(pics)) pics[[k]]$name <- paste0("slm_map_", k)
    list(grob = do.call(grid::grobTree, c(list(below), pics, list(above))), points = vec, rasterized = pts - vec, pictures = length(pics))
  }, error = function(e) list(grob = g, points = pts, rasterized = 0))
}

# PNG of a figure (the same device settings as the slide builder)
slm_png <- function(fig, dpi = 150) {
  if (!is.null(fig$png) && file.exists(fig$png)) return(fig$png)
  f <- tempfile(fileext = ".png")
  if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png(f, width = fig$w, height = fig$h, units = "in", res = dpi, background = "white")
  else grDevices::png(f, width = fig$w, height = fig$h, units = "in", res = dpi, bg = "white")
  ok <- tryCatch({ print(fig$plot); TRUE }, error = function(e) e)
  grDevices::dev.off()
  if (!isTRUE(ok)) stop(conditionMessage(ok))
  f
}
