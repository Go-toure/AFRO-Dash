# im_slides_modern.R -- static IM figures with the IM Overview definitions (cards, districts at 95% by country and month, operational failure, social mobilisation).
# Used by the weekly deck job (SIA_data_operations_and_analytics/tools/weekly_deck.R) and by the Generate Slides tab. Needs im_overview_module.R and im_slides.R loaded first.
# Needs the dashboard definitions loaded (im_overview_module.R helpers, im_slides.R) and a prepared IM data frame (lower-case names).
IMW <- list(green = "#3D8B6E", gold = "#E3B23C", red = "#B83B5E", blue = "#2F7F9E", navy = "#005C97", ink = "#1A2637", muted = "#66737A", purple = "#7A5C99", teal = "#1F7A8C", orange = "#E08A3C")
imw_num <- function(x) format(round(as.numeric(x)), big.mark = ",", scientific = FALSE, trim = TRUE)
# All cards of the slides use the text size of the LQAS performance cards (SLM_CARD_MM in slides_modern.R): label, big value, detail.
imw_card_mm <- function() get0("SLM_CARD_MM", ifnotfound = c(label = 4.51, value = 11.27, sub = 4.35))
imw_card <- function(value, label, sub = "", col = IMW$navy, vsize = NULL, cap = NULL, wrap = 40) {
  mm <- imw_card_mm(); sub <- paste(strwrap(sub, wrap), collapse = "\n")
  ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0.01, xmax = 0.99, ymin = 0.06, ymax = 0.94, fill = col, alpha = 0.08, colour = NA) +
    ggplot2::annotate("rect", xmin = 0.01, xmax = 0.024, ymin = 0.06, ymax = 0.94, fill = col, colour = NA) +
    ggplot2::annotate("text", x = 0.05, y = 0.80, label = toupper(label), hjust = 0, fontface = "bold", size = mm[["label"]], colour = IMW$muted) +
    ggplot2::annotate("text", x = 0.05, y = 0.55, label = value, hjust = 0, fontface = "bold", size = mm[["value"]], colour = col) +
    ggplot2::annotate("text", x = 0.05, y = 0.36, label = sub, hjust = 0, vjust = 1, size = mm[["sub"]], colour = IMW$ink, lineheight = 0.95) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + ggplot2::theme_void() +
    ggplot2::theme(plot.margin = ggplot2::margin(2, 4, 2, 4))
}
imw_head <- function(title, sub) {
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0.68, label = title, hjust = 0, fontface = "bold", size = if (isTRUE(get0("SLM_COMPACT", ifnotfound = FALSE))) 4.4 else 6, colour = IMW$ink) +
    ggplot2::annotate("text", x = 0, y = 0.22, label = sub, hjust = 0, size = if (isTRUE(get0("SLM_COMPACT", ifnotfound = FALSE))) 2.5 else 3.2, colour = IMW$muted) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + ggplot2::theme_void() + ggplot2::theme(plot.margin = ggplot2::margin(6, 10, 2, 10))
}
imw_banner <- function(txt, col = IMW$navy, size = 3.6) {
  ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1, fill = col, colour = NA) +
    ggplot2::annotate("text", x = 0.012, y = 0.5, label = txt, hjust = 0, fontface = "bold", size = size, colour = "white") +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + ggplot2::theme_void() + ggplot2::theme(plot.margin = ggplot2::margin(2, 10, 6, 10))
}
imw_row <- function(...) cowplot::plot_grid(plotlist = list(...), nrow = 1)
imw_period <- function(df) {
  dc <- intersect(c("round_start_date", "start_date_im_end", "start_date"), names(df))[1]
  d <- suppressWarnings(as.Date(df[[dc]])); d <- d[!is.na(d)]
  if (length(d)) paste(format(min(d), "%b %Y"), "to", format(max(d), "%b %Y")) else ""
}

# slide 6: the intelligence cards
imw_cards_fig <- function(df, period_txt) {
  dfr <- ims_with_risk(df)
  tp <- sum(df$u5_present, na.rm = TRUE); tf <- sum(df$u5_fm, na.rm = TRUE)
  aw <- if ("awareness_rate" %in% names(dfr)) mean(dfr$awareness_rate, na.rm = TRUE) else NA_real_
  key <- intersect(c("country", "response", "vaccine_type", "roundnumber"), names(df))
  n_round <- nrow(unique(df[, key, drop = FALSE]))
  hh <- sum(as.numeric(df$number_of_hh_visited), na.rm = TRUE)
  top <- imw_row(imw_card(imw_num(hh), "HOUSEHOLDS VISITED", "households checked by the monitors", IMW$navy, 9, 7),
                 imw_card(imw_num(tf), "CHILDREN FOUND VACCINATED", paste0("of ", imw_num(tp), " children checked"), IMW$green, 9, 7),
                 imw_card(imw_num(max(tp - tf, 0)), "MISSED CHILDREN", paste0(sprintf("%.1f%%", 100 * max(tp - tf, 0) / max(tp, 1)), " of children checked"), IMW$red, 9, 7),
                 imw_card(if (is.na(aw)) "-" else sprintf("%.1f%%", 100 * aw), "CAREGIVER AWARENESS", "target 80%", IMW$gold, 9, 7))
  small <- imw_row(imw_card(imw_num(n_round), "Campaign rounds", "", IMW$navy, 6.5, 5.5), imw_card(imw_num(length(unique(df$country))), "Countries", "", IMW$navy, 6.5, 5.5),
                   imw_card(imw_num(nrow(unique(df[, intersect(c("country", "province"), names(df)), drop = FALSE]))), "Provinces", "", IMW$navy, 6.5, 5.5),
                   imw_card(imw_num(nrow(unique(df[, intersect(c("country", "province", "district"), names(df)), drop = FALSE]))), "Districts", "", IMW$navy, 6.5, 5.5))
  # takeaway under the cards (numbers of the cards above)
  msg <- tryCatch(sprintf("%.1f%% of the children checked were missed; caregiver awareness is %s (target 80%%).", 100 * max(tp - tf, 0) / max(tp, 1), if (is.na(aw)) "not available" else sprintf("%.1f%%", 100 * aw)), error = function(e) NULL)
  if (is.null(msg)) cowplot::plot_grid(imw_head("AFRO Regional Independent Monitoring Intelligence", paste0(period_txt, "  |  ", imw_period(df), "  |  generated ", format(Sys.Date(), "%d %b %Y"))),
                     top, small, ncol = 1, rel_heights = c(0.8, 1.5, 1.5)) -> g
  else cowplot::plot_grid(imw_head("AFRO Regional Independent Monitoring Intelligence", paste0(period_txt, "  |  ", imw_period(df), "  |  generated ", format(Sys.Date(), "%d %b %Y"))),
                     top, small, imw_banner(msg, col = "#14454F", size = 4.4), ncol = 1, rel_heights = c(0.8, 1.5, 1.5, 0.55)) -> g
  g
}

# slide 7: share of districts at 95% coverage, by country and month (the box view, same table as the module)
imw_cv95_fig <- function(df, period_txt) {
  dc <- intersect(c("round_start_date", "start_date_im_end", "start_date"), names(df))[1]
  uid <- intersect(c("country", "province", "district"), names(df))
  d2 <- df
  d2$cam_date <- as.Date(d2[[dc]])
  d2 <- d2[!is.na(d2$cam_date) & !is.na(d2$country), , drop = FALSE]
  d2$period_key <- paste0(lubridate::year(d2$cam_date), sprintf("%02d", lubridate::month(d2$cam_date)))
  d2$district_id <- do.call(paste, c(as.list(d2[uid]), list(sep = "|")))
  a <- dplyr::summarise(dplyr::group_by(d2, country, period_key, district_id), dist_cv = sum(as.numeric(u5_fm), na.rm = TRUE) / pmax(sum(as.numeric(u5_present), na.rm = TRUE), 1), .groups = "drop")
  tbl <- dplyr::summarise(dplyr::group_by(a, country, period_key), n_dist = dplyr::n_distinct(district_id), n_cv95 = sum(dist_cv >= 0.95), prop_cv95 = n_cv95 / n_dist, .groups = "drop")
  tbl <- as.data.frame(tbl)
  K <- IM_CV95_COL
  v <- round(100 * tbl$prop_cv95); v <- v[!is.na(v)]; n <- length(v)
  n95 <- sum(v >= 95); nmid <- sum(v >= 80 & v < 95); nlow <- sum(v < 80)
  pct <- function(k) paste0(round(100 * k / max(n, 1)), "% of campaigns")
  cards <- imw_row(imw_card(paste0(n95, " of ", n), "Campaigns at 95%+", paste0("in at least 95% of districts (", pct(n95), ")"), K$green),
                   imw_card(as.character(nmid), "Close to target", paste0("80 to 94% of districts (", pct(nmid), ")"), K$gold),
                   imw_card(as.character(nlow), "Below 80%", paste0("of districts at 95% coverage (", pct(nlow), ")"), K$red))
  hh <- max(4, 0.52 * max(table(im_cv95_stack_data(tbl)$mlab)) + 2.2)
  main <- im_cv95_stack_gg(tbl)
  list(plot = cowplot::plot_grid(imw_head("Campaign coverage by country and month", paste0(period_txt, "  |  share of each country's monitored districts at 95% coverage or more  |  green = 95% or more, amber = 80 to 94%, red = below 80%")), cards, main, ncol = 1, rel_heights = if (isTRUE(get0("SLM_COMPACT", ifnotfound = FALSE))) c(0.85, 1.8, hh) else c(0.8, 1.8, hh)),
       height = hh + (if (isTRUE(get0("SLM_COMPACT", ifnotfound = FALSE))) 2.65 else 2.6),
       msg = if (n > 0) sprintf("%d of %d campaigns reached 95%% coverage in at least 95%% of the monitored districts; %d %s below 80%% and need%s follow-up.", n95, n, nlow, if (nlow == 1) "is" else "are", if (nlow == 1) "s" else "") else NULL)
}

# slide 8: operational failure profile
imw_opfail_fig <- function(df, period_txt) {
  needed <- c("r_non_fm_absent", "r_non_fm_nc", "r_non_fm_hh_notvisited", "r_non_fm_hh_notrevisited")
  if (!all(needed %in% names(df))) stop("missing r_non_fm_* columns")
  grp <- intersect(c("country", "province", "district", "response", "roundnumber"), names(df))
  mc <- if ("missed_child" %in% names(df)) "missed_child" else NA
  op <- dplyr::summarise(dplyr::group_by(df, dplyr::across(dplyr::all_of(grp))),
    missed_child = if (!is.na(mc)) sum(.data[[mc]], na.rm = TRUE) else sum(pmax(as.numeric(u5_present) - as.numeric(u5_fm), 0), na.rm = TRUE),
    absent = sum(r_non_fm_absent, na.rm = TRUE), non_compliance = sum(r_non_fm_nc, na.rm = TRUE),
    house_not_visited = sum(r_non_fm_hh_notvisited, na.rm = TRUE), house_not_revisited = sum(r_non_fm_hh_notrevisited, na.rm = TRUE), .groups = "drop")
  op <- dplyr::mutate(op, type = dplyr::case_when(
    house_not_visited >= house_not_revisited & house_not_visited >= absent & house_not_visited >= non_compliance & house_not_visited > 0 ~ "Team did not visit households",
    house_not_revisited >= house_not_visited & house_not_revisited >= absent & house_not_revisited >= non_compliance & house_not_revisited > 0 ~ "Weak revisit / supervision failure",
    absent >= house_not_visited & absent >= house_not_revisited & absent >= non_compliance & absent > 0 ~ "Population absence / timing issue",
    non_compliance >= house_not_visited & non_compliance >= house_not_revisited & non_compliance >= absent & non_compliance > 0 ~ "Community resistance / refusal",
    missed_child == 0 ~ "No operational failure detected", TRUE ~ "Mixed / other operational issue"))
  tbl <- dplyr::arrange(dplyr::filter(dplyr::summarise(dplyr::group_by(dplyr::filter(op, type != "No operational failure detected"), type), total = sum(missed_child, na.rm = TRUE), .groups = "drop"), total > 0), dplyr::desc(total))
  if (!nrow(tbl)) stop("no operational failure")
  tbl$type <- factor(tbl$type, levels = rev(tbl$type))
  # drawn like the "Operational Failure Profile" chart of the IM Overview tab: plain title, dark blue bars (#003F6B), labels next to the axis line, "10k" ticks, very light grid
  mx <- max(tbl$total, na.rm = TRUE)
  kfmt <- function(x) if (mx >= 10000) ifelse(x == 0, "0", paste0(format(x / 1000, trim = TRUE, scientific = FALSE), "k")) else imw_num(x)
  msg <- tryCatch({ tp <- tbl[which.max(tbl$total), ]; sprintf("%s is the main operational cause: %s of %s missed children (%d%%).", as.character(tp$type[1]), imw_num(tp$total[1]), imw_num(sum(tbl$total)), round(100 * tp$total[1] / sum(tbl$total))) }, error = function(e) NULL)
  g <- ggplot2::ggplot(tbl, ggplot2::aes(total, type)) +
    ggplot2::geom_col(fill = "#003F6B", width = 0.72) +
    ggplot2::geom_text(ggplot2::aes(label = imw_num(total)), hjust = -0.12, size = 5.2, colour = IMW$ink) +
    ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(8), labels = kfmt, limits = c(0, mx * 1.25), expand = ggplot2::expansion(mult = c(0, 0))) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = 0.5)) +
    ggplot2::labs(title = "Operational Failure Profile", x = "Missed Children", y = NULL) +
    ggplot2::theme_minimal(base_size = 14) +
    ggplot2::theme(plot.title = ggplot2::element_text(colour = IMW$ink, size = 17, margin = ggplot2::margin(b = 12)), plot.title.position = "plot",
                   panel.grid.major.y = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_line(colour = "#E9EEF3", linewidth = 0.5),
                   axis.line.y = ggplot2::element_line(colour = "#2B3A4A", linewidth = 0.5), axis.ticks.y = ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(colour = IMW$ink, size = 14, hjust = 1, margin = ggplot2::margin(r = 8)),
                   axis.text.x = ggplot2::element_text(colour = IMW$ink, size = 14), axis.title.x = ggplot2::element_text(colour = IMW$ink, size = 17, margin = ggplot2::margin(t = 16)),
                   plot.margin = ggplot2::margin(14, 24, 14, 18), plot.background = ggplot2::element_rect(fill = "white", colour = NA))
  if (is.null(msg) || !requireNamespace("patchwork", quietly = TRUE)) return(g)
  tryCatch(patchwork::wrap_plots(patchwork::wrap_elements(full = g), imw_banner(msg, col = "#14454F", size = 5.4), ncol = 1, heights = c(1, 0.085)), error = function(e) g)
}

# slide 9: social mobilisation (caregiver awareness) against coverage, by district.
# Drawn like the card of the IM Overview tab (the PNG of its "Social mobilisation vs coverage" capture): the four labelled quadrants with their counts, the CV target and awareness
# threshold lines with their labels, the 20% axis ticks, light grid, the three tinted cards with the same wording, and the dark teal advocacy banner.
IMW_SM <- list(teal = "#1F7A8C", orange = "#E08A3C", red = "#B83B5E", purple = "#7A5C99", green = "#3D8B6E", dark = "#14454F", ink = "#1A2637", muted = "#66737A", grid = "#E6EDF3")

# a tinted card with rounded corners and a coloured bar on its left (like the cards of the tab): small upper-case title, big number, a wrapped line of detail
imw_card_sm <- function(label, value, sub, col, wrap = 50) {
  mm <- imw_card_mm()
  sub <- paste(strwrap(sub, wrap), collapse = "\n")
  ggplot2::ggplot() +
    ggplot2::annotation_custom(grid::roundrectGrob(x = 0.5, y = 0.5, width = 0.985, height = 0.94, r = grid::unit(0.09, "snpc"),
                                                    gp = grid::gpar(fill = grDevices::adjustcolor(col, 0.07), col = grDevices::adjustcolor(col, 0.30), lwd = 1.1)),
                               xmin = 0, xmax = 1, ymin = 0, ymax = 1) +
    ggplot2::annotation_custom(grid::roundrectGrob(x = 0.0105, y = 0.5, width = 0.021, height = 0.94, r = grid::unit(0.5, "snpc"), gp = grid::gpar(fill = col, col = NA)),
                               xmin = 0, xmax = 1, ymin = 0, ymax = 1) +
    ggplot2::annotate("text", x = 0.055, y = 0.84, label = toupper(label), hjust = 0, vjust = 0.5, fontface = "bold", size = mm[["label"]], colour = "#5F6F73") +
    ggplot2::annotate("text", x = 0.055, y = 0.62, label = value, hjust = 0, vjust = 0.5, fontface = "bold", size = mm[["value"]], colour = col) +
    ggplot2::annotate("text", x = 0.055, y = 0.40, label = sub, hjust = 0, vjust = 1, size = mm[["sub"]], colour = IMW$ink, lineheight = 0.95) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + ggplot2::theme_void() + ggplot2::theme(plot.margin = ggplot2::margin(2, 4, 2, 4))
}
imw_head_sm <- function(title, sub) {
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0.70, label = title, hjust = 0, fontface = "bold", size = 6.2, colour = IMW_SM$ink) +
    ggplot2::annotate("text", x = 0, y = 0.20, label = sub, hjust = 0, fontface = "italic", size = 3.7, colour = "#55636F") +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + ggplot2::theme_void() + ggplot2::theme(plot.margin = ggplot2::margin(8, 12, 2, 12))
}
imw_banner_sm <- function(txt) {
  ggplot2::ggplot() +
    ggplot2::annotation_custom(grid::roundrectGrob(x = 0.5, y = 0.5, width = 1, height = 1, r = grid::unit(0.28, "snpc"), gp = grid::gpar(fill = IMW_SM$dark, col = NA)), xmin = 0, xmax = 1, ymin = 0, ymax = 1) +
    ggplot2::annotate("text", x = 0.012, y = 0.5, label = txt, hjust = 0, fontface = "bold", size = 4.6, colour = "white") +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + ggplot2::theme_void() + ggplot2::theme(plot.margin = ggplot2::margin(2, 12, 8, 12))
}

imw_sm_fig <- function(df, period_txt) {
  dfr <- ims_with_risk(df)
  if (!"awareness_rate" %in% names(dfr) || all(is.na(dfr$awareness_rate))) stop("no awareness data")
  grp <- intersect(c("country", "province", "district"), names(dfr))
  if (!"missed_child" %in% names(dfr)) dfr$missed_child <- pmax(as.numeric(dfr$u5_present) - as.numeric(dfr$u5_fm), 0)
  s <- dplyr::summarise(dplyr::group_by(dfr, dplyr::across(dplyr::all_of(grp))),
    cv_d = sum(as.numeric(u5_fm), na.rm = TRUE) / pmax(sum(as.numeric(u5_present), na.rm = TRUE), 1), awareness_rate = mean(awareness_rate, na.rm = TRUE),
    missed_child = sum(as.numeric(missed_child), na.rm = TRUE), .groups = "drop")
  s <- dplyr::filter(s, is.finite(awareness_rate), is.finite(cv_d))
  Q <- c("Low awareness + low coverage", "Low awareness but acceptable coverage", "High awareness but low coverage", "High awareness + good coverage")   # the order of the legend of the tab
  cols <- stats::setNames(c(IMW_SM$red, IMW_SM$orange, IMW_SM$purple, IMW_SM$teal), Q)
  s$quadrant <- Q[dplyr::case_when(s$awareness_rate < 0.80 & s$cv_d < 0.90 ~ 1L, s$awareness_rate < 0.80 & s$cv_d >= 0.90 ~ 2L, s$awareness_rate >= 0.80 & s$cv_d < 0.90 ~ 3L, TRUE ~ 4L)]
  s$quadrant <- factor(s$quadrant, levels = Q)
  s$sz <- pmax(pmin(sqrt(s$missed_child + 1) * 0.9, 15), 4.5)
  n <- nrow(s); q <- function(x) sum(s$quadrant == x)
  pc <- function(x) { v <- 100 * x / n; if (v < 10) sprintf("%.1f%%", v) else sprintf("%.0f%%", v) }
  set.seed(1); sp <- s[sample.int(n, min(n, 2000)), ]
  sp <- sp[order(sp$quadrant), ]                                    # one layer per quadrant in the order of the legend: the good-coverage dots are drawn last
  lab <- function(x, y, qq) ggplot2::annotate("label", x = x, y = y, parse = TRUE, label = sprintf("atop(bold('%s'), '%s areas')", qq, format(q(qq), big.mark = ",")),
                                              colour = cols[[qq]], fill = grDevices::adjustcolor("white", 0.85), label.size = 0.45, label.r = grid::unit(0, "pt"), label.padding = grid::unit(0.38, "lines"), size = 3.6)
  g <- ggplot2::ggplot(sp, ggplot2::aes(awareness_rate, cv_d)) +
    ggplot2::geom_vline(xintercept = 0.8, linetype = "dashed", colour = IMW_SM$muted, linewidth = 0.45) +
    ggplot2::geom_hline(yintercept = 0.9, linetype = "dashed", colour = IMW_SM$muted, linewidth = 0.45) +
    ggplot2::geom_point(ggplot2::aes(fill = quadrant, size = sz), shape = 21, colour = "white", stroke = 0.3, alpha = 0.78) +
    ggplot2::scale_fill_manual(values = cols, breaks = Q, drop = FALSE, name = NULL) + ggplot2::scale_size_continuous(range = c(0.8, 5.2), guide = "none") +
    lab(0.39, 1.075, Q[2]) + lab(0.92, 1.075, Q[4]) + lab(0.39, 0.48, Q[1]) + lab(0.92, 0.48, Q[3]) +
    ggplot2::annotate("text", x = 0.782, y = 0.20, label = "Awareness threshold: 80%", angle = 90, colour = IMW_SM$muted, size = 3.2, hjust = 0.5, vjust = 0.5) +
    ggplot2::annotate("text", x = 0.01, y = 0.875, label = "CV target: 90%", hjust = 0, colour = IMW_SM$muted, size = 3.2) +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, 0.2), labels = scales::percent_format(accuracy = 1)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, 0.2), labels = scales::percent_format(accuracy = 1)) +
    ggplot2::coord_cartesian(xlim = c(-0.02, 1.05), ylim = c(-0.02, 1.13), expand = FALSE) +
    ggplot2::labs(x = "Caregiver awareness rate (%)", y = "Vaccination coverage, IM (%)") +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(legend.position = "bottom", legend.text = ggplot2::element_text(colour = IMW_SM$ink, size = 9.5), legend.spacing.x = grid::unit(10, "pt"),
                   panel.grid.minor = ggplot2::element_blank(), panel.grid.major = ggplot2::element_line(colour = IMW_SM$grid, linewidth = 0.4),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA),
                   axis.title = ggplot2::element_text(colour = IMW_SM$ink, size = 10.5), axis.text = ggplot2::element_text(colour = "#3C4B5A", size = 9),
                   plot.margin = ggplot2::margin(6, 8, 4, 8)) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1, override.aes = list(size = c(3.4, 2.6, 3.4, 2.4), alpha = 1)))
  low <- s[s$awareness_rate < 0.80, ]
  topc <- if (nrow(low) && "country" %in% names(low)) head(sort(table(im_nice_name(low$country)), decreasing = TRUE), 4) else NULL
  top_txt <- if (!is.null(topc) && length(topc)) paste(strwrap(paste0(names(topc), " (", as.integer(topc), ")", collapse = "  ·  "), 50), collapse = "\n") else ""
  top_fig <- ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0.012, y = 0.88, hjust = 0, vjust = 1, fontface = "bold", size = imw_card_mm()[["sub"]], colour = IMW_SM$ink, label = if (nzchar(top_txt)) "Most low-awareness districts:" else "") +
    ggplot2::annotate("text", x = 0.012, y = 0.62, hjust = 0, vjust = 1, size = imw_card_mm()[["sub"]], colour = IMW_SM$ink, lineheight = 1.0, label = top_txt) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + ggplot2::theme_void()
  side <- cowplot::plot_grid(
    imw_card_sm("High awareness + good coverage", pc(q(Q[4])), paste0(format(q(Q[4]), big.mark = ","), " of ", format(n, big.mark = ","), " districts"), IMW_SM$green),
    imw_card_sm("Low awareness and low coverage", pc(q(Q[1])), paste0(format(q(Q[1]), big.mark = ","), " of ", format(n, big.mark = ","), " districts (awareness below 80%, coverage below 90%): priority for social mobilisation"), IMW_SM$red),
    imw_card_sm("High awareness but low coverage", pc(q(Q[3])), paste0(format(q(Q[3]), big.mark = ","), " of ", format(n, big.mark = ","), " districts (awareness 80% or more, coverage below 90%): check operations and microplans"), IMW_SM$purple),
    top_fig, ncol = 1, rel_heights = c(1, 1.12, 1.12, 0.8))
  body <- cowplot::plot_grid(g, side, nrow = 1, rel_widths = c(2.05, 1))
  a <- tryCatch({ d <- suppressWarnings(as.Date(df[[intersect(c("round_start_date", "start_date_im_end", "start_date"), names(df))[1]]])); d <- d[!is.na(d)]
                  if (length(d)) { x <- format(min(d), "%B %Y"); y <- format(max(d), "%B %Y"); if (x == y) x else paste(x, "–", y) } else "" }, error = function(e) "")
  out <- cowplot::plot_grid(imw_head_sm("Social mobilisation vs coverage", paste0("Caregiver awareness and monitored coverage by district", if (nzchar(a)) paste0(", ", a) else "", " (", format(n, big.mark = ","), " districts)")), body,
                            imw_banner_sm("Advocacy: intensify pre-campaign mobilisation where awareness is below 80%."), ncol = 1, rel_heights = c(0.5, 4, 0.42))
  cowplot::ggdraw(out) + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = "#D5DFE8", linewidth = 0.7))
}
