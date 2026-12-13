# ============================================================
# SIA Scope Analysis: Interactive Map (tab "Interactive Map" of the Scope page)
#
# Same engine and the same look as the Interactive Map of District Performance (district_performance_optimized.R):
#   * the map is ONE plain SVG drawn in the browser (hover, scroll to zoom, drag to pan, double-click to reset, "Save picture");
#   * the outlines are simplified and turned into SVG paths only for the districts that are needed, once per R session;
#   * the analysis behind the map is kept in memory for every visitor with the same filters (perf_im_res_cached);
#   * the map loads by itself (no Run button): the geography and vaccine filters on the left drive it, every month of the Scope
#     data is read once, and the period (last 3 / 6 / 12 months, all, a year) is chosen on the map itself;
#   * a month change only swaps colours and texts (the zoom is kept); the first month is prepared by the start-up warm-up.
# Views: One map (a month), Whole period (a district is in scope if it appeared in any round of the period; a district covered
# with more than one vaccine type is "Mixed (varies by round)", as on the Scope Summary Map) and All maps (one small map per month,
# the 16:9 picture of the download button).
# Functions reused from district_performance_optimized.R (it is sourced first): perf_im_path_geo, perf_im_range, perf_im_hex,
# perf_im_res_cached, perf_im_grid_ncol, PERF_IM_JS, PERF_IM_CSS, LQAS_MAP_UI.
# ============================================================

SCOPE_IM_COLS <- c(
  "nOPV2" = "#6495ED", "bOPV" = "#FFD700", "nOPV2 & bOPV" = "#ADFF2F", "mOPV2" = "#E67E22",
  "Mixed (varies by round)" = "#8E44AD", "(missing)" = "#CCCCCC"
)
SCOPE_IM_TXT <- c("nOPV2" = "#FFFFFF", "bOPV" = "#14303A", "nOPV2 & bOPV" = "#14303A", "mOPV2" = "#FFFFFF",
                  "Mixed (varies by round)" = "#FFFFFF", "(missing)" = "#14303A")
SCOPE_IM_FRAME <- new.env(parent = emptyenv())   # frame (bounding box) of a set of countries
SCOPE_IM_GEO <- new.env(parent = emptyenv())   # simplified district outlines (SVG paths) of the Scope map, kept for the R session

scope_im_cols_for <- function(cats) {
  cats <- unique(as.character(cats))
  known <- names(SCOPE_IM_COLS)
  ord <- c(known[known %in% cats], sort(setdiff(cats, known)))
  col <- stats::setNames(rep("#9AA5AB", length(ord)), ord)
  col[ord %in% known] <- SCOPE_IM_COLS[ord[ord %in% known]]
  col
}

# ---- the data of the map: every month of the Scope file for the chosen geography and vaccine ----
scope_im_data <- function(scope_data, block_selection = NULL, country_selection = NULL, province_selection = NULL, district_selection = NULL,
                          vaccine_selection = "All", afro_blocks = NULL, ist_blocks = NULL, all_countries = NULL, all_districts = NULL,
                          block_type = "afro", ambiguous_district_pairs = NULL) {
  old_s2 <- sf::sf_use_s2(FALSE); on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  if (is.null(scope_data) || !nrow(scope_data)) stop("No Scope data.")
  if (is.null(all_countries) || is.null(all_districts)) stop("The geography layers are missing.")
  block_definition <- if (identical(block_type, "ist")) ist_blocks else afro_blocks
  if (is.null(block_definition)) stop("Block definition not available for type: ", block_type)
  d <- scope_data
  if ("Vaccine_type" %in% names(d) && !"vaccine.type" %in% names(d)) d$vaccine.type <- d$Vaccine_type
  if (!"vaccine.type" %in% names(d)) d$vaccine.type <- NA_character_
  if (!is.null(block_selection) && !identical(block_selection, "All")) {
    block_countries <- block_definition[[block_selection]]
    d <- d[d$country %in% block_countries, , drop = FALSE]
  } else block_countries <- unlist(block_definition, use.names = FALSE)
  if (length(country_selection)) { d <- d[d$country %in% country_selection, , drop = FALSE]; block_countries <- country_selection }
  if (length(province_selection)) d <- d[d$province %in% province_selection, , drop = FALSE]
  if (length(district_selection)) d <- d[d$district %in% district_selection, , drop = FALSE]
  d$vaccine.type <- ifelse(is.na(d$vaccine.type), "(missing)", as.character(d$vaccine.type))
  if (!is.null(vaccine_selection) && !identical(vaccine_selection, "All")) d <- d[d$vaccine.type == vaccine_selection, , drop = FALSE]
  if (!inherits(d$round_start_date, "Date")) d$round_start_date <- as.Date(d$round_start_date)
  d <- d[!is.na(d$round_start_date), , drop = FALSE]
  if (!nrow(d)) stop("No Scope data for this selection.")
  d$yearmonth <- as.Date(format(d$round_start_date, "%Y-%m-01"))
  for (nm in c("response", "roundNumber", "round_end_date")) if (!nm %in% names(d)) d[[nm]] <- NA
  if (!inherits(d$round_end_date, "Date")) d$round_end_date <- suppressWarnings(as.Date(as.character(d$round_end_date)))

  # countries drawn (a selected block is drawn whole, also its countries without Scope data), as on the District Performance map
  map_countries <- block_countries
  if (identical(block_type, "afro") && !length(country_selection)) {
    raw_blocks <- get0(".blocks_raw", envir = globalenv(), inherits = FALSE)
    if (is.list(raw_blocks)) {
      if (!is.null(block_selection) && !identical(block_selection, "All")) {
        if (block_selection %in% names(raw_blocks)) map_countries <- base::union(block_countries, raw_blocks[[block_selection]])
      } else map_countries <- base::union(block_countries, unlist(raw_blocks, use.names = FALSE))
    }
  }
  country_layer  <- all_countries[all_countries$ADM0_NAME %in% map_countries, ]
  # shapes of the block countries AND of every country present in the filtered Scope data: the block list is trimmed to the countries that
  # have LQAS data, so a Scope-only country (Equatorial Guinea) would otherwise have rows but no shapes
  district_layer <- all_districts[all_districts$ADM0_NAME %in% base::union(block_countries, unique(as.character(d$country))), ]
  if (!nrow(district_layer)) stop("No district shapes for this selection.")
  district_layer$.fid <- seq_len(nrow(district_layer))

  if (is.null(ambiguous_district_pairs)) ambiguous_district_pairs <- character(0)
  dl <- sf::st_drop_geometry(district_layer)[, intersect(c(".fid", "ADM0_NAME", "ADM1_NAME", "ADM2_NAME", "GEO_CODE"), names(district_layer)), drop = FALSE]
  k1 <- scope_im_key(dl$ADM0_NAME, dl$ADM2_NAME, if ("ADM1_NAME" %in% names(dl)) dl$ADM1_NAME else NA_character_, ambiguous_district_pairs)
  dl$.pair <- k1$pair; dl$.match_key <- k1$key
  k2 <- scope_im_key(d$country, d$district, if ("province" %in% names(d)) d$province else NA_character_, ambiguous_district_pairs)
  d$.pair <- k2$pair; d$.match_key <- k2$key
  d <- .scope_apply_singleton_fallback(dl, d, ambiguous_district_pairs)
  d <- .scope_apply_geocode_fallback(dl, d)      # rows whose district name has no polygon are placed by their AFROGDB geo_code

  # what still cannot be placed (no polygon by name and no usable geo_code): listed under the map and in a CSV, so the geography crosswalk can be completed
  un <- d[!(d$.match_key %in% dl$.match_key), , drop = FALSE]
  unmatched <- NULL
  if (nrow(un)) {
    un <- un[order(un$round_start_date), , drop = FALSE]
    uk <- paste(un$country, un$province, un$district)
    last <- un[!duplicated(uk, fromLast = TRUE), , drop = FALSE]
    gm <- if ("geo_match" %in% names(last)) as.character(last$geo_match) else NA_character_
    unmatched <- data.frame(
      country = as.character(last$country), province = as.character(last$province), district = as.character(last$district),
      vaccine = as.character(last$vaccine.type), rounds = as.integer(table(uk)[unique(uk)][match(paste(last$country, last$province, last$district), unique(uk))]),
      first_round = as.Date(tapply(un$round_start_date, uk, min)[paste(last$country, last$province, last$district)]),
      last_round = last$round_start_date, geo_code = if ("geo_code" %in% names(last)) as.character(last$geo_code) else NA_character_, geo_match = gm,
      stringsAsFactors = FALSE)
    unmatched <- unmatched[order(unmatched$country, unmatched$province, unmatched$district), , drop = FALSE]
    rownames(unmatched) <- NULL
  }

  keep <- c(".match_key", "country", "province", "district", "response", "vaccine.type", "roundNumber", "round_start_date", "round_end_date", "yearmonth")
  jd <- merge(dl[, c(".fid", ".match_key", "ADM0_NAME", "ADM1_NAME", "ADM2_NAME")], d[, keep, drop = FALSE], by = ".match_key")
  if (!nrow(jd)) stop("No Scope district could be matched to a shape.")
  rows <- data.frame(
    .fid = jd$.fid, month = as.Date(jd$yearmonth), date = as.Date(jd$round_start_date), end = as.Date(jd$round_end_date),
    vaccine = as.character(jd$vaccine.type), round = as.character(jd$roundNumber), response = as.character(jd$response),
    ADM0_NAME = as.character(jd$ADM0_NAME), ADM1_NAME = as.character(jd$ADM1_NAME), ADM2_NAME = as.character(jd$ADM2_NAME),
    stringsAsFactors = FALSE
  )
  rows <- rows[!duplicated(rows[, c(".fid", "date", "vaccine", "round", "response")]), , drop = FALSE]

  # frame of the map: the main land masses of the layer plus every country (islands too), as on the District Performance map
  Africa <- tryCatch(all_countries[all_countries$WORLD_CONTINENTS == "AFRICA", ], error = function(e) NULL)
  show_africa_bg <- is.null(block_selection) || identical(block_selection, "All")
  view_bb <- tryCatch({
    fkey <- paste(c(show_africa_bg, is.null(block_selection) && !length(country_selection), sort(unique(as.character(country_layer$ADM0_NAME)))), collapse = "|")
    bb <- SCOPE_IM_FRAME[[fkey]]
    if (is.null(bb)) {
      base_sf <- if (isTRUE(show_africa_bg) && !is.null(Africa)) Africa else country_layer
      parts <- suppressWarnings(sf::st_cast(sf::st_make_valid(sf::st_geometry(base_sf)), "POLYGON"))
      ar <- as.numeric(sf::st_area(parts)); parts <- parts[ar >= 0.0005 * sum(ar)]
      bb <- sf::st_bbox(parts)
      frame_layer <- if (is.null(block_selection) && !length(country_selection) && !is.null(Africa)) Africa else country_layer
      cp <- suppressWarnings(sf::st_cast(sf::st_cast(sf::st_make_valid(frame_layer[, "ADM0_NAME"]), "MULTIPOLYGON"), "POLYGON"))
      cpa <- as.numeric(sf::st_area(cp))
      big <- as.logical(stats::ave(cpa, cp$ADM0_NAME, FUN = function(z) z == max(z)))
      cb2 <- sf::st_bbox(cp[big, ])
      bb[c("xmin", "ymin")] <- pmin(bb[c("xmin", "ymin")], cb2[c("xmin", "ymin")])
      bb[c("xmax", "ymax")] <- pmax(bb[c("xmax", "ymax")], cb2[c("xmax", "ymax")])
      assign(fkey, bb, envir = SCOPE_IM_FRAME)
    }
    db <- sf::st_bbox(district_layer[district_layer$.fid %in% unique(rows$.fid), ])
    bb[c("xmin", "ymin")] <- pmin(bb[c("xmin", "ymin")], db[c("xmin", "ymin")])
    bb[c("xmax", "ymax")] <- pmax(bb[c("xmax", "ymax")], db[c("xmax", "ymax")])
    padx <- 0.02 * (bb[["xmax"]] - bb[["xmin"]]); pady <- 0.02 * (bb[["ymax"]] - bb[["ymin"]])
    c(xmin = bb[["xmin"]] - padx, xmax = bb[["xmax"]] + padx, ymin = bb[["ymin"]] - pady, ymax = bb[["ymax"]] + pady)
  }, error = function(e) NULL)

  list(iv = list(
    rows = rows,
    unmatched = unmatched,
    shapes = district_layer[district_layer$.fid %in% unique(rows$.fid), c(".fid", "ADM0_NAME", "ADM1_NAME", "ADM2_NAME")],
    countries = country_layer[, "ADM0_NAME"],
    view = if (!is.null(view_bb)) view_bb else sf::st_bbox(country_layer),
    block = if (!is.null(block_selection) && length(block_selection) == 1 && !identical(block_selection, "All")) as.character(block_selection) else NULL,
    others = tryCatch({
      if (is.null(Africa)) NULL else {
        o <- Africa[!(Africa$ADM0_NAME %in% map_countries) & toupper(Africa$ADM0_NAME) != "WESTERN SAHARA", "ADM0_NAME"]
        if (nrow(o)) o else NULL
      }
    }, error = function(e) NULL),
    disputed = tryCatch({
      w <- all_countries[toupper(all_countries$ADM0_NAME) == "WESTERN SAHARA", "ADM0_NAME"]
      if (nrow(w)) w else NULL
    }, error = function(e) NULL)
  ))
}

# analysis kept in memory for every visitor with the same filters (same store as the District Performance map)
# (all_countries, all_districts and the ambiguous pairs live in the app environment: they are passed in, a sourced function cannot see them)
scope_im_run <- function(f, data, afro_blocks, ist_blocks, focus = NULL, all_countries = NULL, all_districts = NULL, ambiguous = NULL) {
  key <- paste(c("scope", deparse(f), focus, nrow(data), as.character(max(as.Date(data$round_start_date), na.rm = TRUE))), collapse = "#")
  perf_im_res_cached(key, function() scope_im_data(
    scope_data = data,
    block_selection = if (!identical(f$block, "All")) f$block else NULL,
    country_selection = f$countries, province_selection = f$provinces, district_selection = f$districts,
    vaccine_selection = f$vaccine, afro_blocks = afro_blocks, ist_blocks = ist_blocks,
    all_countries = all_countries, all_districts = all_districts,
    block_type = f$block_type, ambiguous_district_pairs = ambiguous
  ), keep = 8L)
}

# the key text is normalised once per distinct value (45,000 rows hold about 5,000 distinct names)
scope_im_norm <- function(x) { x <- as.character(x); u <- unique(x); .scope_normalize_key_text(u)[match(x, u)] }
scope_im_key <- function(country, district, province, ambiguous) {
  cn <- scope_im_norm(country); dn <- scope_im_norm(district); pn <- scope_im_norm(province)
  pair <- paste(cn, dn, sep = "||")
  list(pair = pair, key = ifelse(pair %in% ambiguous, paste(pair, pn, sep = "||"), pair))
}

# rows in reading order inside every fid; items joined by `sep`, `per` items per line, lines joined by <br>; one string per fid (named by the fid)
scope_im_chunked <- function(fid, item, per, sep = "  |  ") {
  j <- stats::ave(seq_along(fid), fid, FUN = seq_along)
  ck <- paste(fid, ceiling(j / per))
  cells <- tapply(item, ck, paste, collapse = sep)
  u <- !duplicated(ck)
  r <- tapply(unname(cells[ck[u]]), fid[u], paste, collapse = "<br>")
  stats::setNames(as.vector(r), names(r))
}

scope_im_esc <- function(x) htmltools::htmlEscape(as.character(x))
scope_im_dot <- function(col) paste0("<span style='color:", col, "'>■</span>")

scope_im_prepare <- function(res) {
  if (!is.null(res$.im_cache) && !is.null(res$.im_cache$p)) return(res$.im_cache$p)
  p <- scope_im_prepare_run(res)
  if (!is.null(p) && !is.null(res$.im_cache)) res$.im_cache$p <- p
  p
}

scope_im_prepare_run <- function(res) {
  iv <- res$iv
  old_s2 <- sf::sf_use_s2(FALSE); on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  if (is.null(iv) || is.null(iv$rows) || !nrow(iv$rows) || is.null(iv$shapes) || !nrow(iv$shapes)) return(NULL)
  rows <- iv$rows
  cols <- scope_im_cols_for(c(rows$vaccine, "Mixed (varies by round)"))
  vcats <- setdiff(names(cols), "Mixed (varies by round)")
  months <- sort(unique(rows$month))
  shp <- iv$shapes[order(iv$shapes$.fid), , drop = FALSE]
  g <- sf::st_geometry(shp)
  gkey <- paste(shp$ADM0_NAME, shp$ADM1_NAME, shp$ADM2_NAME, sep = "|")
  gkey <- paste0(gkey, "#", stats::ave(seq_along(gkey), gkey, FUN = seq_along), "#", length(g))

  # outlines: simplified and converted only when first needed (the districts of the chosen period) and kept for the R session
  xy_for <- function(ix) {
    have <- gkey[ix] %in% ls(SCOPE_IM_GEO, all.names = TRUE)
    need <- ix[!have]
    if (length(need)) {
      old <- sf::sf_use_s2(FALSE); on.exit(sf::sf_use_s2(old), add = TRUE)
      gg <- g[need]
      gg <- tryCatch(suppressWarnings(sf::st_simplify(gg, preserveTopology = TRUE, dTolerance = 0.006)), error = function(e) gg)
      pth <- perf_im_path_geo(sf::st_make_valid(gg))
      for (k in seq_along(need)) assign(gkey[need[k]], pth[[k]], envir = SCOPE_IM_GEO)
    }
    unlist(mget(gkey[ix], envir = SCOPE_IM_GEO), use.names = FALSE)
  }
  cg <- sf::st_geometry(iv$countries)
  cg <- tryCatch(suppressWarnings(sf::st_simplify(cg, preserveTopology = TRUE, dTolerance = 0.01)), error = function(e) cg)
  cty_path <- paste(perf_im_path_geo(sf::st_make_valid(cg)), collapse = "")
  ctx_path <- function(layer) {
    if (is.null(layer) || !nrow(layer)) return("")
    gg <- sf::st_geometry(layer)
    gg <- tryCatch(suppressWarnings(sf::st_simplify(gg, preserveTopology = TRUE, dTolerance = 0.02)), error = function(e) gg)
    paste(perf_im_path_geo(sf::st_make_valid(gg)), collapse = "")
  }
  oth_path <- ctx_path(iv$others); wsh_path <- ctx_path(iv$disputed)

  rows <- rows[order(rows$date), , drop = FALSE]
  rows$j <- match(rows$.fid, shp$.fid)                      # position of the district in the shapes
  rows$key <- paste(rows$.fid, format(rows$month))
  last_by_month <- rows[!duplicated(rows$key, fromLast = TRUE), , drop = FALSE]
  last_by_month <- last_by_month[order(last_by_month$month), , drop = FALSE]
  camp_key <- paste(rows$ADM0_NAME, rows$response, rows$round, rows$date)
  # the name of every district, ready for the hover (made once)
  head_shp <- paste0("<b>", scope_im_esc(shp$ADM2_NAME), "</b><br><span style='color:#6B7A82'>", scope_im_esc(shp$ADM1_NAME), ", ", scope_im_esc(shp$ADM0_NAME), "</span>")
  dot_of <- stats::setNames(paste0("<span style='color:", cols, "'>\u25A0</span>"), names(cols))
  nz <- function(x) !is.na(x) & nzchar(x)

  # colours and texts of a month are made when the month is first shown (vectorised: one pass over the rows of the month)
  cache <- new.env(parent = emptyenv())
  month_data <- function(i) {
    key <- as.character(i)
    if (!is.null(cache[[key]])) return(cache[[key]])
    m <- months[i]
    ix <- which(rows$month == m)
    d <- rows[ix, , drop = FALSE]
    fill <- rep("", nrow(shp)); tx <- rep("", nrow(shp))
    n_by <- stats::setNames(rep(0L, length(cols)), names(cols))
    if (nrow(d)) {
      per <- format(d$date, "%d %b %Y")
      per <- ifelse(!is.na(d$end) & d$end != d$date, paste0(per, " to ", format(d$end, "%d %b %Y")), per)
      line <- paste0("<br>", dot_of[d$vaccine], " <b>", scope_im_esc(d$vaccine), "</b>", ifelse(nz(d$round), paste0(" | ", scope_im_esc(d$round)), ""),
                     "<br><span style='color:#6B7A82'>", per, ifelse(nz(d$response), paste0(" | ", scope_im_esc(d$response)), ""), "</span>")
      lines <- tapply(line, d$j, paste, collapse = "")
      jj <- as.integer(names(lines))
      lastv <- tapply(d$vaccine, d$j, function(z) z[length(z)])
      fill[jj] <- cols[as.character(lastv)]
      # vaccine of the months before, up to 12, for the districts of this month
      h <- last_by_month[last_by_month$month <= m & last_by_month$j %in% jj, , drop = FALSE]
      hist <- character(0)
      if (nrow(h)) {
        rk <- stats::ave(seq_len(nrow(h)), h$j, FUN = function(x) rev(seq_along(x)))
        h <- h[rk <= 12, , drop = FALSE]
        h <- h[stats::ave(seq_len(nrow(h)), h$j, FUN = length) >= 2, , drop = FALSE]
        if (nrow(h)) hist <- scope_im_chunked(h$j, paste0(format(h$month, "%b %y"), ": ", h$vaccine), 4L)
      }
      hh <- hist[as.character(jj)]
      tx[jj] <- paste0(head_shp[jj], unname(lines), ifelse(is.na(hh), "", paste0("<br><br><i>Rounds in scope (latest 12 months)</i><br>", hh)))
      tb <- table(lastv); n_by[names(tb)] <- as.integer(tb)
    }
    out <- list(fill = fill, text = tx, counts = n_by, month = m, n_districts = length(unique(d$.fid)),
                n_countries = length(unique(d$ADM0_NAME)), n_campaigns = length(unique(camp_key[ix])))
    cache[[key]] <- out
    out
  }

  # whole period: one colour per district (the vaccine, or "Mixed" when the rounds of the period used more than one)
  scache <- new.env(parent = emptyenv())
  summary_data <- function(mv) {
    key <- paste(c(as.character(range(mv)), length(mv)), collapse = "|")
    if (!is.null(scache[[key]])) return(scache[[key]])
    ix <- which(rows$month %in% mv)
    d <- rows[ix, , drop = FALSE]
    fill <- rep("", nrow(shp)); tx <- rep("", nrow(shp))
    n_by <- stats::setNames(rep(0L, length(cols)), names(cols))
    if (nrow(d)) {
      uv <- d[!duplicated(paste(d$j, d$vaccine)), , drop = FALSE]
      nv <- tapply(uv$vaccine, uv$j, length)
      first_v <- tapply(uv$vaccine, uv$j, function(z) z[1])
      jj <- as.integer(names(nv))
      cat <- ifelse(nv > 1, "Mixed (varies by round)", as.character(first_v))
      fill[jj] <- cols[cat]
      ud <- d[!duplicated(paste(d$j, d$date)), , drop = FALSE]
      nr <- tapply(ud$date, ud$j, length)
      rr <- d[!duplicated(paste(d$j, d$month, d$vaccine, d$round)), , drop = FALSE]
      rk <- stats::ave(seq_len(nrow(rr)), rr$j, FUN = function(x) rev(seq_along(x)))
      rr <- rr[rk <= 12, , drop = FALSE]
      items <- paste0(format(rr$month, "%b %y"), ": ", rr$vaccine, ifelse(nz(rr$round), paste0(" (", rr$round, ")"), ""))
      hist <- scope_im_chunked(rr$j, items, 3L)
      tx[jj] <- paste0(head_shp[jj], "<br>", dot_of[ifelse(nv > 1, "Mixed (varies by round)", as.character(first_v))] , " <b>", cat, "</b>",
                       "<br><span style='color:#6B7A82'>", as.integer(nr[as.character(jj)]), " round(s) in the period</span><br>", hist[as.character(jj)])
      tx[jj] <- ifelse(is.na(hist[as.character(jj)]), sub("<br>NA$", "", tx[jj]), tx[jj])
      tb <- table(cat); n_by[names(tb)] <- as.integer(tb)
    }
    out <- list(fill = fill, text = tx, counts = n_by, n_districts = length(unique(d$.fid)), n_countries = length(unique(d$ADM0_NAME)),
                n_campaigns = length(unique(camp_key[ix])), range = range(mv))
    scache[[key]] <- out
    out
  }

  cty_ix <- split(seq_len(nrow(shp)), shp$ADM0_NAME)
  cb_cache <- new.env(parent = emptyenv())
  cb <- function(z) {
    if (is.null(z) || !(z %in% names(cty_ix))) return(NULL)
    if (is.null(cb_cache[[z]])) { b <- sf::st_bbox(g[cty_ix[[z]]]); cb_cache[[z]] <- c(b[["xmin"]], b[["ymin"]], b[["xmax"]], b[["ymax"]]) }
    cb_cache[[z]]
  }
  list(
    cols = cols, vcats = vcats, months = months, labels = format(months, "%b %Y"),
    xy = xy_for, cty_path = cty_path, oth_path = oth_path, wsh_path = wsh_path,
    month_data = month_data, summary_data = summary_data,
    view = iv$view, country_bb = cb, countries = sort(names(cty_ix)),
    fids = shp$.fid, fid_months = unique(rows[, c(".fid", "month")])
  )
}

# start-up warm-up: the map of the last 12 months, so the first visitor finds the outlines and the first month ready
scope_im_warm <- function(res) {
  p <- scope_im_prepare(res)
  if (is.null(p)) return(invisible(NULL))
  m <- utils::tail(p$months, 12)
  f <- unique(p$fid_months$.fid[p$fid_months$month %in% m])
  idx <- sort(stats::na.omit(match(f, p$fids)))
  if (length(idx)) invisible(p$xy(idx))
  invisible(p$month_data(length(p$months)))
  invisible(NULL)
}

# ---- all months of a period on one picture (16:9, for slides) ----
scope_im_grid_plot <- function(res, months_sel, max_months = 24L) {
  iv <- res$iv
  if (is.null(iv)) stop("No Scope districts to map.")
  old_s2 <- sf::sf_use_s2(FALSE); on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  rows <- iv$rows[iv$rows$month %in% months_sel, , drop = FALSE]
  if (!nrow(rows)) stop("No Scope districts in this period.")
  rows <- rows[order(rows$date), , drop = FALSE]
  last <- rows[!duplicated(paste(rows$.fid, rows$month), fromLast = TRUE), , drop = FALSE]
  months <- sort(unique(last$month)); n <- length(months)
  if (n > max_months) stop("Too many months for one picture (", n, "). Choose a period of ", max_months, " months or fewer, for example a year.")
  shp <- iv$shapes[iv$shapes$.fid %in% last$.fid, , drop = FALSE]
  g <- sf::st_geometry(shp)
  g <- tryCatch(suppressWarnings(sf::st_simplify(g, preserveTopology = TRUE, dTolerance = 0.02)), error = function(e) g)
  g <- sf::st_make_valid(g)
  cty <- iv$countries
  cg <- sf::st_geometry(cty)
  cg <- tryCatch(suppressWarnings(sf::st_simplify(cg, preserveTopology = TRUE, dTolerance = 0.03)), error = function(e) cg)
  cty <- sf::st_sf(ADM0_NAME = cty$ADM0_NAME, geometry = sf::st_make_valid(cg))
  cols <- scope_im_cols_for(last$vaccine)
  lab <- vapply(months, function(m) {
    d <- last[last$month == m, , drop = FALSE]
    paste0(format(m, "%b %Y"), "\n", nrow(d), " districts, ", length(unique(d$ADM0_NAME)), " countries")
  }, character(1))
  pd <- sf::st_sf(month_lab = factor(lab[match(last$month, months)], levels = lab),
                  vaccine = factor(last$vaccine, levels = names(cols)),
                  geometry = g[match(last$.fid, shp$.fid)])
  bb <- if (!is.null(iv$view)) iv$view else sf::st_bbox(pd)
  xl <- c(bb[["xmin"]], bb[["xmax"]]); yl <- c(bb[["ymin"]], bb[["ymax"]])
  asp <- diff(xl) / diff(yl)
  nc <- perf_im_grid_ncol(n, min(asp, 1))
  ui <- LQAS_MAP_UI
  blk <- if (!is.null(iv$block)) paste0(iv$block, " block") else "All countries"
  per <- if (n > 1) paste0(format(min(months), "%b %Y"), " to ", format(max(months), "%b %Y")) else format(months, "%b %Y")
  strip_sz <- if (n > 12) 8.5 else if (nc >= 6) 9.5 else if (n > 6) 10 else 11.5
  extra <- list()
  if (!is.null(iv$others)) extra <- c(extra, list(ggplot2::geom_sf(data = iv$others, fill = ui$africa, colour = "#B9C2C8", linewidth = 0.2)[[1]]))
  if (!is.null(iv$disputed)) extra <- c(extra, list(ggplot2::geom_sf(data = iv$disputed, fill = "grey30", colour = "grey35", linewidth = 0.2)[[1]]))
  ggplot2::ggplot() +
    extra +
    ggplot2::geom_sf(data = cty, fill = ui$land, colour = "#FFFFFF", linewidth = 0.25) +
    ggplot2::geom_sf(data = pd, ggplot2::aes(fill = vaccine), colour = "#FFFFFF", linewidth = 0.04) +
    ggplot2::geom_sf(data = cty, fill = NA, colour = ui$outline, linewidth = 0.2) +
    ggplot2::scale_fill_manual(values = cols, breaks = names(cols), drop = FALSE, name = NULL) +
    ggplot2::facet_wrap(~month_lab, ncol = nc) +
    ggplot2::coord_sf(xlim = xl, ylim = yl, expand = FALSE) +
    ggplot2::labs(title = "SIA scope by district and month",
                  subtitle = paste0(blk, "  |  ", per),
                  caption = paste("Source: PEP SIA Repository |", blk, "| © WHO AFRO GIS CENTRE | Production date:", Sys.Date())) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      plot.title = ggplot2::element_text(size = 19, face = "bold", hjust = 0, colour = ui$ink, margin = ggplot2::margin(b = 3)),
      plot.subtitle = ggplot2::element_text(size = 11, hjust = 0, colour = ui$muted, margin = ggplot2::margin(b = 6)),
      plot.caption = ggplot2::element_text(size = 8.5, hjust = 1, colour = ui$muted, margin = ggplot2::margin(t = 6)),
      plot.title.position = "plot", plot.caption.position = "plot",
      strip.text = ggplot2::element_text(size = strip_sz, hjust = 0, colour = ui$ink, lineheight = 1.05, margin = ggplot2::margin(b = 3, t = 4)),
      legend.position = "top", legend.justification = "left",
      legend.text = ggplot2::element_text(size = 10.5, colour = ui$ink),
      legend.key.size = grid::unit(0.42, "cm"), legend.spacing.x = grid::unit(0.35, "cm"),
      panel.spacing = grid::unit(0.5, "lines"),
      plot.margin = ggplot2::margin(12, 14, 8, 14)
    )
}

# the browser side is the District Performance one (PERF_IM_JS) with its own element and message names
SCOPE_IM_JS <- local({
  s <- PERF_IM_JS
  s <- gsub("perf_im_map", "scope_im_map", s, fixed = TRUE)
  for (k in c("draw", "colors", "view")) s <- gsub(paste0("pim_", k), paste0("sim_", k), s, fixed = TRUE)
  gsub("lqas_district_map.png", "sia_scope_map.png", s, fixed = TRUE)
})

scope_im_ui <- function() {
  shiny::tagList(
    shiny::tags$style(shiny::HTML(PERF_IM_CSS)),
    shiny::tags$script(shiny::HTML(SCOPE_IM_JS)),
    shiny::div(class = "pim-wrap",
      shiny::div(class = "pim-controls",
        shiny::div(class = "pim-chips", shiny::radioButtons("scope_im_view", NULL, choices = c("One map" = "single", "Whole period" = "summary", "All maps" = "grid"), inline = TRUE)),
        shiny::div(class = "pim-period", style = "min-width:170px;",
                   shiny::selectInput("scope_im_period", NULL, choices = c("Last 12 months" = "l12"), selected = "l12", width = "190px"))
      ),
      shiny::conditionalPanel("input.scope_im_view != 'grid'",
        shiny::div(class = "pim-head", shiny::uiOutput("scope_im_head")),
        shiny::uiOutput("scope_im_bar"),
        shiny::div(class = "pim-controls",
          shiny::conditionalPanel("input.scope_im_view == 'single'",
            shiny::div(class = "pim-controls", style = "margin:0;",
              shiny::actionButton("scope_im_play", "Check", icon = shiny::icon("play"), class = "btn btn-default pim-play"),
              shiny::div(class = "pim-chips", shiny::radioButtons("scope_im_month", NULL, choices = c("..." = "1"), inline = TRUE)))),
          shiny::div(class = "pim-zoom", style = "min-width:190px;",
                     shiny::selectInput("scope_im_zoom", NULL, choices = "All countries", width = "210px"))
        ),
        shiny::div(id = "scope_im_map", class = "pim-map", shiny::div(class = "pim-loading", "Loading the map ...")),
        shiny::div(class = "pim-note",
                   "Hover a district for its rounds and vaccine. Scroll to zoom, drag to pan, double-click to reset. \"Save picture\" saves the current view. ",
                   "The map reads every month of the Scope file for the geography and vaccine chosen on the left; the period is chosen here."),
        shiny::uiOutput("scope_im_unmatched_note")
      ),
      shiny::conditionalPanel("input.scope_im_view == 'grid'",
        shiny::plotOutput("scope_im_grid", height = "auto"),
        shiny::div(class = "pim-note",
                   "One small map per month of the chosen period, ready for a slide. The download button saves this picture (16:9, PNG). Up to 24 months fit on one picture.")
      ),
      shiny::div(style = "text-align:center; margin-top:15px;",
        shiny::downloadButton("scope_im_download", "Download all maps (PNG)", class = "btn-primary-custom", style = "width:260px;"))
    )
  )
}

scope_im_server <- function(input, output, session, res_fn, tab_id = NULL, tab_value = NULL) {
  playing <- shiny::reactiveVal(FALSE)

  prep <- shiny::reactive({
    if (!is.null(tab_id)) shiny::req(identical(input[[tab_id]], tab_value))
    res <- res_fn()
    shiny::req(res)
    tryCatch(scope_im_prepare(res), error = function(e) { message("scope_im_prepare: ", conditionMessage(e)); NULL })
  })

  shiny::observeEvent(prep(), {
    p <- prep()
    playing(FALSE)
    shiny::updateActionButton(session, "scope_im_play", label = "Check", icon = shiny::icon("play"))
    if (is.null(p)) return()
    n <- length(p$months)
    ch <- character(0)
    for (k in c(12L, 6L, 3L)) if (n > k) ch <- c(ch, stats::setNames(paste0("l", k), paste0("Last ", k, " months")))
    ch <- c(ch, stats::setNames("all", if (n > 1) paste0("All months (", n, ")") else "All months"))
    yrs <- sort(unique(format(p$months, "%Y")), decreasing = TRUE)
    if (length(yrs) > 1) ch <- c(ch, stats::setNames(paste0("y", yrs), paste("Year", yrs)))
    shiny::updateSelectInput(session, "scope_im_period", choices = ch, selected = if (n > 12) "l12" else "all")
    shiny::updateSelectInput(session, "scope_im_zoom", choices = c("All countries", p$countries), selected = "All countries")
  }, ignoreNULL = FALSE)

  vis <- shiny::reactive({
    p <- prep(); shiny::req(p)
    n <- length(p$months)
    per <- input$scope_im_period
    if (is.null(per) || !nzchar(per)) per <- "all"
    idx <- seq_len(n)
    if (grepl("^l[0-9]+$", per)) {
      idx <- utils::tail(idx, as.integer(sub("^l", "", per)))
    } else if (grepl("^y[0-9]{4}$", per)) {
      w <- which(format(p$months, "%Y") == sub("^y", "", per))
      if (length(w)) idx <- w
    }
    idx
  })

  shiny::observe({
    p <- prep(); shiny::req(p)
    v <- vis()
    shiny::updateRadioButtons(session, "scope_im_month", choices = stats::setNames(v, p$labels[v]), selected = max(v), inline = TRUE)
  })

  cur <- shiny::reactive({
    p <- prep(); shiny::req(p)
    v <- vis()
    i <- suppressWarnings(as.integer(input$scope_im_month))
    if (length(i) != 1 || is.na(i) || !(i %in% v)) i <- max(v)
    i
  })

  # what the map shows now: one month, or the whole chosen period
  now <- shiny::reactive({
    p <- prep(); shiny::req(p)
    if (identical(input$scope_im_view, "summary")) {
      m <- p$summary_data(p$months[vis()])
      m$title <- if (m$range[1] == m$range[2]) format(m$range[1], "%B %Y") else paste0("Whole period: ", format(m$range[1], "%b %Y"), " to ", format(m$range[2], "%b %Y"))
      m$summary <- TRUE
    } else {
      m <- p$month_data(cur()); m$title <- format(m$month, "%B %Y"); m$summary <- FALSE
    }
    m
  })

  shiny::observeEvent(input$scope_im_play, {
    p <- prep(); shiny::req(p)
    if (isTRUE(playing())) {
      playing(FALSE)
      shiny::updateActionButton(session, "scope_im_play", label = "Check", icon = shiny::icon("play"))
    } else {
      if (cur() >= max(vis())) shiny::updateRadioButtons(session, "scope_im_month", selected = min(vis()))
      playing(TRUE)
      shiny::updateActionButton(session, "scope_im_play", label = "Pause", icon = shiny::icon("pause"))
    }
  })
  shiny::observe({
    shiny::req(isTRUE(playing()))
    shiny::invalidateLater(1600, session)
    p <- shiny::isolate(prep()); i <- shiny::isolate(cur())
    if (is.null(p)) return()
    v <- shiny::isolate(vis())
    if (i >= max(v)) {
      playing(FALSE)
      shiny::updateActionButton(session, "scope_im_play", label = "Check", icon = shiny::icon("play"))
    } else if (i >= 1) {
      shiny::updateRadioButtons(session, "scope_im_month", selected = v[which(v > i)[1]])
    }
  })

  output$scope_im_head <- shiny::renderUI({
    p <- prep()
    if (is.null(p)) return(shiny::div(class = "pim-sub", "No Scope districts to map for the current selection."))
    m <- now()
    sub <- paste0(format(m$n_districts, big.mark = ","), " districts  |  ", m$n_countries, " countries  |  ", m$n_campaigns, " campaigns")
    if (isTRUE(m$summary)) {
      nm <- m$counts[["Mixed (varies by round)"]]
      if (!is.null(nm) && nm > 0) sub <- paste0(sub, "  |  ", nm, " with more than one vaccine type")
    }
    shiny::div(shiny::div(class = "pim-title", m$title), shiny::div(class = "pim-sub", sub))
  })

  output$scope_im_bar <- shiny::renderUI({
    p <- prep(); shiny::req(p)
    m <- now()
    cats <- names(p$cols)
    if (!isTRUE(m$summary)) cats <- setdiff(cats, "Mixed (varies by round)")
    n <- sum(m$counts[cats])
    segs <- lapply(cats, function(b) {
      k <- m$counts[[b]]
      if (is.null(k) || k <= 0) return(NULL)
      tc <- if (b %in% names(SCOPE_IM_TXT)) SCOPE_IM_TXT[[b]] else "#FFFFFF"
      shiny::div(style = sprintf("flex:%d;background:%s;color:%s;", k, p$cols[[b]], tc), if (k / max(n, 1) >= 0.04) k else "")
    })
    cats_leg <- cats[vapply(cats, function(b) isTRUE(m$counts[[b]] > 0), logical(1))]
    leg <- lapply(cats_leg, function(b) shiny::span(shiny::span(class = "dot", style = paste0("background:", p$cols[[b]], ";")), paste0(b, " (", m$counts[[b]], ")")))
    leg <- c(leg, list(shiny::span(shiny::span(class = "dot", style = "background:#D6DCE1;border:1px solid #B9C2C8;"), "outside AFRO")))
    shiny::tagList(shiny::div(class = "pim-bar", segs), shiny::div(class = "pim-legend", leg))
  })

  # only the districts in scope in the chosen period are drawn: fewer shapes in the browser, faster to open
  dsel <- shiny::reactive({
    p <- prep(); shiny::req(p)
    fm <- p$fid_months
    f <- unique(fm$.fid[fm$month %in% p$months[vis()]])
    sort(stats::na.omit(match(f, p$fids)))
  })

  view_box <- function(p, z) {
    bb <- p$country_bb(z)
    rg <- if (is.null(bb)) perf_im_range(p$view) else perf_im_range(c(xmin = bb[1], ymin = bb[2], xmax = bb[3], ymax = bb[4]), pad = 0.08)
    c(rg$x[1], -rg$y[2], diff(rg$x), diff(rg$y))
  }
  legend_of <- function(p, m) {
    cats <- names(p$cols)
    if (!isTRUE(m$summary)) cats <- setdiff(cats, "Mixed (varies by round)")
    cats <- cats[vapply(cats, function(b) isTRUE(m$counts[[b]] > 0), logical(1))]
    c(unname(lapply(cats, function(b) list(b, p$cols[[b]]))), list(list("Outside AFRO", "#D6DCE1")))
  }

  shiny::observe({
    p <- prep(); shiny::req(p)
    idx <- dsel()
    m <- shiny::isolate(now())
    z <- shiny::isolate(input$scope_im_zoom)
    session$sendCustomMessage("sim_draw", list(
      base = p$cty_path, oth = p$oth_path, ws = p$wsh_path, eth = "",
      paths = paste(p$xy(idx), collapse = "\n"), fill = as.list(m$fill[idx]), text = as.list(m$text[idx]),
      vb = as.list(view_box(p, z)), title = m$title, legend = legend_of(p, m)))
  })

  # month or view change: only the colours and texts are swapped, so the zoom the user chose is kept
  shiny::observe({
    p <- prep(); shiny::req(p)
    m <- now()
    idx <- dsel()
    session$sendCustomMessage("sim_colors", list(fill = as.list(m$fill[idx]), text = as.list(m$text[idx]), title = m$title))
  })

  shiny::observeEvent(input$scope_im_zoom, {
    p <- prep(); shiny::req(p)
    session$sendCustomMessage("sim_view", list(vb = as.list(view_box(p, input$scope_im_zoom))))
  }, ignoreInit = TRUE)

  # districts of the Scope file that still have no polygon (no name match and no usable geo_code): said under the map, listed in a CSV
  output$scope_im_unmatched_note <- shiny::renderUI({
    res <- res_fn()
    u <- if (is.null(res)) NULL else res$iv$unmatched
    if (is.null(u) || !nrow(u)) return(NULL)
    nc <- length(unique(u$country))
    shiny::div(class = "pim-note", style = "margin-top:6px;",
      paste0(format(nrow(u), big.mark = ","), if (nrow(u) == 1) " district" else " districts", " of the Scope file (", nc, if (nc == 1) " country" else " countries",
             ") ", if (nrow(u) == 1) "is" else "are", " not on the map: the geography has no matching shape or code for ", if (nrow(u) == 1) "it" else "them", " yet. "),
      shiny::downloadLink("scope_im_unmatched_dl", "Download the list (CSV)"))
  })
  output$scope_im_unmatched_dl <- shiny::downloadHandler(
    filename = function() paste0("SIA_scope_districts_not_on_map_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) {
      res <- res_fn()
      u <- if (is.null(res)) NULL else res$iv$unmatched
      if (is.null(u)) u <- data.frame(note = "every district of the selection is on the map")
      utils::write.csv(u, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
    }
  )

  # all months of the period as one picture (the same picture is what the download saves)
  grid_months <- shiny::reactive({ p <- prep(); shiny::req(p); p$months[vis()] })
  grid_plot <- shiny::reactive({
    res <- res_fn(); shiny::req(res)
    scope_im_grid_plot(res, grid_months())
  })
  output$scope_im_grid <- shiny::renderPlot({
    shiny::req(identical(input$scope_im_view, "grid"))
    pl <- tryCatch(grid_plot(), error = function(e) e)
    shiny::validate(shiny::need(!inherits(pl, "error"), if (inherits(pl, "error")) conditionMessage(pl) else ""))
    pl
  }, height = function() {
    w <- session$clientData$output_scope_im_grid_width
    if (is.null(w) || !is.finite(w) || w < 300) w <- 1000
    round(w * 9 / 16)
  }, res = 96)
  output$scope_im_download <- shiny::downloadHandler(
    filename = function() {
      m <- tryCatch(grid_months(), error = function(e) NULL)
      per <- if (length(m)) paste0(format(min(m), "%Y%m"), "_", format(max(m), "%Y%m")) else format(Sys.Date(), "%Y%m%d")
      paste0("SIA_scope_maps_", per, ".png")
    },
    content = function(file) {
      err <- NULL
      ok <- tryCatch({
        pl <- grid_plot()
        if (requireNamespace("ragg", quietly = TRUE)) {
          ggplot2::ggsave(file, pl, width = 13.333, height = 7.5, dpi = 200, bg = "white", device = ragg::agg_png)
        } else if (isTRUE(unname(grDevices::capabilities("cairo")))) {
          ggplot2::ggsave(file, pl, width = 13.333, height = 7.5, dpi = 200, bg = "white", device = "png", type = "cairo")
        } else {
          ggplot2::ggsave(file, pl, width = 13.333, height = 7.5, dpi = 200, bg = "white")
        }
        file.exists(file) && isTRUE(file.size(file) > 2000)
      }, error = function(e) { err <<- conditionMessage(e); FALSE })
      if (!isTRUE(ok)) {
        if (is.null(err)) err <- "the picture file came out empty"
        message("[scope_im_download] ", err)
        try(shiny::showNotification(paste("The picture could not be made:", err), type = "error", duration = 20), silent = TRUE)
        try({
          grDevices::png(file, width = 1600, height = 520, res = 120)
          op <- graphics::par(mar = c(0, 0, 0, 0)); graphics::plot.new()
          graphics::text(0.5, 0.68, "The picture could not be made", cex = 1.7, font = 2)
          graphics::text(0.5, 0.42, paste(strwrap(err, 95), collapse = "\n"), cex = 0.95)
          graphics::par(op); grDevices::dev.off()
        }, silent = TRUE)
      }
    }
  )
}
