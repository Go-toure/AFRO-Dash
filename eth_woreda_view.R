# ============================================================
# ETHIOPIA WOREDA VIEW for the LQAS maps and tables
#
# AFROGDB holds Ethiopia at zone level (101 units) and the admin, Scope and IM data are coded to
# those zones, so the zone layer stays in all_districts. LQAS lots, however, carry an OCHA
# woreda_code (1,141 woredas, Addis Ababa at sub-city level). The LQAS views call
# eth_woreda_view() once at the start: it returns the same four objects with Ethiopia drawn and
# counted by woreda,
#   data               Ethiopia rows get district = the woreda name (looked up by woreda_code);
#                      rows without a woreda_code keep their zone name
#   all_districts      the Ethiopia zones replaced by the woreda polygons (ADM2_NAME = woreda name,
#                      ADM1_NAME = the AFROGDB province, so province filters and tables still work)
#   ambiguous          the ambiguous-name list with Ethiopia recomputed for the woreda names
#   district_selection a zone picked in the filter also selects its woredas
# Nothing changes for any other country, for the Scope / Admin / IM views, or when the layer file
# input/ethiopia_admin3_simplified.rds is absent. Set the environment variable AFRO_ETH_WOREDAS=0
# to switch the view off. The layer is built by AFRO-Geo-Reference/R/07_build_ethiopia_admin3.R.
# ============================================================

ETH_WOREDA_ENV <- new.env(parent = emptyenv())

eth_woreda_layer <- function() {
  if (identical(Sys.getenv("AFRO_ETH_WOREDAS", unset = "1"), "0")) return(NULL)
  if (!is.null(ETH_WOREDA_ENV$loaded)) return(ETH_WOREDA_ENV$layer)
  ETH_WOREDA_ENV$loaded <- TRUE
  ETH_WOREDA_ENV$layer <- NULL
  f <- tryCatch(if (exists("find_data_file", mode = "function")) find_data_file("ethiopia_admin3_simplified.rds") else NULL,
                error = function(e) NULL)
  if (is.null(f) || !file.exists(f)) f <- file.path("input", "ethiopia_admin3_simplified.rds")
  if (!file.exists(f)) return(NULL)
  w <- tryCatch(readRDS(f), error = function(e) NULL)
  need <- c("ADM1_NAME", "ADM2_NAME", "ADM3_NAME", "GEO_CODE")
  if (is.null(w) || !inherits(w, "sf") || !all(need %in% names(w))) return(NULL)
  nm <- trimws(as.character(w$ADM3_NAME))
  dup <- nm %in% nm[duplicated(nm)]
  nm[dup] <- paste0(nm[dup], " (", trimws(as.character(w$ADM2_NAME[dup])), ")")
  out <- sf::st_sf(
    ADM0_NAME = "ETHIOPIA",
    ADM1_NAME = as.character(w$ADM1_NAME),
    ADM2_NAME = nm,
    WORLD_CONTINENTS = "AFRICA",
    WHO_REGION = "AFRO",
    GEO_CODE = as.character(w$GEO_CODE),
    ZONE_NAME = trimws(as.character(w$ADM2_NAME)),
    geometry = sf::st_geometry(w)
  )
  out <- sf::st_make_valid(out)
  ETH_WOREDA_ENV$layer <- out
  ETH_WOREDA_ENV$name_by_code <- stats::setNames(out$ADM2_NAME, out$GEO_CODE)
  ETH_WOREDA_ENV$pairs <- if (exists("compute_ambiguous_district_pairs", mode = "function")) compute_ambiguous_district_pairs(out) else character(0)
  out
}

eth_woreda_view <- function(data, all_districts, ambiguous_pairs = NULL, district_selection = NULL) {
  res <- list(data = data, all_districts = all_districts, ambiguous = ambiguous_pairs, district_selection = district_selection)
  w <- tryCatch(eth_woreda_layer(), error = function(e) NULL)
  if (is.null(w)) return(res)
  if (is.null(data) || !is.data.frame(data) || !all(c("country", "district", "woreda_code") %in% names(data))) return(res)
  is_eth <- toupper(trimws(as.character(data$country))) == "ETHIOPIA"
  is_eth[is.na(is_eth)] <- FALSE
  if (!any(is_eth)) return(res)
  if (is.null(all_districts) || !inherits(all_districts, "sf") || !all(c("ADM0_NAME", "ADM2_NAME") %in% names(all_districts))) return(res)

  # data: district = woreda name for the rows that have a woreda_code in the layer
  nm <- unname(ETH_WOREDA_ENV$name_by_code[as.character(data$woreda_code)])
  hit <- is_eth & !is.na(nm)

  # a zone ticked in the district filter also selects the woredas of its rows (looked up before the names are replaced)
  if (!is.null(district_selection) && length(district_selection) > 0) {
    add <- unique(nm[hit & as.character(data$district) %in% as.character(district_selection)])
    res$district_selection <- unique(c(district_selection, add))
  }
  if (any(hit)) {
    d <- as.character(data$district)
    d[hit] <- nm[hit]
    data$district <- d
  }
  res$data <- data

  # shapes: the Ethiopia zones are replaced by the woredas (built once, kept)
  key <- paste(nrow(all_districts), ncol(all_districts))
  if (!identical(ETH_WOREDA_ENV$key, key) || is.null(ETH_WOREDA_ENV$districts)) {
    keep <- all_districts[toupper(as.character(all_districts$ADM0_NAME)) != "ETHIOPIA", ]
    wl <- sf::st_transform(w, sf::st_crs(all_districts))
    cols <- setdiff(names(keep), attr(keep, "sf_column"))
    for (cn in cols) if (!cn %in% names(wl)) wl[[cn]] <- NA
    wl <- wl[, c(cols, attr(wl, "sf_column"))]
    if (!identical(attr(wl, "sf_column"), attr(keep, "sf_column"))) names(wl)[names(wl) == attr(wl, "sf_column")] <- attr(keep, "sf_column")
    sf::st_geometry(wl) <- attr(keep, "sf_column")
    ETH_WOREDA_ENV$districts <- rbind(keep[, c(cols, attr(keep, "sf_column"))], wl)
    ETH_WOREDA_ENV$key <- key
  }
  res$all_districts <- ETH_WOREDA_ENV$districts

  # ambiguous names: Ethiopia recomputed on the woreda names
  amb <- if (is.null(ambiguous_pairs)) character(0) else as.character(ambiguous_pairs)
  res$ambiguous <- c(amb[!startsWith(amb, "ETHIOPIA||")], ETH_WOREDA_ENV$pairs)
  res
}
