# ==============================================================================
# snapshot_module.R -- "Snapshot" landing page of the WHO AFRO SIA Dashboard
#
# One page that captures the headline numbers of the independent-monitoring
# programme (LQAS + IM) and of the campaigns themselves (administrative data):
#
#   Independent monitoring : ONA submissions, countries, provinces, districts,
#                            settlements, health facilities, households,
#                            children sampled / vaccinated, campaigns, rounds
#   Campaign delivery      : doses administered, children vaccinated, campaigns,
#                            rounds, % of district-rounds >= 95% admin coverage,
#                            campaigns by vaccine (nOPV only / bOPV only / co-administration)
#
# Data (all read from input/, nothing from the network):
#   AFRO_LQAS_data_c.rds   LQAS repository (district-round)
#   AFRO_IM_data.rds       IM repository   (district-round)
#   AFRO_admin_data.rds    administrative coverage (district-round)
#   AFRO_snapshot_stats_IM.csv / _LQAS.csv
#                          raw ONA counts (submissions / settlements / health
#                          facilities) written by tools/snapshot_stats.py -- the
#                          repositories are aggregated and cannot give these.
#
# Usage in app.R:  source("snapshot_module.R")
#                  UI:     snap_ui("snap")
#                  server: snap_server("snap", blocks = afro_blocks)
# Needs only shiny, shinydashboard-free HTML, dplyr.  No plotly.
# ==============================================================================

SNAP_FILES <- list(
  lqas      = file.path("input", "AFRO_LQAS_data_c.rds"),
  im        = file.path("input", "AFRO_IM_data.rds"),
  admin     = file.path("input", "AFRO_admin_data.rds"),
  stats_im  = file.path("input", "AFRO_snapshot_stats_IM.csv"),
  stats_lqas = file.path("input", "AFRO_snapshot_stats_LQAS.csv")
)

.snap_cache <- new.env(parent = emptyenv())

# ---- small helpers -----------------------------------------------------------
.snap_accents <- list(
  c("\u00c9", "E"), c("\u00c8", "E"), c("\u00ca", "E"), c("\u00cb", "E"), c("\u00e9", "E"), c("\u00e8", "E"),
  c("\u00ea", "E"), c("\u00eb", "E"), c("\u00d4", "O"), c("\u00d6", "O"), c("\u00f4", "O"), c("\u00f6", "O"),
  c("\u00ce", "I"), c("\u00cf", "I"), c("\u00ee", "I"), c("\u00ef", "I"), c("\u00c0", "A"), c("\u00c2", "A"),
  c("\u00e0", "A"), c("\u00e2", "A"), c("\u00c7", "C"), c("\u00e7", "C"), c("\u00dc", "U"), c("\u00db", "U"),
  c("\u00d9", "U"), c("\u00fc", "U"), c("\u00fb", "U"), c("\u00f9", "U"))

# Locale-independent (works in a C locale and a UTF-8 locale): byte-wise fixed
# replacement of the accented letters, then everything that is not A-Z / 0-9 goes.
.snap_accents <- list(
  c("\u00c9", "E"), c("\u00c8", "E"), c("\u00ca", "E"), c("\u00cb", "E"), c("\u00e9", "E"), c("\u00e8", "E"),
  c("\u00ea", "E"), c("\u00eb", "E"), c("\u00d4", "O"), c("\u00d6", "O"), c("\u00f4", "O"), c("\u00f6", "O"),
  c("\u00ce", "I"), c("\u00cf", "I"), c("\u00ee", "I"), c("\u00ef", "I"), c("\u00c0", "A"), c("\u00c2", "A"),
  c("\u00e0", "A"), c("\u00e2", "A"), c("\u00c7", "C"), c("\u00e7", "C"), c("\u00dc", "U"), c("\u00db", "U"),
  c("\u00d9", "U"), c("\u00fc", "U"), c("\u00fb", "U"), c("\u00f9", "U"))

# Locale-independent (works in a C locale and a UTF-8 locale): byte-wise fixed
# replacement of the accented letters, then everything that is not A-Z / 0-9 goes.
snap_norm_key <- function(x) {
  x <- enc2utf8(as.character(x))
  for (m in .snap_accents) x <- gsub(enc2utf8(m[1]), m[2], x, fixed = TRUE, useBytes = TRUE)
  x <- toupper(trimws(x))
  gsub("[^A-Z0-9]", "", x, useBytes = TRUE)
}

snap_canon_country <- function(x, ref) {
  # ref: named character vector, names = normalised key, values = display name
  k <- snap_norm_key(x)
  alias <- c(REPUBLIQUECENTRAFRIQUE = "CENTRAL AFRICAN REPUBLIC",
             REPUBLIQUECENTRAFRICAINE = "CENTRAL AFRICAN REPUBLIC",
             CENTRAFRIQUE = "CENTRAL AFRICAN REPUBLIC", CAMEROUN = "CAMEROON",
             TANZANIA = "UNITED REPUBLIC OF TANZANIA", TCHAD = "CHAD",
             RDC = "DEMOCRATIC REPUBLIC OF THE CONGO", DRC = "DEMOCRATIC REPUBLIC OF THE CONGO")
  out <- unname(ref[k])
  miss <- is.na(out)
  out[miss] <- unname(alias[k[miss]])
  miss <- is.na(out)
  out[miss] <- toupper(trimws(as.character(x[miss])))
  out
}

snap_keyp <- function(..., optional = character(0)) {
  # "|"-joined normalised key; NA when a required part is blank/NA.
  # optional: indices (1-based) of parts that may be blank.
  parts <- lapply(list(...), snap_norm_key)
  ok <- rep(TRUE, length(parts[[1]]))
  for (i in seq_along(parts)) {
    blank <- is.na(parts[[i]]) | !nzchar(parts[[i]])
    if (!(i %in% optional)) ok <- ok & !blank
    parts[[i]][is.na(parts[[i]])] <- ""
  }
  out <- do.call(paste, c(parts, sep = "|"))
  out[!ok] <- NA_character_
  out
}

snap_vfam <- function(v) {
  k <- toupper(gsub("[^A-Za-z0-9]", "", as.character(v)))
  hn <- grepl("NOPV", k); hb <- grepl("BOPV", k)
  ifelse(hn & hb, "both", ifelse(hn, "nopv", ifelse(hb, "bopv",
         ifelse(grepl("MOPV", k), "mopv", ifelse(k == "MR", "mr", "other")))))
}

# Vaccine type used by the selector on the Campaign delivery section. One type per
# administrative record, so the types add up: nOPV2, bOPV, nOPV2 + bOPV ("both"),
# IPV (any label that contains IPV, e.g. nOPV2_bOPV_IPV) and mOPV2 (monovalent type 2, the 2020-2021 responses). Records
# that are none of these (MR) only appear under "All vaccines".
# Table "Delivery by vaccine type" under the cards: switched off for now (set TRUE to show it again).
SNAP_SHOW_VTABLE <- FALSE
# two cards switched off for now (set to TRUE to show them again)
SNAP_SHOW_ONA <- FALSE        # "ONA submissions" in Independent monitoring
SNAP_SHOW_OTH_SUMMARY <- FALSE # "Campaigns implemented" and "Districts reached" in Other interventions
SNAP_SHOW_MEAS_CV <- FALSE    # "District-rounds >= 95% coverage" in the Measles group
SNAP_VACC <- c(nopv = "nOPV2", bopv = "bOPV", both = "Co-administration", ipv = "IPV", mopv = "mOPV2")
snap_vtype <- function(v) {
  k <- toupper(gsub("[^A-Za-z0-9]", "", as.character(v)))
  hn <- grepl("NOPV", k); hb <- grepl("BOPV", k)
  ifelse(grepl("IPV", k), "ipv", ifelse(hn & hb, "both", ifelse(hn, "nopv", ifelse(hb, "bopv",
         ifelse(grepl("MOPV", k), "mopv", "other")))))
}

# Campaign type read from the campaign name: NID (national), sNID (subnational); older names carry no type.
snap_ctype <- function(x) {
  k <- toupper(as.character(x))
  ifelse(is.na(x) | !nzchar(k), NA_character_, ifelse(grepl("SNID", k), "snid", ifelse(grepl("NID", k), "nid", "none")))
}
SNAP_CTYPE <- c(all = "All campaigns", nid = "NID", snid = "sNID", int = "Integrated")

snap_fmt <- function(n, digits = 2) {
  if (is.null(n) || length(n) == 0 || is.na(n)) return("\u2014")
  a <- abs(n)
  if (a >= 1e9) sprintf(paste0("%.", digits, "fB"), n / 1e9)
  else if (a >= 1e6) sprintf(paste0("%.", digits, "fM"), n / 1e6)
  else if (a >= 1e4) sprintf("%.1fK", n / 1e3)
  else format(round(n), big.mark = ",", scientific = FALSE)
}
snap_full <- function(n) if (is.null(n) || length(n) == 0 || is.na(n)) "" else format(round(n), big.mark = ",", scientific = FALSE)
snap_pct <- function(x, d = 1) if (is.null(x) || length(x) == 0 || is.na(x)) "\u2014" else sprintf(paste0("%.", d, "f%%"), 100 * x)

# ---- data load (cached on file mtimes) --------------------------------------
snap_read_stats <- function(path, src) {
  if (!file.exists(path)) return(NULL)
  d <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
  if (is.null(d) || !nrow(d)) return(NULL)
  d$year <- as.character(d$year)
  d
}

# data for the visitor's block (the cache below stays unfiltered and is shared by all visitors)
snap_load <- function(files = SNAP_FILES) {
  out <- snap_load_all(files)
  if (is.null(out) || !exists("focus_filter", mode = "function") || !FOCUS_ACTIVE()) return(out)
  out$M <- focus_filter(out$M); out$A <- focus_filter(out$A); out$S <- focus_filter(out$S)
  out
}
snap_load_all <- function(files = SNAP_FILES) {
  mt <- vapply(files, function(f) if (file.exists(f)) as.numeric(file.mtime(f)) else NA_real_, numeric(1))
  if (!is.null(.snap_cache$data) && identical(.snap_cache$mt, mt)) return(.snap_cache$data)

  rd <- function(path, cols) {
    if (!file.exists(path)) return(NULL)
    d <- tryCatch(readRDS(path), error = function(e) NULL)
    if (is.null(d)) return(NULL)
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    nm <- names(d); names(d) <- nm
    have <- intersect(cols, names(d))
    d[, have, drop = FALSE]
  }
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  chr <- function(x) as.character(x)
  # official polio coverage = vaccinated / PopPolio; the stored CVPolio only where that cannot be computed
  snap_official_cv <- function(d) {
    pop <- if ("PopPolio" %in% names(d)) num(d$PopPolio) else rep(NA_real_, nrow(d))
    vac <- num(d$TotalNbrVaccPolio); cv <- num(d$CVPolio)
    ifelse(!is.na(pop) & pop > 0 & !is.na(vac), vac / pop, cv)
  }

  lq <- rd(files$lqas, c("country", "province", "district", "response", "roundNumber", "round_start_date",
                         "total_sampled", "total_vaccinated", "number_clusters"))
  im <- rd(files$im, c("country", "province", "district", "response", "roundnumber", "round_start_date",
                       "number_of_hh_visited", "u5_present", "u5_fm"))
  ad <- rd(files$admin, c("Country", "Province", "District", "Response", "Round_Add", "Vaccine_type", "SIA_date",
                          "TotalNbrVaccPolio", "CVPolio", "PopPolio",
                          "NbrVacMeasles", "CVMeasles", "PopMeasles", "NbrVacVitA", "NbrVacDeparasit", "NbrVacYF", "TotalNbrVaccIPV"))
  im_pub <- tryCatch(attr(readRDS(files$im), "im_published_at"), error = function(e) NULL)

  # reference country names = the repository spelling
  ref_names <- unique(c(if (!is.null(lq)) toupper(trimws(chr(lq$country))),
                        if (!is.null(im)) toupper(trimws(chr(im$country)))))
  ref_names <- ref_names[!is.na(ref_names) & nzchar(ref_names)]
  ref <- stats::setNames(ref_names, snap_norm_key(ref_names))

  yr <- function(d) { d <- suppressWarnings(as.Date(d)); as.integer(format(d, "%Y")) }

  L <- if (!is.null(lq)) data.frame(
    src = "LQAS", country = snap_canon_country(lq$country, ref), province = chr(lq$province),
    district = chr(lq$district), response = chr(lq$response), round = chr(lq$roundNumber),
    date = suppressWarnings(as.Date(lq$round_start_date)),
    sampled = num(lq$total_sampled), vaccinated = num(lq$total_vaccinated),
    hh = NA_real_, stringsAsFactors = FALSE) else NULL
  I <- if (!is.null(im)) data.frame(
    src = "IM", country = snap_canon_country(im$country, ref), province = chr(im$province),
    district = chr(im$district), response = chr(im$response), round = toupper(chr(im$roundnumber)),
    date = suppressWarnings(as.Date(im$round_start_date)),
    sampled = num(im$u5_present), vaccinated = num(im$u5_fm),
    hh = num(im$number_of_hh_visited), stringsAsFactors = FALSE) else NULL
  if (!is.null(L)) { L$year <- yr(L$date); L$round <- toupper(L$round) }
  if (!is.null(I)) I$year <- yr(I$date)
  M <- do.call(rbind, Filter(Negate(is.null), list(L, I)))
  if (!is.null(M)) {
    M$pkey <- snap_keyp(M$country, M$province)
    M$dkey <- snap_keyp(M$country, M$province, M$district, optional = 2)
    M$ckey <- snap_keyp(M$country, M$response)
    M$rkey <- snap_keyp(M$country, M$response, M$round)
  }

  A <- if (!is.null(ad)) {
    a <- data.frame(
      country = snap_canon_country(ad$Country, ref), province = chr(ad$Province), district = chr(ad$District),
      response = trimws(chr(ad$Response)), round = toupper(chr(ad$Round_Add)),
      fam = snap_vfam(ad$Vaccine_type), vt = snap_vtype(ad$Vaccine_type), date = suppressWarnings(as.Date(ad$SIA_date)),
      doses = num(ad$TotalNbrVaccPolio), cv = snap_official_cv(ad), stringsAsFactors = FALSE)
    # measles and other interventions given together with the polio campaigns
    col <- function(n) if (n %in% names(ad)) num(ad[[n]]) else rep(NA_real_, nrow(ad))
    a$meas <- col("NbrVacMeasles")
    pm <- col("PopMeasles"); cm <- col("CVMeasles")
    a$meas_cv <- ifelse(!is.na(pm) & pm > 0 & !is.na(a$meas), a$meas / pm, cm)   # same rule as the polio coverage
    a$ipv <- col("TotalNbrVaccIPV")   # IPV doses given in the district-round (only where IPV was part of the campaign)
    a$vita <- col("NbrVacVitA"); a$dewo <- col("NbrVacDeparasit"); a$yf <- col("NbrVacYF")
    a$year <- yr(a$date)
    a$month <- format(a$date, "%Y-%m")
    a$ckey <- snap_keyp(a$country, a$response)
    a$rkey <- snap_keyp(a$country, a$response, a$round)
    a$dkey <- snap_keyp(a$country, a$province, a$district, optional = 2)
    a$ct <- snap_ctype(a$response)
    # integrated campaign = polio campaign that also delivered measles, vitamin A, STH or yellow fever
    pos <- function(x) !is.na(x) & x > 0
    oth <- pos(a$meas) | pos(a$vita) | pos(a$dewo) | pos(a$yf)
    ci <- tapply(oth[!is.na(a$ckey)], a$ckey[!is.na(a$ckey)], any)
    a$cint <- !is.na(a$ckey) & unname(ci[a$ckey]) %in% TRUE
    a
  } else NULL

  st <- do.call(rbind, Filter(Negate(is.null), list(snap_read_stats(files$stats_im, "IM"),
                                                   snap_read_stats(files$stats_lqas, "LQAS"))))
  if (!is.null(st)) st$country <- snap_canon_country(st$country, ref)


  out <- list(M = M, A = A, S = st, im_published = im_pub, ref = ref)
  .snap_cache$data <- out
  .snap_cache$mt <- mt
  out
}

# ---- fallback blocks (used only if the app does not pass afro_blocks) -------
.snap_default_blocks <- list(
  LCB = c("NIGERIA", "NIGER", "CAMEROON", "CHAD", "CENTRAL AFRICAN REPUBLIC"),
  WA  = c("ALGERIA", "BURKINA FASO", "MAURITANIA", "MALI", "GUINEA", "GHANA", "TOGO", "BENIN",
          "COTE D IVOIRE", "SIERRA LEONE", "LIBERIA", "GUINEA-BISSAU", "GAMBIA", "SENEGAL"),
  ESA = c("BOTSWANA", "BURUNDI", "COMOROS", "ERITREA", "ESWATINI", "ETHIOPIA", "KENYA", "LESOTHO", "MADAGASCAR",
          "MALAWI", "MAURITIUS", "MOZAMBIQUE", "NAMIBIA", "RWANDA", "SEYCHELLES", "SOUTH AFRICA",
          "SOUTH SUDAN", "UNITED REPUBLIC OF TANZANIA", "UGANDA", "ZAMBIA", "ZIMBABWE"),
  DRC = c("ANGOLA", "DEMOCRATIC REPUBLIC OF THE CONGO"),
  ECA = c("CONGO", "GABON", "EQUATORIAL GUINEA"))

# ---- CSS ---------------------------------------------------------------------
SNAP_CSS <- "
.snap-wrap { padding: 4px 6px 30px 6px; color: var(--kpi-text, #111827); }
.snap-hero { display: flex; flex-wrap: wrap; justify-content: space-between; align-items: flex-end;
  gap: 12px; padding: 18px 22px; border-radius: 16px; margin-bottom: 14px;
  background: linear-gradient(120deg, #009ADE 0%, #0072B2 55%, #00507f 100%); color: #fff; }
.snap-hero h2 { margin: 0 0 4px 0; font-size: 26px; font-weight: 700; color: #fff; letter-spacing: .2px; }
.snap-hero p { margin: 0; font-size: 13px; opacity: .92; }
.snap-asof { font-size: 12px; opacity: .85; margin-top: 6px; }
.snap-actions .btn { margin-left: 6px; border-radius: 8px; font-weight: 600; }
.snap-filters { display: flex; flex-wrap: wrap; gap: 14px; align-items: flex-end; padding: 12px 16px 2px 16px;
  margin-bottom: 14px; border-radius: 14px; background: var(--kpi-bg, #fff);
  border: 1px solid var(--kpi-border, rgba(37,99,235,.18)); box-shadow: var(--kpi-shadow, none); }
.snap-filters .form-group { margin-bottom: 10px; min-width: 190px; }
.snap-filters label { font-size: 11px; letter-spacing: .6px; text-transform: uppercase; color: var(--kpi-subtext, #6b7280); }
.snap-sec { display: flex; align-items: center; gap: 10px; margin: 18px 2px 10px 2px; }
.snap-sec h3 { margin: 0; font-size: 15px; font-weight: 700; letter-spacing: .8px; text-transform: uppercase;
  color: var(--kpi-text, #111827); }
.snap-sec .snap-rule { flex: 1; height: 1px; background: var(--kpi-border, rgba(37,99,235,.18)); }
.snap-sec .snap-tag { font-size: 11px; padding: 2px 8px; border-radius: 999px; color: var(--kpi-subtext, #6b7280);
  border: 1px solid var(--kpi-border, rgba(37,99,235,.18)); }
.snap-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(190px, 1fr)); gap: 12px; }
.snap-card { position: relative; border-radius: 14px; padding: 14px 16px 12px 16px; overflow: hidden;
  background: var(--kpi-bg, #fff); border: 1px solid var(--kpi-border, rgba(37,99,235,.18));
  border-top: 4px solid var(--accent, #009ADE); box-shadow: var(--kpi-shadow, none); min-height: 112px; }
.snap-label { font-size: 11px; font-weight: 700; letter-spacing: .8px; text-transform: uppercase;
  color: var(--kpi-subtext, #6b7280); padding-right: 30px; }
.snap-value { font-size: 32px; line-height: 1.15; font-weight: 800; margin: 4px 0 2px 0; color: var(--kpi-text, #111827);
  font-variant-numeric: tabular-nums; }
.snap-sub { font-size: 12px; color: var(--kpi-subtext, #6b7280); line-height: 1.35; }
.snap-sub b { color: var(--kpi-text, #111827); font-weight: 600; }
.snap-meter { height: 6px; border-radius: 99px; margin-top: 8px; background: rgba(148,163,184,.28); overflow: hidden; }
.snap-meter > span { display: block; height: 100%; border-radius: 99px; background: var(--accent, #009ADE); }
.snap-grid-6 { grid-template-columns: repeat(auto-fit, minmax(178px, 1fr)); }
.snap-split-1 { grid-template-columns: 1fr !important; }
.snap-split { display: grid; grid-template-columns: repeat(auto-fit, minmax(280px, 1fr)); gap: 12px; margin-top: 12px; }
.snap-panel { border-radius: 14px; padding: 14px 16px; background: var(--kpi-bg, #fff);
  border: 1px solid var(--kpi-border, rgba(37,99,235,.18)); box-shadow: var(--kpi-shadow, none); }
.snap-panel h4 { margin: 0 0 10px 0; font-size: 12px; font-weight: 700; letter-spacing: .8px; text-transform: uppercase;
  color: var(--kpi-subtext, #6b7280); }
.snap-stack { display: flex; height: 22px; border-radius: 8px; overflow: hidden; gap: 2px; margin: 4px 0 12px 0; }
.snap-stack > div { min-width: 2px; }
.snap-legend { display: grid; gap: 6px; max-width: 560px; }
.snap-legend .snap-lrow { display: grid; grid-template-columns: 1fr auto 64px; align-items: center; font-size: 13px; column-gap: 12px; }
.snap-legend.inline { display: flex; gap: 16px; }
.snap-legend.inline .snap-lrow { display: block; }
.snap-legend .dot { width: 10px; height: 10px; border-radius: 3px; display: inline-block; margin-right: 8px; }
.snap-legend .n { font-weight: 700; font-variant-numeric: tabular-nums; }
.snap-legend .p { color: var(--kpi-subtext, #6b7280); text-align: right; display: block; }
.snap-bars { display: flex; align-items: flex-end; gap: 10px; padding-top: 6px; }
.snap-bar { flex: 1; display: flex; flex-direction: column; align-items: center; justify-content: flex-end; min-width: 0; }
.snap-bar-val { font-size: 11px; font-weight: 700; margin-bottom: 3px; white-space: nowrap; font-variant-numeric: tabular-nums; }
.snap-bar-track { width: 100%; max-width: 46px; height: 140px; flex: none; display: flex; flex-direction: column; justify-content: flex-end; }
.snap-bar-fill { width: 100%; border-radius: 5px 5px 0 0; min-height: 2px; }
.snap-bar-fill + .snap-bar-fill { margin-top: 2px; border-radius: 0; }
.snap-bar-lab { font-size: 11px; margin-top: 5px; color: var(--kpi-subtext, #6b7280); }
.snap-note { font-size: 12px; color: var(--kpi-subtext, #6b7280); margin-top: 10px; line-height: 1.5; }
.snap-note details { margin-top: 6px; }
.snap-note summary { cursor: pointer; font-weight: 600; color: var(--kpi-text, #111827); }
.snap-note li { margin-bottom: 3px; }
.snap-pending { opacity: .75; }
.snap-grp { display: flex; align-items: baseline; gap: 10px; margin: 18px 2px 8px 2px; padding-left: 10px; border-left: 4px solid #0072B2; }
.snap-grp h4 { margin: 0; font-size: 16px; font-weight: 700; color: var(--kpi-text, #111827); }
.snap-grp span { font-size: 12px; color: var(--kpi-subtext, #6b7280); }
.snap-vacc { display: flex; align-items: center; flex-wrap: wrap; gap: 10px; margin: 0 2px 10px 2px; }
.snap-hint { font-size: 12px; color: var(--kpi-subtext, #6b7280); }
.snap-vacc-lab { font-size: 11px; letter-spacing: .6px; text-transform: uppercase; color: var(--kpi-subtext, #6b7280); }
.snap-vacc .form-group { margin: 0; }
.snap-vacc .shiny-options-group { display: flex; flex-wrap: wrap; gap: 6px; }
.snap-vacc .radio-inline { margin: 0 !important; padding: 0 !important; }
.snap-vacc .radio-inline input { position: absolute; opacity: 0; pointer-events: none; }
.snap-vacc .radio-inline span { display: inline-block; padding: 5px 13px; border-radius: 999px; font-size: 13px; cursor: pointer;
  border: 1px solid var(--kpi-border, rgba(148,163,184,.4)); background: var(--kpi-bg, #fff); color: var(--kpi-text, #111827); }
.snap-vacc .radio-inline:hover span { border-color: #0072B2; }
.snap-vacc .radio-inline input:checked + span { background: #0072B2; border-color: #0072B2; color: #fff; font-weight: 600; }
.snap-vtable { width: 100%; border-collapse: collapse; font-size: 13px; font-variant-numeric: tabular-nums; }
.snap-vtable th { text-align: right; font-size: 11px; font-weight: 600; letter-spacing: .5px; text-transform: uppercase;
  color: var(--kpi-subtext, #6b7280); padding: 4px 8px; border-bottom: 1px solid var(--kpi-border, rgba(148,163,184,.4)); }
.snap-vtable td { text-align: right; padding: 5px 8px; border-bottom: 1px solid rgba(148,163,184,.18); }
.snap-vtable th:first-child, .snap-vtable td:first-child { text-align: left; }
.snap-vtable tr.sel td { background: rgba(0,114,178,.10); font-weight: 600; }
.snap-vtable tr.tot td { font-weight: 700; border-top: 2px solid var(--kpi-border, rgba(148,163,184,.4)); }
@media print {
  .main-header, .main-sidebar, .snap-filters, .snap-actions, .dark-mode-toggle { display: none !important; }
  .content-wrapper, .right-side { margin-left: 0 !important; background: #fff !important; }
  .snap-card, .snap-panel { break-inside: avoid; box-shadow: none !important; }
  html, body, .snap-wrap, .snap-wrap * { -webkit-print-color-adjust: exact !important; print-color-adjust: exact !important; }
  .snap-wrap { --kpi-bg: #ffffff; --kpi-text: #111827; --kpi-subtext: #6b7280; --kpi-border: rgba(37,99,235,.25); color: #111827; }
  body.dark-mode, body.dark-mode .content-wrapper, body.dark-mode .content { background: #fff !important; }
  .snap-panel, .snap-sec { break-inside: avoid; page-break-inside: avoid; }
  /* Bootstrap 3 print CSS sets background:transparent !important on everything; re-assert fills */
  .snap-wrap .snap-bar-fill, .snap-wrap .snap-seg, .snap-wrap .snap-legend .dot { background: var(--c) !important; }
  .snap-wrap .snap-meter > span { background: var(--accent) !important; }
  .snap-wrap .snap-meter { background: #e5e7eb !important; }
  .snap-wrap .snap-card, .snap-wrap .snap-panel { background: #fff !important; }
  .snap-hero { break-inside: avoid; background: #fff !important; color: #111827 !important; border-bottom: 4px solid #0072B2; border-radius: 0; padding: 8px 4px 10px 4px; }
  .snap-hero h2 { color: #0b3c5d !important; }
  .snap-hero p, .snap-asof { color: #374151 !important; opacity: 1 !important; }
  .content { padding: 0 !important; }
}

/* ---- lighter look (light mode): softer borders and shadows, thinner accents, lighter type ---- */
body:not(.dark-mode) .snap-wrap { --kpi-shadow: 0 1px 2px rgba(15,23,42,.05); --kpi-border: rgba(148,163,184,.28); }
body:not(.dark-mode) .snap-hero { background: linear-gradient(120deg, #eef6fc 0%, #f7fbfe 100%); color: #0b3c5d;
  border: 1px solid rgba(148,163,184,.28); padding: 14px 20px; }
body:not(.dark-mode) .snap-hero h2 { color: #0b3c5d; font-size: 22px; font-weight: 600; }
body:not(.dark-mode) .snap-hero p, body:not(.dark-mode) .snap-asof { color: #4b5563; opacity: 1; }
.snap-card { border-radius: 12px; border-top-width: 2px; padding: 11px 14px 10px 14px; min-height: 92px; }
.snap-label { font-weight: 600; letter-spacing: .5px; font-size: 11.5px; }
.snap-value { font-size: 28px; font-weight: 600; margin: 3px 0 1px 0; }
.snap-sub { font-size: 12.5px; }
.snap-meter { height: 4px; background: rgba(148,163,184,.20); }
.snap-sec { margin: 14px 2px 8px 2px; }
.snap-sec h3 { font-size: 12.5px; font-weight: 600; letter-spacing: .9px; color: var(--kpi-subtext, #6b7280); }
.snap-sec .snap-rule { background: rgba(148,163,184,.22); }
.snap-sec .snap-tag { border-color: rgba(148,163,184,.28); font-size: 10.5px; }
.snap-panel { border-radius: 12px; padding: 12px 14px; }
.snap-panel h4 { font-weight: 600; font-size: 12px; }
.snap-stack { height: 5px; border-radius: 3px; gap: 3px; }
.snap-stack > div { opacity: .55; }
.snap-bar-fill { opacity: .8; }
.snap-bar-track { max-width: 38px; }
/* ---- readability: darker text in light mode, slightly larger small print ---- */
body:not(.dark-mode) .snap-label { color: #374151; }
body:not(.dark-mode) .snap-value { color: #0f172a; }
body:not(.dark-mode) .snap-sub { color: #4b5563; }
body:not(.dark-mode) .snap-sub b { color: #111827; }
body:not(.dark-mode) .snap-panel h4, body:not(.dark-mode) .snap-sec h3 { color: #374151; }
body:not(.dark-mode) .snap-bar-val { color: #1f2937; font-size: 11.5px; }
body:not(.dark-mode) .snap-bar-lab, body:not(.dark-mode) .snap-sec .snap-tag, body:not(.dark-mode) .snap-legend .p { color: #4b5563; }
.snap-bar-lab { font-size: 11.5px; }
.snap-sec .snap-tag { font-size: 11px; }
.snap-bar-val { font-weight: 600; color: var(--kpi-subtext, #6b7280); }
.snap-legend .n { font-weight: 600; }
"

snap_card <- function(label, value, sub = NULL, icon = "chart-bar", accent = "#009ADE", full = NULL, meter = NULL, pending = FALSE) {
  shiny::tags$div(
    class = paste("snap-card", if (pending) "snap-pending"), style = paste0("--accent:", accent, ";"),
    shiny::tags$div(class = "snap-label", label),
    shiny::tags$div(class = "snap-value", title = full, value),
    if (!is.null(sub)) shiny::tags$div(class = "snap-sub", sub),
    if (!is.null(meter) && !is.na(meter)) shiny::tags$div(class = "snap-meter",
      shiny::tags$span(style = sprintf("width:%.1f%%;", max(0, min(100, 100 * meter)))))
  )
}

snap_section <- function(title, tag = NULL) {
  shiny::tags$div(class = "snap-sec", shiny::tags$h3(title), shiny::tags$div(class = "snap-rule"),
                  if (!is.null(tag)) shiny::tags$span(class = "snap-tag", tag))
}

# sub-heading of a group inside the Campaign delivery section (Polio, Measles, Other interventions)
snap_group <- function(title, tag = NULL) {
  shiny::tags$div(class = "snap-grp", shiny::tags$h4(title), if (!is.null(tag)) shiny::tags$span(tag))
}

snap_bars <- function(labels, series, colors, fmt = snap_fmt, totals = TRUE, names = NULL) {
  # series: list of numeric vectors (stacked); colors: vector
  tot <- Reduce(`+`, lapply(series, function(s) ifelse(is.na(s), 0, s)))
  mx <- max(c(tot, 0), na.rm = TRUE); if (!is.finite(mx) || mx <= 0) mx <- 1
  bars <- lapply(seq_along(labels), function(i) {
    segs <- lapply(seq_along(series), function(j) {
      v <- series[[j]][i]; v <- if (is.na(v)) 0 else v
      shiny::tags$div(class = "snap-bar-fill",
        title = paste0(if (!is.null(names)) paste0(names[j], ": ") else "", fmt(v), " (", labels[i], ")"),
        style = sprintf("height:%.1fpx;background:%s;--c:%s;", max(2, 140 * v / mx), colors[j], colors[j]))
    })
    shiny::tags$div(class = "snap-bar",
      shiny::tags$div(class = "snap-bar-val", if (totals) fmt(tot[i])),
      shiny::tags$div(class = "snap-bar-track", rev(segs)),
      shiny::tags$div(class = "snap-bar-lab", labels[i]))
  })
  shiny::tags$div(class = "snap-bars", bars)
}

# ==============================================================================
# UI
# ==============================================================================
snap_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tags$head(shiny::tags$style(shiny::HTML(SNAP_CSS)),
      shiny::tags$script(shiny::HTML("window.addEventListener('beforeprint', function(){ document.querySelectorAll('.snap-wrap details').forEach(function(d){ d.setAttribute('open',''); }); });"))),
    shiny::div(class = "snap-wrap",
      shiny::div(class = "snap-hero",
        shiny::div(
          shiny::tags$h2("SIA at a Glance"),
          shiny::tags$p(if (exists("FOCUS_ACTIVE", mode = "function") && FOCUS_ACTIVE())
                          paste0("WHO AFRO | ", focus_block(), " block | Campaign delivery and independent monitoring (LQAS & IM)")
                        else "WHO AFRO | Campaign delivery and independent monitoring (LQAS & IM)"),
          shiny::uiOutput(ns("asof"))),
        shiny::div(class = "snap-actions",
          shiny::tags$button(type = "button", class = "btn btn-default", onclick = "window.print()",
                             shiny::icon("print"), " Print / PDF"),
          shiny::downloadButton(ns("dl"), "Download (CSV)", class = "btn-default"))),
      shiny::div(class = "snap-filters",
        shiny::selectizeInput(ns("year"), "Year", choices = NULL, multiple = TRUE,
                              options = list(placeholder = "All years")),
        shiny::dateRangeInput(ns("daterange"), "Date range", start = NA, end = NA, format = "yyyy-mm-dd",
                              startview = "year", weekstart = 1, separator = " to "),
        shiny::selectInput(ns("block"), "AFRO block", choices = "All"),
        shiny::selectizeInput(ns("country"), "Country", choices = NULL, multiple = TRUE,
                              options = list(placeholder = "All countries")),
        shiny::actionButton(ns("reset"), "Reset", icon = shiny::icon("undo"), class = "btn-default",
                            style = "margin-bottom:10px;")),
      shiny::uiOutput(ns("range_note")),
      snap_section("Campaign delivery", "Administrative data"),
      shiny::div(class = "snap-vacc",
        shiny::span(class = "snap-vacc-lab", "Campaign type"),
        shiny::radioButtons(ns("ctype"), NULL, inline = TRUE, selected = "all",
                            choices = stats::setNames(names(SNAP_CTYPE), unname(SNAP_CTYPE))),
        shiny::span(class = "snap-hint", "NID / sNID read from the campaign name; Integrated = polio campaign that also delivered measles, vitamin A, STH or yellow fever")),
      snap_group("Polio", "polio vaccines; the vaccine type selector applies here"),
      shiny::div(class = "snap-vacc",
        shiny::span(class = "snap-vacc-lab", "Vaccine type"),
        shiny::radioButtons(ns("vacc"), NULL, inline = TRUE, selected = "all",
                            choices = c("All vaccines" = "all", stats::setNames(names(SNAP_VACC), unname(SNAP_VACC))))),
      shiny::uiOutput(ns("sec_admin")),
      snap_group("Measles", "measles(-rubella) vaccine given together with polio campaigns"),
      shiny::uiOutput(ns("sec_measles")),
      snap_group("IPV", "inactivated polio vaccine given together with polio campaigns"),
      shiny::uiOutput(ns("sec_ipv")),
      snap_group("Other interventions", "vitamin A, STH and yellow fever given together with polio campaigns"),
      shiny::uiOutput(ns("sec_other")),
      shiny::uiOutput(ns("sec_im")),
      shiny::uiOutput(ns("sec_charts")),
      shiny::uiOutput(ns("notes"))
    )
  )
}

# ==============================================================================
# Server
# ==============================================================================
snap_server <- function(id, blocks = NULL, files = SNAP_FILES) {
  shiny::moduleServer(id, function(input, output, session) {
    D <- snap_load(files)
    M <- D$M; A <- D$A; S <- D$S
    blocks <- if (is.null(blocks)) .snap_default_blocks else blocks

    all_countries <- sort(unique(c(M$country, A$country, S$country)))
    all_years <- sort(unique(c(M$year, A$year)), decreasing = TRUE)
    all_years <- all_years[!is.na(all_years) & all_years >= 2020]
    block_choices <- c("All", names(blocks)[vapply(names(blocks), function(b) any(blocks[[b]] %in% all_countries), logical(1))])

    shiny::updateSelectizeInput(session, "year", choices = all_years, server = FALSE)
    shiny::updateSelectInput(session, "block", choices = block_choices, selected = "All")
    shiny::updateSelectizeInput(session, "country", choices = all_countries, server = FALSE)

    shiny::observeEvent(input$block, {
      ch <- if (is.null(input$block) || input$block == "All") all_countries else intersect(all_countries, blocks[[input$block]])
      shiny::updateSelectizeInput(session, "country", choices = ch, selected = intersect(shiny::isolate(input$country), ch))
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$reset, {
      shiny::updateSelectizeInput(session, "year", selected = character(0))
      shiny::updateDateRangeInput(session, "daterange", start = NA, end = NA)
      shiny::updateSelectInput(session, "block", selected = "All")
      shiny::updateSelectizeInput(session, "country", choices = all_countries, selected = character(0))
      shiny::updateRadioButtons(session, "vacc", selected = "all")
      shiny::updateRadioButtons(session, "ctype", selected = "all")
    })

    # ---- selection -----------------------------------------------------------------
    sel_countries <- shiny::reactive({
      if (length(input$country)) return(input$country)
      if (!is.null(input$block) && input$block != "All") return(intersect(all_countries, blocks[[input$block]]))
      NULL
    })
    sel_years <- shiny::reactive({ y <- suppressWarnings(as.integer(input$year)); if (length(y)) y else NULL })

    # date range: c(from, to) as Dates, NULL when empty; a reversed pair is swapped, one open end is allowed
    sel_range <- shiny::reactive({
      r <- suppressWarnings(as.Date(input$daterange))
      r <- c(r, rep(as.Date(NA), 2))[1:2]
      if (all(is.na(r))) return(NULL)
      if (!is.na(r[1]) && !is.na(r[2]) && r[1] > r[2]) r <- r[2:1]
      r
    })
    by_range <- function(d, col = "date") {
      r <- sel_range()
      if (is.null(d) || is.null(r)) return(d)
      x <- d[[col]]
      keep <- !is.na(x)
      if (!is.na(r[1])) keep <- keep & x >= r[1]
      if (!is.na(r[2])) keep <- keep & x <= r[2]
      d[keep, , drop = FALSE]
    }
    # years touched by the date range (the ONA counts are stored by year)
    range_years <- shiny::reactive({
      r <- sel_range(); if (is.null(r)) return(NULL)
      lo <- if (is.na(r[1])) 2020L else as.integer(format(r[1], "%Y"))
      hi <- if (is.na(r[2])) as.integer(format(Sys.Date(), "%Y")) else as.integer(format(r[2], "%Y"))
      seq.int(lo, hi)
    })

    by_country <- function(d) {
      sc <- sel_countries()
      if (is.null(d) || is.null(sc)) d else d[d$country %in% sc, , drop = FALSE]
    }
    by_year <- function(d, col = "year") {
      sy <- sel_years()
      if (is.null(d) || is.null(sy)) d else d[!is.na(d[[col]]) & d[[col]] %in% sy, , drop = FALSE]
    }
    Mc <- shiny::reactive(by_country(M))           # country filtered (all years) -> charts
    Ac <- shiny::reactive(by_country(A))
    Sc <- shiny::reactive(by_country(S))
    Mf <- shiny::reactive(by_range(by_year(Mc())))     # year and date range both apply
    sel_ctype <- shiny::reactive({ v <- input$ctype; if (is.null(v) || !v %in% names(SNAP_CTYPE)) "all" else v })
    by_ctype <- function(d) {
      v <- sel_ctype()
      if (is.null(d) || v == "all") return(d)
      if (v == "int") d[d$cint %in% TRUE, , drop = FALSE] else d[!is.na(d$ct) & d$ct == v, , drop = FALSE]
    }
    Af <- shiny::reactive(by_ctype(by_range(by_year(Ac()))))
    Sf <- shiny::reactive({
      s <- Sc(); if (is.null(s)) return(NULL)
      sy <- sel_years(); ry <- range_years()
      # ONA counts exist by year only: a date range takes in the whole years it touches
      if (!is.null(ry)) sy <- if (is.null(sy)) ry else intersect(sy, ry)
      if (is.null(sy)) s[s$year == "ALL", , drop = FALSE] else s[s$year %in% as.character(sy), , drop = FALSE]
    })

    # ---- metrics ----------------------------------------------------------------------
    nd <- function(x) length(unique(x[!is.na(x) & nzchar(x)]))

    im_metrics <- shiny::reactive({
      m <- Mf(); s <- Sf()
      r <- list()
      if (!is.null(m) && nrow(m)) {
        l <- m[m$src == "LQAS", , drop = FALSE]; i <- m[m$src == "IM", , drop = FALSE]
        r$countries <- nd(m$country); r$countries_l <- nd(l$country); r$countries_i <- nd(i$country)
        r$provinces <- nd(m$pkey); r$districts <- nd(m$dkey)
        r$districts_l <- nd(l$dkey); r$districts_i <- nd(i$dkey)
        r$hh <- sum(i$hh, na.rm = TRUE)
        r$sampled <- sum(m$sampled, na.rm = TRUE)
        r$sampled_l <- sum(l$sampled, na.rm = TRUE); r$sampled_i <- sum(i$sampled, na.rm = TRUE)
        r$vacc <- sum(m$vaccinated, na.rm = TRUE)
        r$vacc_l <- sum(l$vaccinated, na.rm = TRUE); r$vacc_i <- sum(i$vaccinated, na.rm = TRUE)
        r$campaigns <- nd(m$ckey); r$rounds <- nd(m$rkey)
        r$campaigns_l <- nd(l$ckey); r$campaigns_i <- nd(i$ckey)
        r$rounds_l <- nd(l$rkey); r$rounds_i <- nd(i$rkey)
      }
      if (!is.null(s) && nrow(s)) {
        agg <- function(src, col) sum(s[[col]][s$source == src], na.rm = TRUE)
        r$sub_i <- agg("IM", "submissions"); r$sub_l <- agg("LQAS", "submissions")
        r$sub <- r$sub_i + r$sub_l
        r$sett_i <- agg("IM", "settlements"); r$sett_l <- agg("LQAS", "settlements")
        r$sett <- r$sett_i + r$sett_l
        r$sett_unnamed <- agg("IM", "settlements_unnamed")
        r$fac_i <- agg("IM", "facilities"); r$fac_l <- agg("LQAS", "facilities")
        r$fac <- r$fac_i + r$fac_l
        r$has_stats <- TRUE
      } else r$has_stats <- FALSE
      r
    })

    # vaccine type selected on the Campaign delivery section ("all" = no filter)
    sel_vacc <- shiny::reactive({ v <- input$vacc; if (is.null(v) || !v %in% names(SNAP_VACC)) "all" else v })
    by_vacc <- function(d) {
      v <- sel_vacc()
      if (is.null(d) || v == "all") d else d[!is.na(d$vt) & d$vt == v, , drop = FALSE]
    }
    vacc_label <- shiny::reactive({ v <- sel_vacc(); if (v == "all") "All vaccines" else SNAP_VACC[[v]] })

    adm_calc <- function(a) {
      r <- list()
      if (is.null(a) || !nrow(a)) return(r)
      r$doses <- sum(a$doses, na.rm = TRUE)
      # same method as the Admin Data Overview: largest single-month total per
      # country, summed across countries (a round-based proxy for unique children)
      mm <- stats::aggregate(doses ~ country + month, data = a[!is.na(a$month), ], FUN = sum)
      r$children <- if (nrow(mm)) sum(tapply(mm$doses, mm$country, max)) else NA_real_
      r$campaigns <- nd(a$ckey); r$rounds <- nd(a$rkey); r$districts <- nd(a$dkey)
      r$countries <- nd(a$country)
      cv <- a$cv[!is.na(a$cv)]
      r$cv_n <- length(cv); r$cv_95 <- sum(cv >= 0.95); r$cv_p <- if (length(cv)) r$cv_95 / length(cv) else NA_real_
      # campaign classification by vaccine family
      cl <- split(a$fam, a$ckey)
      cls <- vapply(cl, function(f) {
        n <- any(f %in% c("nopv", "both")); b <- any(f %in% c("bopv", "both"))
        m <- any(f == "mopv")
        if (n && b) "both" else if (n) "nopv" else if (b) "bopv" else if (m) "mopv" else "other"
      }, character(1))
      # IPV = campaigns where IPV was implemented (label contains IPV, e.g. nOPV2_bOPV_IPV); such a campaign is also counted in its OPV group above
      n_ipv <- sum(vapply(split(a$vt, a$ckey), function(v) any(v == "ipv"), logical(1)))
      r$mix <- c(nopv = sum(cls == "nopv"), bopv = sum(cls == "bopv"), both = sum(cls == "both"), ipv = n_ipv,
                 mopv = sum(cls == "mopv"), other = sum(cls == "other"))
      r$dmax <- suppressWarnings(max(a$date, na.rm = TRUE))
      r
    }
    adm_metrics <- shiny::reactive(adm_calc(by_vacc(Af())))
    # a group of interventions given with the campaigns: only the district-rounds where it was delivered
    grp_calc <- function(a, dose, cv = NULL) {
      r <- list()
      if (is.null(a) || !nrow(a)) return(r)
      k <- !is.na(dose) & dose > 0
      if (!any(k)) return(r)
      b <- a[k, , drop = FALSE]; b$dose <- dose[k]
      r$doses <- sum(b$dose)
      bb <- b[!is.na(b$month), , drop = FALSE]
      mm <- if (nrow(bb)) stats::aggregate(dose ~ country + month, data = bb, FUN = sum) else bb
      r$children <- if (nrow(mm)) sum(tapply(mm$dose, mm$country, max)) else NA_real_
      r$campaigns <- nd(b$ckey); r$rounds <- nd(b$rkey); r$districts <- nd(b$dkey); r$countries <- nd(b$country)
      if (!is.null(cv)) {
        v <- cv[k]; v <- v[!is.na(v)]
        r$cv_n <- length(v); r$cv_95 <- sum(v >= 0.95); r$cv_p <- if (length(v)) r$cv_95 / length(v) else NA_real_
      }
      r
    }
    meas_metrics <- shiny::reactive({ a <- Af(); if (is.null(a)) list() else grp_calc(a, a$meas, a$meas_cv) })
    ipv_metrics <- shiny::reactive({ a <- Af(); if (is.null(a) || is.null(a$ipv)) list() else grp_calc(a, a$ipv) })
    oth_metrics <- shiny::reactive({
      a <- Af(); if (is.null(a)) return(list())
      z <- function(x) ifelse(is.na(x), 0, x)
      r <- grp_calc(a, z(a$vita) + z(a$dewo) + z(a$yf))
      if (!length(r)) return(r)
      r$vita <- sum(a$vita, na.rm = TRUE); r$dewo <- sum(a$dewo, na.rm = TRUE); r$yf <- sum(a$yf, na.rm = TRUE)
      r$d_vita <- nd(a$dkey[!is.na(a$vita) & a$vita > 0]); r$d_dewo <- nd(a$dkey[!is.na(a$dewo) & a$dewo > 0])
      r$d_yf <- nd(a$dkey[!is.na(a$yf) & a$yf > 0])
      r$c_vita <- nd(a$country[!is.na(a$vita) & a$vita > 0]); r$c_dewo <- nd(a$country[!is.na(a$dewo) & a$dewo > 0]); r$c_yf <- nd(a$country[!is.na(a$yf) & a$yf > 0])
      r
    })
    # one line per vaccine type (all types shown whatever the selector says)
    adm_by_vacc <- shiny::reactive({
      a <- Af()
      lapply(c(stats::setNames("all", "All vaccines"), stats::setNames(names(SNAP_VACC), unname(SNAP_VACC))), function(v)
        adm_calc(if (is.null(a) || v == "all") a else a[!is.na(a$vt) & a$vt == v, , drop = FALSE]))
    })

    yearly <- shiny::reactive({
      a <- by_vacc(by_ctype(Ac())); m <- Mc(); s <- Sc()
      yrs <- sort(unique(c(a$year, m$year)))
      yrs <- yrs[!is.na(yrs) & yrs >= 2020]
      cv <- vapply(yrs, function(y) { x <- a$cv[!is.na(a$year) & a$year == y & !is.na(a$cv)]; if (length(x)) mean(x >= 0.95) else NA_real_ }, numeric(1))
      ds <- vapply(yrs, function(y) sum(a$doses[!is.na(a$year) & a$year == y], na.rm = TRUE), numeric(1))
      sub_i <- sub_l <- rep(NA_real_, length(yrs))
      if (!is.null(s)) {
        sub_i <- vapply(yrs, function(y) sum(s$submissions[s$source == "IM" & s$year == as.character(y)], na.rm = TRUE), numeric(1))
        sub_l <- vapply(yrs, function(y) sum(s$submissions[s$source == "LQAS" & s$year == as.character(y)], na.rm = TRUE), numeric(1))
      }
      list(years = yrs, cv = cv, doses = ds, sub_i = sub_i, sub_l = sub_l)
    })

    output$range_note <- shiny::renderUI({
      r <- sel_range(); if (is.null(r)) return(NULL)
      lab <- if (!is.na(r[1]) && !is.na(r[2])) paste(format(r[1], "%d %b %Y"), "to", format(r[2], "%d %b %Y"))
             else if (!is.na(r[1])) paste("from", format(r[1], "%d %b %Y")) else paste("up to", format(r[2], "%d %b %Y"))
      shiny::div(class = "snap-note", style = "margin:6px 16px;",
        shiny::HTML(paste0("<b>Date range ", lab, "</b>: LQAS / IM rounds are selected by round start date and campaign delivery by SIA date. ",
                           "ONA submissions, settlements and health facilities are counted by year, so they cover the whole years of the range.")))
    })

    # ---- header ----------------------------------------------------------------------
    output$asof <- shiny::renderUI({
      bits <- character(0)
      if (!is.null(A)) bits <- c(bits, paste0("Admin data to ", format(max(A$date, na.rm = TRUE), "%d %b %Y")))
      if (!is.null(M)) {
        lm <- max(M$date[M$src == "LQAS"], na.rm = TRUE); im <- max(M$date[M$src == "IM"], na.rm = TRUE)
        bits <- c(bits, paste0("LQAS rounds to ", format(lm, "%b %Y")), paste0("IM rounds to ", format(im, "%b %Y")))
      }
      if (!is.null(S)) bits <- c(bits, paste0("ONA counts generated ", substr(max(S$generated_at), 1, 10)))
      shiny::tags$div(class = "snap-asof", paste(bits, collapse = "  |  "))
    })

    # ---- section: independent monitoring ---------------------------------------------
    output$sec_im <- shiny::renderUI({
      r <- im_metrics()
      pend <- !isTRUE(r$has_stats)
      pend_sub <- shiny::tags$span("Run tools/snapshot_stats.py to publish raw ONA counts")
      cap <- function(il, ll) shiny::HTML(sprintf("IM <b>%s</b> &middot; LQAS <b>%s</b>", il, ll))
      z <- function(x) if (is.null(x) || is.na(x) || x == 0) NA_real_ else x   # 0 = not captured, show a dash
      nc <- function(x) if (is.na(z(x))) shiny::tags$span("not recorded for this selection") else NULL
      vacc_rate <- if (!is.null(r$sampled) && r$sampled > 0) r$vacc / r$sampled else NA_real_
      shiny::tagList(
        snap_section("Independent monitoring", "LQAS + IM repositories & ONA"),
        shiny::div(class = "snap-grid",
          if (SNAP_SHOW_ONA) snap_card("ONA submissions", snap_fmt(r$sub), if (pend) pend_sub else cap(snap_fmt(r$sub_i), snap_fmt(r$sub_l)),
                    "cloud-upload-alt", "#0072B2", snap_full(r$sub), pending = pend),
          snap_card("Countries", snap_fmt(r$countries), cap(snap_fmt(r$countries_i), snap_fmt(r$countries_l)),
                    "globe-africa", "#009E73", snap_full(r$countries)),
          snap_card("Provinces", snap_fmt(r$provinces), "unique, LQAS + IM", "map", "#009E73", snap_full(r$provinces)),
          snap_card("Districts", snap_fmt(r$districts), cap(snap_fmt(r$districts_i), snap_fmt(r$districts_l)),
                    "map-marker-alt", "#009E73", snap_full(r$districts)),
          snap_card("Settlements visited", snap_fmt(r$sett),
                    if (pend) pend_sub else cap(snap_fmt(r$sett_i), snap_fmt(r$sett_l)),
                    "home", "#E69F00", snap_full(r$sett), pending = pend),
          snap_card("Health facilities", snap_fmt(z(r$fac)),
                    if (pend) pend_sub else if (is.na(z(r$fac))) nc(r$fac) else cap(snap_fmt(r$fac_i), snap_fmt(r$fac_l)),
                    "clinic-medical", "#E69F00", snap_full(r$fac), pending = pend),
          snap_card("Households visited", snap_fmt(z(r$hh)), if (is.na(z(r$hh))) nc(r$hh) else "IM households", "users", "#CC79A7", snap_full(r$hh)),
          snap_card("Children sampled", snap_fmt(r$sampled), cap(snap_fmt(r$sampled_i), snap_fmt(r$sampled_l)),
                    "child", "#CC79A7", snap_full(r$sampled)),
          snap_card("Children found vaccinated", snap_fmt(r$vacc),
                    shiny::HTML(sprintf("<b>%s</b> of sampled &middot; IM %s &middot; LQAS %s", snap_pct(vacc_rate),
                                        snap_fmt(r$vacc_i), snap_fmt(r$vacc_l))),
                    "syringe", "#CC79A7", snap_full(r$vacc), meter = vacc_rate)
        )
      )
    })

    # ---- section: campaign delivery -------------------------------------------------
    output$sec_admin <- shiny::renderUI({
      r <- adm_metrics()
      if (!length(r)) return(shiny::div(class = "alert alert-warning",
        paste0("No administrative data for this selection (", vacc_label(), ", ", SNAP_CTYPE[[sel_ctype()]], ").")))
      mix <- r$mix; tot <- sum(mix[c("nopv", "bopv", "both")])
      pc <- function(x) if (tot > 0) x / tot else NA_real_
      cols <- c(nopv = "#0072B2", bopv = "#D55E00", both = "#009E73", ipv = "#CC79A7")
      lab <- c(nopv = "nOPV2", bopv = "bOPV", both = "nOPV + bOPV (co-administration)", ipv = "IPV")
      stack <- shiny::div(class = "snap-stack", lapply(c("nopv", "bopv", "both"), function(k)
        shiny::div(class = "snap-seg", style = sprintf("width:%.2f%%;background:%s;--c:%s;", if (tot > 0) 100 * mix[[k]] / tot else 0, cols[[k]], cols[[k]]),
                   title = paste0(lab[[k]], ": ", mix[[k]]))))
      legend <- shiny::div(class = "snap-legend", lapply(names(cols), function(k)
        shiny::div(class = "snap-lrow",
          shiny::span(shiny::span(class = "dot", style = paste0("background:", cols[[k]], ";--c:", cols[[k]], ";")), lab[[k]]),
          shiny::span(class = "n", mix[[k]]), shiny::span(class = "p", snap_pct(pc(mix[[k]]))))))
      ipv_txt <- if (mix[["ipv"]] > 0) paste0("IPV: campaigns where IPV was implemented (", mix[["ipv"]], "). They are also counted in their nOPV2 / bOPV / co-administration group, so the IPV line is not part of the bar. ") else NULL
      other_txt <- if (mix[["mopv"]] + mix[["other"]] > 0) paste0(
        if (mix[["mopv"]] > 0) paste0(mix[["mopv"]], " mOPV2 campaign(s) (2020-2021 responses) not shown in the bar; select mOPV2 above to see them. ") else "",
        if (mix[["other"]] > 0) paste0(mix[["other"]], " campaign(s) of another vaccine not shown.") else "") else NULL
      other_txt <- if (!is.null(ipv_txt) || !is.null(other_txt)) paste0(ipv_txt, other_txt) else NULL
      vl <- vacc_label(); only <- sel_vacc() != "all"
      # table: one line per vaccine type
      bv <- if (SNAP_SHOW_VTABLE) adm_by_vacc() else NULL
      cell <- function(x, f = snap_full) if (is.null(x) || length(x) == 0 || is.na(x)) "\u2014" else f(x)
      trow <- function(nm) { x <- bv[[nm]]
        shiny::tags$tr(class = if (nm == "All vaccines") "tot" else if (only && identical(nm, vl)) "sel",
          shiny::tags$td(nm), shiny::tags$td(cell(x$doses, snap_fmt)), shiny::tags$td(cell(x$children, snap_fmt)),
          shiny::tags$td(cell(x$campaigns)), shiny::tags$td(cell(x$rounds)), shiny::tags$td(cell(x$districts)),
          shiny::tags$td(if (length(x)) snap_pct(x$cv_p) else "\u2014")) }
      vtab <- shiny::div(class = "snap-panel", shiny::tags$h4("Delivery by vaccine type"),
        shiny::tags$table(class = "snap-vtable",
          shiny::tags$thead(shiny::tags$tr(lapply(c("Vaccine type", "Doses", "Children vaccinated", "Campaigns", "Rounds", "Districts reached", "District-rounds >= 95%"), shiny::tags$th))),
          shiny::tags$tbody(lapply(names(bv)[-1], trow), trow("All vaccines"))),
        shiny::div(class = "snap-note", "One vaccine type per administrative record, so doses and districts-rounds add up to the total. Campaign and children counts do not add up: a campaign can use several vaccines, and children are counted per vaccine with the largest-month method. IPV = records whose vaccine label contains IPV (nOPV2_bOPV_IPV); MR records carry no polio doses."))
      shiny::tagList(
        shiny::div(class = "snap-grid snap-grid-6",
          snap_card("Doses administered", snap_fmt(r$doses), if (only) paste0(vl, ", all rounds summed") else "all rounds summed", "syringe", "#0072B2", snap_full(r$doses)),
          snap_card("Children vaccinated", snap_fmt(r$children),
                    "largest monthly total per country, summed", "child", "#0072B2", snap_full(r$children)),
          snap_card("Campaigns implemented", snap_fmt(r$campaigns), paste0(snap_full(r$countries), " countries"),
                    "bullhorn", "#009E73", snap_full(r$campaigns)),
          snap_card("Rounds implemented", snap_fmt(r$rounds), "campaign rounds", "redo-alt", "#009E73", snap_full(r$rounds)),
          snap_card("Districts reached", snap_fmt(r$districts), "unique, any round", "map-marker-alt", "#009E73", snap_full(r$districts)),
          snap_card("District-rounds >= 95% coverage", snap_pct(r$cv_p),
                    shiny::HTML(sprintf("<b>%s</b> of %s with admin coverage", snap_full(r$cv_95), snap_full(r$cv_n))),
                    "bullseye", "#E69F00", meter = r$cv_p)),
        shiny::div(class = "snap-split snap-split-1",
          if (SNAP_SHOW_VTABLE) vtab,
          if (!only) shiny::div(class = "snap-panel", shiny::tags$h4("Campaigns by vaccine (nOPV2 / bOPV / co-administration / IPV)"), stack, legend,
                     if (!is.null(other_txt)) shiny::div(class = "snap-note", other_txt))
        )
      )
    })

    # ---- measles --------------------------------------------------------------------
    output$sec_measles <- shiny::renderUI({
      r <- meas_metrics()
      if (!length(r)) return(shiny::div(class = "alert alert-warning", "No measles activity with the campaigns for this selection."))
      shiny::div(class = "snap-grid snap-grid-6",
        snap_card("Doses administered", snap_fmt(r$doses), "measles vaccine, all rounds summed", "syringe", "#0072B2", snap_full(r$doses)),
        snap_card("Children vaccinated", snap_fmt(r$children), "largest monthly total per country, summed", "child", "#0072B2", snap_full(r$children)),
        snap_card("Campaigns implemented", snap_fmt(r$campaigns), paste0(snap_full(r$countries), " countries"), "bullhorn", "#009E73", snap_full(r$campaigns)),
        snap_card("Rounds implemented", snap_fmt(r$rounds), "campaign rounds", "redo-alt", "#009E73", snap_full(r$rounds)),
        snap_card("Districts reached", snap_fmt(r$districts), "unique, any round", "map-marker-alt", "#009E73", snap_full(r$districts)),
        if (SNAP_SHOW_MEAS_CV) snap_card("District-rounds >= 95% coverage", snap_pct(r$cv_p),
                  shiny::HTML(sprintf("<b>%s</b> of %s with admin coverage", snap_full(r$cv_95), snap_full(r$cv_n))),
                  "bullseye", "#E69F00", meter = r$cv_p))
    })

    # ---- IPV --------------------------------------------------------------------------
    output$sec_ipv <- shiny::renderUI({
      r <- ipv_metrics()
      if (!length(r)) return(shiny::div(class = "alert alert-warning", "No IPV activity with the campaigns for this selection."))
      shiny::div(class = "snap-grid snap-grid-6",
        snap_card("Doses administered", snap_fmt(r$doses), "IPV, all rounds summed", "syringe", "#0072B2", snap_full(r$doses)),
        snap_card("Children vaccinated", snap_fmt(r$children), "largest monthly total per country, summed", "child", "#0072B2", snap_full(r$children)),
        snap_card("Campaigns implemented", snap_fmt(r$campaigns), paste0(snap_full(r$countries), if (r$countries == 1) " country" else " countries"), "bullhorn", "#009E73", snap_full(r$campaigns)),
        snap_card("Rounds implemented", snap_fmt(r$rounds), "campaign rounds", "redo-alt", "#009E73", snap_full(r$rounds)),
        snap_card("Districts reached", snap_fmt(r$districts), "unique, any round", "map-marker-alt", "#009E73", snap_full(r$districts)))
    })

    # ---- other interventions ----------------------------------------------------------
    output$sec_other <- shiny::renderUI({
      r <- oth_metrics()
      if (!length(r)) return(shiny::div(class = "alert alert-warning", "No other intervention with the campaigns for this selection."))
      dd <- function(n, k) paste0(snap_full(n), " districts \u00b7 ", snap_full(k), if (isTRUE(k == 1)) " country" else " countries")
      shiny::div(class = "snap-grid snap-grid-6",
        snap_card("Doses / treatments delivered", snap_fmt(r$doses), "vitamin A + STH + yellow fever", "syringe", "#0072B2", snap_full(r$doses)),
        snap_card("Vitamin A", snap_fmt(r$vita), dd(r$d_vita, r$c_vita), "capsules", "#0072B2", snap_full(r$vita)),
        snap_card("STH", snap_fmt(r$dewo), dd(r$d_dewo, r$c_dewo), "pills", "#0072B2", snap_full(r$dewo)),
        snap_card("Yellow fever", snap_fmt(r$yf), dd(r$d_yf, r$c_yf), "syringe", "#0072B2", snap_full(r$yf)),
        if (SNAP_SHOW_OTH_SUMMARY) snap_card("Campaigns implemented", snap_fmt(r$campaigns),
                  paste0(snap_full(r$rounds), " rounds \u00b7 ", snap_full(r$countries), " countries"), "bullhorn", "#009E73", snap_full(r$campaigns)),
        if (SNAP_SHOW_OTH_SUMMARY) snap_card("Districts reached", snap_fmt(r$districts), "unique, any intervention, any round", "map-marker-alt", "#009E73", snap_full(r$districts)))
    })

    # ---- section: trends ------------------------------------------------------------------
    output$sec_charts <- shiny::renderUI({
      y <- yearly()
      if (!length(y$years)) return(NULL)
      lab <- as.character(y$years)
      shiny::tagList(
        snap_section("Trends by year", "country, vaccine and campaign type filters apply, year filter does not"),
        shiny::div(class = "snap-split",
          shiny::div(class = "snap-panel", shiny::tags$h4("Doses administered (millions)"),
            snap_bars(lab, list(y$doses / 1e6), "#0072B2", fmt = function(v) sprintf("%.0f", v))),
          shiny::div(class = "snap-panel", shiny::tags$h4("District-rounds >= 95% admin coverage"),
            snap_bars(lab, list(y$cv), "#E69F00", fmt = function(v) if (is.na(v)) "" else sprintf("%.0f%%", 100 * v))),
          if (any(!is.na(y$sub_i) & y$sub_i > 0 | !is.na(y$sub_l) & y$sub_l > 0))
            shiny::div(class = "snap-panel", shiny::tags$h4("ONA submissions per year"),
              snap_bars(lab, list(y$sub_i, y$sub_l), c("#CC79A7", "#56B4E9"), names = c("IM", "LQAS")),
              shiny::div(class = "snap-legend inline", style = "margin-top:8px;",
                shiny::div(class = "snap-lrow", shiny::span(shiny::span(class = "dot", style = "background:#CC79A7;--c:#CC79A7;"), "IM")),
                shiny::div(class = "snap-lrow", shiny::span(shiny::span(class = "dot", style = "background:#56B4E9;--c:#56B4E9;"), "LQAS"))))
        )
      )
    })

    output$notes <- shiny::renderUI({
      shiny::div(class = "snap-note",
        shiny::tags$details(
          shiny::tags$summary("How these numbers are defined"),
          shiny::tags$ul(
            shiny::tags$li(shiny::HTML("<b>ONA submissions</b>: raw ONA submissions of all IM and LQAS forms, de-duplicated by submission id, 2020 onwards, test records removed.")),
            shiny::tags$li(shiny::HTML("<b>Settlements visited</b>: IM = unique named settlements per district, plus one per submission where the country form does not record a settlement name; LQAS = clusters (a cluster is the settlement/village sampled).")),
            shiny::tags$li(shiny::HTML("<b>Health facilities</b>: unique facility names recorded on the forms (not every country form captures a facility); IM and LQAS counted separately.")),
            shiny::tags$li(shiny::HTML("<b>Households</b>: IM households visited. <b>Children sampled / vaccinated</b>: LQAS children sampled and found vaccinated plus IM children under five present and finger-marked.")),
            shiny::tags$li(shiny::HTML("<b>Countries, provinces, districts</b>: unique values across the LQAS and IM repositories (names matched ignoring accents and punctuation). Settlements and facilities are counted per source, so a facility monitored by both IM and LQAS is counted in each.")),
            shiny::tags$li(shiny::HTML("<b>Doses administered</b>: total vaccinated in the administrative data, all rounds. <b>Children vaccinated</b>: same method as the Admin Data Overview (largest monthly total per country, summed), which avoids counting a child again in every round.")),
            shiny::tags$li(shiny::HTML("<b>Vaccine type</b>: the selector above the delivery cards filters the administrative records by vaccine (nOPV2, bOPV, co-administration = nOPV2 + bOPV in the same record, IPV, mOPV2); it also applies to the delivery trend charts. The Independent monitoring cards do not depend on it, as the LQAS and IM repositories hold no vaccine field.")),
            shiny::tags$li(shiny::HTML("<b>IPV</b>: IPV doses recorded in the administrative data of the campaigns that included IPV (e.g. nOPV2 + bOPV + IPV); the group counts only the district-rounds where IPV was given, so it is a subset of the polio figures above, not an addition. <b>Measles and other interventions</b>: recorded in the administrative data of the polio campaigns that carried them (integrated campaigns); each group counts only the district-rounds where it was delivered. Measles coverage is doses divided by the measles target population, as for polio. Other interventions = vitamin A, STH (soil-transmitted helminths) and yellow fever (no other intervention has data); IPV is shown under Polio.")),
            shiny::tags$li(shiny::HTML("<b>Campaign type</b>: NID (national) and sNID (subnational) are read from the campaign name; older campaign names carry no type and only appear under All campaigns and Integrated. <b>Integrated</b>: campaigns that delivered measles, vitamin A, STH or yellow fever in at least one district-round together with polio vaccine. The selector applies to all the Campaign delivery groups and to the delivery trend charts.")),
            shiny::tags$li(shiny::HTML("<b>95% coverage</b>: share of district-rounds with administrative coverage of at least 95%.")),
            shiny::tags$li(shiny::HTML("<b>Campaign</b>: unique country + response. A campaign is <i>both</i> when it used nOPV and bOPV (in the same or different rounds).")))))
    })

    # ---- csv ----------------------------------------------------------------------------------
    snapshot_table <- shiny::reactive({
      r <- im_metrics(); a <- adm_metrics(); mt <- meas_metrics(); ip <- ipv_metrics(); ot <- oth_metrics()
      f <- function(sec, metric, val, note = "") data.frame(Section = sec, Metric = metric, Value = val, Note = note, stringsAsFactors = FALSE)
      rg <- sel_range()
      rg_txt <- if (is.null(rg)) "All" else paste(ifelse(is.na(rg[1]), "...", format(rg[1], "%Y-%m-%d")), "to", ifelse(is.na(rg[2]), "...", format(rg[2], "%Y-%m-%d")))
      sel <- paste0("Year: ", if (length(input$year)) paste(input$year, collapse = ",") else "All",
                    " | Date range: ", rg_txt,
                    " | Vaccine type: ", vacc_label(), " | Campaign type: ", SNAP_CTYPE[[sel_ctype()]], " | Block: ", input$block, " | Countries: ", if (length(input$country)) paste(input$country, collapse = ", ") else "All")
      rows <- list(
        f("Selection", "Filters", NA, sel),
        f("Campaign delivery - polio", "Doses administered", a$doses), f("Campaign delivery - polio", "Children vaccinated", a$children, "Admin Data Overview method"),
        f("Campaign delivery - polio", "Campaigns implemented", a$campaigns), f("Campaign delivery - polio", "Rounds implemented", a$rounds),
        f("Campaign delivery - polio", "Districts reached", a$districts),
        f("Campaign delivery - polio", "District-rounds with coverage >= 95% (n)", a$cv_95),
        f("Campaign delivery - polio", "District-rounds with coverage value (n)", a$cv_n),
        f("Campaign delivery - polio", "Share of district-rounds >= 95%", round(100 * a$cv_p, 1), "percent"),
        f("Campaign delivery - polio", "Campaigns - nOPV2", unname(a$mix["nopv"])),
        f("Campaign delivery - polio", "Campaigns - bOPV", unname(a$mix["bopv"])),
        f("Campaign delivery - polio", "Campaigns - nOPV + bOPV (co-administration)", unname(a$mix["both"])),
        f("Campaign delivery - polio", "Campaigns - IPV", unname(a$mix["ipv"])),
        f("Campaign delivery - measles", "Doses administered", mt$doses), f("Campaign delivery - measles", "Children vaccinated", mt$children, "largest monthly total per country, summed"),
        f("Campaign delivery - measles", "Campaigns implemented", mt$campaigns), f("Campaign delivery - measles", "Rounds implemented", mt$rounds),
        f("Campaign delivery - measles", "Districts reached", mt$districts), f("Campaign delivery - measles", "Share of district-rounds >= 95%", round(100 * mt$cv_p, 1), "percent"),
        f("Campaign delivery - IPV", "Doses administered", ip$doses), f("Campaign delivery - IPV", "Children vaccinated", ip$children, "largest monthly total per country, summed"),
        f("Campaign delivery - IPV", "Campaigns implemented", ip$campaigns), f("Campaign delivery - IPV", "Rounds implemented", ip$rounds),
        f("Campaign delivery - IPV", "Districts reached", ip$districts),
        f("Campaign delivery - other interventions", "Doses / treatments delivered", ot$doses, "vitamin A + STH + yellow fever"),
        f("Campaign delivery - other interventions", "Vitamin A", ot$vita), f("Campaign delivery - other interventions", "STH", ot$dewo),
        f("Campaign delivery - other interventions", "Yellow fever", ot$yf),
        f("Campaign delivery - other interventions", "Campaigns implemented", ot$campaigns), f("Campaign delivery - other interventions", "Districts reached", ot$districts),
        f("Independent monitoring", "ONA submissions (IM + LQAS)", r$sub),
        f("Independent monitoring", "ONA submissions - IM", r$sub_i), f("Independent monitoring", "ONA submissions - LQAS", r$sub_l),
        f("Independent monitoring", "Countries", r$countries), f("Independent monitoring", "Provinces", r$provinces),
        f("Independent monitoring", "Districts", r$districts),
        f("Independent monitoring", "Settlements visited", r$sett, "IM: unnamed submissions counted once; LQAS: clusters"),
        f("Independent monitoring", "Health facilities", r$fac), f("Independent monitoring", "Households visited (IM)", r$hh),
        f("Independent monitoring", "Children sampled", r$sampled), f("Independent monitoring", "Children vaccinated", r$vacc))

      do.call(rbind, rows)
    })
    output$dl <- shiny::downloadHandler(
      filename = function() paste0("AFRO_SIA_AtAGlance_", Sys.Date(), ".csv"),
      content = function(file) utils::write.csv(snapshot_table(), file, row.names = FALSE, na = ""))
  })
}
