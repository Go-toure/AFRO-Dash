#!/usr/bin/env Rscript
# =============================================================================
# WHO AFRO | SIA EXECUTIVE REVIEW  -  standalone analysis script
# -----------------------------------------------------------------------------
# What it does
#   Reads the AFRO administrative data (and, when present, the LQAS data) of the
#   AFRO SIA Dashboard and produces a regional review of SIA performance:
#     1. a score for every campaign round  (indicators met / indicators evaluable)
#     2. the latest score of every country, its trend (first vs latest campaign),
#        its performance band and its action segment
#     3. what drives the score (indicators and pillars, previous vs latest quarter)
#     4. data quality as an operational risk (not evaluable campaigns, anomalies)
#     5. a decision table (action, responsible, timeline, evidence)
#   and writes, in one folder:
#     SIA_review_results.xlsx      all tables
#     SIA_review_slides.pptx       12-slide executive review
#     SIA_review_narrative.html    key messages + tables, ready for the dashboard
#     SIA_review_narrative.md      same text in markdown
#     charts/*.png                 the charts
#     SIA_review_results.rds       the results object (for the Shiny app)
#
# How to run (Windows, R 4.1 or newer)
#   Rscript sia_executive_review.R
#   Rscript sia_executive_review.R --from 2026-04-01 --to 2026-09-30
#   Rscript sia_executive_review.R --admin "C:/path/AFRO_admin_data.xlsx" --out "C:/path/folder"
#   or from R / the Shiny app:   source("sia_executive_review.R"); res <- run_sia_review()
#
# Options (all optional)
#   --from / --to     period of the review (default: the last 6 months of the data)
#   --admin / --lqas  data files (.rds or .xlsx / .csv); default: the dashboard's input folder
#   --out             output folder (default: SIA_feedbacks)
#   --title           title shown on the slides
#
# Packages: dplyr tidyr stringr lubridate ggplot2 scales openxlsx officer flextable
#           purrr tibble forcats zip   (readxl only when the admin file is .xlsx)
#
# IMPORTANT - the standards below (CFG) are working defaults. They are written
# at the top of the script and in the README sheet of the workbook so that the
# technical team can confirm or change them in one place. Nothing else in the
# script needs to be edited.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(lubridate)
  library(ggplot2); library(scales); library(purrr); library(tibble); library(forcats)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

# ----------------------------------------------------------------------------- 1. SETTINGS
CFG <- list(
  out_dir        = "C:/Users/TOURE/Documents/SIA_feedbacks",
  dashboard_dir  = "C:/Users/TOURE/Documents/AFRO-SIA_Dashboard",
  extra_dirs     = "C:/Users/TOURE/Documents/Gith_repositories/AFRO-Dash/input",   # other folders searched for the input files (newest file wins)
  scope_status_dirs = "C:/Users/TOURE/Documents/Gith_repositories/refresh_dash_inputs/data",   # scope_.csv (rounds on hold) is searched here
  ops_ledger     = "C:/Users/TOURE/Documents/Gith_repositories/AFRO_admin_operations_center/ops_work/workspace/submissions/ledger.json",   # Operations Center ledger of admin files received (read only, to show when the newest file arrived)
  pending_days   = 60,  # pending admin data: rounds that started within this many days (an older round is listed only when nothing at all was received although an LQAS or IM exists; an older round with nothing in admin, LQAS or IM is listed in sheet Not_conducted_rounds as not conducted)
  nid_min_share  = 1,   # a campaign is a NID when at least this share of the country's provinces took part (1 = all provinces), otherwise an sNID
  admin_file     = NULL,            # NULL = look in <dashboard_dir>/input
  lqas_file      = NULL,
  im_file        = NULL,            # independent-monitoring file of the dashboard (AFRO_IM_data.rds)
  virus_file     = NULL,            # polio virus detections (AFRO_polio_viruses.csv of the dashboard inputs): shown beside the scores, not scored
  virus_window_days = 365, virus_timeline_from = "2023-01-01",          # outbreak country = a circulating vaccine-derived (cVDPV) or wild virus detected in this many days before the latest onset of the file
  lookup_file    = NULL,            # campaign calendar (lookup.xlsx): rounds that are Finished or In Progress; rounds on hold are not in it
  lookup_dirs    = c("C:/Users/TOURE/Documents/Gith_repositories/Posit-LQAS-Workflow/dashboard_input/data", "C:/Users/TOURE/Documents/Gith_repositories/Posit-LQAS-Workflow/data/lookup"),
  scope_file     = NULL,            # districts in scope of each campaign (Scope.rds of the dashboard)
  period_from    = NULL,            # NULL = last `default_months` months of the data
  period_to      = NULL,
  default_months = 6,
  title          = "SIA Performance Analytics: Regional Overview",
  zoom_countries = c("Togo", "Mali", "Nigeria", "Angola", "Guinea", "South Sudan"),   # countries of the LQAS zoom chart
  org            = "WHO AFRO",

  # ---- standards (an indicator is met when its value reaches the standard) ----
  cov_std        = 95,    # % coverage a district / a campaign has to reach
  cov_ceiling    = 120,   # % above which a coverage figure is treated as implausible
  cov_low        = 80,    # % under which a district is counted as low coverage
  share_ge95_std = 90,    # % of districts that must reach the coverage standard
  share_low_max  = 5,     # max % of districts below `cov_low`
  complete_std   = 98,    # % of districts with both target and vaccinated figures
  implaus_max    = 10,    # max % of districts with an implausible figure (working default; coverage > ceiling is frequent, adjust to the technical standard)
  delay_max_days = 14,    # median days between the campaign and its report
  report_min_share = 50,  # % of districts with a report date needed to judge timeliness
  lqas_pass_std  = 80,    # % of LQAS lots (districts) that must pass
  lqas_scope_min = 100,   # % of the districts in scope that must have an LQAS result to count as "LQAS conducted" (target: every district in scope)
  informed_std   = 90,    # % of caregivers informed before the campaign
  noncomp_max    = 2,     # max % of sampled children missed because of refusal
  lqas_grace_days = 30,   # LQAS results are expected within this many days
  min_evaluable  = 3,     # fewer evaluable indicators = campaign not evaluable (N/E)
  full_evidence  = 5,     # evaluable indicators for "full" evidence (fewer = partial)

  # ---- bands, trends, segments ----
  bands          = c(40, 55, 75),   # below 40 | 40-54 | 55-74 | 75 or above
  trend_tol      = 2,               # points of change counted as "no change"
  weak_below     = 45,              # "persistently weak" = below this in both quarters
  change_flag    = 5,               # points of change that count as improving / worsening
  min_districts  = 1,               # every campaign round is scored; raise it to leave small mop-up rounds out

  # ---- decisions ----
  days_validate  = "10 working days",
  days_plan      = "15 working days and before the next SIA round"
)

COL <- list(purple = "#7A5C99", navy = "#14454F", green = "#3D8B6E", gold = "#E3B23C", orange = "#D9622B",
            red = "#B83B5E", grey = "#C9CDC3", lightgrey = "#F1F4EF", text = "#22313A",
            muted = "#66737A", blue = "#2F7F9E", teal = "#2A9D8F")

# ----------------------------------------------------------------------------- 2. INDICATORS
IND <- tribble(
  ~id,    ~pillar,              ~label,                      ~standard_text,
  "COV1", "Coverage",           "IM districts at \u2265 95%", "At least {share_ge95_std}% of the districts monitored by independent monitoring (IM) reach {cov_std}% coverage or more",
  "DQ1",  "Data quality",       "Timely reporting",          "Median report delay of at most {delay_max_days} days",
  "DQ2",  "Data quality",       "Consistent campaign code",  "Campaign code matches the country",
  "LQ1",  "LQAS verification",  "Districts conducted LQAS based on the scope", "{lqas_scope_min}% of the districts in scope have an LQAS result (districts in scope compared with districts in LQAS)",
  "LQ2",  "LQAS verification",  "LQAS accepted",             "At least {lqas_pass_std}% of the LQAS districts pass"
)
IND$standard_text <- map_chr(IND$standard_text, function(s) {
  str_replace_all(s, "\\{(\\w+)\\}", function(m) vapply(str_remove_all(m, "[{}]"), function(k) paste(as.character(CFG[[k]]), collapse = ""), character(1), USE.NAMES = FALSE))   # one value per match, also when stringr hands the whole vector of matches (stringr >= 1.6)
})

# ----------------------------------------------------------------------------- 3. HELPERS
# one spelling per country, whatever the source (admin file, LQAS file, scope file)
canon_country <- function(x) {
  x <- toupper(str_squish(as.character(x))); a <- iconv(x, to = "ASCII//TRANSLIT"); a[is.na(a)] <- x[is.na(a)]
  out <- x
  out[str_detect(a, "^CAMEROUN$|^CAMEROON$")] <- "CAMEROON"
  out[str_detect(a, "CENTRAFRIQUE|^CENTRAL AFRICAN REP|^RCA$")] <- "CENTRAL AFRICAN REPUBLIC"
  out[str_detect(a, "TANZANIA")] <- "TANZANIA"
  out[str_detect(a, "^GUINEA.?BISSAU")] <- "GUINEA BISSAU"
  out[str_detect(a, "^(THE )?REPUBLIC OF (THE )?CONGO$|^CONGO.?BRAZZAVILLE$")] <- "CONGO"
  out
}
nice_country <- function(x) {
  x <- as.character(x)
  out <- str_to_title(x)
  out[str_detect(x, "DEMOCRATIC REPUBLIC")] <- "DRC"
  out[x == "CENTRAL AFRICAN REPUBLIC"] <- "CAR"
  out[str_detect(x, "IVOIRE")] <- "Côte d'Ivoire"
  out[str_detect(x, "^GUINEA.?BISSAU")] <- "Guinea-Bissau"
  out[x == "CONGO"] <- "Congo"
  out[x == "UNITED REPUBLIC OF TANZANIA"] <- "Tanzania"
  out
}
qlabel   <- function(d) paste0("Q", quarter(d), " ", year(d))
qkey     <- function(d) year(d) * 10 + quarter(d)
pct      <- function(x, d = 0) ifelse(is.na(x), "n/a", paste0(formatC(round(x, d), format = "f", digits = d), "%"))
round_num <- function(x) suppressWarnings(as.integer(str_extract(as.character(x), "\\d+")))
# year-month written inside a campaign code (e.g. "TOG-2025-11-01_nOPV" -> "2025-11"), used as a fallback to link LQAS results to a campaign
resp_ym <- function(x) { m <- str_match(as.character(x), "(?<![0-9])(20[0-9]{2})[-_ ]?([0-9]{1,2})"); ifelse(is.na(m[, 2]) | as.integer(m[, 3]) > 12 | as.integer(m[, 3]) < 1, NA_character_, sprintf("%s-%02d", m[, 2], as.integer(m[, 3]))) }
# district name made comparable between the scope file, the LQAS file and the admin file
normd <- function(x) { x <- iconv(as.character(x), to = "ASCII//TRANSLIT"); x <- toupper(x); x <- str_replace_all(x, "\\b(DISTRICT|DS|HEALTH|ZONE|COMMUNE|COUNCIL|CITY|TOWN|MUNICIPALITY|MUNICIPAL)\\b", " "); str_replace_all(x, "[^A-Z0-9]", "") }
norm_resp <- function(x) toupper(str_replace_all(as.character(x), "[^A-Za-z0-9]", ""))
msg <- function(...) cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")

parse_args <- function(args) {
  out <- list(); i <- 1
  while (i <= length(args)) {
    if (str_starts(args[i], "--")) {
      key <- str_remove(args[i], "^--")
      if (i < length(args) && !str_starts(args[i + 1], "--")) { out[[key]] <- args[i + 1]; i <- i + 2 }
      else { out[[key]] <- TRUE; i <- i + 1 }
    } else i <- i + 1
  }
  out
}

read_any <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "rds") return(readRDS(path))
  if (ext %in% c("xlsx", "xlsm", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("Install the 'readxl' package to read ", path)
    return(readxl::read_excel(path, guess_max = 50000))
  }
  if (ext == "csv") return(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE))
  stop("Unsupported file type: ", path)
}

# the newest existing file among the candidate folders / names
find_input <- function(explicit, names, dirs) {
  if (!is.null(explicit) && nzchar(explicit)) { if (file.exists(explicit)) return(explicit) else stop("File not found: ", explicit) }
  cand <- unlist(lapply(dirs, function(d) file.path(d, names)))
  cand <- cand[file.exists(cand)]
  if (!length(cand)) return(NA_character_)
  cand[which.max(file.mtime(cand))]
}

as_date_safe <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  suppressWarnings(as.Date(x))
}

# ----------------------------------------------------------------------------- 4. DATA
load_admin <- function(path) {
  a <- as_tibble(read_any(path))
  need <- c("Country", "Province", "District", "Response", "Round_Add", "SIA_date", "PopPolio", "TotalNbrVaccPolio")
  miss <- setdiff(need, names(a))
  if (length(miss)) stop("The admin file lacks the column(s): ", paste(miss, collapse = ", "))
  for (c in c("Admin_3", "Vaccine_type", "Date_Report", "AFRO_block")) if (!c %in% names(a)) a[[c]] <- NA
  # when a country reported the vaccinated children by age group but left the total (TotalNbrVaccPolio) empty, the total is rebuilt from the age groups
  # (0 doses + 1 or more doses, 0-59 months): the same rule the reported totals follow in 86% of the records that have both
  ag0 <- if ("Total_Nbr_0doseVaccPolio_0_59M" %in% names(a)) suppressWarnings(as.numeric(a[["Total_Nbr_0doseVaccPolio_0_59M"]])) else rep(NA_real_, nrow(a))
  ag1 <- if ("Total_Nbr_1dose_Plus_vaccPolio_0_59M" %in% names(a)) suppressWarnings(as.numeric(a[["Total_Nbr_1dose_Plus_vaccPolio_0_59M"]])) else rep(NA_real_, nrow(a))
  agt <- ifelse(is.na(ag0) & is.na(ag1), NA_real_, ifelse(is.na(ag0), 0, ag0) + ifelse(is.na(ag1), 0, ag1))
  tv <- suppressWarnings(as.numeric(a[["TotalNbrVaccPolio"]]))
  fill <- is.na(tv) & !is.na(agt)
  if (any(fill)) {
    msg(sprintf("Total vaccinated (TotalNbrVaccPolio) empty but age-group counts present: %d records, total rebuilt from the age groups (%s)", sum(fill),
                paste(names(sort(table(canon_country(a$Country[fill])), decreasing = TRUE)), collapse = ", ")))
    tv[fill] <- agt[fill]; a[["TotalNbrVaccPolio"]] <- tv
  }
  a %>% transmute(
    Country = canon_country(Country), Province = as.character(Province), District = as.character(District),
    Admin_3 = as.character(Admin_3), Response = str_squish(as.character(Response)),
    Round_Add = str_squish(as.character(Round_Add)), Vaccine_type = as.character(Vaccine_type),
    SIA_date = as_date_safe(SIA_date), Date_Report = as_date_safe(Date_Report),
    PopPolio = suppressWarnings(as.numeric(PopPolio)), Vacc = suppressWarnings(as.numeric(TotalNbrVaccPolio)),
    AFRO_block = as.character(AFRO_block),
    geo = { g <- names(a)[match("geo_code", tolower(names(a)))]; if (is.na(g)) rep(NA_character_, nrow(a)) else as.character(a[[g]]) })
}

load_lqas <- function(path) {
  if (is.na(path)) return(NULL)
  x <- as_tibble(read_any(path))
  g <- function(...) { w <- c(...); n <- names(x)[match(tolower(w), tolower(names(x)), nomatch = 0)]; n <- n[nzchar(n)]; if (length(n)) x[[n[1]]] else rep(NA, nrow(x)) }
  num <- function(v) suppressWarnings(as.numeric(v))
  out <- tibble(
    lq_country = canon_country(g("country")), province = as.character(g("province")), district = as.character(g("district")),
    Response = str_squish(as.character(g("response", "Response"))), Round_Add = str_squish(as.character(g("roundNumber"))),
    lqas_date = as_date_safe(g("lqas_end_date", "end_date", "lqas_start_date")),
    sampled = num(g("total_sampled")), vaccinated = num(g("total_vaccinated")),
    status = str_to_lower(as.character(g("status"))),
    noncomp = coalesce(num(g("r_non_compliance")), num(g("r_Non_Compliance"))),
    inf_n = num(g("care_giver_informed_sia")),
    inf_pct = coalesce(num(g("prct_care_giver_informed_SIA")), num(g("percent_care_Giver_Informed_SIA"))))
  # caregivers informed: count / children sampled when the count was recorded; otherwise the percentage column, where a bare 0 means "not recorded"
  out$informed <- ifelse(!is.na(out$inf_n) & !is.na(out$sampled) & out$sampled > 0, pmin(100, 100 * out$inf_n / out$sampled), ifelse(!is.na(out$inf_pct) & out$inf_pct > 0, out$inf_pct, NA_real_))
  out <- out %>% filter(!is.na(Response), !is.na(status)) %>%
    distinct(lq_country, province, district, Response, Round_Add, lqas_date, sampled, vaccinated, .keep_all = TRUE) %>%
    mutate(pass = status %in% c("pass", "passed"), key = paste(norm_resp(Response), round_num(Round_Add), sep = "|"),
           ym = resp_ym(Response), key2 = ifelse(is.na(ym), NA_character_, paste0("~", ym, "|", round_num(Round_Add))), .id = row_number())
  out
}

load_scope <- function(path) {
  if (is.na(path)) return(NULL)
  x <- as_tibble(read_any(path))
  need <- c("country", "district", "response")
  if (length(setdiff(need, names(x)))) { msg("Scope file lacks column(s):", paste(setdiff(need, names(x)), collapse = ", ")); return(NULL) }
  rn <- if ("roundNumber" %in% names(x)) x$roundNumber else NA
  tibble(sc_country = canon_country(x$country), sc_resp = norm_resp(x$response), sc_round = round_num(rn),
         sc_ym = resp_ym(x$response), dn = normd(x$district), sc_geo = { g <- names(x)[match("geo_code", tolower(names(x)))]; if (is.na(g)) rep(NA_character_, nrow(x)) else as.character(x[[g]]) },
         sc_campaign = as.character(x$response), sc_roundlab = as.character(rn), sc_province = as.character(if ("province" %in% names(x)) x$province else NA), sc_district = as.character(x$district),
         sc_start = if ("round_start_date" %in% names(x)) as_date_safe(x$round_start_date) else as.Date(NA)) %>% filter(!is.na(dn), dn != "") %>% distinct()
}

# status of every round in the scope of the pipeline (scope_.csv of the scope repository, richer than Scope.rds): on hold, test campaigns
load_scope_status <- function(path) {
  if (is.na(path)) return(NULL)
  # scope_.csv (refresh_dash_inputs) or Scope.rds of the dashboard (same columns): the deployed app has only the second
  x <- if (grepl("\\.rds$", path, ignore.case = TRUE)) { y <- as.data.frame(readRDS(path), stringsAsFactors = FALSE); y[] <- lapply(y, as.character); y }
       else utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character", encoding = "UTF-8")
  names(x) <- sub("^\ufeff|^\u00EF\u00BB\u00BF", "", names(x))
  need <- c("country", "response", "roundNumber", "round_on_hold", "campaign_on_hold")
  if (length(setdiff(need, names(x)))) { msg("Scope status file lacks column(s):", paste(setdiff(need, names(x)), collapse = ", ")); return(NULL) }
  flag <- function(v) toupper(as.character(v)) %in% c("TRUE", "T", "1")
  test <- if ("is_test" %in% names(x)) flag(x$is_test) else rep(FALSE, nrow(x))
  tibble(sc_country = canon_country(x$country), sc_resp = norm_resp(x$response), sc_round = round_num(x$roundNumber), round_hold = flag(x$round_on_hold), camp_hold = flag(x$campaign_on_hold), is_test = test) %>%
    group_by(sc_country, sc_resp, sc_round) %>% summarise(round_hold = any(round_hold), camp_hold = any(camp_hold), is_test = any(is_test), .groups = "drop") %>%
    mutate(on_hold = round_hold | camp_hold, why = ifelse(round_hold, "round on hold", ifelse(camp_hold, "campaign on hold", ifelse(is_test, "test campaign", ""))))
}

# independent monitoring (IM) records of the dashboard: one row per district and IM round
load_im <- function(path) {
  if (is.na(path)) return(NULL)
  x <- as_tibble(read_any(path)); names(x) <- tolower(names(x))
  need <- c("country", "district", "response", "u5_present", "u5_fm")
  if (length(setdiff(need, names(x)))) { msg("IM file lacks column(s):", paste(setdiff(need, names(x)), collapse = ", ")); return(NULL) }
  g <- function(n) if (n %in% names(x)) suppressWarnings(as.numeric(x[[n]])) else rep(NA_real_, nrow(x))
  dcol <- intersect(c("round_start_date", "start_date_im_end", "start_date"), names(x))[1]
  tibble(country = canon_country(x$country), province = as.character(x$province %||% NA), district = as.character(x$district), response = as.character(x$response),
         round = as.character(x$roundnumber %||% NA), date = as_date_safe(x[[dcol]]), im_date = as_date_safe(if ("start_date_im_end" %in% names(x)) x[["start_date_im_end"]] else x[[dcol]]), present = g("u5_present"), vaccinated = g("u5_fm"),
         missed = ifelse(is.na(g("missed_child")), pmax(g("u5_present") - g("u5_fm"), 0), g("missed_child")),
         hh = g("number_of_hh_visited"), informed = g("care_giver_informed_sia"))
}

# campaign calendar of the pipeline (lookup.xlsx): one row per campaign round with its status; rounds on hold, postponed or cancelled are left out
load_lookup <- function(path) {
  if (is.na(path)) return(NULL)
  x <- as_tibble(read_any(path)); names(x) <- str_squish(names(x))
  need <- c("Country", "OBR Name", "Round Number", "Round Start Date")
  if (length(setdiff(need, names(x)))) { msg("Lookup file lacks column(s):", paste(setdiff(need, names(x)), collapse = ", ")); return(NULL) }
  st <- if ("Round Status" %in% names(x)) as.character(x[["Round Status"]]) else rep("Finished", nrow(x))
  tibble(country = canon_country(x$Country), response = as.character(x[["OBR Name"]]), rn = round_num(x[["Round Number"]]),
         date = as_date_safe(x[["Round Start Date"]]), status = st) %>%
    filter(!is.na(date), !str_detect(tolower(coalesce(status, "")), "hold|postpone|cancel|suspend")) %>% distinct(country, response, rn, .keep_all = TRUE)
}

# A report date that falls BEFORE the campaign is a "date error". The commonest cause is a wrong year typed in the report date
# (e.g. 30 June 2025 for a campaign of 7 May 2026). The campaign calendar (lookup.xlsx) is used to confirm the campaign date:
# only when the calendar lists a round of the same country and round number starting within `tol` days of the campaign date is the
# report date moved to the first same day and month that is not earlier than the campaign (at most `max_gap` days later).
# Every change is listed (attribute "fixes", sheet Report_date_fixes); report dates the calendar cannot confirm are left as they are.
fix_report_dates <- function(adm, lookup, tol = 21, max_gap = 200) {
  if (is.null(lookup) || !nrow(lookup) || !all(c("SIA_date", "Date_Report") %in% names(adm))) return(adm)
  bad <- which(!is.na(adm$SIA_date) & !is.na(adm$Date_Report) & adm$Date_Report < adm$SIA_date)
  if (!length(bad)) return(adm)
  cand <- adm$Date_Report[bad]
  for (k in 1:3) { nx <- cand %m+% years(1); cand <- as.Date(ifelse(cand < adm$SIA_date[bad], nx, cand), origin = "1970-01-01") }
  ok_gap <- !is.na(cand) & cand >= adm$SIA_date[bad] & as.numeric(cand - adm$SIA_date[bad]) <= max_gap
  rn <- round_num(adm$Round_Add[bad])
  lk_date <- map2_dbl(adm$Country[bad], seq_along(bad), function(ctry, i) {
    z <- lookup[lookup$country == ctry & lookup$rn %in% rn[i], , drop = FALSE]
    if (!nrow(z)) return(NA_real_)
    d <- abs(as.numeric(z$date - adm$SIA_date[bad[i]])); if (min(d) <= tol) as.numeric(z$date[which.min(d)]) else NA_real_
  })
  fix <- ok_gap & !is.na(lk_date)
  if (!any(fix)) return(adm)
  idx <- bad[fix]
  fixes <- tibble(Country = adm$Country[idx], Response = adm$Response[idx], Round = adm$Round_Add[idx], sia_date = adm$SIA_date[idx],
                  calendar_date = as.Date(lk_date[fix], origin = "1970-01-01"), report_before = adm$Date_Report[idx], report_after = as.Date(cand[fix], origin = "1970-01-01")) %>%
    group_by(Country, Response, Round, sia_date, calendar_date, report_before, report_after) %>% summarise(records = n(), .groups = "drop")
  adm$Date_Report[idx] <- as.Date(cand[fix], origin = "1970-01-01")
  attr(adm, "fixes") <- fixes
  adm
}

# ----------------------------------------------------------------------------- 5. ANALYSIS
sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
max_na <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
min_date <- function(x) { x <- x[!is.na(x)]; if (length(x)) min(x) else as.Date(NA) }
max_date <- function(x) { x <- x[!is.na(x)]; if (length(x)) max(x) else as.Date(NA) }

band_of <- function(s, b = CFG$bands) {
  lv <- c(sprintf("Below %d%%", b[1]), sprintf("%d–%d%%", b[1], b[2] - 1), sprintf("%d–%d%%", b[2], b[3] - 1), sprintf("%d%% or above", b[3]))
  factor(ifelse(is.na(s), NA, ifelse(s < b[1], lv[1], ifelse(s < b[2], lv[2], ifelse(s < b[3], lv[3], lv[4])))), levels = lv)
}
risk_of <- function(band) {
  r <- c("Very high", "High", "Moderate", "Low")[as.integer(band)]
  factor(r, levels = c("Very high", "High", "Moderate", "Low"))
}
band_colour <- function(band) c(COL$red, COL$orange, COL$gold, COL$green)[as.integer(band)]

# the usual country of every campaign-code prefix (ANG, MLW, DRC ...) over the whole file
prefix_table <- function(adm) {
  adm %>% filter(!is.na(Response)) %>%
    mutate(prefix = str_to_upper(str_extract(Response, "^[A-Za-z]+"))) %>%
    filter(!is.na(prefix)) %>% count(prefix, Country, name = "n") %>%
    group_by(prefix) %>% mutate(total = sum(n)) %>% slice_max(n, n = 1, with_ties = FALSE) %>% ungroup() %>%
    transmute(prefix, usual_country = Country, usual_share = n / total, prefix_rows = total)
}

build_units <- function(adm, from, to) {
  w <- adm %>% filter(!is.na(SIA_date), SIA_date >= from, SIA_date <= to, !is.na(Response), Response != "") %>%
    mutate(Round_Add = ifelse(is.na(Round_Add) | Round_Add == "", "Rnd?", Round_Add))
  u <- w %>% group_by(Country, Response, Round_Add, Province, District, Admin_3) %>%
    summarise(pop = max_na(PopPolio), vac = max_na(Vacc), sia_date = min_date(SIA_date), report = max_date(Date_Report),
              vaccine = paste(sort(unique(na.omit(Vaccine_type))), collapse = " + "), .groups = "drop") %>%
    group_by(Country, Response, Round_Add, Province, District) %>%
    summarise(pop = sum_na(pop), vac = sum_na(vac), sia_date = min_date(sia_date), report = max_date(report),
              vaccine = paste(sort(unique(vaccine[vaccine != ""])), collapse = " + "), .groups = "drop") %>%
    mutate(
      missing    = is.na(pop) | pop <= 0 | is.na(vac),
      cv         = ifelse(!missing, 100 * vac / pop, NA_real_),
      implausible = (!is.na(cv) & cv > CFG$cov_ceiling) | (!is.na(pop) & pop <= 0 & !is.na(vac) & vac > 0),
      low        = !is.na(cv) & cv < CFG$cov_low,
      ok95       = !is.na(cv) & cv >= CFG$cov_std,
      dn         = normd(District),
      delay      = as.numeric(report - sia_date),
      key        = paste(Country, Response, Round_Add, sep = "|"))
  u
}

# Several records of one district, round and vaccine with DIFFERENT populations and no Admin_3 are counted as one (the largest) by build_units, because without
# Admin_3 they cannot be told from copies. When a country reports by sub-district site and the Admin_3 column was lost on the way (8 Dec 2026: Madagascar Round 2,
# 2,957 sites, Admin_3 empty in the .rds), the round is undercounted: say it, with the size of what is left out.
warn_collapsed_sites <- function(adm, from, to) {
  x <- suppressWarnings(adm %>% filter(!is.na(SIA_date), SIA_date >= from, SIA_date <= to, !is.na(Response), Response != "", is.na(Admin_3), !is.na(PopPolio), PopPolio > 0) %>%
    group_by(Country, Response, Round_Add, Province, District, Vaccine_type) %>%
    summarise(n = n(), dp = n_distinct(PopPolio), kept = max(PopPolio), all_pop = sum(PopPolio), .groups = "drop") %>% filter(n > 1, dp > 1))
  if (!nrow(x)) return(invisible(NULL))
  r <- x %>% group_by(Country, Response, Round_Add) %>% summarise(districts = n(), records = sum(n), counted = sum(kept), would_be = sum(all_pop), .groups = "drop") %>% arrange(desc(would_be - counted))
  msg(sprintf("CHECK: %d round(s) have districts with several records of different populations and no Admin_3; only the largest record of each district is counted (e.g. %s). If these are separate sites, the Admin_3 column was lost in the input file: the target and the vaccinated figures of these rounds are too low.",
              nrow(r), paste(sprintf("%s %s %s: %d districts, %s records, target counted %s instead of %s", r$Country[seq_len(min(3, nrow(r)))], r$Response[seq_len(min(3, nrow(r)))], r$Round_Add[seq_len(min(3, nrow(r)))], r$districts[seq_len(min(3, nrow(r)))], format(r$records[seq_len(min(3, nrow(r)))], big.mark = ","), format(round(r$counted[seq_len(min(3, nrow(r)))]), big.mark = ","), format(round(r$would_be[seq_len(min(3, nrow(r)))]), big.mark = ",")), collapse = "; ")))
  invisible(r)
}

score_campaigns <- function(units, lqas, prefixes, lqas_max, scope = NULL, im = NULL) {
  camp <- units %>% group_by(key, Country, Response, Round_Add) %>%
    summarise(
      n_districts = n(), date = median(sia_date, na.rm = TRUE), first_date = min_date(sia_date), vaccine = paste(sort(unique(vaccine[vaccine != ""])), collapse = " + "),
      pop_total = sum(pop[!missing], na.rm = TRUE), vac_total = sum(vac[!missing], na.rm = TRUE), vac_all = sum_na(vac),
      n_missing = sum(missing), n_implausible = sum(implausible), n_low = sum(low), n_ok95 = sum(ok95),
      n_valid = sum(!missing), report_share = 100 * mean(!is.na(report)), med_delay = suppressWarnings(median(delay, na.rm = TRUE)),
      n_report_before = sum(!is.na(delay) & delay < 0), .groups = "drop") %>%
    mutate(med_delay = ifelse(is.finite(med_delay), med_delay, NA_real_),
           cov_total = ifelse(pop_total > 0 & n_valid > 0, 100 * vac_total / pop_total, NA_real_),
           share_ge95 = ifelse(n_valid > 0, 100 * n_ok95 / n_valid, NA_real_),
           share_low = ifelse(n_valid > 0, 100 * n_low / n_valid, NA_real_),
           complete = 100 * (n_districts - n_missing) / n_districts,
           implaus = 100 * n_implausible / n_districts,
           prefix = str_to_upper(str_extract(Response, "^[A-Za-z]+"))) %>%
    left_join(prefixes, by = "prefix") %>%
    mutate(code_ok = ifelse(is.na(usual_country) | prefix_rows < 20, NA, usual_country == Country),
           small = n_districts < CFG$min_districts)

  sumlq <- function(d, keycol) d %>% filter(!is.na(.data[[keycol]])) %>% group_by(key = .data[[keycol]]) %>% summarise(
      lq_lots = n(), lq_pass = 100 * mean(pass), lq_informed = suppressWarnings(mean(informed, na.rm = TRUE)),
      lq_noncomp = ifelse(sum(sampled, na.rm = TRUE) > 0 & any(!is.na(noncomp)), 100 * sum(noncomp, na.rm = TRUE) / sum(sampled[!is.na(noncomp)], na.rm = TRUE), NA_real_),
      lq_last = max_date(lqas_date), .groups = "drop") %>%
      mutate(lq_informed = ifelse(is.finite(lq_informed), lq_informed, NA_real_))
  byc <- if (isTRUE(getOption("sia_lqas_by_country"))) paste0(toupper(str_squish(camp$Country)), "#") else ""
  camp <- camp %>% mutate(lkey = paste0(byc, norm_resp(Response), "|", round_num(Round_Add)), lkey2 = ifelse(is.na(resp_ym(Response)), NA_character_, paste0("~", byc, resp_ym(Response), "|", round_num(Round_Add))))
  lq_cols <- c("lq_lots", "lq_pass", "lq_informed", "lq_noncomp", "lq_last")
  if (!is.null(lqas) && nrow(lqas)) {
    # 1st pass: same campaign code and round; 2nd pass (only for campaigns still without LQAS): same country, same year-month in the code, same round
    camp <- left_join(camp, sumlq(lqas, "key"), by = c("lkey" = "key"))
    fb <- sumlq(lqas, "key2"); miss <- is.na(camp$lq_lots) & !is.na(camp$lkey2) & camp$lkey2 %in% fb$key
    if (any(miss)) {
      m <- fb[match(camp$lkey2[miss], fb$key), lq_cols]
      for (cn in lq_cols) camp[[cn]][miss] <- m[[cn]]
      camp$lkey[miss] <- camp$lkey2[miss]
    }
  } else camp <- mutate(camp, lq_lots = NA_integer_, lq_pass = NA_real_, lq_informed = NA_real_, lq_noncomp = NA_real_, lq_last = as.Date(NA))
  # an LQAS result that ended before the campaign started cannot belong to it (the same campaign code is often reused)
  bad_lq <- !is.na(camp$lq_last) & camp$lq_last < camp$date - 14
  if (any(bad_lq)) { camp$lq_lots[bad_lq] <- NA; camp$lq_pass[bad_lq] <- NA; camp$lq_informed[bad_lq] <- NA; camp$lq_noncomp[bad_lq] <- NA; camp$lq_last[bad_lq] <- as.Date(NA); camp$lkey[bad_lq] <- NA_character_ }
  # 3rd pass (campaigns still without LQAS): the LQAS of the same country that falls in the campaign window, either with the same round number
  # (campaign code spelled differently) or with the same campaign code (round numbered differently). Never takes a group already linked to another campaign.
  if (!is.null(lqas) && nrow(lqas)) {
    claimed <- unique(na.omit(camp$lkey[!is.na(camp$lq_lots)]))
    gq <- lqas %>% filter(!is.na(lqas_date)) %>% mutate(ctry = toupper(str_squish(lq_country)), rn = round_num(Round_Add), rs = norm_resp(Response)) %>%
      group_by(ctry, key, rn, rs) %>% summarise(n = n(), first = min(lqas_date), last = max(lqas_date), .groups = "drop") %>% filter(!key %in% claimed)
    for (i in which(is.na(camp$lq_lots))) {
      cc <- gq %>% filter(ctry == toupper(str_squish(camp$Country[i])), first >= camp$date[i] - 14, first <= camp$date[i] + 90, last <= camp$date[i] + 120,
                          rn %in% round_num(camp$Round_Add[i]) | rs == norm_resp(camp$Response[i])) %>%
        mutate(pref = rn %in% round_num(camp$Round_Add[i])) %>% arrange(desc(pref), desc(n))
      if (!nrow(cc)) next
      m <- sumlq(lqas %>% filter(key == cc$key[1], !is.na(lqas_date), lqas_date >= camp$date[i] - 14), "key")
      if (!nrow(m)) next
      for (cn in lq_cols) camp[[cn]][i] <- m[[cn]][1]
      camp$lkey[i] <- cc$key[1]
      gq <- gq %>% filter(key != cc$key[1])
    }
  }
  # LQ1 : districts in scope compared with districts in LQAS
  rn_ <- round_num(camp$Round_Add); ym_ <- resp_ym(camp$Response)
  ld <- NULL
  if (!is.null(lqas) && nrow(lqas)) ld <- bind_rows(lqas %>% transmute(key = key, dn = normd(district)), lqas %>% filter(!is.na(key2)) %>% transmute(key = key2, dn = normd(district))) %>% filter(!is.na(dn), dn != "") %>% distinct()
  ldl <- if (!is.null(ld)) split(ld$dn, ld$key) else list()
  # names as written (the matching below compares spellings, not the normalised keys)
  lab_sc <- if (!is.null(scope)) tapply(scope$sc_district, scope$dn, function(v) v[1]) else NULL
  lab_lq <- if (!is.null(lqas) && nrow(lqas)) tapply(as.character(lqas$district), normd(lqas$district), function(v) v[1]) else NULL
  sc_info <- lapply(seq_len(nrow(camp)), function(i) {
    ctry <- toupper(str_squish(camp$Country[i])); rs <- norm_resp(camp$Response[i]); d <- NULL; src <- NA_character_
    if (!is.null(scope)) {
      d <- scope$dn[scope$sc_country == ctry & scope$sc_resp == rs & scope$sc_round %in% rn_[i]]; src <- "scope"
      if (!length(d)) d <- scope$dn[scope$sc_resp == rs & scope$sc_round %in% rn_[i]]
      if (!length(d) && !is.na(ym_[i])) { d <- scope$dn[scope$sc_country == ctry & scope$sc_ym %in% ym_[i] & scope$sc_round %in% rn_[i]] }
    }
    if (!length(d)) { d <- units$dn[units$key == camp$key[i]]; src <- "admin" }
    d <- unique(d[!is.na(d) & d != ""])
    got <- if (!is.na(camp$lkey[i])) ldl[[camp$lkey[i]]] else NULL
    c(n = length(d), hit = length(intersect(d, got)) + fuzzy_name_hits(d, got, lab_sc, lab_lq), src = src)
  })
  camp$lq_scope_n <- as.integer(map_chr(sc_info, "n")); camp$lq_scope_hit <- as.integer(map_chr(sc_info, "hit")); camp$scope_src <- map_chr(sc_info, "src")
  camp$lq_scope_pct <- ifelse(camp$lq_scope_n > 0, 100 * camp$lq_scope_hit / camp$lq_scope_n, NA_real_)
  # LQAS of the country dated around the campaign that could not be linked to it (e.g. placeholder campaign name): LQ1 stays N/E
  camp$lq_unlinked <- FALSE
  if (!is.null(lqas) && nrow(lqas)) {
    used <- unique(na.omit(c(camp$lkey)))
    ul <- lqas %>% filter(!(key %in% used), !(coalesce(key2, "") %in% used), !is.na(lqas_date))
    camp$lq_unlinked <- map_lgl(seq_len(nrow(camp)), function(i) any(toupper(str_squish(ul$lq_country)) == toupper(str_squish(camp$Country[i])) & ul$lqas_date >= camp$date[i] - 7 & ul$lqas_date <= camp$date[i] + 75, na.rm = TRUE))
  }
  camp$lq_expected <- !is.na(lqas_max) & (camp$date + CFG$lqas_grace_days <= lqas_max)

  # COV1 comes from the independent monitoring (IM) data: share of the monitored districts whose IM coverage (finger-marked / present) reaches the coverage standard.
  # Link 1: same country + campaign code + round. Link 2 (campaigns still without IM): IM of the same country and round dated around the campaign, from a campaign code not already linked.
  camp$im_n <- NA_integer_; camp$im_n95 <- NA_integer_; camp$im_share95 <- NA_real_; camp$im_src <- NA_character_; camp$im_grp <- NA_character_
  if (!is.null(im) && nrow(im)) {
    imx <- im %>% mutate(ctry = toupper(str_squish(country)), rs = norm_resp(response), rn = round_num(round)) %>% filter(is.finite(present), present > 0)
    imx$rid <- seq_len(nrow(imx)); imx$dnm <- normd(imx$district)
    cc <- toupper(str_squish(camp$Country)); crs <- norm_resp(camp$Response); crn <- round_num(camp$Round_Add)
    pick <- vector("list", nrow(camp))
    for (i in seq_len(nrow(camp))) { z <- imx %>% filter(ctry == cc[i], rs == crs[i], rn == crn[i]); if (nrow(z)) pick[[i]] <- list(z = z, src = "campaign code") }
    claimed <- imx %>% semi_join(tibble(ctry = cc, rs = crs, rn = crn)[map_lgl(pick, ~ !is.null(.x)), ], by = c("ctry", "rs", "rn")) %>% distinct(ctry, rs, rn)
    for (i in which(map_lgl(pick, is.null))) {
      # the IM end process is carried out after the campaign, like the LQAS: use the date of the IM end process
      z <- imx %>% filter(ctry == cc[i], rn == crn[i], !is.na(im_date), im_date >= camp$date[i] - 7, im_date <= camp$date[i] + 75) %>% anti_join(claimed, by = c("ctry", "rs", "rn"))
      if (nrow(z)) pick[[i]] <- list(z = z, src = "country, round and date")
    }
    # Link 3 (campaigns still without IM): the closest IM group of the same country dated around the campaign, whatever its campaign code or round number
    # (generic names such as SNID / NID / OBR, another round numbering). Never takes a group already linked; flagged "verify" in sheet Data_completeness.
    used <- tibble(ctry = character(), rs = character(), rn = integer())
    for (p in pick[!map_lgl(pick, is.null)]) used <- bind_rows(used, p$z %>% distinct(ctry, rs, rn))
    todo <- which(map_lgl(pick, is.null)); todo <- todo[order(camp$date[todo])]
    for (i in todo) {
      z <- imx %>% filter(ctry == cc[i], !is.na(im_date), im_date >= camp$date[i] - 21, im_date <= camp$date[i] + 75) %>% anti_join(used, by = c("ctry", "rs", "rn"))
      if (!nrow(z)) next
      g <- z %>% group_by(rs, rn) %>% summarise(n = n_distinct(district), dd = abs(as.numeric(median(im_date) - camp$date[i])), .groups = "drop")
      g <- g %>% filter(n >= min(3, max(g$n)), n >= 0.3 * max(g$n)) %>% arrange(dd, desc(n))
      if (!nrow(g)) next
      zz <- z %>% filter(rs == g$rs[1], rn == g$rn[1])
      pick[[i]] <- list(z = zz, src = "country and date only (code and round differ): verify")
      used <- bind_rows(used, zz %>% distinct(ctry, rs, rn))
    }
    # Link 4 (administrative data helps): a campaign that still has no IM although it has administrative data. When the programme filed its IM under another code or
    # round (e.g. a June round filed under an older campaign code, whole group then given to the previous round), the records of groups not claimed by any
    # campaign code are given, record by record, to the latest campaign whose administrative districts include the record's district and which started on or
    # before the IM date (IM date up to 75 days after the campaign date). The records are taken from the group-level links above (never from a campaign code link).
    adk <- units %>% transmute(key, dn) %>% filter(!is.na(dn), dn != "") %>% distinct()
    needy <- which(map_lgl(pick, is.null)); needy <- needy[order(camp$date[needy], decreasing = TRUE)]
    taken <- integer(0)
    for (i in needy) {
      dset <- adk$dn[adk$key == camp$key[i]]
      z <- imx %>% anti_join(claimed, by = c("ctry", "rs", "rn")) %>% filter(ctry == cc[i], !is.na(im_date), im_date >= camp$first_date[i], im_date <= camp$date[i] + 75, dnm %in% dset, !(rid %in% taken))
      if (!nrow(z) || n_distinct(z$dnm) < min(3, length(dset))) next
      pick[[i]] <- list(z = z, src = "district and date (administrative data)"); taken <- c(taken, z$rid)
    }
    if (length(taken)) for (j in seq_along(pick)) if (!is.null(pick[[j]]) && pick[[j]]$src != "district and date (administrative data)" && pick[[j]]$src != "campaign code") {
      pick[[j]]$z <- pick[[j]]$z %>% filter(!(rid %in% taken)); if (!nrow(pick[[j]]$z)) pick[j] <- list(NULL)
    }
    for (i in seq_len(nrow(camp))) if (!is.null(pick[[i]])) {
      dd <- pick[[i]]$z %>% group_by(district) %>% summarise(cv = sum(vaccinated, na.rm = TRUE) / sum(present, na.rm = TRUE), .groups = "drop")
      camp$im_n[i] <- nrow(dd); camp$im_n95[i] <- sum(dd$cv >= CFG$cov_std / 100, na.rm = TRUE); camp$im_share95[i] <- 100 * camp$im_n95[i] / camp$im_n[i]; camp$im_src[i] <- pick[[i]]$src; camp$im_grp[i] <- paste(camp$Country[i] |> toupper() |> str_squish(), pick[[i]]$z$rs[1], pick[[i]]$z$rn[1])
    }
    camp$im_src[is.na(camp$im_src)] <- "no IM result found"
  } else { camp$im_share95 <- camp$share_ge95; camp$im_src <- "administrative data (no IM file)" }

  yn <- function(ok, na) ifelse(na, "N/E", ifelse(ok, "Yes", "No"))
  res <- camp %>% transmute(
    key,
    # the data are produced by the programme itself: a missing record means the step was not done, so it counts as "not met".
    # Only an LQAS that cannot yet be due (campaign too recent for the LQAS data) stays N/E.
    COV1 = ifelse(!is.na(im_share95) & im_share95 >= CFG$share_ge95_std, "Yes", "No"),
    DQ1  = ifelse(!is.na(med_delay) & med_delay >= 0 & med_delay <= CFG$delay_max_days, "Yes", "No"),
    DQ2  = ifelse(!(code_ok %in% FALSE), "Yes", "No"),
    LQ1  = case_when(!is.na(lq_scope_pct) & lq_scope_pct >= CFG$lqas_scope_min ~ "Yes", is.na(lq_lots) & !lq_expected ~ "N/E", TRUE ~ "No"),
    LQ2  = case_when(!is.na(lq_pass) ~ ifelse(lq_pass >= CFG$lqas_pass_std, "Yes", "No"), !lq_expected ~ "N/E", TRUE ~ "No"))
  vals <- camp %>% transmute(key, COV1 = im_share95, DQ1 = med_delay, DQ2 = as.numeric(code_ok), LQ1 = lq_scope_pct, LQ2 = lq_pass)
  long <- res %>% pivot_longer(-key, names_to = "id", values_to = "result") %>%
    left_join(vals %>% pivot_longer(-key, names_to = "id", values_to = "value"), by = c("key", "id")) %>%
    left_join(IND, by = "id")
  sc <- long %>% group_by(key) %>% summarise(n_yes = sum(result == "Yes"), n_no = sum(result == "No"), n_ne = sum(result == "N/E"), .groups = "drop") %>%
    mutate(n_eval = n_yes + n_no, score_raw = ifelse(n_eval > 0, 100 * n_yes / n_eval, NA_real_))
  camp <- camp %>% left_join(sc, by = "key") %>%
    mutate(evaluable = !small & n_eval >= CFG$min_evaluable,
           score = ifelse(evaluable, round(score_raw), NA_real_),
           status = ifelse(small, "Not scored (small round)", ifelse(evaluable, "Evaluable", "N/E")),
           evidence = ifelse(!evaluable, NA, ifelse(n_eval >= CFG$full_evidence, "Full", ifelse(n_eval >= CFG$min_evaluable + 1, "Partial", "Limited"))),
           period = qlabel(date), period_key = qkey(date), month = format(date, "%b %Y"),
           country = nice_country(Country)) %>%
    arrange(Country, date)
  long <- long %>% left_join(camp %>% select(key, country, Response, Round_Add, date, period, period_key, evaluable, small, vac_all), by = "key")
  list(camp = camp, long = long)
}

country_table <- function(camp, long) {
  sc <- camp %>% filter(!small)
  out <- sc %>% group_by(Country, country) %>% group_modify(function(d, k) {
    d <- arrange(d, date); e <- filter(d, evaluable)
    last_any <- d[nrow(d), ]
    if (!nrow(e)) return(tibble(n_campaigns = nrow(d), n_eval = 0L, first_score = NA_real_, latest_score = NA_real_, latest_response = last_any$Response,
      latest_round = last_any$Round_Add, latest_date = last_any$date, first_date = NA, latest_is_last = FALSE, latest_evidence = NA_character_, latest_lqmiss = isTRUE(last_any$lq_unlinked) & is.na(last_any$lq_lots),
      failed = ""))
    l <- e[nrow(e), ]; f <- e[1, ]
    fl <- long %>% filter(key == l$key, result == "No") %>% pull(label)
    tibble(n_campaigns = nrow(d), n_eval = nrow(e), first_score = f$score, latest_score = l$score, latest_response = l$Response,
           latest_round = l$Round_Add, latest_date = l$date, first_date = f$date, latest_is_last = identical(l$key, last_any$key),
           latest_evidence = l$evidence, latest_lqmiss = isTRUE(l$lq_unlinked) & is.na(l$lq_lots), failed = paste(fl, collapse = "; "))
  }) %>% ungroup()
  out <- out %>% mutate(
    change = ifelse(n_eval >= 2, latest_score - first_score, NA_real_),
    trend = case_when(n_eval == 0 ~ "No evaluable campaign", n_eval == 1 ~ "Single evaluable campaign",
                      change > CFG$trend_tol ~ "Improving", change < -CFG$trend_tol ~ "Declining", TRUE ~ "No change"),
    band = band_of(latest_score), risk = risk_of(band),
    segment = case_when(n_eval == 0 ~ "Validate data first",
                        latest_score < CFG$bands[1] | (latest_score < CFG$bands[2] & trend == "Declining") ~ "Intensive support",
                        latest_score < CFG$bands[2] ~ "Active watch",
                        latest_score < CFG$bands[3] ~ "Focused fixes", TRUE ~ "Sustain gains"),
    needs_validation = n_eval == 0 | !latest_is_last | latest_evidence %in% "Limited" | latest_lqmiss %in% TRUE)
  out
}

period_tables <- function(camp, long) {
  pk <- camp %>% filter(evaluable) %>% distinct(period, period_key) %>% arrange(period_key)
  keep <- tail(pk, 2)
  ev <- long %>% filter(evaluable, period %in% keep$period)
  ind <- ev %>% filter(result != "N/E") %>% group_by(id, pillar, label, period, period_key) %>%
    summarise(n = n(), met = sum(result == "Yes"), rate = 100 * met / n, .groups = "drop")
  pil <- ev %>% filter(result != "N/E") %>% group_by(pillar, period, period_key) %>%
    summarise(n = n(), met = sum(result == "Yes"), rate = 100 * met / n, .groups = "drop")
  list(periods = keep, ind = ind, pillar = pil)
}
# LQAS passed, by quarter of the LQAS date: all campaigns and a zoom on selected countries.
# The two quarters shown are the last two quarters of the review window. Every LQAS lot of the file dated in those
# quarters is counted, whether or not the campaign code can be linked to the administrative file.
lqas_tables <- function(lqas, camp, zoom, from, to, lookup = NULL) {
  qs <- unique(floor_date(seq(as.Date(from), as.Date(to), by = "day"), "quarter"))
  qs <- tail(qs, 2)
  per <- tibble(qstart = qs, period = qlabel(qs), period_key = qkey(qs))
  periods <- per$period
  lots <- tibble(country = character(), Response = character(), Round_Add = character(), period = character(), period_key = numeric(), pass = logical(), lqas_date = as.Date(character()))
  if (!is.null(lqas) && nrow(lqas)) {
    lots <- lqas %>% filter(!is.na(lqas_date), lqas_date >= min(qs), lqas_date < max(qs) %m+% months(3)) %>%
      mutate(country = nice_country(toupper(str_squish(lq_country))), period = qlabel(lqas_date), period_key = qkey(lqas_date)) %>% filter(period %in% periods)
  }
  cam <- lots %>% group_by(country, Response, Round_Add, period, period_key) %>% summarise(lots = n(), passed = sum(pass), first = min(lqas_date), last = max(lqas_date), .groups = "drop") %>%
    mutate(rate = 100 * passed / lots, accepted = rate >= CFG$lqas_pass_std)
  all <- lots %>% group_by(period, period_key) %>% summarise(lots = n(), passed = sum(pass), rate = 100 * passed / lots, .groups = "drop") %>%
    left_join(cam %>% group_by(period) %>% summarise(campaigns = n(), accepted = sum(accepted), accepted_rate = 100 * accepted / campaigns), by = "period")
  all <- per %>% select(period, period_key) %>% left_join(all %>% select(-period_key), by = "period") %>%
    mutate(across(c(lots, passed, campaigns, accepted), ~ ifelse(is.na(.x), 0L, as.integer(.x)))) %>% arrange(period_key)
  # number of campaigns = campaign rounds of the calendar (lookup file, on-hold rounds excluded) that started in the quarter
  all$campaigns_lqas <- NA_integer_
  all$countries <- as.integer(NA)
  ctry_lots <- lots %>% group_by(period) %>% summarise(n_ct = n_distinct(country), .groups = "drop")
  all$countries <- ctry_lots$n_ct[match(all$period, ctry_lots$period)]; all$countries[is.na(all$countries)] <- 0L
  if (!is.null(lookup) && nrow(lookup)) {
    byc <- isTRUE(getOption("sia_lqas_by_country"))
    lk <- lookup %>% mutate(key = paste0(if (byc) paste0(toupper(str_squish(country)), "#") else "", norm_resp(response), "|", rn))
    have <- if (!is.null(lqas) && nrow(lqas)) unique(lqas$key) else character()
    for (i in seq_len(nrow(per))) {
      z <- lk %>% filter(date >= per$qstart[i], date < per$qstart[i] %m+% months(3))
      all$campaigns[all$period == per$period[i]] <- nrow(z); all$campaigns_lqas[all$period == per$period[i]] <- sum(z$key %in% have)
      all$countries[all$period == per$period[i]] <- n_distinct(z$country)
    }
  }
  zm <- lots %>% filter(country %in% zoom) %>% group_by(country, period, period_key) %>%
    summarise(lots = n(), passed = sum(pass), rate = 100 * passed / lots, campaigns = n_distinct(paste(Response, Round_Add)), .groups = "drop") %>% arrange(country, period_key)
  if (!nrow(lots)) message("  ! The LQAS file has no result dated in ", paste(periods, collapse = " / "), " - the LQAS slides will say so. Provide a more recent LQAS file with --lqas.")
  else for (z in setdiff(zoom, zm$country)) message("  ! No LQAS result for ", z, " in ", paste(periods, collapse = " / "))
  list(all = all, zoom = zm, periods = periods, by_campaign = cam %>% arrange(country, period_key, Response, Round_Add))
}

ch_lqas_all <- function(lt) {
  d <- lt$all; if (!length(lt$periods)) return(NULL)
  d <- d %>% mutate(period = factor(period, levels = lt$periods), none = lots == 0)
  long <- tibble(period = d$period, rate = ifelse(d$none, 0, d$rate), none = d$none,
                 lab = ifelse(d$none, "no LQAS result", sprintf("%d%%", round(d$rate))))
  cols <- setNames(c(COL$grey, COL$navy)[seq_along(lt$periods) + (2 - length(lt$periods))], lt$periods)
  ggplot(long, aes(period, rate, fill = period)) + geom_col(width = 0.62) +
    geom_text(aes(label = lab, colour = none), vjust = -0.3, size = 5, fontface = "bold", lineheight = 0.95) +
    scale_colour_manual(values = c(`FALSE` = COL$text, `TRUE` = COL$muted), guide = "none") +
    scale_fill_manual(values = cols, guide = "none") +
    scale_y_continuous(limits = c(0, 118), breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
    labs(title = "Proportion of LQAS districts passed, all campaign rounds") + theme_sia() +
    theme(strip.text = element_text(face = "bold", colour = COL$navy), panel.grid.major.y = element_line(colour = "#E9EEEA"), panel.grid.major.x = element_blank())
}

ch_lqas_zoom <- function(lt, zoom) {
  d <- lt$zoom; if (!length(lt$periods)) return(NULL)
  grid <- expand.grid(country = zoom, period = lt$periods, stringsAsFactors = FALSE) %>% as_tibble() %>% left_join(d, by = c("country", "period"))
  grid <- grid %>% mutate(period = factor(period, levels = lt$periods), country = factor(country, levels = zoom),
                          lab = ifelse(is.na(rate), "no\nLQAS", sprintf("%d%%\nn=%d", round(rate), lots)), y = ifelse(is.na(rate), 0, rate))
  cols <- setNames(c(COL$grey, COL$navy)[seq_along(lt$periods) + (2 - length(lt$periods))], lt$periods)
  ggplot(grid, aes(country, y, fill = period, group = period)) + geom_col(position = position_dodge2(width = 0.8), width = 0.75) +
    geom_text(aes(label = lab, colour = is.na(rate), group = period), position = position_dodge2(width = 0.8), vjust = -0.3, size = 3.2, lineheight = 0.95, show.legend = FALSE) +
    scale_colour_manual(values = c(`FALSE` = COL$text, `TRUE` = COL$muted)) + scale_fill_manual(values = cols) +
    scale_y_continuous(limits = c(0, 122), breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
    labs(title = "Proportion of LQAS districts passed, selected countries (n = districts tested)") + theme_sia() +
    theme(panel.grid.major.y = element_line(colour = "#E9EEEA"), panel.grid.major.x = element_blank())
}

# ----------------------------------------------------------------------------- 6. CHARTS
theme_sia <- function(base = 12) {
  theme_minimal(base_size = base, base_family = "sans") +
    theme(plot.title = element_text(face = "bold", colour = COL$navy, size = base + 1, hjust = 0, family = "serif"),
          plot.subtitle = element_text(colour = COL$muted, hjust = 0.5),
          plot.caption = element_text(colour = COL$muted, size = base - 3, hjust = 0),
          axis.text = element_text(colour = COL$text), axis.title = element_blank(),
          panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
          panel.grid.major.x = element_line(colour = "#E9EEEA"), legend.position = "top",
          legend.title = element_blank(), plot.margin = margin(8, 14, 8, 8))
}
band_fill <- function(b) setNames(c(COL$red, COL$orange, COL$gold, COL$green), levels(b))

ch_ranking <- function(ct, ttl) {
  d <- ct %>% filter(!is.na(latest_score)) %>% mutate(country = fct_reorder(country, latest_score))
  ggplot(d, aes(latest_score, country, fill = band)) + geom_col(width = 0.72) +
    geom_text(aes(label = paste0(latest_score, "%")), hjust = -0.15, fontface = "bold", colour = COL$text, size = 3.6) +
    scale_fill_manual(values = band_fill(d$band), guide = "none") +
    scale_x_continuous(limits = c(0, 108), breaks = seq(0, 100, 20), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
    labs(title = ttl) + theme_sia()
}

ch_trend <- function(ct) {
  d <- ct %>% filter(!is.na(change)) %>% mutate(country = fct_reorder(country, change), dir = change >= 0)
  if (!nrow(d)) return(NULL)
  lim <- max(abs(d$change), 10) * 1.2
  ggplot(d, aes(change, country, fill = dir)) + geom_col(width = 0.72) +
    geom_text(aes(label = sprintf("%+d", as.integer(change)), hjust = ifelse(dir, -0.2, 1.2)), fontface = "bold", colour = COL$text, size = 3.6) +
    geom_vline(xintercept = 0, colour = "#9AA5A3") +
    scale_fill_manual(values = c(`TRUE` = COL$green, `FALSE` = COL$red), guide = "none") +
    scale_x_continuous(limits = c(-lim, lim)) +
    labs(title = "Score change between first and latest evaluable campaign (points)") + theme_sia()
}

ch_pillar <- function(pt) {
  if (is.null(pt) || !nrow(pt$ind)) return(NULL)
  lv <- pt$periods$period
  d <- pt$ind %>% mutate(period = factor(period, levels = lv),
                         label = factor(label, levels = rev(unique(IND$label[IND$label %in% label]))))
  cols <- setNames(c(COL$grey, COL$navy)[seq_len(length(lv)) + (2 - length(lv))], lv)
  ggplot(d, aes(rate, label, fill = period)) +
    geom_col(position = position_dodge2(reverse = TRUE, width = 0.8), width = 0.75) +
    geom_text(aes(label = paste0(round(rate), "%")), position = position_dodge2(reverse = TRUE, width = 0.8), hjust = -0.15, size = 3.2, colour = COL$text) +
    scale_fill_manual(values = cols, breaks = lv) +
    scale_x_continuous(limits = c(0, 112), breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
    labs(title = "Campaigns reaching each standard (% of those assessable)") + theme_sia(11)
}

ch_heat <- function(ct, long) {
  keys <- ct %>% filter(!is.na(latest_score)) %>% transmute(country, key = paste(Country, latest_response, latest_round, sep = "|"), latest_score)
  d <- long %>% inner_join(keys, by = c("key", "country"))
  # DQ2 is binary: it gets a panel only when at least one country fails it
  keep <- IND$id[IND$id != "DQ2" | any(d$id == "DQ2" & d$result == "No")]
  d <- d %>% filter(id %in% keep)
  thr <- tibble(id = c("COV1", "DQ1", "LQ1", "LQ2", "DQ2"), thr = c(CFG$share_ge95_std, CFG$delay_max_days, CFG$lqas_scope_min, CFG$lqas_pass_std, 1))
  ord <- intersect(c("LQ1", "COV1", "LQ2", "DQ1", "DQ2"), keep)   # panel order requested by the supervisor
  cap <- 60
  # countries listed in decreasing order of "LQAS conducted" (highest at the top); those without a value at the bottom
  lq <- d %>% filter(id == "LQ1") %>% distinct(country, value)
  allc <- unique(as.character(d$country))
  corder <- c(setdiff(allc, lq$country[!is.na(lq$value)]), as.character(lq$country[order(lq$value)][!is.na(lq$value[order(lq$value)])]))
  tgt <- function(id, t) ifelse(id == "DQ1", sprintf("median days, target \u2264 %g", t), ifelse(id == "DQ2", "1 = code matches country", ifelse(id == "LQ1", sprintf("%%, target = %g", t), sprintf("%%, target \u2265 %g", t))))
  wl <- function(s) stringr::str_wrap(s, 26)
  lvl <- paste0(wl(IND$label[match(ord, IND$id)]), "\n", tgt(ord, thr$thr[match(ord, thr$id)]))
  d <- d %>% left_join(thr, by = "id") %>% mutate(
    label = factor(paste0(wl(label), "\n", tgt(id, thr)), levels = unique(lvl)),
    country = factor(country, levels = corder), xv = ifelse(id == "DQ1", pmin(pmax(value, 0), cap), value),
    cls = factor(result, levels = c("Yes", "No", "N/E")),
    lab = ifelse(id == "DQ1", ifelse(value < 0, "date error", ifelse(value > cap, sprintf("> %d d", cap), sprintf("%.0f d", value))), ifelse(id == "DQ2", "", sprintf("%.0f%%", value))))
  have <- d %>% filter(result != "N/E", !is.na(value))
  ne <- d %>% filter(result == "N/E" | is.na(value))
  pad <- d %>% filter(id == "DQ1") %>% slice(1) %>% mutate(xv = cap * 1.05)   # extra room on the right of the reporting panel so "> 60 d" is not cut
  ggplot() +
    geom_segment(data = have, aes(x = 0, xend = xv, y = country, yend = country), colour = "#D3D8D2", linewidth = 0.9) +
    geom_vline(data = d %>% distinct(label, thr), aes(xintercept = thr), colour = COL$navy, linetype = "dashed", linewidth = 0.6) +
    geom_point(data = have, aes(xv, country, colour = cls), size = 3.6) +
    geom_text(data = have, aes(xv, country, label = lab), hjust = -0.35, size = 4.2, colour = COL$text) +
    geom_text(data = ne, aes(x = 0, y = country, label = ifelse(result == "N/E", "N/E", "no data")), hjust = -0.2, size = 3.8, colour = "#9AA5A3", fontface = "italic") +
    geom_blank(data = pad, aes(xv, country)) +
    facet_wrap(~label, nrow = 1, scales = "free_x") +
    scale_colour_manual(values = c(Yes = COL$green, No = COL$red, `N/E` = "#D3D8D2"), breaks = c("Yes", "No"), labels = c("Standard met", "Standard missed")) +
    scale_x_continuous(expand = expansion(mult = c(0.01, 0.34)), breaks = function(l) if (l[2] > 100) c(0, 25, 50, 75, 100) else pretty(c(0, cap), 4)) +
    labs(title = "Where each country stands on every standard, latest assessable campaign (dashed line = target)") +
    theme_sia(10) + theme(strip.text = element_text(size = 10.5, face = "bold", colour = COL$navy, lineheight = 0.95), legend.text = element_text(size = 10.5), axis.text.x = element_text(size = 9), axis.text.y = element_text(size = 12, colour = COL$text),
                          panel.grid.major.y = element_line(colour = "#EEF2EE"), panel.grid.major.x = element_line(colour = "#EEF2EE"), panel.spacing.x = grid::unit(0.9, "lines"))
}

# Support groups at a glance: one row per country, grouped by support group, one coloured cell per standard (why a country is in its group)

# ---- standard-by-standard view BY ROUND: one row per round of each country's latest assessable campaign, plus the children vaccinated (admin data)
fmt_n <- function(v) ifelse(is.na(v), "", ifelse(v >= 1e6, sprintf("%.1f M", v / 1e6), ifelse(v >= 1e3, sprintf("%.0f K", v / 1e3), sprintf("%.0f", v))))
round_label <- function(r) sub("^(?i)rnd\\s*", "Rnd ", as.character(r), perl = TRUE)

heat_rounds_data <- function(ct, long) {
  lat <- ct %>% filter(!is.na(latest_score)) %>% distinct(country, latest_response)
  long %>% filter(evaluable, !small) %>%
    inner_join(lat, by = c("country", "Response" = "latest_response")) %>%
    mutate(row = paste0(country, " · ", round_label(Round_Add)))
}

heat_rounds_table <- function(ct, long) {
  d <- heat_rounds_data(ct, long)
  if (!nrow(d)) return(tibble())
  base <- d %>% distinct(key, country, Response, Round_Add, date, vac_all)
  w <- d %>% select(key, id, value, result) %>%
    pivot_wider(names_from = id, values_from = c(value, result), names_glue = "{id}_{.value}")
  base %>% left_join(w, by = "key") %>% arrange(country, date) %>%
    transmute(Country = country, Campaign = Response, Round = Round_Add, Date = date,
              `Children vaccinated (admin data)` = vac_all,
              `Districts conducted LQAS based on the scope %` = round(LQ1_value, 1), `LQAS conducted: result` = LQ1_result,
              `IM districts at 95% or more, %` = round(COV1_value, 1), `IM districts: result` = COV1_result,
              `LQAS accepted %` = round(LQ2_value, 1), `LQAS accepted: result` = LQ2_result,
              `Median days to report` = DQ1_value, `Timely reporting: result` = DQ1_result)
}

ch_heat_rounds <- function(ct, long, countries = NULL) {
  d0 <- heat_rounds_data(ct, long)
  if (!nrow(d0)) return(NULL)
  keep <- IND$id[IND$id != "DQ2" | any(d0$id == "DQ2" & d0$result == "No")]   # DQ2 gets a panel only when at least one country fails it
  lq <- d0 %>% filter(id == "LQ1") %>% group_by(country) %>% slice_max(date, n = 1, with_ties = FALSE) %>% ungroup()
  allc <- unique(as.character(d0$country))
  # countries in decreasing order of "LQAS conducted" of their latest round (highest at the top); those without a value at the bottom
  corder <- c(setdiff(allc, lq$country[!is.na(lq$value)]), as.character(lq$country[order(lq$value)][!is.na(lq$value[order(lq$value)])]))
  if (!is.null(countries)) corder <- intersect(corder, countries)
  d <- d0 %>% filter(country %in% corder, id %in% keep)
  # inside a country the first round is on top, the latest round at the bottom
  rows <- d %>% distinct(country, row, date) %>% mutate(country = factor(country, levels = corder)) %>% arrange(country, desc(date))
  thr <- tibble(id = c("COV1", "DQ1", "LQ1", "LQ2", "DQ2"), thr = c(CFG$share_ge95_std, CFG$delay_max_days, CFG$lqas_scope_min, CFG$lqas_pass_std, 1))
  ord <- intersect(c("LQ1", "COV1", "LQ2", "DQ1", "DQ2"), keep)
  cap <- 60
  tgt <- function(id, t) ifelse(id == "DQ1", sprintf("median days, target ≤ %g", t), ifelse(id == "DQ2", "1 = code matches country", ifelse(id == "LQ1", sprintf("%%, target = %g", t), sprintf("%%, target ≥ %g", t))))
  wl <- function(s) stringr::str_wrap(s, 22)
  VAC_LABEL <- "Children vaccinated\nadmin data, no target"
  lvl <- c(paste0(wl(IND$label[match(ord, IND$id)]), "\n", tgt(ord, thr$thr[match(ord, thr$id)])), VAC_LABEL)
  d <- d %>% left_join(thr, by = "id") %>% mutate(
    label = factor(paste0(wl(label), "\n", tgt(id, thr)), levels = lvl),
    rowf = factor(row, levels = rows$row), xv = ifelse(id == "DQ1", pmin(pmax(value, 0), cap), value),
    cls = factor(result, levels = c("Yes", "No", "N/E")),
    lab = ifelse(id == "DQ1", ifelse(value < 0, "date error", ifelse(value > cap, sprintf("> %d d", cap), sprintf("%.0f d", value))), ifelse(id == "DQ2", "", sprintf("%.0f%%", value))))
  have <- d %>% filter(result != "N/E", !is.na(value))
  ne <- d %>% filter(result == "N/E" | is.na(value))
  pad <- d %>% filter(id == "DQ1") %>% slice(1) %>% mutate(xv = cap * 1.15)   # room on the right so "> 60 d" is not cut
  vmax <- suppressWarnings(max(d0$vac_all[d0$country %in% corder], na.rm = TRUE)); if (!is.finite(vmax) || vmax <= 0) vmax <- 1
  vac <- d0 %>% filter(country %in% corder) %>% distinct(key, row, vac_all) %>%
    mutate(rowf = factor(row, levels = rows$row), xv = ifelse(is.na(vac_all), NA_real_, vac_all / vmax), lab = fmt_n(vac_all),
           label = factor(VAC_LABEL, levels = lvl))
  # the children-vaccinated panel is drawn on a 0-1 scale (share of the largest round); its axis is written back in numbers
  brk <- function(l) if (l[2] < 2) c(0, 0.5, 1) else if (l[2] > 100) c(0, 25, 50, 75, 100) else pretty(c(0, cap), 4)
  lab_ax <- function(b) if (all(is.na(b))) b else if (max(b, na.rm = TRUE) <= 1) fmt_n(b * vmax) else format(b)
  p <- ggplot() +
    geom_segment(data = have, aes(x = 0, xend = xv, y = rowf, yend = rowf), colour = "#D3D8D2", linewidth = 0.9) +
    geom_vline(data = d %>% distinct(label, thr) %>% filter(!is.na(thr)), aes(xintercept = thr), colour = COL$navy, linetype = "dashed", linewidth = 0.6) +
    geom_col(data = vac %>% filter(!is.na(xv)), aes(xv, rowf), orientation = "y", width = 0.5, fill = "#9DB9BE") +
    geom_text(data = vac %>% filter(!is.na(xv)), aes(xv, rowf, label = lab), hjust = -0.2, size = 4, colour = COL$text) +
    geom_text(data = vac %>% filter(is.na(xv)), aes(x = 0, y = rowf, label = "no data"), hjust = -0.2, size = 3.6, colour = "#9AA5A3", fontface = "italic") +
    geom_point(data = have, aes(xv, rowf, colour = cls), size = 3.2) +
    geom_text(data = have, aes(xv, rowf, label = lab), hjust = -0.35, size = 3.9, colour = COL$text) +
    geom_text(data = ne, aes(x = 0, y = rowf, label = ifelse(result == "N/E", "N/E", "no data")), hjust = -0.2, size = 3.6, colour = "#9AA5A3", fontface = "italic") +
    geom_blank(data = pad, aes(xv, rowf)) +
    facet_wrap(~label, nrow = 1, scales = "free_x", drop = FALSE) +
    scale_colour_manual(values = c(Yes = COL$green, No = COL$red, `N/E` = "#D3D8D2"), breaks = c("Yes", "No"), labels = c("Standard met", "Standard missed")) +
    scale_x_continuous(expand = expansion(mult = c(0.01, 0.34)), breaks = brk, labels = lab_ax) +
    labs(title = "Where each country stands on every standard, by campaign round (latest assessable campaign; dashed line = target)", x = NULL, y = NULL) +
    theme_sia(10) + theme(strip.text = element_text(size = 10, face = "bold", colour = COL$navy, lineheight = 0.95), legend.text = element_text(size = 10.5), axis.text.x = element_text(size = 8.5), axis.text.y = element_text(size = 10.5, colour = COL$text),
                          panel.grid.major.y = element_line(colour = "#EEF2EE"), panel.grid.major.x = element_line(colour = "#EEF2EE"), panel.spacing.x = grid::unit(0.9, "lines"))
  attr(p, "n_rows") <- nrow(rows)
  attr(p, "countries") <- corder
  attr(p, "row_order") <- rev(as.character(rows$row))   # top to bottom, as in the picture
  attr(p, "keep") <- keep
  p
}

# The same picture as a table for Excel: same rows in the same order, one coloured cell per standard (green = met, red = missed), the children vaccinated with a bar
# ---- Summary of the SIAs in the region: one row per country, Round 1-5 side by side (same rounds as Chart_by_round): target population, children vaccinated, IM districts at 95% or more, LQAS accepted
# ---- NID or sNID from the geography, not from the campaign code: a campaign is nation-wide (NID) when every province of the country (provinces shapefile) took part,
# sub-national (sNID) when only some did. A province took part when its name appears in the campaign's admin records, or when one of the campaign's districts lies in it
# (admin Province is not always a province: sometimes a health region or a district, so the districts shapefile is used as well).
geo_norm <- function(x) {
  x <- iconv(as.character(x), to = "ASCII//TRANSLIT"); x[is.na(x)] <- ""; x <- toupper(x)
  x <- str_replace_all(x, "\\b(DISTRICT|DS|HEALTH|ZONE|COMMUNE|COUNCIL|CITY|TOWN|MUNICIPALITY|MUNICIPAL|PROVINCE|REGION|COUNTY)\\b", "")
  str_replace_all(x, "[^A-Z0-9]", "")
}
geo_country <- function(x) { x <- canon_country(x); x <- iconv(x, to = "ASCII//TRANSLIT"); x[is.na(x)] <- ""; str_replace_all(toupper(x), "[^A-Z]", "") }
geo_read <- function(path) {
  if (is.na(path) || !file.exists(path)) return(NULL)
  x <- readRDS(path); col <- attr(x, "sf_column") %||% "geometry"
  as.data.frame(unclass(x)[setdiff(names(x), col)], stringsAsFactors = FALSE)
}
campaign_geography <- function(units, prov_path, dist_path, min_share = 1) {
  P <- geo_read(prov_path); if (is.null(P)) stop("provinces shapefile not found (africa_provinces_simplified.rds)")
  D <- geo_read(dist_path)
  P <- P %>% transmute(cc = geo_country(ADM0_NAME), prov = as.character(ADM1_NAME), p = geo_norm(ADM1_NAME)) %>% distinct()
  if (!is.null(D)) D <- D %>% transmute(cc = geo_country(ADM0_NAME), p = geo_norm(ADM1_NAME), d = geo_norm(ADM2_NAME)) %>% distinct()
  u <- units %>% transmute(key, Country, cc = geo_country(Country), p = geo_norm(Province), d = geo_norm(District))
  rows <- lapply(split(u, u$key), function(x) {
    cc <- x$cc[1]; Pc <- P %>% filter(cc == !!cc)
    out <- tibble(key = x$key[1], provinces_total = nrow(Pc), provinces_took_part = NA_integer_, share = NA_real_, districts_in_data = n_distinct(x$d), districts_matched = NA_integer_, provinces_not_covered = "", geo_type = "")
    if (!nrow(Pc)) return(out)
    byP <- intersect(unique(x$p[nzchar(x$p)]), Pc$p)
    dm <- character(0); byD <- character(0)
    if (!is.null(D)) { Dc <- D %>% filter(cc == !!cc); dm <- intersect(unique(x$d[nzchar(x$d)]), Dc$d); byD <- intersect(unique(Dc$p[Dc$d %in% dm]), Pc$p) }
    part <- union(byP, byD)
    verified <- (length(byP) / max(1, n_distinct(x$p[nzchar(x$p)])) >= 0.5) || (length(dm) / max(1, n_distinct(x$d[nzchar(x$d)])) >= 0.5)
    out$provinces_took_part <- length(part); out$share <- length(part) / nrow(Pc); out$districts_matched <- length(dm)
    out$provinces_not_covered <- paste(sort(Pc$prov[!Pc$p %in% part]), collapse = "; ")
    out$geo_type <- if (!verified) "" else if (out$share >= min_share) "NID" else "sNID"
    out
  })
  bind_rows(rows)
}
# ---- Data completeness: for every campaign round, what was found for the target, the vaccinated children, the IM and the LQAS, how it was linked, and the data that exist in the source
# files for the same country and dates but were not linked (a different campaign code or round number). Meant to catch a "no data" that is not really missing.
data_completeness <- function(camp, lqas, im) {
  byc <- isTRUE(getOption("sia_lqas_by_country"))
  rows <- camp %>% filter(!small)
  imx <- if (!is.null(im) && nrow(im)) im %>% mutate(ctry = toupper(str_squish(country)), rn = round_num(round)) %>% filter(is.finite(present), present > 0, !is.na(im_date)) else NULL
  lqx <- if (!is.null(lqas) && nrow(lqas)) lqas %>% filter(!is.na(lqas_date)) %>% mutate(ctry = toupper(str_squish(lq_country)), rn = round_num(Round_Add)) else NULL
  cand_im <- function(i) {
    if (is.null(imx)) return("")
    z <- imx %>% filter(ctry == toupper(str_squish(rows$Country[i])), im_date >= rows$date[i] - 30, im_date <= rows$date[i] + 120, !paste(ctry, norm_resp(response), rn) %in% rows$im_grp) %>% group_by(response, rn) %>% summarise(n = n_distinct(district), d = min(im_date), .groups = "drop") %>% arrange(d)
    if (!nrow(z)) return("")
    paste(head(sprintf("%s Rnd%s (%d districts, %s)", z$response, z$rn, z$n, format(z$d)), 4), collapse = " | ")
  }
  cand_lq <- function(i) {
    if (is.null(lqx)) return("")
    z <- lqx %>% filter(ctry == toupper(str_squish(rows$Country[i])), lqas_date >= rows$date[i] - 14, lqas_date <= rows$date[i] + 120, !key %in% na.omit(rows$lkey[!is.na(rows$lq_pass)])) %>% group_by(Response, rn) %>% summarise(n = n(), d = min(lqas_date), .groups = "drop") %>% arrange(d)
    if (!nrow(z)) return("")
    paste(head(sprintf("%s Rnd%s (%d lots, %s)", z$Response, z$rn, z$n, format(z$d)), 4), collapse = " | ")
  }
  lq_src <- ifelse(is.na(rows$lq_lots), NA_character_, ifelse(grepl("^~", rows$lkey), "same month in the code + round", ifelse(rows$lkey == paste0(if (byc) paste0(toupper(str_squish(rows$Country)), "#") else "", norm_resp(rows$Response), "|", round_num(rows$Round_Add)), "campaign code + round", "country and date window: verify")))
  out <- rows %>% transmute(Country = country, Campaign = Response, Round = Round_Add, Date = date, Districts = n_districts,
    `Target population` = ifelse(!is.na(pop_total) & pop_total > 0, "found", "MISSING in admin data"),
    `Vaccinated` = ifelse(!is.na(vac_all), "found", "MISSING in admin data"),
    `Admin districts complete %` = round(complete),
    `IM` = ifelse(!is.na(im_share95), paste0("found, ", im_n, " districts: ", im_src), "no IM linked"),
    `LQAS` = ifelse(!is.na(lq_pass), paste0("found, ", lq_lots, " lots: ", lq_src), ifelse(lq_expected, "no LQAS linked (due)", "not yet due")))
  out$`IM data of the country around these dates, not linked` <- vapply(seq_len(nrow(rows)), function(i) if (is.na(rows$im_share95[i])) cand_im(i) else "", character(1))
  out$`LQAS data of the country around these dates, not linked` <- vapply(seq_len(nrow(rows)), function(i) if (is.na(rows$lq_pass[i])) cand_lq(i) else "", character(1))
  out$`To check` <- ifelse(grepl("MISSING", out$`Target population`) | grepl("MISSING", out$Vaccinated), "admin figures missing",
    ifelse(nzchar(out$`IM data of the country around these dates, not linked`) | nzchar(out$`LQAS data of the country around these dates, not linked`), "data exist under another code or round: check the link",
    ifelse(grepl("verify", out$IM) | grepl("verify", out$LQAS), "linked by date only: verify", "")))
  out %>% arrange(desc(nzchar(`To check`)), Country, Date)
}

# ---- the same district written differently in the scope file and in the admin file ----
# A scope district with no admin record of the round is matched to an admin district of the SAME round that the scope does not list, when the two names are
# clearly one place: same name once accents, separators and a bracket are ignored (NOSY-BORAHA (SAINTE MARIE) = SAINTE MARIE), a known alternative name
# (FENOARIVO ATSINANANA = FENERIVE EST), a spelling a few letters apart (AMBATO BOINA = AMBATO BOENI), one name containing the other (AMPANIHY = AMPANIHY OUEST) or the
# same first word (BEFANDRIANA AVARATRA = BEFANDRIANA NORD). Only when the match is the single best one on both sides; anything doubtful stays pending.
.dtok <- function(x) { x <- toupper(iconv(as.character(x), to = "ASCII//TRANSLIT")); x <- gsub("'", "", x); x <- str_replace_all(x, "[^A-Z0-9]+", " ")
  str_squish(str_replace_all(x, "\\b(DISTRICT|DS|HEALTH|ZONE|COMMUNE|COUNCIL|CITY|TOWN|MUNICIPALITY|MUNICIPAL|EX)\\b", " ")) }
.dvar_cache <- new.env(hash = TRUE)
.dvar <- function(x) { x <- as.character(x)[1]; k <- paste0("k", x); v <- .dvar_cache[[k]]
  if (is.null(v)) { br <- str_match(x, "\\(([^)]*)\\)")[, 2]
    v <- unique(c(.dtok(x), .dtok(str_replace(x, "\\([^)]*\\)", " ")), if (!is.na(br)) .dtok(br))); v <- v[nzchar(v)]; if (is.null(v)) v <- character(0); assign(k, v, envir = .dvar_cache) }
  v }
.DIST_ALIAS <- list(c("FENOARIVOATSINANANA", "FENERIVEEST"), c("FENOARIVOAFOVOANY", "FENOARIVOBE"), c("QUISSAMA", "QUICAMA"), c("NAMIBE", "MOCAMEDES"),
                    c("TCHIKALATCHOLOHAN", "CHICALACHOLOANGA"), c("TCHIKALATCHOLOHANGA", "CHICALACHOLOANGA"))
# Speed: every name is cut up once (cache), the alias test runs only for names that appear in an alias, and the spelling distance (adist) is computed only when the
# two names are close enough in length for a score of 0.75 or more to be possible (adist is never smaller than the difference in length). A score below 0.75 never
# decides anything (matches need 0.82+, the runner-up test only looks 0.04 below the best), so the answers are the same as before, only faster.
.ALIAS_FLAT <- unique(unlist(.DIST_ALIAS))
.dinfo_cache <- new.env(hash = TRUE)
.dinfo <- function(x) {
  k <- paste0("k", x); v <- .dinfo_cache[[k]]
  if (is.null(v)) { cx <- gsub(" ", "", x); v <- list(cx = cx, n = nchar(cx), tk = strsplit(x, " ")[[1]]); assign(k, v, envir = .dinfo_cache) }
  v
}
.dscore <- function(va, vb) {
  best <- 0; how <- ""
  for (x in va) {
    ix <- .dinfo(x); cx <- ix$cx
    if (!nzchar(cx)) next
    for (y in vb) {
      iy <- .dinfo(y); cy <- iy$cx
      if (!nzchar(cy)) next
      if (cx == cy) { if (best < 1) { best <- 1; how <- "same name (accents, separators and the bracket ignored)" }; next }
      if (cx %in% .ALIAS_FLAT && cy %in% .ALIAS_FLAT && any(vapply(.DIST_ALIAS, function(p) cx %in% p && cy %in% p, logical(1)))) { if (best < 0.99) { best <- 0.99; how <- "known alternative name" }; next }
      tx <- ix$tk; ty <- iy$tk
      mx <- max(ix$n, iy$n)
      ub <- 1 - abs(ix$n - iy$n) / mx
      sc <- if (ub < 0.75) ub else 1 - drop(adist(cx, cy)) / mx
      h <- "similar spelling"
      sh <- if (length(tx) <= length(ty)) tx else ty; lg <- if (length(tx) <= length(ty)) ty else tx
      if (nchar(paste(sh, collapse = "")) >= 5 && length(lg) > length(sh) && identical(lg[seq_along(sh)], sh) && sc < 0.92) { sc <- 0.92; h <- "one name contains the other" }
      if (length(tx) > 1 && length(ty) > 1 && tx[1] == ty[1] && nchar(tx[1]) >= 6 && sc < 0.85) { sc <- 0.85; h <- "same first word" }
      if (sc > best) { best <- sc; how <- h }
    }
  }
  list(score = best, how = how)
}
# Shapefile (africa_districts_simplified.rds): GEO_CODE, province and district of every polygon. Used to tell that two names are one place (same GEO_CODE) and that a scope row has no unit of its own.
load_shape_geo <- function(path) {
  if (is.na(path)) return(NULL)
  x <- as.data.frame(readRDS(path)); x$geometry <- NULL
  nm <- function(k) names(x)[match(tolower(k), tolower(names(x)))]
  if (anyNA(nm(c("GEO_CODE", "ADM1_NAME", "ADM2_NAME")))) return(NULL)
  tibble(geo = as.character(x[[nm("GEO_CODE")]]), adm1 = as.character(x[[nm("ADM1_NAME")]]), adm2 = as.character(x[[nm("ADM2_NAME")]])) %>% filter(!is.na(geo), nzchar(geo)) %>% distinct()
}
reconcile_district_names <- function(s, a, min_score = 0.82, margin = 0.04, shape = NULL) {
  none <- tibble(sc_country = character(), sc_resp = character(), sc_round = integer(), `Scope district` = character(), `Admin district` = character(), How = character(), Score = numeric())
  keys <- s %>% distinct(sc_country, sc_resp, sc_round); rows <- list(); extra_rows <- list(); drops <- list(); agg_rows <- list(); del_rows <- integer(0); a$dn_new <- a$dn
  if (!"geo" %in% names(a)) a$geo <- NA_character_
  if (!"sc_geo" %in% names(s)) s$sc_geo <- NA_character_
  mk <- function(k, sd, ad, how, sc) tibble(sc_country = keys$sc_country[k], sc_resp = keys$sc_resp[k], sc_round = keys$sc_round[k], `Scope district` = sd, `Admin district` = ad, How = how, Score = sc)
  adm1_of <- function(g) if (is.null(shape)) rep(NA_character_, length(g)) else shape$adm1[match(g, shape$geo)]
  for (k in seq_len(nrow(keys))) {
    ia <- which(a$sc_country == keys$sc_country[k] & a$sc_resp == keys$sc_resp[k] & a$sc_round == keys$sc_round[k]); if (!length(ia)) next
    sfull <- s %>% filter(sc_country == keys$sc_country[k], sc_resp == keys$sc_resp[k], sc_round == keys$sc_round[k])
    ss <- sfull %>% distinct(dn, sc_district); ss$sc_geo <- sfull$sc_geo[match(ss$dn, sfull$dn)]; ss$sc_province <- sfull$sc_province[match(ss$dn, sfull$dn)]
    covered <- character(0)
    # 0. the same GEO_CODE in the scope and in the admin data is the same place, whatever the spelling (the scope lists a place twice, a name changed...)
    gs <- ss[!ss$dn %in% a$dn[ia] & !is.na(ss$sc_geo) & nzchar(ss$sc_geo), , drop = FALSE]
    gs <- gs[!duplicated(gs$dn), , drop = FALSE]
    for (i in seq_len(nrow(gs))) {
      r <- ia[!is.na(a$geo[ia]) & a$geo[ia] == gs$sc_geo[i]]; if (!length(r)) next
      r <- r[1]
      if (!a$dn_new[r] %in% ss$dn) { a$dn_new[r] <- gs$dn[i]; a$dn[r] <- gs$dn[i] }
      else extra_rows[[length(extra_rows) + 1]] <- a[r, , drop = FALSE] %>% mutate(dn = gs$dn[i], dn_new = gs$dn[i], dlab = as.character(dlab))
      covered <- c(covered, gs$dn[i])
      rows[[length(rows) + 1]] <- mk(k, gs$sc_district[i], as.character(a$dlab[r]), sprintf("same geographic code in the scope and in the admin data (%s)", gs$sc_geo[i]), 1)
    }
    us <- ss[!ss$dn %in% a$dn[ia] & !ss$dn %in% covered, , drop = FALSE]; ua <- ia[!a$dn[ia] %in% ss$dn]
    if (nrow(us) && length(ua)) {
      vs <- lapply(us$sc_district, .dvar); va <- lapply(a$dlab[ua], .dvar)
      sm <- matrix(0, nrow(us), length(ua)); hm <- matrix("", nrow(us), length(ua))
      for (i in seq_len(nrow(us))) for (j in seq_along(ua)) { r <- .dscore(vs[[i]], va[[j]]); sm[i, j] <- r$score; hm[i, j] <- r$how }
      repeat {
        if (!any(sm >= min_score)) break
        m <- which(sm == max(sm), arr.ind = TRUE)[1, ]; i <- m[1]; j <- m[2]; v <- sm[i, j]
        si <- sort(sm[i, ], decreasing = TRUE)[2]; sj <- sort(sm[, j], decreasing = TRUE)[2]
        if ((is.na(si) || v - si >= margin) && (is.na(sj) || v - sj >= margin)) {
          a$dn_new[ua[j]] <- us$dn[i]
          rows[[length(rows) + 1]] <- mk(k, us$sc_district[i], as.character(a$dlab[ua[j]]), hm[i, j], round(v, 2))
        }
        sm[i, ] <- 0; sm[, j] <- 0
      }
    }
    # a scope district still without admin record that is the same place as ANOTHER district of the same scope (the scope lists it twice with two spellings, e.g. CATCHIUNGO and
    # CACHIUNGO): the country reported it once, under the spelling that has the record; it is not missing. Strict: only same name, known alternative name or a few letters apart.
    left <- us[!us$dn %in% a$dn_new[ia], , drop = FALSE]; twin <- ss[ss$dn %in% a$dn_new[ia], , drop = FALSE]
    if (nrow(left) && nrow(twin)) for (i in seq_len(nrow(left))) {
      vl <- .dvar(left$sc_district[i]); sc <- numeric(nrow(twin)); ok <- logical(nrow(twin))
      for (j in seq_len(nrow(twin))) { r <- .dscore(vl, .dvar(twin$sc_district[j])); sc[j] <- r$score; ok[j] <- r$how %in% c("same name (accents, separators and the bracket ignored)", "known alternative name", "similar spelling") }
      sc[!ok] <- 0; o <- order(-sc); if (sc[o[1]] < 0.83 || (length(sc) > 1 && sc[o[1]] - sc[o[2]] < margin)) next
      src_row <- ia[which(a$dn_new[ia] == twin$dn[o[1]])[1]]
      extra_rows[[length(extra_rows) + 1]] <- a[src_row, , drop = FALSE] %>% mutate(dn = left$dn[i], dn_new = left$dn[i], dlab = as.character(dlab))
      covered <- c(covered, left$dn[i])
      rows[[length(rows) + 1]] <- mk(k, left$sc_district[i], as.character(a$dlab[src_row]), sprintf("the scope lists this district twice (%s); reported once", twin$sc_district[o[1]]), round(sc[o[1]], 2))
    }
    # 3. shapefile: what is left in the scope is compared with the admin units nobody claimed and with the polygons of the province
    if (!is.null(shape)) {
      left2 <- ss[!ss$dn %in% a$dn_new[ia] & !ss$dn %in% covered, , drop = FALSE]
      if (nrow(left2)) {
        prov_adm1 <- function(p) { z <- adm1_of(ss$sc_geo[!is.na(ss$sc_province) & ss$sc_province == p & !is.na(ss$sc_geo) & nzchar(ss$sc_geo)]); z <- z[!is.na(z)]; if (length(z)) names(sort(table(z), decreasing = TRUE))[1] else NA_character_ }
        un_adm <- function() ia[!a$dn_new[ia] %in% ss$dn & !ia %in% del_rows]
        # a. the scope district is a whole province of the shapefile (ICOLO E BENGO) and the admin file reports the units of that province, which no scope district claims
        for (i in seq_len(nrow(left2))) {
          ua2 <- un_adm(); if (!length(ua2)) break
          ch <- ua2[!is.na(adm1_of(a$geo[ua2])) & normd(adm1_of(a$geo[ua2])) == left2$dn[i]]; if (!length(ch)) next
          ag <- a[ch[1], , drop = FALSE] %>% mutate(dn = left2$dn[i], dn_new = left2$dn[i], n_rec = sum(a$n_rec[ch]), got_vacc = all(a$got_vacc[ch]), dlab = sprintf("%d units of the province %s", length(ch), adm1_of(a$geo[ch[1]])), geo = NA_character_)
          agg_rows[[length(agg_rows) + 1]] <- ag; del_rows <- c(del_rows, ch); covered <- c(covered, left2$dn[i])
          rows[[length(rows) + 1]] <- mk(k, left2$sc_district[i], sprintf("%d units: %s", length(ch), paste(head(a$dlab[ch], 8), collapse = ", ")), "the scope district is a whole province of the shapefile; its units are reported (a missing figure in any unit counts as missing)", 1)
        }
        left2 <- left2[!left2$dn %in% covered, , drop = FALSE]
        # b. a single scope district without code and a single admin unit nobody claims, in the same shapefile province: the same place
        if (nrow(left2)) {
          ua2 <- un_adm(); pa <- vapply(left2$sc_province, prov_adm1, character(1)); ub <- adm1_of(a$geo[ua2])
          for (i in seq_len(nrow(left2))) {
            if (is.na(pa[i]) || !(is.na(left2$sc_geo[i]) || !nzchar(left2$sc_geo[i]))) next
            same_s <- which(pa == pa[i] & (is.na(left2$sc_geo) | !nzchar(left2$sc_geo))); same_a <- which(ub == pa[i])
            if (length(same_s) == 1 && length(same_a) == 1) {
              r <- ua2[same_a]; a$dn_new[r] <- left2$dn[i]; covered <- c(covered, left2$dn[i])
              rows[[length(rows) + 1]] <- mk(k, left2$sc_district[i], as.character(a$dlab[r]), sprintf("the only district left on each side in the province %s of the shapefile", pa[i]), 0.9)
              ua2 <- ua2[-same_a]; ub <- ub[-same_a]
            }
          }
        }
        # c. no code, no admin unit left, and every polygon of its province already belongs to another district of the scope: the shapefile has no unit for it (a renamed or new municipality
        #    lying inside units that are reported); it cannot be reported separately, so it is not counted
        left2 <- ss[!ss$dn %in% a$dn_new[ia] & !ss$dn %in% covered, , drop = FALSE]
        if (nrow(left2)) {
          ua2 <- un_adm(); ub <- adm1_of(a$geo[ua2])
          for (i in seq_len(nrow(left2))) {
            if (!(is.na(left2$sc_geo[i]) || !nzchar(left2$sc_geo[i]))) next
            p <- prov_adm1(left2$sc_province[i]); if (is.na(p)) next
            poly <- shape$geo[!is.na(shape$adm1) & shape$adm1 == p]
            if (!length(poly) || any(!poly %in% ss$sc_geo) || any(!is.na(ub) & ub == p)) next
            drops[[length(drops) + 1]] <- tibble(sc_country = keys$sc_country[k], sc_resp = keys$sc_resp[k], sc_round = keys$sc_round[k], dn = left2$dn[i])
            rows[[length(rows) + 1]] <- mk(k, left2$sc_district[i], "(not counted)", sprintf("no unit of its own in the shapefile: the %d units of the province %s already belong to other districts of the scope (renamed or new municipality)", length(poly), p), NA_real_)
          }
        }
      }
    }
  }
  if (length(del_rows)) a <- a[-del_rows, , drop = FALSE]
  if (length(agg_rows)) a <- bind_rows(a, bind_rows(agg_rows))
  if (length(extra_rows)) a <- bind_rows(a, bind_rows(extra_rows))
  a$dn <- a$dn_new; a$dn_new <- NULL
  list(a = a, matches = if (length(rows)) bind_rows(rows) else none, drop = if (length(drops)) bind_rows(drops) else tibble(sc_country = character(), sc_resp = character(), sc_round = integer(), dn = character()))
}

# Districts of the scope that have an LQAS result under another spelling (same matching rules as for the admin data): number of scope districts to add to the exact matches.
fuzzy_name_hits <- function(d, got, lab_d = NULL, lab_g = NULL, min_score = 0.82, margin = 0.04) {
  ud <- setdiff(d, got); ug <- setdiff(got, d)
  if (!length(ud) || !length(ug)) return(0L)
  lbl <- function(k, map) { l <- if (is.null(map)) rep(NA_character_, length(k)) else unname(map[k]); ifelse(is.na(l), k, l) }
  vs <- lapply(lbl(ud, lab_d), .dvar); vg <- lapply(lbl(ug, lab_g), .dvar)
  sm <- matrix(0, length(ud), length(ug))
  for (i in seq_along(ud)) for (j in seq_along(ug)) sm[i, j] <- .dscore(vs[[i]], vg[[j]])$score
  hit <- character(0)
  repeat {
    if (!any(sm >= min_score)) break
    m <- which(sm == max(sm), arr.ind = TRUE)[1, ]; i <- m[1]; j <- m[2]; v <- sm[i, j]
    si <- sort(sm[i, ], decreasing = TRUE)[2]; sj <- sort(sm[, j], decreasing = TRUE)[2]
    if ((is.na(si) || v - si >= margin) && (is.na(sj) || v - sj >= margin)) hit <- c(hit, ud[i])
    sm[i, ] <- 0; sm[, j] <- 0
  }
  # a scope district that is only a second spelling of a district already matched (the scope lists it twice) is covered by the same LQAS lot
  ok_how <- c("same name (accents, separators and the bracket ignored)", "known alternative name", "similar spelling")
  have <- c(intersect(d, got), hit); rest <- setdiff(ud, hit); extra <- 0L
  if (length(rest) && length(have)) for (k in rest) {
    sc <- vapply(have, function(h) { r <- .dscore(.dvar(lbl(k, lab_d)), .dvar(lbl(h, lab_d))); if (r$how %in% ok_how) r$score else 0 }, numeric(1))
    o <- order(-sc); if (sc[o[1]] >= 0.83 && (length(sc) == 1 || sc[o[1]] - sc[o[2]] >= margin)) extra <- extra + 1L
  }
  length(hit) + extra
}

# ---- Pending admin data: districts in the scope of a campaign round that has already started (round start date inside the period) but has no admin record yet,
# or a record without the vaccinated figure. Scope file (districts planned per round) compared with the admin file.
pending_admin <- function(adm, scope, from, to, asof, lqas = NULL, im = NULL, recent_days = 90, status = NULL, shape = NULL) {
  if (is.null(scope) || !"sc_start" %in% names(scope) || all(is.na(scope$sc_start))) stop("the scope file is missing or has no round start dates")
  s <- scope %>% filter(!is.na(sc_start), sc_start >= from, sc_start <= to, sc_start <= asof, !is.na(sc_round)) %>%
    distinct(sc_country, sc_resp, sc_round, sc_campaign, sc_roundlab, sc_start, sc_province, sc_district, dn, sc_geo)
  a <- adm %>% filter(!is.na(Response), Response != "") %>%
    transmute(sc_country = toupper(str_squish(Country)), sc_resp = norm_resp(Response), sc_resp_label = Response, sc_round = round_num(Round_Add), dn = normd(District), dlab = District, geo = geo, got_vacc = !is.na(Vacc), dt = SIA_date) %>%
    group_by(sc_country, sc_resp, sc_round, dn) %>% summarise(n_rec = n(), got_vacc = any(got_vacc), sc_resp_label = first(sc_resp_label), dlab = first(dlab), geo = first(geo), dt = min(dt, na.rm = TRUE), .groups = "drop")
  # rounds on hold (or test campaigns) that have no admin record at all were not implemented: they are not pending. A round on hold that does have admin data clearly took place and stays.
  held <- NULL
  if (!is.null(status)) {
    keys <- c("sc_country", "sc_resp", "sc_round")
    hk <- status %>% filter(on_hold | is_test) %>% select(all_of(keys), why)
    has <- a %>% distinct(sc_country, sc_resp, sc_round) %>% mutate(has_admin = TRUE)
    held <- s %>% group_by(sc_country, sc_resp, sc_round) %>% summarise(Campaign = first(sc_campaign), Round = first(sc_roundlab), start = min(sc_start), districts = n_distinct(dn), .groups = "drop") %>%
      inner_join(hk, by = keys) %>% left_join(has, by = keys) %>% filter(is.na(has_admin)) %>% arrange(start)
    s <- s %>% anti_join(held %>% select(all_of(keys)), by = keys)
  }
  # a round with nothing under its own campaign code, but admin records of the same country dated within 3 weeks of its start whose districts are (at least half) districts of its scope:
  # the data were reported under another campaign code (e.g. an integrated campaign); those records count for the round
  sr <- s %>% group_by(sc_country, sc_resp, sc_round) %>% summarise(start = min(sc_start), .groups = "drop")
  need <- sr %>% anti_join(a %>% distinct(sc_country, sc_resp, sc_round), by = c("sc_country", "sc_resp", "sc_round"))
  a$via <- NA_character_
  alias <- list()
  for (i in seq_len(nrow(need))) {
    dn_s <- s$dn[s$sc_country == need$sc_country[i] & s$sc_resp == need$sc_resp[i] & s$sc_round == need$sc_round[i]]
    cand <- a %>% filter(sc_country == need$sc_country[i], is.finite(dt), abs(as.numeric(dt - need$start[i])) <= 21) %>% anti_join(sr, by = c("sc_country", "sc_resp", "sc_round")) %>%
      group_by(sc_resp, sc_round) %>% summarise(n = n(), hit = sum(dn %in% dn_s), lab = first(sc_resp_label), .groups = "drop") %>% filter(hit / n >= 0.5) %>% arrange(desc(hit))
    if (nrow(cand)) alias[[length(alias) + 1]] <- a %>% filter(sc_country == need$sc_country[i], sc_resp == cand$sc_resp[1], sc_round == cand$sc_round[1]) %>%
      mutate(sc_resp = need$sc_resp[i], sc_round = need$sc_round[i], via = sprintf("%s Rnd%s", cand$lab[1], cand$sc_round[1]))
  }
  if (length(alias)) a <- bind_rows(a, alias)
  rec <- reconcile_district_names(s, a, shape = shape); a <- rec$a
  name_matches <- rec$matches %>% left_join(s %>% distinct(sc_country, sc_resp, sc_round, sc_campaign, sc_roundlab), by = c("sc_country", "sc_resp", "sc_round")) %>%
    transmute(Country = nice_country(sc_country), Campaign = sc_campaign, Round = sc_roundlab, `Scope district`, `Admin district`, How, Score) %>% arrange(Country, Campaign, Round, `Scope district`)
  if (nrow(rec$drop)) s <- s %>% anti_join(rec$drop, by = c("sc_country", "sc_resp", "sc_round", "dn"))     # scope rows with no unit of their own in the shapefile
  d <- s %>% left_join(a, by = c("sc_country", "sc_resp", "sc_round", "dn")) %>%
    mutate(status = case_when(is.na(n_rec) ~ "No admin record", !got_vacc ~ "Record without vaccinated figure", TRUE ~ "Reported"), days = as.numeric(asof - sc_start))
  rnd <- d %>% group_by(sc_country, sc_resp, sc_round) %>% summarise(
      Campaign = first(sc_campaign), Round = first(sc_roundlab), `Round start` = min(sc_start), `Days since start` = min(days),
      `Districts in scope` = n_distinct(dn), `Reported` = n_distinct(dn[status == "Reported"]),
      `Record without vaccinated figure` = n_distinct(dn[status == "Record without vaccinated figure"]), `No admin record` = n_distinct(dn[status == "No admin record"]),
      via = first(na.omit(via)), .groups = "drop") %>%
    mutate(`Pending districts` = `Record without vaccinated figure` + `No admin record`, `Pending %` = round(100 * `Pending districts` / `Districts in scope`))
  # admin districts of the round that are not in the scope: when many, the district names differ between the two files and "pending" cannot be told
  extra <- a %>% inner_join(s %>% distinct(sc_country, sc_resp, sc_round), by = c("sc_country", "sc_resp", "sc_round")) %>% anti_join(s %>% distinct(sc_country, sc_resp, sc_round, dn), by = c("sc_country", "sc_resp", "sc_round", "dn")) %>%
    count(sc_country, sc_resp, sc_round, name = "extra")
  # LQAS or IM records of the same round: a sign that the round took place
  ev <- bind_rows(
    if (!is.null(lqas) && nrow(lqas)) lqas %>% transmute(sc_country = toupper(str_squish(lq_country)), sc_resp = norm_resp(Response), sc_round = round_num(Round_Add)),
    if (!is.null(im) && nrow(im)) im %>% transmute(sc_country = toupper(str_squish(country)), sc_resp = norm_resp(response), sc_round = round_num(round))) %>% distinct() %>% mutate(seen = TRUE)
  if (!nrow(ev)) ev <- tibble(sc_country = character(), sc_resp = character(), sc_round = integer(), seen = logical())
  rnd <- rnd %>% left_join(extra, by = c("sc_country", "sc_resp", "sc_round")) %>% left_join(ev, by = c("sc_country", "sc_resp", "sc_round")) %>%
    mutate(extra = ifelse(is.na(extra), 0L, extra), seen = !is.na(seen),
           mismatch = extra / pmax(1, Reported + `Record without vaccinated figure` + extra) > 0.25,
           recent = `Days since start` <= recent_days,
           Status = case_when(`Pending districts` == 0 ~ "Complete",
                              mismatch ~ "District names differ between scope and admin: cannot tell",
                              Reported == 0 & recent ~ "Not yet received",
                              Reported == 0 ~ "Overdue: nothing received (LQAS or IM exist)",
                              recent ~ "Partly received",
                              TRUE ~ "Overdue: partly received"),
           shown = `Pending districts` > 0 & (recent | (Reported == 0 & seen)),
           Country = nice_country(sc_country),
           `LQAS or IM found for this round` = ifelse(seen, "yes", "no"))
  # NOT CONDUCTED: a round of the scope that is overdue (started more than `recent_days` ago) with no admin record at all, no LQAS and no IM under its own code. When data of
  # the same country exist around its dates under a campaign code that is not a round of the scope (LQAS or IM within -14/+150 days, admin records within -21/+60 days) it stays "not conducted" but the column Check says so, because the country may have reported under a different code.
  nc <- rnd %>% filter(`No admin record` == `Districts in scope`, !seen, !recent)
  if (nrow(nc)) {
    # only data that do NOT belong to another round of the scope count as "another code" (LQAS, IM and admin records already attached to a scope round are that round's)
    sk <- paste(sr$sc_country, sr$sc_resp, sr$sc_round)
    lq_other <- if (!is.null(lqas) && nrow(lqas)) !(paste(toupper(str_squish(lqas$lq_country)), norm_resp(lqas$Response), round_num(lqas$Round_Add)) %in% sk) else logical(0)
    im_other <- if (!is.null(im) && nrow(im)) !(paste(toupper(str_squish(im$country)), norm_resp(im$response), round_num(im$round)) %in% sk) else logical(0)
    ad_other <- !(paste(a$sc_country, a$sc_resp, a$sc_round) %in% sk)
    around <- function(i) {
      ct <- nc$sc_country[i]; st <- nc$`Round start`[i]
      l <- if (length(lq_other)) sum(lq_other & toupper(str_squish(lqas$lq_country)) == ct & !is.na(lqas$lqas_date) & lqas$lqas_date >= st - 14 & lqas$lqas_date <= st + 150, na.rm = TRUE) else 0L
      m <- if (length(im_other)) sum(im_other & toupper(str_squish(im$country)) == ct & !is.na(im$im_date) & im$im_date >= st - 14 & im$im_date <= st + 150, na.rm = TRUE) else 0L
      ad <- sum(ad_other & a$sc_country == ct & is.finite(a$dt) & a$dt >= st - 21 & a$dt <= st + 60, na.rm = TRUE)
      c(l, m, ad)
    }
    ar <- t(vapply(seq_len(nrow(nc)), around, numeric(3)))
    nc$`LQAS lots around these dates` <- ar[, 1]; nc$`IM records around these dates` <- ar[, 2]; nc$`Admin districts around these dates` <- ar[, 3]
    nc$Status2 <- "Not conducted: overdue, nothing in admin, LQAS or IM"
    nc$Check <- ifelse(rowSums(ar) > 0, "data of the country exist around these dates under a code that is not in the scope: check the code before closing", "")
  }
  not_conducted <- bind_rows(
    if (nrow(nc)) nc %>% transmute(Country, Campaign, Round, `Round start`, `Days since start` = as.integer(`Days since start`), `Districts in scope`, Status = Status2, Check,
                                   `LQAS lots around these dates`, `IM records around these dates`, `Admin districts around these dates`),
    if (!is.null(held) && nrow(held)) held %>% transmute(Country = nice_country(sc_country), Campaign, Round, `Round start` = start, `Days since start` = as.integer(asof - start), `Districts in scope` = districts,
                                                          Status = paste0("Not conducted: ", why), Check = "", `LQAS lots around these dates` = NA_real_, `IM records around these dates` = NA_real_, `Admin districts around these dates` = NA_real_)) %>%
    arrange(Status, Country, `Round start`)
  if (!nrow(not_conducted)) not_conducted <- tibble(Country = character(), Campaign = character(), Round = character(), `Round start` = as.Date(character()), `Days since start` = integer(), `Districts in scope` = integer(), Status = character(), Check = character(),
                                                     `LQAS lots around these dates` = numeric(), `IM records around these dates` = numeric(), `Admin districts around these dates` = numeric())
  nc_keys <- if (nrow(nc)) nc %>% distinct(sc_country, sc_resp, sc_round) else tibble(sc_country = character(), sc_resp = character(), sc_round = integer())
  omitted <- rnd %>% filter(`Pending districts` > 0, !shown, Reported == 0) %>% anti_join(nc_keys, by = c("sc_country", "sc_resp", "sc_round"))   # old rounds with admin records but no vaccinated figure
  older_partial <- rnd %>% filter(`Pending districts` > 0, !shown, Reported > 0)      # old rounds with a few districts still without figures
  shown <- rnd %>% filter(shown) %>% arrange(desc(recent), desc(`Pending %`), Country, `Round start`) %>%
    select(Country, Campaign, Round, `Round start`, `Days since start`, `Districts in scope`, Reported, `Record without vaccinated figure`, `No admin record`, `Pending districts`, `Pending %`, Status, `LQAS or IM found for this round`, `Admin districts not found in scope` = extra, `Reported under another campaign code` = via)
  keep <- rnd %>% filter(shown, !mismatch, Reported > 0) %>% distinct(sc_country, sc_resp, sc_round)
  det <- d %>% inner_join(keep, by = c("sc_country", "sc_resp", "sc_round")) %>% filter(status != "Reported") %>%
    transmute(Country = nice_country(sc_country), Campaign = sc_campaign, Round = sc_roundlab, `Round start` = sc_start, `Days since start` = days, Province = sc_province, District = sc_district, Status = status) %>%
    arrange(`Days since start`, Country, Campaign, Round, Province, District)
  list(rounds = shown, districts = det, name_matches = name_matches, asof = asof, recent_days = recent_days, older_partial_rounds = nrow(older_partial), older_partial_districts = sum(older_partial$`Pending districts`),
       not_conducted = not_conducted,
       held = if (is.null(held)) tibble() else held %>% transmute(label = sprintf("%s %s %s (%s)", nice_country(sc_country), Campaign, Round, why)),
       table_sheet = shown %>% arrange(desc(`Days since start`)) %>% transmute(Country, Response = Campaign, `Round number` = sub("^[A-Za-z]*", "Round ", Round), `Start date` = `Round start`, `Days since start` = as.integer(`Days since start`),
                                                                               Status = ifelse(as.integer(`Days since start`) > CFG$delay_max_days, "Due", "Not due"),   # reporting is due once the round started more than the timely-reporting target (14 days) ago
                                                                               `Districts pending` = sprintf("%d of %d", `Pending districts`, `Districts in scope`)),
       table = shown %>% arrange(desc(`Days since start`)) %>% transmute(Country, Response = Campaign, `Round number` = sub("^[A-Za-z]*", "Round ", Round), `Start date` = `Round start`, `Days since start` = as.integer(`Days since start`)),
       omitted = omitted %>% transmute(label = sprintf("%s %s %s (%d districts, %d days)", Country, Campaign, Round, `Pending districts`, as.integer(`Days since start`))))
}
siatype <- function(resp) ifelse(grepl("(^|[-_ ])S-?NID", resp, ignore.case = TRUE), "sNID", ifelse(grepl("NID", resp, ignore.case = TRUE), "NID", ""))   # what the campaign code says: shown for comparison only
summary_by_country_sheet <- function(wb, name, ct, long, camp, geo = NULL) {
  library(openxlsx)
  # every campaign round of the period (not only the latest campaign), in date order; a country with more than 5 rounds shows its 5 most recent ones as Round 1-5
  base <- camp %>% filter(!small) %>% transmute(key, country, Response, Round_Add, date, pop_total, vac_all) %>%
    arrange(country, date, Response, Round_Add) %>% group_by(country) %>% slice_tail(n = 5) %>% mutate(rnd = row_number()) %>% ungroup() %>%
    left_join(if (is.null(geo)) tibble(key = character(), geo_type = character(), provinces_took_part = integer(), provinces_total = integer()) else geo %>% select(key, geo_type, provinces_took_part, provinces_total), by = "key") %>%
    mutate(type = ifelse(is.na(geo_type), "", geo_type))
  if (!nrow(base)) return(invisible(FALSE))
  val <- function(id) long %>% filter(.data$id == !!id) %>% select(key, value, result)
  lq <- val("LQ2"); im <- val("COV1")
  countries <- sort(unique(base$country)); ci <- order(tolower(countries)); countries <- countries[ci]
  R <- 1:5; groups <- c("Target Population", "Children vaccinated (Polio)", sprintf("IM districts at ≥ 95%% (%%, target ≥ %g)", CFG$share_ge95_std), sprintf("LQAS accepted %%, target ≥ %g", CFG$lqas_pass_std))
  addWorksheet(wb, name, tabColour = COL$green)
  col_nid <- "#DCE9F2"; col_snid <- "#FCE4D6"
  writeData(wb, name, "note:", startRow = 2, startCol = 2); writeData(wb, name, "sNIDs", startRow = 2, startCol = 3); writeData(wb, name, "NIDs", startRow = 2, startCol = 4)
  addStyle(wb, name, createStyle(fgFill = col_snid, halign = "center"), rows = 2, cols = 3); addStyle(wb, name, createStyle(fgFill = col_nid, halign = "center"), rows = 2, cols = 4)
  hs <- createStyle(fontColour = "white", fgFill = COL$navy, textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE)
  writeData(wb, name, "Country", startRow = 3, startCol = 1); addStyle(wb, name, hs, rows = 3, cols = 1)
  for (g in seq_along(groups)) {
    c0 <- 2 + (g - 1) * 5
    writeData(wb, name, groups[g], startRow = 3, startCol = c0); mergeCells(wb, name, cols = c0:(c0 + 4), rows = 3)
    addStyle(wb, name, hs, rows = 3, cols = c0:(c0 + 4), gridExpand = TRUE)
    writeData(wb, name, as.data.frame(t(paste("Round", R)), stringsAsFactors = FALSE), startRow = 4, startCol = c0, colNames = FALSE)
    addStyle(wb, name, createStyle(textDecoration = "bold", halign = "center"), rows = 4, cols = c0:(c0 + 4), gridExpand = TRUE)
  }
  setRowHeights(wb, name, rows = 3, heights = 40)
  sty <- list(Yes = createStyle(fgFill = "#CFE6DB", fontColour = "#1E5C45", textDecoration = "bold", halign = "center", numFmt = '0"%"'),
              No = createStyle(fgFill = "#F3CBD5", fontColour = "#8E1F3F", textDecoration = "bold", halign = "center", numFmt = '0"%"'),
              na = createStyle(fgFill = "#F2F4F1", fontColour = "#8A9693", textDecoration = "italic", halign = "center"))
  writeData(wb, name, "Show month / year:", startRow = 1, startCol = 1); writeData(wb, name, "Yes", startRow = 1, startCol = 2)
  addStyle(wb, name, createStyle(textDecoration = "bold", halign = "right"), rows = 1, cols = 1)
  addStyle(wb, name, createStyle(fgFill = "#FFF2CC", halign = "center", textDecoration = "bold", border = "TopBottomLeftRight"), rows = 1, cols = 2)
  dataValidation(wb, name, cols = 2, rows = 1, type = "list", value = '"Yes,No"')
  writeData(wb, name, "pick Yes or No in the yellow cell to show or hide the month line above each round; the - button in the left margin collapses the lines", startRow = 1, startCol = 3)
  addStyle(wb, name, createStyle(fontColour = "#5A6B68", textDecoration = "italic", fontSize = 9), rows = 1, cols = 3)
  mstyle <- createStyle(fontColour = "#5A6B68", textDecoration = "italic", halign = "center", fontSize = 9)
  for (i in seq_along(countries)) {
    r <- 4 + 2 * i; cn <- countries[i]      # two rows per country: the month of each round (r - 1), then the figures (r)
    writeData(wb, name, cn, startRow = r - 1, startCol = 1); mergeCells(wb, name, cols = 1, rows = (r - 1):r)
    addStyle(wb, name, createStyle(valign = "center", textDecoration = "bold"), rows = r - 1, cols = 1)
    for (k in R) {
      b <- base %>% filter(country == cn, rnd == k) %>% slice(1)
      if (!nrow(b)) next
      if (!is.na(b$date)) for (cl in c(1 + k, 6 + k, 11 + k, 16 + k)) { writeFormula(wb, name, sprintf('IF($B$1="Yes","%s","")', format(b$date, "%b %Y")), startRow = r - 1, startCol = cl); addStyle(wb, name, mstyle, rows = r - 1, cols = cl) }
      if (!is.na(b$pop_total) && b$pop_total > 0) {
        writeData(wb, name, round(b$pop_total), startRow = r, startCol = 1 + k)
        addStyle(wb, name, createStyle(numFmt = "#,##0", fgFill = if (b$type == "sNID") col_snid else if (b$type == "NID") col_nid else NULL), rows = r, cols = 1 + k)
        tryCatch(writeComment(wb, name, col = 1 + k, row = r, comment = createComment(paste0(b$Response, " | ", b$Round_Add, " | ", format(b$date), if (!is.na(b$provinces_total) && b$provinces_total > 0) sprintf("\n%s: %d of %d provinces took part", if (nzchar(b$type)) b$type else "NID/sNID not verified", b$provinces_took_part, b$provinces_total) else ""), author = "SIA review", visible = FALSE)), error = function(e) NULL)
      }
      if (!is.na(b$vac_all)) { writeData(wb, name, round(b$vac_all), startRow = r, startCol = 6 + k); addStyle(wb, name, createStyle(numFmt = "#,##0"), rows = r, cols = 6 + k) }
      for (g in 3:4) {
        x <- (if (g == 3) im else lq) %>% filter(key == b$key) %>% slice(1); cl <- 1 + (g - 1) * 5 + k
        if (!nrow(x) || is.na(x$value) || identical(x$result, "N/E")) { writeData(wb, name, if (nrow(x) && identical(x$result, "N/E")) "N/E" else "no data", startRow = r, startCol = cl); addStyle(wb, name, sty$na, rows = r, cols = cl) }
        else { writeData(wb, name, round(x$value, 1), startRow = r, startCol = cl); addStyle(wb, name, sty[[if (identical(x$result, "Yes")) "Yes" else "No"]], rows = r, cols = cl) }
      }
    }
  }
  nr <- 4 + 2 * length(countries)
  groupRows(wb, name, rows = 3 + 2 * seq_along(countries), hidden = FALSE)
  writeData(wb, name, "All campaign rounds of the period, in date order (Round 1 = earliest; at most the 5 most recent per country; hover a Target Population cell for the campaign code and date). Target population = districts with target and vaccinated figures. Green = standard met, red = missed, grey = no data or not evaluable. Target population cell colour: NID = every province of the country took part, sNID = only some provinces (provinces in the admin data compared with the provinces shapefile; hover a cell for the count; no colour = could not be verified, see sheet Campaign_geography).", startRow = nr + 2, startCol = 1)
  addStyle(wb, name, createStyle(fontColour = "#5A6B68", textDecoration = "italic"), rows = nr + 2, cols = 1)
  setColWidths(wb, name, cols = 1:21, widths = c(20, rep(14, 20)))
  freezePane(wb, name, firstActiveRow = 5, firstActiveCol = 2); showGridLines(wb, name, FALSE)
  invisible(TRUE)
}

heat_rounds_sheet <- function(wb, name, ct, long) {
  library(openxlsx)
  p <- ch_heat_rounds(ct, long); if (is.null(p)) return(invisible(FALSE))
  ord <- attr(p, "row_order"); keep <- attr(p, "keep")
  d <- heat_rounds_data(ct, long)
  inds <- intersect(c("LQ1", "COV1", "LQ2", "DQ1", "DQ2"), keep)
  thr <- c(LQ1 = CFG$lqas_scope_min, COV1 = CFG$share_ge95_std, LQ2 = CFG$lqas_pass_std, DQ1 = CFG$delay_max_days, DQ2 = 1)
  tgt <- function(id) switch(id, DQ1 = sprintf("median days, target \u2264 %g", thr[[id]]), DQ2 = "1 = code matches country", LQ1 = sprintf("%%, target = %g", thr[[id]]), sprintf("%%, target \u2265 %g", thr[[id]]))
  heads <- c("Country \u00b7 Round", paste0(IND$label[match(inds, IND$id)], "\n", vapply(inds, tgt, "")), "Children vaccinated\nadmin data, no target")
  addWorksheet(wb, name, tabColour = COL$green)
  writeData(wb, name, "Where each country stands on every standard, by campaign round (latest assessable campaign of each country)", startRow = 1, startCol = 1)
  addStyle(wb, name, createStyle(textDecoration = "bold", fontSize = 13, fontColour = COL$navy), rows = 1, cols = 1)
  writeData(wb, name, "Green = standard met; red = standard missed; grey = no data or not evaluable (N/E). Same rows and order as the chart.", startRow = 2, startCol = 1)
  addStyle(wb, name, createStyle(fontColour = "#5A6B68", textDecoration = "italic"), rows = 2, cols = 1)
  hdr <- 4; r0 <- hdr + 1
  writeData(wb, name, as.data.frame(t(heads), stringsAsFactors = FALSE), startRow = hdr, startCol = 1, colNames = FALSE)
  addStyle(wb, name, createStyle(fontColour = "white", fgFill = COL$navy, textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE, border = "bottom"), rows = hdr, cols = seq_along(heads), gridExpand = TRUE)
  setRowHeights(wb, name, rows = hdr, heights = 58)
  base <- createStyle(border = "TopBottomLeftRight", borderColour = "white", borderStyle = "thick", halign = "center", valign = "center")
  sty <- list(
    Yes = createStyle(fgFill = "#CFE6DB", fontColour = "#1E5C45", textDecoration = "bold", halign = "center", valign = "center", border = "TopBottomLeftRight", borderColour = "white", borderStyle = "thick"),
    No  = createStyle(fgFill = "#F3CBD5", fontColour = "#8E1F3F", textDecoration = "bold", halign = "center", valign = "center", border = "TopBottomLeftRight", borderColour = "white", borderStyle = "thick"),
    na  = createStyle(fgFill = "#F2F4F1", fontColour = "#8A9693", textDecoration = "italic", halign = "center", valign = "center", border = "TopBottomLeftRight", borderColour = "white", borderStyle = "thick"))
  for (i in seq_along(ord)) {
    r <- r0 + i - 1; rw <- ord[i]
    writeData(wb, name, rw, startRow = r, startCol = 1)
    addStyle(wb, name, createStyle(textDecoration = "bold", valign = "center"), rows = r, cols = 1)
    for (j in seq_along(inds)) {
      id <- inds[j]; x <- d %>% filter(row == rw, .data$id == !!id) %>% slice(1)
      cl <- j + 1
      if (!nrow(x) || is.na(x$value) || x$result == "N/E") {
        writeData(wb, name, if (nrow(x) && x$result == "N/E") "N/E" else "no data", startRow = r, startCol = cl); addStyle(wb, name, sty$na, rows = r, cols = cl)
      } else if (id == "DQ1" && x$value < 0) {
        writeData(wb, name, "date error", startRow = r, startCol = cl); addStyle(wb, name, sty$No, rows = r, cols = cl)
      } else {
        writeData(wb, name, round(x$value, 1), startRow = r, startCol = cl)
        nf <- if (id == "DQ1") '0" d"' else if (id == "DQ2") "0" else '0"%"'
        addStyle(wb, name, sty[[if (identical(x$result, "Yes")) "Yes" else "No"]], rows = r, cols = cl)
        addStyle(wb, name, createStyle(numFmt = nf), rows = r, cols = cl, stack = TRUE)
      }
    }
    v <- d %>% filter(row == rw) %>% pull(vac_all) %>% .[!is.na(.)] %>% head(1)
    cl <- length(inds) + 2
    if (length(v)) { writeData(wb, name, v, startRow = r, startCol = cl); addStyle(wb, name, createStyle(numFmt = "#,##0", halign = "right", valign = "center"), rows = r, cols = cl) }
    else { writeData(wb, name, "no data", startRow = r, startCol = cl); addStyle(wb, name, sty$na, rows = r, cols = cl) }
  }
  last <- r0 + length(ord) - 1
  tryCatch(conditionalFormatting(wb, name, cols = length(inds) + 2, rows = r0:last, type = "databar", style = "#9DB9BE", showvalue = TRUE), error = function(e) NULL)
  setColWidths(wb, name, cols = seq_along(heads), widths = c(24, rep(19, length(inds)), 22))
  setRowHeights(wb, name, rows = r0:last, heights = 22)
  freezePane(wb, name, firstActiveRow = r0, firstActiveCol = 2)
  showGridLines(wb, name, FALSE)
  invisible(TRUE)
}

# the by-round chart for the slides: one picture when it is short enough, otherwise two pictures with half of the countries each
heat_rounds_files <- function(ct, long, chdir) {
  p <- ch_heat_rounds(ct, long); if (is.null(p)) return(character())
  nr <- attr(p, "n_rows"); out <- file.path(chdir, "04b_indicator_heatmap_by_round.png")
  save_png(p, out, 13, max(4.5, 0.25 * nr + 1.9))
  old <- list.files(chdir, pattern = "^04c_by_round_part", full.names = TRUE); if (length(old)) invisible(file.remove(old))
  if (nr > 22) {
    cs <- rev(attr(p, "countries"))   # top to bottom
    d <- heat_rounds_data(ct, long); k <- table(d$country[!duplicated(d$key)])[cs]
    cut <- which(cumsum(as.numeric(k)) >= sum(as.numeric(k)) / 2)[1]
    parts <- list(cs[seq_len(cut)], cs[-seq_len(cut)])
    files <- character()
    for (i in 1:2) { pp <- ch_heat_rounds(ct, long, countries = parts[[i]]); f <- file.path(chdir, sprintf("04c_by_round_part%d.png", i)); save_png(pp, f, 13, max(3.6, 0.27 * attr(pp, "n_rows") + 1.9)); files <- c(files, f) }
    return(files)
  }
  out
}

ch_segment_matrix <- function(ct, long) {
  seg_ord <- c("Intensive support", "Active watch", "Focused fixes", "Sustain gains")
  seg_col <- c("Intensive support" = COL$red, "Active watch" = COL$orange, "Focused fixes" = COL$navy, "Sustain gains" = COL$green)
  ids <- c("LQ1", "COV1", "LQ2", "DQ1")
  keys <- ct %>% filter(segment %in% seg_ord) %>% transmute(country, segment, needs_validation, latest_score, key = paste(Country, latest_response, latest_round, sep = "|"))
  if (!nrow(keys)) return(NULL)
  keys <- keys %>% mutate(segment = factor(segment, levels = seg_ord)) %>% arrange(segment, latest_score)
  cn <- as.character(keys$country)
  d <- keys %>% select(country, key) %>% tidyr::crossing(id = ids) %>%
    left_join(long %>% select(key, country, id, value, result), by = c("key", "country", "id"))
  d <- d %>% mutate(result = ifelse(is.na(result) | is.na(value), "none", result),
                    lab = ifelse(result == "none", "no data", ifelse(id == "DQ1", ifelse(value < 0, "date error", ifelse(value > 60, "> 60 d", sprintf("%.0f d", value))), sprintf("%.0f%%", value))),
                    col = IND$label[match(id, IND$id)])
  head_lab <- function(id) paste0(stringr::str_wrap(IND$label[match(id, IND$id)], 26), "\n", ifelse(id == "DQ1", sprintf("target \u2264 %g d", CFG$delay_max_days), ifelse(id == "LQ1", sprintf("target = %g%%", CFG$lqas_scope_min),
                     ifelse(id == "COV1", sprintf("target \u2265 %g%%", CFG$share_ge95_std), sprintf("target \u2265 %g%%", CFG$lqas_pass_std)))))
  lv <- vapply(ids, head_lab, "")
  lvl_all <- c("Support group", lv)
  d <- d %>% mutate(colf = factor(head_lab(id), levels = lvl_all), ctry = factor(as.character(country), levels = rev(cn)))
  gp <- keys %>% mutate(ctry = factor(as.character(country), levels = rev(cn)), seg = as.character(segment),
                        gx = factor("Support group", levels = lvl_all))
  ggplot() +
    geom_tile(data = d, aes(colf, ctry, fill = result), colour = "white", linewidth = 1.2) +
    geom_text(data = d, aes(colf, ctry, label = lab, colour = result), size = 3, fontface = "bold") +
    geom_tile(data = gp, aes(gx, ctry, fill = seg), colour = "white", linewidth = 1.2) +
    geom_text(data = gp, aes(gx, ctry, label = seg), colour = "white", size = 3, fontface = "bold") +
    scale_fill_manual(values = c(Yes = COL$green, No = COL$red, none = "#D3D8D2", seg_col), guide = "none") +
    scale_colour_manual(values = c(Yes = "white", No = "white", none = "#5C6B66"), guide = "none") +
    scale_x_discrete(position = "top", drop = FALSE) +
    labs(title = "Support group of each country and the standards behind it (latest assessable campaign)", x = NULL, y = NULL) +
    theme_sia(10) + theme(panel.grid = element_blank(), axis.text.x = element_text(size = 8.5, face = "bold", colour = COL$navy, lineheight = 0.95), axis.text.y = element_text(size = 9))
}

ch_dq <- function(camp, long) {
  d <- long %>% filter(evaluable, pillar == "Data quality", result != "N/E") %>% group_by(label, period, period_key) %>%
    summarise(rate = 100 * mean(result == "No"), .groups = "drop")
  if (!nrow(d)) return(NULL)
  lv <- unique(arrange(d, period_key)$period)
  d <- d %>% mutate(period = factor(period, levels = lv))
  d <- d %>% mutate(label = ifelse(label == "Consistent campaign code", "Inconsistent campaign code", label))   # the bars show the share of campaigns that MISSED the standard
  ggplot(d, aes(rate, fct_rev(factor(label, levels = ifelse(IND$label == "Consistent campaign code", "Inconsistent campaign code", IND$label))), fill = period)) +
    geom_col(position = position_dodge2(reverse = TRUE), width = 0.7) +
    geom_text(aes(label = paste0(round(rate), "%")), position = position_dodge2(reverse = TRUE, width = 0.7), hjust = -0.2, size = 3.3) +
    scale_fill_manual(values = setNames(c(COL$grey, COL$red, COL$navy, COL$orange)[seq_along(lv)], lv)) +
    scale_x_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.08))) +
    labs(title = "Reliability standards missed (% of campaigns)") + theme_sia()
}

# LQ4: refusals under control (shown, not scored)
latest_lqas_campaign <- function(camp) camp %>% filter(!small, !is.na(lq_noncomp)) %>% arrange(Country, date) %>% group_by(country) %>% slice_tail(n = 1) %>% ungroup()
ch_refusal <- function(camp) {
  d <- latest_lqas_campaign(camp)
  if (!nrow(d)) return(NULL)
  d <- d %>% mutate(ok = lq_noncomp <= CFG$noncomp_max, country = fct_reorder(country, lq_noncomp))
  xmax <- max(CFG$noncomp_max * 1.6, max(d$lq_noncomp) * 1.25)
  ggplot(d, aes(lq_noncomp, country, fill = ok)) + geom_col(width = 0.72) +
    geom_text(aes(label = sprintf("%.1f%%", lq_noncomp)), hjust = -0.15, fontface = "bold", colour = COL$text, size = 3.4) +
    geom_vline(xintercept = CFG$noncomp_max, colour = COL$red, linetype = "dashed", linewidth = 0.7) +
    annotate("text", x = CFG$noncomp_max, y = Inf, label = sprintf("standard: %g%%", CFG$noncomp_max), hjust = -0.1, vjust = 1.6, colour = COL$red, size = 3.3) +
    scale_fill_manual(values = c(`TRUE` = COL$green, `FALSE` = COL$red), guide = "none") +
    scale_x_continuous(limits = c(0, xmax), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
    labs(title = "Sampled children missed through refusal, latest campaign with LQAS") + theme_sia()
}

# IM data: social mobilisation (caregiver awareness) vs coverage, one point per district (shown, not scored); same rules as the dashboard IM module
IM_Q <- c("Low awareness + low coverage", "Low awareness but acceptable coverage", "High awareness but low coverage", "High awareness + good coverage")
IM_COL <- c("Low awareness + low coverage" = "#B83B5E", "Low awareness but acceptable coverage" = "#E08A3C", "High awareness but low coverage" = "#7A5C99", "High awareness + good coverage" = "#1F7A8C")
im_quadrants <- function(im, from, to) {
  if (is.null(im) || !nrow(im)) return(NULL)
  d <- im %>% filter(!is.na(date), date >= from, date <= to) %>% mutate(aw_row = ifelse(!is.na(hh) & hh > 0, informed / hh, NA_real_))
  if (!nrow(d)) return(NULL)
  s <- d %>% group_by(country, province, district) %>% summarise(
      cv = sum(vaccinated, na.rm = TRUE) / pmax(sum(present, na.rm = TRUE), 1), awareness = mean(aw_row, na.rm = TRUE),
      missed = sum(missed, na.rm = TRUE), campaigns = n_distinct(response), .groups = "drop") %>%
    filter(is.finite(awareness), is.finite(cv)) %>%
    mutate(quadrant = factor(case_when(awareness < 0.80 & cv < 0.90 ~ IM_Q[1], awareness < 0.80 & cv >= 0.90 ~ IM_Q[2], awareness >= 0.80 & cv < 0.90 ~ IM_Q[3], TRUE ~ IM_Q[4]), levels = IM_Q),
           cname = nice_country(country))
  if (!nrow(s)) NULL else s
}
ch_im <- function(s) {
  if (is.null(s) || !nrow(s)) return(NULL)
  n <- table(s$quadrant)
  lab <- tibble(quadrant = factor(IM_Q, levels = IM_Q), x = c(0.39, 0.39, 0.92, 0.92), y = c(0.48, 1.06, 0.48, 1.06),
                txt = paste0(IM_Q, "\n", as.integer(n[IM_Q]), " areas"))
  s <- s %>% arrange(desc(missed))
  ggplot(s, aes(awareness, cv)) +
    geom_vline(xintercept = 0.8, linetype = "dotted", colour = "#66737A", linewidth = 0.7) + geom_hline(yintercept = 0.9, linetype = "dotted", colour = "#66737A", linewidth = 0.7) +
    geom_point(aes(size = missed, fill = quadrant), shape = 21, colour = "white", stroke = 0.4, alpha = 0.75) +
    geom_label(data = lab, aes(x, y, label = txt, colour = quadrant), fill = alpha("white", 0.85), size = 3.1, fontface = "bold", label.size = 0.4, label.r = grid::unit(0, "pt"), lineheight = 0.95, show.legend = FALSE) +
    annotate("text", x = 0.795, y = 0.2, label = "Awareness threshold: 80%", angle = 90, hjust = 0.5, vjust = -0.4, size = 2.7, colour = "#66737A") +
    annotate("text", x = 0.85, y = 0.875, label = "CV target: 90%", size = 2.7, colour = "#66737A") +
    scale_size_continuous(range = c(1.2, 7), guide = "none") +
    scale_fill_manual(values = IM_COL, drop = FALSE, guide = guide_legend(nrow = 2, override.aes = list(size = 4, alpha = 1))) +
    scale_colour_manual(values = IM_COL, guide = "none") +
    scale_x_continuous(limits = c(-0.02, 1.05), breaks = seq(0, 1, 0.2), labels = function(v) paste0(round(v * 100), "%"), expand = c(0, 0)) +
    scale_y_continuous(limits = c(-0.02, 1.1), breaks = seq(0, 1, 0.2), labels = function(v) paste0(round(v * 100), "%"), expand = c(0, 0)) +
    labs(title = "Social mobilisation awareness vs vaccination coverage", x = "Caregiver awareness rate (%)", y = "Vaccination coverage, IM (%)",
         caption = "Advocacy message: low-awareness districts require intensified pre-campaign mobilisation") +
    theme_sia() + theme(axis.title = element_text(colour = COL$muted), panel.grid.major.y = element_line(colour = "#E9EEEA"), legend.position = "bottom", plot.caption = element_text(hjust = 1))
}

save_png <- function(p, file, w = 9, h = 6.2) {
  if (is.null(p)) return(invisible(NULL))
  ragg::agg_png(file, width = w, height = h, units = "in", res = 200, background = "white")
  print(p); dev.off(); invisible(file)
}

# Admin data pending: a clean table image (one row per round) to paste into a slide. Status: Due = the round started more than CFG$delay_max_days ago.
ops_last_seen <- function(ledger = CFG$ops_ledger) {
  # newest "first_seen" time in the Operations Center ledger = when the newest admin file SUBMITTED BY A COUNTRY was seen (it is not the date of an admin dataset); NA when the ledger is not there
  tryCatch({
    if (is.null(ledger) || !file.exists(ledger)) return(NA_character_)
    x <- paste(readLines(ledger, warn = FALSE, encoding = "UTF-8"), collapse = " ")
    m <- regmatches(x, gregexpr('"first_seen": *"[0-9]{4}-[0-9]{2}-[0-9]{2}', x))[[1]]
    if (!length(m)) return(NA_character_)
    max(sub('.*"([0-9]{4}-[0-9]{2}-[0-9]{2})$', "\\1", m))
  }, error = function(e) NA_character_)
}

feed_line <- function(admin_path, adm) {
  # one line that says how far the admin data goes, so "pending" is never read as "not loaded yet" without the dates
  end <- suppressWarnings(max(adm$SIA_date, na.rm = TRUE))
  sv <- if (!is.null(admin_path) && length(admin_path) && !is.na(admin_path) && file.exists(admin_path)) format(file.info(admin_path)$mtime, "%d %b %Y") else "n/a"
  ops <- ops_last_seen()
  paste0("Admin records end ", if (is.finite(end)) format(as.Date(end), "%d %b %Y") else "n/a", "  \u00B7  admin file saved ", sv,
         if (!is.na(ops)) paste0("  \u00B7  newest country submission seen by the Operations Center ", format(as.Date(ops), "%d %b %Y")) else "")
}

ch_pending_table <- function(rounds, asof = Sys.Date(), delay = CFG$delay_max_days, feed = NULL) {
  if (is.null(rounds) || !nrow(rounds)) return(NULL)
  d <- rounds %>% arrange(desc(`Days since start`)) %>%
    transmute(Country, Campaign, Round = sub("^[A-Za-z]*", "Round ", Round), Start = format(as.Date(`Round start`), "%d %b %Y"), Days = as.integer(`Days since start`),
              Due = as.integer(`Days since start`) > delay, Pend = `Pending districts`, Scope = `Districts in scope`)
  n <- nrow(d); d$y <- -seq_len(n); d$share <- ifelse(d$Scope > 0, d$Pend / d$Scope, 0)
  red <- "#A4261B"; redbg <- "#FDE8E6"; slate <- "#40566D"; slatebg <- "#E8EEF5"
  pill <- function(dd, lab, fg, bg) geom_label(data = dd, aes(x = 77, y = y, label = lab), colour = fg, fill = bg, fontface = "bold", size = 4.1, label.r = unit(0.9, "lines"),
                                                label.size = 0, label.padding = unit(0.55, "lines"))
  ggplot() +
    annotate("rect", xmin = 0, xmax = 100, ymin = -n - 1.5, ymax = 3.9, fill = "white") +
    annotate("rect", xmin = 0, xmax = 100, ymin = -0.55, ymax = 0.55, fill = COL$navy) +
    geom_rect(data = d[d$y %% 2 == 0, ], aes(xmin = 0, xmax = 100, ymin = y - 0.5, ymax = y + 0.5), fill = "#F6F8F9") +
    annotate("text", x = 2, y = 3.0, label = "Admin data pending", hjust = 0, fontface = "bold", size = 8.2, colour = COL$navy) +
    annotate("text", x = 2, y = 1.95, label = sprintf("Rounds started with administrative data still to be received  ·  as of %s", format(asof, "%d %b %Y")), hjust = 0, size = 4.3, colour = COL$muted) +
    annotate("point", x = 59.2, y = 3.05, size = 3, colour = "#D9382A") + annotate("text", x = 60.2, y = 3.05, label = sprintf("Due: round started more than %g days ago", delay), hjust = 0, size = 3.9, colour = "#51606F") +
    annotate("point", x = 59.2, y = 2.2, size = 3, colour = "#8AA0B6") + annotate("text", x = 60.2, y = 2.2, label = sprintf("Not due: within the %g-day reporting period", delay), hjust = 0, size = 3.9, colour = "#51606F") +
    annotate("text", x = c(2, 16, 42.5, 49.5, 69.5), y = 0, label = c("COUNTRY", "CAMPAIGN", "ROUND", "START DATE", "DAYS SINCE\nSTART"), hjust = c(0, 0, 0.5, 0, 1), fontface = "bold", size = 3.5, colour = "white") +
    annotate("text", x = c(77, 99.5), y = 0, label = c("STATUS", "DISTRICTS PENDING"), hjust = c(0.5, 1), fontface = "bold", size = 3.5, colour = "white") +
    geom_text(data = d, aes(x = 2, y = y, label = Country), hjust = 0, fontface = "bold", size = 5, colour = COL$navy) +
    geom_text(data = d, aes(x = 16, y = y, label = Campaign), hjust = 0, size = 4.2, colour = "#51606F") +
    geom_label(data = d, aes(x = 42.5, y = y, label = Round), fontface = "bold", size = 4.1, colour = COL$navy, fill = "#EAF1F8", label.r = unit(0.45, "lines"), label.size = 0, label.padding = unit(0.4, "lines")) +
    geom_text(data = d, aes(x = 49.5, y = y, label = Start), hjust = 0, size = 4.8, colour = COL$text) +
    geom_text(data = d, aes(x = 69.5, y = y, label = Days), hjust = 1, size = 4.8, colour = COL$text) +
    pill(d[d$Due, ], "●  Due", red, redbg) + pill(d[!d$Due, ], "●  Not due", slate, slatebg) +
    geom_rect(data = d, aes(xmin = 83, xmax = 89, ymin = y - 0.09, ymax = y + 0.09), fill = "#EDF1F5") +
    geom_rect(data = d, aes(xmin = 83, xmax = 83 + 6 * share, ymin = y - 0.09, ymax = y + 0.09), fill = COL$orange) +
    geom_text(data = d, aes(x = 99.5, y = y, label = sprintf("%d of %d", Pend, Scope)), hjust = 1, size = 4.8, colour = COL$text) +
    annotate("text", x = 2, y = -n - 0.85, label = "Source: administrative data against the campaign scope  ·  rounds on hold are left out", hjust = 0, size = 3.5, colour = "#8493A2") +
    annotate("text", x = 2, y = -n - 1.2, label = if (is.null(feed) || !nzchar(feed)) "" else feed, hjust = 0, size = 3.5, colour = "#8493A2") +
    coord_cartesian(xlim = c(0, 100), ylim = c(-n - 1.5, 3.9), expand = FALSE) + theme_void() + theme(plot.margin = margin(0, 0, 0, 0))
}

# ----------------------------------------------------------------------------- 7. KEY NUMBERS, MESSAGES, DECISIONS
ACTION_BY_PILLAR <- c(Coverage = "revisit under-vaccinated districts, strengthen supervision and step up community mobilisation",
                      `Data quality` = "report on time and keep the campaign code consistent with the country",
                      `LQAS verification` = "schedule LQAS on time, revaccinate failed districts and record the follow-up")

list_names <- function(x, max = 12) {
  x <- as.character(x)
  if (!length(x)) return("none")
  if (length(x) > max) paste0(paste(x[seq_len(max)], collapse = " \u00B7 "), " \u00B7 +", length(x) - max)
  else paste(x, collapse = " \u00B7 ")
}

make_key_numbers <- function(camp, units, ct, pt, from, to, lqas_max, long) {
  sc <- camp %>% filter(!small); ev <- sc %>% filter(evaluable)
  per <- pt$periods$period
  mean_by <- ev %>% filter(period %in% per) %>% group_by(period, period_key) %>%
    summarise(mean = mean(score), n = n(), .groups = "drop") %>% arrange(period_key)
  ne_by <- sc %>% filter(period %in% per) %>% group_by(period, period_key) %>%
    summarise(campaigns = n(), countries = n_distinct(country), ne = sum(!evaluable), .groups = "drop") %>% arrange(period_key)
  top <- ct %>% filter(!is.na(latest_score)) %>% arrange(desc(latest_score))
  list(from = from, to = to, lqas_max = lqas_max,
       n_campaigns = nrow(sc), n_eval = nrow(ev), n_ne = sum(!sc$evaluable), n_small = sum(camp$small),
       n_countries = nrow(ct), n_countries_scored = nrow(top),
       mean_score = mean(ev$score), mean_by = mean_by, ne_by = ne_by,
       n_below = sum(top$latest_score < CFG$bands[2]), n_vlow = sum(top$latest_score < CFG$bands[1]),
       best = top[1, ], worst = top[nrow(top), ],
       gaps = sum(long$result == "No" & long$evaluable), n_districts = nrow(units),
       n_missing = sum(units$missing), n_implaus = sum(units$implausible), n_low = sum(units$low, na.rm = TRUE),
       n_code_bad = sum(sc$code_ok %in% FALSE),
       med_delay_all = suppressWarnings(median(ev$med_delay[ev$med_delay >= 0], na.rm = TRUE)), n_late = sum(ev$med_delay > CFG$delay_max_days, na.rm = TRUE), n_delay_known = sum(!is.na(ev$med_delay)),
       lq_scope_pct_all = { z <- sc %>% filter(lq_expected, !small, lq_scope_n > 0, !(lq_unlinked & is.na(lq_lots))); ifelse(nrow(z), 100 * sum(z$lq_scope_hit) / sum(z$lq_scope_n), NA_real_) },
       n_lq_unlinked = sum(sc$lq_unlinked & is.na(sc$lq_lots), na.rm = TRUE), n_limited = sum(ev$evidence %in% "Limited"))
}

make_messages <- function(K, ct, pt) {
  per <- pt$periods$period; mb <- K$mean_by
  m1 <- if (nrow(mb) >= 2) {
    d <- mb$mean[2] - mb$mean[1]
    sprintf("The average campaign score %s from %s (%s) to %s (%s), a shift of %+.1f points. The %s figure covers only %d assessable campaign%s and a different set of countries, so read it as a signal, not a verdict.",
            ifelse(d >= 0, "went up", "went down"), pct(mb$mean[1], 1), mb$period[1], pct(mb$mean[2], 1), mb$period[2], d, mb$period[2], mb$n[2], ifelse(mb$n[2] == 1, "", "s"))
  } else sprintf("The average campaign score is %s over %d assessable campaigns. Only one quarter is covered, so no change over time can be shown.", pct(K$mean_score, 1), K$n_eval)
  imp <- ct %>% filter(trend == "Improving") %>% arrange(desc(change)); dec <- ct %>% filter(trend == "Declining") %>% arrange(change)
  m2 <- sprintf("%s %s. %s",
                ifelse(nrow(imp), sprintf("%s moved up", paste0(head(imp$country, 2), " (", sprintf("%+d", as.integer(head(imp$change, 2))), ")", collapse = " and ")), "No country moved up"),
                ifelse(nrow(dec), sprintf("whereas %s slipped back (%s)", paste0(head(dec$country, 2), collapse = " and "), paste(sprintf("%+d", as.integer(head(dec$change, 2))), collapse = ", ")), "and none slipped back"),
                sprintf("%d of %d countries are still under %d%% in their latest campaign.", K$n_below, K$n_countries_scored, CFG$bands[2]))
  m3 <- sprintf("Only %d of %d campaigns with a delay figure report within %d days (median delay %s days). LQAS covers %s of the districts in scope. %d campaign%s %s impossible to score, and %d campaign code%s point to another country.",
                K$n_delay_known - K$n_late, K$n_delay_known, CFG$delay_max_days, ifelse(is.finite(K$med_delay_all), sprintf("%.0f", K$med_delay_all), "n/a"), ifelse(is.na(K$lq_scope_pct_all), "n/a", pct(K$lq_scope_pct_all, 0)),
                K$n_ne, ifelse(K$n_ne == 1, "", "s"), ifelse(K$n_ne == 1, "is", "are"), K$n_code_bad, ifelse(K$n_code_bad == 1, "", "s"))
  weak <- pt$ind %>% filter(period == tail(per, 1)) %>% arrange(rate) %>% head(3)
  m4 <- sprintf("In %s the standards most often missed are %s. Support should go to these causes, not just to the headline scores.",
                tail(per, 1), paste0(weak$label, " (", round(weak$rate), "%)", collapse = ", "))
  list(
    list(title = if (nrow(mb) >= 2 && mb$mean[2] >= mb$mean[1]) "Is the improvement broad-based?" else if (nrow(mb) >= 2) "Average results moved down" else "Only one quarter in view", body = m1),
    list(title = "Countries are moving in different directions", body = m2),
    list(title = "Weak records can distort the picture", body = m3),
    list(title = "Act on the root causes behind the scores", body = m4))
}

make_decisions <- function(ct, K) {
  below <- ct %>% filter(!is.na(latest_score), latest_score < CFG$bands[2]) %>% pull(country)
  val <- ct %>% filter(needs_validation) %>% pull(country)
  tibble(
    Action = c(paste0("Clean up ", ifelse(K$n_ne > 0, sprintf("the %d campaign%s that cannot be scored and ", K$n_ne, ifelse(K$n_ne == 1, "", "s")), ""), sprintf("the %d LQAS result group%s that could not be linked to a campaign (%s)", K$n_lq_unlinked, ifelse(K$n_lq_unlinked == 1, "", "s"), ifelse(length(val), list_names(val, 6), "no country flagged"))),
               sprintf("Prepare a recovery plan for the %d countries under %d%% (%s)", length(below), CFG$bands[2], list_names(below, 6)),
               "Re-run this analysis every month to follow the open gaps",
               "Confirm that failed LQAS districts were analysed and revaccinated"),
    Owner = c("Countries", "Countries + AFRO", "AFRO", "Countries"),
    Timeline = c(CFG$days_validate, CFG$days_plan, "Monthly", "Before the following round"),
    Proof = c("Corrected dataset with a short note", "Plan naming the pillar, owner and deadline", "Monthly regional tracker", "Closure proof attached to the next review"))
}

segment_table <- function(ct) {
  defs <- tribble(~segment, ~colour, ~action,
    "Intensive support", COL$red, sprintf("Recovery plan within %s", CFG$days_plan),
    "Active watch", COL$orange, "Review every month and chase the biggest gaps",
    "Focused fixes", COL$navy, "Fix the specific standards missed and check the fix lasts",
    "Sustain gains", COL$green, "Keep the gains and document LQAS follow-up",
    "Validate data first", COL$blue, sprintf("Complete the data or explain the gaps within %s", CFG$days_validate))
  defs %>% rowwise() %>% mutate(
    countries = list(if (segment == "Validate data first") ct$country[ct$needs_validation] else ct$country[ct$segment == segment]),
    n = length(countries)) %>% ungroup()
}

# ----------------------------------------------------------------------------- virus detections (shown beside the scores, NOT scored; 8 Dec 2026)
# AFRO_polio_viruses.csv (refresh_dash_inputs, from the AFRO line list): one row per country, province, onset date, source and virus, with the number of rounds of the
# right vaccine (nOPV2 for type 2, bOPV for types 1 and 3) that started in the detection's DISTRICT after its onset: rounds_after = 0, 1, 2+ or empty (the district is not in the admin data).
# Same definitions as the data agent (metrics outbreak_countries, detections_covered, detections_not_covered): outbreak country = at least one cVDPV or WPV detection, any source,
# in the 12 months before the latest onset of the file. Covered = at least one round after the onset; it does not say whether the child was reached.
load_viruses <- function(path) {
  if (is.null(path) || length(path) == 0 || is.na(path) || !file.exists(path)) return(NULL)
  d <- utils::read.csv(path, colClasses = "character", encoding = "UTF-8", check.names = FALSE, na.strings = "NA")
  need <- c("country", "province", "onset_date", "source", "virus", "rounds_after", "detections")
  if (!all(need %in% names(d))) stop("the virus file lacks the column(s): ", paste(setdiff(need, names(d)), collapse = ", "))
  d %>% transmute(country = toupper(str_squish(country)), province = str_squish(province), onset = as.Date(onset_date), source = toupper(str_squish(source)),
                  virus = str_squish(virus), rounds_after = str_squish(ifelse(is.na(rounds_after), "", rounds_after)), detections = suppressWarnings(as.numeric(detections))) %>%
    filter(!is.na(onset), !is.na(detections))
}

virus_by_country <- function(vir, ct = NULL, window = CFG$virus_window_days) {
  if (is.null(vir) || !nrow(vir)) return(NULL)
  last <- max(vir$onset)
  v <- vir %>% filter(str_detect(toupper(virus), "^(CVDPV|WPV)"), onset > last - window)
  if (!nrow(v)) return(NULL)
  out <- v %>% mutate(ra = ifelse(rounds_after == "", "unknown", rounds_after)) %>% group_by(country) %>% summarise(
      det = sum(detections), human = sum(detections[source != "ENV"]), env = sum(detections[source == "ENV"]),
      cov2 = sum(detections[ra == "2+"]), cov1 = sum(detections[ra == "1"]), notcov = sum(detections[ra == "0"]), unk = sum(detections[ra == "unknown"]),
      first = min(onset), last = max(onset), viruses = paste(sort(unique(virus)), collapse = ", "), .groups = "drop") %>%
    mutate(Country = nice_country(country), located = cov2 + cov1 + notcov, cov_pct = ifelse(located > 0, round(100 * (cov2 + cov1) / located, 1), NA_real_)) %>%
    arrange(desc(det), Country)
  if (!is.null(ct) && nrow(ct)) out <- out %>% left_join(ct %>% transmute(Country = country, score = latest_score, band = as.character(band), risk = as.character(risk), campaign = latest_response), by = "Country")
  else out <- out %>% mutate(score = NA_real_, band = NA_character_, risk = NA_character_, campaign = NA_character_)
  attr(out, "last_onset") <- last; attr(out, "from_onset") <- last - window
  out
}

virus_sheet_table <- function(vc) {
  vc %>% transmute(Country, Detections = det, `Human samples` = human, `Environmental samples` = env,
                   `Covered by 2 or more rounds` = cov2, `Covered by 1 round` = cov1, `Not covered yet` = notcov, `District not found in admin data` = unk,
                   `Covered % (of located detections)` = cov_pct, `First onset` = first, `Last onset` = last, Viruses = viruses,
                   `Latest score` = score, Band = band, Risk = risk, `Latest campaign` = campaign)
}

ch_virus <- function(vc) {
  if (is.null(vc) || !nrow(vc)) return(NULL)
  lev <- c("Covered by 2 or more rounds", "Covered by 1 round", "Not covered yet", "District not found in admin data")
  cols <- c(COL$navy, COL$blue, COL$orange, COL$grey); names(cols) <- lev
  d <- vc %>% mutate(Country = fct_reorder(Country, det))
  long <- d %>% select(Country, cov2, cov1, notcov, unk) %>% pivot_longer(-Country, names_to = "k", values_to = "n") %>%
    mutate(seg = factor(recode(k, cov2 = lev[1], cov1 = lev[2], notcov = lev[3], unk = lev[4]), levels = rev(lev))) %>% filter(n > 0)
  tot <- d %>% mutate(lab = ifelse(is.na(score), comma(det), sprintf("%s  (latest score %s%%)", comma(det), round(score))))
  last <- attr(vc, "last_onset"); frm <- attr(vc, "from_onset")
  ggplot(long, aes(n, Country, fill = seg)) + geom_col(width = 0.72, colour = "white", linewidth = 0.4) +
    geom_text(data = tot, aes(det, Country, label = lab), inherit.aes = FALSE, hjust = -0.08, size = 3.3, colour = COL$text, fontface = "bold") +
    scale_fill_manual(values = cols, breaks = lev, name = NULL, drop = FALSE) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.32)), labels = comma) +
    labs(title = "Virus detections and the rounds that followed",
         subtitle = sprintf("Circulating vaccine-derived or wild virus in outbreak countries, onset %s to %s.\nCovered = a round of the right vaccine started in the district after the onset.", format(frm + 1, "%d %b %Y"), format(last, "%d %b %Y")),
         caption = "Shown beside the latest campaign score; not part of the score. Covered does not tell whether the child was reached.") +
    theme_sia() + theme(legend.position = "bottom", plot.subtitle = element_text(size = 9, colour = COL$muted, hjust = 0), plot.caption = element_text(size = 8, colour = COL$muted, hjust = 0))
}

# ----------------------------------------------------------------------------- provincial timeline of one outbreak country (chart 13)
VIRUS_COL <- c(cVDPV2 = "#3dae8f", VDPV2 = "#9b30e8", aVDPV2 = "#c4c4c4", cVDPV1 = "#e8629f", VDPV1 = "#f0a3c6", cVDPV3 = "#b23ab0", VDPV3 = "#a812a8", WPV1 = "#d94a2b")
VACC_COL <- c(bOPV = "#f5b324", nOPV2 = "#1f77b4", "nOPV2 + bOPV" = "#4cae2b")
vkey <- function(x) gsub("[^A-Z0-9]", "", toupper(iconv(as.character(x), to = "ASCII//TRANSLIT")))
vclass <- function(v) { v <- tolower(as.character(v)); h2 <- grepl("nopv2", v); hb <- grepl("bopv", v)
  ifelse(h2 & hb, "nOPV2 + bOPV", ifelse(h2, "nOPV2", ifelse(hb, "bOPV", NA_character_))) }

# one dot per detection (onset date, province) and one line per round start by province and vaccine, for one country (display name)
virus_timeline <- function(vir, adm, ctry, from = as.Date(CFG$virus_timeline_from)) {
  if (is.null(vir) || !nrow(vir) || is.null(adm) || !nrow(adm)) return(NULL)
  v <- vir[nice_country(vir$country) == ctry & !is.na(vir$onset) & vir$onset >= from & !is.na(vir$province) & nzchar(vkey(vir$province)), ]
  if (!nrow(v)) return(NULL)
  v <- v[rep(seq_len(nrow(v)), pmax(1, ifelse(is.na(v$detections), 1, round(v$detections)))), ]
  v$pk <- vkey(v$province)
  nm <- v %>% count(pk, province) %>% arrange(pk, desc(n)) %>% group_by(pk) %>% slice(1) %>% ungroup() %>% transmute(pk, prov = province)
  v <- left_join(v, nm, by = "pk")
  provs <- sort(unique(v$prov)); v$y <- match(v$prov, provs)
  hi <- max(v$onset); fy <- as.integer(format(from, "%Y")); hy <- as.integer(format(hi, "%Y")); y0 <- max(fy, min(as.integer(format(v$onset, "%Y"))))
  a <- adm[!is.na(adm$SIA_date) & nice_country(adm$Country) == ctry & adm$SIA_date >= from, ]
  a$cls <- vclass(a$Vaccine_type); a <- a[!is.na(a$cls), ]; a$pk <- vkey(a$Province)
  a <- a %>% inner_join(nm, by = "pk") %>% distinct(prov, SIA_date, cls) %>% mutate(y = match(prov, provs))
  if (y0 > fy && any(as.integer(format(a$SIA_date, "%Y")) == y0 - 1L)) y0 <- y0 - 1L   # the year before the first detection, only when rounds were drawn in it
  lo <- as.Date(sprintf("%d-01-01", y0)); v <- v[v$onset >= lo, ]; a <- a[a$SIA_date >= lo, ]
  hx <- max(hi, a$SIA_date, na.rm = TRUE)   # the chart runs to the last detection or the last round started in these provinces, whichever is later
  yrs <- y0:as.integer(format(hx, "%Y"))
  n_yr <- vapply(yrs, function(z) sum(as.integer(format(v$onset, "%Y")) == z), 0L)
  lab <- sprintf("%d (n=%d)", yrs, n_yr)
  v$yl <- factor(lab[match(as.integer(format(v$onset, "%Y")), yrs)], levels = lab)
  a$yl <- factor(lab[match(as.integer(format(a$SIA_date, "%Y")), yrs)], levels = lab)
  rng <- tibble(yl = factor(lab, levels = lab), d0 = as.Date(as.numeric(as.Date(sprintf("%d-01-01", yrs))) - ifelse(yrs == y0, 10, 0), origin = "1970-01-01"),
                d1 = as.Date(pmin(as.numeric(as.Date(sprintf("%d-12-31", yrs))), as.numeric(hx)) + ifelse(yrs == max(yrs), 10, 0), origin = "1970-01-01"))
  list(full = stringr::str_to_title(as.character(v$country[1])), v = v, a = a, provs = provs, yrs = yrs, lab = lab, rng = rng, lo = lo, hi = hx, n_det = nrow(v), n_lines = nrow(a))
}

ch_virus_timeline <- function(tl, ctry) {
  if (is.null(tl)) return(NULL)
  v <- tl$v; a <- tl$a; n <- length(tl$provs)
  bands <- tl$rng[seq(1, nrow(tl$rng), by = 2), "yl"]
  vp <- c(names(VIRUS_COL)[names(VIRUS_COL) %in% v$virus], sort(setdiff(unique(v$virus), names(VIRUS_COL))))
  vcols <- c(VIRUS_COL, setNames(rep("#7a7a7a", length(setdiff(vp, names(VIRUS_COL)))), setdiff(vp, names(VIRUS_COL))))[vp]
  ap <- names(VACC_COL)[names(VACC_COL) %in% a$cls]
  step <- if (length(tl$yrs) <= 2) "1 month" else "2 months"; brk <- function(lim) seq(as.Date(format(lim[1] + 20, "%Y-%m-01")), lim[2] - 4, by = step)
  brk_df <- do.call(rbind, lapply(seq_len(nrow(tl$rng)), function(i) tibble(yl = tl$rng$yl[i], d = brk(c(tl$rng$d0[i] - 3, tl$rng$d1[i] + 3)))))
  p <- ggplot() +
    geom_rect(data = bands, aes(xmin = as.Date(-Inf), xmax = as.Date(Inf), ymin = -Inf, ymax = Inf), fill = "#f4f6f9", inherit.aes = FALSE) +
    geom_blank(data = tl$rng, aes(x = d0), inherit.aes = FALSE) + geom_blank(data = tl$rng, aes(x = d1), inherit.aes = FALSE) +
    geom_hline(yintercept = seq_len(n), colour = "#ebeef2", linewidth = 0.4) +
    geom_vline(data = brk_df, aes(xintercept = d), colour = "#ebeef2", linewidth = 0.4) +
    geom_vline(data = tl$rng[-1, ], aes(xintercept = d0), colour = "#9aa5b4", linewidth = 0.55)
  if (nrow(a)) p <- p + geom_segment(data = a, aes(x = SIA_date, xend = SIA_date, y = y - 0.38, yend = y + 0.38, colour = cls), linewidth = 0.75, lineend = "butt")
  p + geom_point(data = v, aes(onset, y, fill = virus), shape = 21, colour = "#FFFFFF00", stroke = 0.3, size = 2.9, alpha = 0.88) +
    facet_grid(. ~ yl, scales = "free_x", space = "free_x") +
    scale_y_reverse(breaks = seq_len(n), labels = tl$provs, expand = expansion(add = 0.6)) +
    scale_x_date(breaks = brk, date_labels = "%b %Y", expand = expansion(add = 3)) +
    scale_fill_manual(values = vcols, breaks = vp, name = "Legend", guide = guide_legend(order = 1, override.aes = list(shape = 21, size = 3, alpha = 1))) +
    scale_colour_manual(values = VACC_COL, breaks = ap, name = NULL, guide = guide_legend(order = 2, override.aes = list(linewidth = 1))) +
    labs(title = sprintf("Provincial distribution of poliovirus detections and SIAs implemented, %s", ifelse(is.null(tl$full), ctry, tl$full)),
         subtitle = sprintf("Dots: detections by onset date (line list). Lines: round start by province (admin data). Detections: %d \u00B7 rounds drawn: %d. Shown beside the scores, not scored.", tl$n_det, tl$n_lines),
         x = "Month-Year", y = "Province") +
    theme_sia() + theme(legend.position = "right", legend.title = element_text(size = 11, colour = "#1d2530"), legend.text = element_text(size = 9.5, colour = "#1d2530"), legend.spacing.y = unit(2, "pt"), legend.key.height = unit(15, "pt"), legend.margin = margin(0, 0, 0, 0),
                        plot.title = element_text(family = "", face = "plain", size = 13, colour = "#1d2530", margin = margin(b = 2)),
                        strip.text = element_text(face = "bold", size = 11, colour = "#1d2530"), axis.text.x = element_text(angle = 45, hjust = 1, size = 8.5, colour = "#5b6675"),
                        axis.text.y = element_text(size = 9.5, colour = "#5b6675"), axis.title = element_text(size = 11, colour = "#1d2530"), panel.spacing.x = unit(0, "lines"),
                        plot.subtitle = element_text(size = 9, colour = "#5b6675", hjust = 0, margin = margin(b = 6)),
                        panel.grid.major = element_blank(), panel.grid.minor = element_blank(), panel.background = element_rect(fill = "white", colour = NA), plot.background = element_rect(fill = "white", colour = NA))
}

virus_timeline_file <- function(chdir, ctry) file.path(chdir, paste0("13_virus_timeline_", tolower(gsub("[^A-Za-z0-9]+", "_", ctry)), ".png"))
virus_timeline_dim <- function(tl) c(15, max(3.6, 0.36 * length(tl$provs) + 2.2))


# ----------------------------------------------------------------------------- reading notes (kept in the workbook, not on the slides)
reading_notes <- function(res) {
  K <- res$K
  lq <- ifelse(is.na(K$lqas_max), "no LQAS data were found", sprintf("LQAS data end on %s; later campaigns have no LQAS result yet and are not penalised", format(K$lqas_max)))
  lim <- list(list(label = "Standards: ", value = "working defaults (workbook, sheet Standards) to be confirmed by the technical team", col = COL$navy),
              list(label = "Coverage: ", value = "coverage standard (IM districts at 95% or more) is computed from the independent monitoring (IM) data; a campaign without IM results counts as not met; administrative coverage is kept in the workbook for reference", col = COL$navy),
              list(label = "Districts conducted LQAS based on the scope: ", value = sprintf("districts in the campaign scope (Scope file) compared with districts that have an LQAS result; target: %d%% of the districts in scope", CFG$lqas_scope_min), col = COL$navy),
              list(label = "LQAS: ", value = lq, col = COL$navy),
              list(label = "LQAS districts passed: ", value = "a district passes LQAS when it meets the decision rule recorded in the LQAS file; results are grouped by the quarter of the LQAS date; campaigns are the rounds of the campaign calendar (Finished or In Progress; rounds on hold are excluded) that started in the quarter", col = COL$navy),
              list(label = "Shown, not scored: ", value = sprintf("LQ4 refusals (at most %g%% of sampled children) and the IM social-mobilisation view (awareness 80%%, coverage 90%%) inform the discussion but do not change the score", CFG$noncomp_max), col = COL$navy),
              list(label = "Virus detections: ", value = "shown beside the scores, not scored (sheet Virus_by_country, chart 12, and chart 13: one provincial timeline per outbreak country, detections as dots and round starts by province as lines). Outbreak countries = a circulating vaccine-derived or wild virus detected in the 12 months before the latest onset of the virus file; covered = a round of the right vaccine started in the detection's district after its onset (it does not say whether the child was reached); detections whose district is not in the admin data are shown apart", col = COL$navy),
              list(label = "Comparisons: ", value = "quarters can include different countries and campaigns; changes are indicative", col = COL$navy),
              list(label = "Not included: ", value = "financing and microplan timeliness; IM results enter only through the awareness-vs-coverage view", col = COL$navy))
  tibble(Topic = trimws(sub(":\\s*$", "", vapply(lim, function(z) z$label, ""))), Note = vapply(lim, function(z) z$value, ""))
}

# ----------------------------------------------------------------------------- 8. EXCEL
# sheets about pending admin data, written by the full review and by the "pending only" run (one definition)
add_pending_sheets <- function(wb, add, res, from, to) {
  if (!is.null(res$completeness) && nrow(res$completeness)) tryCatch(add("Data_completeness", res$completeness, c(18, 34, 9, 12, 10, 22, 22, 12, 46, 46, 60, 60, 44)), error = function(e) msg("Sheet Data_completeness not written:", conditionMessage(e)))
  if (!is.null(res$pending) && nrow(res$pending$rounds)) tryCatch({
      add("Pending_admin_data", res$pending$rounds, c(18, 34, 9, 12, 11, 11, 11, 15, 12, 11, 10, 44, 16, 16, 40))
      add("Pending_admin_districts", res$pending$districts, c(18, 34, 9, 12, 11, 24, 30, 32))
      nt <- nrow(res$pending$rounds) + 3
      writeData(wb, "Pending_admin_data", sprintf("Districts of the scope (Scope file) of rounds started between %s and %s (as of %s) with no admin record, or a record without the number vaccinated. Shown: rounds started in the last %d days, and older rounds with nothing received although an LQAS or IM exists. Districts still missing in rounds that were partly received: sheet Pending_admin_districts (a round with nothing received is pending as a whole). Not shown: %d older rounds with %d districts still without a figure (the share of complete districts of every round is in sheet Data_completeness).", format(res$pending$from %||% from), format(res$pending$to %||% to), format(res$pending$asof), res$pending$recent_days, res$pending$older_partial_rounds, res$pending$older_partial_districts), startRow = nt, startCol = 1)
      if (nrow(res$pending$held)) writeData(wb, "Pending_admin_data", sprintf("Left out, on hold in the scope (not yet implemented, no admin data): %s", paste(head(res$pending$held$label, 12), collapse = "; ")), startRow = nt + 2, startCol = 1)
      add("Pending_admin_slide", (res$pending$table_sheet %||% res$pending$table) %>% mutate(`Start date` = format(`Start date`, "%d %b %Y")), c(18, 40, 14, 14, 16, 26, 16))
      if (!is.null(res$pending$name_matches) && nrow(res$pending$name_matches)) add("Pending_name_matches", res$pending$name_matches, c(18, 34, 9, 34, 34, 52, 8))
      if (!is.null(res$pending$not_conducted) && nrow(res$pending$not_conducted)) add("Not_conducted_rounds", res$pending$not_conducted %>% mutate(`Round start` = format(`Round start`, "%d %b %Y")), c(18, 34, 9, 14, 11, 11, 52, 60, 14, 14, 14))
      if (nrow(res$pending$omitted)) writeData(wb, "Pending_admin_data", sprintf("Not shown: %d older round(s) in the scope with admin records but no vaccinated figure: %s", nrow(res$pending$omitted), paste(head(res$pending$omitted$label, 12), collapse = "; ")), startRow = nt + 1, startCol = 1)
    }, error = function(e) msg("Sheet Pending_admin_data not written:", conditionMessage(e)))
  invisible(wb)
}

# what the figures are built on: the dates a reader needs before trusting an answer (sheet Data_as_of)
data_stamp <- function(admin_path, adm, lqas_path, lqas_max, scope_path, im_path, from, to, mode, vir_path = NULL, vir_end = NA) {
  mt <- function(p) if (is.null(p) || length(p) == 0 || is.na(p) || !file.exists(p)) "n/a" else format(file.info(p)$mtime, "%Y-%m-%d %H:%M")
  fl <- function(p) if (is.null(p) || length(p) == 0 || is.na(p)) "not found" else basename(p)
  tibble(Item = c("Run date", "Run mode", "Period", "Admin file", "Admin file saved", "Admin records end", "LQAS file", "LQAS file saved", "LQAS results end", "Scope file", "Scope file saved", "IM file", "IM file saved", "Newest country submission seen by the Operations Center", if (mode != "pending") c("Virus file", "Virus onsets end")),
         Value = c(format(Sys.Date()), mode, paste(format(from), "to", format(to)), fl(admin_path), mt(admin_path), format(suppressWarnings(max(adm$SIA_date, na.rm = TRUE))),
                   fl(lqas_path), mt(lqas_path), ifelse(is.na(lqas_max), "n/a", format(lqas_max)), fl(scope_path), mt(scope_path), fl(im_path), mt(im_path), ifelse(is.na(ops_last_seen()), "not available", ops_last_seen()),
                   if (mode != "pending") c(fl(vir_path), ifelse(is.null(vir_end) || is.na(vir_end), "n/a", format(vir_end)))))
}

write_pending_workbook <- function(res, file, from, to) {
  library(openxlsx)
  wb <- createWorkbook(); hs <- createStyle(fontColour = "white", fgFill = COL$navy, textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE, border = "bottom")
  add <- function(name, df, widths = NULL) {
    addWorksheet(wb, name); writeData(wb, name, df, headerStyle = hs, withFilter = TRUE); freezePane(wb, name, firstRow = TRUE)
    setColWidths(wb, name, cols = seq_len(ncol(df)), widths = if (is.null(widths)) "auto" else widths)
  }
  add("Data_as_of", res$stamp, c(24, 70))
  add_pending_sheets(wb, add, res, from, to)
  saveWorkbook(wb, file, overwrite = TRUE)
}

# The tables shown in the workbook (sheets Country_summary and Campaign_geography) and in the Executive Review tab of AFRO-Dash: one definition
country_summary_table <- function(res) res$country %>% transmute(Country = country, `Latest score` = latest_score, Band = as.character(band), Risk = as.character(risk), Trend = trend, `First score` = first_score, Change = change,
  `Latest campaign` = latest_response, Round = latest_round, `Latest date` = latest_date, `Evaluable campaigns` = n_eval, `Campaigns in period` = n_campaigns,
  Evidence = latest_evidence, Segment = segment, `Needs validation` = ifelse(needs_validation, "Yes", ""), `Indicators not met (latest)` = failed)
geography_table <- function(res) res$camp %>% select(key, Country = country, Campaign = Response, Round = Round_Add) %>% inner_join(res$geo, by = "key") %>% arrange(Country, Campaign, Round) %>%
  transmute(Country, Campaign, Round, `Type (geography)` = ifelse(geo_type == "", "not verified", geo_type), `Provinces in the country` = provinces_total, `Provinces that took part` = provinces_took_part, `Share %` = round(100 * share), `Districts in the data` = districts_in_data, `Districts found on the map` = districts_matched, `Type named in the campaign code` = siatype(Campaign), `Provinces not covered` = provinces_not_covered)

write_workbook <- function(res, file) {
  library(openxlsx)
  wb <- createWorkbook(); hs <- createStyle(fontColour = "white", fgFill = COL$navy, textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE, border = "bottom")
  add <- function(name, df, widths = NULL) {
    addWorksheet(wb, name); writeData(wb, name, df, headerStyle = hs, withFilter = TRUE); freezePane(wb, name, firstRow = TRUE)
    setColWidths(wb, name, cols = seq_len(ncol(df)), widths = if (is.null(widths)) "auto" else widths)
  }
  K <- res$K
  readme <- tibble(Item = c("Title", "Period", "Data (admin)", "Data (LQAS)", "LQAS data end", "Campaign rounds", "Evaluable", "Not evaluable (N/E)", "Rounds too small to score", "Score", "Indicators", "Band", "Trend", "Segments", "Limits"),
    Description = c(res$title, paste(format(K$from), "to", format(K$to)), res$admin_file, res$lqas_file %||% "not found", ifelse(is.na(K$lqas_max), "n/a", format(K$lqas_max)),
      K$n_campaigns, K$n_eval, K$n_ne, K$n_small,
      "Score = indicators met / indicators evaluable x 100 (equal weights). A missing record (coverage, report date, LQAS result) counts as not met; only an LQAS that cannot yet be due is N/E. Every campaign round is scored.",
      "See sheet Indicators: pillar, standard, and the number met / not met / N/E for every campaign in Indicator_results.",
      sprintf("Latest evaluable score: below %d%% | %d-%d%% | %d-%d%% | %d%% or above", CFG$bands[1], CFG$bands[1], CFG$bands[2] - 1, CFG$bands[2], CFG$bands[3] - 1, CFG$bands[3]),
      sprintf("First vs latest evaluable campaign; change within +/-%d points = No change", CFG$trend_tol),
      "Intensive support: score below the first band or below the second band and declining | Active watch | Focused fixes | Sustain gains | Validate data first (cross-cutting: N/E, limited evidence, or LQAS results not linked to the campaign)",
      "The standards in sheet Standards are working defaults to be confirmed by the technical team. Coverage (COV1) comes from the IM data; a campaign without IM results counts as not met."))
  add("README", readme, c(26, 120)); add("Reading_notes", reading_notes(res), c(24, 140))
  if (!is.null(res$stamp)) add("Data_as_of", res$stamp, c(24, 70))
  add("Country_summary", country_summary_table(res), c(22, 10, 14, 11, 24, 10, 9, 36, 8, 12, 11, 11, 10, 20, 11, 70))
  tryCatch(heat_rounds_sheet(wb, "Chart_by_round", res$country, res$long), error = function(e) msg("Sheet Chart_by_round not written:", conditionMessage(e)))
  tryCatch(summary_by_country_sheet(wb, "Summary_by_country", res$country, res$long, res$camp, res$geo), error = function(e) msg("Sheet Summary_by_country not written:", conditionMessage(e)))
  add_pending_sheets(wb, add, res, K$from, K$to)
  if (!is.null(res$virus) && nrow(res$virus)) tryCatch({
      add("Virus_by_country", virus_sheet_table(res$virus), c(22, 11, 10, 14, 14, 11, 11, 16, 14, 12, 12, 30, 9, 14, 11, 34))
      writeData(wb, "Virus_by_country", sprintf("Outbreak countries: a circulating vaccine-derived (cVDPV) or wild virus detected from %s to %s (12 months before the latest onset of the virus file). Covered = at least one round of the right vaccine (nOPV2 for type 2, bOPV for types 1 and 3) started in the detection's district after its onset; it does not tell whether the child was reached. 'District not found' = the district is not in the admin data. Covered %% is taken over the detections whose district was found. Shown beside the scores, not scored.", format(attr(res$virus, "from_onset") + 1), format(attr(res$virus, "last_onset"))), startRow = nrow(res$virus) + 3, colNames = FALSE)
    }, error = function(e) msg("Sheet Virus_by_country not written:", conditionMessage(e)))
  if (!is.null(res$geo) && nrow(res$geo)) tryCatch(add("Campaign_geography", geography_table(res), c(18, 34, 9, 14, 12, 12, 9, 12, 12, 16, 70)),
      error = function(e) msg("Sheet Campaign_geography not written:", conditionMessage(e)))
  add("Campaign_scores", res$camp %>% transmute(Country = country, Response, Round = Round_Add, Date = date, Period = period, Vaccine = vaccine, Districts = n_districts, Status = status, Score = score,
        `Indicators met` = n_yes, `Not met` = n_no, `N/E` = n_ne, Evidence = evidence, `Coverage %` = round(cov_total, 1), `Districts >= std % (admin, reference)` = round(share_ge95, 1), `IM districts` = im_n, `IM districts >= std` = im_n95, `IM districts >= std %` = round(im_share95, 1), `IM link` = im_src,
        `Districts < low %` = round(share_low, 1), `Complete %` = round(complete, 1), `Implausible %` = round(implaus, 1), `Median report delay (d)` = med_delay,
        `Districts in scope` = lq_scope_n, `In scope with LQAS` = lq_scope_hit, `LQAS reach %` = round(lq_scope_pct, 1), `Scope source` = scope_src, `LQAS districts` = lq_lots, `LQAS pass %` = round(lq_pass, 1),
        `LQ4 refusal % (shown, not scored)` = round(lq_noncomp, 2), `LQ4 within standard` = ifelse(is.na(lq_noncomp), "N/E", ifelse(lq_noncomp <= CFG$noncomp_max, "Yes", "No"))), c(20, 34, 8, 12, 10, 16, 10, 22, 8, 9, 8, 6, 9, 10, 12, 12, 10, 11, 12, 11, 12, 11, 12, 9, 10, 16, 14))
  if (!is.null(res$imq)) add("IM_awareness_vs_coverage", res$imq %>% transmute(Country = cname, Province = province, District = district, `Caregiver awareness %` = round(100 * awareness, 1), `IM coverage %` = round(100 * cv, 1), `Children missed` = missed, `IM rounds` = campaigns, Quadrant = as.character(quadrant)) %>% arrange(Quadrant, Country, District), c(22, 22, 26, 14, 12, 12, 9, 38))
  if (!is.null(res$calendar) && nrow(res$calendar)) {
    qq <- res$lqas_t$periods
    cal <- res$calendar %>% mutate(Quarter = qlabel(date)) %>% filter(date >= as.Date(res$K$from), date <= as.Date(res$K$to)) %>% arrange(date, country, response, rn)
    add("Campaign_calendar", cal %>% transmute(Country = nice_country(country), `Campaign code` = response, Round = paste("Round", rn), `Round start date` = date, Quarter, `Round status` = status,
                                               `Counted on the LQAS slide` = ifelse(Quarter %in% qq, "Yes", "")), c(22, 36, 10, 16, 12, 14, 22))
  }
  add("Indicator_results", res$long %>% transmute(Country = country, Response, Round = Round_Add, Date = date, Period = period, Pillar = pillar, Indicator = label, Standard = standard_text, Value = round(value, 1), Result = result), c(20, 34, 8, 12, 10, 18, 28, 60, 10, 9))
  if (!is.null(res$date_fixes) && nrow(res$date_fixes))
    add("Report_date_fixes", res$date_fixes %>% transmute(Country = nice_country(Country), `Campaign code` = Response, Round, `Campaign date (admin file)` = sia_date, `Campaign date (calendar)` = calendar_date,
                                                           `Report date before` = report_before, `Report date after` = report_after, Records = records), c(20, 34, 8, 16, 16, 16, 16, 9))
  { hrt <- tryCatch(heat_rounds_table(res$country, res$long), error = function(e) tibble())
    if (nrow(hrt)) add("Indicators_by_round", hrt, c(18, 20, 10, 12, 18, 16, 14, 16, 14, 14, 14, 14, 14)) }
  add("Indicators", IND %>% transmute(ID = id, Pillar = pillar, Indicator = label, Standard = standard_text), c(8, 20, 30, 70))
  add("By_indicator_period", res$periods$ind %>% transmute(ID = id, Pillar = pillar, Indicator = label, Period = period, `Campaigns evaluated` = n, Met = met, `Share met %` = round(rate, 1)), c(8, 20, 30, 10, 12, 8, 12))
  add("By_pillar_period", res$periods$pillar %>% transmute(Pillar = pillar, Period = period, `Indicator results` = n, Met = met, `Share met %` = round(rate, 1)), c(22, 10, 14, 8, 12))
  if (nrow(res$lqas_t$all)) {
    add("LQAS_passed_all", res$lqas_t$all %>% transmute(Period = period, `LQAS districts` = lots, `Districts passed` = passed, `Districts passed %` = round(rate, 1), Campaigns = campaigns, `Campaigns accepted` = accepted, `Campaigns accepted %` = round(accepted_rate, 1), Countries = countries), c(12, 12, 12, 14, 12, 18, 20, 12))
    add("LQAS_by_campaign", res$lqas_t$by_campaign %>% transmute(Country = country, `Campaign code (LQAS file)` = Response, Round = Round_Add, Quarter = period, `LQAS districts` = lots, `Districts passed` = passed, `Districts passed %` = round(rate, 1), `Campaign accepted` = ifelse(accepted, "Yes", "No"), `First LQAS date` = as.character(first), `Last LQAS date` = as.character(last)), c(18, 36, 10, 12, 12, 12, 14, 16, 16, 16))
    add("LQAS_passed_zoom", res$lqas_t$zoom %>% transmute(Country = country, Period = period, `LQAS districts` = lots, `Districts passed` = passed, `Districts passed %` = round(rate, 1), Campaigns = campaigns), c(20, 12, 12, 12, 14, 12))
  }
  add("Segments", res$segments %>% transmute(Segment = segment, Countries = n, List = map_chr(countries, ~ paste(.x, collapse = ", ")), Action = action), c(22, 10, 80, 60))
  dq <- tibble(Measure = c("District records", "Without target or vaccinated figure", sprintf("Coverage above %d%%", CFG$cov_ceiling), sprintf("Coverage below %d%%", CFG$cov_low), "Rounds scored", "Not evaluable (N/E)", "Evaluable with limited evidence", "Campaign code not matching the country", "Rounds too small to score", "Indicator results not met (gaps)"),
               Value = c(K$n_districts, K$n_missing, K$n_implaus, K$n_low, K$n_campaigns, K$n_ne, K$n_limited, K$n_code_bad, K$n_small, K$gaps))
  add("Data_quality", dq, c(46, 14))
  add("District_flags", res$units %>% filter(missing | implausible) %>% transmute(Country = nice_country(Country), Response, Round = Round_Add, Province, District, Date = sia_date, Target = pop, Vaccinated = vac, `Coverage %` = round(cv, 1),
        Flag = ifelse(missing, "Missing target or vaccinated", "Implausible coverage")) %>% head(20000), c(20, 34, 8, 22, 26, 12, 12, 12, 11, 28))
  add("Decisions", res$decisions, c(90, 18, 40, 48))
  if (!is.null(res$lqas_unmatched) && nrow(res$lqas_unmatched)) add("LQAS_not_matched", res$lqas_unmatched)
  add("Standards", tibble(Setting = names(CFG)[map_lgl(CFG, ~ is.numeric(.x) && length(.x) == 1)], Value = unlist(CFG[map_lgl(CFG, ~ is.numeric(.x) && length(.x) == 1)])), c(24, 12))
  cs <- createStyle(bgFill = "#F6D9E0"); cg <- createStyle(bgFill = "#D6EBE0")
  for (sh in c("Country_summary", "Campaign_scores")) {
    col <- if (sh == "Country_summary") 2 else 9
    conditionalFormatting(wb, sh, cols = col, rows = 2:2000, rule = paste0("AND(ISNUMBER(", int2col(col), "2),", int2col(col), "2<", CFG$bands[2], ")"), style = cs)
    conditionalFormatting(wb, sh, cols = col, rows = 2:2000, rule = paste0("AND(ISNUMBER(", int2col(col), "2),", int2col(col), "2>=", CFG$bands[3], ")"), style = cg)
  }
  saveWorkbook(wb, file, overwrite = TRUE)
}

# ----------------------------------------------------------------------------- 9. NARRATIVE (HTML + Markdown)
write_narrative <- function(res, html_file, md_file) {
  K <- res$K; ct <- res$country; msgs <- res$messages
  span <- sprintf("%s – %s", format(K$from, "%b %Y"), format(K$to, "%b %Y"))
  esc <- function(x) htmltools::htmlEscape(x)
  tile <- function(big, label, sub, col = COL$navy) sprintf('<div style="flex:1;min-width:150px;border:1px solid #D5DDD8;border-radius:10px;padding:12px 16px;background:#fff"><div style="font-size:28px;font-weight:800;color:%s">%s</div><div style="font-weight:700;color:#22313A">%s</div><div style="color:#66737A;font-size:13px">%s</div></div>', col, esc(big), esc(label), esc(sub))
  mb <- K$mean_by
  tiles <- paste0(
    tile(pct(K$mean_score, 1), "Average campaign score", sprintf("%d assessable campaigns", K$n_eval)),
    if (nrow(mb) >= 2) tile(pct(mb$mean[2], 1), sprintf("%s mean score", mb$period[2]), sprintf("vs %s in %s", pct(mb$mean[1], 1), mb$period[1])) else "",
    tile(K$n_campaigns, "Rounds scored", sprintf("%d countries", K$n_countries)),
    tile(K$n_ne, "Campaigns left unscored", ifelse(K$n_ne == 0, "all evaluable", "to complete or justify"), COL$red))
  cards <- paste0(map_chr(seq_along(msgs), function(i) sprintf('<div style="flex:1 1 45%%;min-width:260px;background:#F1F4EF;border:1px solid #D5DDD8;border-radius:10px;padding:12px 16px"><div style="font-weight:800;color:%s">%d &nbsp; %s</div><div style="color:#22313A;margin-top:4px">%s</div></div>', COL$navy, i, esc(msgs[[i]]$title), esc(msgs[[i]]$body))), collapse = "")
  rows <- paste0(map_chr(seq_len(nrow(ct %>% filter(!is.na(latest_score)))), function(i) {
    r <- ct %>% filter(!is.na(latest_score)) %>% arrange(desc(latest_score)) %>% slice(i)
    sprintf('<tr><td>%s</td><td style="text-align:right;font-weight:700;color:%s">%s</td><td>%s</td><td>%s</td><td>%s</td></tr>', esc(r$country), band_colour(r$band), paste0(r$latest_score, "%"), esc(r$trend), esc(r$segment), esc(r$failed))
  }), collapse = "")
  dec <- paste0(map_chr(seq_len(nrow(res$decisions)), function(i) with(res$decisions[i, ], sprintf("<tr><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>", esc(Action), esc(Owner), esc(Timeline), esc(Proof)))), collapse = "")
  html <- sprintf('<div style="font-family:Segoe UI,Arial,sans-serif;color:#22313A;max-width:1100px">
<h2 style="color:%s;margin:0">%s</h2><div style="color:#66737A;margin-bottom:12px">%s | %s | %d countries | %d campaign rounds</div>
<div style="display:flex;gap:12px;flex-wrap:wrap;margin-bottom:14px">%s</div>
<div style="display:flex;gap:12px;flex-wrap:wrap;margin-bottom:16px">%s</div>
<h3 style="color:%s">Latest scorable campaign by country</h3>
<table style="border-collapse:collapse;width:100%%" border="0" cellpadding="5"><tr style="background:%s;color:#fff"><th align="left">Country</th><th align="right">Score</th><th align="left">Trend</th><th align="left">Segment</th><th align="left">Indicators not met</th></tr>%s</table>
<h3 style="color:%s">Commitments</h3><table style="border-collapse:collapse;width:100%%" border="0" cellpadding="5"><tr style="background:%s;color:#fff"><th align="left">Action</th><th align="left">Owner</th><th align="left">Timeline</th><th align="left">Proof</th></tr>%s</table>
<p style="color:#66737A;font-size:12px">Score = standards met / standards assessable x 100. Standards are working defaults (see the Standards sheet of the workbook). Source: AFRO administrative data%s.</p></div>',
    COL$navy, esc(res$title), esc(CFG$org), esc(span), K$n_countries, K$n_campaigns, tiles, cards, COL$navy, COL$navy, rows, COL$navy, COL$navy, dec,
    ifelse(is.null(res$lqas_file), "", " and LQAS data"))
  writeLines(html, html_file, useBytes = TRUE)
  md <- c(sprintf("# %s", res$title), sprintf("*%s | %s*", CFG$org, span), "",
          sprintf("**Average campaign score %s** over %d assessable campaigns; %d left unscored; %d of %d countries under %d%%.", pct(K$mean_score, 1), K$n_eval, K$n_ne, K$n_below, K$n_countries_scored, CFG$bands[2]), "",
          unlist(map(seq_along(msgs), function(i) c(sprintf("**%d. %s**", i, msgs[[i]]$title), msgs[[i]]$body, ""))),
          "## Latest scorable campaign by country", "", "| Country | Score | Trend | Segment | Indicators not met |", "|---|---:|---|---|---|",
          map_chr(seq_len(nrow(ct %>% filter(!is.na(latest_score)))), function(i) { r <- ct %>% filter(!is.na(latest_score)) %>% arrange(desc(latest_score)) %>% slice(i); sprintf("| %s | %s%% | %s | %s | %s |", r$country, r$latest_score, r$trend, r$segment, r$failed) }),
          "", "## Commitments", "", "| Action | Owner | Timeline | Proof |", "|---|---|---|---|",
          map_chr(seq_len(nrow(res$decisions)), function(i) with(res$decisions[i, ], sprintf("| %s | %s | %s | %s |", Action, Owner, Timeline, Proof))),
          "", "## Reading notes and limits", "", {rn <- reading_notes(res); sprintf("- **%s:** %s", rn$Topic, rn$Note)})
  writeLines(md, md_file, useBytes = TRUE)
}

# ----------------------------------------------------------------------------- 10. POWERPOINT
FONT  <- "Segoe UI"   # body text
SERIF <- "Georgia"    # titles and big numbers
fpt <- function(size = 14, bold = FALSE, col = COL$text, italic = FALSE, font = FONT) officer::fp_text(font.size = size, bold = bold, color = col, italic = italic, font.family = font)
ch  <- function(txt, size = 14, bold = FALSE, col = COL$text, italic = FALSE, font = FONT) flextable::as_chunk(txt, props = fpt(size, bold, col, italic, font))
brd <- function(col = "#D5DDD8", w = 1) officer::fp_border(color = col, width = w)

make_template_169 <- function() {
  tpl <- system.file("template", "template.pptx", package = "officer")
  tmp <- tempfile("tpl"); dir.create(tmp); utils::unzip(tpl, exdir = tmp)
  f <- file.path(tmp, "ppt", "presentation.xml")
  x <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  x <- sub("<p:sldSz[^>]*/>", '<p:sldSz cx="12192000" cy="6858000"/>', x)
  writeLines(x, f, useBytes = TRUE)
  out <- tempfile(fileext = ".pptx"); old <- setwd(tmp); on.exit(setwd(old))
  zip::zip(out, files = list.files(".", recursive = TRUE, all.files = TRUE), mode = "mirror")
  out
}

tbl_base <- function(ft, w, h = NULL) {
  ft <- ft %>% flextable::border_remove() %>% flextable::padding(padding.left = 8, padding.right = 8, padding.top = 4, padding.bottom = 4) %>%
    flextable::set_table_properties(layout = "fixed")
  ft <- flextable::width(ft, width = w / flextable::ncol_keys(ft)) 
  ft
}

ft_tile <- function(big, big_col, label, sub, w, h) {
  ft <- flextable::flextable(data.frame(a = ""))
  ft <- flextable::delete_part(ft, "header")
  ft <- flextable::compose(ft, j = 1, value = flextable::as_paragraph(ch(toupper(label), 10.5, TRUE, COL$muted), ch("\n"), ch(big, 28, TRUE, COL$text), ch(if (nzchar(sub)) paste0("\n", sub) else "", 11, FALSE, COL$muted)))
  ft <- tbl_base(ft, w) %>% flextable::align(align = "left") %>% flextable::valign(valign = "center") %>% flextable::padding(padding.left = 16)
  ft <- flextable::height(ft, height = h) %>% flextable::hrule(rule = "exact") %>% flextable::width(width = w)
  attr(ft, "card_col") <- big_col
  ft
}

ft_banner <- function(txt, w, h = 0.55, bg = COL$navy, col = "white", size = 16) {
  ft <- flextable::flextable(data.frame(a = "")) %>% flextable::delete_part("header")
  ft <- flextable::compose(ft, j = 1, value = flextable::as_paragraph(ch(txt, size, TRUE, col))) %>% tbl_base(w) %>%
    flextable::bg(bg = bg) %>% flextable::align(align = "center") %>% flextable::valign(valign = "center")
  flextable::height(ft, height = h) %>% flextable::hrule(rule = "exact") %>% flextable::width(width = w)
}

# lines: list of list(label, value, colour)
ft_panel <- function(header, lines, col, w, h, hh = 0.4, size = 13) {
  ft <- flextable::flextable(data.frame(a = c(header, ""))) %>% flextable::delete_part("header")
  ft <- flextable::compose(ft, i = 1, j = 1, value = flextable::as_paragraph(ch(header, 14, TRUE, col)))
  body <- if (!length(lines)) list(ch("Nothing to report", size, FALSE, COL$muted)) else
    unlist(lapply(seq_along(lines), function(i) { L <- lines[[i]]
      c(list(ch(if (i > 1) "\n" else "", size), ch(paste0("\u25B8 ", L$label), size, FALSE, COL$text), ch(L$value, size, TRUE, L$col %||% col))) }), recursive = FALSE)
  ft <- flextable::compose(ft, i = 2, j = 1, value = do.call(flextable::as_paragraph, body))
  ft <- tbl_base(ft, w) %>% flextable::align(i = 1, align = "left") %>% flextable::valign(i = 1, valign = "bottom") %>% flextable::valign(i = 2, valign = "center") %>%
    flextable::padding(i = 1, padding.left = 16, padding.top = 12) %>% flextable::padding(i = 2, padding.left = 16, padding.top = 4)
  ft <- flextable::border(ft, i = 1, border.bottom = brd("#E3E7E4", 1), part = "body")
  ft <- flextable::height(ft, i = 1, height = hh + 0.08) %>% flextable::height(i = 2, height = h - hh - 0.08) %>% flextable::hrule(rule = "exact") %>% flextable::width(width = w)
  attr(ft, "card_col") <- col
  ft
}

# rows: data.frame(bar, c1, c2, c3, c4) ; widths in inches
ft_rows <- function(df, colours, widths, h, sizes = c(13, 11, 13, 12), row_bg = c("#E7F0EE", "#F2F6F3")) {
  ft <- flextable::flextable(df) %>% flextable::delete_part("header")
  n <- nrow(df)
  for (i in seq_len(n)) {
    ft <- flextable::compose(ft, i = i, j = 2, value = flextable::as_paragraph(ch(df[[2]][i], sizes[1], TRUE, COL$navy)))
    ft <- flextable::compose(ft, i = i, j = 3, value = flextable::as_paragraph(ch(df[[3]][i], sizes[2], FALSE, COL$muted)))
    ft <- flextable::compose(ft, i = i, j = 4, value = flextable::as_paragraph(ch(df[[4]][i], sizes[3], TRUE, COL$text)))
    ft <- flextable::compose(ft, i = i, j = 5, value = flextable::as_paragraph(ch(df[[5]][i], sizes[4], FALSE, COL$text)))
    ft <- flextable::compose(ft, i = i, j = 1, value = flextable::as_paragraph(ch(" ", 8)))
    ft <- flextable::bg(ft, i = i, j = 1, bg = colours[i]) %>% flextable::bg(i = i, j = 2:5, bg = row_bg[(i %% 2) + 1])
  }
  ft <- flextable::border_remove(ft) %>% flextable::set_table_properties(layout = "fixed") %>% flextable::valign(valign = "center") %>%
    flextable::padding(padding.left = 8, padding.right = 8) %>% flextable::border_inner_h(border = brd("white", 6))
  for (j in seq_along(widths)) ft <- flextable::width(ft, j = j, width = widths[j])
  flextable::height(ft, height = h) %>% flextable::hrule(rule = "exact")
}

mix_white <- function(col, k = 0.88) { v <- grDevices::col2rgb(col)[, 1]; grDevices::rgb(v[1] + (255 - v[1]) * k, v[2] + (255 - v[2]) * k, v[3] + (255 - v[3]) * k, maxColorValue = 255) }
# card background: white, hairline border and a thin coloured line along the rounded top edge (no shadow) (drawn as a picture behind the editable table)
card_png <- function(w, h, col, m = 0.16) {
  f <- tempfile(fileext = ".png"); W <- w + 2 * m; H <- h + 2 * m
  ragg::agg_png(f, width = W, height = H, units = "in", res = 200, background = "transparent")
  grid::grid.newpage(); u <- function(v) grid::unit(v, "in"); b <- 0.014
  grid::grid.roundrect(x = u(m + w / 2), y = u(m + h / 2), width = u(w), height = u(h), r = u(0.07), gp = grid::gpar(fill = "#DCE2DF", col = NA))
  grid::grid.roundrect(x = u(m + w / 2), y = u(m + h / 2), width = u(w - 2 * b), height = u(h - 2 * b), r = u(0.065), gp = grid::gpar(fill = mix_white(col, 0.45), col = NA))
  grid::grid.roundrect(x = u(m + w / 2), y = u(m + (h - 0.028) / 2), width = u(w - 2 * b), height = u(h - 2 * b - 0.028), r = u(0.065), gp = grid::gpar(fill = "white", col = NA))
  grDevices::dev.off(); f
}
pp_add <- function(x, obj, l, t, w, h) {
  cc <- attr(obj, "card_col")
  if (!is.null(cc)) { m <- 0.16; x <- officer::ph_with(x, officer::external_img(card_png(w, h, cc, m), width = w + 2 * m, height = h + 2 * m), location = officer::ph_location(left = l - m, top = t - m, width = w + 2 * m, height = h + 2 * m)) }
  officer::ph_with(x, obj, location = officer::ph_location(left = l, top = t, width = w, height = h))
}
pp_txt <- function(x, txt, l, t, w, h, size = 14, bold = FALSE, col = COL$text, align = "left", italic = FALSE, font = FONT) {
  fp <- officer::fpar(officer::ftext(txt, fpt(size, bold, col, italic, font)), fp_p = officer::fp_par(text.align = align))
  officer::ph_with(x, fp, location = officer::ph_location(left = l, top = t, width = w, height = h))
}
pp_img <- function(x, file, l, t, w, h) {
  if (is.null(file) || !file.exists(file)) return(x)
  officer::ph_with(x, officer::external_img(file, width = w, height = h), location = officer::ph_location(left = l, top = t, width = w, height = h))
}

png_dim <- function(file) { con <- file(file, "rb"); on.exit(close(con)); readBin(con, "raw", 16); c(readBin(con, "integer", 1, size = 4, endian = "big"), readBin(con, "integer", 1, size = 4, endian = "big")) }
pp_img_fit <- function(x, file, l, t, w, h) {
  if (is.null(file) || !file.exists(file)) return(x)
  d <- png_dim(file); s <- min(w / d[1], h / d[2]); nw <- d[1] * s; nh <- d[2] * s
  pp_img(x, file, l + (w - nw) / 2, t, nw, nh)
}

new_slide <- function(x, title, subtitle, n, header, span) {
  x <- officer::add_slide(x, layout = "Blank", master = "Office Theme")
  x <- pp_txt(x, header, 0.45, 0.12, 8, 0.3, 10.5, FALSE, COL$muted)
  x <- pp_txt(x, span, 9.4, 0.12, 3.5, 0.3, 10.5, FALSE, COL$muted, "right")
  x <- pp_txt(x, title, 0.45, 0.42, 12.4, 0.65, 27, TRUE, COL$navy, font = SERIF)
  x <- pp_txt(x, subtitle, 0.45, 1.08, 12.4, 0.4, 15, FALSE, COL$muted, italic = TRUE)
  pp_txt(x, as.character(n), 12.5, 7.1, 0.5, 0.3, 10, FALSE, COL$muted, "right")
}

bg_title_png <- function(file) {
  set.seed(7); n <- 60
  d <- tibble(x = runif(n, 0, 16), y = runif(n, 0, 9), s = runif(n, 2, 14), a = runif(n, 0.05, 0.22))
  g <- expand.grid(x = seq(0, 16, length.out = 240), y = seq(0, 9, length.out = 140)); g$v <- g$x / 16 * 0.5 + g$y / 9 * 0.5
  p <- ggplot() + geom_raster(data = g, aes(x, y, fill = v), interpolate = TRUE) +
    scale_fill_gradient(low = "#0C2E36", high = "#1F6F78", guide = "none") +
    geom_point(data = d, aes(x, y, size = s, alpha = a), colour = "#7FC4BA", show.legend = FALSE) + scale_size_identity() +
    coord_cartesian(xlim = c(0, 16), ylim = c(0, 9), expand = FALSE) + theme_void()
  ragg::agg_png(file, width = 13.333, height = 7.5, units = "in", res = 110); print(p); dev.off()
}

circles_png <- function(counts, labels, share, cols, file) {
  d <- tibble(y = rev(seq_along(counts)), n = counts, lab = labels, sh = share, col = cols)
  p <- ggplot(d) + geom_point(aes(0.9, y), size = 21, colour = d$col) + geom_text(aes(0.9, y, label = n), colour = "white", fontface = "bold", size = 8) +
    geom_text(aes(1.75, y, label = lab), hjust = 0, size = 6, colour = COL$text) +
    geom_text(aes(5.3, y, label = sh), hjust = 1, size = 4.2, colour = COL$muted) +
    scale_x_continuous(limits = c(0, 5.4), expand = c(0, 0)) + scale_y_continuous(limits = c(0.4, length(counts) + 0.6)) + theme_void() +
    theme(plot.background = element_rect(fill = "#F2F6F3", colour = "#D5DDD8", linewidth = 1))
  ragg::agg_png(file, width = 4.9, height = 4.75, units = "in", res = 200); print(p); dev.off()
}

fmt_lines <- function(df, fmt) lapply(seq_len(nrow(df)), function(i) fmt(df[i, ]))

build_pptx <- function(res, file, chdir) {
  K <- res$K; ct <- res$country; pt <- res$periods; msgs <- res$messages
  span <- sprintf("%s – %s", format(K$from, "%B %Y"), format(K$to, "%B %Y"))
  header <- sprintf("%s | %s", CFG$org, res$title)
  x <- officer::read_pptx(make_template_169())
  n <- 0; ns <- function(title, sub) { n <<- n + 1; new_slide(x, title, sub, n, header, span) }
  per <- pt$periods$period; two <- length(per) >= 2
  scored <- ct %>% filter(!is.na(latest_score))

  # 1 --- title
  tf <- tempfile(fileext = ".png"); bg_title_png(tf)
  x <- officer::add_slide(x, layout = "Blank", master = "Office Theme"); n <- n + 1
  x <- pp_img(x, tf, 0, 0, 13.333, 7.5)
  x <- pp_txt(x, header, 0.9, 1.7, 11.5, 0.4, 14, FALSE, "#BDE0DC", italic = TRUE)
  x <- pp_txt(x, CFG$title, 0.9, 2.2, 11.5, 1.8, 38, TRUE, "white", font = SERIF)
  x <- pp_txt(x, "Scores, trends, data reliability, priorities and next steps by country", 0.9, 4.15, 11.5, 0.5, 18, FALSE, "#D7ECEA")
  x <- pp_txt(x, sprintf("%s | %d countries | %d campaign rounds", span, K$n_countries, { cr <- suppressWarnings(sum(res$lqas_t$all$campaigns, na.rm = TRUE)); if (is.finite(cr) && cr > 0) as.integer(cr) else K$n_campaigns }), 0.9, 6.3, 11.5, 0.4, 15, FALSE, "white")

  # 2 --- method
  x <- ns("How the scores are built", "One transparent rule applied to every campaign round, so countries can be compared fairly")
  steps <- list(c("1 \u00B7 Group", sprintf("Administrative records dated %s are grouped by country, campaign and round; district lines are merged.", span)),
                c("2 \u00B7 Measure", sprintf("%d standards across 3 areas: coverage, data reliability and LQAS verification.", nrow(IND))),
                c("3 \u00B7 Test", "Each campaign is tested against every standard; thresholds are listed in the workbook."),
                c("4 \u00B7 Flag", "Late reports, mismatched campaign codes and districts without LQAS are flagged, and unscorable campaigns remain on display."),
                c("5 \u00B7 Track", "A country's trend compares its first and its latest scorable campaign, nothing else."),
                c("6 \u00B7 Sort", "Countries fall into score bands and support groups through fixed rules, never by hand."))
  df <- data.frame(a = map_chr(steps[1:3], 2), b = "", stringsAsFactors = FALSE)
  card_tbl <- function(st) { ft <- flextable::flextable(data.frame(a = "", b = "", c = "")) %>% flextable::delete_part("header")
    for (j in 1:3) ft <- flextable::compose(ft, j = j, value = flextable::as_paragraph(ch(st[[j]][1], 13, TRUE, COL$navy), ch(paste0("\n", st[[j]][2]), 12, FALSE, COL$text)))
    ft <- ft %>% flextable::border_remove() %>% flextable::set_table_properties(layout = "fixed") %>% flextable::bg(bg = "#EDF3F0") %>% flextable::valign(valign = "center") %>%
      flextable::padding(padding.left = 12, padding.right = 12, padding.top = 8) %>% flextable::border_inner_v(border = brd("white", 8))
    ft <- flextable::width(ft, width = 4.1) %>% flextable::height(height = 1.45) %>% flextable::hrule(rule = "exact"); ft }
  x <- pp_add(x, card_tbl(steps[1:3]), 0.45, 1.75, 12.4, 1.45)
  x <- pp_add(x, card_tbl(steps[4:6]), 0.45, 3.35, 12.4, 1.45)
  x <- pp_add(x, ft_banner(sprintf("SCORE = standards met ÷ standards assessable × 100"), 7.4, 0.95, COL$navy, "white", 17), 0.45, 5.15, 7.4, 0.95)
  cau <- flextable::flextable(data.frame(a = "")) %>% flextable::delete_part("header") %>%
    flextable::compose(j = 1, value = flextable::as_paragraph(ch("Scoring safeguards", 11, TRUE, COL$red), ch(sprintf("\nThe data come from the programme's own systems, so a missing record counts as not met. Only an LQAS that cannot yet be due (campaign too recent for the LQAS data) is dropped from the denominator. Every round is scored; scores are whole numbers."), 11, FALSE, COL$text))) %>%
    tbl_base(4.8) %>% flextable::bg(bg = "#FBEAEE") %>% flextable::border_outer(border = brd("#EFC2CE")) %>% flextable::valign(valign = "center")
  cau <- flextable::width(cau, width = 4.8) %>% flextable::height(height = 0.95) %>% flextable::hrule(rule = "exact")
  x <- pp_add(x, cau, 8.05, 5.15, 4.8, 0.95)
  x <- pp_txt(x, sprintf("Source: %s%s%s | Unit of analysis: campaign round | Period: %s", basename(res$admin_file), ifelse(is.null(res$lqas_file), "", paste0(" + ", basename(res$lqas_file))), ifelse(is.null(res$scope_file), "", paste0(" + ", basename(res$scope_file))), span), 0.45, 6.35, 12.4, 0.35, 11, FALSE, COL$muted)

  # 3 --- four executive messages (slide-13 layout)
  x <- ns("Key takeaways for decision-makers", "What the data say about results, their causes and the risks ahead of the next rounds")
  mb <- K$mean_by; tw <- 2.95; gap <- 0.2
  tiles <- list(list(pct(K$mean_score, 1), COL$navy, "Average campaign score", sprintf("%d assessable campaigns", K$n_eval)),
                if (nrow(mb) >= 2) list(pct(mb$mean[2], 1), COL$navy, sprintf("%s average score", mb$period[2]), sprintf("vs %s in %s", pct(mb$mean[1], 1), mb$period[1])) else list(K$n_countries_scored, COL$navy, "Countries scored", sprintf("of %d", K$n_countries)),
                list(K$n_campaigns, COL$navy, sprintf("Rounds scored in %d countries", K$n_countries), if (nrow(K$ne_by) >= 2) paste(sprintf("%d in %s (%d countries)", K$ne_by$campaigns, K$ne_by$period, K$ne_by$countries), collapse = "; ") else ""),
                list(K$n_ne, COL$red, "Campaigns left unscored", if (nrow(K$ne_by) >= 2) paste(sprintf("%d in %s", K$ne_by$ne, K$ne_by$period), collapse = "; ") else ""))
  for (i in 1:4) x <- pp_add(x, ft_tile(tiles[[i]][[1]], tiles[[i]][[2]], tiles[[i]][[3]], tiles[[i]][[4]], tw, 1.55), 0.45 + (i - 1) * (tw + gap), 1.7, tw, 1.55)
  cc <- c(COL$navy, COL$navy, COL$teal, COL$teal)
  for (i in 1:4) {
    ft <- flextable::flextable(data.frame(a = "", b = "")) %>% flextable::delete_part("header") %>%
      flextable::compose(j = 1, value = flextable::as_paragraph(ch(as.character(i), 18, TRUE, "white"))) %>%
      flextable::compose(j = 2, value = flextable::as_paragraph(ch(msgs[[i]]$title, 15, TRUE, COL$navy), ch(paste0("\n", msgs[[i]]$body), 12, FALSE, COL$text))) %>%
      flextable::border_remove() %>% flextable::set_table_properties(layout = "fixed") %>% flextable::bg(j = 1, bg = cc[i]) %>% flextable::bg(j = 2, bg = ifelse(i %% 2 == 1, "#E7F0EE", "#F2F6F3")) %>%
      flextable::align(j = 1, align = "center") %>% flextable::valign(valign = "center") %>% flextable::padding(padding.left = 10, padding.right = 10)
    ft <- flextable::width(ft, j = 1, width = 0.6) %>% flextable::width(j = 2, width = 5.4) %>% flextable::height(height = 1.55) %>% flextable::hrule(rule = "exact")
    x <- pp_add(x, ft, 0.45 + ((i - 1) %% 2) * 6.2, 3.55 + ((i - 1) %/% 2) * 1.72, 6.0, 1.55)
  }
  x <- pp_txt(x, sprintf("Scores computed from %s by this script (one calculation for every figure). Standards are working defaults listed in the workbook.", basename(res$admin_file)), 0.45, 7.0, 11.8, 0.35, 10.5, FALSE, COL$muted)

  # 4 --- ranking (slide-4 layout)
  x <- ns("Large gaps between countries", sprintf("Latest scorable campaign: from %s to %s | Average over %d assessable campaigns: %s", pct(K$worst$latest_score), pct(K$best$latest_score), K$n_eval, pct(K$mean_score, 1)))
  x <- pp_img(x, file.path(chdir, "01_ranking_latest_score.png"), 0.45, 1.6, 8.6, 5.3)
  x <- pp_add(x, ft_tile(paste0(K$best$latest_score, " %"), COL$green, paste0(K$best$country, " — top score"), "", 3.4, 1.55), 9.45, 1.7, 3.4, 1.55)
  x <- pp_add(x, ft_tile(paste0(K$worst$latest_score, " %"), COL$red, paste0(K$worst$country, " — bottom score"), "", 3.4, 1.55), 9.45, 3.45, 3.4, 1.55)
  x <- pp_add(x, ft_tile(sprintf("%d / %d", K$n_below, K$n_countries_scored), COL$navy, sprintf("Countries under %d%%", CFG$bands[2]), "", 3.4, 1.55), 9.45, 5.2, 3.4, 1.55)
  x <- pp_txt(x, sprintf("Colours: red <%d%% · orange %d–%d%% · gold %d–%d%% · green ≥%d%%. Latest scorable campaign of each country, %s.", CFG$bands[1], CFG$bands[1], CFG$bands[2] - 1, CFG$bands[2], CFG$bands[3] - 1, CFG$bands[3], span), 0.45, 6.95, 12, 0.4, 10.5, FALSE, COL$muted)

  # 5 --- trajectories
  imp <- ct %>% filter(trend == "Improving") %>% arrange(desc(change)); dec <- ct %>% filter(trend == "Declining") %>% arrange(change)
  nochg <- ct %>% filter(trend == "No change"); single <- ct %>% filter(trend %in% c("Single evaluable campaign", "No evaluable campaign"))
  x <- ns("Direction of travel by country", ifelse(nrow(imp) && nrow(dec), "Some countries are gaining ground while others lose it", ifelse(nrow(dec), "Several countries are losing ground", "Gains are visible in some countries")))
  x <- pp_img(x, file.path(chdir, "02_trajectories.png"), 0.45, 1.6, 8.0, 4.9)
  x <- pp_add(x, ft_panel("Gains to protect", fmt_lines(head(imp, 6), function(r) list(label = paste0(r$country, " "), value = sprintf("%+d", as.integer(r$change)), col = COL$green)), COL$green, 4.3, 2.35), 8.6, 1.7, 4.3, 2.35)
  x <- pp_add(x, ft_panel("Slippage to reverse", fmt_lines(head(dec, 6), function(r) list(label = paste0(r$country, " "), value = sprintf("%+d", as.integer(r$change)), col = COL$red)), COL$red, 4.3, 2.35), 8.6, 4.2, 4.3, 2.35)
  x <- pp_txt(x, sprintf("Unchanged: %s. Only one scorable campaign (no trend): %s.", list_names(nochg$country, 5), list_names(single$country, 6)), 0.45, 6.4, 8.0, 0.5, 10, FALSE, COL$muted)
  x <- pp_add(x, ft_banner("Trend = score change between a country's first and latest scorable campaign in the period.", 12.4, 0.5, COL$navy, "white", 14), 0.45, 6.95, 12.4, 0.45)

  # 6 --- pillars (slide-7 layout)
  x <- ns("Which standards lift or drag the score", sprintf("Share of assessable campaigns reaching each standard%s", ifelse(two, sprintf(", %s vs %s", per[1], per[2]), sprintf(", %s", per[1]))))
  x <- pp_img(x, file.path(chdir, "03_indicators_by_period.png"), 0.45, 1.6, 7.6, 5.0)
  ind <- pt$ind; lastp <- tail(per, 1)
  wide <- ind %>% select(id, label, period, rate) %>% pivot_wider(names_from = period, values_from = rate)
  if (two) { wide$prev <- wide[[per[1]]]; wide$last <- wide[[per[2]]] } else { wide$prev <- NA_real_; wide$last <- wide[[per[1]]] }
  wide$delta <- wide$last - wide$prev
  improving <- wide %>% filter(!is.na(delta), delta >= CFG$change_flag) %>% arrange(desc(delta)) %>% head(4)
  weak <- wide %>% filter(last < CFG$weak_below, is.na(prev) | prev < CFG$weak_below) %>% arrange(last) %>% head(4)
  corr <- wide %>% filter((!is.na(delta) & delta <= -CFG$change_flag) | last < 25) %>% anti_join(weak %>% filter(last >= 25 & (is.na(delta) | delta > -CFG$change_flag)), by = "id") %>% arrange(last) %>% head(4)
  fl <- function(col) function(r) list(label = paste0(r$label, ": "), value = if (two && !is.na(r$prev)) sprintf("%d%% → %d%%", round(r$prev), round(r$last)) else sprintf("%d%%", round(r$last)), col = col)
  x <- pp_add(x, ft_panel(ifelse(two, sprintf("Strengthening (%s → %s)", per[1], per[2]), "Strengthening"), fmt_lines(improving, fl(COL$green)), COL$green, 4.7, 1.75), 8.2, 1.65, 4.7, 1.75)
  x <- pp_add(x, ft_panel(sprintf("Stuck low (under %d%%%s)", CFG$weak_below, ifelse(two, " in both quarters", "")), fmt_lines(weak, fl(COL$orange)), COL$orange, 4.7, 1.75), 8.2, 3.55, 4.7, 1.75)
  x <- pp_add(x, ft_panel("Needs an urgent fix", c(fmt_lines(corr, fl(COL$red)), if (K$n_ne > 0) list(list(label = "Data gaps: ", value = sprintf("%d N/E campaign(s) to complete or explain", K$n_ne), col = COL$red))), COL$red, 4.7, 1.75), 8.2, 5.45, 4.7, 1.55)
  x <- pp_txt(x, sprintf("A standard is met when the value reaches its threshold. %s. N/E results are left out.", paste(sprintf("%s: %d assessable campaigns", pt$periods$period, (K$mean_by %>% right_join(pt$periods, by = c("period", "period_key")))$n), collapse = "; ")), 0.45, 6.7, 7.6, 0.5, 10.5, FALSE, COL$muted)

  # 6b --- LQAS passed, all campaigns, then the zoom
  lt <- res$lqas_t
  if (length(lt$periods)) {
    a_ <- lt$all; pp <- lt$periods
    x <- ns(sprintf("LQAS: proportion passed, %s", paste(pp, collapse = " vs ")), "Share of LQAS districts passed, all campaign rounds with LQAS results")
    x <- pp_img(x, file.path(chdir, "06_lqas_passed_all.png"), 0.45, 1.6, 8.6, 5.0)
    big <- function(i) if (i <= nrow(a_) && a_$lots[i] > 0) comma(a_$passed[i]) else "n/a"
    if (all(a_$lots == 0)) {
      x <- pp_add(x, ft_banner(sprintf("No LQAS result in the LQAS file for %s. LQAS data end on %s. Add the recent LQAS file (--lqas) and rerun to fill this slide.", paste(pp, collapse = " and "), ifelse(is.na(K$lqas_max), "n/a", format(K$lqas_max))), 3.4, 3.4, COL$orange, "white", 14), 9.45, 1.7, 3.4, 3.4)
    } else
    x <- pp_add(x, ft_tile(big(nrow(a_)), COL$navy, sprintf("Districts passed in %s", a_$period[nrow(a_)]), sprintf("of %s districts\n%d campaign rounds \u00B7 %d countries", comma(a_$lots[nrow(a_)]), a_$campaigns[nrow(a_)], a_$countries[nrow(a_)]), 3.4, 1.55), 9.45, 1.7, 3.4, 1.55)
    if (all(a_$lots == 0)) NULL else if (nrow(a_) >= 2) {
      dlt <- if (all(a_$lots > 0)) a_$rate[2] - a_$rate[1] else NA_real_
      x <- pp_add(x, ft_tile(big(1), COL$muted, sprintf("Districts passed in %s", a_$period[1]), sprintf("of %s districts\n%d campaign rounds \u00B7 %d countries", comma(a_$lots[1]), a_$campaigns[1], a_$countries[1]), 3.4, 1.55), 9.45, 3.45, 3.4, 1.55)
      x <- pp_add(x, ft_tile(ifelse(is.na(dlt), "n/a", sprintf("%+.1f pts", dlt)), ifelse(is.na(dlt), COL$muted, ifelse(dlt >= 0, COL$green, COL$red)), "Change in districts passed", sprintf("%s to %s", a_$period[1], a_$period[2]), 3.4, 1.55), 9.45, 5.2, 3.4, 1.55)
    }
    zm <- res$zoom %||% CFG$zoom_countries; z_ <- lt$zoom
    x <- ns(sprintf("LQAS zoom on %d countries", length(zm)), sprintf("%s: proportion of districts passed, %s", paste(zm, collapse = " \u00B7 "), paste(pp, collapse = " vs ")))
    x <- pp_img(x, file.path(chdir, "07_lqas_passed_zoom.png"), 0.45, 1.6, 8.6, 5.0)
    zl <- lapply(zm, function(cn_) {
      r <- z_ %>% filter(country == cn_) %>% arrange(period_key)
      if (!nrow(r)) return(list(label = paste0(cn_, ": "), value = "no LQAS result", col = COL$muted))
      v <- paste(sprintf("%s %d%%", sub(" [0-9]{4}$", "", r$period), round(r$rate)), collapse = " \u2192 ")
      list(label = paste0(cn_, ": "), value = v, col = COL$navy)
    })
    x <- pp_add(x, ft_panel("Districts passed by country", zl, COL$navy, 3.8, 3.4), 9.1, 1.7, 3.8, 3.4)
    x <- pp_add(x, ft_banner("Countries with no bar have no LQAS result for that quarter in the LQAS file.", 3.8, 1.3, COL$orange, "white", 13), 9.1, 5.3, 3.8, 1.3)
  }

  # 6c --- LQ4 refusals (shown, not scored)
  rf <- latest_lqas_campaign(res$camp)
  if (nrow(rf)) {
    nok <- sum(rf$lq_noncomp <= CFG$noncomp_max); ntot <- nrow(rf); hi <- rf %>% arrange(desc(lq_noncomp)) %>% slice(1)
    x <- ns("LQ4 \u00B7 Refusals under control", sprintf("Share of sampled children missed through refusal, latest campaign with LQAS (standard: at most %g%%)", CFG$noncomp_max))
    x <- pp_img(x, file.path(chdir, "08_refusals_lq4.png"), 0.45, 1.6, 8.6, 5.0)
    x <- pp_add(x, ft_tile(sprintf("%d / %d", nok, ntot), ifelse(nok == ntot, COL$green, COL$orange), "Countries within the standard", sprintf("refusals at most %g%% of sampled children", CFG$noncomp_max), 3.4, 1.55), 9.45, 1.7, 3.4, 1.55)
    x <- pp_add(x, ft_tile(sprintf("%.1f%%", hi$lq_noncomp), ifelse(hi$lq_noncomp <= CFG$noncomp_max, COL$navy, COL$red), "Highest refusal rate", sprintf("%s, %s", hi$country, hi$Round_Add), 3.4, 1.55), 9.45, 3.45, 3.4, 1.55)
    x <- pp_add(x, ft_banner(ifelse(nok == ntot, "Refusals are not a driver of missed children in these campaigns.", "Countries above the line need a refusal-resolution plan."), 3.4, 1.4, ifelse(nok == ntot, COL$green, COL$orange), "white", 12.5), 9.45, 5.2, 3.4, 1.4)
    x <- pp_txt(x, "Refusal = children not vaccinated because of non-compliance in the LQAS sample, as a share of children sampled. Only the latest campaign with LQAS results is shown per country.", 0.45, 6.7, 12.4, 0.4, 10.5, FALSE, COL$muted)
  }

  # 6d --- IM: social mobilisation vs coverage (shown, not scored)
  iq <- res$imq
  if (!is.null(iq) && nrow(iq)) {
    nq <- table(iq$quadrant); lowaw <- iq %>% filter(awareness < 0.80)
    top <- lowaw %>% count(cname, sort = TRUE) %>% head(4)
    x <- ns("IM data \u00B7 Social mobilisation vs coverage", sprintf("Caregiver awareness and monitored coverage by district, %s (%s districts)", span, comma(nrow(iq))))
    x <- pp_img(x, file.path(chdir, "09_im_social_mobilisation_vs_coverage.png"), 0.45, 1.55, 8.7, 5.4)
    x <- pp_add(x, ft_tile(pct(100 * nq[[4]] / nrow(iq), 0), COL$green, "High awareness + good coverage", sprintf("%s of %s districts", comma(nq[[4]]), comma(nrow(iq))), 3.5, 1.3), 9.4, 1.65, 3.5, 1.3)
    x <- pp_add(x, ft_tile(comma(nq[[1]] + nq[[2]]), COL$orange, "Districts below 80% awareness", sprintf("%s also below 90%% coverage", comma(nq[[1]])), 3.5, 1.3), 9.4, 3.05, 3.5, 1.3)
    x <- pp_add(x, ft_tile(comma(nq[[3]]), COL$purple, "High awareness but low coverage", "districts (awareness \u2265 80%, coverage < 90%): check operations and microplans", 3.5, 1.3), 9.4, 4.45, 3.5, 1.3)
    x <- pp_txt(x, ifelse(nrow(top), paste0("Most low-awareness districts: ", paste0(top$cname, " (", top$n, ")", collapse = " \u00B7 ")), ""), 9.4, 5.85, 3.5, 0.6, 11, FALSE, COL$text)
    x <- pp_add(x, ft_banner("Advocacy: intensify pre-campaign mobilisation where awareness is below 80%.", 12.4, 0.5, COL$navy, "white", 13), 0.45, 6.95, 12.4, 0.4)
  }

  # 6e --- virus detections and the response (shown, not scored)
  vv <- res$virus
  if (!is.null(vv) && nrow(vv) && file.exists(file.path(chdir, "12_virus_detections_coverage.png"))) x <- tryCatch({
    tl <- sum(vv$located); cv <- sum(vv$cov2 + vv$cov1); nc <- vv %>% filter(notcov > 0) %>% arrange(desc(notcov))
    x <- ns("Virus detections and the response", sprintf("Outbreak countries: circulating vaccine-derived or wild virus, %s to %s", format(attr(vv, "from_onset") + 1, "%d %b %Y"), format(attr(vv, "last_onset"), "%d %b %Y")))
    x <- pp_img_fit(x, file.path(chdir, "12_virus_detections_coverage.png"), 0.45, 1.55, 8.7, 5.3)
    x <- pp_add(x, ft_tile(comma(sum(vv$det)), COL$navy, "Detections", sprintf("in %d outbreak countries", nrow(vv)), 3.5, 1.3), 9.4, 1.65, 3.5, 1.3)
    x <- pp_add(x, ft_tile(pct(100 * cv / max(tl, 1), 0), COL$green, "Covered by at least one round", sprintf("%s of %s detections with a known district", comma(cv), comma(tl)), 3.5, 1.3), 9.4, 3.05, 3.5, 1.3)
    x <- pp_add(x, ft_tile(comma(sum(vv$notcov)), COL$orange, "Not covered yet", ifelse(nrow(nc), paste(head(paste0(nc$Country, " (", nc$notcov, ")"), 3), collapse = " \u00B7 "), "none"), 3.5, 1.3), 9.4, 4.45, 3.5, 1.3)
    x <- pp_add(x, ft_banner("Shown beside the scores, not scored. Covered = a round of the right vaccine started in the district after the onset.", 12.4, 0.5, COL$navy, "white", 12), 0.45, 6.95, 12.4, 0.45)
    x
  }, error = function(e) { msg("Virus slide left out:", conditionMessage(e)); x })

  # 6f --- one provincial timeline per outbreak country (shown, not scored)
  if (!is.null(res$virus) && nrow(res$virus)) for (cc in res$virus$Country) {
    f13 <- virus_timeline_file(chdir, cc)
    if (file.exists(f13)) x <- tryCatch({
      x <- ns(sprintf("Virus detections and rounds by province \u00B7 %s", cc), "Dots: detections by onset date. Lines: round starts by province and vaccine. Shown beside the scores, not scored.")
      pp_img_fit(x, f13, 0.45, 1.5, 12.4, 5.75)
    }, error = function(e) { msg("Virus timeline slide left out for", cc, ":", conditionMessage(e)); x })
  }

  # 8 --- heatmap
  x <- ns("Standard-by-standard view per country", "Actual value per country, latest scorable campaign: green = met, red = missed, N/E = not assessable")
  x <- pp_img(x, file.path(chdir, "04_indicator_heatmap.png"), 0.8, 1.55, 11.7, 5.5)

  # 8b --- the same view by campaign round, with the children vaccinated (admin data)
  hrf <- c(list.files(chdir, pattern = "^04c_by_round_part[0-9]+\\.png$", full.names = TRUE))
  if (!length(hrf)) hrf <- file.path(chdir, "04b_indicator_heatmap_by_round.png")
  for (i in seq_along(hrf)) {
    x <- ns(sprintf("Standard-by-standard view by campaign round%s", ifelse(length(hrf) > 1, sprintf(" (%d of %d)", i, length(hrf)), "")),
            "Every round of each country's latest scorable campaign; the last panel shows the children vaccinated (administrative data)")
    x <- pp_img_fit(x, hrf[i], 0.5, 1.5, 12.3, 5.65)
  }

  # 9 --- data quality
  x <- ns("Reliable data come first", "Late reports, mismatched codes and missing LQAS can hide poor results or flatter good ones")
  nea <- res$camp %>% filter(!small, !evaluable)
  x <- pp_add(x, ft_tile(K$n_campaigns, COL$navy, "Rounds scored", sprintf("rounds with admin data (the calendar lists %d)", { cr <- suppressWarnings(sum(res$lqas_t$all$campaigns, na.rm = TRUE)); if (is.finite(cr) && cr > 0) as.integer(cr) else K$n_campaigns }), 2.6, 1.4), 0.45, 1.7, 2.6, 1.4)
  nim <- if ("im_src" %in% names(res$camp)) sum(res$camp$im_src %in% "no IM result found") else NA_integer_
  if (!is.na(nim) && any(res$camp$im_src %in% c("campaign code", "country, round and date", "district and date (administrative data)", "no IM result found"))) {
    x <- pp_add(x, ft_tile(sprintf("%d of %d", nim, K$n_campaigns), COL$red, "Rounds without IM", "no independent-monitoring result found (counted as not met)", 2.6, 1.4), 3.25, 1.7, 2.6, 1.4)
  } else {
    x <- pp_add(x, ft_tile(sprintf("%d of %d", K$n_late, K$n_campaigns), COL$red, "Late reports", sprintf("campaigns reported after %d days", CFG$delay_max_days), 2.6, 1.4), 3.25, 1.7, 2.6, 1.4)
  }
  x <- pp_add(x, ft_tile(ifelse(is.finite(K$med_delay_all), sprintf("%.0f d", K$med_delay_all), "n/a"), COL$orange, "Median report delay", sprintf("standard: %d days or less", CFG$delay_max_days), 2.6, 1.4), 0.45, 3.3, 2.6, 1.4)
  x <- pp_add(x, ft_tile(ifelse(is.na(K$lq_scope_pct_all), "n/a", pct(K$lq_scope_pct_all, 0)), COL$orange, "LQAS reach", "of districts in scope have an LQAS result", 2.6, 1.4), 3.25, 3.3, 2.6, 1.4)
  x <- pp_img(x, file.path(chdir, "05_data_quality.png"), 6.2, 1.6, 6.7, 4.7)
  ne_txt <- if (nrow(nea)) paste0(nea$country, " (", nea$Round_Add, ", ", nea$month, ")", collapse = "  \u00B7  ") else "Every campaign could be scored."
  if (nrow(nea)) {   # shown only when some campaigns could not be scored
    x <- pp_txt(x, "Campaigns that could not be scored", 0.45, 4.95, 8, 0.35, 14, TRUE, COL$navy)
    x <- pp_txt(x, ne_txt, 0.45, 5.3, 12.4, 0.8, 12.5, FALSE, COL$text)
  }

  # 10b --- alternative view of the support groups: heatmap matrix (why each country is in its group)
  if (file.exists(file.path(chdir, "10_support_groups_matrix.png"))) {
    x <- ns("Support groups at a glance", "Each row is a country; coloured cells show the standards behind its group: green = met, red = missed, grey = no data")
    x <- pp_img(x, file.path(chdir, "10_support_groups_matrix.png"), 0.8, 1.5, 11.7, 5.3)
    x <- pp_txt(x, "Group = colour block on the left. Grey = no result found for that standard.", 0.45, 6.95, 12.4, 0.4, 11, FALSE, COL$muted, "left", TRUE)
  }

  # 11 --- admin data still pending (rounds started, nothing or only part received; rounds on hold are left out)
  pdt <- res$pending$table
  if (!is.null(pdt) && nrow(pdt)) {
    per_slide <- 11; pages <- split(seq_len(nrow(pdt)), ceiling(seq_len(nrow(pdt)) / per_slide))
    for (pg in seq_along(pages)) {
      df <- pdt[pages[[pg]], ] %>% mutate(`Start date` = format(`Start date`, "%d %b %Y"), `Days since start` = as.character(`Days since start`))
      x <- ns(sprintf("Admin data still pending%s", ifelse(length(pages) > 1, sprintf(" (%d of %d)", pg, length(pages)), "")),
              sprintf("As of %s | rounds on hold in the scope are left out", format(res$pending$asof, "%d %b %Y")))
      ft <- flextable::flextable(df) %>% flextable::font(fontname = FONT, part = "all") %>% flextable::fontsize(size = 13, part = "all") %>%
        flextable::bold(part = "header") %>% flextable::color(color = "white", part = "header") %>% flextable::bg(bg = COL$navy, part = "header") %>%
        flextable::bg(i = seq(2, nrow(df), by = 2), bg = "#F2F6F4", part = "body") %>% flextable::border_remove() %>% flextable::align(j = 3:5, align = "center", part = "all") %>%
        flextable::padding(padding.left = 10, padding.right = 10, padding.top = 5, padding.bottom = 5) %>% flextable::set_table_properties(layout = "fixed") %>%
        flextable::bold(j = 5, part = "body") %>% flextable::color(j = 5, color = COL$red, part = "body")
      for (j in seq_along(c(2.4, 5.0, 1.6, 1.8, 1.6))) ft <- flextable::width(ft, j = j, width = c(2.4, 5.0, 1.6, 1.8, 1.6)[j])
      x <- pp_add(x, ft, 0.45, 1.65, 12.4, 0.4 * (nrow(df) + 1))
    }
  }

  print(x, target = file)
  invisible(file)
}

# ----------------------------------------------------------------------------- 11. MAIN
run_sia_review <- function(admin_file = NULL, lqas_file = NULL, from = NULL, to = NULL, out_dir = NULL, title = NULL, zoom = NULL,
                           make_pptx = TRUE, make_excel = TRUE, scope_file = NULL, im_file = NULL, lookup_file = NULL, only = NULL, chart_ids = NULL) {
  t0 <- Sys.time()
  # only = "pending": pending admin data, data completeness and not-conducted rounds only (workbook SIA_pending_admin.xlsx + chart 11), nothing else is built
  # only = "charts": the charts listed in chart_ids (01 ... 13; NULL = all), no workbook, narrative or deck
  # only = "data": the results object only (no file, no chart), for the AFRO-Dash app: res <- run_sia_review(only = "data", from = ..., to = ...)
  want <- function(id) is.null(chart_ids) || any(id == chart_ids)
  # month names in English whatever the language of the computer (a French Windows printed "févr. 2026" and "23 oct. 2026"); restored when the run ends
  old_time <- Sys.getlocale("LC_TIME"); on.exit(try(Sys.setlocale("LC_TIME", old_time), silent = TRUE), add = TRUE)
  invisible(try(Sys.setlocale("LC_TIME", "C"), silent = TRUE))
  if (!is.null(title)) CFG$title <<- title
  out_dir <- out_dir %||% CFG$out_dir
  if (identical(only, "data")) out_dir <- tempdir() else if (!dir.exists(out_dir)) {     # only = "data" (the AFRO-Dash app) writes nothing
    ok <- tryCatch(dir.create(out_dir, recursive = TRUE, showWarnings = FALSE), error = function(e) FALSE)
    if (!dir.exists(out_dir)) { out_dir <- file.path(getwd(), "SIA_review_output"); dir.create(out_dir, showWarnings = FALSE, recursive = TRUE) }
  }
  chdir <- file.path(out_dir, "charts"); if (!identical(only, "data")) dir.create(chdir, showWarnings = FALSE)
  dirs <- c(out_dir, file.path(CFG$dashboard_dir, "input"), CFG$extra_dirs, file.path(getwd(), "input"), getwd())
  admin_path <- find_input(admin_file %||% CFG$admin_file, c("AFRO_admin_data.xlsx", "AFRO_admin_data.rds"), dirs)
  if (is.na(admin_path)) stop("AFRO_admin_data.xlsx / .rds not found. Use --admin <file> or put it in ", out_dir)
  lqas_path <- find_input(lqas_file %||% CFG$lqas_file, c("AFRO_LQAS_data_c.rds", "AFRO_LQAS_combined.rds"), dirs)
  msg("Admin data:", admin_path); msg("LQAS data :", ifelse(is.na(lqas_path), "not found (LQAS indicators will be N/E)", lqas_path))

  adm <- load_admin(admin_path)
  # the pending view looks at today and at the rounds of this year (not at the last admin date): a round that started after it is exactly what may be pending
  to_given <- length(as_date_safe(to %||% CFG$period_to)) > 0; from_given <- length(as_date_safe(from %||% CFG$period_from)) > 0   # what the caller chose, before the defaults below
  to   <- as_date_safe(to %||% CFG$period_to) %||% (if (identical(only, "pending")) Sys.Date() else min(max(adm$SIA_date, na.rm = TRUE), Sys.Date()))
  from <- as_date_safe(from %||% CFG$period_from) %||% (if (identical(only, "pending")) as.Date(sprintf("%s-01-01", format(to, "%Y"))) else (floor_date(to, "quarter") %m-% months(3)))
  msg(sprintf("Period %s to %s", from, to))
  prefixes <- prefix_table(adm)
  lqas <- tryCatch(load_lqas(lqas_path), error = function(e) { msg("LQAS file could not be read:", conditionMessage(e)); NULL })
  # when the LQAS file carries full country names (as AFRO_LQAS_data_c.rds does) a result is attached to a campaign only if the country also matches:
  # the same campaign code is sometimes reused by two countries
  options(sia_lqas_by_country = FALSE)
  if (!is.null(lqas) && nrow(lqas) && mean(toupper(str_squish(lqas$lq_country)) %in% toupper(str_squish(adm$Country)), na.rm = TRUE) > 0.8) {
    options(sia_lqas_by_country = TRUE)
    lqas$key <- paste0(toupper(str_squish(lqas$lq_country)), "#", lqas$key)
    lqas$key2 <- ifelse(is.na(lqas$key2), NA_character_, paste0("~", toupper(str_squish(lqas$lq_country)), "#", sub("^~", "", lqas$key2)))
    msg("LQAS file has country names: results are matched on country + campaign + round")
  }
  scope_path <- find_input(scope_file %||% CFG$scope_file, c("Scope.rds"), dirs)
  scope <- tryCatch(load_scope(scope_path), error = function(e) { msg("Scope file could not be read:", conditionMessage(e)); NULL })
  msg("Scope file:", ifelse(is.na(scope_path) || is.null(scope), "not found: the districts of the admin file are used as scope", scope_path))
  im_path <- find_input(im_file %||% CFG$im_file, c("AFRO_IM_data.rds"), dirs)
  im <- tryCatch(load_im(im_path), error = function(e) { msg("IM file could not be read:", conditionMessage(e)); NULL })
  msg("IM file   :", ifelse(is.na(im_path) || is.null(im), "not found: the IM slide is left out (use --im)", im_path))
  vir_path <- find_input(CFG$virus_file, c("AFRO_polio_viruses.csv"), dirs)
  vir <- tryCatch(load_viruses(vir_path), error = function(e) { msg("Virus file could not be read:", conditionMessage(e)); NULL })
  msg("Virus file:", ifelse(is.na(vir_path) || is.null(vir), "not found: the virus view is left out", vir_path))
  lk_path <- find_input(lookup_file %||% CFG$lookup_file, c("lookup.xlsx", "lqas_lookup.xlsx"), c(CFG$lookup_dirs, dirs))
  lookup <- tryCatch(load_lookup(lk_path), error = function(e) { msg("Lookup file could not be read:", conditionMessage(e)); NULL })
  msg("Lookup    :", ifelse(is.na(lk_path) || is.null(lookup), "not found: campaigns are counted from the LQAS file (use --lookup)", lk_path))
  lqas_max <- if (!is.null(lqas) && nrow(lqas)) suppressWarnings(max(lqas$lqas_date, na.rm = TRUE)) else as.Date(NA)
  if (is.infinite(lqas_max)) lqas_max <- as.Date(NA)

  adm <- fix_report_dates(adm, lookup)
  date_fixes <- attr(adm, "fixes")
  if (!is.null(date_fixes) && nrow(date_fixes)) msg(sprintf("Report date corrected (wrong year, campaign date confirmed by the calendar): %d records in %d rounds, see sheet Report_date_fixes", sum(date_fixes$records), nrow(date_fixes)))
  units <- build_units(adm, from, to)
  tryCatch(warn_collapsed_sites(adm, from, to), error = function(e) NULL)
  if (!nrow(units)) stop("No campaign with a date between ", from, " and ", to, " in the admin file.")
  sc <- score_campaigns(units, lqas, prefixes, lqas_max, scope, im)
  geo <- tryCatch(campaign_geography(units, find_input(NULL, "africa_provinces_simplified.rds", dirs), find_input(NULL, "africa_districts_simplified.rds", dirs), CFG$nid_min_share),
                  error = function(e) { msg("NID / sNID could not be determined from the geography:", conditionMessage(e)); NULL })
  st_path <- find_input(NULL, "scope_.csv", c(CFG$scope_status_dirs, dirs)); if (is.na(st_path) && !is.na(scope_path)) st_path <- scope_path     # no scope_.csv (deployed app): the status columns of Scope.rds
  scope_status <- tryCatch(load_scope_status(st_path), error = function(e) { msg("Scope status (rounds on hold) could not be read:", conditionMessage(e)); NULL })
  msg("Scope status (rounds on hold):", ifelse(is.na(st_path) || is.null(scope_status), "scope_.csv not found: rounds on hold cannot be left out", st_path))
  shape_geo <- tryCatch(load_shape_geo(find_input(NULL, "africa_districts_simplified.rds", dirs)), error = function(e) { msg("Shapefile could not be read for the district matching:", conditionMessage(e)); NULL })
  # pending admin data is about today, not about the period of the scores: unless the caller chose the dates, it looks at today and at the rounds of this year (a round that started after the last admin record is exactly what may be pending)
  p_to <- if (to_given) min(to, Sys.Date()) else Sys.Date()
  p_from <- if (to_given || (identical(only, "pending") && from_given)) from else as.Date(sprintf("%s-01-01", format(p_to, "%Y")))
  pend <- tryCatch(pending_admin(adm, scope, p_from, p_to, p_to, lqas, im, CFG$pending_days, scope_status, shape_geo), error = function(e) { msg("Pending admin data could not be built:", conditionMessage(e)); NULL })
  if (!is.null(pend)) pend$feed <- feed_line(admin_path, adm)
  if (!is.null(pend)) { pend$from <- p_from; pend$to <- p_to }
  if (!is.null(pend)) msg(sprintf("Pending admin data: %d districts listed (partly received rounds) in %d rounds pending (left out: %d rounds on hold or not conducted (%d of them with data of the country under another code to check), %d older rounds with records but no vaccinated figure, %d older rounds with a few districts missing; see sheet Not_conducted_rounds)", nrow(pend$districts), nrow(pend$rounds), nrow(pend$not_conducted), sum(nzchar(pend$not_conducted$Check)), nrow(pend$omitted), pend$older_partial_rounds))
  if (!is.null(geo)) msg(sprintf("Campaign geography: %d rounds, %d NID (all provinces), %d sNID (some provinces), %d not verified", nrow(geo), sum(geo$geo_type == "NID"), sum(geo$geo_type == "sNID"), sum(geo$geo_type == "")))
  camp <- sc$camp; long <- sc$long
  compl <- tryCatch(data_completeness(camp, lqas, im), error = function(e) { msg("Data completeness table could not be built:", conditionMessage(e)); NULL })
  if (!is.null(compl)) msg(sprintf("Data completeness: %d rounds, %d to check (%d with admin figures missing, %d with IM or LQAS under another code or round, %d linked by date only)", nrow(compl), sum(nzchar(compl$`To check`)), sum(compl$`To check` == "admin figures missing"), sum(grepl("another code", compl$`To check`)), sum(grepl("date only", compl$`To check`))))
  stamp <- data_stamp(admin_path, adm, lqas_path, lqas_max, scope_path, im_path, from, to, ifelse(is.null(only), "full review", only),
                     vir_path = vir_path, vir_end = if (!is.null(vir) && nrow(vir)) max(vir$onset) else as.Date(NA))
  if (identical(only, "pending")) {
    res <- list(pending = pend, completeness = compl, stamp = stamp)
    write_pending_workbook(res, file.path(out_dir, "SIA_pending_admin.xlsx"), from, to); msg("Workbook written: SIA_pending_admin.xlsx")
    if (!is.null(pend) && nrow(pend$rounds)) tryCatch(save_png(ch_pending_table(pend$rounds, pend$asof, feed = pend$feed), file.path(chdir, "11_pending_admin_table.png"), 13, 0.5 * (nrow(pend$rounds) + 5.4)), error = function(e) msg("Pending admin table image failed:", conditionMessage(e)))
    saveRDS(res, file.path(out_dir, "SIA_pending_admin.rds"))
    msg(sprintf("Done (pending only) in %.0f s. Output folder: %s", as.numeric(difftime(Sys.time(), t0, units = "secs")), out_dir)); return(invisible(res))
  }
  ct <- country_table(camp, long); pt <- period_tables(camp, long)
  K <- make_key_numbers(camp, units, ct, pt, from, to, lqas_max, long)
  vc <- tryCatch(virus_by_country(vir, ct), error = function(e) { msg("Virus view could not be built:", conditionMessage(e)); NULL })
  if (!is.null(vc)) msg(sprintf("Virus detections: %d outbreak countries, %s detections in the 12 months to %s (%s not covered yet, %s with the district not found in the admin data)", nrow(vc), format(sum(vc$det), big.mark = ","), format(attr(vc, "last_onset")), format(sum(vc$notcov), big.mark = ","), format(sum(vc$unk), big.mark = ",")))
  zoom <- zoom %||% CFG$zoom_countries
  if (length(zoom) == 1 && grepl(",", zoom)) zoom <- trimws(strsplit(zoom, ",")[[1]])
  zoom <- trimws(zoom[nzchar(zoom)]); zoom <- unique(ifelse(toupper(zoom) %in% c("DRC", "CAR"), toupper(zoom), nice_country(toupper(zoom))))
  lt <- lqas_tables(lqas, camp, zoom, from, to, lookup)
  res <- list(title = CFG$title, admin_file = admin_path, lqas_file = if (is.na(lqas_path)) NULL else lqas_path, scope_file = if (is.na(scope_path) || is.null(scope)) NULL else scope_path, im_file = if (is.na(im_path) || is.null(im)) NULL else im_path, lookup_file = if (is.na(lk_path) || is.null(lookup)) NULL else lk_path, calendar = lookup, imq = im_quadrants(im, from, to), K = K, camp = camp, long = long, units = units, date_fixes = date_fixes,
              country = ct, periods = pt, messages = make_messages(K, ct, pt), decisions = make_decisions(ct, K), segments = segment_table(ct), lqas_t = lt, zoom = zoom, lqas_unmatched = NULL)
  res$geo <- geo; res$pending <- pend; res$completeness <- compl; res$stamp <- stamp; res$virus <- vc
  msg(sprintf("%d campaign rounds (%d evaluable, %d N/E, %d too small) in %d countries", K$n_campaigns, K$n_eval, K$n_ne, K$n_small, K$n_countries))

  # only = "data": everything is computed and returned (scores, geography, pending admin data, completeness, virus view) but nothing is drawn or written. Used by the Executive Review tab of AFRO-Dash.
  if (identical(only, "data")) {
    res$camp <- camp; res$long <- long; res$vir <- vir; res$adm <- adm; res$from <- from; res$to <- to
    msg(sprintf("Done (data only) in %.0f s.", as.numeric(difftime(Sys.time(), t0, units = "secs")))); return(invisible(res))
  }

  span <- sprintf("%s to %s", format(from, "%b %Y"), format(to, "%b %Y"))
  if (want("01")) save_png(ch_ranking(ct, sprintf("Latest scorable campaign by country, %s", span)), file.path(chdir, "01_ranking_latest_score.png"), 8.6, max(4.2, 0.27 * K$n_countries_scored + 1.2))
  if (want("02")) save_png(ch_trend(ct), file.path(chdir, "02_trajectories.png"), 8, 5)
  if (want("03")) save_png(ch_pillar(pt), file.path(chdir, "03_indicators_by_period.png"), 7.6, 5.4)
  if (want("04")) save_png(ch_heat(ct, long), file.path(chdir, "04_indicator_heatmap.png"), 11.7, max(4.5, 0.26 * K$n_countries_scored + 1.6))
  if (want("04")) tryCatch(heat_rounds_files(ct, long, chdir), error = function(e) msg("By-round chart failed:", conditionMessage(e)))
  if (want("10")) { sm <- tryCatch(ch_segment_matrix(ct, long), error = function(e) { msg("Segment matrix failed:", conditionMessage(e)); NULL }); if (!is.null(sm)) save_png(sm, file.path(chdir, "10_support_groups_matrix.png"), 11.7, 5.3) }
  if (want("05")) save_png(ch_dq(camp, long), file.path(chdir, "05_data_quality.png"), 6.7, 4.7)
  if (want("08")) save_png(ch_refusal(camp), file.path(chdir, "08_refusals_lq4.png"), 8.6, max(4.2, 0.26 * nrow(latest_lqas_campaign(camp)) + 1.4))
  if (want("09")) save_png(ch_im(res$imq), file.path(chdir, "09_im_social_mobilisation_vs_coverage.png"), 9.2, 5.6)
  if (want("11") && !is.null(res$pending$rounds) && nrow(res$pending$rounds)) tryCatch(save_png(ch_pending_table(res$pending$rounds, res$pending$asof, feed = res$pending$feed), file.path(chdir, "11_pending_admin_table.png"), 13, 0.5 * (nrow(res$pending$rounds) + 5.4)),
                                                                         error = function(e) msg("Pending admin table image failed:", conditionMessage(e)))
  if (want("12") && !is.null(vc)) tryCatch(save_png(ch_virus(vc), file.path(chdir, "12_virus_detections_coverage.png"), 9.2, max(4.6, 0.36 * nrow(vc) + 2.4)), error = function(e) msg("Virus chart failed:", conditionMessage(e)))
  if (want("13") && !is.null(vc) && !is.null(vir)) for (cc in vc$Country) tryCatch({
      tl <- virus_timeline(vir, adm, cc); if (!is.null(tl)) { d13 <- virus_timeline_dim(tl); save_png(ch_virus_timeline(tl, cc), virus_timeline_file(chdir, cc), d13[1], d13[2]) }
    }, error = function(e) msg("Virus timeline failed for", cc, ":", conditionMessage(e)))
  if (want("06")) save_png(ch_lqas_all(lt), file.path(chdir, "06_lqas_passed_all.png"), 8.6, 5)
  if (want("07")) save_png(ch_lqas_zoom(lt, zoom), file.path(chdir, "07_lqas_passed_zoom.png"), 8.6, 5)
  msg("Charts written to", chdir)

  if (identical(only, "charts")) { msg(sprintf("Done (charts only) in %.0f s. Output folder: %s", as.numeric(difftime(Sys.time(), t0, units = "secs")), out_dir)); return(invisible(res)) }
  if (make_excel) { write_workbook(res, file.path(out_dir, "SIA_review_results.xlsx")); msg("Workbook written") }
  write_narrative(res, file.path(out_dir, "SIA_review_narrative.html"), file.path(out_dir, "SIA_review_narrative.md")); msg("Narrative written")
  saveRDS(res, file.path(out_dir, "SIA_review_results.rds"))
  if (make_pptx) {
    ok <- tryCatch({ build_pptx(res, file.path(out_dir, "SIA_review_slides.pptx"), chdir); TRUE }, error = function(e) { msg("PowerPoint failed:", conditionMessage(e)); FALSE })
    if (!ok) {   # most often the old deck is still open in PowerPoint and cannot be overwritten: write a copy with the time in its name
      alt <- file.path(out_dir, sprintf("SIA_review_slides_%s.pptx", format(Sys.time(), "%Y%m%d_%H%M")))
      ok <- tryCatch({ build_pptx(res, alt, chdir); msg("The usual file is locked (close it in PowerPoint). Slides written to", alt); TRUE }, error = function(e) { msg("PowerPoint failed again:", conditionMessage(e)); FALSE })
    } else msg("Slides written")
  }
  msg(sprintf("Done in %.0f s. Output folder: %s", as.numeric(difftime(Sys.time(), t0, units = "secs")), out_dir))
  invisible(res)
}

if (sys.nframe() == 0L) {
  a <- parse_args(commandArgs(trailingOnly = TRUE))
  invisible(run_sia_review(admin_file = a$admin, lqas_file = a$lqas, from = a$from, to = a$to, out_dir = a$out, title = a$title, zoom = a$zoom, scope_file = a$scope, im_file = a$im, lookup_file = a$lookup,
                           only = a$only, chart_ids = if (!is.null(a$chart)) trimws(strsplit(a$chart, ",")[[1]]) else NULL))
}
