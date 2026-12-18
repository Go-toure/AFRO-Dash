# Text size of the charts: APP_TEXT_SCALE in app.R (1 = original sizes); tsz() is defined there, this line only serves when the file is used alone.
if (!exists("tsz", mode = "function")) tsz <- function(x) x * (1 + (get0("APP_TEXT_SCALE", ifnotfound = 1.4) - 1) * pmin(1, 10 / x))

# ============================================================
# district_performance_optimized.R
# FULL UPDATED VERSION + FACETED HEATMAP BY YEAR
# ============================================================

district_lqas_performance <- function(data,
                                      block_selection = NULL,
                                      country_selection = NULL,
                                      province_selection = NULL,
                                      district_selection = NULL,
                                      x_months = NULL,
                                      year_selection = NULL,
                                      year_filter = NULL,
                                      month_filter = NULL,
                                      last_data_months = NULL,
                                      never_high_performing = NULL,
                                      always_high_performing = NULL,
                                      show_district_labels = FALSE,
                                      heatmap_geo_level = "country",
                                      afro_blocks = NULL,
                                      ist_blocks = NULL,
                                      block_type = "afro",
                                      all_countries = NULL,
                                      all_provinces = NULL,
                                      all_districts = NULL,
                                      ambiguous_district_pairs = NULL,
                                      interactive_only = FALSE) {
  # Ethiopia by woreda (zone layer kept for the other views): see eth_woreda_view.R
  if (exists("eth_woreda_view", mode = "function")) {
    .ev <- eth_woreda_view(data, all_districts, ambiguous_district_pairs, district_selection)
    data <- .ev$data; all_districts <- .ev$all_districts
    ambiguous_district_pairs <- .ev$ambiguous; district_selection <- .ev$district_selection
  }
  
  required_packages <- c(
    "dplyr", "sf", "lubridate", "ggplot2",
    "patchwork", "flextable", "tidyr", "scales", "rlang"
  )
  
  missing_packages <- required_packages[!sapply(required_packages, requireNamespace, quietly = TRUE)]
  if (length(missing_packages) > 0) {
    stop("Missing required packages: ", paste(missing_packages, collapse = ", "))
  }
  
  required_objects <- list(
    all_countries = all_countries,
    all_provinces = all_provinces,
    all_districts = all_districts,
    afro_blocks   = afro_blocks,
    ist_blocks    = ist_blocks
  )
  
  missing_objects <- names(required_objects)[sapply(required_objects, is.null)]
  if (length(missing_objects) > 0) {
    stop("Missing required objects: ", paste(missing_objects, collapse = ", "))
  }
  
  block_definition <- if (identical(block_type, "afro")) afro_blocks else ist_blocks
  
  norm_text <- function(x) {
    if (!is.character(x)) x <- as.character(x)
    x[is.na(x)] <- ""
    x <- gsub("[\u2018\u2019\u201A\u2032]", "'", x)
    x <- gsub("[\u201C\u201D\u201E\u2033]", '"', x)
    # Treat hyphens the same as underscores -- province names are recorded
    # inconsistently across the shapefile and the survey data (e.g. data-side
    # "CUANZA-NORTE" vs shapefile "CUANZA NORTE").
    x <- gsub("[_-]", " ", x)
    # Drop apostrophes entirely (not just curly->straight) -- they're recorded
    # inconsistently too (shapefile "N'DJAMENA" vs data "NDJAMENA").
    x <- gsub("'", "", x)
    x <- gsub("\\s+", " ", x)
    x <- trimws(x)
    # Strip Senegal's "RM " (Region Medicale) health-administrative prefix
    # that the survey data prepends to some province names (e.g. data-side
    # "RM SAINT LOUIS" vs shapefile "SAINT LOUIS", "RM MATAM" vs "MATAM").
    # Confirmed as a systematic naming convention -- not a per-district guess.
    x <- sub("^(?i)RM\\s+", "", x, perl = TRUE)
    toupper(x)
  }

  # Safe singleton fallback for the disambiguation join: some district names
  # need a province match to pick the right polygon (see .match_key below),
  # but the survey data's province spelling sometimes doesn't match the
  # shapefile's at all (typos, old vs new transliterations, abbreviations --
  # e.g. data "CUBANGO" vs shapefile "CUANDO CUBANGO"). No normalization rule
  # can chase every such variant safely. Instead: after the exact match_key
  # join, if EXACTLY ONE shapefile polygon and EXACTLY ONE distinct orphaned
  # data spelling remain unmatched for a given district name, they must refer
  # to the same real place -- repoint those rows' .match_key so the existing
  # join picks them up. If more than one candidate remains on either side,
  # leave it alone (stays unmatched, as before) rather than risk mixing two
  # real districts' data together.
  apply_singleton_fallback <- function(district_layer, data, ambiguous_pairs) {
    if (length(ambiguous_pairs) == 0 || is.null(data) || nrow(data) == 0) return(data)

    shp_keys <- district_layer
    if (inherits(shp_keys, "sf")) shp_keys <- sf::st_drop_geometry(shp_keys)
    shp_keys <- unique(shp_keys[shp_keys$.pair %in% ambiguous_pairs, c(".pair", ".match_key"), drop = FALSE])
    if (nrow(shp_keys) == 0) return(data)

    unmatched_shapes <- shp_keys[!(shp_keys$.match_key %in% data$.match_key), , drop = FALSE]
    if (nrow(unmatched_shapes) == 0) return(data)

    is_ambiguous_row <- data$.pair %in% ambiguous_pairs
    is_unmatched_row <- !(data$.match_key %in% shp_keys$.match_key)
    orphan_rows <- unique(data[is_ambiguous_row & is_unmatched_row, c(".pair", ".match_key"), drop = FALSE])
    if (nrow(orphan_rows) == 0) return(data)

    shape_counts  <- table(unmatched_shapes$.pair)
    orphan_counts <- table(orphan_rows$.pair)
    safe_pairs <- intersect(names(shape_counts[shape_counts == 1]), names(orphan_counts[orphan_counts == 1]))
    if (length(safe_pairs) == 0) return(data)

    target_key <- setNames(unmatched_shapes$.match_key, unmatched_shapes$.pair)[safe_pairs]
    redirect <- is_ambiguous_row & is_unmatched_row & (data$.pair %in% safe_pairs)
    if (any(redirect)) {
      data$.match_key[redirect] <- unname(target_key[data$.pair[redirect]])
    }
    data
  }

  normalize_perf <- function(x) {
    if (!is.character(x)) x <- as.character(x)
    x <- ifelse(is.na(x), NA_character_, x)
    x <- tolower(trimws(gsub("_", " ", x)))
    x <- gsub("\\s+", " ", x)
    
    dplyr::case_when(
      x == "high" ~ "high",
      x %in% c("moderate", "mod", "medium") ~ "moderate",
      x == "poor" ~ "poor",
      x %in% c("very poor", "verypoor", "v poor", "v. poor") ~ "very poor",
      TRUE ~ NA_character_
    )
  }
  
  parse_mixed_dates <- function(x,
                                orders = c(
                                  "dmy", "dmY", "d/m/Y", "d.m.Y",
                                  "ymd", "Ymd", "Y-m-d", "Y/m/d",
                                  "mdy", "mdY", "m/d/Y", "m.d.Y"
                                )) {
    if (inherits(x, "Date")) return(as.Date(x))
    if (inherits(x, "POSIXt")) return(as.Date(x))
    
    if (is.numeric(x)) {
      if (all(is.na(x) | (x > 10000 & x < 60000))) {
        return(as.Date(x, origin = "1899-12-30"))
      } else {
        return(as.Date(x, origin = "1970-01-01"))
      }
    }
    
    x_chr <- as.character(x)
    x_chr[x_chr %in% c("", "NA", "NaN", "N/A")] <- NA_character_
    parsed <- suppressWarnings(lubridate::parse_date_time(x_chr, orders = orders, quiet = TRUE))
    as.Date(parsed)
  }
  
  parse_month_filter <- function(mf) {
    if (is.null(mf)) return(NULL)
    
    if (is.numeric(mf)) {
      out <- as.integer(mf)
      out <- out[!is.na(out)]
      out <- out[out >= 1 & out <= 12]
      return(unique(out))
    }
    
    m_chr <- tolower(trimws(as.character(mf)))
    m_chr[m_chr %in% c("", "na", "n/a", "nan")] <- NA_character_
    m_chr <- m_chr[!is.na(m_chr)]
    if (length(m_chr) == 0) return(NULL)
    
    out <- integer(0)
    
    is_num <- grepl("^[0-9]+$", m_chr)
    if (any(is_num)) out <- c(out, as.integer(m_chr[is_num]))
    
    m2 <- m_chr[!is_num]
    if (length(m2) > 0) {
      idx_full <- match(m2, tolower(month.name))
      idx_abb  <- match(m2, tolower(month.abb))
      idx <- ifelse(!is.na(idx_full), idx_full, idx_abb)
      out <- c(out, idx[!is.na(idx)])
    }
    
    out <- out[!is.na(out)]
    out <- out[out >= 1 & out <= 12]
    unique(out)
  }
  
  compute_start_date <- function(max_date, x_months) {
    max_month <- lubridate::floor_date(max_date, "month")
    if (x_months <= 1) return(max_month)
    month_seq <- seq(from = max_month, by = "-1 month", length.out = x_months)
    min(month_seq)
  }
  
  filter_last_data_months_per_country <- function(df, x) {
    x <- as.integer(x)
    if (is.na(x) || x < 1) {
      stop("'last_data_months' must be a positive integer.")
    }
    
    req_cols <- c("country", "round_start_date", "performance")
    miss <- setdiff(req_cols, names(df))
    if (length(miss) > 0) {
      stop("Missing required columns for last_data_months: ", paste(miss, collapse = ", "))
    }
    
    df2 <- df |>
      dplyr::mutate(
        round_start_date = as.Date(round_start_date),
        yearmonth   = lubridate::floor_date(round_start_date, "month"),
        country_key = norm_text(country),
        perf_norm   = normalize_perf(performance)
      ) |>
      dplyr::filter(!is.na(round_start_date), !is.na(yearmonth), !is.na(country_key))
    
    keep_months <- df2 |>
      dplyr::filter(!is.na(perf_norm)) |>
      dplyr::distinct(country_key, yearmonth) |>
      dplyr::arrange(country_key, dplyr::desc(yearmonth)) |>
      dplyr::group_by(country_key) |>
      dplyr::slice_head(n = x) |>
      dplyr::ungroup()
    
    df2 |>
      dplyr::semi_join(keep_months, by = c("country_key", "yearmonth")) |>
      dplyr::arrange(country_key, round_start_date) |>
      dplyr::select(-yearmonth, -perf_norm)
  }
  
  make_high_perf_heatmap <- function(df, geo_level = "country") {
    
    geo_level <- ifelse(geo_level %in% c("country", "province"), geo_level, "country")
    geo_var <- geo_level
    
    if (!geo_var %in% names(df)) {
      stop("Column '", geo_var, "' not found for heatmap.")
    }
    
    # Prepare data
    heatmap_data <- df |>
      dplyr::mutate(
        year = lubridate::year(round_start_date),
        month_num = lubridate::month(round_start_date),
        month_label = factor(month.abb[month_num], levels = month.abb),
        geo_name = .data[[geo_var]]
      ) |>
      dplyr::filter(
        !is.na(geo_name),
        !is.na(year),
        !is.na(month_num),
        !is.na(performance)
      ) |>
      dplyr::group_by(geo_name, year, month_num, month_label) |>
      dplyr::summarise(
        total_districts = dplyr::n_distinct(district_key),
        high_districts  = dplyr::n_distinct(district_key[performance == "high"]),
        prop_high = dplyr::if_else(
          total_districts > 0,
          100 * high_districts / total_districts,
          NA_real_
        ),
        .groups = "drop"
      ) |>
      dplyr::filter(!is.na(prop_high)) |>
      dplyr::mutate(
        # SOP-aligned heatmap bands
        heatmap_band = dplyr::case_when(
          prop_high >= 80 ~ "High\n80–100%",
          prop_high >= 50 & prop_high < 80 ~ "Moderate\n50–80%",
          prop_high >= 25 & prop_high < 50 ~ "Low\n25–50%",
          prop_high >= 0 & prop_high < 25 ~ "Critical\n0–25%",
          TRUE ~ NA_character_
        ),
        heatmap_band = factor(
          heatmap_band,
          levels = c(
            "Critical\n0–25%",
            "Low\n25–50%",
            "Moderate\n50–80%",
            "High\n80–100%"
          )
        ),
        # Labels
        label_value = paste0(round(prop_high, 0), "%"),
        label_sub = paste0("(", high_districts, "/", total_districts, ")"),
        # Dynamic text color for readability
        label_color = dplyr::case_when(
          prop_high >= 50 ~ "black",      # Dark text on yellow/green
          TRUE ~ "white"                   # White text on red/dark red
        )
      )
    
    if (nrow(heatmap_data) == 0) {
      stop("No heatmap data generated.")
    }
    
    # Calculate dynamic sizing parameters
    n_entities <- length(unique(heatmap_data$geo_name))
    n_years <- length(unique(heatmap_data$year))
    n_months <- length(unique(heatmap_data$month_label))
    
    # Dynamic text sizes
    if (n_entities <= 10) {
      main_text_size <- 2.8
      sub_text_size <- 2.8
      y_axis_text_size <- 11
      tile_height <- 0.88
      tile_width <- 0.92
      legend_position <- "bottom"
    } else if (n_entities <= 20) {
      main_text_size <- 2.3
      sub_text_size <- 2.2
      y_axis_text_size <- 9
      tile_height <- 0.85
      tile_width <- 0.90
      legend_position <- "bottom"
    } else if (n_entities <= 30) {
      main_text_size <- 1.9
      sub_text_size <- 1.8
      y_axis_text_size <- 8
      tile_height <- 0.82
      tile_width <- 0.88
      legend_position <- "right"
    } else if (n_entities <= 40) {
      main_text_size <- 1.5
      sub_text_size <- 1.4
      y_axis_text_size <- 7
      tile_height <- 0.80
      tile_width <- 0.85
      legend_position <- "right"
    } else {
      main_text_size <- 1.2
      sub_text_size <- 1.0
      y_axis_text_size <- 6
      tile_height <- 0.78
      tile_width <- 0.82
      legend_position <- "right"
    }
    
    
    
    
    # # Dynamic text sizes ORIGINAL
    # if (n_entities <= 10) {
    #   main_text_size <- 4.5
    #   sub_text_size <- 2.8
    #   y_axis_text_size <- 11
    #   tile_height <- 0.88
    #   tile_width <- 0.92
    #   legend_position <- "bottom"
    # } else if (n_entities <= 20) {
    #   main_text_size <- 3.5
    #   sub_text_size <- 2.2
    #   y_axis_text_size <- 9
    #   tile_height <- 0.85
    #   tile_width <- 0.90
    #   legend_position <- "bottom"
    # } else if (n_entities <= 30) {
    #   main_text_size <- 2.8
    #   sub_text_size <- 1.8
    #   y_axis_text_size <- 8
    #   tile_height <- 0.82
    #   tile_width <- 0.88
    #   legend_position <- "right"
    # } else if (n_entities <= 40) {
    #   main_text_size <- 2.2
    #   sub_text_size <- 1.4
    #   y_axis_text_size <- 7
    #   tile_height <- 0.80
    #   tile_width <- 0.85
    #   legend_position <- "right"
    # } else {
    #   main_text_size <- 1.8
    #   sub_text_size <- 1.0
    #   y_axis_text_size <- 6
    #   tile_height <- 0.78
    #   tile_width <- 0.82
    #   legend_position <- "right"
    # }
    
    # Create clean heatmap
    p <- ggplot2::ggplot(
      heatmap_data,
      ggplot2::aes(
        x = month_label,
        y = reorder(geo_name, -prop_high, FUN = mean, na.rm = TRUE),
        fill = heatmap_band
      )
    ) +
      # Main tiles
      ggplot2::geom_tile(
        color = "white",
        linewidth = ifelse(n_entities > 30, 0.6, 1.2),
        width = tile_width,
        height = tile_height
      ) +
      # Main percentage text
      ggplot2::geom_text(
        ggplot2::aes(label = label_value, color = label_color),
        size = main_text_size,
        fontface = "bold",
        show.legend = FALSE
      ) +
      # Subtitle with district counts - only if space permits
      {
        if (n_entities <= 30) {
          ggplot2::geom_text(
            ggplot2::aes(label = label_sub, color = label_color),
            size = sub_text_size,
            nudge_y = -0.35,
            show.legend = FALSE
          )
        }
      } +
      ggplot2::scale_color_identity() +
      # Facet by year
      ggplot2::facet_grid(
        . ~ year,
        scales = "free_x",
        space = "free_x"
      ) +
      # SOP-aligned color scheme
      ggplot2::scale_fill_manual(
        values = c(
          "Critical\n0–25%" = "brown4",
          "Low\n25–50%" = "red",
          "Moderate\n50–80%" = "yellow",
          "High\n80–100%" = "green4"
        ),
        drop = FALSE,
        name = "Performance Category\n(% High-Performing Districts)"
      ) +
      # Labels with WHO target in caption
      ggplot2::labs(
        title = "LQAS District Performance Monitoring Dashboard",
        subtitle = paste0(
          "Tracking High-Performing Districts Over Time | ",
          toupper(ifelse(geo_level == "province", "Province-Level Analysis", "Country-Level Analysis")),
          "\nProportion of districts achieving HIGH performance classification | ",
          "Total entities monitored: ", n_entities
        ),
        x = NULL,
        y = NULL,
        caption = paste0(
          "Note: Values show % of HIGH-performing districts (high/total districts in parentheses where space permits)\n",
          "WHO Target: ≥80% High-Performing Districts\n",
          "Trend indicators: Month-over-month changes >5 percentage points (available in underlying data)\n",
          "Source: PEP SIA Repository | World Health Organization AFRO | Generated: ", 
          format(Sys.Date(), "%d %B %Y")
        )
      ) +
      # Professional theme
      ggplot2::theme_minimal(base_size = tsz(12)) +
      ggplot2::theme(
        # Background
        plot.background = ggplot2::element_rect(fill = "white", color = NA),
        panel.background = ggplot2::element_rect(fill = "white", color = NA),
        
        # Title and subtitle
        plot.title = ggplot2::element_text(
          face = "bold",
          size = ifelse(n_entities > 30, 16, 20),
          hjust = 0,
          color = "#004B87",
          margin = ggplot2::margin(b = 5, t = 10)
        ),
        plot.subtitle = ggplot2::element_text(
          size = ifelse(n_entities > 30, 9, 11),
          hjust = 0,
          color = "#4A4A4A",
          margin = ggplot2::margin(b = 15),
          lineheight = 1.3
        ),
        
        # Axis text
        axis.text.x = ggplot2::element_text(
          angle = ifelse(n_months > 6, 90, 45),
          hjust = ifelse(n_months > 6, 0, 1),
          vjust = ifelse(n_months > 6, 0.5, 1),
          face = "bold",
          size = max(6, min(10, y_axis_text_size - 1)),
          color = "#333333"
        ),
        axis.text.y = ggplot2::element_text(
          size = y_axis_text_size,
          face = "bold",
          color = "#333333",
          margin = ggplot2::margin(r = 8)
        ),
        
        # Grid lines
        panel.grid = ggplot2::element_blank(),
        
        # Facet strips
        strip.text = ggplot2::element_text(
          face = "bold",
          size = ifelse(n_entities > 30, 11, 14),
          color = "white",
          margin = ggplot2::margin(t = 6, b = 6)
        ),
        strip.background = ggplot2::element_rect(
          fill = "#004B87",
          color = "#002B54",
          linewidth = 0.8
        ),
        
        # Legend
        legend.position = legend_position,
        legend.title = ggplot2::element_text(
          face = "bold",
          size = ifelse(n_entities > 30, 8, 10),
          color = "#004B87"
        ),
        legend.text = ggplot2::element_text(
          size = ifelse(n_entities > 30, 7, 9),
          lineheight = 1.1
        ),
        legend.key.width = ggplot2::unit(ifelse(n_entities > 30, 0.8, 1.2), "cm"),
        legend.key.height = ggplot2::unit(ifelse(n_entities > 30, 0.4, 0.6), "cm"),
        legend.box = ifelse(n_entities > 30, "horizontal", "vertical"),
        
        # Caption
        plot.caption = ggplot2::element_text(
          size = ifelse(n_entities > 30, 7, 8),
          hjust = 0,
          color = "#666666",
          margin = ggplot2::margin(t = 12, b = 5),
          lineheight = 1.3
        ),
        
        # Margins and spacing
        plot.margin = ggplot2::margin(10, 15, 10, 10),
        panel.spacing.x = ggplot2::unit(ifelse(n_entities > 30, 0.4, 0.8), "cm"),
        panel.spacing.y = ggplot2::unit(0.2, "cm")
      )
    
    # Print sizing info for debugging
    message("Heatmap generated with:")
    message("  - Entities: ", n_entities)
    message("  - Years: ", n_years)
    message("  - Months: ", n_months)
    message("  - Main text size: ", main_text_size)
    message("  - Y-axis text size: ", y_axis_text_size)
    message("  - Legend position: ", legend_position)
    
    return(p)
  }   
  
  filtered_data <- data
  
  if (!is.null(block_selection) && block_selection != "All") {
    if (!block_selection %in% names(block_definition)) {
      stop("Unknown block_selection: ", block_selection)
    }
    block_countries <- block_definition[[block_selection]]
    filtered_data <- filtered_data |> dplyr::filter(country %in% block_countries)
  } else {
    block_countries <- unlist(block_definition)
  }
  
  if (!is.null(country_selection) && length(country_selection) > 0) {
    filtered_data <- filtered_data |> dplyr::filter(country %in% country_selection)
    block_countries <- country_selection
  }
  
  if (!is.null(province_selection) && length(province_selection) > 0) {
    filtered_data <- filtered_data |> dplyr::filter(province %in% province_selection)
  }
  
  if (!is.null(district_selection) && length(district_selection) > 0) {
    filtered_data <- filtered_data |> dplyr::filter(district %in% district_selection)
  }
  
  show_africa_bg  <- is.null(block_selection) || identical(block_selection, "All")
  label_districts <- isTRUE(show_district_labels)
  
  if (!"round_start_date" %in% names(filtered_data)) {
    stop("Column 'round_start_date' not found in data.")
  }
  
  filtered_data <- filtered_data |>
    dplyr::mutate(round_start_date = parse_mixed_dates(round_start_date)) |>
    dplyr::filter(!is.na(round_start_date))
  
  if (nrow(filtered_data) == 0) {
    stop("No data left after parsing 'round_start_date'.")
  }
  
  if (!is.null(year_filter) || !is.null(month_filter)) {
    
    if (is.null(year_filter) || is.null(month_filter)) {
      stop("Both 'year_filter' and 'month_filter' must be provided.")
    }
    
    y <- as.integer(year_filter)
    mm <- parse_month_filter(month_filter)
    
    if (is.na(y) || y < 1900 || y > 2100) {
      stop("'year_filter' must be a valid year.")
    }
    if (is.null(mm) || length(mm) < 1) {
      stop("'month_filter' must contain one or more valid months.")
    }
    
    filtered_data <- filtered_data |>
      dplyr::filter(
        lubridate::year(round_start_date) == y,
        lubridate::month(round_start_date) %in% mm
      )
    
  } else if (!is.null(last_data_months)) {
    
    filtered_data <- filter_last_data_months_per_country(filtered_data, last_data_months)
    
  } else if (!is.null(x_months) && !is.null(year_selection)) {
    
    ysel <- as.integer(year_selection)
    
    year_data <- filtered_data |>
      dplyr::filter(lubridate::year(round_start_date) == ysel)
    
    if (nrow(year_data) == 0) {
      stop("No data available for the selected year.")
    }
    
    max_date   <- max(year_data$round_start_date, na.rm = TRUE)
    start_date <- compute_start_date(max_date, as.integer(x_months))
    
    filtered_data <- filtered_data |>
      dplyr::filter(
        round_start_date >= start_date,
        round_start_date <= max_date,
        lubridate::year(round_start_date) == ysel
      )
    
  } else if (!is.null(x_months)) {
    
    max_date   <- max(filtered_data$round_start_date, na.rm = TRUE)
    start_date <- compute_start_date(max_date, as.integer(x_months))
    
    filtered_data <- filtered_data |>
      dplyr::filter(round_start_date >= start_date, round_start_date <= max_date)
    
  } else if (!is.null(year_selection)) {
    
    # Specific Year(s): one or several years
    ysel <- sort(unique(stats::na.omit(suppressWarnings(as.integer(year_selection)))))
    if (length(ysel) == 0) {
      stop("Select at least one valid year.")
    }
    filtered_data <- filtered_data |>
      dplyr::filter(lubridate::year(round_start_date) %in% ysel)
  }
  
  if (nrow(filtered_data) == 0) {
    stop("No data available for the selected filters.")
  }
  
  processed_data <- filtered_data |>
    dplyr::mutate(
      round_start_date = as.Date(round_start_date),
      performance = normalize_perf(performance),
      country_key  = norm_text(country),
      province_key = if ("province" %in% names(filtered_data)) norm_text(province) else NA_character_,
      district_key = norm_text(district)
    ) |>
    dplyr::filter(!is.na(performance), !is.na(country_key), !is.na(district_key))
  
  if (nrow(processed_data) == 0) {
    stop("No data available after normalizing fields.")
  }
  
  if (!is.null(never_high_performing) || !is.null(always_high_performing)) {
    
    perf_by_dist_tmp <- processed_data |>
      dplyr::group_by(country_key, district_key) |>
      dplyr::summarise(
        total_rounds = dplyr::n(),
        ever_high    = any(performance == "high", na.rm = TRUE),
        always_high  = all(performance == "high", na.rm = TRUE),
        .groups = "drop"
      )
    
    if (!is.null(never_high_performing) && isTRUE(never_high_performing)) {
      never_high_districts <- perf_by_dist_tmp |>
        dplyr::filter(!ever_high) |>
        dplyr::select(country_key, district_key)
      
      processed_data <- processed_data |>
        dplyr::inner_join(never_high_districts, by = c("country_key", "district_key"))
    }
    
    if (!is.null(always_high_performing) && isTRUE(always_high_performing)) {
      always_high_districts <- perf_by_dist_tmp |>
        dplyr::filter(always_high) |>
        dplyr::select(country_key, district_key)
      
      processed_data <- processed_data |>
        dplyr::inner_join(always_high_districts, by = c("country_key", "district_key"))
    }
  }
  
  if (nrow(processed_data) == 0) {
    stop("No data available after applying performance status filters.")
  }
  
  # Countries drawn on the maps. The block lists the app passes in are trimmed to the countries that have LQAS data
  # (update_blocks_with_actual_data in app.R), which hid block countries without data (Comoros, South Africa,
  # Lesotho, ...). When one block is selected, its full definition (.blocks_raw, saved by app.R before the trim)
  # is drawn as well, in grey where there is nothing to show. Data and district matching are not affected.
  map_countries <- block_countries
  if (identical(block_type, "afro") && (is.null(country_selection) || length(country_selection) == 0)) {
    raw_blocks <- get0(".blocks_raw", envir = globalenv(), inherits = FALSE)
    if (is.list(raw_blocks)) {
      if (!is.null(block_selection) && !identical(block_selection, "All")) {
        if (block_selection %in% names(raw_blocks)) map_countries <- base::union(block_countries, raw_blocks[[block_selection]])
      } else {
        # whole region: every country of every block
        map_countries <- base::union(block_countries, unlist(raw_blocks, use.names = FALSE))
      }
    }
  }

  country_layer  <- all_countries |> dplyr::filter(ADM0_NAME %in% map_countries)
  province_layer <- all_provinces |> dplyr::filter(ADM0_NAME %in% map_countries)
  district_layer <- all_districts |> dplyr::filter(ADM0_NAME %in% block_countries)
  district_layer$.fid <- seq_len(nrow(district_layer))   # polygon id, used by the interactive map

  AFRO_layer <- tryCatch(all_countries |> dplyr::filter(WHO_REGION == "AFRO"), error = function(e) NULL)
  Africa     <- tryCatch(all_countries |> dplyr::filter(WORLD_CONTINENTS == "AFRICA"), error = function(e) NULL)

  # Disambiguated join key -- ambiguous_district_pairs is passed in explicitly
  # from app.R (computed once at startup by compute_ambiguous_district_pairs()).
  # Only affects the minority of district names that recur in more than one
  # province within the same country; every other district joins exactly as
  # before (country_key/district_key already computed above).
  if (is.null(ambiguous_district_pairs)) ambiguous_district_pairs <- character(0)
  district_layer$.country_key  <- norm_text(district_layer$ADM0_NAME)
  district_layer$.district_key <- norm_text(district_layer$ADM2_NAME)
  district_layer$.province_key <- if ("ADM1_NAME" %in% names(district_layer)) norm_text(district_layer$ADM1_NAME) else NA_character_
  district_layer$.pair <- paste(district_layer$.country_key, district_layer$.district_key, sep = "||")
  district_layer$.match_key <- ifelse(
    district_layer$.pair %in% ambiguous_district_pairs,
    paste(district_layer$.pair, district_layer$.province_key, sep = "||"),
    district_layer$.pair
  )

  processed_data$.pair <- paste(processed_data$country_key, processed_data$district_key, sep = "||")
  processed_data$.match_key <- ifelse(
    processed_data$.pair %in% ambiguous_district_pairs,
    paste(processed_data$.pair, processed_data$province_key, sep = "||"),
    processed_data$.pair
  )

  processed_data <- apply_singleton_fallback(district_layer, processed_data, ambiguous_district_pairs)

  processed_data <- processed_data |>
    dplyr::mutate(yearmonth = lubridate::floor_date(round_start_date, "month"))
  
  unique_months <- sort(unique(processed_data$yearmonth))
  plots_list <- list()

  # Join geometry to the survey data ONCE across every month, instead of
  # once per month inside the loop below. left_join() with an sf x-side
  # re-attaches (and effectively duplicates) the ENTIRE district_layer's
  # geometry on every call -- looping it per month meant re-duplicating
  # every district's polygon (matched or not, since left_join keeps every
  # district_layer row) once per month, only to immediately discard the
  # unmatched (NA performance) rows right after. A single join across the
  # whole processed_data (all months at once) followed by split()-ing the
  # result by month produces the exact same per-month row set, just
  # without the repeated full-geometry duplication.
  if (isTRUE(interactive_only)) {
    # The interactive map only needs the results (a table) and the outlines of the districts that have one (taken from district_layer below): the join
    # that copies every polygon and the split into one sf object per month (about 3 s over the whole region) are skipped.
    joined_all <- NULL
    joined_attr <- suppressWarnings(
      dplyr::left_join(sf::st_drop_geometry(district_layer), processed_data, by = ".match_key", relationship = "many-to-many")
    ) |>
      dplyr::filter(!is.na(performance))
    joined_by_month <- list()
  } else {
    joined_all <- suppressWarnings(
      dplyr::left_join(
        district_layer,
        processed_data,
        by = ".match_key",
        relationship = "many-to-many"
      )
    ) |>
      dplyr::filter(!is.na(performance))
    joined_attr <- NULL
    joined_by_month <- if (nrow(joined_all) > 0) split(joined_all, joined_all$yearmonth) else list()
  }
  n_joined <- if (is.null(joined_all)) nrow(joined_attr) else nrow(joined_all)

  # Map extent: the main land masses of the layer plus every district that has data, so a far-away islet
  # (Seychelles, Mauritius, ...) no longer shrinks every map and leaves blank bands around it.
  view_bb <- tryCatch({
    base_sf <- if (isTRUE(show_africa_bg) && !is.null(Africa)) Africa else country_layer
    parts   <- suppressWarnings(sf::st_cast(sf::st_make_valid(sf::st_geometry(base_sf)), "POLYGON"))
    ar      <- as.numeric(sf::st_area(parts))
    keep    <- ar >= 0.0005 * sum(ar)
    bb      <- sf::st_bbox(parts[keep])
    # island countries (Mauritius, Seychelles, Comoros, Cabo Verde, Sao Tome...) are far smaller than the 0.05% cut-off: keep the main polygon of every country of the map
    # whole region (no block chosen): every African country counts, also those outside the blocks (Cabo Verde, Sao Tome...)
    frame_layer <- if (is.null(block_selection) && (is.null(country_selection) || length(country_selection) == 0) && !is.null(Africa)) Africa else country_layer
    cp  <- suppressWarnings(sf::st_cast(sf::st_cast(sf::st_make_valid(frame_layer[, "ADM0_NAME"]), "MULTIPOLYGON"), "POLYGON"))   # via MULTIPOLYGON: a direct cast keeps only one part of a multi-part country
    cpa <- as.numeric(sf::st_area(cp))
    big <- as.logical(stats::ave(cpa, cp$ADM0_NAME, FUN = function(z) z == max(z)))
    cb2 <- sf::st_bbox(cp[big, ])
    bb[c("xmin", "ymin")] <- pmin(bb[c("xmin", "ymin")], cb2[c("xmin", "ymin")])
    bb[c("xmax", "ymax")] <- pmax(bb[c("xmax", "ymax")], cb2[c("xmax", "ymax")])
    if (n_joined > 0) {
      db <- if (is.null(joined_all)) sf::st_bbox(district_layer[district_layer$.fid %in% unique(joined_attr$.fid), ]) else sf::st_bbox(joined_all)
      bb[c("xmin", "ymin")] <- pmin(bb[c("xmin", "ymin")], db[c("xmin", "ymin")])
      bb[c("xmax", "ymax")] <- pmax(bb[c("xmax", "ymax")], db[c("xmax", "ymax")])
    }
    padx <- 0.02 * (bb[["xmax"]] - bb[["xmin"]]); pady <- 0.02 * (bb[["ymax"]] - bb[["ymin"]])
    c(xmin = bb[["xmin"]] - padx, xmax = bb[["xmax"]] + padx, ymin = bb[["ymin"]] - pady, ymax = bb[["ymax"]] + pady)
  }, error = function(e) NULL)

  # Matched geometry + results for the interactive map (tab "Interactive Map"); built from the same join as the static maps
  iv <- tryCatch({
    jd  <- if (is.null(joined_all)) joined_attr else sf::st_drop_geometry(joined_all)
    gcol <- function(nm) if (nm %in% names(jd)) jd[[nm]] else rep(NA, nrow(jd))
    rows <- data.frame(
      .fid = jd$.fid, month = as.Date(jd$yearmonth), date = as.Date(jd$round_start_date),
      performance = as.character(jd$performance),
      ADM0_NAME = as.character(jd$ADM0_NAME), ADM1_NAME = as.character(jd$ADM1_NAME), ADM2_NAME = as.character(jd$ADM2_NAME),
      vaccine = as.character(gcol("vaccine.type")), round = as.character(gcol("roundNumber")),
      sampled = suppressWarnings(as.numeric(gcol("total_sampled"))),
      vaccinated = suppressWarnings(as.numeric(gcol("total_vaccinated"))),
      stringsAsFactors = FALSE, check.names = FALSE
    )
    list(
      rows = rows,
      shapes = district_layer[district_layer$.fid %in% unique(rows$.fid), c(".fid", "ADM0_NAME", "ADM1_NAME", "ADM2_NAME")],
      countries = country_layer[, "ADM0_NAME"],
      view = if (!is.null(view_bb)) view_bb else sf::st_bbox(country_layer),
      block = if (!is.null(block_selection) && length(block_selection) == 1) as.character(block_selection) else NULL,
      # the rest of Africa (non-AFRO countries such as Egypt, Libya, Sudan, Somalia, Morocco...) and Western Sahara, drawn as context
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
    )
  }, error = function(e) NULL)

  # the interactive map only needs the district results: skip the static maps, heatmap and tables (much faster over the whole history)
  if (isTRUE(interactive_only)) return(list(iv = iv))

  for (sel_date in unique_months) {

    sel_date <- as.Date(sel_date)
    month_data <- processed_data |> dplyr::filter(yearmonth == sel_date)
    if (nrow(month_data) == 0) next

    plot_title <- format(sel_date, "%b %Y")      # only the month and the year; the page title is on the top left of the whole figure

    lqas_performance <- joined_by_month[[as.character(sel_date)]]
    if (is.null(lqas_performance) || nrow(lqas_performance) == 0) next

    label_data <- NULL
    
    if (isTRUE(label_districts)) {
      label_data <- lqas_performance |>
        sf::st_as_sf() |>
        dplyr::group_by(ADM0_NAME, ADM1_NAME, ADM2_NAME) |>
        dplyr::slice(1) |>
        dplyr::ungroup()
      
      if (!is.null(district_selection) && length(district_selection) > 0) {
        label_data <- label_data |> dplyr::filter(ADM2_NAME %in% district_selection)
      }
      
      if (nrow(label_data) > 0) {
        label_data <- suppressWarnings(sf::st_point_on_surface(label_data))
      } else {
        label_data <- NULL
      }
    }
    
    district_counts <- lqas_performance |>
      sf::st_drop_geometry() |>
      dplyr::distinct(ADM0_NAME, ADM1_NAME, ADM2_NAME, performance) |>
      dplyr::count(performance, name = "count")
    
    labels_with_counts <- district_counts |>
      dplyr::mutate(label = paste0(performance, " (", count, ")")) |>
      dplyr::pull(label, name = performance)
    
    # ---- Modern look ----------------------------------------------------------------------------------
    # Soft neutral base, one colour per LQAS band (LQAS_PERF_COLS, same as the stacked bars), hairline white
    # district borders, month title + one-line summary on the left, a bar of district counts under each map
    # and ONE shared legend for the whole figure (collected in the multiplot below).
    cnt_by_band <- stats::setNames(rep(0L, length(LQAS_PERF_BANDS)), LQAS_PERF_BANDS)
    cnt_by_band[as.character(district_counts$performance)] <- as.integer(district_counts$count)
    n_dist    <- sum(cnt_by_band)
    pct_high  <- if (n_dist > 0) round(100 * cnt_by_band[["high"]] / n_dist) else 0
    panel_sub <- paste0(format(n_dist, big.mark = ","), " districts  ·  ", pct_high, "% high")

    base_map <- ggplot2::ggplot()

    if (isTRUE(show_africa_bg) && !is.null(AFRO_layer) && !is.null(Africa)) {
      base_map <- base_map +
        ggplot2::geom_sf(data = Africa, linewidth = 0.2, color = "white", fill = LQAS_MAP_UI$africa) +
        ggplot2::geom_sf(data = AFRO_layer, linewidth = 0.2, color = "white", fill = LQAS_MAP_UI$afro)
    }

    p <- base_map +
      ggplot2::geom_sf(data = country_layer, fill = LQAS_MAP_UI$land, color = "white", linewidth = 0.3) +
      ggplot2::geom_sf(data = province_layer, color = LQAS_MAP_UI$province, fill = NA, linewidth = 0.12) +
      ggplot2::geom_sf(data = lqas_performance, ggplot2::aes(fill = performance), color = "white", linewidth = 0.1) +
      {
        if (!is.null(label_data)) {
          ggplot2::geom_sf_text(
            data = label_data,
            ggplot2::aes(label = ADM2_NAME),
            size = 2,
            colour = LQAS_MAP_UI$ink,
            check_overlap = TRUE
          )
        } else {
          NULL
        }
      } +
      # Skip graticule/datum computation entirely -- coord_sf() computes
      # lon/lat gridlines via sf::st_graticule() by default even though
      # theme_void() never draws them, and that computation runs once per
      # panel. With one panel per month in the multiplot, this was a large
      # share of total render time for no visual difference at all.
      ggplot2::coord_sf(
        datum = NA, expand = FALSE,
        xlim = if (!is.null(view_bb)) view_bb[c("xmin", "xmax")] else NULL,
        ylim = if (!is.null(view_bb)) view_bb[c("ymin", "ymax")] else NULL
      ) +
      ggplot2::scale_fill_manual(
        values = LQAS_PERF_COLS,
        limits = LQAS_PERF_BANDS,      # all four bands in every panel, so the legend is identical and can be shared
        breaks = LQAS_PERF_BANDS,
        drop = FALSE,
        na.translate = FALSE,
        name = "LQAS result"
      ) +
      ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1)) +
      ggplot2::theme_void(base_size = tsz(9)) +
      ggplot2::labs(title = plot_title, subtitle = panel_sub) +
      ggplot2::theme(
        plot.title.position = "plot",
        plot.title = ggplot2::element_text(
          size = tsz(12.5), face = "bold", hjust = 0, colour = LQAS_MAP_UI$ink,
          margin = ggplot2::margin(b = 1)
        ),
        plot.subtitle = ggplot2::element_text(
          size = tsz(8.5), hjust = 0, colour = LQAS_MAP_UI$muted,
          margin = ggplot2::margin(b = 2)
        ),
        plot.margin = ggplot2::margin(4, 6, 2, 6),
        legend.position = "none"
      )

    # Western Sahara in grey (helper of map_disputed_area.R); the helper also restyles plain outline layers, so the country outlines are added after it
    p <- add_disputed_area(p, fill = LQAS_MAP_UI$disputed, border = LQAS_MAP_UI$africa, linewidth = 0.2) +
      ggplot2::geom_sf(data = country_layer, fill = NA, color = LQAS_MAP_UI$outline, linewidth = 0.3,
                       inherit.aes = FALSE, show.legend = FALSE)[[1]]

    # number of districts per band, as one stacked bar under the map
    bar_df <- data.frame(
      performance = factor(LQAS_PERF_BANDS, levels = LQAS_PERF_BANDS),
      n = as.integer(cnt_by_band),
      stringsAsFactors = FALSE
    )
    bar_df$xmax <- cumsum(bar_df$n)
    bar_df$xmin <- bar_df$xmax - bar_df$n
    bar_df$mid  <- (bar_df$xmin + bar_df$xmax) / 2
    bar_df$lab  <- ifelse(n_dist > 0 & bar_df$n / max(n_dist, 1) >= 0.045, as.character(bar_df$n), "")
    bar_df$txt  <- ifelse(bar_df$performance == "moderate", LQAS_MAP_UI$ink, "white")
    bar <- ggplot2::ggplot(bar_df) +
      ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 1, fill = performance),
                         colour = "white", linewidth = 0.5, show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(x = mid, y = 0.5, label = lab, colour = txt),
                         size = tsz(3), fontface = "bold", show.legend = FALSE) +
      ggplot2::scale_colour_identity() +
      ggplot2::scale_fill_manual(values = LQAS_PERF_COLS, limits = LQAS_PERF_BANDS, drop = FALSE) +
      ggplot2::coord_cartesian(xlim = c(0, max(n_dist, 1)), ylim = c(0, 1), expand = FALSE) +
      ggplot2::theme_void() +
      ggplot2::theme(legend.position = "none", plot.margin = ggplot2::margin(0, 6, 16, 6))

    plots_list[[length(plots_list) + 1]] <- (p / bar) + patchwork::plot_layout(heights = c(1, 0.06))
  }
  
  if (length(plots_list) == 0) {
    stop("No maps generated for this period.")
  }
  
  perf_by_dist <- processed_data |>
    dplyr::group_by(country_key, district_key) |>
    dplyr::summarise(
      total_rounds = dplyr::n(),
      ever_high    = any(performance == "high", na.rm = TRUE),
      always_high  = all(performance == "high", na.rm = TRUE),
      worst_perf = dplyr::case_when(
        any(performance == "very poor") ~ "VERY POOR",
        any(performance == "poor") ~ "POOR",
        any(performance == "moderate") ~ "MODERATE",
        all(performance == "high") ~ "HIGH",
        TRUE ~ NA_character_
      ),
      .groups = "drop"
    )
  
  total_districts <- perf_by_dist |>
    dplyr::group_by(country_key) |>
    dplyr::summarise(total_districts = dplyr::n_distinct(district_key), .groups = "drop")
  
  high_performing <- perf_by_dist |>
    dplyr::filter(always_high == TRUE) |>
    dplyr::count(country_key, name = "high_performing_districts")
  
  poor_performing <- perf_by_dist |>
    dplyr::filter(ever_high == FALSE) |>
    dplyr::count(country_key, name = "poor_performing_districts")
  
  persistent_poor <- perf_by_dist |>
    dplyr::filter(ever_high == FALSE) |>
    dplyr::count(country_key, worst_perf, name = "district_count") |>
    tidyr::pivot_wider(
      names_from  = worst_perf,
      values_from = district_count,
      values_fill = 0
    )
  
  required_cols <- c("MODERATE", "POOR", "VERY POOR")
  for (col in required_cols) {
    if (!col %in% names(persistent_poor)) {
      persistent_poor[[col]] <- 0L
    }
  }
  
  country_lookup <- processed_data |>
    dplyr::distinct(country_key, country_disp = country)
  
  summary_table <- total_districts |>
    dplyr::left_join(high_performing, by = "country_key") |>
    dplyr::left_join(poor_performing, by = "country_key") |>
    dplyr::left_join(persistent_poor, by = "country_key") |>
    dplyr::left_join(country_lookup, by = "country_key") |>
    dplyr::mutate(
      high_performing_districts = dplyr::coalesce(high_performing_districts, 0L),
      poor_performing_districts = dplyr::coalesce(poor_performing_districts, 0L),
      Moderate = dplyr::coalesce(MODERATE, 0L),
      Poor = dplyr::coalesce(POOR, 0L),
      `Very Poor` = dplyr::coalesce(`VERY POOR`, 0L)
    ) |>
    dplyr::transmute(
      country = country_disp,
      total_districts,
      high_performing_districts,
      poor_performing_districts,
      Moderate,
      Poor,
      `Very Poor`,
      `Total (Persistent Poor)` = Moderate + Poor + `Very Poor`
    )
  
  summary_metrics <- list(
    total_districts = sum(summary_table$total_districts, na.rm = TRUE),
    high_performing_districts = sum(summary_table$high_performing_districts, na.rm = TRUE),
    poor_performing_districts = sum(summary_table$poor_performing_districts, na.rm = TRUE)
  )
  
  block_type_text <- ifelse(block_type == "afro", "AFRO Blocks", "IST Blocks")
  
  summary_flex <- flextable::flextable(summary_table) |>
    flextable::set_header_labels(
      country = "Country",
      total_districts = "Total Districts",
      high_performing_districts = "High Performing Districts",
      poor_performing_districts = "Poor Performing Districts",
      Moderate = "Moderate",
      Poor = "Poor",
      `Very Poor` = "Very Poor",
      `Total (Persistent Poor)` = "Total (Persistent Poor)"
    ) |>
    flextable::add_header_lines(
      values = paste("Districts with Persistent Poor Quality |", block_type_text)
    ) |>
    flextable::theme_vanilla() |>
    flextable::fontsize(size = 11, part = "all") |>
    flextable::bold(part = "header") |>
    flextable::align(align = "center", part = "all") |>
    flextable::autofit()
  
  num_plots <- length(plots_list)
  
  ncol_value <- ifelse(
    num_plots <= 3,
    num_plots,
    ifelse(
      num_plots <= 6,
      3,
      ifelse(
        num_plots <= 9,
        4,
        ifelse(num_plots <= 12, 4, ceiling(sqrt(num_plots)))
      )
    )
  )
  
  nrow_value <- ceiling(num_plots / ncol_value)
  
  # one shared legend, drawn once above the grid
  leg_df <- data.frame(
    performance = factor(LQAS_PERF_BANDS, levels = LQAS_PERF_BANDS),
    x = c(1.6, 2.75, 4.55, 5.75)
  )
  leg_plot <- ggplot2::ggplot(leg_df) +
    ggplot2::annotate("text", x = 0, y = 0.5, label = "LQAS result", hjust = 0, fontface = "bold",
                      size = tsz(3.9), colour = LQAS_MAP_UI$ink) +
    ggplot2::geom_point(ggplot2::aes(x = x, y = 0.5, fill = performance), shape = 22, size = tsz(4.2),
                        colour = "white", stroke = 0.4, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(x = x + 0.09, y = 0.5, label = as.character(performance)), hjust = 0,
                       size = tsz(3.6), colour = LQAS_MAP_UI$ink) +
    ggplot2::scale_fill_manual(values = LQAS_PERF_COLS, limits = LQAS_PERF_BANDS) +
    ggplot2::coord_cartesian(xlim = c(0, 13), ylim = c(0, 1), expand = FALSE, clip = "off") +
    ggplot2::theme_void() +
    ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 6))

  multiplot <- (leg_plot / patchwork::wrap_plots(plots_list, ncol = ncol_value, nrow = nrow_value)) +
    patchwork::plot_layout(heights = c(0.03, 1)) +
    patchwork::plot_annotation(
      title = "LQAS performance by district and month",
      subtitle = "District result in each monthly round. The bar under each map gives the number of districts per band.",
      caption = paste(
        "Source: PEP SIA Repository |",
        block_type_text,
        "| © WHO AFRO GIS CENTRE | Production date:",
        Sys.Date()
      ),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(
          size = tsz(19), face = "bold", hjust = 0, colour = LQAS_MAP_UI$ink,
          margin = ggplot2::margin(b = 3)
        ),
        plot.subtitle = ggplot2::element_text(
          size = tsz(10.5), hjust = 0, colour = LQAS_MAP_UI$muted,
          margin = ggplot2::margin(b = 8)
        ),
        plot.caption = ggplot2::element_text(
          size = tsz(9), hjust = 1, colour = LQAS_MAP_UI$muted,
          margin = ggplot2::margin(t = 8)
        ),
        plot.margin = ggplot2::margin(8, 10, 6, 10)
      )
    )

  heatmap_plot <- make_high_perf_heatmap(
    df = processed_data,
    geo_level = heatmap_geo_level
  )
  
  # shape of one map (width / height of the country layer): the app sizes the picture from it so a wide country is not drawn in a tall, mostly blank canvas
  map_aspect <- tryCatch({
    bb <- sf::st_bbox(if (isTRUE(show_africa_bg) && exists("Africa", inherits = FALSE) && !is.null(Africa)) Africa else country_layer)
    as.numeric((bb["xmax"] - bb["xmin"]) / (bb["ymax"] - bb["ymin"]))
  }, error = function(e) NA_real_)

  list(
    multiplot       = multiplot,
    iv              = iv,
    map_aspect      = map_aspect,
    map_ncol        = ncol_value,
    map_nrow        = nrow_value,
    heatmap         = heatmap_plot,
    maps            = plots_list,
    summary_table   = summary_flex,
    summary_data    = summary_table,
    summary_metrics = summary_metrics,
    period_info     = paste(
      "Data period:",
      min(processed_data$round_start_date, na.rm = TRUE),
      "to",
      max(processed_data$round_start_date, na.rm = TRUE)
    ),
    filtered_data = processed_data,
    selection = list(country = country_selection, province = province_selection, district = district_selection),
    block_type = block_type,
    heatmap_geo_level = heatmap_geo_level
  )
}


# ============================================================
# Stacked bars: share of LQAS results by performance band, with the 80% threshold
# One bar per country; when a country is selected one bar per province of that country;
# when a province is selected one bar per district of that province.
# `df` is the `filtered_data` of district_lqas_performance(), `selection` its `selection`.
# ============================================================
LQAS_PERF_BANDS <- c("high", "moderate", "poor", "very poor")
# One colour per LQAS band, used by the district maps and by the stacked bars of this tab: the standard
# performance colours (same as the District Summary Map and the earlier version of these maps).
LQAS_PERF_COLS  <- c("high" = "green4", "moderate" = "yellow", "poor" = "red", "very poor" = "brown4")
# Neutral colours of the district maps (land without data, province lines, outlines, text)
LQAS_MAP_UI <- list(
  africa = "#D6DCE1", afro = "#F8F9FB", land = "#F5F7F9", province = "#E4E9ED",
  outline = "#5A6B74", disputed = "#4D4D4D", ink = "#14303A", muted = "#6B7A82"
)

# Height (same unit as `width`) of the month-by-district map picture, from the shape of the maps and the panel grid.
# Without it the picture used a fixed canvas and a wide country (Ethiopia) left large blank bands above and below.
perf_maps_size <- function(res, width = 16, legend_share = 0.30, title_h = 1.1, panel_title_h = 0.45) {
  asp <- if (is.null(res)) NULL else res$map_aspect
  nc <- if (is.null(res)) NULL else res$map_ncol
  nr <- if (is.null(res)) NULL else res$map_nrow
  if (is.null(asp) || is.null(nc) || is.null(nr) || !is.finite(asp) || asp <= 0) return(width * 0.75)
  cell_w <- width / nc
  map_h <- (cell_w * (1 - legend_share)) / asp
  max(width * 0.25, nr * (map_h + panel_title_h) + title_h)
}

# Crop the white border of a saved PNG (keeps `pad` pixels); silent when no suitable package is installed.
perf_trim_png <- function(file, pad = 30) {
  tryCatch({
    if (requireNamespace("magick", quietly = TRUE)) {
      img <- magick::image_trim(magick::image_read(file), fuzz = 2)
      img <- magick::image_border(img, "white", paste0(pad, "x", pad))
      magick::image_write(img, file, format = "png")
    } else if (requireNamespace("png", quietly = TRUE)) {
      m <- png::readPNG(file)
      nonwhite <- (m[, , 1] < 0.99) | (m[, , 2] < 0.99) | (m[, , 3] < 0.99)
      rr <- which(rowSums(nonwhite) > 0); cc <- which(colSums(nonwhite) > 0)
      if (length(rr) && length(cc)) {
        r1 <- max(1, min(rr) - pad); r2 <- min(dim(m)[1], max(rr) + pad)
        c1 <- max(1, min(cc) - pad); c2 <- min(dim(m)[2], max(cc) + pad)
        png::writePNG(m[r1:r2, c1:c2, , drop = FALSE], file)
      }
    }
  }, error = function(e) NULL)
  invisible(file)
}

lqas_perf_stack_level <- function(selection) {
  has <- function(x) !is.null(x) && length(x) > 0 && !all(is.na(x) | x == "")
  if (has(selection$province)) "district" else if (has(selection$country)) "province" else "country"
}

# one line per unit (and month) and band: n results, share p (%) of the results of the unit; a district counts once per month and band
lqas_perf_stack_data <- function(df, level = "country", by_month = FALSE) {
  d <- df
  d$unit <- trimws(as.character(d[[level]]))
  d$month <- lubridate::floor_date(as.Date(d$round_start_date), "month")
  d$performance <- as.character(d$performance)
  d <- d[!is.na(d$unit) & d$unit != "" & !is.na(d$month) & d$performance %in% LQAS_PERF_BANDS, , drop = FALSE]
  keys <- c("unit", intersect(c("country_key", "province_key", "district_key"), names(d)), "month", "performance")
  d <- dplyr::distinct(d[, keys, drop = FALSE])
  grp <- if (by_month) c("unit", "month") else "unit"
  cnt <- dplyr::count(d, dplyr::across(dplyr::all_of(c(grp, "performance"))), name = "n")
  tot <- dplyr::summarise(dplyr::group_by(cnt, dplyr::across(dplyr::all_of(grp))), total = sum(n), .groups = "drop")
  cnt <- dplyr::left_join(cnt, tot, by = grp)
  cnt$p <- 100 * cnt$n / cnt$total
  cnt
}

lqas_perf_stack_level_used <- function(df, selection) {
  level <- lqas_perf_stack_level(selection)
  if (level != "country" && (!level %in% names(df) || !any(!is.na(df[[level]]) & nzchar(trimws(as.character(df[[level]])))))) level <- "country"
  level
}

lqas_perf_stack_height <- function(df, selection = NULL, by_month = FALSE, vertical = TRUE, max_rows = 60) {
  if (is.null(df) || nrow(df) == 0) return(5)
  level <- lqas_perf_stack_level_used(df, selection)
  d <- lqas_perf_stack_data(df, level, FALSE)
  n <- min(max_rows, dplyr::n_distinct(d$unit))
  if (!vertical) return(max(4.5, 0.34 * n + 2.6))
  if (!by_month) return(if (n > 8) 6.8 else 6.0)
  nm <- dplyr::n_distinct(lubridate::floor_date(as.Date(df$round_start_date), "month"))
  ncol_f <- if (nm <= 2) nm else if (nm <= 6) 2 else 3
  3.6 * ceiling(nm / max(1, ncol_f)) + 1.8
}

lqas_perf_stack_gg <- function(df, selection = NULL, by_month = FALSE, period_text = "", max_rows = 60, vertical = TRUE) {
  empty <- function(msg) ggplot2::ggplot() + ggplot2::annotate("text", x = 0.5, y = 0.5, label = msg, size = tsz(5)) + ggplot2::theme_void()
  if (is.null(df) || nrow(df) == 0) return(empty("No data for this selection"))
  C <- list(navy = "#14454F", text = "#22313A", muted = "#66737A")
  level <- lqas_perf_stack_level_used(df, selection)
  nice <- function(x) {
    x <- stringr::str_to_title(tolower(as.character(x)))
    x <- gsub("\\bOf\\b", "of", x); x <- gsub("\\bThe\\b", "the", x); x <- gsub("\\bAnd\\b", "and", x)
    if (level == "country") short_country(x) else x
  }
  tot <- lqas_perf_stack_data(df, level, FALSE)
  if (nrow(tot) == 0) return(empty("No LQAS results for this selection"))
  ord <- dplyr::summarise(dplyr::group_by(tot, unit), high = sum(p[performance == "high"]), n = max(total), .groups = "drop")
  ord <- ord[order(-ord$high, -ord$n, ord$unit), , drop = FALSE]
  truncated <- nrow(ord) > max_rows
  ord <- utils::head(ord, max_rows)
  ord$pos <- if (vertical) seq_len(nrow(ord)) else rev(seq_len(nrow(ord)))      # vertical: best on the left; horizontal: best on top
  few <- nrow(ord) <= 8
  ord$lab <- if (vertical && few) stringr::str_wrap(nice(ord$unit), 12) else nice(ord$unit)
  dat <- if (by_month) lqas_perf_stack_data(df, level, TRUE) else tot
  dat <- dat[dat$unit %in% ord$unit, , drop = FALSE]
  dat$pos <- ord$pos[match(dat$unit, ord$unit)]
  dat$performance <- factor(dat$performance, levels = LQAS_PERF_BANDS)
  grp <- if (by_month) c("unit", "month") else "unit"
  dat <- dat[do.call(order, c(lapply(grp, function(g) dat[[g]]), list(dat$performance))), , drop = FALSE]
  dat <- dplyr::ungroup(dplyr::mutate(dplyr::group_by(dat, dplyr::across(dplyr::all_of(grp))), x1 = cumsum(p), x0 = x1 - p))
  dat$lab <- ifelse(dat$p >= if (by_month) 28 else 9, sprintf("%.0f", dat$p), "")
  nmonths <- 1
  if (by_month) {
    mm <- sort(unique(dat$month)); nmonths <- length(mm)
    dat$month_lab <- factor(format(dat$month, "%b %Y"), levels = format(mm, "%b %Y"))
  }
  scope_txt <- if (level == "province") paste(nice(selection$country), collapse = ", ")
               else if (level == "district") paste(nice(selection$province), collapse = ", ")
               else "all countries of the analysis"
  thr_lab <- if (by_month) "80%" else "80% threshold"
  pct <- function(x) paste0(x, "%")
  p <- ggplot2::ggplot(dat) +
    ggplot2::scale_fill_manual(values = LQAS_PERF_COLS, breaks = LQAS_PERF_BANDS, drop = FALSE, name = "LQAS result") +
    ggplot2::scale_colour_manual(values = c("high" = "white", "moderate" = C$text, "poor" = "white", "very poor" = "white"), guide = "none")
  if (vertical) {
    p <- p +
      ggplot2::geom_rect(ggplot2::aes(xmin = pos - 0.4, xmax = pos + 0.4, ymin = x0, ymax = x1, fill = performance), colour = NA) +
      ggplot2::geom_hline(yintercept = 80, linetype = "dashed", colour = C$navy, linewidth = 0.6) +
      ggplot2::geom_text(ggplot2::aes(x = pos, y = (x0 + x1) / 2, label = lab, colour = performance), size = tsz(3), fontface = "bold", show.legend = FALSE) +
      ggplot2::scale_x_continuous(breaks = ord$pos, labels = ord$lab, expand = ggplot2::expansion(add = if (!few) c(1.6, 0.6) else 0.6)) +
      ggplot2::scale_y_continuous(limits = c(0, 100), breaks = c(0, 20, 40, 60, 80, 100), labels = pct, expand = c(0.01, 0))
  } else {
    p <- p +
      ggplot2::geom_rect(ggplot2::aes(xmin = x0, xmax = x1, ymin = pos - 0.38, ymax = pos + 0.38, fill = performance), colour = NA) +
      ggplot2::geom_vline(xintercept = 80, linetype = "dashed", colour = C$navy, linewidth = 0.6) +
      ggplot2::geom_text(ggplot2::aes(x = (x0 + x1) / 2, y = pos, label = lab, colour = performance), size = tsz(3), fontface = "bold", show.legend = FALSE) +
      ggplot2::annotate("text", x = 80, y = max(ord$pos) + 1.05, label = thr_lab, size = tsz(3), fontface = "bold", colour = C$navy) +
      ggplot2::scale_y_continuous(breaks = ord$pos, labels = ord$lab, expand = ggplot2::expansion(add = c(0.6, 1.6))) +
      ggplot2::scale_x_continuous(limits = c(0, 100), breaks = if (by_month) c(0, 80) else c(0, 20, 40, 60, 80, 100), labels = pct, expand = c(0.005, 0))
  }
  slant <- vertical && !few
  p <- p +
    ggplot2::labs(
      title = if (isTRUE(get0("SLM_COMPACT", ifnotfound = FALSE))) paste0("LQAS performance by ", level) else paste0("LQAS performance by ", level, ": share of district results in each performance band"),
      subtitle = paste0(scope_txt, if (nzchar(period_text)) paste0("  |  ", period_text) else "",
                        "  |  dashed line = 80% of results rated high"),
      x = NULL, y = NULL,
      caption = paste0(if (truncated) paste0("Only the first ", max_rows, " ", level, "s are shown. ") else "",
                       "A district counts once per month. Source: PEP SIA Repository | © WHO AFRO GIS CENTRE | Production Date: ", Sys.Date())) +
    ggplot2::theme_minimal(base_size = tsz(11)) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.title = ggplot2::element_text(face = "bold", colour = C$navy, size = tsz(14), hjust = 0),
      plot.subtitle = ggplot2::element_text(colour = C$muted, size = tsz(9.5), hjust = 0),
      plot.caption = ggplot2::element_text(colour = C$muted, size = tsz(8.5), hjust = 0),
      plot.title.position = "plot", plot.caption.position = "plot",
      axis.text.y = ggplot2::element_text(colour = C$text, size = tsz(if (vertical) 9.5 else 10)),
      axis.text.x = ggplot2::element_text(colour = C$text, size = tsz(if (vertical) 10 else 9.5),
                                          angle = if (slant) 45 else 0, hjust = if (slant) 1 else 0.5, vjust = if (slant) 1 else 1),
      panel.grid = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold", colour = C$navy, size = tsz(10.5)),
      legend.position = "top", legend.justification = "left",
      legend.title = ggplot2::element_text(face = "bold", size = tsz(10)),
      legend.text = ggplot2::element_text(size = tsz(10)),
      plot.margin = ggplot2::margin(8, 12, 6, 8))
  if (by_month) {
    p <- if (vertical) {
      ncol_f <- if (nmonths <= 2) nmonths else if (nmonths <= 6) 2 else 3
      p + ggplot2::facet_wrap(~ month_lab, ncol = max(1, ncol_f))
    } else {
      p + ggplot2::facet_grid(. ~ month_lab)
    }
  }
  p
}


# ============================================================
# Stacked bars over time: one bar per month with data (round), share of district results in each band.
# level = "country": one panel per country; level = "province": one panel per selected province (drill down).
# `df` is the `filtered_data` of district_lqas_performance().
# ============================================================
lqas_perf_timeline_units <- function(df, level = "country", provinces = NULL) {
  if (is.null(df) || nrow(df) == 0) return(df)
  if (identical(level, "province")) {
    if (!"province" %in% names(df) || is.null(provinces) || length(provinces) == 0) return(df[0, , drop = FALSE])
    df <- df[trimws(as.character(df$province)) %in% trimws(as.character(provinces)), , drop = FALSE]
    if (nrow(df) == 0) return(df)
    df$tl_unit <- if (dplyr::n_distinct(df$country) > 1) {
      paste0(trimws(as.character(df$province)), " (", trimws(as.character(df$country)), ")")
    } else {
      trimws(as.character(df$province))
    }
  } else {
    df$tl_unit <- trimws(as.character(df$country))
  }
  df
}

lqas_perf_timeline_height <- function(df, level = "country", provinces = NULL, max_panels = 12) {
  # 16:9 picture (the download is 14 inches wide, so 7.875 inches high); several panels get 3.3 inches each when that is taller
  base <- 14 * 9 / 16
  d <- lqas_perf_timeline_units(df, level, provinces)
  if (is.null(d) || nrow(d) == 0) return(base)
  n <- min(max_panels, dplyr::n_distinct(d$tl_unit))
  max(base, 3.3 * n + 1.9)
}

lqas_perf_timeline_gg <- function(df, level = "country", provinces = NULL, period_text = "", max_panels = 12) {
  empty <- function(msg) ggplot2::ggplot() + ggplot2::annotate("text", x = 0.5, y = 0.5, label = msg, size = tsz(5)) + ggplot2::theme_void()
  if (is.null(df) || nrow(df) == 0) return(empty("No data for this selection"))
  if (identical(level, "province") && (is.null(provinces) || length(provinces) == 0)) return(empty("Select one or more provinces above"))
  C <- list(navy = "#14454F", text = "#22313A", muted = "#66737A")
  nice <- function(x) {
    x <- stringr::str_to_title(tolower(as.character(x)))
    x <- gsub("\\bOf\\b", "of", x); x <- gsub("\\bThe\\b", "the", x); x <- gsub("\\bAnd\\b", "and", x)
    if (identical(level, "country")) short_country(x) else x
  }
  d <- lqas_perf_timeline_units(df, level, provinces)
  if (is.null(d) || nrow(d) == 0) return(empty("No LQAS results for this selection"))
  dat <- lqas_perf_stack_data(d, "tl_unit", by_month = TRUE)
  if (nrow(dat) == 0) return(empty("No LQAS results for this selection"))
  units <- sort(unique(dat$unit))
  truncated <- length(units) > max_panels
  units <- utils::head(units, max_panels)
  dat <- dat[dat$unit %in% units, , drop = FALSE]
  dat$unit <- factor(nice(dat$unit), levels = unique(nice(units)))
  mm <- sort(unique(dat$month))
  nm <- length(mm)
  dat$month_lab <- factor(format(dat$month, "%b %Y"), levels = format(mm, "%b %Y"))
  dat$performance <- factor(dat$performance, levels = LQAS_PERF_BANDS)
  dat$lab <- ifelse(dat$p >= 9 & (nm <= 14 | dat$performance == "high"), sprintf("%.0f", dat$p), "")
  # label position: middle of the segment, moved just clear of the 80% line when it would sit on it
  dat <- dat[order(dat$unit, dat$month_lab, dat$performance), , drop = FALSE]
  dat <- dplyr::ungroup(dplyr::mutate(dplyr::group_by(dat, unit, month_lab), y1 = cumsum(p), y0 = y1 - p))
  mid <- (dat$y0 + dat$y1) / 2
  shifted <- ifelse(mid >= 80, 84.2, 75.8)
  dat$ylab <- ifelse(abs(mid - 80) < 4, pmin(pmax(shifted, dat$y0 + 2), dat$y1 - 2), mid)
  tops <- dplyr::distinct(dat[, c("unit", "month_lab", "total")])
  pct <- function(x) paste0(x, "%")
  multi <- nlevels(dat$unit) > 1
  scope_txt <- if (identical(level, "province")) paste(nice(provinces), collapse = ", ")
               else paste(levels(dat$unit), collapse = ", ")
  slant <- nm > 8
  p <- ggplot2::ggplot(dat, ggplot2::aes(x = month_lab, y = p, fill = performance)) +
    ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE), width = 0.82, colour = NA) +
    ggplot2::geom_hline(yintercept = 80, linetype = "dashed", colour = C$navy, linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(y = ylab, label = lab, colour = performance),
                       size = tsz(2.8), fontface = "bold", show.legend = FALSE) +
    ggplot2::geom_text(data = tops, ggplot2::aes(x = month_lab, y = 101, label = total), inherit.aes = FALSE,
                       vjust = 0, size = tsz(2.6), colour = C$muted) +
    ggplot2::scale_fill_manual(values = LQAS_PERF_COLS, breaks = LQAS_PERF_BANDS, drop = FALSE, name = "LQAS result") +
    ggplot2::scale_colour_manual(values = c("high" = "white", "moderate" = C$text, "poor" = "white", "very poor" = "white"), guide = "none") +
    ggplot2::scale_y_continuous(breaks = c(0, 20, 40, 60, 80, 100), labels = pct, expand = c(0.01, 0)) +
    ggplot2::coord_cartesian(ylim = c(0, 108)) +
    ggplot2::labs(
      title = if (isTRUE(get0("SLM_COMPACT", ifnotfound = FALSE))) "LQAS performance by month" else "LQAS performance by month: share of district results in each performance band",
      subtitle = paste0(scope_txt, if (nzchar(period_text)) paste0("  |  ", period_text) else "",
                        "  |  dashed line = 80% of results rated high"),
      x = NULL, y = NULL,
      caption = paste0(if (truncated) paste0("Only the first ", max_panels, " panels are shown. ") else "",
                       "One bar per month with data; the grey figure above a bar is the number of district results; a district counts once per month.\n",
                       "Source: PEP SIA Repository | \u00a9 WHO AFRO GIS CENTRE | Production Date: ", Sys.Date())) +
    ggplot2::theme_minimal(base_size = tsz(11)) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.title = ggplot2::element_text(face = "bold", colour = C$navy, size = tsz(14), hjust = 0),
      plot.subtitle = ggplot2::element_text(colour = C$muted, size = tsz(9.5), hjust = 0),
      plot.caption = ggplot2::element_text(colour = C$muted, size = tsz(8.5), hjust = 0),
      plot.title.position = "plot", plot.caption.position = "plot",
      axis.text.y = ggplot2::element_text(colour = C$text, size = tsz(9.5)),
      axis.text.x = ggplot2::element_text(colour = C$text, size = tsz(9),
                                          angle = if (slant) 45 else 0, hjust = if (slant) 1 else 0.5, vjust = 1),
      panel.grid = ggplot2::element_blank(),
      panel.spacing.y = grid::unit(1.2, "lines"),
      strip.text = ggplot2::element_text(face = "bold", colour = C$navy, size = tsz(10.5), hjust = 0),
      legend.position = "top", legend.justification = "left",
      legend.title = ggplot2::element_text(face = "bold", size = tsz(10)),
      legend.text = ggplot2::element_text(size = tsz(10)),
      plot.margin = ggplot2::margin(8, 12, 6, 8))
  if (multi) p <- p + ggplot2::facet_wrap(~ unit, ncol = 1, scales = "free_x")
  p
}


# ============================================================
# Interactive district map (tab "Interactive Map" of the District Performance page)
# One large map with month buttons and a play button, hover details per district (name, result, sample and
# vaccinated numbers, result of every month), a country zoom, and a counts bar that follows the month.
# Built from `res$iv`, the matched geometry + results that district_lqas_performance() already computed, so the map
# always agrees with the static maps. Needs plotly (already used by the app); the colours are LQAS_PERF_COLS.
# ============================================================

perf_im_hex <- function(x) {
  m <- grDevices::col2rgb(x)
  grDevices::rgb(m[1, ], m[2, ], m[3, ], maxColorValue = 255)
}

# polygons as x/y vectors for a plotly "scatter" trace (rings separated by NA): plain SVG, no map tiles, no web
# request, no WebGL. Coordinates are in thousandths of a degree, rounded to whole numbers (about 100 m): plotly writes
# a decimal number with 17 digits, an integer with 5, which cuts the size of the figure to a third. The axes are hidden,
# so the unit does not show anywhere.
PERF_IM_GEO <- new.env(parent = emptyenv())   # simplified district outlines, kept for the R session

perf_im_xy <- function(g) {
  one <- function(geom) {
    co <- sf::st_coordinates(geom)
    if (!length(co)) return(list(x = numeric(0), y = numeric(0)))
    k <- ncol(co)
    # ring id = every column after X, Y except the last-but-one grouping levels: use all index columns together
    idx <- if (k > 2) do.call(paste, c(as.data.frame(co[, 3:k, drop = FALSE]), sep = "_")) else rep("1", nrow(co))
    ring <- match(idx, unique(idx))
    pieces <- split(seq_len(nrow(co)), ring)
    x <- numeric(0); y <- numeric(0)
    for (ix in pieces) { x <- c(x, round(co[ix, 1] * 1000), NA); y <- c(y, round(co[ix, 2] * 1000), NA) }
    list(x = x, y = y)
  }
  lapply(sf::st_geometry(g), one)
}

# outline of polygons as one path with NA between the pieces (for a "lines" trace)
perf_im_lines <- function(g) {
  xy <- perf_im_xy(sf::st_boundary(sf::st_geometry(g)))
  list(x = unlist(lapply(xy, `[[`, "x")), y = unlist(lapply(xy, `[[`, "y")))
}

# SVG path text of one x / y set (rings separated by NA): first point absolute, the others as small steps from the one before
# (about half the size of absolute numbers). y is turned over because SVG counts downwards.
perf_im_path <- function(x, y) {
  n <- length(x)
  if (!n) return("")
  brk <- is.na(x)
  first <- c(TRUE, brk[-n]) & !brk
  last <- c(brk[-1], TRUE) & !brk
  keep <- !brk
  xi <- as.integer(round(x[keep])); yi <- -as.integer(round(y[keep]))
  fi <- first[keep]; la <- last[keep]
  dx <- c(0L, diff(xi)); dy <- c(0L, diff(yi))
  tok <- ifelse(fi, paste0("M", xi, ",", yi, "l"), paste0(dx, ",", dy, " "))
  tok <- ifelse(la, paste0(tok, "z"), tok)
  paste(tok, collapse = "")
}
perf_im_path_geo <- function(g) {
  xy <- perf_im_xy(g)
  vapply(xy, function(e) perf_im_path(e$x, e$y), character(1))
}

perf_im_hover <- function(d_month, hist_txt, labels_cols) {
  # d_month: rows of ONE district in one month (latest round last)
  d_month <- d_month[order(d_month$date), , drop = FALSE]
  last <- d_month[nrow(d_month), , drop = FALSE]
  smp <- sum(d_month$sampled, na.rm = TRUE); vac <- sum(d_month$vaccinated, na.rm = TRUE)
  pct <- if (smp > 0) paste0(round(100 * vac / smp), "%") else "n/a"
  perf <- as.character(last$performance)
  head <- paste0("<b>", last$ADM2_NAME, "</b><br><span style='color:#6B7A82'>", last$ADM1_NAME, ", ", last$ADM0_NAME, "</span>")
  res_line <- paste0("<br><span style='color:", labels_cols[[perf]], "'>\u25A0</span> <b>", toupper(substr(perf, 1, 1)), substr(perf, 2, nchar(perf)),
                     "</b> in ", format(last$month, "%b %Y"))
  nres <- nrow(d_month)
  mixed <- if (nres > 1) paste0("<br><span style='color:#6B7A82'>", nres, " results this month: ",
                                paste(names(table(d_month$performance)), table(d_month$performance), sep = " x", collapse = ", "), "</span>") else ""
  num <- paste0("<br>Sampled ", format(smp, big.mark = ","), "  |  Vaccinated ", format(vac, big.mark = ","), " (", pct, ")")
  camp <- paste0(c(if (!is.na(last$vaccine) && nzchar(last$vaccine)) last$vaccine, if (!is.na(last$round) && nzchar(as.character(last$round))) as.character(last$round)), collapse = " | ")
  camp <- if (nzchar(camp)) paste0("<br><span style='color:#6B7A82'>", camp, "</span>") else ""
  hist <- if (!is.null(hist_txt) && !is.na(hist_txt)) paste0("<br><br><i>Result by month (last 12)</i><br>", hist_txt) else ""
  paste0(head, res_line, mixed, num, camp, hist)
}

# x / y axis ranges that fit a bounding box (a little air around it)
perf_im_range <- function(bb, pad = 0.03) {
  dx <- (bb[["xmax"]] - bb[["xmin"]]) * pad; dy <- (bb[["ymax"]] - bb[["ymin"]]) * pad
  list(x = 1000 * c(bb[["xmin"]] - dx, bb[["xmax"]] + dx), y = 1000 * c(bb[["ymin"]] - dy, bb[["ymax"]] + dy))
}

# The map only depends on the filters and on the data, so the analysis result (and what is prepared from it) is kept in memory for the next visitor.
PERF_IM_RES <- new.env(parent = emptyenv())
PERF_IM_RES_ORDER <- character(0)
perf_im_res_cached <- function(key, compute, keep = 6L) {
  r <- PERF_IM_RES[[key]]
  if (!is.null(r)) return(r)
  r <- compute()
  if (!is.null(r)) {
    r$.im_cache <- new.env(parent = emptyenv())
    assign(key, r, envir = PERF_IM_RES)
    PERF_IM_RES_ORDER <<- c(setdiff(PERF_IM_RES_ORDER, key), key)
    while (length(PERF_IM_RES_ORDER) > keep) { rm(list = PERF_IM_RES_ORDER[1], envir = PERF_IM_RES); PERF_IM_RES_ORDER <<- PERF_IM_RES_ORDER[-1] }
  }
  r
}

perf_im_prepare <- function(res) {
  if (!is.null(res$.im_cache) && !is.null(res$.im_cache$p)) return(res$.im_cache$p)
  p <- perf_im_prepare_run(res)
  if (!is.null(p) && !is.null(res$.im_cache)) res$.im_cache$p <- p
  p
}

perf_im_prepare_run <- function(res) {
  iv <- res$iv
  old_s2 <- sf::sf_use_s2(FALSE)          # planar geometry is much faster here and exact enough for drawing
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  if (is.null(iv) || is.null(iv$rows) || !nrow(iv$rows) || is.null(iv$shapes) || !nrow(iv$shapes)) return(NULL)
  bands <- LQAS_PERF_BANDS
  cols  <- stats::setNames(perf_im_hex(LQAS_PERF_COLS[bands]), bands)
  rows <- iv$rows
  rows <- rows[rows$performance %in% bands, , drop = FALSE]
  if (!nrow(rows)) return(NULL)
  months <- sort(unique(rows$month))
  shp <- iv$shapes
  shp <- shp[order(shp$.fid), , drop = FALSE]
  fid <- paste0("f", shp$.fid)

  # district outlines are simplified and converted only when they are first needed (the districts of the chosen period) and kept
  # for the whole R session (PERF_IM_GEO), so a second run, another period or another user does not repeat the work.
  g <- sf::st_geometry(shp)
  gkey <- paste(shp$ADM0_NAME, shp$ADM1_NAME, shp$ADM2_NAME, sep = "|")
  gkey <- paste0(gkey, "#", stats::ave(seq_along(gkey), gkey, FUN = seq_along), "#", length(g))
  xy_for <- function(ix) {
    have <- gkey[ix] %in% ls(PERF_IM_GEO, all.names = TRUE)
    need <- ix[!have]
    if (length(need)) {
      old <- sf::sf_use_s2(FALSE); on.exit(sf::sf_use_s2(old), add = TRUE)
      gg <- g[need]
      gg <- tryCatch(suppressWarnings(sf::st_simplify(gg, preserveTopology = TRUE, dTolerance = 0.006)), error = function(e) gg)
      pth <- perf_im_path_geo(sf::st_make_valid(gg))
      for (k in seq_along(need)) assign(gkey[need[k]], pth[[k]], envir = PERF_IM_GEO)
    }
    unlist(mget(gkey[ix], envir = PERF_IM_GEO), use.names = FALSE)
  }

  cg  <- sf::st_geometry(iv$countries)
  cg  <- tryCatch(suppressWarnings(sf::st_simplify(cg, preserveTopology = TRUE, dTolerance = 0.01)), error = function(e) cg)
  cg  <- sf::st_make_valid(cg)
  cty_path <- paste(perf_im_path_geo(cg), collapse = "")
  ctx_path <- function(layer) {
    if (is.null(layer) || !nrow(layer)) return("")
    gg <- sf::st_geometry(layer)
    gg <- tryCatch(suppressWarnings(sf::st_simplify(gg, preserveTopology = TRUE, dTolerance = 0.02)), error = function(e) gg)
    paste(perf_im_path_geo(sf::st_make_valid(gg)), collapse = "")
  }
  oth_path <- ctx_path(iv$others); wsh_path <- ctx_path(iv$disputed)
  # Ethiopia is drawn by woreda: its country outline gets a soft shadow and a faint tint underneath
  eth_path <- tryCatch(ctx_path(iv$countries[toupper(as.character(iv$countries$ADM0_NAME)) == "ETHIOPIA", , drop = FALSE]), error = function(e) "")

  # one row per district and month in the hover; result of every month as a short history
  rows$key <- paste(rows$.fid, format(rows$month))
  rows <- rows[order(rows$date), , drop = FALSE]
  last_by_month <- rows[!duplicated(rows$key, fromLast = TRUE), , drop = FALSE]
  last_by_month <- last_by_month[order(last_by_month$month), , drop = FALSE]
  hist_rows <- split(last_by_month[, c("month", "performance")], last_by_month$.fid)
  # result of the 12 months up to the one shown, 6 per line
  hist_txt_for <- function(k, m) {
    h <- hist_rows[[k]]
    if (is.null(h)) return(NA_character_)
    h <- utils::tail(h[h$month <= m, , drop = FALSE], 12)
    if (nrow(h) < 2) return(NA_character_)
    v <- paste0(format(h$month, "%b %y"), ": ", h$performance)
    grp <- split(v, ceiling(seq_along(v) / 6))
    paste(vapply(grp, paste, character(1), collapse = "  |  "), collapse = "<br>")
  }

  # the colours and texts of a month are made when the month is first shown (a long period has many months)
  cache <- new.env(parent = emptyenv())
  month_data <- function(i) {
    key <- as.character(i)
    if (!is.null(cache[[key]])) return(cache[[key]])
    m <- months[i]
    d <- rows[rows$month == m, , drop = FALSE]
    fill <- rep("rgba(0,0,0,0)", nrow(shp)); line <- rep("rgba(0,0,0,0)", nrow(shp))
    tx <- rep("", nrow(shp)); hi <- rep("skip", nrow(shp))
    if (nrow(d)) {
      sp <- split(d, d$.fid)
      for (k in names(sp)) {
        j <- match(as.integer(k), shp$.fid)
        if (is.na(j)) next
        dd <- sp[[k]]; dd <- dd[order(dd$date), , drop = FALSE]
        fill[j] <- cols[[as.character(dd$performance[nrow(dd)])]]; line[j] <- "#FFFFFF"; hi[j] <- "text"
        tx[j] <- perf_im_hover(dd, hist_txt_for(k, m), cols)
      }
    }
    cnt <- dplyr::count(dplyr::distinct(d[, c("ADM0_NAME", "ADM1_NAME", "ADM2_NAME", "performance")]), performance, name = "n")
    n_by <- stats::setNames(rep(0L, length(bands)), bands)
    n_by[as.character(cnt$performance)] <- as.integer(cnt$n)
    out <- list(fill = fill, line = line, text = tx, hover = hi, counts = n_by, month = m)
    cache[[key]] <- out
    out
  }

  # the box of a country is only worked out when the country is chosen in the zoom list (doing it for every country at the start took about 0.6 s)
  cty_ix <- split(seq_len(nrow(shp)), shp$ADM0_NAME)
  cb_cache <- new.env(parent = emptyenv())
  cb <- function(z) {
    if (is.null(z) || !(z %in% names(cty_ix))) return(NULL)
    if (is.null(cb_cache[[z]])) { b <- sf::st_bbox(g[cty_ix[[z]]]); cb_cache[[z]] <- c(b[["xmin"]], b[["ymin"]], b[["xmax"]], b[["ymax"]]) }
    cb_cache[[z]]
  }
  list(
    bands = bands, cols = cols, months = months, labels = format(months, "%b %Y"),
    xy = xy_for, cty_path = cty_path, oth_path = oth_path, wsh_path = wsh_path, eth_path = eth_path, month_data = month_data,
    view = iv$view, country_bb = cb, countries = sort(names(cty_ix)),
    fids = shp$.fid, fid_months = unique(rows[, c(".fid", "month")])
  )
}

# start-up warm-up: prepare the map of the last 12 months once, so the first visitor finds the outlines (and the loaded layers) ready
perf_im_warm <- function(res) {
  p <- perf_im_prepare(res)
  if (is.null(p)) return(invisible(NULL))
  m <- utils::tail(p$months, 12)
  f <- unique(p$fid_months$.fid[p$fid_months$month %in% m])
  idx <- sort(stats::na.omit(match(f, p$fids)))
  if (length(idx)) invisible(p$xy(idx))
  invisible(p$month_data(length(p$months)))   # the hover texts of the month that opens first
  invisible(NULL)
}

# ---- all months of a period on one picture (for slides): small maps, one per month ----
# number of columns that gives the biggest maps on a 16:9 page for a map of the given width / height
perf_im_grid_ncol <- function(n, asp, W = 13.3, H = 6.2) {
  best <- 1L; best_area <- -1
  for (nc in seq_len(n)) {
    nr <- ceiling(n / nc)
    w <- min(W / nc, (H / nr) * asp)
    if (w * w > best_area) { best_area <- w * w; best <- nc }
  }
  as.integer(best)
}

perf_im_grid_plot <- function(res, months_sel, max_months = 24L) {
  iv <- res$iv
  if (is.null(iv)) stop("No district results to map.")
  old_s2 <- sf::sf_use_s2(FALSE)
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  bands <- LQAS_PERF_BANDS
  rows <- iv$rows
  rows <- rows[rows$performance %in% bands & rows$month %in% months_sel, , drop = FALSE]
  if (!nrow(rows)) stop("No district results in this period.")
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

  lab <- vapply(months, function(m) {
    d <- last[last$month == m, , drop = FALSE]
    paste0(format(m, "%b %Y"), "\n", nrow(d), " districts, ", round(100 * mean(d$performance == "high")), "% high")
  }, character(1))
  pd <- sf::st_sf(
    month_lab = factor(lab[match(last$month, months)], levels = lab),
    performance = factor(last$performance, levels = bands),
    geometry = g[match(last$.fid, shp$.fid)]
  )

  # same frame as the single map: every country of the block is inside it (islands too), whatever the period
  bb <- if (!is.null(iv$view)) iv$view else sf::st_bbox(pd)
  xl <- c(bb[["xmin"]], bb[["xmax"]]); yl <- c(bb[["ymin"]], bb[["ymax"]])
  asp <- diff(xl) / diff(yl)
  nc <- perf_im_grid_ncol(n, min(asp, 1))   # wide frames (islands in the view) must not push the layout to 4 narrow columns: 12 months = 6 x 2 on the 16:9 picture

  cols <- stats::setNames(perf_im_hex(LQAS_PERF_COLS[bands]), bands)
  ui <- LQAS_MAP_UI
  blk <- if (!is.null(iv$block)) paste0(iv$block, " block") else "All countries"
  per <- if (n > 1) paste0(format(min(months), "%b %Y"), " to ", format(max(months), "%b %Y")) else format(months, "%b %Y")
  strip_sz <- if (n > 12) 8.5 else if (nc >= 6) 9.5 else if (n > 6) 10 else 11.5

  # Ethiopia is drawn by woreda (admin 3), every other country by district: a soft shadow under the country and a small zoomed copy (inset) show it
  shadow_layers <- list(); post_layers <- list()
  eth_style <- tolower(Sys.getenv("PERF_ETH_STYLE", "both"))      # none | shadow | inset | both
  is_eth_row <- toupper(as.character(shp$ADM0_NAME[match(last$.fid, shp$.fid)])) == "ETHIOPIA"
  eth_cty <- cty[toupper(as.character(cty$ADM0_NAME)) == "ETHIOPIA", ]
  if (nrow(eth_cty) == 1 && any(is_eth_row) && eth_style != "none") {
    crs0 <- sf::st_crs(cty); eg <- sf::st_geometry(eth_cty)
    if (eth_style %in% c("shadow", "both")) {
      for (k in 1:3) {
        sh <- sf::st_set_crs(eg + c(0.006 * k * diff(xl), -0.006 * k * diff(yl)), crs0)
        shadow_layers <- c(shadow_layers, list(ggplot2::geom_sf(data = sf::st_sf(geometry = sh), fill = "#000000", alpha = 0.10, colour = NA, inherit.aes = FALSE)))
      }
      shadow_layers <- c(shadow_layers, list(ggplot2::geom_sf(data = eth_cty, fill = "#E4E9ED", colour = NA, inherit.aes = FALSE)))
      post_layers <- c(post_layers, list(ggplot2::geom_sf(data = eth_cty, fill = NA, colour = ui$outline, linewidth = 0.45, inherit.aes = FALSE)))
    }
    if (eth_style %in% c("inset", "both")) {
      # a small zoomed copy of Ethiopia by woreda in the empty ocean at the bottom left of the frame, only in the months that have Ethiopian results
      m_eth <- unique(as.character(pd$month_lab[is_eth_row]))
      if (length(m_eth)) {
        k <- 1.5; pad <- 0.02 * diff(xl); e0 <- sf::st_bbox(eg)
        fw <- (e0[["xmax"]] - e0[["xmin"]]) * k + 2 * pad; fh <- (e0[["ymax"]] - e0[["ymin"]]) * k + 2 * pad
        cen <- c(mean(c(e0[["xmin"]], e0[["xmax"]])), mean(c(e0[["ymin"]], e0[["ymax"]])))
        tgt <- c(xl[1] + 0.01 * diff(xl) + fw / 2, yl[1] + 0.01 * diff(yl) + fh / 2)
        tf <- function(g) sf::st_set_crs((g - cen) * k + tgt, crs0)
        eb <- sf::st_bbox(tf(eg))
        per_month <- function(geom) sf::st_sf(month_lab = factor(rep(m_eth, each = length(geom)), levels = levels(pd$month_lab)), geometry = sf::st_set_crs(rep(geom, length(m_eth)), crs0))
        fr <- sf::st_as_sfc(sf::st_bbox(c(xmin = eb[["xmin"]] - pad, ymin = eb[["ymin"]] - pad, xmax = eb[["xmax"]] + pad, ymax = eb[["ymax"]] + pad), crs = crs0))
        con <- sf::st_sfc(sf::st_linestring(rbind(c(e0[["xmin"]] + 0.55 * (e0[["xmax"]] - e0[["xmin"]]), e0[["ymin"]] + 0.25 * (e0[["ymax"]] - e0[["ymin"]])), c(eb[["xmax"]] + pad, eb[["ymax"]] + pad))), crs = crs0)
        lab <- sf::st_sf(month_lab = factor(m_eth, levels = levels(pd$month_lab)),
                         geometry = sf::st_sfc(lapply(m_eth, function(z) sf::st_point(c(eb[["xmin"]] - pad, eb[["ymax"]] + pad * 1.4))), crs = crs0))
        pe <- pd[is_eth_row, , drop = FALSE]; sf::st_geometry(pe) <- tf(sf::st_geometry(pe))
        post_layers <- c(post_layers, list(
          ggplot2::geom_sf(data = per_month(con), colour = "#5A6B74", linewidth = 0.25, linetype = "dotted"),
          ggplot2::geom_sf(data = per_month(fr), fill = "#FFFFFF", colour = "#5A6B74", linewidth = 0.3),
          ggplot2::geom_sf(data = per_month(tf(eg)), fill = ui$land, colour = NA),
          ggplot2::geom_sf(data = pe, ggplot2::aes(fill = performance), colour = "#FFFFFF", linewidth = 0.06),
          ggplot2::geom_sf(data = per_month(tf(eg)), fill = NA, colour = ui$outline, linewidth = 0.3),
          ggplot2::geom_sf_text(data = lab, label = "ETH by woreda", size = 2.1, hjust = 0, vjust = 0, colour = ui$muted)))
      }
    }
  }

  extra <- list()
  if (!is.null(iv$others)) extra <- c(extra, list(ggplot2::geom_sf(data = iv$others, fill = ui$africa, colour = "#B9C2C8", linewidth = 0.2)[[1]]))
  if (!is.null(iv$disputed)) extra <- c(extra, list(ggplot2::geom_sf(data = iv$disputed, fill = "grey30", colour = "grey35", linewidth = 0.2)[[1]]))
  ggplot2::ggplot() +
    extra +
    ggplot2::geom_sf(data = cty, fill = ui$land, colour = "#FFFFFF", linewidth = 0.25) +
    shadow_layers +
    ggplot2::geom_sf(data = pd, ggplot2::aes(fill = performance), colour = "#FFFFFF", linewidth = 0.04) +
    ggplot2::geom_sf(data = cty, fill = NA, colour = ui$outline, linewidth = 0.2) +
    post_layers +
    ggplot2::scale_fill_manual(values = cols, breaks = bands, drop = FALSE, name = NULL,
                               labels = paste0(toupper(substr(bands, 1, 1)), substr(bands, 2, nchar(bands)))) +
    ggplot2::facet_wrap(~month_lab, ncol = nc) +
    ggplot2::coord_sf(xlim = xl, ylim = yl, expand = FALSE) +
    ggplot2::labs(title = "LQAS performance by district and month",
                  subtitle = paste0(blk, "  |  ", per),
                  caption = paste("Source: PEP SIA Repository |", blk, "| \u00A9 WHO AFRO GIS CENTRE | Production date:", Sys.Date())) +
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

PERF_IM_JS <- '
(function(){
function init(){
  if(!window.Shiny||!window.jQuery){setTimeout(init,40);return;}
  var NS=\'http://www.w3.org/2000/svg\';
  var S={svg:null,root:null,vb:null,vb0:null,els:[],f:[],text:[],title:\'\',legend:[],raf:0,pend:null,drag:null};
  function mk(n,a){var e=document.createElementNS(NS,n);for(var k in a){e.setAttribute(k,a[k]);}return e;}
  function arr(x){return x==null?[]:[].concat(x);}
  function num(x){return arr(x).map(Number);}
  function setVB(v){S.vb=v;S.svg.setAttribute(\'viewBox\',v.join(\' \'));ethShadow();}
  function ethShadow(){if(!S.eth||!S.svg||!S.vb)return;var r=S.svg.getBoundingClientRect();if(!r.width||!r.height)return;var u=Math.max(S.vb[2]/r.width,S.vb[3]/r.height);S.eth.style.filter=\'drop-shadow(\'+(2.5*u)+\'px \'+(3.5*u)+\'px \'+(3*u)+\'px rgba(0,0,0,.45))\';}
  function queue(v){S.pend=v;if(S.raf)return;S.raf=requestAnimationFrame(function(){S.raf=0;if(S.pend)setVB(S.pend);S.pend=null;});}
  function hide(){S.tip.style.display=\'none\';}
  function zoomAt(cx,cy,f){
    var s=S.svg,pt=s.createSVGPoint();pt.x=cx;pt.y=cy;
    var p=pt.matrixTransform(s.getScreenCTM().inverse());
    var v=(S.pend||S.vb).slice();
    var nw=v[2]*f;if(nw>S.vb0[2]*4||nw<S.vb0[2]/300)return;
    v[0]=p.x-(p.x-v[0])*f;v[1]=p.y-(p.y-v[1])*f;v[2]=nw;v[3]=v[3]*f;queue(v);
  }
  function save(){
    var root=S.root,r=root.getBoundingClientRect(),W=Math.round(r.width),H=Math.round(r.height);
    if(!W||!H)return;
    var c=S.svg.cloneNode(true);
    c.setAttribute(\'xmlns\',NS);c.setAttribute(\'width\',W);c.setAttribute(\'height\',H);c.removeAttribute(\'style\');
    var img=new Image();
    img.onload=function(){
      var k=2,cv=document.createElement(\'canvas\');cv.width=W*k;cv.height=H*k;
      var x=cv.getContext(\'2d\');x.fillStyle=\'#ffffff\';x.fillRect(0,0,cv.width,cv.height);
      x.drawImage(img,0,0,cv.width,cv.height);x.scale(k,k);
      x.fillStyle=\'#14303A\';x.font=\'bold 22px sans-serif\';x.fillText(S.title||\'\',14,30);
      x.font=\'13px sans-serif\';var px=14;
      S.legend.forEach(function(l){x.fillStyle=l[1];x.fillRect(px,42,11,11);x.fillStyle=\'#14303A\';x.fillText(l[0],px+16,52);px+=x.measureText(l[0]).width+36;});
      cv.toBlob(function(b){var a=document.createElement(\'a\');a.href=URL.createObjectURL(b);a.download=\'lqas_district_map.png\';document.body.appendChild(a);a.click();a.remove();},\'image/png\');
    };
    img.src=\'data:image/svg+xml;charset=utf-8,\'+encodeURIComponent(new XMLSerializer().serializeToString(c));
  }
  function build(){
    var root=document.getElementById(\'perf_im_map\');if(!root)return false;
    if(S.svg&&root.contains(S.svg))return true;
    root.innerHTML=\'\';S.root=root;
    var s=mk(\'svg\',{preserveAspectRatio:\'xMidYMid meet\'});
    s.style.width=\'100%\';s.style.height=\'100%\';s.style.display=\'block\';s.style.cursor=\'grab\';
    S.base=mk(\'path\',{fill:\'#F5F7F9\',stroke:\'#FFFFFF\',\'stroke-width\':\'0.8\',\'fill-rule\':\'evenodd\',\'vector-effect\':\'non-scaling-stroke\'});
    S.eth=mk(\'path\',{fill:\'#E4E9ED\',stroke:\'#5A6B74\',\'stroke-width\':\'0.9\',\'fill-rule\':\'evenodd\',\'vector-effect\':\'non-scaling-stroke\',\'pointer-events\':\'none\'});
    
    S.gD=mk(\'g\',{});
    S.out=mk(\'path\',{fill:\'none\',stroke:\'#5A6B74\',\'stroke-width\':\'0.9\',\'fill-rule\':\'evenodd\',\'vector-effect\':\'non-scaling-stroke\',\'pointer-events\':\'none\'});
    S.oth=mk(\'path\',{fill:\'#D6DCE1\',stroke:\'#B9C2C8\',\'stroke-width\':\'0.6\',\'fill-rule\':\'evenodd\',\'vector-effect\':\'non-scaling-stroke\',\'pointer-events\':\'none\'});
    S.ws=mk(\'path\',{fill:\'#4D4D4D\',stroke:\'#595959\',\'stroke-width\':\'0.6\',\'fill-rule\':\'evenodd\',\'vector-effect\':\'non-scaling-stroke\',\'pointer-events\':\'none\'});
    [S.base,S.oth,S.eth,S.gD,S.out,S.ws].forEach(function(e){s.appendChild(e);});
    S.base.setAttribute(\'pointer-events\',\'none\');
    root.appendChild(s);S.svg=s;
    S.tip=document.createElement(\'div\');S.tip.className=\'pim-tip\';root.appendChild(S.tip);
    var b=document.createElement(\'button\');b.type=\'button\';b.className=\'pim-save\';b.textContent=\'Save picture\';b.onclick=save;root.appendChild(b);
    s.addEventListener(\'mousemove\',function(e){
      if(S.drag){hide();return;}
      var i=e.target.getAttribute&&e.target.getAttribute(\'data-i\');
      if(i===null||i===undefined||!S.text[+i]){hide();return;}
      var t=S.tip;t.innerHTML=S.text[+i];t.style.display=\'block\';
      var r=root.getBoundingClientRect(),x=e.clientX-r.left+14,y=e.clientY-r.top+14,w=t.offsetWidth,h=t.offsetHeight;
      if(x+w>r.width)x=Math.max(0,e.clientX-r.left-w-14);
      if(y+h>r.height)y=Math.max(0,e.clientY-r.top-h-14);
      t.style.left=x+\'px\';t.style.top=y+\'px\';
    });
    s.addEventListener(\'mouseleave\',hide);
    s.addEventListener(\'wheel\',function(e){
      e.preventDefault();var dy=e.deltaY*(e.deltaMode===1?33:1);
      zoomAt(e.clientX,e.clientY,Math.exp(Math.max(-300,Math.min(300,dy))*0.0015));
    },{passive:false});
    s.addEventListener(\'mousedown\',function(e){if(e.button!==0)return;S.drag={x:e.clientX,y:e.clientY,vb:(S.pend||S.vb).slice()};s.style.cursor=\'grabbing\';e.preventDefault();});
    window.addEventListener(\'mouseup\',function(){if(S.drag){S.drag=null;if(S.svg)S.svg.style.cursor=\'grab\';}});
    window.addEventListener(\'mousemove\',function(e){
      if(!S.drag)return;
      var r=S.svg.getBoundingClientRect(),v=S.drag.vb.slice(),upp=Math.max(v[2]/r.width,v[3]/r.height);
      v[0]=S.drag.vb[0]-(e.clientX-S.drag.x)*upp;v[1]=S.drag.vb[1]-(e.clientY-S.drag.y)*upp;queue(v);
    });
    s.addEventListener(\'dblclick\',function(){if(S.vb0)queue(S.vb0.slice());});
    return true;
  }
  function paint(fill,text){
    var els=S.els,n=els.length;
    for(var i=0;i<n;i++){
      var f=fill[i]||\'\',e=els[i];
      if(S.f[i]===f)continue;
      S.f[i]=f;
      if(f){e.setAttribute(\'fill\',f);e.setAttribute(\'stroke\',\'#FFFFFF\');e.setAttribute(\'class\',\'pim-d on\');e.removeAttribute(\'pointer-events\');}
      else{e.setAttribute(\'fill\',\'none\');e.setAttribute(\'stroke\',\'none\');e.setAttribute(\'class\',\'pim-d off\');e.setAttribute(\'pointer-events\',\'none\');}
    }
    S.text=text;
  }
  Shiny.addCustomMessageHandler(\'pim_draw\',function(m){
    if(!build())return;
    var d=m.paths?String(m.paths).split(\'\\n\'):[],n=d.length;
    S.base.setAttribute(\'d\',m.base||\'\');S.out.setAttribute(\'d\',m.base||\'\');S.oth.setAttribute(\'d\',m.oth||\'\');S.ws.setAttribute(\'d\',m.ws||\'\');S.eth.setAttribute(\'d\',m.eth||\'\');
    var g=S.gD;while(g.firstChild)g.removeChild(g.firstChild);
    var fr=document.createDocumentFragment();S.els=[];S.f=[];
    for(var i=0;i<n;i++){
      var p=mk(\'path\',{d:d[i],\'data-i\':i,\'fill-rule\':\'evenodd\',\'stroke-width\':\'0.4\',\'vector-effect\':\'non-scaling-stroke\',\'fill\':\'none\',\'stroke\':\'none\'});
      S.els.push(p);fr.appendChild(p);
    }
    g.appendChild(fr);
    S.legend=arr(m.legend).map(function(l){return [l[0],l[1]];});
    S.title=m.title||\'\';
    paint(arr(m.fill),arr(m.text));
    S.vb0=num(m.vb);setVB(S.vb0.slice());hide();
  });
  Shiny.addCustomMessageHandler(\'pim_colors\',function(m){
    if(!S.svg)return;
    var f=arr(m.fill);if(f.length!==S.els.length)return;
    S.title=m.title||S.title;paint(f,arr(m.text));
  });
  Shiny.addCustomMessageHandler(\'pim_view\',function(m){
    if(!S.svg)return;
    S.vb0=num(m.vb);queue(S.vb0.slice());
  });
}
init();
})();
'

# styles of the Interactive Map (shared with the Scope Analysis Interactive Map, scope_interactive_map.R)
PERF_IM_CSS <- "
.pim-wrap { padding: 4px 2px 10px 2px; }
.pim-head { display:flex; flex-wrap:wrap; align-items:center; gap:10px 18px; margin: 2px 0 8px 0; }
.pim-title { font-size: 20px; font-weight: 700; color:#14303A; line-height:1.15; }
.pim-sub { color:#6B7A82; font-size: 13px; margin-top:1px; }
.pim-bar { display:flex; height: 30px; border-radius: 8px; overflow:hidden; margin: 6px 0 4px 0; background:#EEF1F4; }
.pim-bar div { display:flex; align-items:center; justify-content:center; font-weight:700; font-size:12.5px; min-width:2px; transition: flex .35s ease; }
.pim-legend { display:flex; flex-wrap:wrap; gap:4px 16px; font-size:12.5px; color:#14303A; margin-bottom:6px; }
.pim-legend span.dot { display:inline-block; width:10px; height:10px; border-radius:3px; margin-right:5px; vertical-align:-1px; }
.pim-controls { display:flex; flex-wrap:wrap; align-items:center; gap:6px 12px; margin: 8px 0 4px 0; }
.pim-controls .form-group { margin-bottom:0; }
.pim-chips .shiny-options-group { display:flex; flex-wrap:wrap; gap:6px; }
.pim-chips .radio-inline { margin:0 !important; padding:0 !important; }
.pim-chips .radio-inline input { position:absolute; opacity:0; width:0; height:0; }
.pim-chips .radio-inline span { display:inline-block; padding:5px 13px; border:1px solid #D5DCE1; border-radius:999px; background:#fff; color:#33454E; font-size:12.5px; cursor:pointer; transition: all .15s ease; }
.pim-chips .radio-inline span:hover { border-color:#14303A; }
.pim-chips .radio-inline:has(input:checked) span { background:#14303A; border-color:#14303A; color:#fff; font-weight:600; }
.pim-play { border-radius:999px !important; padding:5px 16px !important; font-weight:600; }
.pim-period .selectize-input, .pim-zoom .selectize-input { min-height: 30px; padding: 4px 8px; }
.pim-note { color:#8A979E; font-size:12px; margin-top:4px; }
.pim-map { position:relative; height:640px; width:100%; overflow:hidden; }
.pim-loading { padding:30px; color:#6B7A82; font-size:14px; }
.pim-tip { position:absolute; display:none; pointer-events:none; background:#fff; border:1px solid #D5DCE1; border-radius:6px; padding:7px 10px;
  font-size:12.5px; color:#14303A; box-shadow:0 2px 8px rgba(0,0,0,.12); z-index:5; line-height:1.35; white-space:nowrap; text-align:left; }
.pim-save { position:absolute; top:6px; right:6px; z-index:4; border:1px solid #D5DCE1; background:#fff; color:#33454E; border-radius:999px;
  padding:4px 12px; font-size:12px; cursor:pointer; }
.pim-save:hover { border-color:#14303A; }
path.pim-d.on:hover { stroke:#14303A; stroke-width:1.3; fill-opacity:.85; }
body.dark-mode .pim-title { color:#E8EEF2; }
body.dark-mode .pim-sub, body.dark-mode .pim-note, body.dark-mode .pim-loading { color:#9AA9B1; }
body.dark-mode .pim-legend { color:#DDE6EA; }
body.dark-mode .pim-bar { background:#1B2638; }
body.dark-mode .pim-chips .radio-inline span, body.dark-mode .pim-save { background:#101A2B; border-color:#2C3A4D; color:#C9D4DA; }
body.dark-mode .pim-chips .radio-inline:has(input:checked) span { background:#E8EEF2; border-color:#E8EEF2; color:#14303A; }
body.dark-mode .pim-chips .radio-inline span:hover, body.dark-mode .pim-save:hover { border-color:#E8EEF2; }
"

perf_im_ui <- function() {
  css <- PERF_IM_CSS
  shiny::tagList(
    shiny::tags$style(shiny::HTML(css)),
    shiny::tags$script(shiny::HTML(PERF_IM_JS)),
    shiny::div(class = "pim-wrap",
      shiny::div(class = "pim-controls",
        shiny::div(class = "pim-chips", shiny::radioButtons("perf_im_view", NULL, choices = c("One map" = "single", "All maps" = "grid"), inline = TRUE)),
        shiny::div(class = "pim-period", style = "min-width:170px;",
                   shiny::selectInput("perf_im_period", NULL, choices = c("Last 12 months" = "l12"), selected = "l12", width = "190px"))
      ),
      shiny::conditionalPanel("input.perf_im_view != 'grid'",
        shiny::div(class = "pim-head", shiny::uiOutput("perf_im_head")),
        shiny::uiOutput("perf_im_bar"),
        shiny::div(class = "pim-controls",
          shiny::actionButton("perf_im_play", "Check", icon = shiny::icon("play"), class = "btn btn-default pim-play"),
          shiny::div(class = "pim-chips", shiny::radioButtons("perf_im_month", NULL, choices = c("..." = "1"), inline = TRUE)),
          shiny::div(class = "pim-zoom", style = "min-width:190px;",
                     shiny::selectInput("perf_im_zoom", NULL, choices = "All countries", width = "210px"))
        ),
        shiny::div(id = "perf_im_map", class = "pim-map", shiny::div(class = "pim-loading", "Loading the map ...")),
        shiny::div(class = "pim-note",
                   "Hover a district for its details. Scroll to zoom, drag to pan, double-click to reset. \"Save picture\" saves the current view.")
      ),
      shiny::conditionalPanel("input.perf_im_view == 'grid'",
        shiny::plotOutput("perf_im_grid", height = "auto"),
        shiny::div(class = "pim-note",
                   "One small map per month of the chosen period, ready for a slide. The download button saves this picture (16:9, PNG). Up to 24 months fit on one picture.")
      ),
      shiny::div(style = "text-align:center; margin-top:15px;",
        shiny::downloadButton("perf_im_download", "Download all maps (PNG)", class = "btn-primary-custom", style = "width:260px;"))
    )
  )
}

# tab_id / tab_value: the map is only prepared once its tab is open (preparing it takes a couple of seconds)
perf_im_server <- function(input, output, session, res_fn, tab_id = NULL, tab_value = NULL) {
  playing <- shiny::reactiveVal(FALSE)

  prep <- shiny::reactive({
    if (!is.null(tab_id)) shiny::req(identical(input[[tab_id]], tab_value))
    res <- res_fn()
    shiny::req(res)
    p <- tryCatch(perf_im_prepare(res), error = function(e) { message("perf_im_prepare: ", conditionMessage(e)); NULL })
    p
  })

  # period choices follow the months that the analysis returned (what the filters on the left selected)
  shiny::observeEvent(prep(), {
    p <- prep()
    playing(FALSE)
    shiny::updateActionButton(session, "perf_im_play", label = "Check", icon = shiny::icon("play"))
    if (is.null(p)) return()
    n <- length(p$months)
    ch <- character(0)
    for (k in c(12L, 6L, 3L)) if (n > k) ch <- c(ch, stats::setNames(paste0("l", k), paste0("Last ", k, " months")))
    ch <- c(ch, stats::setNames("all", if (n > 1) paste0("All months (", n, ")") else "All months"))
    yrs <- sort(unique(format(p$months, "%Y")), decreasing = TRUE)
    if (length(yrs) > 1) ch <- c(ch, stats::setNames(paste0("y", yrs), paste("Year", yrs)))
    shiny::updateSelectInput(session, "perf_im_period", choices = ch, selected = if (n > 12) "l12" else "all")
    shiny::updateSelectInput(session, "perf_im_zoom", choices = c("All countries", p$countries), selected = "All countries")
  }, ignoreNULL = FALSE)

  # positions (in p$months) of the months inside the chosen period
  vis <- shiny::reactive({
    p <- prep(); shiny::req(p)
    n <- length(p$months)
    per <- input$perf_im_period
    if (is.null(per) || !nzchar(per)) per <- "all"
    idx <- seq_len(n)
    if (grepl("^l[0-9]+$", per)) {
      k <- as.integer(sub("^l", "", per)); idx <- utils::tail(idx, k)
    } else if (grepl("^y[0-9]{4}$", per)) {
      w <- which(format(p$months, "%Y") == sub("^y", "", per))
      if (length(w)) idx <- w
    }
    idx
  })

  shiny::observe({
    p <- prep(); shiny::req(p)
    v <- vis()
    shiny::updateRadioButtons(session, "perf_im_month", choices = stats::setNames(v, p$labels[v]),
                              selected = max(v), inline = TRUE)
  })

  cur <- shiny::reactive({
    p <- prep(); shiny::req(p)
    v <- vis()
    i <- suppressWarnings(as.integer(input$perf_im_month))
    if (length(i) != 1 || is.na(i) || !(i %in% v)) i <- max(v)
    i
  })

  # play / pause: one month every 1.6 s, stops on the last one
  shiny::observeEvent(input$perf_im_play, {
    p <- prep(); shiny::req(p)
    if (isTRUE(playing())) {
      playing(FALSE)
      shiny::updateActionButton(session, "perf_im_play", label = "Check", icon = shiny::icon("play"))
    } else {
      if (cur() >= max(vis())) shiny::updateRadioButtons(session, "perf_im_month", selected = min(vis()))
      playing(TRUE)
      shiny::updateActionButton(session, "perf_im_play", label = "Pause", icon = shiny::icon("pause"))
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
      shiny::updateActionButton(session, "perf_im_play", label = "Check", icon = shiny::icon("play"))
    } else if (i >= 1) {
      shiny::updateRadioButtons(session, "perf_im_month", selected = v[which(v > i)[1]])
    }
  })

  output$perf_im_head <- shiny::renderUI({
    p <- prep()
    if (is.null(p)) return(shiny::div(class = "pim-sub", "No district results to map for the current selection."))
    m <- p$month_data(cur())
    n <- sum(m$counts)
    pct <- if (n > 0) round(100 * m$counts[["high"]] / n) else 0
    shiny::div(
      shiny::div(class = "pim-title", format(m$month, "%B %Y")),
      shiny::div(class = "pim-sub", paste0(format(n, big.mark = ","), " districts  |  ", pct, "% high"))
    )
  })

  output$perf_im_bar <- shiny::renderUI({
    p <- prep(); shiny::req(p)
    m <- p$month_data(cur())
    n <- sum(m$counts)
    txt <- c(high = "#fff", moderate = "#14303A", poor = "#fff", "very poor" = "#fff")
    segs <- lapply(p$bands, function(b) {
      k <- m$counts[[b]]
      if (k <= 0) return(NULL)
      shiny::div(style = sprintf("flex:%d;background:%s;color:%s;", k, p$cols[[b]], txt[[b]]), if (k / max(n, 1) >= 0.04) k else "")
    })
    leg <- lapply(p$bands, function(b) {
      shiny::span(shiny::span(class = "dot", style = paste0("background:", p$cols[[b]], ";")), paste0(b, " (", m$counts[[b]], ")"))
    })
    leg <- c(leg, list(shiny::span(shiny::span(class = "dot", style = "background:#D6DCE1;border:1px solid #B9C2C8;"), "outside AFRO")))
    shiny::tagList(shiny::div(class = "pim-bar", segs), shiny::div(class = "pim-legend", leg))
  })

  # only the districts that have a result in the chosen period are drawn (about half of the polygons for the last 12 months):
  # fewer shapes in the browser, faster to open. A different period draws the map again.
  dsel <- shiny::reactive({
    p <- prep(); shiny::req(p)
    fm <- p$fid_months
    f <- unique(fm$.fid[fm$month %in% p$months[vis()]])
    sort(stats::na.omit(match(f, p$fids)))
  })

  # the map is drawn in the browser as one plain SVG (see PERF_IM_JS): about 1000 paths instead of 1000 plotly traces
  view_box <- function(p, z) {
    bb <- p$country_bb(z)
    rg <- if (is.null(bb)) perf_im_range(p$view) else perf_im_range(c(xmin = bb[1], ymin = bb[2], xmax = bb[3], ymax = bb[4]), pad = 0.08)
    c(rg$x[1], -rg$y[2], diff(rg$x), diff(rg$y))
  }
  fill_of <- function(m, idx) ifelse(m$hover[idx] == "text", m$fill[idx], "")
  shiny::observe({
    p <- prep(); shiny::req(p)
    idx <- dsel()
    m <- p$month_data(shiny::isolate(cur()))
    z <- shiny::isolate(input$perf_im_zoom)
    session$sendCustomMessage("pim_draw", list(
      base = p$cty_path, oth = p$oth_path, ws = p$wsh_path, eth = p$eth_path,
      paths = paste(p$xy(idx), collapse = "\n"), fill = as.list(fill_of(m, idx)), text = as.list(m$text[idx]),
      vb = as.list(view_box(p, z)), title = format(m$month, "%B %Y"),
      legend = c(unname(lapply(p$bands, function(b) list(b, p$cols[[b]]))), list(list("Outside AFRO", "#D6DCE1")))))
  })

  # all months of the period as one picture (the same picture is what the download saves)
  grid_months <- shiny::reactive({
    p <- prep(); shiny::req(p)
    p$months[vis()]
  })
  grid_plot <- shiny::reactive({
    res <- res_fn(); shiny::req(res)
    perf_im_grid_plot(res, grid_months())
  })
  output$perf_im_grid <- shiny::renderPlot({
    shiny::req(identical(input$perf_im_view, "grid"))
    pl <- tryCatch(grid_plot(), error = function(e) e)
    shiny::validate(shiny::need(!inherits(pl, "error"), if (inherits(pl, "error")) conditionMessage(pl) else ""))
    pl
  }, height = function() {
    w <- session$clientData$output_perf_im_grid_width
    if (is.null(w) || !is.finite(w) || w < 300) w <- 1000
    round(w * 9 / 16)
  }, res = 96)
  output$perf_im_download <- shiny::downloadHandler(
    filename = function() {
      m <- tryCatch(grid_months(), error = function(e) NULL)
      per <- if (length(m)) paste0(format(min(m), "%Y%m"), "_", format(max(m), "%Y%m")) else format(Sys.Date(), "%Y%m%d")
      paste0("LQAS_district_maps_", per, ".png")
    },
    content = function(file) {
      err <- NULL
      ok <- tryCatch({
        pl <- grid_plot()
        # ragg when installed (fast, no font problems), else the Cairo png device, else the default one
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
        message("[perf_im_download] ", err)
        try(shiny::showNotification(paste("The picture could not be made:", err), type = "error", duration = 20), silent = TRUE)
        # the download stays an image (never an error page): a small picture that says what went wrong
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

  # month change: only the colours and texts are swapped, so the zoom the user chose is kept
  shiny::observe({
    p <- prep(); shiny::req(p)
    m <- p$month_data(cur())
    idx <- dsel()
    session$sendCustomMessage("pim_colors", list(fill = as.list(fill_of(m, idx)), text = as.list(m$text[idx]), title = format(m$month, "%B %Y")))
  })

  shiny::observeEvent(input$perf_im_zoom, {
    p <- prep(); shiny::req(p)
    session$sendCustomMessage("pim_view", list(vb = as.list(view_box(p, input$perf_im_zoom))))
  }, ignoreInit = TRUE)
}
