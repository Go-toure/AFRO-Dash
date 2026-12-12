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
                                      ambiguous_district_pairs = NULL) {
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
    
    ysel <- as.integer(year_selection)
    filtered_data <- filtered_data |>
      dplyr::filter(lubridate::year(round_start_date) == ysel)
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
  if (identical(block_type, "afro") && !is.null(block_selection) && !identical(block_selection, "All") &&
      (is.null(country_selection) || length(country_selection) == 0)) {
    raw_blocks <- get0(".blocks_raw", envir = globalenv(), inherits = FALSE)
    if (is.list(raw_blocks) && block_selection %in% names(raw_blocks)) {
      map_countries <- union(block_countries, raw_blocks[[block_selection]])
    }
  }

  country_layer  <- all_countries |> dplyr::filter(ADM0_NAME %in% map_countries)
  province_layer <- all_provinces |> dplyr::filter(ADM0_NAME %in% map_countries)
  district_layer <- all_districts |> dplyr::filter(ADM0_NAME %in% block_countries)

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
  joined_all <- suppressWarnings(
    dplyr::left_join(
      district_layer,
      processed_data,
      by = ".match_key",
      relationship = "many-to-many"
    )
  ) |>
    dplyr::filter(!is.na(performance))
  joined_by_month <- if (nrow(joined_all) > 0) split(joined_all, joined_all$yearmonth) else list()

  # Map extent: the main land masses of the layer plus every district that has data, so a far-away islet
  # (Seychelles, Mauritius, ...) no longer shrinks every map and leaves blank bands around it.
  view_bb <- tryCatch({
    base_sf <- if (isTRUE(show_africa_bg) && !is.null(Africa)) Africa else country_layer
    parts   <- suppressWarnings(sf::st_cast(sf::st_make_valid(sf::st_geometry(base_sf)), "POLYGON"))
    ar      <- as.numeric(sf::st_area(parts))
    keep    <- ar >= 0.0005 * sum(ar)
    bb      <- sf::st_bbox(parts[keep])
    if (nrow(joined_all) > 0) {
      db <- sf::st_bbox(joined_all)
      bb[c("xmin", "ymin")] <- pmin(bb[c("xmin", "ymin")], db[c("xmin", "ymin")])
      bb[c("xmax", "ymax")] <- pmax(bb[c("xmax", "ymax")], db[c("xmax", "ymax")])
    }
    padx <- 0.02 * (bb[["xmax"]] - bb[["xmin"]]); pady <- 0.02 * (bb[["ymax"]] - bb[["ymin"]])
    c(xmin = bb[["xmin"]] - padx, xmax = bb[["xmax"]] + padx, ymin = bb[["ymin"]] - pady, ymax = bb[["ymax"]] + pady)
  }, error = function(e) NULL)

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
  africa = "#EEF1F4", afro = "#F8F9FB", land = "#F5F7F9", province = "#E4E9ED",
  outline = "#5A6B74", disputed = "#B9C2C8", ink = "#14303A", muted = "#6B7A82"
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
