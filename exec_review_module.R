# ==============================================================================
# exec_review_module.R -- "Executive Review" tab of the WHO AFRO SIA Dashboard     Author: Gorgui Ba Toure
#
# Four views of the SIA executive review, recomputed inside the app from the dashboard inputs (nothing is read outside this folder):
#   1. Scores by country and round   (the four standards per round, the latest score per country)
#   2. Campaign geography            (NID / sNID from the provinces that took part)
#   3. Pending admin data            (rounds still waiting for admin data, and what was found for each round)
#   4. Virus detections              (outbreak countries, the rounds that followed, the provincial timeline of one country)
#
# The computation is the review script itself, copied byte for byte into this folder as sia_review_engine.R (python tools/sync_to_dash.py of the agent
# repository keeps the copy identical). It is sourced into its own environment, so none of its names touches the app, and it is run in its data-only mode:
#   run_sia_review(only = "data")  ->  the results list, no file written, no chart drawn.
# It reads input/AFRO_admin_data.rds, AFRO_LQAS_data_c.rds, Scope.rds, AFRO_IM_data.rds, AFRO_polio_viruses.csv and the *_simplified.rds shapefiles, all in
# this folder (about 20 seconds), only when the user presses the button.
#
# Usage in app.R:  source("exec_review_module.R")   UI: er_ui("er")   server: er_server("er")
# ==============================================================================

ER_ENGINE_FILE <- "sia_review_engine.R"
.er_cache <- new.env(parent = emptyenv())

er_available <- function() file.exists(ER_ENGINE_FILE) && requireNamespace("DT", quietly = TRUE)

# the engine, sourced once into its own environment
er_engine <- function() {
  if (is.null(.er_cache$engine)) {
    e <- new.env(parent = globalenv())
    # parsed as UTF-8 whatever the locale of the server (the review writes signs such as \u2265 and the middle dot in its labels)
    for (ex in parse(file = ER_ENGINE_FILE, encoding = "UTF-8", keep.source = FALSE)) eval(ex, envir = e)
    .er_cache$engine <- e
  }
  .er_cache$engine
}

# one scrolling table, like every other table of the dashboard (no pages)
er_dt <- function(df, result_cols = character(0), height = "420px") {
  if (is.null(df) || !NROW(df)) return(DT::datatable(data.frame(Note = "Nothing to show for this period."), rownames = FALSE, options = list(dom = "t")))
  d <- DT::datatable(as.data.frame(df, check.names = FALSE), rownames = FALSE, filter = "top", extensions = "Scroller",
                     options = list(scrollX = TRUE, scrollY = height, scroller = TRUE, deferRender = TRUE, dom = "frti", autoWidth = FALSE))
  for (cc in intersect(result_cols, names(df)))
    d <- DT::formatStyle(d, cc, backgroundColor = DT::styleEqual(c("Yes", "No", "N/E"), c("#DDEFE6", "#F7DCE3", "#EEF0EC")))
  d
}

er_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tags$h3("Executive Review"),
    shiny::tags$p(class = "text-muted", "The SIA executive review of the region, computed from the dashboard data: scores by country and round, campaign geography (NID / sNID), ",
                  "administrative data still pending, and virus detections with the rounds that followed. Press the button to compute it (about 20 seconds)."),
    shiny::fluidRow(
      shiny::column(5,
        shiny::radioButtons(ns("mode"), "Period", c("Review default (last 6 months of the administrative data)" = "default", "Choose the dates" = "custom"), selected = "default"),
        shiny::conditionalPanel(sprintf("input['%s'] == 'custom'", ns("mode")), shiny::dateRangeInput(ns("dates"), NULL, start = Sys.Date() - 180, end = Sys.Date()))),
      shiny::column(3, shiny::br(), shiny::actionButton(ns("run"), "Run the executive review", icon = shiny::icon("play"), class = "btn-primary-custom", style = "width:100%; font-weight:bold;")),
      shiny::column(4, shiny::uiOutput(ns("status")))),
    shiny::uiOutput(ns("body")))
}

er_body_ui <- function(ns) {
  shiny::tabsetPanel(id = ns("tabs"), type = "tabs",
    shiny::tabPanel(shiny::tagList(shiny::icon("table"), "Scores by country and round"), value = "scores",
      shiny::br(), shiny::uiOutput(ns("scores_cards")),
      shiny::tags$h4("Where each country stands on every standard, by campaign round"),
      shiny::tags$p(class = "text-muted", "Latest assessable campaign of each country. Dashed line = target. Green = standard met, red = missed, grey = not evaluable."),
      shiny::plotOutput(ns("heat_plot"), height = "auto"),
      shiny::tags$h4("Latest score by country"), DT::DTOutput(ns("country_tbl")), shiny::downloadButton(ns("dl_country"), "Download (CSV)"),
      shiny::tags$h4("Standards by round"), DT::DTOutput(ns("rounds_tbl")), shiny::downloadButton(ns("dl_rounds"), "Download (CSV)")),
    shiny::tabPanel(shiny::tagList(shiny::icon("globe-africa"), "Campaign geography"), value = "geo",
      shiny::br(), shiny::uiOutput(ns("geo_note")), DT::DTOutput(ns("geo_tbl")), shiny::downloadButton(ns("dl_geo"), "Download (CSV)")),
    shiny::tabPanel(shiny::tagList(shiny::icon("hourglass-half"), "Pending admin data"), value = "pending",
      shiny::br(), shiny::uiOutput(ns("pend_note")),
      shiny::tags$h4("Rounds with districts still pending"), DT::DTOutput(ns("pend_rounds")), shiny::downloadButton(ns("dl_pend"), "Download (CSV)"),
      shiny::tags$h4("Districts pending"), DT::DTOutput(ns("pend_dist")),
      shiny::tags$h4("Rounds left out (on hold or not conducted)"), DT::DTOutput(ns("pend_nc")),
      shiny::tags$h4("Data completeness: what was found for every round"), DT::DTOutput(ns("compl_tbl")), shiny::downloadButton(ns("dl_compl"), "Download (CSV)")),
    shiny::tabPanel(shiny::tagList(shiny::icon("virus"), "Virus detections"), value = "virus",
      shiny::br(), shiny::uiOutput(ns("virus_note")),
      shiny::plotOutput(ns("virus_plot"), height = "auto"),
      DT::DTOutput(ns("virus_tbl")), shiny::downloadButton(ns("dl_virus"), "Download (CSV)"),
      shiny::tags$h4("Provincial timeline of one outbreak country"),
      shiny::tags$p(class = "text-muted", "Dots = detections by onset date; lines = round starts by province and vaccine (bOPV, nOPV2, nOPV2 + bOPV); one panel per year."),
      shiny::uiOutput(ns("tl_picker")), shiny::plotOutput(ns("tl_plot"), height = "auto")))
}

er_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rv <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$run, {
      out <- NULL
      shiny::withProgress(message = "Executive review", detail = "reading the dashboard inputs and scoring the campaigns (about 20 seconds)", value = 0.3, {
        out <- tryCatch({
          e <- er_engine(); a <- list(only = "data")
          if (identical(input$mode, "custom") && length(input$dates) == 2 && !anyNA(input$dates)) { a$from <- as.character(input$dates[1]); a$to <- as.character(input$dates[2]) }
          list(res = do.call(e$run_sia_review, a), e = e, at = Sys.time())
        }, error = function(err) list(error = conditionMessage(err)))
      })
      rv(out)
      if (!is.null(out$error)) {
        message("[Executive review] ", out$error)
        shiny::showNotification(paste("The executive review could not be computed:", out$error), type = "error", duration = 20)
      }
    })

    R <- shiny::reactive({
      r <- rv()
      shiny::validate(shiny::need(!is.null(r), "Press \"Run the executive review\" to compute it."), shiny::need(is.null(r$error), paste("Not computed:", r$error)))
      r
    })
    res <- shiny::reactive(R()$res)
    eng <- shiny::reactive(R()$e)

    output$body <- shiny::renderUI({ r <- rv(); if (is.null(r) || !is.null(r$error)) return(NULL); er_body_ui(ns) })
    output$status <- shiny::renderUI({
      r <- rv(); if (is.null(r)) return(NULL)
      if (!is.null(r$error)) return(shiny::div(class = "alert alert-danger", shiny::tags$strong("Not computed: "), r$error))
      x <- r$res
      shiny::div(class = "alert alert-info", style = "padding:8px 12px; margin:0;",
                 sprintf("Period %s to %s. Admin records end %s; LQAS results end %s. Computed %s.", format(x$from, "%d %b %Y"), format(x$to, "%d %b %Y"),
                         tryCatch(x$stamp$Value[x$stamp$Item == "Admin records end"][1], error = function(e) "n/a"),
                         tryCatch(x$stamp$Value[x$stamp$Item == "LQAS results end"][1], error = function(e) "n/a"), format(r$at, "%H:%M")))
    })

    # ---- 1. scores ----
    output$scores_cards <- shiny::renderUI({
      k <- res()$K
      shiny::tags$p(sprintf("%s campaign rounds in %s countries: %s evaluable, %s not evaluable (N/E), %s too small.", k$n_campaigns, k$n_countries, k$n_eval, k$n_ne, k$n_small))
    })
    heat_p <- shiny::reactive(eng()$ch_heat_rounds(res()$country, res()$long))
    output$heat_plot <- shiny::renderPlot({
      p <- heat_p(); shiny::validate(shiny::need(!is.null(p), "No assessable campaign in this period."))
      p
    }, height = function() { p <- tryCatch(heat_p(), error = function(e) NULL); if (is.null(p)) 100 else max(380, 150 + 28 * attr(p, "n_rows")) }, res = 96)
    country_df <- shiny::reactive(eng()$country_summary_table(res()))
    rounds_df  <- shiny::reactive(eng()$heat_rounds_table(res()$country, res()$long))
    output$country_tbl <- DT::renderDT(er_dt(country_df()))
    output$rounds_tbl  <- DT::renderDT(er_dt(rounds_df(), result_cols = grep(": result$", names(rounds_df()), value = TRUE)))

    # ---- 2. geography ----
    geo_df <- shiny::reactive({ x <- res(); if (is.null(x$geo) || !NROW(x$geo)) NULL else eng()$geography_table(x) })
    output$geo_note <- shiny::renderUI({
      g <- res()$geo
      if (is.null(g) || !NROW(g)) return(shiny::div(class = "alert alert-warning", "The geography could not be determined (provinces shapefile not found)."))
      shiny::tags$p(sprintf("%d rounds: %d NID (every province of the country took part), %d sNID (some provinces), %d not verified. The type is decided from the provinces, not from the campaign code.",
                            nrow(g), sum(g$geo_type == "NID"), sum(g$geo_type == "sNID"), sum(g$geo_type == "")))
    })
    output$geo_tbl <- DT::renderDT(er_dt(geo_df()))

    # ---- 3. pending ----
    output$pend_note <- shiny::renderUI({
      p <- res()$pending
      if (is.null(p)) return(shiny::div(class = "alert alert-warning", "The pending admin data could not be built."))
      shiny::tags$p(sprintf("Districts in the scope of a round that has started (as of %s) with no administrative record, or a record without the number vaccinated. %s rounds pending.", format(p$asof, "%d %b %Y"), NROW(p$rounds)))
    })
    output$pend_rounds <- DT::renderDT(er_dt(res()$pending$rounds, height = "260px"))
    output$pend_dist   <- DT::renderDT(er_dt(res()$pending$districts, height = "300px"))
    output$pend_nc     <- DT::renderDT(er_dt(res()$pending$not_conducted, height = "260px"))
    output$compl_tbl   <- DT::renderDT(er_dt(res()$completeness))

    # ---- 4. virus ----
    output$virus_note <- shiny::renderUI({
      v <- res()$virus
      if (is.null(v) || !NROW(v)) return(shiny::div(class = "alert alert-warning", "No virus detection file in the dashboard inputs: the virus view is left out."))
      shiny::tags$p(sprintf("%d outbreak countries (a circulating vaccine-derived or wild virus detected from %s to %s). Covered = a round of the right vaccine started in the detection's district after its onset; it does not tell whether the child was reached. Shown beside the scores, not scored.",
                            nrow(v), format(attr(v, "from_onset") + 1, "%d %b %Y"), format(attr(v, "last_onset"), "%d %b %Y")))
    })
    virus_p <- shiny::reactive(eng()$ch_virus(res()$virus))
    output$virus_plot <- shiny::renderPlot({ p <- virus_p(); shiny::validate(shiny::need(!is.null(p), "")); p },
                                           height = function() { v <- tryCatch(res()$virus, error = function(e) NULL); if (is.null(v)) 100 else max(320, 150 + 26 * nrow(v)) }, res = 96)
    virus_df <- shiny::reactive({ v <- res()$virus; if (is.null(v) || !NROW(v)) NULL else eng()$virus_sheet_table(v) })
    output$virus_tbl <- DT::renderDT(er_dt(virus_df(), height = "320px"))
    output$tl_picker <- shiny::renderUI({
      v <- res()$virus; if (is.null(v) || !NROW(v)) return(NULL)
      shiny::selectInput(ns("tl_country"), "Country", choices = v$Country, selected = v$Country[1])
    })
    tl <- shiny::reactive({ shiny::req(input$tl_country); eng()$virus_timeline(res()$vir, res()$adm, input$tl_country) })
    output$tl_plot <- shiny::renderPlot({
      t <- tl(); shiny::validate(shiny::need(!is.null(t), "No detections with a province for this country."))
      eng()$ch_virus_timeline(t, input$tl_country)
    }, height = function() { t <- tryCatch(tl(), error = function(e) NULL); if (is.null(t)) 120 else 96 * eng()$virus_timeline_dim(t)[2] * 0.62 }, width = function() 1180, res = 96)

    # ---- downloads (the table as shown, CSV) ----
    dl <- function(name, df_fn, file) output[[name]] <- shiny::downloadHandler(
      filename = function() paste0(file, "_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      content = function(f) utils::write.csv(df_fn(), f, row.names = FALSE, na = ""))
    dl("dl_country", country_df, "executive_review_country_scores")
    dl("dl_rounds", rounds_df, "executive_review_standards_by_round")
    dl("dl_geo", function() geo_df(), "executive_review_campaign_geography")
    dl("dl_pend", function() res()$pending$rounds, "executive_review_pending_admin_rounds")
    dl("dl_compl", function() res()$completeness, "executive_review_data_completeness")
    dl("dl_virus", function() virus_df(), "executive_review_virus_by_country")
  })
}
