# ─────────────────────────────────────────────────────────────────────────────
# mdictearly Shiny app
#
# No-code access to the mdictearly figure toolkit. Use the bundled synthetic data or
# upload your own AE + patient CSVs, map columns to the schema once, then explore
# every figure and download it.
#
# Launch with mdictearly::run_app(), or run this file directly from the package's
# inst/shiny directory.
# ─────────────────────────────────────────────────────────────────────────────

library(shiny)
library(ggplot2)
library(dplyr)
# Works both when installed and under pkgload::load_all()
if (!requireNamespace("mdictearly", quietly = TRUE)) {
  pkgload::load_all(file.path("..", ".."), quiet = TRUE)
}
library(mdictearly)

# Interactive (hover-to-read) figures need ggiraph; the app degrades to static
# plots if it is not installed.
HAS_GI <- requireNamespace("ggiraph", quietly = TRUE)

`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a

GCOL <- c(G1 = "#fce0c2", G2 = "#f5a15c", G3 = "#e04e39",
          G4 = "#a01722", G5 = "#5c0a10")

# worst grade per patient per term, honouring the related-only switch
worst_tbl <- function(d, related_only = FALSE) {
  ae <- d$ae
  if (isTRUE(related_only) && "related" %in% names(ae)) ae <- ae[ae$related %in% TRUE, ]
  ae |> dplyr::filter(!is.na(grade)) |>
    dplyr::group_by(ae_term, id) |>
    dplyr::summarise(g = max(grade), .groups = "drop")
}

# render a ggplot interactively when ggiraph is available
gira <- function(p, h = 5.4, w = 10) {
  ggiraph::girafe(ggobj = p, width_svg = w, height_svg = h,
    options = list(
      ggiraph::opts_hover(css = "fill-opacity:1;stroke:#1f3864;stroke-width:1.4px;"),
      ggiraph::opts_tooltip(css = paste0("background:#1f3864;color:#fff;padding:7px 9px;",
                                         "border-radius:5px;font-family:Arial;font-size:12px;")),
      ggiraph::opts_toolbar(saveaspng = TRUE)))
}
iplot <- function(id, height = "560px")
  if (HAS_GI) ggiraph::girafeOutput(id, height = height) else plotOutput(id, height = height)

# Interactive geoms when ggiraph is present, plain ones otherwise. The extra
# tooltip/data_id aesthetics are simply ignored in the static fallback.
geom_col_i <- function(...)
  if (HAS_GI) ggiraph::geom_col_interactive(...) else suppressWarnings(geom_col(...))
geom_tile_i <- function(...)
  if (HAS_GI) ggiraph::geom_tile_interactive(...) else suppressWarnings(geom_tile(...))

ae_cols_needed <- c("id", "dose_level", "ae_term", "grade",
                    "cycle", "onset_day", "resolve_day", "mod_type")
pt_cols_needed <- c("id", "dose_level", "n_cycles", "trt_duration_day")

# ── UI ───────────────────────────────────────────────────────────────────────
ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { font-family: 'Helvetica Neue', Arial, sans-serif; }
    .well { background: #f7f9fb; }
    h4 { color: #1f3864; font-weight: 700; }
    .fignote { color: #555; font-size: 13px; margin-bottom: 8px; }
  "))),
  titlePanel("mdictearly — Adverse Event Visualization Toolkit"),
  p("Purpose-built figures for AE reporting in early-phase oncology trials.",
    "MDICT 'Beyond CTCAE' working group."),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("1. Data"),
      radioButtons("data_source", NULL,
                   c("Bundled synthetic example" = "example",
                     "Upload my own CSVs" = "upload")),
      conditionalPanel(
        "input.data_source == 'upload'",
        fileInput("ae_file", "AE-level CSV (one row per AE)", accept = ".csv"),
        fileInput("pt_file", "Patient-level CSV (optional)", accept = ".csv"),
        helpText("After upload, map your columns below.")
      ),
      uiOutput("mapping_ui"),
      hr(),
      h4("2. Pool AEs by"),
      radioButtons("pool_by", NULL,
                   c("All terms" = "all", "Specific terms" = "terms",
                     "CTCAE category" = "soc", "Immune-related (irAE)" = "irae")),
      conditionalPanel("input.pool_by == 'terms'", uiOutput("term_ui")),
      conditionalPanel("input.pool_by == 'soc'", uiOutput("soc_ui")),
      hr(),
      h4("3. Options"),
      uiOutput("dl_ui"),
      checkboxInput("related_only", "Treatment-related AEs only", FALSE),
      hr(),
      uiOutput("status_ui")
    ),

    mainPanel(
      width = 9,
      tabsetPanel(
        id = "tabs",
        tabPanel("Worst grade",
          div(class = "fignote",
              "Incidence & severity by dose. Each patient counted once at their worst grade."),
          plotOutput("p_worst", height = "560px"),
          downloadButton("dl_worst", "Download PNG")),
        tabPanel("Top AEs",
          div(class = "fignote",
              "The classic ranked 'most frequent AEs' bar, by individual term."),
          fluidRow(
            column(4, sliderInput("top_n", "How many terms:", 5, 25, 15, step = 1)),
            column(4, sliderInput("top_gmin", "Min grade:", 1, 4, 1, step = 1)),
            column(4, checkboxInput("top_bydose", "Split by dose level", FALSE))),
          plotOutput("p_top", height = "560px"),
          downloadButton("dl_top", "Download PNG")),
        tabPanel("Top AEs (interactive)",
          div(class = "fignote",
              tags$b("Hover any bar"), " to read the exact n and % - no need to print every label. ",
              "The watchlist answers the 'rare but serious AEs get truncated' problem: it has ",
              tags$b("no frequency cut-off.")),
          fluidRow(
            column(4, sliderInput("ti_n", "How many terms:", 5, 25, 15, step = 1)),
            column(4, checkboxInput("ti_watch", "Add severity watchlist (all Grade 3+ terms)", TRUE)),
            column(4, sliderInput("ti_wg", "Watchlist grade floor:", 2, 4, 3, step = 1))),
          iplot("p_topi", "640px"),
          uiOutput("ti_note")),
        tabPanel("By dose level",
          div(class = "fignote",
              "Top: one number per dose level. Bottom: every top term across every level - ",
              "hover a cell for n, % and the level's denominator."),
          fluidRow(
            column(4, sliderInput("dg_n", "Terms in grid:", 5, 20, 12, step = 1)),
            column(4, sliderInput("dg_g", "Scorecard grade floor:", 2, 4, 3, step = 1)),
            column(4, checkboxInput("dg_solo", "Only terms seen at ONE dose level", FALSE))),
          iplot("p_dosegrid", "660px")),
        tabPanel("One toxicity",
          div(class = "fignote",
              "Follow a single term (or pooled category) per patient across cycles. ",
              "Collapsing grades stops a wall of Grade 1 hiding the severe events."),
          fluidRow(
            column(4, uiOutput("tt_term_ui")),
            column(3, sliderInput("tt_maxc", "Cycles shown:", 3, 16, 8, step = 1)),
            column(5, checkboxInput("tt_collapse", "Collapse to G1 / G2 / G3+", TRUE),
                      checkboxInput("tt_affected", "Affected patients only", TRUE))),
          iplot("p_traj", "640px")),
        tabPanel("Time in state",
          div(class = "fignote",
              "Counts DAYS at each worst grade - no severity weighting at all, so it sidesteps ",
              "the weighting argument entirely. A grade reported in a cycle is attributed to that cycle."),
          radioButtons("ts_view", NULL,
                       c("Per patient" = "pt", "Share by dose level" = "agg"), inline = TRUE),
          iplot("p_state", "620px")),
        tabPanel("Term details",
          div(class = "fignote",
              "Per-term numbers: frequency, % Grade >=3, duration, recurrence, onset timing."),
          checkboxInput("term_bydose", "Break down by dose level", FALSE),
          DT::DTOutput("term_tbl"),
          downloadButton("dl_term", "Download CSV")),
        tabPanel("Co-occurrence",
          div(class = "fignote",
              "Which AEs occur together in the same patients?"),
          fluidRow(
            column(6, sliderInput("co_n", "How many terms:", 4, 16, 12, step = 1)),
            column(6, radioButtons("co_metric", "Measure:",
                       c("Jaccard (both/either)" = "jaccard",
                         "Patients with both" = "patients",
                         "P(row | column)" = "conditional"), inline = TRUE))),
          plotOutput("p_cooccur", height = "640px"),
          downloadButton("dl_cooccur", "Download PNG")),
        tabPanel("Pooled vs split",
          div(class = "fignote",
              "Does splitting CTCAE terms hide the syndrome burden? Select 2+ related terms."),
          plotOutput("p_split", height = "620px"),
          downloadButton("dl_split", "Download PNG")),
        tabPanel("By cycle",
          div(class = "fignote", "When does toxicity emerge across cycles?"),
          plotOutput("p_cycle", height = "560px"),
          downloadButton("dl_cycle", "Download PNG")),
        tabPanel("Burden",
          div(class = "fignote",
              "Transient vs. prolonged toxicity (duration-weighted). ",
              tags$b("There is no consensus weighting"), " - so set your own below and watch the figure move."),
          wellPanel(
            fluidRow(
              column(2, numericInput("bw1", "G1 weight", 1, 0, 10, 0.5)),
              column(2, numericInput("bw2", "G2 weight", 1, 0, 10, 0.5)),
              column(2, numericInput("bw3", "G3 weight", 2, 0, 10, 0.5)),
              column(2, numericInput("bw4", "G4 weight", 2, 0, 10, 0.5)),
              column(2, numericInput("bw5", "G5 weight", 2, 0, 10, 0.5)),
              column(2, br(), actionButton("bw_alt", "Use 1/1/2/2.5/3")))),
          plotOutput("p_burden", height = "620px"),
          downloadButton("dl_burden", "Download PNG")),
        tabPanel("Heatmap",
          div(class = "fignote", "Patient-level longitudinal profile. Individual data — see privacy note."),
          plotOutput("p_heat", height = "720px"),
          downloadButton("dl_heat", "Download PNG")),
        tabPanel("Dose fate",
          div(class = "fignote", "What toxicity did to the dose, by dose level."),
          plotOutput("p_fate", height = "560px"),
          downloadButton("dl_fate", "Download PNG")),
        tabPanel("Sustainability",
          div(class = "fignote", "% of patients still on full dose over cycles (KM-style)."),
          plotOutput("p_sustain", height = "560px"),
          downloadButton("dl_sustain", "Download PNG")),
        tabPanel("Swimmer",
          div(class = "fignote",
              "Per-patient timeline: Grade >=3 events and dose changes at their real day.",
              tags$b(" Tip: "), "for a legible, labelled figure, tick 'related only' and narrow to 1-2 dose levels in the sidebar."),
          radioButtons("swim_label", "Labels:",
                       c("None" = "none", "Dose-change cause" = "modifications",
                         "Grade 4+ events" = "grade4"),
                       inline = TRUE),
          plotOutput("p_swim", height = "820px"),
          downloadButton("dl_swim", "Download PNG")),
        tabPanel("Summary numbers",
          div(class = "fignote",
              "The numbers behind the figures for the current selection - one row per dose level."),
          DT::DTOutput("summary_tbl"),
          downloadButton("dl_summary", "Download CSV")),
        tabPanel("Data & schema",
          h4("Standard schema"),
          p("Map your columns to these names once (left panel). Core columns are required; optional ones unlock more figures."),
          DT::DTOutput("schema_tbl"),
          h4("Current AE data (first rows)"),
          DT::DTOutput("ae_preview"))
      )
    )
  )
)

# ── Server ───────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # Raw uploaded / example data
  raw <- reactiveValues(ae = NULL, pt = NULL)

  observe({
    if (input$data_source == "example") {
      raw$ae <- mdictearly::ae_example$ae
      raw$pt <- mdictearly::ae_example$pt
    }
  })
  observeEvent(input$ae_file, {
    raw$ae <- utils::read.csv(input$ae_file$datapath, stringsAsFactors = FALSE)
  })
  observeEvent(input$pt_file, {
    raw$pt <- utils::read.csv(input$pt_file$datapath, stringsAsFactors = FALSE)
  })

  # Column-mapping UI (only meaningful for uploads; example is pre-mapped)
  output$mapping_ui <- renderUI({
    if (input$data_source != "upload" || is.null(raw$ae)) return(NULL)
    ae_choices <- c("(none)" = "", names(raw$ae))
    pt_choices <- c("(none)" = "", names(raw$pt %||% raw$ae))
    guess <- function(target, choices) {
      hit <- names(choices)[tolower(choices) == target]
      if (length(hit)) choices[[which(tolower(choices) == target)[1]]] else ""
    }
    tagList(
      hr(), h4("Map AE columns"),
      lapply(ae_cols_needed, function(cn) {
        selectInput(paste0("map_ae_", cn), cn, choices = ae_choices,
                    selected = guess(cn, ae_choices))
      }),
      if (!is.null(raw$pt)) tagList(
        h4("Map patient columns"),
        lapply(pt_cols_needed, function(cn) {
          selectInput(paste0("map_pt_", cn), cn, choices = pt_choices,
                      selected = guess(cn, pt_choices))
        })
      )
    )
  })

  # Build the validated ae_data object
  dataset <- reactive({
    req(raw$ae)
    if (input$data_source == "example") {
      return(mdictearly::as_ae_data(raw$ae, raw$pt))
    }
    # uploads: gather mappings
    getm <- function(cn) { v <- input[[paste0("map_ae_", cn)]]; if (is.null(v) || v == "") NULL else v }
    getp <- function(cn) { v <- input[[paste0("map_pt_", cn)]]; if (is.null(v) || v == "") NULL else v }
    args <- list(ae = raw$ae, pt = raw$pt)
    for (cn in ae_cols_needed) args[[cn]] <- getm(cn) %||% NULL
    if (!is.null(raw$pt)) {
      args$pt_id <- getp("id") %||% "id"
      args$pt_dose_level <- getp("dose_level") %||% "dose_level"
      args$n_cycles <- getp("n_cycles")
      args$trt_duration_day <- getp("trt_duration_day")
    }
    tryCatch(do.call(mdictearly::as_ae_data, args),
             error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 8); NULL })
  })

  output$status_ui <- renderUI({
    d <- dataset(); if (is.null(d)) return(tags$em("Waiting for valid data / mapping..."))
    fig <- mdictearly::available_figures(d)
    tagList(
      tags$small(sprintf("%d patients, %d AE records, %d dose levels",
                         d$meta$n_pt, d$meta$n_ae, length(d$meta$dose_levels))),
      tags$ul(lapply(names(fig), function(nm)
        tags$li(HTML(sprintf("%s <code>%s</code>",
                             if (fig[[nm]]) "✓" else "✗", nm)))))
    )
  })

  output$term_ui <- renderUI({
    d <- dataset(); req(d)
    terms <- sort(unique(d$ae$ae_term))
    selectizeInput("terms", "Pick AE terms:",
                   choices = terms, multiple = TRUE,
                   options = list(placeholder = "Select 1+ terms"))
  })
  output$soc_ui <- renderUI({
    d <- dataset(); req(d)
    socs <- mdictearly::list_groups(d)$soc
    if (is.null(socs))
      return(helpText("No CTCAE category (soc) column in this data."))
    selectizeInput("soc", "Pick categories:", choices = socs, multiple = TRUE,
                   options = list(placeholder = "Select 1+ categories"))
  })
  output$dl_ui <- renderUI({
    d <- dataset(); req(d)
    checkboxGroupInput("dls", "Dose levels:", choices = d$meta$dose_levels,
                       selected = d$meta$dose_levels, inline = TRUE)
  })

  # Unified selection passed to every figure/summary.
  sel <- reactive({
    switch(input$pool_by %||% "all",
      all   = list(terms = NULL, soc = NULL, preset = NULL),
      terms = list(terms = if (length(input$terms)) input$terms else NULL,
                   soc = NULL, preset = NULL),
      soc   = list(terms = NULL,
                   soc = if (length(input$soc)) input$soc else NULL, preset = NULL),
      irae  = list(terms = NULL, soc = NULL, preset = "irae"))
  })
  dls_sel <- reactive({ if (length(input$dls)) input$dls else NULL })

  # ── Figure builders ────────────────────────────────────────────────────────
  safe <- function(expr) tryCatch(expr, error = function(e) {
    ggplot() + annotate("text", 0, 0, label = conditionMessage(e), size = 4) + theme_void()
  })

  f_worst   <- reactive({ d <- dataset(); req(d); s <- sel(); safe(mdictearly::ae_worst_grade(d, terms = s$terms, soc = s$soc, preset = s$preset, related_only = input$related_only)) })
  f_split   <- reactive({ d <- dataset(); req(d); s <- sel()
    ts <- s$terms
    if (is.null(ts) || length(ts) < 2)
      return(ggplot() + annotate("text", 0, 0, label = "Choose 'Specific terms' and pick 2+ terms to compare.", size = 5) + theme_void())
    safe(mdictearly::ae_pooled_split(d, terms = ts, group_label = "Selected terms", related_only = input$related_only)) })
  f_cycle   <- reactive({ d <- dataset(); req(d); s <- sel(); safe(mdictearly::ae_grade_by_cycle(d, terms = s$terms, soc = s$soc, preset = s$preset, related_only = input$related_only)) })
  f_burden  <- reactive({ d <- dataset(); req(d); s <- sel()
    wts <- suppressWarnings(as.numeric(c(input$bw1, input$bw2, input$bw3, input$bw4, input$bw5)))
    if (length(wts) != 5 || anyNA(wts)) wts <- c(1, 1, 2, 2, 2)
    safe(mdictearly::ae_burden(d, terms = s$terms, soc = s$soc, preset = s$preset,
                          related_only = input$related_only, weights = wts)) })
  f_heat    <- reactive({ d <- dataset(); req(d); s <- sel(); safe(mdictearly::ae_heatmap(d, terms = s$terms, soc = s$soc, preset = s$preset, dose_levels = dls_sel(), related_only = input$related_only)) })
  f_fate    <- reactive({ d <- dataset(); req(d); safe(mdictearly::ae_dose_fate(d, related_only = input$related_only)) })
  f_sustain <- reactive({ d <- dataset(); req(d); safe(mdictearly::ae_sustainability(d)) })
  f_swim    <- reactive({ d <- dataset(); req(d); safe(mdictearly::ae_swimmer(d, label = input$swim_label %||% "none", related_only = input$related_only, dose_levels = dls_sel())) })
  f_summary <- reactive({ d <- dataset(); req(d); s <- sel(); mdictearly::ae_summary(d, terms = s$terms, soc = s$soc, preset = s$preset, related_only = input$related_only) })
  f_top     <- reactive({ d <- dataset(); req(d); s <- sel(); safe(mdictearly::ae_top_terms(d, n = input$top_n %||% 15, by_dose = isTRUE(input$top_bydose), grade_min = input$top_gmin %||% 1, soc = s$soc, preset = s$preset, dose_levels = dls_sel(), related_only = input$related_only)) })
  f_cooccur <- reactive({ d <- dataset(); req(d); s <- sel(); safe(mdictearly::ae_cooccurrence(d, n = input$co_n %||% 12, metric = input$co_metric %||% "jaccard", soc = s$soc, preset = s$preset, related_only = input$related_only)) })
  f_termsum <- reactive({ d <- dataset(); req(d); s <- sel(); mdictearly::ae_term_summary(d, n = 25, by_dose = isTRUE(input$term_bydose), soc = s$soc, preset = s$preset, related_only = input$related_only) })

  # ── Interactive figures ────────────────────────────────────────────────────
  nz <- function(v, d) if (is.null(v) || (is.numeric(v) && is.na(v))) d else v
  msgplot <- function(txt)
    ggplot() + annotate("text", 0, 0, label = txt, size = 4.6, colour = "grey30") + theme_void()

  # Top terms + a severity watchlist that has NO frequency cut-off
  f_topi <- reactive({
    d <- dataset(); req(d); N <- d$meta$n_pt
    w <- worst_tbl(d, input$related_only)
    if (!nrow(w)) return(msgplot("No graded AEs in the current selection."))
    tn <- w |> count(ae_term, name = "np") |> arrange(desc(np)) |>
      head(nz(input$ti_n, 15))
    bar <- function(df, ttl, sub, ylab, leg) {
      ggplot(df, aes(x = ae_term, y = n, fill = gl)) +
        geom_col_i(aes(tooltip = tip, data_id = key), width = .72,
                   colour = "white", linewidth = .25) +
        coord_flip() +
        scale_fill_manual(values = GCOL, name = "Worst grade", drop = FALSE) +
        scale_y_continuous(expand = expansion(mult = c(0, .06))) +
        labs(title = ttl, subtitle = sub, x = NULL, y = ylab) +
        mdictearly::theme_mdictearly() +
        theme(legend.position = if (leg) "top" else "none")
    }
    pa_d <- w |> filter(ae_term %in% tn$ae_term) |> count(ae_term, g, name = "n") |>
      left_join(tn, by = "ae_term") |>
      mutate(ae_term = factor(ae_term, levels = rev(tn$ae_term)),
             gl = factor(paste0("G", pmin(g, 5)), levels = names(GCOL)),
             key = paste(ae_term, g),
             tip = sprintf("%s\nGrade %d:  %d patient(s)\n%.0f%% of %d\nany grade: %d (%.0f%%)",
                           ae_term, g, n, 100 * n / N, N, np, 100 * np / N))
    p1 <- bar(pa_d, "Ranked by frequency", sprintf("Top %d terms, %d patients", nrow(tn), N),
              "Patients", TRUE)
    if (!isTRUE(input$ti_watch)) return(p1)
    gf <- nz(input$ti_wg, 3)
    sev <- w |> filter(g >= gf) |> count(ae_term, g, name = "n")
    if (!nrow(sev)) return(p1)
    ord <- sev |> group_by(ae_term) |> summarise(np = sum(n), mx = max(g), .groups = "drop") |>
      arrange(desc(mx), desc(np))
    hidden <- setdiff(ord$ae_term, tn$ae_term)
    sev <- sev |> mutate(ae_term = factor(ae_term, levels = rev(ord$ae_term)),
                         gl = factor(paste0("G", pmin(g, 5)), levels = names(GCOL)),
                         key = paste("w", ae_term, g),
                         tip = sprintf("%s\nGrade %d:  %d patient(s)\n%.0f%% of %d%s",
                                       ae_term, g, n, 100 * n / N, N,
                                       ifelse(ae_term %in% hidden,
                                              "\n** not in the frequency ranking **", "")))
    p2 <- bar(sev, sprintf("Watchlist: Grade %d+, no cut-off", gf),
              sprintf("%d terms; %d invisible in the ranking", nrow(ord), length(hidden)),
              sprintf("Patients with Grade %d+", gf), FALSE)
    patchwork::wrap_plots(p1, p2, nrow = 1, widths = c(1.15, 1))
  })
  output$ti_note <- renderUI({
    d <- dataset(); req(d)
    w <- worst_tbl(d, input$related_only); gf <- nz(input$ti_wg, 3)
    tn <- w |> count(ae_term, name = "np") |> arrange(desc(np)) |> head(nz(input$ti_n, 15))
    hid <- setdiff(unique(w$ae_term[w$g >= gf]), tn$ae_term)
    if (!length(hid)) return(NULL)
    div(style = "margin-top:8px;padding:9px 11px;background:#fdf4e6;border-left:3px solid #a8641a;",
        tags$b(sprintf("%d term(s) reached Grade %d+ but are NOT in the top %d: ",
                       length(hid), gf, nrow(tn))),
        paste(utils::head(sort(hid), 12), collapse = ", "))
  })

  # Dose-level scorecard + term x dose grid
  f_dosegrid <- reactive({
    d <- dataset(); req(d)
    ae <- d$ae
    if (isTRUE(input$related_only) && "related" %in% names(ae)) ae <- ae[ae$related %in% TRUE, ]
    ae <- ae |> filter(!is.na(grade), !is.na(dose_level))
    if (!nrow(ae)) return(msgplot("No graded AEs in the current selection."))
    dls <- d$meta$dose_levels
    nby <- d$pt |> count(dose_level, name = "Nl") |>
      mutate(dose_level = factor(dose_level, levels = dls))
    gf <- nz(input$dg_g, 3)
    score <- ae |> group_by(id, dose_level) |>
      summarise(hit = any(grade >= gf), .groups = "drop") |>
      group_by(dose_level) |> summarise(nh = sum(hit), .groups = "drop") |>
      mutate(dose_level = factor(dose_level, levels = dls)) |>
      right_join(nby, by = "dose_level") |>
      mutate(nh = tidyr::replace_na(nh, 0), pct = nh / Nl * 100,
             tip = sprintf("%s\n%d of %d patients (%.0f%%) had a Grade %d+ AE",
                           dose_level, nh, Nl, pct, gf))
    p1 <- ggplot(score, aes(x = dose_level, y = pct)) +
      geom_col_i(aes(tooltip = tip, data_id = dose_level), width = .66, fill = "#4a6b8a") +
      scale_y_continuous(labels = function(v) paste0(v, "%"), expand = c(0, 0),
                         limits = c(0, max(score$pct, 1) * 1.2 + 6)) +
      labs(title = sprintf("Patients with at least one Grade %d+ AE, by dose level", gf),
           subtitle = "One number per level - the summary a term-level view cannot give",
           x = NULL, y = "% patients") +
      mdictearly::theme_mdictearly() +
      theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())

    per <- ae |> distinct(ae_term, dose_level, id) |>
      count(ae_term, dose_level, name = "n")
    nlvl <- per |> distinct(ae_term, dose_level) |> count(ae_term, name = "n_lvl")
    keep <- if (isTRUE(input$dg_solo)) nlvl$ae_term[nlvl$n_lvl == 1] else
      (per |> count(ae_term, wt = n, name = "tot") |> arrange(desc(tot)) |>
         head(nz(input$dg_n, 12)) |> pull(ae_term))
    if (!length(keep)) return(p1)
    ordt <- per |> filter(ae_term %in% keep) |> count(ae_term, wt = n, name = "tot") |>
      arrange(desc(tot)) |> head(nz(input$dg_n, 12))
    grd <- per |> filter(ae_term %in% ordt$ae_term) |>
      mutate(dose_level = factor(dose_level, levels = dls)) |>
      tidyr::complete(ae_term = ordt$ae_term,
                      dose_level = factor(dls, levels = dls), fill = list(n = 0)) |>
      left_join(nby, by = "dose_level") |>
      left_join(nlvl, by = "ae_term") |>
      mutate(pct = n / Nl * 100,
             ae_term = factor(ae_term, levels = rev(ordt$ae_term)),
             tip = sprintf("%s\n%s: %d of %d patients (%.0f%%)\nseen at %d dose level(s)",
                           ae_term, dose_level, n, Nl, pct, n_lvl))
    p2 <- ggplot(grd, aes(x = dose_level, y = ae_term, fill = pct)) +
      geom_tile_i(aes(tooltip = tip, data_id = paste(ae_term, dose_level)),
                  colour = "white", linewidth = .8) +
      scale_fill_gradient(low = "#eef3f8", high = "#1f3864",
                          name = "% at level", labels = function(v) paste0(v, "%")) +
      labs(title = if (isTRUE(input$dg_solo))
             "Terms seen at ONE dose level only" else "Term x dose level",
           subtitle = "Hover a cell for n, % and the level's denominator",
           x = "Dose level", y = NULL) +
      mdictearly::theme_mdictearly()
    patchwork::wrap_plots(p1, p2, ncol = 1, heights = c(1, 2.1))
  })

  # One toxicity, per patient, across cycles
  output$tt_term_ui <- renderUI({
    d <- dataset(); req(d)
    tms <- d$ae |> filter(!is.na(grade)) |> count(ae_term, sort = TRUE) |> pull(ae_term)
    selectInput("tt_term", "Term / category:", choices = tms, selected = tms[1])
  })
  f_traj <- reactive({
    d <- dataset(); req(d, input$tt_term)
    if (!"cycle" %in% names(d$ae) || all(is.na(d$ae$cycle)))
      return(msgplot("This dataset has no cycle column - trajectory needs one."))
    mx <- nz(input$tt_maxc, 8)
    tr <- d$ae |> filter(ae_term == input$tt_term, !is.na(cycle), cycle >= 1,
                         cycle <= mx, !is.na(grade))
    if (isTRUE(input$related_only) && "related" %in% names(tr)) tr <- tr[tr$related %in% TRUE, ]
    if (!nrow(tr)) return(msgplot("No events for this term in the selected cycles."))
    tr <- tr |> group_by(id, dose_level, cycle) |>
      summarise(g = max(grade), .groups = "drop")
    if (!isTRUE(input$tt_affected)) {
      allp <- d$pt |> select(id, dose_level) |> tidyr::crossing(cycle = seq_len(mx))
      tr <- allp |> left_join(tr, by = c("id", "dose_level", "cycle"))
    }
    tr <- tr |> filter(!is.na(g))
    ids <- tr |> group_by(id, dose_level) |>
      summarise(fc = min(cycle), wg = max(g), .groups = "drop") |>
      arrange(factor(dose_level, levels = d$meta$dose_levels), fc, desc(wg))
    tr <- tr |> mutate(id = factor(id, levels = rev(ids$id)),
                       dose_level = factor(dose_level, levels = d$meta$dose_levels))
    if (isTRUE(input$tt_collapse)) {
      tr$band <- factor(ifelse(tr$g >= 3, "G3+", paste0("G", tr$g)),
                        levels = c("G1", "G2", "G3+"))
      pal <- c(G1 = "#dbe7f3", G2 = "#f5a15c", "G3+" = "#c1352a")
    } else {
      tr$band <- factor(paste0("G", pmin(tr$g, 5)), levels = names(GCOL)); pal <- GCOL
    }
    tr$tip <- sprintf("Cycle %d\nWorst grade: %d\n%s", tr$cycle, tr$g, tr$dose_level)
    ggplot(tr, aes(x = factor(cycle), y = id, fill = band)) +
      geom_tile_i(aes(tooltip = tip, data_id = paste(id, cycle)),
                  colour = "white", linewidth = .9) +
      facet_grid(dose_level ~ ., scales = "free_y", space = "free_y", switch = "y") +
      scale_fill_manual(values = pal, name = "Worst grade in cycle", drop = FALSE) +
      scale_x_discrete(labels = function(b) paste0("C", b)) +
      labs(title = paste0("Per-patient trajectory: ", input$tt_term),
           subtitle = sprintf("%d patient(s) shown; one row each; blank = no event that cycle",
                              length(unique(tr$id))),
           x = "Cycle", y = NULL) +
      mdictearly::theme_mdictearly() +
      theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
            legend.position = "top", strip.placement = "outside")
  })

  # Days at each worst grade - a weight-free alternative to burden
  f_state <- reactive({
    d <- dataset(); req(d)
    if (!"cycle" %in% names(d$ae) || all(is.na(d$ae$cycle)))
      return(msgplot("This dataset has no cycle column - time-in-state needs one."))
    CYC <- 21
    pt <- d$pt
    dur <- if ("trt_duration_day" %in% names(pt) && any(!is.na(pt$trt_duration_day)))
      pt$trt_duration_day else pt$n_cycles * CYC
    pt$off <- pmax(ifelse(is.na(dur), CYC, dur), CYC)
    grid <- pt |> select(id, dose_level, off) |>
      mutate(ncyc = pmax(round(off / CYC), 1)) |>
      tidyr::uncount(ncyc, .id = "cycle") |>
      mutate(days = pmin(CYC, pmax(off - (cycle - 1) * CYC, 0))) |> filter(days > 0)
    cw <- d$ae |> filter(!is.na(cycle), cycle >= 1, !is.na(grade)) |>
      group_by(id, cycle) |> summarise(g = max(grade), .groups = "drop")
    st <- grid |> left_join(cw, by = c("id", "cycle")) |>
      mutate(g = tidyr::replace_na(g, 0),
             state = factor(c("No AE", "Grade 1", "Grade 2", "Grade 3+")[pmin(g, 3) + 1],
                            levels = c("No AE", "Grade 1", "Grade 2", "Grade 3+")))
    SC <- c("No AE" = "#d7e3ee", "Grade 1" = "#fcd9b4",
            "Grade 2" = "#f5a15c", "Grade 3+" = "#c1352a")
    per <- st |> group_by(id, dose_level, state) |>
      summarise(days = sum(days), .groups = "drop") |> filter(days > 0)
    tot <- per |> group_by(id) |> summarise(t = sum(days), .groups = "drop") |> arrange(t)
    if ((input$ts_view %||% "pt") == "pt") {
      per <- per |> mutate(id = factor(id, levels = tot$id)) |>
        left_join(tot, by = c("id" = "id")) |>
        mutate(tip = sprintf("%s: %d days (%.0f%% of %d)", state, days, 100 * days / t, t))
      ggplot(per, aes(x = days, y = id, fill = state)) +
        geom_col_i(aes(tooltip = tip, data_id = paste(id, state)), width = .82) +
        scale_fill_manual(values = SC, name = NULL) +
        scale_x_continuous(expand = expansion(mult = c(0, .02))) +
        labs(title = "Each patient's time on treatment, by worst grade per cycle",
             subtitle = "One row per patient, ordered by time on study. Hover for days and share",
             x = "Days from treatment start", y = NULL) +
        mdictearly::theme_mdictearly() +
        theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
              legend.position = "top")
    } else {
      agg <- per |> group_by(dose_level, state) |>
        summarise(days = sum(days), .groups = "drop") |>
        group_by(dose_level) |> mutate(pct = days / sum(days) * 100) |> ungroup() |>
        mutate(dose_level = factor(dose_level, levels = d$meta$dose_levels),
               tip = sprintf("%s\n%s: %.0f%% of patient-time (%d days)",
                             dose_level, state, pct, days))
      ggplot(agg, aes(x = dose_level, y = pct, fill = state)) +
        geom_col_i(aes(tooltip = tip, data_id = paste(dose_level, state)), width = .7) +
        scale_fill_manual(values = SC, name = NULL) +
        scale_y_continuous(labels = function(v) paste0(v, "%"), expand = c(0, 0)) +
        labs(title = "Share of treatment time in each state, by dose level",
             subtitle = "No severity weight is applied - this counts days",
             x = "Dose level", y = "% of patient-time") +
        mdictearly::theme_mdictearly() + theme(legend.position = "top")
    }
  })

  rend <- function(f, h) if (HAS_GI) ggiraph::renderGirafe(gira(f(), h = h)) else renderPlot(f())
  output$p_topi     <- rend(f_topi, 6.2)
  output$p_dosegrid <- rend(f_dosegrid, 6.4)
  output$p_traj     <- rend(f_traj, 6.2)
  output$p_state    <- rend(f_state, 6.0)

  observeEvent(input$bw_alt, {
    updateNumericInput(session, "bw1", value = 1); updateNumericInput(session, "bw2", value = 1)
    updateNumericInput(session, "bw3", value = 2); updateNumericInput(session, "bw4", value = 2.5)
    updateNumericInput(session, "bw5", value = 3)
  })

  output$p_worst   <- renderPlot(f_worst())
  output$p_top     <- renderPlot(f_top())
  output$p_cooccur <- renderPlot(f_cooccur())
  output$p_split   <- renderPlot(f_split())
  output$p_cycle   <- renderPlot(f_cycle())
  output$p_burden  <- renderPlot(f_burden())
  output$p_heat    <- renderPlot(f_heat())
  output$p_fate    <- renderPlot(f_fate())
  output$p_sustain <- renderPlot(f_sustain())
  output$p_swim    <- renderPlot(f_swim())

  # ── Downloads ──────────────────────────────────────────────────────────────
  mk_dl <- function(fig, name, w = 11, h = 7) {
    downloadHandler(
      filename = function() paste0("mdictearly_", name, "_", Sys.Date(), ".png"),
      content = function(file) ggsave(file, fig(), width = w, height = h, dpi = 300, bg = "white"))
  }
  output$dl_worst   <- mk_dl(f_worst, "worst_grade")
  output$dl_top     <- mk_dl(f_top, "top_terms", w = if (isTRUE(input$top_bydose)) 15 else 10)
  output$dl_cooccur <- mk_dl(f_cooccur, "cooccurrence", w = 9, h = 8)
  output$dl_split   <- mk_dl(f_split, "pooled_split", h = 9)
  output$dl_cycle   <- mk_dl(f_cycle, "by_cycle")
  output$dl_burden  <- mk_dl(f_burden, "burden", h = 9)
  output$dl_heat    <- mk_dl(f_heat, "heatmap", h = 11)
  output$dl_fate    <- mk_dl(f_fate, "dose_fate")
  output$dl_sustain <- mk_dl(f_sustain, "sustainability")
  output$dl_swim    <- mk_dl(f_swim, "swimmer", w = 13, h = 12)

  # ── Term details tab ───────────────────────────────────────────────────────
  output$term_tbl <- DT::renderDT({
    t <- f_termsum(); req(t)
    DT::datatable(as.data.frame(unclass(t)), rownames = FALSE,
                  caption = attr(t, "selection"),
                  options = list(pageLength = 25, scrollX = TRUE))
  })
  output$dl_term <- downloadHandler(
    filename = function() paste0("mdictearly_term_details_", Sys.Date(), ".csv"),
    content = function(file) utils::write.csv(as.data.frame(unclass(f_termsum())), file, row.names = FALSE))

  # ── Summary numbers tab ────────────────────────────────────────────────────
  output$summary_tbl <- DT::renderDT({
    s <- f_summary(); req(s)
    cap <- sprintf("%s%s", attr(s, "selection"),
                   if (isTRUE(attr(s, "related_only"))) " (related only)" else "")
    DT::datatable(as.data.frame(unclass(s)), rownames = FALSE,
                  caption = cap, options = list(dom = "t", pageLength = 20)) |>
      DT::formatStyle("dose_level", target = "row",
                      fontWeight = DT::styleEqual("All", "bold"))
  })
  output$dl_summary <- downloadHandler(
    filename = function() paste0("mdictearly_summary_", Sys.Date(), ".csv"),
    content = function(file) utils::write.csv(as.data.frame(unclass(f_summary())), file, row.names = FALSE))

  # ── Data & schema tab ──────────────────────────────────────────────────────
  output$schema_tbl <- DT::renderDT(
    DT::datatable(as.data.frame(mdictearly::ae_schema()),
                  options = list(pageLength = 12, dom = "t"), rownames = FALSE))
  output$ae_preview <- DT::renderDT({
    d <- dataset(); req(d)
    DT::datatable(utils::head(d$ae, 50), options = list(pageLength = 10, scrollX = TRUE),
                  rownames = FALSE)
  })
}

shinyApp(ui, server)
