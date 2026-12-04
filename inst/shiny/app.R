# ---------------------------------------------------------------------------
# mdictearly Shiny app - organised by INFORMATION DOMAIN, not by figure.
#
# Each tab is one thing a toxicity report should convey. Within a tab you
# choose HOW to convey it, see the numbers behind the figure, and copy the R
# code that produced it.
#
# NOTE: this file is deliberately ASCII-only. Non-ASCII characters in UI
# labels render as <U+00D7> and similar when R is not in a UTF-8 locale.
# Use HTML entities inside tags$...() if typographic characters are needed.
# ---------------------------------------------------------------------------
library(shiny); library(ggplot2); library(dplyr)
if (!requireNamespace("mdictearly", quietly = TRUE)) pkgload::load_all(file.path("..",".."), quiet = TRUE)
library(mdictearly)
HAS_GI <- requireNamespace("ggiraph", quietly = TRUE)
`%||%` <- function(a,b) if (is.null(a) || length(a)==0) b else a
nz <- function(v,d) if (is.null(v) || (is.numeric(v) && is.na(v))) d else v

PAL <- list(
  clinical  = c(G1="#fce0c2", G2="#f5a15c", G3="#e04e39", G4="#a01722", G5="#5c0a10"),
  colorsafe = c(G1="#d9e3f0", G2="#92b4d7", G3="#e8a33d", G4="#b8551f", G5="#5c2a0e"),
  grey      = c(G1="#e4e4e4", G2="#b4b4b4", G3="#7d7d7d", G4="#4a4a4a", G5="#1f1f1f"))
SCOL <- c("No AE"="#d7e3ee","Grade 1"="#fcd9b4","Grade 2"="#f5a15c","Grade 3+"="#c1352a")

worst_tbl <- function(d, rel=FALSE) {
  ae <- d$ae; if (isTRUE(rel) && "related" %in% names(ae)) ae <- ae[ae$related %in% TRUE,]
  ae |> filter(!is.na(grade)) |> group_by(ae_term,id,dose_level) |> summarise(g=max(grade), .groups="drop")
}
geom_col_i  <- function(...) if (HAS_GI) ggiraph::geom_col_interactive(...)  else suppressWarnings(geom_col(...))
geom_tile_i <- function(...) if (HAS_GI) ggiraph::geom_tile_interactive(...) else suppressWarnings(geom_tile(...))
gira <- function(p,h=5.2,w=10) ggiraph::girafe(ggobj=p, width_svg=w, height_svg=h,
  options=list(ggiraph::opts_hover(css="fill-opacity:1;stroke:#1f3864;stroke-width:1.3px;"),
               ggiraph::opts_tooltip(css="background:#1f3864;color:#fff;padding:7px 9px;border-radius:5px;font-family:Arial;font-size:12px;"),
               ggiraph::opts_toolbar(saveaspng=TRUE)))
# The figure slot is resolved at RUNTIME, not at load time: ggiraph draws an
# interactive SVG through JavaScript, and that layer fails in some browsers
# (Safari in particular), leaving a blank figure area while the rest of the
# app renders normally. The viewer can switch to static plots, which use only
# the R graphics device and work everywhere.
iplot <- function(id,h="560px") uiOutput(paste0("ui_",id), style=paste0("min-height:",h,";"))
msg <- function(t) ggplot()+annotate("text",0,0,label=t,size=4.6,colour="grey30")+theme_void()

DOM <- function(letter,title,statement) div(
  style="background:#eef3f8;border-left:4px solid #2e75b6;padding:10px 14px;margin-bottom:10px;",
  tags$div(style="font-weight:700;color:#1f3864;font-size:15px;",
           HTML(sprintf("Domain %s &mdash; %s", letter, title))),
  tags$div(style="color:#3a3a3a;font-size:13px;margin-top:3px;", statement))

# every domain gets the same three-panel body: the figure, the numbers, the code
body3 <- function(id, h="560px") tabsetPanel(type="pills",
  tabPanel("Figure",  br(), iplot(paste0("p_",id), h),
           downloadButton(paste0("dl_",id), "Download figure (PNG)", class="btn-sm")),
  tabPanel("The numbers behind it", br(),
           tags$p(style="color:#555;font-size:12px;",
                  "The values plotted, so the figure and any table you publish always agree."),
           DT::DTOutput(paste0("n_",id)),
           downloadButton(paste0("dlcsv_",id), "Download CSV", class="btn-sm")),
  tabPanel("R code", br(),
           tags$p(style="color:#555;font-size:12px;",
                  "Reproduces this exact figure from your own data. Paste into R."),
           verbatimTextOutput(paste0("c_",id))))

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body{font-family:'Helvetica Neue',Arial,sans-serif;}
    .well{background:#f7f9fb;}
    h4{color:#1f3864;font-weight:700;margin-top:4px;}
    .ctl{background:#f4f7fa;border:1px solid #e1e8ef;padding:8px 12px;margin-bottom:10px;border-radius:4px;}
    .nav-tabs>li>a{padding:6px 9px;font-size:13px;}
    pre{font-size:12px;background:#f7f9fb;}"))),
  titlePanel("mdictearly - toxicity reporting by information domain"),
  p("Each tab is one thing a toxicity report should convey. Within a tab you choose how to convey it.",
    tags$b(" Prototype - MDICT26 'Beyond CTCAE' working group.")),
  sidebarLayout(
    sidebarPanel(width=3,
      h4("1. Your data"),
      radioButtons("src", NULL, c("Bundled synthetic example"="example","Upload my own CSVs"="upload")),
      conditionalPanel("input.src=='upload'",
        fileInput("ae_file","AE-level CSV", accept=".csv"),
        fileInput("pt_file","Patient-level CSV (optional)", accept=".csv")),
      hr(),
      h4("2. AEs of interest"),
      radioButtons("pool", NULL,
        c("All terms"="all","Choose specific terms"="terms",
          "By CTCAE category"="soc","Immune-related preset"="irae")),
      conditionalPanel("input.pool=='terms'", uiOutput("term_ui")),
      conditionalPanel("input.pool=='soc'",   uiOutput("soc_ui")),
      helpText("Applies to every domain except B, which deliberately looks outside your selection."),
      hr(),
      h4("3. Population"),
      uiOutput("dl_ui"),
      uiOutput("aepop_ui"),
      hr(),
      h4("4. Appearance"),
      checkboxInput("interactive", "Interactive figures (hover for details)", TRUE),
      conditionalPanel("!input.interactive",
        tags$div(style="margin:-6px 0 8px 0;color:#1e7a4b;font-size:12px;",
                 "Static mode: plain images, no hover.")),
      conditionalPanel("input.interactive",
        tags$div(style="margin:-6px 0 8px 0;color:#7a4a12;font-size:12px;",
                 "If figures are blank in your browser, untick this.")),
      selectInput("palette","Grade colours:",
        c("Clinical (default)"="clinical","Colour-blind safe"="colorsafe","Greyscale (print)"="grey")),
      sliderInput("fsize","Text size:",9,16,13,1),
      hr(), uiOutput("status")),
    mainPanel(width=9,
      tabsetPanel(id="tabs",
        tabPanel("Your data",
          br(),
          uiOutput("data_check"),
          h4("What the tool needs"), DT::DTOutput("schema"),
          br(), h4("Your data, as loaded"), DT::DTOutput("prev")),
        tabPanel("A. Toxicity profile",
          DOM("A","The toxicity profile","What toxicities occurred, how often, and how severe."),
          div(class="ctl", fluidRow(
            column(5, radioButtons("a_how","How to convey it:",
              c("Ranked by frequency, coloured by worst grade"="rank",
                "Ranked, plus a per-dose-level panel"="rank_dose",
                "Worst grade per patient, by dose level"="worst"))),
            column(3, sliderInput("a_n","Terms shown:",5,25,15,1)),
            column(4, checkboxInput("a_lab","Print n and % on bars", TRUE)))),
          body3("a","600px")),
        tabPanel("B. Severe but rare",
          DOM("B","Severe toxicity that is rare","Every term reaching Grade 3 or higher, regardless of how few patients it affected."),
          div(class="ctl", fluidRow(
            column(4, sliderInput("b_floor","Grade floor:",2,4,3,1)),
            column(4, radioButtons("b_how","How to convey it:",
              c("Watchlist on its own"="solo","Beside the frequency ranking"="pair"), selected="pair")),
            column(4, sliderInput("b_n","Terms in the ranking:",5,25,15,1)))),
          body3("b","600px"), uiOutput("b_note")),
        tabPanel("C. Dose-toxicity",
          DOM("C","The dose-toxicity relationship","Whether toxicity becomes more frequent or more severe as dose increases."),
          div(class="ctl", fluidRow(
            column(5, radioButtons("c_how","How to convey it:",
              c("Per-level summary plus term-by-dose grid"="both",
                "Per-level summary only"="score","Term-by-dose grid only"="grid"))),
            column(3, sliderInput("c_n","Terms in grid:",5,20,12,1)),
            column(4, sliderInput("c_floor","Summary grade floor:",2,4,3,1)))),
          body3("c","640px")),
        tabPanel("D. Timing",
          DOM("D","When toxicity emerges","Whether a toxicity is early and self-limiting, or late, delayed or cumulative."),
          div(class="ctl", fluidRow(
            column(5, uiOutput("d_sel")),
            column(3, sliderInput("d_mc","Cycles shown:",3,16,6,1)),
            column(4, helpText("Denominator held at enrolled N, so late cycles are not inflated by drop-out.")))),
          body3("d","560px")),
        tabPanel("E. Duration and recurrence",
          DOM("E","Duration and recurrence","How long a toxicity lasts, whether it resolves, and whether it returns."),
          div(class="ctl", fluidRow(
            column(4, uiOutput("e_sel")),
            column(4, radioButtons("e_how","How to convey it:",
              c("Per-patient trajectory"="traj","Per-term summary table"="table"))),
            column(4, checkboxInput("e_coll","Collapse to G1 / G2 / G3+", TRUE)))),
          body3("e","600px")),
        tabPanel("F. Impact on treatment",
          DOM("F","Impact on delivered treatment","Dose reductions, interruptions and their timing."),
          div(class="ctl", fluidRow(
            column(5, radioButtons("f_who","Patients shown:",
              c("All treated patients"="all","Only those with a modification"="mod"))),
            column(4, radioButtons("f_lab","Labels:",
              c("None"="none","Cause of the dose change"="modifications"))),
            column(3, helpText("A held dose breaks the bar.")))),
          body3("f","720px")),
        tabPanel("G. Dose delivered",
          DOM("G","How much of the intended dose was delivered","Reductions and holds each lower the dose a patient receives."),
          uiOutput("g_body")),
        tabPanel("H. Individual course",
          DOM("H","The individual patient's course","What happened to individual patients over time, rather than group averages."),
          div(class="ctl", fluidRow(
            column(4, sliderInput("h_mc","Cycles shown:",4,20,10,1)),
            column(8, helpText("One row per patient; no identifiers shown. Narrow the dose levels for large trials.")))),
          body3("h","760px")),
        tabPanel("I. Cumulative experience",
          DOM("I","Cumulative toxicity experience","The overall burden across the whole treatment period, rather than worst grade alone."),
          div(class="ctl",
            fluidRow(
              column(6, radioButtons("i_how","How to convey it:",
                c("Days at each worst grade (no weighting)"="state",
                  "Duration-weighted burden score"="burden"))),
              column(6, conditionalPanel("input.i_how=='state'",
                radioButtons("i_view","View:", c("Per patient"="pt","By dose level"="agg"), inline=TRUE)))),
            conditionalPanel("input.i_how=='burden'",
              tags$div(style="margin-top:4px;color:#7a4a12;font-size:12px;",
                "Severity weights are yours to set. Grade 5 is excluded: death has no duration, so weighting it by days is incoherent; deaths are reported separately."),
              fluidRow(
                column(2, numericInput("w1","Grade 1",1,0,10,.5)),
                column(2, numericInput("w2","Grade 2",1,0,10,.5)),
                column(2, numericInput("w3","Grade 3",2,0,10,.5)),
                column(2, numericInput("w4","Grade 4",2,0,10,.5)),
                column(4, br(), actionButton("w_alt","Use 1 / 1 / 2 / 2.5"))))),
          body3("i","620px"))
      ))))

server <- function(input, output, session) {
  raw <- reactiveValues(ae=NULL, pt=NULL)
  observe({ if (input$src=="example") { raw$ae <- mdictearly::ae_example$ae; raw$pt <- mdictearly::ae_example$pt } })
  observeEvent(input$ae_file, raw$ae <- utils::read.csv(input$ae_file$datapath, stringsAsFactors=FALSE))
  observeEvent(input$pt_file, raw$pt <- utils::read.csv(input$pt_file$datapath, stringsAsFactors=FALSE))
  dataset <- reactive({ req(raw$ae)
    tryCatch(mdictearly::as_ae_data(raw$ae, raw$pt), error=function(e){
      showNotification(conditionMessage(e), type="error", duration=8); NULL }) })

  PALC <- reactive(PAL[[input$palette %||% "clinical"]])
  thm  <- reactive(theme_mdictearly(base_size = nz(input$fsize,13)))
  # package figures carry their own complete theme (e.g. blanked patient-ID axis).
  # Adding theme_mdictearly() would REPLACE it, so only nudge the base text size.
  tsz  <- reactive(ggplot2::theme(text = ggplot2::element_text(size = nz(input$fsize,13))))

  output$term_ui <- renderUI({ d <- dataset(); req(d)
    selectizeInput("terms","Terms:", choices=sort(unique(d$ae$ae_term)), multiple=TRUE,
                   options=list(placeholder="select one or more")) })
  output$soc_ui <- renderUI({ d <- dataset(); req(d)
    socs <- tryCatch(mdictearly::list_groups(d)$soc, error=function(e) NULL)
    if (is.null(socs)) return(helpText("This dataset has no CTCAE category column."))
    selectizeInput("socs","Categories:", choices=socs, multiple=TRUE,
                   options=list(placeholder="select one or more")) })
  output$dl_ui <- renderUI({ d <- dataset(); req(d)
    checkboxGroupInput("dls","Dose levels:", choices=d$meta$dose_levels,
                       selected=d$meta$dose_levels, inline=TRUE) })
  dls <- reactive(if (length(input$dls)) input$dls else NULL)

  # AE population. These are adjudicated flags supplied with the data, never
  # derived here: TEAE in particular cannot be recovered from onset dates,
  # because the standard definition also covers a pre-existing condition that
  # worsened on treatment. An option is offered only if its column is mapped.
  output$aepop_ui <- renderUI({ d <- dataset(); req(d)
    has_te <- "teae" %in% names(d$ae); has_re <- "related" %in% names(d$ae)
    ch <- c("All recorded AEs" = "all")
    if (has_te) ch <- c(ch, "Treatment-emergent (TEAE)" = "teae")
    if (has_re) ch <- c(ch, "Treatment-related (TRAE)" = "trae")
    miss <- c(if (!has_te) "teae", if (!has_re) "related")
    tagList(
      radioButtons("aepop", "AE population:", ch, selected = "all"),
      if (length(miss))
        tags$div(style="margin-top:-6px;color:#7a4a12;font-size:12px;",
                 sprintf("Not offered: no %s column in your data.",
                         paste(miss, collapse=" or ")))
      else NULL)
  })
  relonly <- reactive(identical(input$aepop, "trae"))
  ae_pop <- function(ae) {
    if (identical(input$aepop, "teae") && "teae" %in% names(ae))
      ae <- ae[ae$teae %in% TRUE, , drop = FALSE]
    ae
  }
  output$status <- renderUI({ d <- dataset(); if (is.null(d)) return(tags$em("waiting for data..."))
    tags$small(sprintf("%d patients, %d AE records, %d dose levels",
                       d$meta$n_pt, d$meta$n_ae, length(d$meta$dose_levels))) })

  # which terms the user is focusing on
  focus <- reactive({ d <- dataset(); req(d)
    switch(input$pool %||% "all",
      all   = NULL,
      terms = if (length(input$terms)) input$terms else NULL,
      soc   = if (length(input$socs)) unique(d$ae$ae_term[d$ae$soc %in% input$socs]) else NULL,
      irae  = { ir <- tryCatch(mdictearly::irae_terms(), error=function(e) NULL)
                if (is.null(ir)) NULL else intersect(unique(d$ae$ae_term), ir) }) })
  focus_label <- reactive({
    f <- focus(); if (is.null(f)) "all terms" else sprintf("%d selected term(s)", length(f)) })

  # the working dataset: population filter + AE-of-interest filter
  sub <- reactive({ d <- dataset(); req(d)
    ae <- d$ae; pt <- d$pt
    if (!is.null(dls())) { ae <- ae[ae$dose_level %in% dls(),,drop=FALSE]; pt <- pt[pt$dose_level %in% dls(),,drop=FALSE] }
    f <- focus(); if (!is.null(f)) ae <- ae[ae$ae_term %in% f,,drop=FALSE]
    ae <- ae_pop(ae)
    if (!nrow(ae)) return(NULL)
    mdictearly::as_ae_data(ae, pt, dose_levels = dls() %||% d$meta$dose_levels) })
  # domain B ignores the AE-of-interest filter on purpose
  sub_all <- reactive({ d <- dataset(); req(d)
    if (is.null(dls())) return(d)
    mdictearly::as_ae_data(d$ae[d$ae$dose_level %in% dls(),,drop=FALSE],
                      d$pt[d$pt$dose_level %in% dls(),,drop=FALSE], dose_levels=dls()) })

  codehdr <- function() paste0(
    "library(mdictearly)\n\n",
    "# map your trial's columns to the schema once\n",
    "d <- as_ae_data(ae, pt)\n",
    if (!is.null(dls())) paste0("# dose levels: ", paste(dls(), collapse=", "), "\n") else "",
    if (!is.null(focus())) paste0("# AEs of interest: ", paste(utils::head(focus(),6), collapse=", "),
                                  if (length(focus())>6) ", ..." else "", "\n") else "",
    switch(input$aepop %||% "all",
           trae = "# treatment-related AEs only (supplied `related` flag)\n",
           teae = "# treatment-emergent AEs only (supplied `teae` flag)\n",
           ""))

  bar <- function(df, ttl, sub_, ylab, leg=TRUE) ggplot(df, aes(ae_term,n,fill=gl)) +
    geom_col_i(aes(tooltip=tip,data_id=key), width=.72, colour="white", linewidth=.25) +
    coord_flip() + scale_fill_manual(values=PALC(), name="Worst grade", drop=FALSE) +
    scale_y_continuous(expand=expansion(mult=c(0,.10))) +
    labs(title=ttl, subtitle=sub_, x=NULL, y=ylab) + thm() +
    theme(legend.position=if (leg) "top" else "none")

  # ---------------- A ----------------
  n_a <- reactive({ d <- sub(); req(d); N <- d$meta$n_pt
    w <- worst_tbl(d, relonly()); req(nrow(w))
    top <- w |> count(ae_term,name="patients") |> arrange(desc(patients)) |> head(nz(input$a_n,15))
    w |> filter(ae_term %in% top$ae_term) |> count(ae_term,g,name="patients") |>
      tidyr::pivot_wider(names_from=g, values_from=patients, names_prefix="G", values_fill=0) |>
      left_join(top |> rename(total=patients), by="ae_term") |>
      mutate(pct_of_N=round(100*total/N,1)) |> arrange(desc(total)) })
  f_a <- reactive({ d <- sub(); if (is.null(d)) return(msg("No AEs match the current selection."))
    N <- d$meta$n_pt
    if (input$a_how=="worst") return(mdictearly::ae_worst_grade(d, related_only=relonly()) + tsz())
    w <- worst_tbl(d, relonly()); if(!nrow(w)) return(msg("No graded AEs."))
    top <- w |> count(ae_term,name="np") |> arrange(desc(np)) |> head(nz(input$a_n,15))
    dd <- w |> filter(ae_term %in% top$ae_term) |> count(ae_term,g,name="n") |> left_join(top,by="ae_term") |>
      mutate(ae_term=factor(ae_term,levels=rev(top$ae_term)),
             gl=factor(paste0("G",pmin(g,5)),levels=names(PAL$clinical)), key=paste(ae_term,g),
             tip=sprintf("%s\nGrade %d: %d patient(s)\n%.0f%% of %d",ae_term,g,n,100*n/N,N))
    p <- bar(dd,"The toxicity profile",sprintf("Top %d terms, %d patients, %s",nrow(top),N,focus_label()),"Patients")
    if (isTRUE(input$a_lab)) p <- p + geom_text(data=top |> mutate(ae_term=factor(ae_term,levels=rev(top$ae_term))),
        aes(ae_term,np,label=sprintf("%d (%.0f%%)",np,100*np/N)), inherit.aes=FALSE, hjust=-0.12,size=3.1,colour="grey25")
    if (input$a_how!="rank_dose") return(p)
    nby <- d$pt |> count(dose_level,name="Nl")
    grd <- w |> filter(ae_term %in% top$ae_term) |> distinct(ae_term,dose_level,id) |>
      count(ae_term,dose_level,name="n") |>
      tidyr::complete(ae_term=top$ae_term, dose_level=d$meta$dose_levels, fill=list(n=0)) |>
      left_join(nby,by="dose_level") |>
      mutate(ae_term=factor(ae_term,levels=rev(top$ae_term)),
             dose_level=factor(dose_level,levels=d$meta$dose_levels), pct=n/Nl*100,
             tip=sprintf("%s\n%s: %d of %d (%.0f%%)",ae_term,dose_level,n,Nl,pct))
    p2 <- ggplot(grd,aes(dose_level,ae_term,fill=pct)) +
      geom_tile_i(aes(tooltip=tip,data_id=paste(ae_term,dose_level)),colour="white",linewidth=.7) +
      geom_text(aes(label=ifelse(n>0,n,"")),size=2.6,colour=ifelse(grd$pct>55,"white","grey25")) +
      scale_fill_gradient(low="#eef3f8",high="#1f3864",name="% at level") +
      labs(title="By dose level",subtitle="same rows, same order",x="Dose level",y=NULL) +
      thm()+theme(axis.text.y=element_blank(),axis.ticks.y=element_blank())
    patchwork::wrap_plots(p,p2,nrow=1,widths=c(1.55,1)) })
  c_a <- reactive(paste0(codehdr(), "\n",
    if (input$a_how=="worst") sprintf("ae_worst_grade(d, related_only = %s)", relonly())
    else sprintf("ae_top_terms(d, n = %d, related_only = %s%s)", nz(input$a_n,15), relonly(),
                 if (input$a_how=="rank_dose") ", by_dose = TRUE" else "")))

  # ---------------- B ----------------
  n_b <- reactive({ d <- sub_all(); req(d); gf <- nz(input$b_floor,3); N <- d$meta$n_pt
    w <- worst_tbl(d,relonly())
    top <- w |> count(ae_term,name="np") |> arrange(desc(np)) |> head(nz(input$b_n,15))
    w |> filter(g>=gf) |> count(ae_term,name="patients_at_or_above_floor") |>
      mutate(in_top_ranking=ae_term %in% top$ae_term,
             pct_of_N=round(100*patients_at_or_above_floor/N,1)) |>
      arrange(in_top_ranking, desc(patients_at_or_above_floor)) })
  f_b <- reactive({ d <- sub_all(); req(d); N <- d$meta$n_pt; gf <- nz(input$b_floor,3)
    w <- worst_tbl(d,relonly()); if(!nrow(w)) return(msg("No graded AEs."))
    top <- w |> count(ae_term,name="np") |> arrange(desc(np)) |> head(nz(input$b_n,15))
    sev <- w |> filter(g>=gf) |> count(ae_term,g,name="n")
    if (!nrow(sev)) return(msg(sprintf("No terms reached Grade %d or higher.",gf)))
    ord <- sev |> group_by(ae_term) |> summarise(np=sum(n),mx=max(g),.groups="drop") |> arrange(desc(mx),desc(np))
    hid <- setdiff(ord$ae_term, top$ae_term)
    sev <- sev |> mutate(ae_term=factor(ae_term,levels=rev(ord$ae_term)),
                         gl=factor(paste0("G",pmin(g,5)),levels=names(PAL$clinical)),key=paste("w",ae_term,g),
                         tip=sprintf("%s\nGrade %d: %d patient(s)%s",ae_term,g,n,
                                     ifelse(ae_term %in% hid,"\n** not in the frequency ranking **","")))
    pb <- bar(sev,sprintf("Severe but rare: Grade %d+",gf),
              sprintf("%d terms; %d invisible in a top-%d ranking",nrow(ord),length(hid),nrow(top)),
              sprintf("Patients with Grade %d+",gf), leg=FALSE)
    if (input$b_how=="solo") return(pb)
    dd <- w |> filter(ae_term %in% top$ae_term) |> count(ae_term,g,name="n") |>
      mutate(ae_term=factor(ae_term,levels=rev(top$ae_term)),
             gl=factor(paste0("G",pmin(g,5)),levels=names(PAL$clinical)),key=paste(ae_term,g),
             tip=sprintf("%s\nGrade %d: %d patient(s)",ae_term,g,n))
    patchwork::wrap_plots(bar(dd,"Ranked by frequency","for comparison","Patients"),pb,nrow=1,widths=c(1.1,1)) })
  c_b <- reactive(paste0(codehdr(),
    "\n# domain B ignores the AE-of-interest filter on purpose:\n",
    "# its job is to surface severe terms you did NOT select.\n",
    sprintf("ae_top_terms(d, n = %d, grade_min = %d, related_only = %s)",
            nz(input$b_n,15), nz(input$b_floor,3), relonly())))
  output$b_note <- renderUI({ d <- sub_all(); req(d); gf <- nz(input$b_floor,3)
    w <- worst_tbl(d,relonly())
    top <- w |> count(ae_term,name="np") |> arrange(desc(np)) |> head(nz(input$b_n,15))
    hid <- setdiff(unique(w$ae_term[w$g>=gf]), top$ae_term)
    if (!length(hid)) return(NULL)
    div(style="margin-top:8px;padding:9px 11px;background:#fdf4e6;border-left:3px solid #a8641a;",
        tags$b(sprintf("%d term(s) reached Grade %d+ but fall outside the top %d: ",length(hid),gf,nrow(top))),
        paste(utils::head(sort(hid),12),collapse=", ")) })

  # ---------------- C ----------------
  cdat <- reactive({ d <- sub(); req(d); gf <- nz(input$c_floor,3)
    ae <- d$ae |> filter(!is.na(grade),!is.na(dose_level))
    if (isTRUE(relonly()) && "related" %in% names(ae)) ae <- ae[ae$related %in% TRUE,]
    lv <- d$meta$dose_levels
    nby <- d$pt |> count(dose_level,name="Nl") |> mutate(dose_level=factor(dose_level,levels=lv))
    sc <- ae |> group_by(id,dose_level) |> summarise(hit=any(grade>=gf),.groups="drop") |>
      group_by(dose_level) |> summarise(nh=sum(hit),.groups="drop") |>
      mutate(dose_level=factor(dose_level,levels=lv)) |> right_join(nby,by="dose_level") |>
      mutate(nh=tidyr::replace_na(nh,0), pct=nh/Nl*100)
    per <- ae |> distinct(ae_term,dose_level,id) |> count(ae_term,dose_level,name="n")
    keep <- per |> count(ae_term,wt=n,name="tot") |> arrange(desc(tot)) |> head(nz(input$c_n,12))
    grd <- per |> filter(ae_term %in% keep$ae_term) |> mutate(dose_level=factor(dose_level,levels=lv)) |>
      tidyr::complete(ae_term=keep$ae_term,dose_level=factor(lv,levels=lv),fill=list(n=0)) |>
      left_join(nby,by="dose_level") |> mutate(pct=n/Nl*100, ae_term=factor(ae_term,levels=rev(keep$ae_term)))
    list(sc=sc, grd=grd, gf=gf) })
  n_c <- reactive({ x <- cdat(); req(x)
    x$grd |> transmute(ae_term=as.character(ae_term), dose_level=as.character(dose_level),
                       patients=n, N_at_level=Nl, pct=round(pct,1)) |> arrange(ae_term, dose_level) })
  f_c <- reactive({ d <- sub(); if (is.null(d)) return(msg("No AEs match the current selection."))
    x <- cdat(); sc <- x$sc; grd <- x$grd
    sc$tip <- sprintf("%s\n%d of %d (%.0f%%) had a Grade %d+ AE",sc$dose_level,sc$nh,sc$Nl,sc$pct,x$gf)
    p1 <- ggplot(sc,aes(dose_level,pct)) +
      geom_col_i(aes(tooltip=tip,data_id=dose_level),width=.66,fill="#4a6b8a") +
      scale_y_continuous(labels=function(v)paste0(v,"%"),expand=c(0,0),limits=c(0,max(sc$pct,1)*1.2+6)) +
      labs(title=sprintf("Patients with at least one Grade %d+ AE, by dose level",x$gf),x=NULL,y="% patients") +
      thm()+theme(axis.text.x=if(input$c_how=="score") element_text() else element_blank())
    if (input$c_how=="score") return(p1)
    grd$tip <- sprintf("%s\n%s: %d of %d (%.0f%%)",grd$ae_term,grd$dose_level,grd$n,grd$Nl,grd$pct)
    p2 <- ggplot(grd,aes(dose_level,ae_term,fill=pct)) +
      geom_tile_i(aes(tooltip=tip,data_id=paste(ae_term,dose_level)),colour="white",linewidth=.8) +
      geom_text(aes(label=ifelse(n>0,n,"")),size=2.8,colour=ifelse(grd$pct>55,"white","grey20")) +
      scale_fill_gradient(low="#eef3f8",high="#1f3864",name="% at level") +
      labs(title="Term by dose level",x="Dose level",y=NULL)+thm()
    if (input$c_how=="grid") return(p2)
    patchwork::wrap_plots(p1,p2,ncol=1,heights=c(1,2.1)) })
  c_c <- reactive(paste0(codehdr(), "\n",
    sprintf("ae_top_terms(d, n = %d, by_dose = TRUE, related_only = %s)\n", nz(input$c_n,12), relonly()),
    sprintf("# per-level summary: %% of patients with >= 1 Grade %d AE\n", nz(input$c_floor,3))))

  # ---------------- D ----------------
  output$d_sel <- renderUI({ d <- sub(); req(d)
    socs <- tryCatch(mdictearly::list_groups(d)$soc, error=function(e) NULL)
    ch <- if (is.null(socs)) sort(unique(d$ae$ae_term)) else c(socs, sort(unique(d$ae$ae_term)))
    selectInput("d_term","Toxicity or category:",choices=ch) })
  f_d <- reactive({ d <- sub(); if (is.null(d)) return(msg("No AEs match the current selection."))
    req(input$d_term)
    socs <- tryCatch(mdictearly::list_groups(d)$soc, error=function(e) NULL)
    p <- if (!is.null(socs) && input$d_term %in% socs)
      mdictearly::ae_grade_by_cycle(d, soc=input$d_term, max_cycle=nz(input$d_mc,6), related_only=relonly())
    else mdictearly::ae_grade_by_cycle(d, terms=input$d_term, max_cycle=nz(input$d_mc,6), related_only=relonly())
    p + tsz() })
  n_d <- reactive({ d <- sub(); req(d, input$d_term)
    a <- d$ae; hit <- a$ae_term == input$d_term
    if ("soc" %in% names(a)) hit <- hit | (a$soc %in% input$d_term)
    a[hit & !is.na(a$cycle) & a$cycle <= nz(input$d_mc,6), , drop=FALSE] |>
      group_by(dose_level,cycle,id) |> summarise(worst=max(grade,na.rm=TRUE),.groups="drop") |>
      count(dose_level,cycle,worst,name="patients") |> arrange(dose_level,cycle,worst) })
  c_d <- reactive(paste0(codehdr(),"\n",
    sprintf('ae_grade_by_cycle(d, terms = "%s", max_cycle = %d, related_only = %s)',
            input$d_term %||% "", nz(input$d_mc,6), relonly())))

  # ---------------- E ----------------
  output$e_sel <- renderUI({ d <- sub(); req(d)
    tms <- d$ae |> filter(!is.na(grade)) |> count(ae_term,sort=TRUE) |> pull(ae_term)
    selectInput("e_term","Toxicity:",choices=tms) })
  f_e <- reactive({ d <- sub(); if (is.null(d)) return(msg("No AEs match the current selection."))
    if (input$e_how=="table") return(msg("See 'The numbers behind it' tab."))
    req(input$e_term)
    if (!"cycle" %in% names(d$ae) || all(is.na(d$ae$cycle))) return(msg("This dataset has no cycle column."))
    tr <- d$ae |> filter(ae_term==input$e_term,!is.na(cycle),cycle>=1,cycle<=12,!is.na(grade))
    if (isTRUE(relonly()) && "related" %in% names(tr)) tr <- tr[tr$related %in% TRUE,]
    if (!nrow(tr)) return(msg("No events for this toxicity."))
    tr <- tr |> group_by(id,dose_level,cycle) |> summarise(g=max(grade),.groups="drop")
    ids <- tr |> group_by(id,dose_level) |> summarise(fc=min(cycle),wg=max(g),.groups="drop") |>
      arrange(factor(dose_level,levels=d$meta$dose_levels),fc,desc(wg))
    tr <- tr |> mutate(id=factor(id,levels=rev(ids$id)),dose_level=factor(dose_level,levels=d$meta$dose_levels))
    if (isTRUE(input$e_coll)) { tr$band <- factor(ifelse(tr$g>=3,"G3+",paste0("G",tr$g)),levels=c("G1","G2","G3+"))
      pal <- c(G1="#dbe7f3",G2=unname(PALC()["G2"]),`G3+`=unname(PALC()["G3"]))
    } else { tr$band <- factor(paste0("G",pmin(tr$g,5)),levels=names(PAL$clinical)); pal <- PALC() }
    tr$tip <- sprintf("Cycle %d\nWorst grade: %d",tr$cycle,tr$g)
    ggplot(tr,aes(factor(cycle),id,fill=band)) +
      geom_tile_i(aes(tooltip=tip,data_id=paste(id,cycle)),colour="white",linewidth=.9) +
      facet_grid(dose_level~.,scales="free_y",space="free_y",switch="y") +
      scale_fill_manual(values=pal,name="Worst grade in cycle",drop=FALSE) +
      scale_x_discrete(labels=function(b)paste0("C",b)) +
      labs(title=paste0("Duration and recurrence: ",input$e_term),
           subtitle=sprintf("%d affected patient(s); blank = no event that cycle",length(unique(tr$id))),
           x="Cycle",y=NULL) +
      thm()+theme(axis.text.y=element_blank(),axis.ticks.y=element_blank(),legend.position="top",
                  strip.placement="outside",strip.text.y.left=element_text(angle=0,size=8)) })
  n_e <- reactive({ d <- sub(); req(d)
    as.data.frame(unclass(mdictearly::ae_term_summary(d, n=25, related_only=relonly()))) })
  c_e <- reactive(paste0(codehdr(),"\n",
    sprintf("ae_term_summary(d, n = 25, related_only = %s)\n", relonly()),
    "# per-patient trajectory for one term is built from d$ae:\n",
    sprintf('subset(d$ae, ae_term == "%s")', input$e_term %||% "")))

  # ---------------- F ----------------
  fdat <- reactive({ d <- sub(); req(d)
    if (input$f_who=="mod" && "mod_type" %in% names(d$ae)) {
      keep <- unique(d$ae$id[d$ae$mod_type %in% c("reduction","interruption","discontinuation")])
      if (!length(keep)) return(NULL)
      return(mdictearly::as_ae_data(d$ae[d$ae$id %in% keep,,drop=FALSE],
                               d$pt[d$pt$id %in% keep,,drop=FALSE], dose_levels=d$meta$dose_levels)) }
    d })
  f_f <- reactive({ dd <- fdat(); if (is.null(dd)) return(msg("No recorded dose modifications in this selection."))
    mdictearly::ae_swimmer(dd, label=input$f_lab %||% "none", dose_state=TRUE,
                      related_only=relonly(), dose_levels=dls(),
                      base_size=nz(input$fsize,13)) })
  n_f <- reactive({ dd <- fdat(); req(dd)
    dd$ae |> filter(mod_type %in% c("reduction","interruption","discontinuation")) |>
      count(dose_level, mod_type, name="events") |> arrange(dose_level, mod_type) })
  c_f <- reactive(paste0(codehdr(),"\n",
    sprintf('ae_swimmer(d, label = "%s", dose_state = TRUE, related_only = %s)',
            input$f_lab %||% "none", relonly())))

  # ---------------- G ----------------
  output$g_body <- renderUI(div(style="padding:14px 16px;background:#fdf4e6;border-left:4px solid #a8641a;",
    tags$b("This domain needs dosing records, which the current dataset does not contain."),
    tags$p(style="margin-top:8px;",
      "Relative dose intensity is delivered dose divided by intended dose. It needs one row per ",
      "administration - patient, date and dose given - alongside each patient's assigned starting dose."),
    tags$p("The threshold for flagging under-delivery is a parameter you set, not a fixed value."),
    tags$p(style="color:#7a4a12;", tags$em(
      "This is itself the point: a figure can only be required if the data beneath it are collected."))))

  # ---------------- H ----------------
  f_h <- reactive({ d <- sub(); if (is.null(d)) return(msg("No AEs match the current selection."))
    mdictearly::ae_heatmap(d, max_cycle=nz(input$h_mc,10), dose_levels=dls(), related_only=relonly()) + tsz() })
  n_h <- reactive({ d <- sub(); req(d)
    d$ae |> filter(!is.na(cycle), cycle<=nz(input$h_mc,10)) |>
      group_by(id,dose_level,cycle) |> summarise(worst_grade=max(grade,na.rm=TRUE),.groups="drop") |>
      arrange(dose_level,id,cycle) })
  c_h <- reactive(paste0(codehdr(),"\n",
    sprintf("ae_heatmap(d, max_cycle = %d, related_only = %s)", nz(input$h_mc,10), relonly())))

  # ---------------- I ----------------
  idat <- reactive({ d <- sub(); req(d)
    if (!"cycle" %in% names(d$ae) || all(is.na(d$ae$cycle))) return(NULL)
    CYC <- 21; pt <- d$pt
    dur <- if ("trt_duration_day" %in% names(pt) && any(!is.na(pt$trt_duration_day))) pt$trt_duration_day else pt$n_cycles*CYC
    pt$off <- pmax(ifelse(is.na(dur),CYC,dur),CYC)
    grid <- pt |> select(id,dose_level,off) |> mutate(ncyc=pmax(round(off/CYC),1)) |>
      tidyr::uncount(ncyc,.id="cycle") |> mutate(days=pmin(CYC,pmax(off-(cycle-1)*CYC,0))) |> filter(days>0)
    cw <- d$ae |> filter(!is.na(cycle),cycle>=1,!is.na(grade)) |> group_by(id,cycle) |> summarise(g=max(grade),.groups="drop")
    grid |> left_join(cw,by=c("id","cycle")) |>
      mutate(g=tidyr::replace_na(g,0),
             state=factor(c("No AE","Grade 1","Grade 2","Grade 3+")[pmin(g,3)+1],levels=names(SCOL))) |>
      group_by(id,dose_level,state) |> summarise(days=sum(days),.groups="drop") |> filter(days>0) })
  n_i <- reactive({ if (input$i_how=="burden") { d <- sub(); req(d)
      return(as.data.frame(unclass(mdictearly::ae_summary(d, related_only=relonly())))) }
    per <- idat(); req(per); per |> arrange(dose_level,id,state) })
  f_i <- reactive({ d <- sub(); if (is.null(d)) return(msg("No AEs match the current selection."))
    if (input$i_how=="burden") {
      w <- suppressWarnings(as.numeric(c(input$w1,input$w2,input$w3,input$w4)))
      if (length(w)!=4 || anyNA(w)) w <- c(1,1,2,2)
      return(mdictearly::ae_burden(d, related_only=relonly(), style="dots", top_metric="g3plus", weights=w) ) }
    per <- idat(); if (is.null(per)) return(msg("This dataset has no cycle column."))
    if ((input$i_view %||% "pt")=="pt") {
      tot <- per |> group_by(id) |> summarise(t=sum(days),.groups="drop") |> arrange(t)
      pp <- per |> mutate(id=factor(id,levels=tot$id)) |> left_join(tot,by="id") |>
        mutate(tip=sprintf("%s: %d days (%.0f%% of %d)",state,days,100*days/t,t))
      ggplot(pp,aes(days,id,fill=state)) + geom_col_i(aes(tooltip=tip,data_id=paste(id,state)),width=.82) +
        scale_fill_manual(values=SCOL,name=NULL) + scale_x_continuous(expand=expansion(mult=c(0,.02))) +
        labs(title="Time on treatment, by worst grade in each cycle",
             subtitle="One row per patient, ordered by time on study. No severity weighting applied",
             x="Days from treatment start",y=NULL) +
        thm()+theme(axis.text.y=element_blank(),axis.ticks.y=element_blank(),legend.position="top")
    } else {
      agg <- per |> group_by(dose_level,state) |> summarise(days=sum(days),.groups="drop") |>
        group_by(dose_level) |> mutate(pct=days/sum(days)*100) |> ungroup() |>
        mutate(dose_level=factor(dose_level,levels=d$meta$dose_levels),
               tip=sprintf("%s\n%s: %.0f%% of patient-time",dose_level,state,pct))
      ggplot(agg,aes(dose_level,pct,fill=state)) + geom_col_i(aes(tooltip=tip,data_id=paste(dose_level,state)),width=.7) +
        scale_fill_manual(values=SCOL,name=NULL) + scale_y_continuous(labels=function(v)paste0(v,"%"),expand=c(0,0)) +
        labs(title="Share of treatment time in each state, by dose level",x="Dose level",y="% of patient-time") +
        thm()+theme(legend.position="top") } })
  c_i <- reactive(if (input$i_how=="burden")
      paste0(codehdr(),"\n",
        sprintf("# Grade 5 is excluded: death has no duration\nae_burden(d, weights = c(%s), style = \"dots\", related_only = %s)",
                paste(c(nz(input$w1,1),nz(input$w2,1),nz(input$w3,2),nz(input$w4,2)),collapse=", "), relonly()))
    else paste0(codehdr(),
      "\n# days at each worst grade, by cycle - no severity weighting\n",
      "# (computed from d$ae and d$pt; see the Numbers tab for the values)\n"))

  observeEvent(input$w_alt, { v <- c(1,1,2,2.5)
    for (i in 1:4) updateNumericInput(session, paste0("w",i), value=v[i]) })

  # ---------------- wiring ----------------
  FIGS <- list(a=list(f_a,n_a,c_a,5.6), b=list(f_b,n_b,c_b,5.6), c=list(f_c,n_c,c_c,6.0),
               d=list(f_d,n_d,c_d,5.2), e=list(f_e,n_e,c_e,5.6), f=list(f_f,n_f,c_f,7.0),
               h=list(f_h,n_h,c_h,7.4), i=list(f_i,n_i,c_i,5.8))
  for (key in names(FIGS)) local({
    k <- key; fig <- FIGS[[k]][[1]]; num <- FIGS[[k]][[2]]; cod <- FIGS[[k]][[3]]; ht <- FIGS[[k]][[4]]
    use_gi <- function() isTRUE(input$interactive) && HAS_GI
    output[[paste0("ui_p_",k)]] <- renderUI({
      if (use_gi()) ggiraph::girafeOutput(paste0("p_",k), height=paste0(ht*96+40,"px"))
      else plotOutput(paste0("ps_",k), height=paste0(ht*96+40,"px"))
    })
    if (HAS_GI) output[[paste0("p_",k)]] <- ggiraph::renderGirafe(gira(fig(),h=ht))
    output[[paste0("ps_",k)]] <- renderPlot(fig(), res=96)
    output[[paste0("n_",k)]] <- DT::renderDT({ x <- tryCatch(num(), error=function(e) NULL); req(x)
      DT::datatable(x, rownames=FALSE, options=list(pageLength=15, scrollX=TRUE)) })
    output[[paste0("c_",k)]] <- renderText(cod())
    output[[paste0("dl_",k)]] <- downloadHandler(
      filename=function() paste0("mdictearly_domain_",toupper(k),"_",Sys.Date(),".png"),
      content=function(file) ggsave(file, fig(), width=11, height=ht+1, dpi=300, bg="white"))
    output[[paste0("dlcsv_",k)]] <- downloadHandler(
      filename=function() paste0("mdictearly_domain_",toupper(k),"_numbers_",Sys.Date(),".csv"),
      content=function(file) utils::write.csv(num(), file, row.names=FALSE))
  })

  output$data_check <- renderUI({ d <- dataset()
    if (is.null(d)) return(div(style="padding:12px;background:#fdf4e6;","Load data to begin."))
    fig <- tryCatch(mdictearly::available_figures(d), error=function(e) NULL)
    ok <- if (is.null(fig)) character() else names(fig)[unlist(fig)]
    no <- if (is.null(fig)) character() else names(fig)[!unlist(fig)]
    div(style="padding:12px 14px;background:#eef3f8;border-left:4px solid #2e75b6;margin-bottom:12px;",
      tags$b(sprintf("%d patients, %d AE records, %d dose levels.",
                     d$meta$n_pt, d$meta$n_ae, length(d$meta$dose_levels))),
      if ("dlt" %in% names(d$ae) && any(d$ae$dlt %in% TRUE)) {
        dd <- d$ae[d$ae$dlt %in% TRUE, , drop = FALSE]
        by <- table(factor(unique(dd[, c("id","dose_level")])$dose_level,
                           levels = d$meta$dose_levels))
        tags$div(style="margin-top:6px;font-size:13px;",
          tags$b(sprintf("%d events in %d patients adjudicated as DLTs: ",
                         sum(d$ae$dlt %in% TRUE), length(unique(dd$id)))),
          paste(sprintf("%s %d", names(by), as.integer(by)), collapse = ", "))
      } else NULL,
      tags$div(style="margin-top:6px;font-size:13px;",
        tags$span(style="color:#1e7a4b;", sprintf("Available: %d figure functions. ", length(ok))),
        if (length(no)) tags$span(style="color:#b32d2d;",
          sprintf("Not available without more columns: %s", paste(no, collapse=", "))) else NULL)) })
  output$schema <- DT::renderDT(DT::datatable(as.data.frame(mdictearly::ae_schema()),
                                              options=list(pageLength=12,dom="t"),rownames=FALSE))
  output$prev <- DT::renderDT({ d <- dataset(); req(d)
    DT::datatable(utils::head(d$ae,50),options=list(pageLength=10,scrollX=TRUE),rownames=FALSE) })
}
shinyApp(ui, server)
