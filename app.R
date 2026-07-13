# ══════════════════════════════════════════════════════════════════════════
# app.R — Shiny Dashboard (native plotly, deployable on shinyapps.io)
# Departure for Development
# Pakistan Overseas Labour Emigration & Workers Remittances 1971-2026
# ══════════════════════════════════════════════════════════════════════════

library(shiny)
library(shinydashboard)
library(tidyverse)
library(scales)
library(plotly)
library(leaflet)
library(DT)
library(sf)
library(RColorBrewer)

pick_first_present <- function(cols, candidates) {
  hit <- candidates[candidates %in% cols]
  if (length(hit) == 0) return(NA_character_)
  hit[1]
}
# ── Locate and source data script ────────────────────────────────────────
resolve_app_dir <- function() {
  normalize <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)
  
  candidates <- character()
  
  # Current working directory
  wd <- normalize(getwd())
  if (nzchar(wd)) candidates <- c(candidates, wd)
  
  # RStudio active document
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    ctx <- tryCatch(rstudioapi::getActiveDocumentContext(), error = function(e) NULL)
    if (!is.null(ctx) && nzchar(ctx$path)) {
      candidates <- c(candidates, normalize(dirname(ctx$path)))
    }
  }
  
  # Source file path, when available
  src_file <- tryCatch(sys.frames()[[1]]$ofile, error = function(e) NULL)
  if (!is.null(src_file) && nzchar(src_file)) {
    candidates <- c(candidates, normalize(dirname(src_file)))
  }
  
  # Search upward from each candidate for the project root
  expanded <- character()
  for (cand in unique(candidates)) {
    cur <- cand
    for (i in 1:8) {
      expanded <- c(expanded, cur)
      parent <- dirname(cur)
      if (identical(parent, cur)) break
      cur <- parent
    }
  }
  
  expanded <- unique(expanded[nzchar(expanded)])
  
  score_root <- function(d) {
    score <- 0L
    if (file.exists(file.path(d, "app.R"))) score <- score + 4L
    if (file.exists(file.path(d, "RASTA.R"))) score <- score + 4L
    if (dir.exists(file.path(d, "BEOE Data"))) score <- score + 3L
    if (dir.exists(file.path(d, "Remittances Data"))) score <- score + 3L
    if (dir.exists(file.path(d, "data", "gadm"))) score <- score + 1L
    if (file.exists(file.path(d, "data", "gadm", "pak_prov.rds"))) score <- score + 2L
    if (file.exists(file.path(d, "data", "gadm", "pak_dist.rds"))) score <- score + 2L
    score
  }
  
  if (length(expanded) == 0) return(wd)
  
  scores <- vapply(expanded, score_root, integer(1))
  best <- expanded[which.max(scores)]
  if (length(best) == 0 || is.na(best) || !nzchar(best)) wd else best
}

locate_file <- function(filename, roots, max_depth = 4) {
  roots <- unique(normalizePath(roots, winslash = "/", mustWork = FALSE))
  roots <- roots[nzchar(roots)]
  for (root in roots) {
    direct <- file.path(root, "data", "gadm", filename)
    if (file.exists(direct)) return(direct)
    
    direct2 <- file.path(root, filename)
    if (file.exists(direct2)) return(direct2)
    
    found <- tryCatch({
      hits <- list.files(root, pattern = paste0("^", gsub("([\\W])", "\\\\\\1", filename), "$"),
                         recursive = TRUE, full.names = TRUE)
      if (length(hits)) hits[[1]] else NULL
    }, error = function(e) NULL)
    if (!is.null(found) && file.exists(found)) return(found)
  }
  NULL
}

load_gadm_sf <- function(level, filename, project_root) {
  gadm_cache_dir <- file.path(project_root, "data", "gadm")
  dir.create(gadm_cache_dir, recursive = TRUE, showWarnings = FALSE)
  
  roots <- c(
    project_root,
    dirname(project_root),
    getwd(),
    normalizePath(".", winslash = "/", mustWork = FALSE)
  )
  
  candidate <- locate_file(filename, roots)
  if (!is.null(candidate)) {
    obj <- tryCatch(readRDS(candidate), error = function(e) NULL)
    if (inherits(obj, "sf") && nrow(obj) > 0) return(obj)
  }
  
  if (requireNamespace("geodata", quietly = TRUE)) {
    obj <- tryCatch(
      sf::st_as_sf(geodata::gadm(country = "PAK", level = level, path = gadm_cache_dir)),
      error = function(e) NULL
    )
    if (inherits(obj, "sf") && nrow(obj) > 0) {
      try(saveRDS(obj, file.path(gadm_cache_dir, filename)), silent = TRUE)
      return(obj)
    }
  }
  
  NULL
}

app_dir <- resolve_app_dir()
rasta_app_dir <- app_dir
source(file.path(app_dir, "RASTA.R"), local = FALSE)


# ══════════════════════════════════════════════════════════════════════════
# COLOURS
# ══════════════════════════════════════════════════════════════════════════

C_BLUE   <- "#1B3A6B"
C_GOLD   <- "#C8932A"
C_GREEN  <- "#2E7D5E"
C_RED    <- "#B83232"
C_PURPLE <- "#7B5EA7"
C_GREY   <- "#AAAAAA"

skill_pal <- c(
  "Highly Qualified" = C_BLUE,   "Highly Skilled" = C_GREEN,
  "Skilled"          = C_GOLD,   "Semi-Skilled"   = C_RED,
  "Unskilled"        = C_PURPLE
)

region_pal <- c(
  "GCC"           = C_BLUE,   "Europe"        = C_GREEN,
  "EU"            = "#4CAF82","North America" = C_GOLD,
  "Asia"          = C_PURPLE, "Oceania"       = "#E8A44A",
  "Africa"        = C_RED,    "Other"         = C_GREY
)

decade_pal <- c(
  "1973-1984" = "#d73027", "1985-1994" = "#f46d43",
  "1995-2004" = "#fdae61", "2005-2014" = "#74add1",
  "2015-2025" = "#313695"
)

# ══════════════════════════════════════════════════════════════════════════
# PLOTLY HELPERS
# ══════════════════════════════════════════════════════════════════════════

base_layout <- function(p, xlab=NULL, ylab=NULL) {
  p %>% layout(
    xaxis  = list(title=list(text=xlab,font=list(size=11)),
                  tickfont=list(size=10), gridcolor="#EBEBEB", zeroline=FALSE),
    yaxis  = list(title=list(text=ylab,font=list(size=11)),
                  tickfont=list(size=10), gridcolor="#EBEBEB", zeroline=FALSE),
    paper_bgcolor="#FFFFFF", plot_bgcolor="#FFFFFF",
    font   = list(family="Helvetica Neue, Arial, sans-serif", size=11),
    margin = list(l=60, r=20, t=30, b=60),
    legend = list(font=list(size=10), bgcolor="rgba(255,255,255,0.8)",
                  bordercolor="#EBEBEB", borderwidth=1),
    hoverlabel = list(bgcolor="white", font=list(size=11),
                      bordercolor="#CCCCCC")
  )
}

empty_plot <- function(msg="No data for selected filters") {
  plot_ly() %>% layout(
    xaxis=list(visible=FALSE), yaxis=list(visible=FALSE),
    annotations=list(list(text=msg, showarrow=FALSE,
                          xref="paper", yref="paper", x=0.5, y=0.5,
                          font=list(size=14, color="#888")))
  )
}

# ══════════════════════════════════════════════════════════════════════════
# CSS
# ══════════════════════════════════════════════════════════════════════════

css <- "
body{background:#F7F7F5;font-family:'Helvetica Neue',Arial,sans-serif;color:#2C2C2C;}
.main-header .logo{background:#1B3A6B;font-size:15px;font-weight:600;}
.main-header .navbar,.main-sidebar{background:#1B3A6B;}
.main-header .navbar .sidebar-toggle{color:#fff;}
.main-sidebar .sidebar-menu>li>a{color:#D0D8E8;font-size:12px;border-left:3px solid transparent;padding:9px 15px;}
.main-sidebar .sidebar-menu>li.active>a,
.main-sidebar .sidebar-menu>li>a:hover{color:#fff;background:#142F5A;border-left:3px solid #C8932A;}
.box{border-radius:4px;border-top:3px solid #1B3A6B;box-shadow:0 1px 4px rgba(0,0,0,.08);background:#fff;}
.box.box-primary{border-top-color:#1B3A6B;}.box.box-success{border-top-color:#2E7D5E;}
.box.box-warning{border-top-color:#C8932A;}.box.box-danger{border-top-color:#B83232;}
.box.box-purple{border-top-color:#7B5EA7;}
.box-header .box-title{font-size:11px;font-weight:700;color:#1B3A6B;text-transform:uppercase;letter-spacing:.5px;}
.small-box{border-radius:4px;}.small-box h3{font-size:24px;font-weight:600;}
.small-box p{font-size:11px;}
.content-wrapper{background:#F7F7F5;}
.note-box{background:#EEF2F8;border-left:3px solid #1B3A6B;padding:8px 12px;
           font-size:11px;color:#444;margin-bottom:10px;border-radius:0 3px 3px 0;}
label{font-size:10px;font-weight:700;color:#D0D8E8;text-transform:uppercase;letter-spacing:.5px;}
.irs--shiny .irs-bar{background:#C8932A;border-top:1px solid #C8932A;border-bottom:1px solid #C8932A;}
.irs--shiny .irs-handle{background:#fff;border:2px solid #C8932A;}
.irs--shiny .irs-from,.irs--shiny .irs-to,.irs--shiny .irs-single{background:#1B3A6B;font-size:9px;}
table.dataTable thead th{background:#1B3A6B;color:#fff;font-size:11px;font-weight:600;}
table.dataTable tbody tr:hover{background:#EEF2F8 !important;}
.nav-tabs-custom>.nav-tabs>li.active{border-top-color:#C8932A;}
"

# ══════════════════════════════════════════════════════════════════════════
# UI
# ══════════════════════════════════════════════════════════════════════════

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title="Departure for Development", titleWidth=270),
  
  dashboardSidebar(
    width=270,
    tags$style(css),
    br(),
    tags$div(style="padding:0 15px;",
             tags$p("GLOBAL FILTERS",
                    style="color:#A0B0C8;font-size:10px;font-weight:700;letter-spacing:1px;margin-bottom:8px;"),
             sliderInput("yr","Year Range", min=1971, max=Latest,
                         value=c(1981,Latest), sep="", ticks=FALSE),
             selectInput("prov_sel","Province",
                         choices=c("All Provinces"="all",
                                   setNames(names(province_labels), province_labels)),
                         selected="all"),
             selectInput("channel_sel","Registration Channel",
                         choices=c("Total"="total","BE&OE"="beoec","OEC"="oec"),
                         selected="total"),
             tags$hr(style="border-color:#2A4F85;margin:12px 0;"),
             tags$p("BE&OE = Bureau of Emigration & Overseas Employment. OEC = Overseas Employment Corporation.",
                    style="color:#8099BB;font-size:10px;line-height:1.5;")
    ),
    br(),
    sidebarMenu(id="tabs",
                menuItem("Overview",         tabName="overview",  icon=icon("chart-line")),
                menuItem("By Skill Group",   tabName="skill",     icon=icon("layer-group")),
                menuItem("By Province",      tabName="province",  icon=icon("map")),
                menuItem("By District",      tabName="district",  icon=icon("map-marker-alt")),
                menuItem("Remittances",      tabName="remit",     icon=icon("dollar-sign")),
                menuItem("Cross-Analysis",   tabName="cross",     icon=icon("project-diagram")),
                menuItem("Advanced Charts",  tabName="advanced",  icon=icon("chart-bar")),
                menuItem("Policy & Equity",  tabName="policy",    icon=icon("balance-scale")),
                menuItem("Shocks & Scenarios", tabName="dynamics", icon=icon("chart-line")),
                menuItem("Data Tables",      tabName="tables",    icon=icon("table"))
    )
  ),
  dashboardBody(tabItems(
    
    # ── OVERVIEW ──────────────────────────────────────────────────────
    tabItem("overview",
            fluidRow(
              valueBoxOutput("vb_workers", width=3),
              valueBoxOutput("vb_peak",    width=3),
              valueBoxOutput("vb_rem",     width=3),
              valueBoxOutput("vb_yield",   width=3)
            ),
            fluidRow(column(12, div(class="note-box",
                                    "Registered overseas workers from BE&OE, Government of Pakistan.
         Remittances from State Bank of Pakistan (SBP). Coverage 1971-2026.
         2026 data is partial. Remittances in Million USD on July-June fiscal year basis."))),
            fluidRow(
              box("Annual Emigration Trend", width=8, status="primary",
                  plotlyOutput("p_trend", height="320px")),
              box("Year-on-Year Growth Rate", width=4, status="primary",
                  plotlyOutput("p_yoy", height="320px"))
            ),
            fluidRow(
              box("Emigration by Era: Summary Statistics",
                  width=12, status="primary", DTOutput("dt_era"))
            )
    ),
    
    # ── SKILL ─────────────────────────────────────────────────────────
    tabItem("skill",
            fluidRow(column(12, div(class="note-box",
                                    "Highly Qualified = professionals/managers/engineers. Highly Skilled = technicians/supervisors.
         Skilled = tradespeople. Semi-Skilled = operators/drivers. Unskilled = labourers/domestic workers."))),
            fluidRow(
              box("Skill Composition Over Time (% share)", width=8, status="primary",
                  plotlyOutput("p_skill_pct", height="330px")),
              box("Skilled vs Unskilled Ratio", width=4, status="success",
                  plotlyOutput("p_skill_ratio", height="330px"),
                  footer=tags$p("Ratio = (Highly Qualified + Highly Skilled + Skilled) ÷ Unskilled.
                           Above 1.0 = skilled workers outnumber unskilled.",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            ),
            fluidRow(
              box("Absolute Volumes by Skill Group", width=12, status="primary",
                  plotlyOutput("p_skill_abs", height="320px"))
            )
    ),
    
    # ── PROVINCE ──────────────────────────────────────────────────────
    tabItem("province",
            fluidRow(column(12, div(class="note-box",
                                    "Province data 1981-2026, BE&OE channel only.
         OEC workers registered centrally are not disaggregated by province."))),
            fluidRow(
              box("Annual Emigration by Province", width=8, status="primary",
                  plotlyOutput("p_prov_trend", height="330px")),
              box("Province Share of Total", width=4, status="warning",
                  plotlyOutput("p_prov_share", height="330px"))
            ),
            fluidRow(
              box("Cumulative Workers by Province", width=6, status="primary",
                  plotlyOutput("p_prov_cum", height="300px")),
              box("COVID Recovery Index (2019 = 100)", width=6, status="danger",
                  plotlyOutput("p_prov_covid", height="300px"),
                  footer=tags$p("Index 100 = 2019 pre-COVID baseline. Above 100 = full recovery.",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            )
    ),
    
    # ── DISTRICT ──────────────────────────────────────────────────────
    tabItem("district",
            fluidRow(column(12, div(class="note-box",
                                    "District data 1981-2026. GADM 4.1 boundaries. Click any district for details.
         COVID drop % and recovery index compare 2020 and Latest to 2019 baseline.
         Growth % compares Latest to 2014."))),
            fluidRow(
              column(4,
                     box("Map Variable", width=NULL, status="primary",
                         selectInput("map_var", NULL,
                                     choices=c(
                                       "Cumulative workers (1981-2026)" = "total_workers",
                                       "Recent workers (2019-Latest)"     = "recent_workers",
                                       "COVID drop % (2019-2020)"       = "covid_drop_pct",
                                       "Recovery index (Latest vs 2019)"  = "recovery_idx",
                                       "Growth % (2014-Latest)"           = "growth_pct"),
                                     selected="total_workers")),
                     box("Top 15 Districts by Total Workers", width=NULL, status="primary",
                         DTOutput("dt_top_dist"))
              ),
              column(8,
                     box("District Emigration Map", width=NULL, status="primary",
                         leafletOutput("map_leaflet", height="560px"))
              )
            )
    ),
    
    # ── REMITTANCES ───────────────────────────────────────────────────
    tabItem("remit",
            fluidRow(
              valueBoxOutput("vb_rem_peak",   width=3),
              valueBoxOutput("vb_fy2024",     width=3),
              valueBoxOutput("vb_top_src",    width=3),
              valueBoxOutput("vb_gcc_share",  width=3)
            ),
            fluidRow(column(12, div(class="note-box",
                                    "State Bank of Pakistan remittances. Million USD.
         Fiscal year July-June. FY1973 and FY2026 are partial years."))),
            fluidRow(
              box("Total Remittances (Billion USD)", width=8, status="primary",
                  plotlyOutput("p_rem_trend", height="300px")),
              box("Annual Growth Rate", width=4, status="primary",
                  plotlyOutput("p_rem_yoy", height="300px"))
            ),
            fluidRow(
              box("Remittances by Region — Stacked", width=6, status="primary",
                  plotlyOutput("p_rem_stack", height="300px")),
              box("Regional Share Over Time", width=6, status="warning",
                  plotlyOutput("p_rem_pct", height="300px"))
            ),
            fluidRow(
              box("Top Source Countries (Cumulative)", width=6, status="primary",
                  plotlyOutput("p_rem_bar", height="320px")),
              box("Monthly Inflow Heatmap (FY2000-FY2026)", width=6, status="primary",
                  plotlyOutput("p_rem_heatmap", height="320px"),
                  footer=tags$p("Months ordered Jul→Jun (fiscal year sequence). Darker = higher inflows.",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            )
    ),
    
    # ── CROSS-ANALYSIS ────────────────────────────────────────────────
    tabItem("cross",
            fluidRow(column(12, div(class="note-box",
                                    "Emigration (BE&OE calendar year) aligned with remittances (SBP fiscal year)
         by matching calendar year to same-numbered fiscal year.
         Country panel covers 15 major corridors."))),
            fluidRow(
              box("Remittances vs Emigrants: Long-Run Co-movement",
                  width=12, status="primary",
                  plotlyOutput("p_dual", height="330px"),
                  footer=tags$p("Green = remittances (left axis, Billion USD). Orange dashed = emigrants (right axis).",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            ),
            fluidRow(
              box("Remittance per Emigrant (USD)", width=6, status="success",
                  plotlyOutput("p_intensity", height="300px")),
              box("Volume vs Intensity Decomposition", width=6, status="warning",
                  plotlyOutput("p_decomp", height="300px"),
                  footer=tags$p("Blue = volume effect (more/fewer emigrants). Red = intensity effect (more/less per worker).",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            ),
            fluidRow(
              box("Skill Share vs Remittance per Emigrant", width=6, status="primary",
                  plotlyOutput("p_skill_rem", height="300px")),
              box("Remittance Yield per Emigrant by Country (2019-Latest)", width=6, status="primary",
                  plotlyOutput("p_yield", height="300px"),
                  footer=tags$p("Yield = total remittances from country ÷ total emigrants to that country.",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            )
    ),
    
    # ── ADVANCED CHARTS ───────────────────────────────────────────────
    tabItem("advanced",
            fluidRow(column(12, div(class="note-box",
                                    "Advanced analytical charts integrating emigration, remittances, district,
         and country-level data for deeper structural insights."))),
            fluidRow(
              box("8-Year Rolling Correlation: Emigrants vs Remittances",
                  width=6, status="primary",
                  plotlyOutput("p_roll_corr", height="300px"),
                  footer=tags$p("When correlation falls, remittances decouple from emigration flows
                           — existing diaspora stock dominates over new outflows.",
                                style="font-size:10px;color:#666;margin:4px 0 0;")),
              box("Country Bubble: Volume vs Value vs Yield (2019-Latest)",
                  width=6, status="primary",
                  plotlyOutput("p_bubble", height="380px"),
                  footer=tags$p("X = avg annual emigrants. Y = avg annual remittances.
                           Bubble size = remittance yield per emigrant (USD).",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            ),
            fluidRow(
              box("Remittance Country Rankings Over Time (Bump Chart)",
                  width=6, status="warning",
                  plotlyOutput("p_bump", height="320px"),
                  footer=tags$p("Rank 1 = largest remittance source country each year.",
                                style="font-size:10px;color:#666;margin:4px 0 0;")),
              box("District Emigration Concentration (Lorenz Curve)",
                  width=6, status="info",
                  plotlyOutput("p_lorenz", height="320px"),
                  footer=tags$p("Curve below diagonal = emigration concentrated in fewer districts.
                           Perfect equality = diagonal line.",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            ),
            fluidRow(
              box("District Typology & Policy Priority",
                  width=6, status="success",
                  plotlyOutput("p_district_typology", height="420px"),
                  footer=tags$p("Quadrant analysis of scale and recovery. Median lines split districts into four policy groups.",
                                style="font-size:10px;color:#666;margin:4px 0 0;")),
              box("Corridor Intelligence & Stability",
                  width=6, status="warning",
                  DTOutput("dt_corridor_intel"),
                  footer=tags$p("Corridors ranked by volume, value, yield and stability.",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            ),
            fluidRow(
              box("Top 20 Districts: COVID Recovery Index (Latest vs 2019)",
                  width=12, status="danger",
                  plotlyOutput("p_dist_recovery", height="360px"),
                  footer=tags$p("Districts with at least 100 recent workers shown.
                           Index 100 = 2019 pre-COVID baseline.",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            )
    ),
    
    # ── POLICY & EQUITY ────────────────────────────────────────────────
    tabItem("policy",
            fluidRow(column(12, div(class="note-box",
                                    "Policy prioritization blends district volume, recovery, and growth. Concentration metrics summarise inequality across districts and corridors."))),
            fluidRow(
              box("District Policy Priority Index", width=6, status="primary",
                  plotlyOutput("p_policy_priority", height="360px"),
                  footer=tags$p("Higher scores indicate a stronger case for policy attention.",
                                style="font-size:10px;color:#666;margin:4px 0 0;")),
              box("Top Priority Districts", width=6, status="success",
                  DTOutput("dt_policy_priority"))
            ),
            fluidRow(
              box("Inequality & Concentration Report", width=6, status="info",
                  DTOutput("dt_concentration_report")),
              box("Concentration Shares", width=6, status="warning",
                  plotlyOutput("p_concentration_shares", height="360px"),
                  footer=tags$p("Large shares signal stronger spatial or corridor concentration.",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            )
    ),
    
    # ── SHOCKS & SCENARIOS ─────────────────────────────────────────────
    tabItem("dynamics",
            fluidRow(column(12, div(class="note-box",
                                    "Decomposition separates remittance change into volume and intensity effects. Shock analysis compares pre- and post-event windows around major shocks. Forecasts show conservative, baseline, and optimistic paths."))),
            fluidRow(
              box("Remittance Decomposition", width=6, status="primary",
                  plotlyOutput("p_decomp_ext", height="360px"),
                  footer=tags$p("Blue = volume effect. Red = intensity effect. Gold = net change.",
                                style="font-size:10px;color:#666;margin:4px 0 0;")),
              box("Structural Break & Shock Analysis", width=6, status="danger",
                  plotlyOutput("p_shock_breaks", height="360px"),
                  footer=tags$p("Indices are normalised to 2019 = 100. Dotted lines mark major shock years.",
                                style="font-size:10px;color:#666;margin:4px 0 0;"))
            ),
            fluidRow(
              box("Forecast Scenarios: Emigrants", width=6, status="success",
                  plotlyOutput("p_forecast_emig", height="330px")),
              box("Forecast Scenarios: Remittances", width=6, status="warning",
                  plotlyOutput("p_forecast_rem", height="330px"))
            ),
            fluidRow(
              box("Shock Window Summary", width=6, status="info",
                  DTOutput("dt_shock_analysis")),
              box("Forecast Assumptions & End-Year Outlook", width=6, status="primary",
                  DTOutput("dt_forecast_summary"))
            )
    ),
    # ── DATA TABLES ───────────────────────────────────────────────────
    tabItem("tables",
            fluidRow(box("Annual Emigration by Skill Group",
                         width=12, status="primary", DTOutput("dt_occ"))),
            fluidRow(box("Annual Remittances by Country (Million USD)",
                         width=12, status="primary", DTOutput("dt_rem"))),
            fluidRow(box("District Emigration Summary",
                         width=12, status="primary", DTOutput("dt_dist")))
    )
    
  ))
)

# ══════════════════════════════════════════════════════════════════════════
# SERVER
# ══════════════════════════════════════════════════════════════════════════

server <- function(input, output, session) {
  
  yr1 <- reactive(input$yr[1])
  yr2 <- reactive(input$yr[2])
  
  occ_f <- reactive({
    occ_totals %>% filter(year>=yr1(), year<=yr2())
  })
  
  prov_f <- reactive({
    df <- province_totals %>% filter(year>=yr1(), year<=yr2())
    if (input$prov_sel != "all") df <- df %>% filter(province==input$prov_sel)
    df
  })
  
  rem_f <- reactive({
    remittance_clean %>% filter(!partial_fy, fiscal_year>=yr1(), fiscal_year<=yr2())
  })
  
  rem_tot_f <- reactive({
    rem_annual_total %>% filter(!partial_fy, fiscal_year>=yr1(), fiscal_year<=yr2())
  })
  
  master_f <- reactive({
    master_panel %>% filter(year>=yr1(), year<=yr2())
  })
  
  # ── Overview value boxes ─────────────────────────────────────────────
  
  output$vb_workers <- renderValueBox({
    n <- occ_f() %>% summarise(s=sum(total,na.rm=TRUE)) %>% pull(s)
    valueBox(comma(n), paste("Registered workers",yr1(),"-",yr2()),
             color="blue", icon=NULL)
  })
  
  output$vb_peak <- renderValueBox({
    df <- occ_f()
    if (nrow(df)==0) return(valueBox("N/A","Peak year",color="yellow",icon=NULL))
    pk <- df %>% slice_max(total, n=1, with_ties=FALSE)
    valueBox(paste0(pk$year," (",comma(pk$total),")"),
             "Peak emigration year", color="yellow", icon=NULL)
  })
  
  output$vb_rem <- renderValueBox({
    n <- rem_tot_f() %>% summarise(s=sum(total_billion_usd,na.rm=TRUE)) %>% pull(s)
    valueBox(paste0("$",round(n,1),"B"),
             paste("Total remittances",yr1(),"-",yr2()),
             color="green", icon=NULL)
  })
  
  output$vb_yield <- renderValueBox({
    df <- master_f()
    avg <- if (nrow(df)>0) mean(df$rem_per_emigrant, na.rm=TRUE) else NA_real_
    valueBox(if(is.finite(avg)) paste0("$",comma(round(avg))) else "N/A",
             "Avg USD remitted per emigrant", color="purple", icon=NULL)
  })
  
  # ── Overview plots ───────────────────────────────────────────────────
  
  output$p_trend <- renderPlotly({
    df <- occ_f()
    if (nrow(df)==0) return(empty_plot())
    plot_ly(df, x=~year, y=~total, type="scatter", mode="lines",
            line=list(color=C_BLUE, width=2.5),
            fill="tozeroy", fillcolor=paste0(C_BLUE,"18"),
            hovertemplate="Year: %{x}<br>Workers: %{y:,.0f}<extra></extra>") %>%
      base_layout(ylab="Registered workers")
  })
  
  output$p_yoy <- renderPlotly({
    df <- occ_f() %>% arrange(year) %>%
      mutate(yoy=(total-lag(total))/lag(total)*100) %>% filter(!is.na(yoy))
    if (nrow(df)==0) return(empty_plot())
    plot_ly(df, x=~year, y=~yoy, type="bar",
            marker=list(color=ifelse(df$yoy>=0,C_GREEN,C_RED)),
            hovertemplate="Year: %{x}<br>Growth: %{y:.1f}%<extra></extra>") %>%
      layout(shapes=list(list(type="line",
                              x0=min(df$year),x1=max(df$year),y0=0,y1=0,
                              line=list(color="#555",width=1)))) %>%
      base_layout(ylab="YoY change (%)")
  })
  
  output$dt_era <- renderDT({
    occ_totals %>%
      mutate(era=case_when(
        year<=1990~"Gulf Boom (1974-1990)",
        year<=2001~"Consolidation (1991-2001)",
        year<=2010~"Post-9/11 Growth (2002-2010)",
        year<=2019~"Acceleration (2011-2019)",
        TRUE~"COVID & Recovery (2020-Latest)")) %>%
      group_by(era) %>%
      summarise(
        Years       = paste(min(year),"-",max(year)),
        Total       = comma(sum(total,na.rm=TRUE)),
        `Ann. Avg`  = comma(round(mean(total,na.rm=TRUE))),
        `Peak Year` = year[which.max(total)],
        Peak        = comma(max(total,na.rm=TRUE)),
        .groups="drop") %>%
      datatable(rownames=FALSE, options=list(dom="t",pageLength=5,ordering=FALSE),
                class="stripe hover")
  })
  
  # ── Skill plots ──────────────────────────────────────────────────────
  
  output$p_skill_pct <- renderPlotly({
    df <- occ_long %>% filter(year>=yr1(), year<=yr2())
    if (nrow(df)==0) return(empty_plot())
    p <- plot_ly()
    for (sk in levels(df$skill_label)) {
      sub <- df %>% filter(skill_label==sk) %>% arrange(year)
      p <- p %>% add_trace(
        data=sub, x=~year, y=~workers, name=sk,
        type="scatter", mode="none", stackgroup="one", groupnorm="percent",
        fillcolor=skill_pal[sk],
        hovertemplate=paste0(sk,"<br>Year: %{x}<br>Share: %{y:.1f}%<extra></extra>"))
    }
    p %>% layout(
      yaxis=list(ticksuffix="%",gridcolor="#EBEBEB",title="Share of total"),
      xaxis=list(gridcolor="#EBEBEB"),
      legend=list(orientation="h",y=-0.18,font=list(size=10)),
      paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
      hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_skill_ratio <- renderPlotly({
    df <- occ_long %>%
      filter(year>=yr1(), year<=yr2()) %>%
      select(year,skill_label,workers) %>%
      pivot_wider(names_from=skill_label, values_from=workers, values_fill=0) %>%
      mutate(skilled=`Highly Qualified`+`Highly Skilled`+Skilled,
             ratio=if_else(Unskilled>0,skilled/Unskilled,NA_real_)) %>%
      filter(!is.na(ratio),is.finite(ratio))
    if (nrow(df)==0) return(empty_plot())
    plot_ly(df, x=~year, y=~ratio, type="scatter", mode="lines",
            line=list(color=C_GOLD,width=2.5),
            fill="tozeroy", fillcolor=paste0(C_GOLD,"18"),
            hovertemplate="Year: %{x}<br>Ratio: %{y:.2f}<extra></extra>") %>%
      layout(shapes=list(list(type="line",
                              x0=min(df$year),x1=max(df$year),y0=1,y1=1,
                              line=list(color="#999",dash="dash",width=1.5)))) %>%
      base_layout(ylab="Skilled ÷ Unskilled")
  })
  
  output$p_skill_abs <- renderPlotly({
    df <- occ_long %>% filter(year>=yr1(), year<=yr2())
    if (nrow(df)==0) return(empty_plot())
    p <- plot_ly()
    for (sk in levels(df$skill_label)) {
      sub <- df %>% filter(skill_label==sk) %>% arrange(year)
      p <- p %>% add_trace(
        data=sub, x=~year, y=~workers, name=sk,
        type="scatter", mode="lines",
        line=list(color=skill_pal[sk],width=2),
        hovertemplate=paste0(sk,"<br>Year: %{x}<br>Workers: %{y:,.0f}<extra></extra>"))
    }
    p %>% layout(
      yaxis=list(tickformat=",d",gridcolor="#EBEBEB",title="Workers"),
      xaxis=list(gridcolor="#EBEBEB"),
      legend=list(orientation="h",y=-0.18,font=list(size=10)),
      paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
      hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  # ── Province plots ───────────────────────────────────────────────────
  
  prov_pal <- function(n) {
    brewer.pal(max(3,min(n,8)),"Set2")[seq_len(n)]
  }
  
  output$p_prov_trend <- renderPlotly({
    df <- prov_f()
    if (nrow(df)==0) return(empty_plot())
    provs <- sort(unique(df$province_label))
    pal   <- setNames(prov_pal(length(provs)), provs)
    p <- plot_ly()
    for (pv in provs) {
      sub <- df %>% filter(province_label==pv) %>% arrange(year)
      p <- p %>% add_trace(
        data=sub, x=~year, y=~workers, name=pv,
        type="scatter", mode="lines",
        line=list(color=pal[pv],width=2),
        hovertemplate=paste0(pv,"<br>Year: %{x}<br>Workers: %{y:,.0f}<extra></extra>"))
    }
    p %>% layout(
      yaxis=list(tickformat=",d",gridcolor="#EBEBEB",title="Registered workers"),
      xaxis=list(gridcolor="#EBEBEB"),
      legend=list(orientation="h",y=-0.22,font=list(size=10)),
      paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
      hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_prov_share <- renderPlotly({
    df <- province_totals %>% filter(year>=yr1(), year<=yr2())
    if (nrow(df)==0) return(empty_plot())
    provs <- sort(unique(df$province_label))
    pal   <- setNames(prov_pal(length(provs)), provs)
    p <- plot_ly()
    for (pv in provs) {
      sub <- df %>% filter(province_label==pv) %>% arrange(year)
      p <- p %>% add_trace(
        data=sub, x=~year, y=~workers, name=pv,
        type="scatter", mode="none",
        stackgroup="one", groupnorm="percent",
        fillcolor=pal[pv],
        hovertemplate=paste0(pv,"<br>Year: %{x}<br>Share: %{y:.1f}%<extra></extra>"))
    }
    p %>% layout(
      yaxis=list(ticksuffix="%",gridcolor="#EBEBEB",title="Share of total"),
      xaxis=list(gridcolor="#EBEBEB"),
      legend=list(orientation="h",y=-0.22,font=list(size=10)),
      paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
      hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_prov_cum <- renderPlotly({
    df <- province_totals %>% filter(year>=yr1(), year<=yr2()) %>%
      group_by(province_label) %>%
      summarise(total=sum(workers,na.rm=TRUE),.groups="drop") %>%
      arrange(total)
    if (nrow(df)==0) return(empty_plot())
    pal <- setNames(prov_pal(nrow(df)), df$province_label)
    plot_ly(df, x=~total, y=~province_label, type="bar", orientation="h",
            marker=list(color=unname(pal[df$province_label])),
            hovertemplate="%{y}<br>Total: %{x:,.0f}<extra></extra>") %>%
      base_layout(xlab="Total workers")
  })
  
  output$p_prov_covid <- renderPlotly({
    base19 <- province_totals %>% filter(year==2019) %>%
      select(province_label, base=workers)
    df <- province_totals %>% filter(year %in% 2019:Latest) %>%
      left_join(base19, by="province_label") %>%
      filter(!is.na(base),base>0) %>%
      mutate(idx=workers/base*100)
    if (nrow(df)==0) return(empty_plot())
    provs <- sort(unique(df$province_label))
    pal   <- setNames(prov_pal(length(provs)), provs)
    p <- plot_ly()
    for (pv in provs) {
      sub <- df %>% filter(province_label==pv) %>% arrange(year)
      p <- p %>% add_trace(
        data=sub, x=~year, y=~idx, name=pv,
        type="scatter", mode="lines+markers",
        line=list(color=pal[pv],width=2),
        marker=list(size=6,color=pal[pv]),
        hovertemplate=paste0(pv,"<br>Year: %{x}<br>Index: %{y:.1f}<extra></extra>"))
    }
    p %>% layout(
      shapes=list(list(type="line",x0=2019,x1=Latest,y0=100,y1=100,
                       line=list(color="#999",dash="dash",width=1.5))),
      xaxis=list(tickvals=2019:Latest,gridcolor="#EBEBEB"),
      yaxis=list(gridcolor="#EBEBEB",title="Index (2019=100)"),
      legend=list(orientation="h",y=-0.22,font=list(size=10)),
      paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
      hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  # ── District map ─────────────────────────────────────────────────────
  
  output$map_leaflet <- renderLeaflet({
    
    df <- district_map_joined
    
    if (!inherits(df, "sf") || nrow(df) == 0) {
      return(
        leaflet() %>%
          addProviderTiles(providers$CartoDB.Positron) %>%
          setView(lng = 69.3, lat = 30.4, zoom = 5) %>%
          addControl(
            html = paste0(
              "<div style='background:white;padding:12px 14px;border:1px solid #ddd;",
              "border-radius:6px;max-width:280px;font-size:13px;line-height:1.45;'>",
              "<b>District map unavailable</b><br>",
              "The dashboard can still run, but the district geometry could not be loaded.",
              "</div>"
            ),
            position = "topright"
          )
      )
    }
    
    # continue with existing map code here
    
    var  <- input$map_var
    vals <- if (var %in% names(df)) df[[var]] else rep(NA_real_, nrow(df))
    use_log <- var %in% c("total_workers","recent_workers")
    pv   <- if (use_log) log10(pmax(vals,1,na.rm=TRUE)) else vals
    valid <- pv[!is.na(pv)]
    if (length(valid)==0) valid <- c(0,1)
    
    pal <- if (var %in% c("covid_drop_pct","recovery_idx","growth_pct")) {
      colorNumeric(c("#d73027","#ffffbf","#1a9641"),
                   domain=range(valid,na.rm=TRUE), na.color="#CCC")
    } else {
      colorNumeric("plasma", domain=range(valid,na.rm=TRUE), na.color="#CCC")
    }
    
    fmt_val <- function(x, suffix="") {
      ifelse(is.na(x),"N/A",paste0(formatC(x,format="f",digits=1,big.mark=","),suffix))
    }
    
    district_name_col <- pick_first_present(names(df), c("district_name_raw", ".district_name_raw", "district", "NAME_3", "NAME_2", "NAME"))
    province_name_col <- pick_first_present(names(df), c("province_name_raw", ".province_name_raw", "province", "province_label", "NAME_1", "NAME_2", "NAME_0"))
    district_name <- if (!is.na(district_name_col)) as.character(df[[district_name_col]]) else as.character(seq_len(nrow(df)))
    province_name <- if (!is.na(province_name_col)) as.character(df[[province_name_col]]) else rep("", nrow(df))
    total_workers <- if ("total_workers" %in% names(df)) df$total_workers else rep(NA_real_, nrow(df))
    recent_workers <- if ("recent_workers" %in% names(df)) df$recent_workers else rep(NA_real_, nrow(df))
    covid_drop    <- if ("covid_drop_pct" %in% names(df)) df$covid_drop_pct else rep(NA_real_, nrow(df))
    recovery_idx  <- if ("recovery_idx" %in% names(df)) df$recovery_idx else rep(NA_real_, nrow(df))
    growth_pct    <- if ("growth_pct" %in% names(df)) df$growth_pct else rep(NA_real_, nrow(df))
    
    popup <- paste0(
      "<b style='font-size:13px;'>",district_name,"</b><br>",
      "<span style='color:#666;'>Province: ",province_name,"</span>",
      "<hr style='margin:5px 0;'>",
      "<b>Total (1981-2026):</b> ",
      ifelse(is.na(total_workers),"N/A",comma(total_workers)),"<br>",
      "<b>Recent (2019-Latest):</b> ",
      ifelse(is.na(recent_workers),"N/A",comma(recent_workers)),"<br>",
      "<b>COVID drop % (2020 vs 2019):</b> ",
      fmt_val(covid_drop,"%"),"<br>",
      "<b>Recovery index (Latest vs 2019):</b> ",
      fmt_val(recovery_idx),"<br>",
      "<b>Growth % (Latest vs 2014):</b> ",
      fmt_val(growth_pct,"%")
    )
    
    legend_title <- switch(var,
                           total_workers="Total (log)", recent_workers="Recent (log)",
                           covid_drop_pct="COVID drop %", recovery_idx="Recovery idx",
                           growth_pct="Growth %")
    
    leaflet(df) %>%
      addProviderTiles(providers$CartoDB.Positron,
                       options=tileOptions(minZoom=4,maxZoom=10)) %>%
      setView(lng=69.3, lat=30.4, zoom=5) %>%
      addPolygons(
        fillColor=~pal(pv), fillOpacity=0.78,
        color="#FFFFFF", weight=0.7,
        popup=popup,
        highlightOptions=highlightOptions(
          weight=2.5, color=C_GOLD, fillOpacity=0.9, bringToFront=TRUE)
      ) %>%
      addLegend(pal=pal, values=valid, position="bottomright",
                title=legend_title, opacity=0.9)
  })
  
  output$dt_top_dist <- renderDT({
    district_map_data %>%
      arrange(desc(total_workers)) %>% slice_head(n=15) %>%
      select(
        District = district,
        Total = total_workers,
        `2019-Latest` = recent_workers,
        `Recovery Idx` = recovery_idx
      ) %>%
      mutate(
        Total = comma(Total),
        `2019-Latest` = comma(`2019-Latest`),
        `Recovery Idx` = round(`Recovery Idx`, 3)
      ) %>%
      datatable(rownames=FALSE,
                options=list(dom="t",pageLength=15,ordering=FALSE,
                             scrollX=TRUE),
                class="stripe hover")
  })
  
  # ── Remittances value boxes ──────────────────────────────────────────
  
  output$vb_rem_peak <- renderValueBox({
    pk <- rem_annual_total %>% filter(!partial_fy) %>%
      slice_max(total_billion_usd, n=1, with_ties=FALSE)
    valueBox(paste0("$",round(pk$total_billion_usd,1),"B"),
             paste("Peak remittances FY",pk$fiscal_year),
             color="blue", icon=NULL)
  })
  
  output$vb_fy2024 <- renderValueBox({
    v <- rem_annual_total %>% filter(fiscal_year==2024) %>%
      pull(total_billion_usd)
    valueBox(paste0("$",round(v,1),"B"), "Remittances FY2024",
             color="green", icon=NULL)
  })
  
  output$vb_top_src <- renderValueBox({
    top <- remittance_clean %>%
      filter(!partial_fy, fiscal_year>=2019, fiscal_year<=Latest) %>%
      group_by(country) %>%
      summarise(t=sum(remittance_musd,na.rm=TRUE),.groups="drop") %>%
      slice_max(t, n=1, with_ties=FALSE)
    valueBox(top$country,
             paste("Top source 2019-Latest:",comma(round(top$t)),"M USD"),
             color="yellow", icon=NULL)
  })
  
  output$vb_gcc_share <- renderValueBox({
    s <- remittance_clean %>% filter(!partial_fy, fiscal_year>=2020) %>%
      group_by(region) %>%
      summarise(t=sum(remittance_musd,na.rm=TRUE),.groups="drop") %>%
      mutate(sh=t/sum(t)*100) %>% filter(region=="GCC") %>% pull(sh)
    valueBox(paste0(round(s,1),"%"),
             "GCC share of remittances (FY2020-FY2025)",
             color="purple", icon=NULL)
  })
  
  # ── Remittances plots ────────────────────────────────────────────────
  
  output$p_rem_trend <- renderPlotly({
    df <- rem_tot_f()
    if (nrow(df)==0) return(empty_plot())
    plot_ly(df, x=~fiscal_year, y=~total_billion_usd,
            type="scatter", mode="lines",
            line=list(color=C_GREEN,width=2.5),
            fill="tozeroy", fillcolor=paste0(C_GREEN,"18"),
            hovertemplate="FY%{x}<br>$%{y:.2f}B<extra></extra>") %>%
      base_layout(ylab="Billion USD")
  })
  
  output$p_rem_yoy <- renderPlotly({
    df <- rem_tot_f() %>% arrange(fiscal_year) %>%
      mutate(yoy=(total_billion_usd-lag(total_billion_usd))/
               lag(total_billion_usd)*100) %>% filter(!is.na(yoy))
    if (nrow(df)==0) return(empty_plot())
    plot_ly(df, x=~fiscal_year, y=~yoy, type="bar",
            marker=list(color=ifelse(df$yoy>=0,C_GREEN,C_RED)),
            hovertemplate="FY%{x}<br>%{y:.1f}%<extra></extra>") %>%
      layout(shapes=list(list(type="line",
                              x0=min(df$fiscal_year),x1=max(df$fiscal_year),
                              y0=0,y1=0,line=list(color="#555",width=1)))) %>%
      base_layout(ylab="YoY change (%)")
  })
  
  output$p_rem_stack <- renderPlotly({
    df <- rem_f() %>%
      group_by(fiscal_year,region) %>%
      summarise(remittance_musd=sum(remittance_musd,na.rm=TRUE),.groups="drop")
    if (nrow(df)==0) return(empty_plot())
    regs <- sort(unique(df$region))
    p <- plot_ly()
    for (rg in regs) {
      sub <- df %>% filter(region==rg) %>% arrange(fiscal_year)
      p <- p %>% add_trace(
        data=sub, x=~fiscal_year, y=~I(remittance_musd/1000),
        name=rg, type="scatter", mode="none", stackgroup="one",
        fillcolor=region_pal[rg],
        hovertemplate=paste0(rg,"<br>FY%{x}<br>$%{y:.2f}B<extra></extra>"))
    }
    p %>% layout(
      yaxis=list(title="Billion USD",gridcolor="#EBEBEB"),
      xaxis=list(gridcolor="#EBEBEB"),
      legend=list(orientation="h",y=-0.18,font=list(size=10)),
      paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
      hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_rem_pct <- renderPlotly({
    df <- rem_f() %>%
      group_by(fiscal_year,region) %>%
      summarise(remittance_musd=sum(remittance_musd,na.rm=TRUE),.groups="drop")
    if (nrow(df)==0) return(empty_plot())
    regs <- sort(unique(df$region))
    p <- plot_ly()
    for (rg in regs) {
      sub <- df %>% filter(region==rg) %>% arrange(fiscal_year)
      p <- p %>% add_trace(
        data=sub, x=~fiscal_year, y=~remittance_musd,
        name=rg, type="scatter", mode="none",
        stackgroup="one", groupnorm="percent",
        fillcolor=region_pal[rg],
        hovertemplate=paste0(rg,"<br>FY%{x}<br>%{y:.1f}%<extra></extra>"))
    }
    p %>% layout(
      yaxis=list(ticksuffix="%",gridcolor="#EBEBEB",title="Share of total"),
      xaxis=list(gridcolor="#EBEBEB"),
      legend=list(orientation="h",y=-0.18,font=list(size=10)),
      paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
      hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_rem_bar <- renderPlotly({
    df <- rem_f() %>%
      filter(!country %in% c("EU Countries","Other GCC")) %>%
      group_by(country,region) %>%
      summarise(total=sum(remittance_musd,na.rm=TRUE),.groups="drop") %>%
      arrange(desc(total)) %>% slice_head(n=12) %>% arrange(total)
    if (nrow(df)==0) return(empty_plot())
    bar_cols <- ifelse(is.na(region_pal[df$region]), C_GREY, region_pal[df$region])
    plot_ly(df, x=~total, y=~country, type="bar", orientation="h",
            marker=list(color=bar_cols),
            hovertemplate="%{y}<br>$%{x:,.0f}M<extra></extra>") %>%
      base_layout(xlab="Million USD")
  })
  
  output$p_rem_heatmap <- renderPlotly({
    
    df <- rem_heatmap_data %>% filter(fiscal_year <= yr2())
    
    if (nrow(df) == 0) return(empty_plot())
    
    fys  <- sort(unique(df$fiscal_year))
    mths <- df %>%
      arrange(fy_month) %>%
      distinct(month_abbr) %>%
      pull(month_abbr)
    
    z_mat <- matrix(
      NA_real_,
      nrow = length(fys),
      ncol = length(mths),
      dimnames = list(as.character(fys), mths)
    )
    
    for (i in seq_len(nrow(df))) {
      fy <- as.character(df$fiscal_year[i])
      mo <- df$month_abbr[i]
      
      if (fy %in% rownames(z_mat) && mo %in% colnames(z_mat)) {
        z_mat[fy, mo] <- df$remittance_musd[i]
      }
    }
    
    # World Bank / OECD style colour scaling
    z_log <- log10(z_mat + 1)
    
    plot_ly(
      x = mths,
      y = as.character(fys),
      z = z_log,
      type = "heatmap",
      
      colorscale = list(
        c(0.00, "#F8F9FA"),
        c(0.25, "#D9E2EC"),
        c(0.50, "#9FB3C8"),
        c(0.75, "#486581"),
        c(1.00, "#102A43")
      ),
      
      customdata = z_mat,
      
      hovertemplate =
        "Month: %{x}<br>" %>%
        paste0(
          "FY: %{y}<br>",
          "Remittances: $%{customdata:,.0f}M",
          "<extra></extra>"
        ),
      
      colorbar = list(
        title = list(
          text = "Log(M USD)",
          font = list(size = 10)
        ),
        tickfont = list(size = 9)
      )
    ) %>%
      
      layout(
        xaxis = list(
          title = NULL,
          tickfont = list(size = 10)
        ),
        
        yaxis = list(
          title = NULL,
          tickfont = list(size = 9)
        ),
        
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        
        hoverlabel = list(
          bgcolor = "white",
          font = list(size = 11)
        )
      )
  })
  
  # ── Cross-analysis plots ─────────────────────────────────────────────
  
  output$p_dual <- renderPlotly({
    df <- master_f()
    if (nrow(df)==0) return(empty_plot())
    sf <- max(df$total_emigrants,na.rm=TRUE)/max(df$total_billion_usd,na.rm=TRUE)
    if (!is.finite(sf)||sf<=0) return(empty_plot())
    plot_ly() %>%
      add_trace(data=df, x=~year, y=~total_billion_usd,
                name="Remittances (B USD)",
                type="scatter", mode="lines",
                line=list(color=C_GREEN,width=2.5),
                hovertemplate="Year: %{x}<br>Remittances: $%{y:.2f}B<extra></extra>") %>%
      add_trace(data=df, x=~year, y=~I(total_emigrants/sf),
                name="Emigrants (right axis)",
                type="scatter", mode="lines",
                line=list(color=C_GOLD,width=2,dash="dash"),
                yaxis="y2",
                customdata=~total_emigrants,
                hovertemplate="Year: %{x}<br>Emigrants: %{customdata:,.0f}<extra></extra>") %>%
      layout(
        yaxis =list(title="Remittances (Billion USD)",
                    titlefont=list(color=C_GREEN),
                    tickfont=list(color=C_GREEN),
                    gridcolor="#EBEBEB",
                    tickprefix="$",ticksuffix="B"),
        yaxis2=list(title="Registered emigrants",overlaying="y",side="right",
                    titlefont=list(color=C_GOLD),
                    tickfont=list(color=C_GOLD),
                    tickformat=",d",showgrid=FALSE),
        xaxis=list(gridcolor="#EBEBEB"),
        legend=list(orientation="h",y=-0.15,font=list(size=10)),
        paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
        hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_intensity <- renderPlotly({
    df <- master_f()
    if (nrow(df)==0) return(empty_plot())
    plot_ly(df, x=~year, y=~rem_per_emigrant, type="scatter", mode="lines",
            line=list(color=C_PURPLE,width=2.5),
            fill="tozeroy", fillcolor=paste0(C_PURPLE,"18"),
            hovertemplate="Year: %{x}<br>$%{y:,.0f} per emigrant<extra></extra>") %>%
      base_layout(ylab="USD per emigrant")
  })
  
  output$p_decomp <- renderPlotly({
    df <- rem_decomp %>% filter(year>=yr1(), year<=yr2())
    if (nrow(df)==0) return(empty_plot())
    plot_ly() %>%
      add_trace(data=df, x=~year, y=~volume_eff, name="Volume effect",
                type="bar", marker=list(color=C_BLUE),
                hovertemplate="Year: %{x}<br>Volume: $%{y:,.0f}M<extra></extra>") %>%
      add_trace(data=df, x=~year, y=~intens_eff, name="Intensity effect",
                type="bar", marker=list(color=C_RED),
                hovertemplate="Year: %{x}<br>Intensity: $%{y:,.0f}M<extra></extra>") %>%
      layout(
        barmode="relative",
        shapes=list(list(type="line",
                         x0=min(df$year),x1=max(df$year),y0=0,y1=0,
                         line=list(color="#555",width=1))),
        legend=list(orientation="h",y=-0.18,font=list(size=10)),
        yaxis=list(title="Contribution (Million USD)",gridcolor="#EBEBEB"),
        xaxis=list(gridcolor="#EBEBEB"),
        paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
        hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_skill_rem <- renderPlotly({
    df <- master_f() %>% filter(!is.na(skilled_share),!is.na(rem_per_emigrant))
    if (nrow(df)==0) return(empty_plot())
    plot_ly(df, x=~skilled_share, y=~rem_per_emigrant,
            color=~decade, colors=decade_pal,
            text=~year, type="scatter", mode="markers",
            marker=list(size=9,opacity=0.85),
            hovertemplate="Year: %{text}<br>Skilled: %{x:.1f}%<br>$%{y:,.0f}/emigrant<extra></extra>") %>%
      layout(
        legend=list(orientation="h",y=-0.2,font=list(size=10)),
        xaxis=list(title="Skilled emigrant share (%)",gridcolor="#EBEBEB"),
        yaxis=list(title="USD per emigrant",gridcolor="#EBEBEB"),
        paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
        hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_yield <- renderPlotly({
    df <- country_panel %>% filter(year>=2019) %>%
      group_by(rem_country,region) %>%
      summarise(avg_yield=mean(rem_per_emigrant,na.rm=TRUE),.groups="drop") %>%
      arrange(avg_yield)
    if (nrow(df)==0) return(empty_plot())
    bar_cols <- ifelse(is.na(region_pal[df$region]),C_GREY,region_pal[df$region])
    plot_ly(df, x=~I(avg_yield/1000), y=~rem_country,
            type="bar", orientation="h",
            marker=list(color=bar_cols),
            hovertemplate="%{y}<br>$%{x:.1f}K per emigrant<extra></extra>") %>%
      base_layout(xlab="USD per emigrant (thousands)")
  })
  
  # ── Advanced plots ───────────────────────────────────────────────────
  
  output$p_roll_corr <- renderPlotly({
    df <- roll_corr_data %>% filter(year>=yr1(), year<=yr2())
    if (nrow(df)==0) return(empty_plot())
    plot_ly(df, x=~year, y=~roll_corr, type="scatter", mode="lines",
            line=list(color=C_BLUE,width=2.5),
            fill="tozeroy",
            fillcolor=~ifelse(roll_corr>=0,
                              paste0(C_GREEN,"33"),
                              paste0(C_RED,"33")),
            hovertemplate="Year: %{x}<br>Correlation: %{y:.2f}<extra></extra>") %>%
      layout(
        shapes=list(
          list(type="line",x0=min(df$year),x1=max(df$year),y0=0,y1=0,
               line=list(color="#555",dash="dash",width=1)),
          list(type="line",x0=min(df$year),x1=max(df$year),y0=0.7,y1=0.7,
               line=list(color=C_GREEN,dash="dot",width=1)),
          list(type="line",x0=min(df$year),x1=max(df$year),y0=-0.7,y1=-0.7,
               line=list(color=C_RED,dash="dot",width=1))
        ),
        yaxis=list(title="Rolling Pearson r",range=c(-1,1),
                   gridcolor="#EBEBEB"),
        xaxis=list(gridcolor="#EBEBEB"),
        paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
        hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_bubble <- renderPlotly({
    
    df <- country_bubble
    
    if(nrow(df)==0) return(empty_plot())
    
    plot_ly(
      df,
      x = ~avg_emigrants,
      y = ~avg_remittances,
      color = ~region,
      colors = region_pal,
      text = ~rem_country,
      type = "scatter",
      mode = "markers+text",
      
      textposition = "top center",
      
      marker = list(
        size = 14,
        opacity = 0.85,
        line = list(color="white", width=1)
      ),
      
      hovertemplate =
        paste0(
          "<b>%{text}</b><br>",
          "Average emigrants: %{x:,.0f}<br>",
          "Average remittances: $%{y:,.0f}M<br>",
          "Yield: $%{customdata:,.0f}<extra></extra>"
        ),
      
      customdata = ~avg_yield
      
    ) %>%
      
      layout(
        
        xaxis = list(
          title = "Average Annual Emigrants",
          type = "log",
          gridcolor = "#EBEBEB"
        ),
        
        yaxis = list(
          title = "Average Annual Remittances (Million USD)",
          gridcolor = "#EBEBEB"
        ),
        
        legend = list(
          orientation = "h",
          y = -0.2
        ),
        
        margin = list(
          l = 70,
          r = 20,
          t = 20,
          b = 70
        ),
        
        paper_bgcolor = "white",
        plot_bgcolor = "white"
      )
    
  })
  
  output$p_bump <- renderPlotly({
    df <- rem_ranked %>% filter(fiscal_year>=max(2010,yr1()), fiscal_year<=yr2())
    if (nrow(df)==0) return(empty_plot())
    countries <- unique(df$country)
    bump_pal <- setNames(
      colorRampPalette(brewer.pal(9,"Set1"))(length(countries)),
      countries)
    p <- plot_ly()
    for (ctry in countries) {
      sub <- df %>% filter(country==ctry) %>% arrange(fiscal_year)
      p <- p %>% add_trace(
        data=sub, x=~fiscal_year, y=~rank, name=ctry,
        type="scatter", mode="lines+markers",
        line=list(color=bump_pal[ctry],width=2),
        marker=list(size=7,color=bump_pal[ctry]),
        hovertemplate=paste0(ctry,"<br>FY%{x}<br>Rank: %{y}<extra></extra>"))
    }
    p %>% layout(
      yaxis=list(autorange="reversed", title="Rank (1 = largest)",
                 dtick=1, gridcolor="#EBEBEB"),
      xaxis=list(gridcolor="#EBEBEB"),
      legend=list(orientation="h",y=-0.2,font=list(size=9)),
      paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
      hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_lorenz <- renderPlotly({
    df <- district_lorenz
    if (nrow(df)==0) return(empty_plot())
    plot_ly() %>%
      add_trace(x=c(0,100), y=c(0,100), type="scatter", mode="lines",
                line=list(color="#AAAAAA",dash="dash",width=1.5),
                name="Perfect equality",
                hoverinfo="skip") %>%
      add_trace(data=df, x=~cum_districts_pct, y=~cum_workers_pct,
                type="scatter", mode="lines",
                line=list(color=C_BLUE,width=2.5),
                fill="tonexty", fillcolor=paste0(C_BLUE,"20"),
                name="Actual distribution",
                hovertemplate="Districts: %{x:.1f}%<br>Workers: %{y:.1f}%<extra></extra>") %>%
      layout(
        legend=list(orientation="h",y=-0.18,font=list(size=10)),
        xaxis=list(title="Cumulative % of districts",ticksuffix="%",
                   gridcolor="#EBEBEB"),
        yaxis=list(title="Cumulative % of workers",ticksuffix="%",
                   gridcolor="#EBEBEB"),
        paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
        hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_dist_recovery <- renderPlotly({
    df <- district_recovery_top
    if (nrow(df)==0) return(empty_plot())
    df <- df %>% arrange(recovery_idx) %>%
      mutate(district=factor(district,levels=district),
             colour=case_when(
               recovery_idx>=120~C_GREEN,
               recovery_idx>=100~"#74c476",
               recovery_idx>= 80~C_GOLD,
               TRUE~C_RED))
    plot_ly(df, x=~recovery_idx, y=~district, type="bar", orientation="h",
            marker=list(color=~colour),
            hovertemplate="%{y}<br>Recovery index: %{x:.1f}<extra></extra>") %>%
      layout(
        shapes=list(list(type="line",x0=100,x1=100,
                         y0=-0.5,y1=nrow(df)-0.5,
                         line=list(color="#333",dash="dash",width=1.5))),
        xaxis=list(title="Recovery Index (Latest vs 2019 = 100)",gridcolor="#EBEBEB"),
        yaxis=list(title=NULL,tickfont=list(size=10)),
        paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
        margin=list(l=120,r=20,t=20,b=50),
        hoverlabel=list(bgcolor="white",font=list(size=11)))
  })
  
  output$p_district_typology <- renderPlotly({
    
    df <- district_typology %>%
      filter(
        recent_workers > 0,
        is.finite(recovery_idx)
      )
    
    if(nrow(df) == 0)
      return(empty_plot())
    
    df <- df %>%
      mutate(
        plot_recovery_idx = pmin(recovery_idx, 300),
        
        hover_text = paste0(
          "<b>", district, "</b><br>",
          "Typology: ", typology, "<br>",
          "Recent workers: ", comma(round(recent_workers)), "<br>",
          "Recovery index: ", round(recovery_idx,1), "<br>",
          "Priority score: ", round(priority_score,1)
        )
      )
    
    x_med <- median(df$recent_workers, na.rm = TRUE)
    y_med <- median(df$plot_recovery_idx, na.rm = TRUE)
    
    p <- plot_ly(
      data = df,
      
      x = ~recent_workers,
      y = ~plot_recovery_idx,
      
      color = ~typology,
      
      colors = c(
        "#1B5E20",
        "#1565C0",
        "#C62828",
        "#6A1B9A"
      ),
      
      text = ~hover_text,
      
      type = "scatter",
      mode = "markers",
      
      marker = list(
        size = 9,
        opacity = 0.75,
        line = list(
          color = "white",
          width = 1
        )
      ),
      
      hovertemplate = "%{text}<extra></extra>"
    )
    
    p <- p %>%
      add_segments(
        x = x_med,
        xend = x_med,
        y = min(df$plot_recovery_idx),
        yend = max(df$plot_recovery_idx),
        inherit = FALSE,
        line = list(
          dash = "dash",
          color = "#777"
        ),
        showlegend = FALSE
      )
    
    p <- p %>%
      add_segments(
        x = min(df$recent_workers),
        xend = max(df$recent_workers),
        y = y_med,
        yend = y_med,
        inherit = FALSE,
        line = list(
          dash = "dash",
          color = "#777"
        ),
        showlegend = FALSE
      )
    
    p %>%
      layout(
        
        title = list(
          text = "<b>District Typology & Policy Priority Matrix</b>",
          x = 0.02
        ),
        
        xaxis = list(
          title = "Recent Workers (2019–Latest)",
          type = "log",
          gridcolor = "#EBEBEB"
        ),
        
        yaxis = list(
          title = "Recovery Index (capped at 300)",
          gridcolor = "#EBEBEB"
        ),
        
        legend = list(
          orientation = "h",
          y = -0.20
        ),
        
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        
        margin = list(
          l = 70,
          r = 20,
          t = 60,
          b = 80
        )
      )
    
  })
  
  output$dt_corridor_intel <- renderDT({
    df <- corridor_intel
    if (nrow(df) == 0) {
      return(datatable(data.frame(Message = "No corridor data"), rownames = FALSE))
    }
    
    out <- df %>%
      transmute(
        Corridor = rem_country,
        Region = region,
        Years = years,
        `Avg emigrants` = round(avg_emigrants, 1),
        `Avg remittances (M USD)` = round(avg_remittances, 1),
        `Yield per emigrant (USD)` = round(avg_yield, 0),
        `Volatility score` = round(volatility_score, 2),
        `Recovery index` = round(recovery_idx, 1),
        `Priority score` = round(priority_score, 1),
        Regime = regime
      ) %>%
      arrange(desc(`Priority score`))
    
    datatable(
      out,
      rownames = FALSE,
      options = list(
        dom = "t",
        pageLength = 10,
        scrollX = TRUE,
        ordering = FALSE
      ),
      class = "stripe hover"
    )
  })
  
  # ── Policy & equity outputs ─────────────────────────────────────────
  
  output$p_policy_priority <- renderPlotly({
    df <- district_policy_table %>%
      filter(recent_workers > 0, is.finite(policy_priority_index)) %>%
      arrange(policy_priority_index) %>%
      mutate(district = factor(district, levels = district))
    
    if (nrow(df) == 0) return(empty_plot())
    
    band_cols <- c(
      "Core priority" = C_RED,
      "High priority" = C_GOLD,
      "Watchlist" = C_BLUE,
      "Lower priority" = C_GREY
    )
    
    df <- df %>%
      mutate(
        hover_text = paste0(
          "<b>", district, "</b><br>",
          "Policy priority index: ", round(policy_priority_index, 1), "<br>",
          "Typology: ", typology, "<br>",
          "Policy band: ", policy_band, "<br>",
          "Recent workers: ", comma(round(recent_workers)), "<br>",
          "Recovery index: ", round(recovery_idx, 1), "<br>",
          "Growth %: ", round(growth_pct, 1)
        )
      )
    
    plot_ly(
      data = df,
      x = ~policy_priority_index,
      y = ~district,
      type = "bar",
      orientation = "h",
      color = ~policy_band,
      colors = band_cols,
      text = ~hover_text,
      marker = list(
        line = list(color = "white", width = 0.6)
      ),
      hovertemplate = "%{text}<extra></extra>"
    ) %>%
      layout(
        xaxis = list(
          title = "Policy priority index",
          gridcolor = "#EBEBEB",
          range = c(0, max(100, max(df$policy_priority_index, na.rm = TRUE) * 1.05))
        ),
        yaxis = list(
          title = NULL,
          tickfont = list(size = 10)
        ),
        legend = list(
          orientation = "h",
          y = -0.18,
          font = list(size = 10)
        ),
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        hoverlabel = list(bgcolor = "white", font = list(size = 11))
      )
  })
  
  output$dt_policy_priority <- renderDT({
    df <- district_policy_table %>%
      transmute(
        District = district,
        Band = policy_band,
        Typology = typology,
        `Recent workers` = comma(round(recent_workers)),
        `Recovery index` = round(recovery_idx, 1),
        `Growth %` = paste0(round(growth_pct, 1), "%"),
        `Priority score` = round(priority_score, 1),
        `Policy index` = round(policy_priority_index, 1)
      )
    
    datatable(
      df,
      rownames = FALSE,
      options = list(
        dom = "t",
        pageLength = 10,
        scrollX = TRUE,
        ordering = FALSE
      ),
      class = "stripe hover"
    )
  })
  
  output$dt_concentration_report <- renderDT({
    datatable(
      district_concentration_report,
      rownames = FALSE,
      options = list(
        dom = "t",
        pageLength = 10,
        scrollX = TRUE,
        ordering = FALSE
      ),
      class = "stripe hover"
    )
  })
  
  output$p_concentration_shares <- renderPlotly({
    df <- concentration_share_table %>%
      arrange(Share) %>%
      mutate(
        Group = factor(Group, levels = unique(Group))
      )
    
    if (nrow(df) == 0) return(empty_plot())
    
    plot_ly(
      df,
      x = ~Share,
      y = ~Group,
      type = "bar",
      orientation = "h",
      color = ~Series,
      colors = c(
        "District emigration" = C_BLUE,
        "Corridor remittances" = C_GOLD
      ),
      text = ~paste0(round(Share, 1), "%"),
      textposition = "auto",
      marker = list(
        line = list(color = "white", width = 0.6)
      ),
      hovertemplate = "%{y}<br>Share: %{x:.1f}%<extra></extra>"
    ) %>%
      layout(
        xaxis = list(
          title = "Share of total (%)",
          gridcolor = "#EBEBEB"
        ),
        yaxis = list(
          title = NULL,
          tickfont = list(size = 10)
        ),
        legend = list(
          orientation = "h",
          y = -0.18,
          font = list(size = 10)
        ),
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        hoverlabel = list(bgcolor = "white", font = list(size = 11))
      )
  })
  
  # ── Shocks, decomposition and scenarios ──────────────────────────────
  
  output$p_decomp_ext <- renderPlotly({
    df <- rem_decomp_ext %>%
      filter(year >= yr1(), year <= yr2())
    
    if (nrow(df) == 0) return(empty_plot())
    
    plot_ly() %>%
      add_trace(
        data = df,
        x = ~year,
        y = ~volume_eff,
        type = "bar",
        name = "Volume effect",
        marker = list(color = C_BLUE),
        hovertemplate = "Year: %{x}<br>Volume effect: $%{y:,.0f}M<extra></extra>"
      ) %>%
      add_trace(
        data = df,
        x = ~year,
        y = ~intens_eff,
        type = "bar",
        name = "Intensity effect",
        marker = list(color = C_RED),
        hovertemplate = "Year: %{x}<br>Intensity effect: $%{y:,.0f}M<extra></extra>"
      ) %>%
      add_trace(
        data = df,
        x = ~year,
        y = ~total_chg,
        type = "scatter",
        mode = "lines+markers",
        name = "Net change",
        line = list(color = C_GOLD, width = 2.5),
        marker = list(color = C_GOLD, size = 6),
        hovertemplate = "Year: %{x}<br>Net change: $%{y:,.0f}M<extra></extra>"
      ) %>%
      layout(
        barmode = "relative",
        shapes = list(list(
          type = "line",
          x0 = min(df$year),
          x1 = max(df$year),
          y0 = 0,
          y1 = 0,
          line = list(color = "#666", width = 1)
        )),
        xaxis = list(title = "Year", gridcolor = "#EBEBEB"),
        yaxis = list(title = "Contribution (Million USD)", gridcolor = "#EBEBEB"),
        legend = list(orientation = "h", y = -0.18, font = list(size = 10)),
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        hoverlabel = list(bgcolor = "white", font = list(size = 11))
      )
  })
  
  output$p_shock_breaks <- renderPlotly({
    df <- shock_series
    
    if (nrow(df) == 0) return(empty_plot())
    
    y_max <- max(c(df$emigrants_index, df$remittances_index), na.rm = TRUE)
    
    plot_ly() %>%
      add_trace(
        data = df,
        x = ~year,
        y = ~emigrants_index,
        type = "scatter",
        mode = "lines",
        name = "Emigrants (2019 = 100)",
        line = list(color = C_GOLD, width = 2.5),
        hovertemplate = "Year: %{x}<br>Emigrants index: %{y:.1f}<extra></extra>"
      ) %>%
      add_trace(
        data = df,
        x = ~year,
        y = ~remittances_index,
        type = "scatter",
        mode = "lines",
        name = "Remittances (2019 = 100)",
        line = list(color = C_BLUE, width = 2.5),
        hovertemplate = "Year: %{x}<br>Remittances index: %{y:.1f}<extra></extra>"
      ) %>%
      layout(
        shapes = list(
          list(type = "line", x0 = 2008, x1 = 2008, y0 = 0, y1 = y_max,
               line = list(color = "#888", dash = "dot", width = 1)),
          list(type = "line", x0 = 2020, x1 = 2020, y0 = 0, y1 = y_max,
               line = list(color = "#888", dash = "dot", width = 1)),
          list(type = "line", x0 = 2022, x1 = 2022, y0 = 0, y1 = y_max,
               line = list(color = "#888", dash = "dot", width = 1))
        ),
        annotations = list(
          list(x = 2008, y = y_max, text = "2008", showarrow = FALSE, yanchor = "bottom", font = list(size = 9)),
          list(x = 2020, y = y_max, text = "2020", showarrow = FALSE, yanchor = "bottom", font = list(size = 9)),
          list(x = 2022, y = y_max, text = "2022", showarrow = FALSE, yanchor = "bottom", font = list(size = 9))
        ),
        xaxis = list(title = "Year", gridcolor = "#EBEBEB"),
        yaxis = list(title = "Index (2019 = 100)", gridcolor = "#EBEBEB"),
        legend = list(orientation = "h", y = -0.18, font = list(size = 10)),
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        hoverlabel = list(bgcolor = "white", font = list(size = 11))
      )
  })
  
  output$dt_shock_analysis <- renderDT({
    df <- shock_analysis %>%
      mutate(
        `Emigrants change %` = paste0(round(`Emigrants change %`, 1), "%"),
        `Remittances change %` = paste0(round(`Remittances change %`, 1), "%"),
        `Yield change %` = paste0(round(`Yield change %`, 1), "%")
      )
    
    datatable(
      df,
      rownames = FALSE,
      options = list(
        dom = "t",
        pageLength = 10,
        scrollX = TRUE,
        ordering = FALSE
      ),
      class = "stripe hover"
    )
  })
  
  scenario_cols <- c(
    "Conservative" = C_RED,
    "Baseline" = C_BLUE,
    "Optimistic" = C_GREEN
  )
  
  output$p_forecast_emig <- renderPlotly({
    hist <- master_panel %>%
      select(year, total_emigrants) %>%
      filter(is.finite(total_emigrants))
    
    if (nrow(hist) == 0 || nrow(forecast_scenarios) == 0) return(empty_plot())
    
    y_max <- max(c(hist$total_emigrants, forecast_scenarios$forecast_emigrants), na.rm = TRUE)
    
    p <- plot_ly() %>%
      add_trace(
        data = hist,
        x = ~year,
        y = ~total_emigrants,
        type = "scatter",
        mode = "lines",
        name = "Observed",
        line = list(color = "#222222", width = 2.5),
        hovertemplate = "Year: %{x}<br>Observed emigrants: %{y:,.0f}<extra></extra>"
      )
    
    for (sc in names(scenario_cols)) {
      sub <- forecast_scenarios %>% filter(scenario == sc)
      p <- p %>%
        add_trace(
          data = sub,
          x = ~year,
          y = ~forecast_emigrants,
          type = "scatter",
          mode = "lines+markers",
          name = sc,
          line = list(color = scenario_cols[sc], width = 2, dash = "dash"),
          marker = list(color = scenario_cols[sc], size = 6),
          hovertemplate = paste0("Scenario: ", sc, "<br>Year: %{x}<br>Forecast emigrants: %{y:,.0f}<extra></extra>")
        )
    }
    
    p %>%
      layout(
        shapes = list(list(
          type = "line",
          x0 = max(hist$year),
          x1 = max(hist$year),
          y0 = 0,
          y1 = y_max,
          line = list(color = "#999", dash = "dot", width = 1)
        )),
        xaxis = list(title = "Year", gridcolor = "#EBEBEB"),
        yaxis = list(title = "Forecast emigrants", gridcolor = "#EBEBEB"),
        legend = list(orientation = "h", y = -0.18, font = list(size = 10)),
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        hoverlabel = list(bgcolor = "white", font = list(size = 11))
      )
  })
  
  output$p_forecast_rem <- renderPlotly({
    hist <- master_panel %>%
      select(year, total_musd) %>%
      filter(is.finite(total_musd))
    
    if (nrow(hist) == 0 || nrow(forecast_scenarios) == 0) return(empty_plot())
    
    y_max <- max(c(hist$total_musd, forecast_scenarios$forecast_remittances), na.rm = TRUE)
    
    p <- plot_ly() %>%
      add_trace(
        data = hist,
        x = ~year,
        y = ~total_musd,
        type = "scatter",
        mode = "lines",
        name = "Observed",
        line = list(color = "#222222", width = 2.5),
        hovertemplate = "Year: %{x}<br>Observed remittances: $%{y:,.0f}M<extra></extra>"
      )
    
    for (sc in names(scenario_cols)) {
      sub <- forecast_scenarios %>% filter(scenario == sc)
      p <- p %>%
        add_trace(
          data = sub,
          x = ~year,
          y = ~forecast_remittances,
          type = "scatter",
          mode = "lines+markers",
          name = sc,
          line = list(color = scenario_cols[sc], width = 2, dash = "dash"),
          marker = list(color = scenario_cols[sc], size = 6),
          hovertemplate = paste0("Scenario: ", sc, "<br>Year: %{x}<br>Forecast remittances: $%{y:,.0f}M<extra></extra>")
        )
    }
    
    p %>%
      layout(
        shapes = list(list(
          type = "line",
          x0 = max(hist$year),
          x1 = max(hist$year),
          y0 = 0,
          y1 = y_max,
          line = list(color = "#999", dash = "dot", width = 1)
        )),
        xaxis = list(title = "Year", gridcolor = "#EBEBEB"),
        yaxis = list(title = "Forecast remittances (M USD)", gridcolor = "#EBEBEB"),
        legend = list(orientation = "h", y = -0.18, font = list(size = 10)),
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        hoverlabel = list(bgcolor = "white", font = list(size = 11))
      )
  })
  
  output$dt_forecast_summary <- renderDT({
    df <- forecast_summary_table %>%
      transmute(
        Scenario = scenario,
        `Emigrant CAGR %` = paste0(round(`Emigrant CAGR %`, 2), "%"),
        `Remittance CAGR %` = paste0(round(`Remittance CAGR %`, 2), "%"),
        `2026 emigrants` = comma(round(`2026 emigrants`)),
        `2030 emigrants` = comma(round(`2030 emigrants`)),
        `2026 remittances (M USD)` = comma(round(`2026 remittances (M USD)`, 1)),
        `2030 remittances (M USD)` = comma(round(`2030 remittances (M USD)`, 1))
      )
    
    datatable(
      df,
      rownames = FALSE,
      options = list(
        dom = "t",
        pageLength = 10,
        scrollX = TRUE,
        ordering = FALSE
      ),
      class = "stripe hover"
    )
  })
  # ── Data tables ──────────────────────────────────────────────────────
  
  output$dt_occ <- renderDT({
    occ_totals %>% filter(year>=yr1(), year<=yr2()) %>%
      select(Year=year,
             `Highly Qualified`=highly_qualified,
             `Highly Skilled`=highly_skilled,
             Skilled=skilled,
             `Semi-Skilled`=semi_skilled,
             Unskilled=unskilled,
             Total=total) %>%
      arrange(desc(Year)) %>%
      mutate(across(where(is.numeric),~comma(.))) %>%
      datatable(rownames=FALSE, filter="top",
                options=list(pageLength=15,scrollX=TRUE),
                class="stripe hover")
  })
  
  output$dt_rem <- renderDT({
    remittance_clean %>%
      filter(!partial_fy, fiscal_year>=yr1(), fiscal_year<=yr2()) %>%
      arrange(desc(fiscal_year),desc(remittance_musd)) %>%
      select(`Fiscal Year`=fiscal_year, Country=country,
             Region=region, `Million USD`=remittance_musd) %>%
      mutate(`Million USD`=comma(`Million USD`)) %>%
      datatable(rownames=FALSE, filter="top",
                options=list(pageLength=15,scrollX=TRUE),
                class="stripe hover")
  })
  
  output$dt_dist <- renderDT({
    district_map_data %>%
      arrange(desc(total_workers)) %>%
      select(District=district,
             `Total 1981-2026`=total_workers,
             `Recent 2019-Latest`=recent_workers,
             `COVID Drop %`=covid_drop_pct,
             `Recovery Index`=recovery_idx,
             `Growth % 2014-Latest`=growth_pct) %>%
      mutate(
        `Total 1981-2026`   = comma(`Total 1981-2026`),
        `Recent 2019-Latest`  = comma(`Recent 2019-Latest`),
        `COVID Drop %`      = round(`COVID Drop %`,1),
        `Recovery Index`    = round(`Recovery Index`,1),
        `Growth % 2014-Latest`= round(`Growth % 2014-Latest`,1)
      ) %>%
      datatable(rownames=FALSE, filter="top",
                options=list(pageLength=20,scrollX=TRUE),
                class="stripe hover")
  })
  
}

shinyApp(ui=ui, server=server)
