# ==============================================================================
# ui.R — Responsive Bootstrap 5 UI (bslib) for SILC–SHA Advocacy Study Dashboard
# ==============================================================================
# Responsive behavior:
# - Phone (<768px):     Navbar collapses to menu; sidebar closes into a drawer;
#                       KPIs & cards stack cleanly; tables scroll horizontally.
# - Tablet (768–1199px): KPIs wrap 2–3 per row; charts & tables stack cleanly.
# - PC / Laptop (≥1200px): Sidebar stays open; side-by-side cards & full KPI row.
# - Large / 4K Monitor (≥1600px): Content max-width capped at 1840px and centered
#                       so plots never stretch awkwardly wide.
# ==============================================================================

avail_waves_init <- intersect(c("Baseline", "Midline", "Endline"), unique(ANALYTICS$sc_wave_agg$Wave))
if (length(avail_waves_init) == 0) avail_waves_init <- c("Baseline", "Midline", "Endline")
default_wave <- tail(avail_waves_init, 1)

ui <- page_navbar(
  title = span(
    class = "navbar-brand-text",
    "SILC–SHA Advocacy Dashboard"
  ),
  id = "main_nav",
  collapsible = TRUE,
  fillable = FALSE,
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#0F766E",
    secondary = "#1B365D",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),
  header = tags$head(
    shinyjs::useShinyjs(),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$style(HTML("
      /* Base academic callout boxes */
      .method-note {
        background-color: #EFF6FF;
        border-left: 4px solid #1E3A8A;
        padding: 10px 14px;
        border-radius: 6px;
        font-size: 0.9rem;
        color: #1E293B;
        margin-bottom: 14px;
      }
      .privacy-note {
        background-color: #F0FDF4;
        border-left: 4px solid #15803D;
        padding: 10px 14px;
        border-radius: 6px;
        font-size: 0.88rem;
        color: #14532D;
        margin-bottom: 14px;
      }

      /* Prevent horizontal overflow on DataTables & cards across all screens */
      .dataTables_wrapper {
        width: 100%;
        overflow-x: auto;
        -webkit-overflow-scrolling: touch;
      }
      .card-header {
        flex-wrap: wrap;
        gap: 8px;
      }
      .bslib-gap-spacing {
        gap: 1rem;
      }

      /* KPI sizing — Main Map tab */
      .kpi-row {
        margin-bottom: 1rem;
      }
      .kpi-row .bslib-value-box {
        min-height: 98px;
      }
      .kpi-row .value-box-title {
        font-size: 0.82rem;
      }
      .kpi-row .value-box-value {
        font-size: 1.5rem;
        font-weight: 700;
      }

      /* Compact KPI sizing — Sociodemographics (Table 4.1) tab */
      .demo-kpi-row .bslib-value-box {
        min-height: 78px;
      }
      .demo-kpi-row .value-box-title {
        font-size: 0.76rem !important;
      }
      .demo-kpi-row .value-box-value {
        font-size: 1.18rem !important;
        font-weight: 700;
      }
      .demo-kpi-row .value-box-showcase {
        font-size: 1.3rem !important;
      }

      /* Responsive map & chart heights */
      .responsive-map .leaflet-container {
        min-height: 360px;
      }

      /* Phone (< 768px) */
      @media (max-width: 767.98px) {
        .navbar-brand-text {
          font-size: 1rem;
        }
        .kpi-row .value-box-value {
          font-size: 1.25rem;
        }
        .demo-kpi-row .value-box-value {
          font-size: 1.05rem !important;
        }
        .method-note, .privacy-note {
          font-size: 0.82rem;
          padding: 8px 10px;
        }
        .card-header {
          font-size: 0.92rem;
        }
      }

      /* Tablet (768px – 1199px) */
      @media (min-width: 768px) and (max-width: 1199.98px) {
        .kpi-row .value-box-value {
          font-size: 1.35rem;
        }
      }

      /* Large / Ultrawide Monitors (>= 1600px) */
      @media (min-width: 1600px) {
        .bslib-page-navbar > .bslib-sidebar-layout > .main > .tab-content {
          max-width: 1840px;
          margin-left: auto;
          margin-right: auto;
        }
      }
    "))
  ),
  
  # ----------------------------------------------------------------------------
  # RESPONSIVE SIDEBAR (Open on Desktop/PC, Collapsible Drawer on Phone/Tablet)
  # ----------------------------------------------------------------------------
  sidebar = sidebar(
    width = 290,
    open = list(desktop = "open", mobile = "closed"),
    title = "Study Filters",
    selectInput(
      "sel_county",
      label = "County",
      choices = c("All Counties", "Kisumu", "Siaya", "Vihiga"),
      selected = "All Counties"
    ),
    shinyWidgets::pickerInput(
      inputId = "sel_subcounties",
      label = "Sub-County Clusters",
      choices = sort(unique(SPATIAL$sc_join_df$SubCounty)),
      selected = sort(unique(SPATIAL$sc_join_df$SubCounty)),
      multiple = TRUE,
      options = shinyWidgets::pickerOptions(
        liveSearch = TRUE,
        liveSearchPlaceholder = "Search sub-county...",
        actionsBox = TRUE,
        selectedTextFormat = "count > 2",
        countSelectedText = "{0} sub-counties selected",
        noneSelectedText = "All sub-counties",
        container = "body"
      )
    ),
    checkboxGroupInput(
      "sel_arms",
      label = "Study Arm",
      choices = c("Intervention", "Control"),
      selected = c("Intervention", "Control"),
      inline = TRUE
    ),
    selectInput(
      "sel_wave",
      label = "Survey Wave (Map & Snapshot KPIs)",
      choices = avail_waves_init,
      selected = default_wave
    ),
    actionButton(
      "btn_reset",
      label = "Reset All Filters",
      icon = icon("rotate-left"),
      class = "btn-sm btn-outline-secondary w-100 mt-1"
    ),
    hr(),
    div(
      style = "font-size: 0.84rem; color: #334155;",
      tags$strong("Study Hierarchy"),
      tags$ul(
        style = "padding-left: 1.1rem; margin-top: 6px; margin-bottom: 8px;",
        tags$li("3 Counties (Kisumu, Siaya, Vihiga)"),
        tags$li("13 Sub-County Clusters (6 Int, 7 Ctrl)"),
        tags$li("24 SILC Groups (12 Int, 12 Ctrl)"),
        tags$li("315 Baseline | 311 Midline | 314 Endline")
      ),
      tags$small(
        class = "text-muted",
        paste0("\U0001F512 Privacy Mode: ", ANALYTICS$source_mode)
      )
    )
  ),
  
  # ----------------------------------------------------------------------------
  # TAB 1: STUDY AREA MAP & COHORT KPIs
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Study Area Map",
    icon = icon("map-location-dot"),
    div(
      class = "kpi-row",
      layout_column_wrap(
        width = "185px",
        fill = FALSE,
        value_box(
          title = textOutput("kpi_wave_label", inline = TRUE),
          value = textOutput("kpi_n", inline = TRUE),
          theme = "light",
          showcase = icon("users")
        ),
        value_box(
          title = "SILC Groups",
          value = textOutput("kpi_groups", inline = TRUE),
          theme = "light"
        ),
        value_box(
          title = "Clusters",
          value = textOutput("kpi_clusters", inline = TRUE),
          theme = "light"
        ),
        value_box(
          title = "SHA Registration",
          value = textOutput("kpi_enr", inline = TRUE),
          theme = value_box_theme(bg = "#E6F4F1", fg = "#0F766E")
        ),
        value_box(
          title = "Reg. + Payment",
          value = textOutput("kpi_pay", inline = TRUE),
          theme = value_box_theme(bg = "#FEF3C7", fg = "#B45309")
        )
      )
    ),
    layout_columns(
      col_widths = breakpoints(sm = c(12, 12), lg = c(8, 4)),
      card(
        full_screen = TRUE,
        class = "responsive-map",
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Interactive Study Area Map (Kisumu, Siaya & Vihiga)"),
          downloadButton("dl_map_html", "Download Map (HTML)", class = "btn-sm btn-outline-primary")
        ),
        leafletOutput("study_map", height = 520),
        card_footer(
          class = "text-muted small",
          "Teal = Intervention | Amber = Comparison (Control) | Gray = Non-study sub-counties. Markers represent approximate SILC group locations."
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Sub-County Summary (Selected Wave)"),
        DTOutput("tbl_sc_map")
      )
    )
  ),
  
  # ----------------------------------------------------------------------------
  # TAB 2: PARTICIPANT SOCIODEMOGRAPHICS (TABLE 4.1)
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Sociodemographics (Table 4.1)",
    icon = icon("id-card"),
    div(
      class = "kpi-row demo-kpi-row",
      layout_column_wrap(
        width = "210px",
        fill = FALSE,
        value_box(
          title = "Baseline Participants (Filtered)",
          value = textOutput("demo_kpi_n", inline = TRUE),
          theme = "light",
          showcase = icon("users")
        ),
        value_box(
          title = "Median Age (IQR)",
          value = textOutput("demo_kpi_age", inline = TRUE),
          theme = "light",
          showcase = icon("calendar")
        ),
        value_box(
          title = "Female Participants",
          value = textOutput("demo_kpi_female", inline = TRUE),
          theme = value_box_theme(bg = "#E6F4F1", fg = "#0F766E")
        ),
        value_box(
          title = "Rural Residence",
          value = textOutput("demo_kpi_rural", inline = TRUE),
          theme = value_box_theme(bg = "#FEF3C7", fg = "#B45309")
        )
      )
    ),
    layout_columns(
      col_widths = breakpoints(sm = c(12, 12), lg = c(7, 5)),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Baseline Sociodemographic Distribution (Filtered)"),
          downloadButton("dl_demo_png", "300 DPI PNG", class = "btn-sm btn-outline-primary")
        ),
        selectInput(
          "sel_demo_var",
          label = "Select Sociodemographic Variable (Table 4.1)",
          choices = names(DEMO_CAT_ORDER),
          selected = "Education level",
          width = "100%"
        ),
        plotlyOutput("plot_demo_bar", height = 380)
      ),
      card(
        full_screen = TRUE,
        card_header("Filtered Arm Breakdown (Aggregated)"),
        DTOutput("tbl_demo_filtered")
      )
    ),
    card(
      full_screen = TRUE,
      class = "mt-3",
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Table 4.1: Full-Study Baseline Sociodemographic Characteristics (N = 315)"),
        downloadButton("dl_table41_csv", "Download Table 4.1 (CSV)", class = "btn-sm btn-success")
      ),
      DTOutput("tbl_table41_full"),
      card_footer(
        class = "text-muted small",
        "Continuous variables reported as median (IQR) with Wilcoxon rank-sum p-values; categorical variables reported as n (%) with Pearson's chi-squared p-values. Absolute SMDs >0.20 indicate meaningful baseline imbalance (age, marital status, occupation, residence)."
      )
    )
  ),
  
  # ----------------------------------------------------------------------------
  # TAB 3: LONGITUDINAL TRAJECTORIES & DiD ANALYSIS
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Trajectories & DiD",
    icon = icon("chart-line"),
    layout_columns(
      col_widths = breakpoints(sm = c(12, 12), lg = c(6, 6)),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("SHA Registration Trajectory"),
          downloadButton("dl_traj_enr_png", "300 DPI PNG", class = "btn-sm btn-outline-primary")
        ),
        plotlyOutput("plot_traj_enr", height = 340)
      ),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Combined Registration & Payment Trajectory"),
          downloadButton("dl_traj_pay_png", "300 DPI PNG", class = "btn-sm btn-outline-primary")
        ),
        plotlyOutput("plot_traj_pay", height = 340)
      )
    ),
    div(
      class = "method-note mt-3",
      tags$b("Methodological Guardrail: "),
      "Participant fixed-effects DiD point estimates and 95% wild cluster bootstrap confidence sets below are anchored to the full balanced study panel (",
      tags$b("n = 314; 628 participant-waves; G = 13 sub-county clusters; 9,999 replications"),
      ") so finite-sample cluster inference remains valid regardless of descriptive geographic filters."
    ),
    layout_columns(
      col_widths = breakpoints(sm = c(12, 12), lg = c(7, 5)),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Full-Study DiD & 95% Wild Cluster Bootstrap Confidence Sets"),
          downloadButton("dl_did_png", "300 DPI PNG", class = "btn-sm btn-outline-primary")
        ),
        plotlyOutput("plot_did", height = 320)
      ),
      card(
        card_header("Baseline-to-Endline Deltas"),
        tags$p(tags$strong("Descriptive Delta (Current Filter)"), class = "mb-1 small"),
        DTOutput("tbl_did_filtered"),
        hr(),
        tags$p(tags$strong("Full-Study Wild Cluster Bootstrap (Table 4.4)"), class = "mb-1 small"),
        DTOutput("tbl_did_full")
      )
    )
  ),
  
  # ----------------------------------------------------------------------------
  # TAB 4: DETERMINANTS OF ENDLINE ENROLLMENT (FOREST PLOT)
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Determinants (Forest Plot)",
    icon = icon("tree"),
    div(
      class = "method-note",
      tags$b("Model Specification: "),
      "Multivariable modified Poisson GLM (log link, exponentiated adjusted Prevalence Ratios [aPR]) estimated on complete-case endline data (",
      tags$b("n = 314"), ") with standard errors clustered at the sub-county level (", tags$b("G = 13"), "). ",
      tags$br(),
      tags$small(class = "text-muted", ANALYTICS$fp_msg)
    ),
    card(
      full_screen = TRUE,
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Forest Plot — Adjusted Prevalence Ratios (aPR, 95% CI)"),
        downloadButton("dl_forest_png", "300 DPI PNG", class = "btn-sm btn-outline-primary")
      ),
      plotlyOutput("plot_forest", height = 620)
    ),
    div(
      class = "mt-3",
      accordion(
        open = FALSE,
        accordion_panel(
          title = "View Aggregated Regression Table (aPR, 95% CI, p-value)",
          DTOutput("tbl_forest")
        )
      )
    )
  ),
  
  # ----------------------------------------------------------------------------
  # TAB 5: BASELINE BALANCE (LOVE PLOT) & AGGREGATED SUMMARIES ONLY
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Baseline Balance & Summaries",
    icon = icon("scale-balanced"),
    card(
      full_screen = TRUE,
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Baseline Covariate Balance — Standardized Mean Differences (Love Plot)"),
        downloadButton("dl_love_png", "300 DPI PNG", class = "btn-sm btn-outline-primary")
      ),
      plotlyOutput("plot_love", height = 370)
    ),
    div(
      class = "privacy-note mt-3",
      tags$b("\U0001F512 Data Privacy Protection: "),
      "Participant-level records are strictly excluded from display and download. Only aggregated sub-county and arm summaries are shown below."
    ),
    card(
      full_screen = TRUE,
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Aggregated Sub-County Summary (Selected Wave)"),
        downloadButton("dl_agg_csv", "Download Aggregated Summary (CSV)", class = "btn-sm btn-success")
      ),
      DTOutput("tbl_agg_summary")
    )
  )
)