
library(shiny)

# Load all modules
source(file.path("R", "ogrenme.R"))
source(file.path("R", "moving_average.R"))
source(file.path("R", "stationary_series.R"))
source(file.path("R", "trend.R"))
source(file.path("R", "time_series.R"))
source(file.path("R", "data_center.R"))

# Assignment 3: aggregate planning modules (use a separate planning dataset)
source(file.path("R", "aggregate_data.R"))
source(file.path("R", "aggregate_heuristic.R"))
source(file.path("R", "aggregate_lp.R"))
source(file.path("R", "aggregate_transport.R"))
source(file.path("R", "aggregate_disaggregation.R"))

# Assignment 4: facility layout and location modules
source(file.path("R", "facility_fromto.R"))
source(file.path("R", "facility_assignment.R"))
source(file.path("R", "facility_craft.R"))
source(file.path("R", "location_rating_breakeven.R"))
source(file.path("R", "location_load_gravity.R"))
source(file.path("R", "location_single_facility.R"))

# Assignment 5: Inventory Planning modules
source(file.path("R", "inventory_common.R"))
source(file.path("R", "inventory_abc.R"))
source(file.path("R", "inventory_eoq.R"))
source(file.path("R", "inventory_epq.R"))
source(file.path("R", "inventory_discount.R"))
source(file.path("R", "inventory_newsvendor.R"))

# Initial shared dataset
initial_data <- c(
  120, 126, 123, 132, 138,
  135, 145, 149, 144, 155,
  161, 158, 169, 174, 171,
  181, 188, 185, 196, 201
)

ui <- fluidPage(
  tags$head(
    tags$meta(
      name = "viewport",
      content = "width=device-width, initial-scale=1"
    ),
    tags$style(HTML("
      :root {
        --navy: #111827;
        --navy-2: #1E293B;
        --lavender: #A78BFA;
        --background: #F3F5F9;
        --white: #FFFFFF;
        --text: #1F2937;
        --muted: #64748B;
        --border: #E2E8F0;
      }

      * { box-sizing: border-box; }

      body {
        margin: 0;
        background: var(--background);
        color: var(--text);
        font-family: 'Segoe UI', Arial, sans-serif;
        font-size: 14px;
      }

      .container-fluid {
        width: 100%;
        padding: 0;
      }

      .sidebar {
        position: fixed;
        top: 0;
        left: 0;
        bottom: 0;
        width: 250px;
        padding: 30px 18px;
        background: linear-gradient(180deg, #111827, #1E293B);
        color: white;
        z-index: 1000;
        overflow-y: auto;
      }

      .brand {
        font-size: 21px;
        font-weight: 800;
        letter-spacing: 1.2px;
        padding: 0 12px 5px;
      }

      .brand-subtitle {
        color: #A78BFA;
        font-size: 10px;
        letter-spacing: 2px;
        padding: 0 12px 30px;
      }

      .menu-label {
        color: #94A3B8;
        font-size: 10px;
        font-weight: 700;
        letter-spacing: 2px;
        padding: 0 12px 12px;
      }

      .sidebar .nav > li > a {
        color: #CBD5E1;
        padding: 13px 14px;
        margin: 5px 0;
        border-radius: 10px;
        font-size: 13px;
      }

      .sidebar .nav > li > a:hover {
        color: white;
        background: rgba(167,139,250,0.12);
      }

      .main-area {
        margin-left: 250px;
        padding: 30px;
      }

      .page-header {
        margin-bottom: 24px;
      }

      .page-header h2 {
        color: #111827;
        font-weight: 800;
      }

      .top-tag {
        display: inline-block;
        color: #6D28D9;
        background: #EDE9FE;
        padding: 6px 10px;
        border-radius: 6px;
        font-size: 10px;
        font-weight: 800;
        letter-spacing: 1px;
      }

      .page-description {
        color: #64748B;
        line-height: 1.7;
      }

      .welcome-card,
      .content-panel,
      .module-card {
        background: white;
        border: 1px solid #E2E8F0;
        border-radius: 14px;
        padding: 22px;
        margin-bottom: 20px;
        box-shadow: 0 4px 14px rgba(15,23,42,.04);
      }

      .welcome-card {
        border-left: 4px solid #A78BFA;
      }

      .module-card h4,
      .content-panel h4 {
        color: #1E293B;
        font-weight: 750;
      }

      .module-card p,
      .content-panel p {
        color: #64748B;
        line-height: 1.7;
      }

      .module-icon {
        color: #8B5CF6;
        font-size: 24px;
        margin-bottom: 12px;
      }

      .module-card {
        height: 100%;
        display: flex;
        flex-direction: column;
      }
      .module-card p { flex: 1 1 auto; }
      .module-card .module-action {
        margin-top: auto;
        align-self: flex-start;
      }

      /* Consistent card sizing for the five Overview groups and their modules. */
      .overview-grid {
        display: grid;
        grid-template-columns: repeat(3, minmax(0, 1fr));
        grid-auto-rows: 1fr;
        gap: 18px;
        align-items: stretch;
      }
      .overview-grid .module-card {
        min-height: 238px;
        height: 100%;
        margin: 0;
        padding: 22px;
      }
      .overview-grid .module-card h4 {
        min-height: 42px;
        line-height: 1.35;
        margin: 0 0 10px;
      }
      .overview-grid .module-card p {
        flex: 1 1 auto;
        margin-bottom: 18px;
      }
      .overview-intro { margin-bottom: 22px; }
      .overview-section { margin-top: 22px; }
      .group-page-header { margin-bottom: 22px; }
      .group-page-header .btn { margin-top: 8px; }

      .overview-start {
        margin-top: 22px;
        padding-top: 18px;
        border-top: 1px solid #E2E8F0;
      }
      .overview-start h4 {
        color: #1E293B;
        font-size: 15px;
        font-weight: 750;
        margin: 0 0 6px;
      }
      .overview-start p {
        color: #64748B;
        line-height: 1.6;
        margin-bottom: 12px;
      }
      .overview-start-actions {
        display: flex;
        flex-wrap: wrap;
        gap: 10px;
      }
      .overview-start-actions .btn { margin: 0; }
      .overview-start-note {
        display: block;
        margin-top: 10px;
        color: #64748B;
        font-size: 12px;
      }

      /* Collapsible navigation; the sidebar remains available on every page. */
      .sidebar {
        transition: transform .22s ease;
      }
      .main-area {
        transition: margin-left .22s ease;
      }
      #sidebar-toggle {
        position: fixed;
        top: 14px;
        left: 196px;
        z-index: 1101;
        width: 38px;
        height: 38px;
        border: 1px solid rgba(255,255,255,.18);
        border-radius: 9px;
        background: #263449;
        color: #FFFFFF;
        font-size: 18px;
        line-height: 1;
        cursor: pointer;
        box-shadow: 0 3px 10px rgba(15,23,42,.18);
      }
      #sidebar-toggle:hover { background: #37465E; }
      body.sidebar-collapsed .sidebar {
        transform: translateX(-100%);
      }
      body.sidebar-collapsed .main-area {
        margin-left: 0;
        padding-top: 68px;
      }
      body.sidebar-collapsed #sidebar-toggle {
        left: 14px;
        background: #111827;
        border-color: #334155;
      }

      @media(max-width: 1100px) {
        .overview-grid { grid-template-columns: repeat(2, minmax(0, 1fr)); }
      }
      @media(max-width: 800px) {
        .sidebar {
          position: fixed;
          width: 250px;
          padding: 18px;
          transform: translateX(-100%);
        }
        body:not(.sidebar-collapsed) .sidebar {
          transform: translateX(0);
        }
        .brand-subtitle { padding-bottom: 18px; }
        .main-area {
          margin-left: 0;
          padding: 62px 15px 20px;
        }
        #sidebar-toggle { left: 14px; }
        body:not(.sidebar-collapsed) #sidebar-toggle { left: 196px; }
      }
      @media(max-width: 650px) {
        .overview-grid { grid-template-columns: 1fr; }
        .overview-grid .module-card { min-height: 210px; }
      }

      .section-title {
        color: #1E293B;
        font-weight: 750;
        margin: 25px 0 16px;
      }

      .form-control {
        border: 1px solid #CBD5E1;
        border-radius: 8px;
        box-shadow: none;
      }

      .btn-primary {
        background: #1E293B;
        border-color: #1E293B;
        border-radius: 8px;
      }

      .btn-primary:hover {
        background: #334155;
        border-color: #334155;
      }
      .measurement-settings {
        display: grid;
        grid-template-columns: minmax(150px, 1.15fr) minmax(130px, 1fr) minmax(130px, 1fr);
        gap: 18px;
        align-items: center;
        background: #FFFFFF;
        border: 1px solid #E2E8F0;
        border-left: 3px solid #A78BFA;
        border-radius: 10px;
        margin-bottom: 20px;
        padding: 12px 16px;
      }
      .measurement-title { font-size: 14px; color: #1E293B; font-weight: 700; }
      .measurement-note { font-size: 11px; color: #64748B; margin-top: 4px; line-height: 1.4; }
      .measurement-settings .form-group { margin-bottom: 0; width: 100%; }
      .measurement-settings .selectize-control { margin-bottom: 0; }
      .measurement-settings .control-label { font-size: 11px; color: #64748B; }
      .measurement-settings .selectize-input { border-radius: 7px; }
      @media (max-width: 650px) {
        .measurement-settings { grid-template-columns: minmax(0, 1fr); gap: 8px; }
      }

    ")),
    tags$script(HTML(r"---(
      (function () {
        var settings = {product: 'units', currency: 'currency units'};
        function label(text) {
          var singular = settings.product === 'units' ? 'unit' : settings.product;
          return text.replace(/lead-time units|time units|currency units|product units|\bunits\b|(?:\/\s*|per |capacity )unit\b/g, function (m) {
            if (m === 'lead-time units' || m === 'time units') return m;
            if (m === 'currency units') return settings.currency;
            if (m === 'product units' || m === 'units') return settings.product;
            return m.slice(0, -4) + singular;
          });
        }
        function refresh() {
          document.querySelectorAll('[data-ppc-unit-label]').forEach(function (node) {
            var value = label(node.getAttribute('data-ppc-unit-label'));
            if (node.textContent !== value) node.textContent = value;
          });
        }
        $(function () {
          Shiny.addCustomMessageHandler('ppc_measurement_labels', function (value) {
            settings = value;
            refresh();
          });
          ['page_content', 'measurement_page_heading'].forEach(function (id) {
            var container = document.getElementById(id);
            if (container) new MutationObserver(refresh).observe(container, {childList: true, subtree: true});
          });
          refresh();
        });
      })();
    )---"))
  ),
  
  tags$button(
    id = "sidebar-toggle",
    type = "button",
    title = "Show or hide navigation",
    `aria-label` = "Show or hide navigation",
    `aria-expanded` = "true",
    onclick = "document.body.classList.toggle('sidebar-collapsed'); this.setAttribute('aria-expanded', String(!document.body.classList.contains('sidebar-collapsed'))); return false;",
    "☰"
  ),

  div(
    class = "sidebar",
    div(class = "brand", "PRODUCTION"),
    div(class = "brand-subtitle", "PLANNING & ANALYTICS"),
    div(class = "menu-label", "FORECASTING"),
    
    tags$ul(
      class = "nav nav-pills nav-stacked",
      
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','overview',{priority:'event'}); return false;",
        "Overview"
      )),
      
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','learning',{priority:'event'}); return false;",
        "Learning Curve"
      )),
      
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','moving',{priority:'event'}); return false;",
        "Moving Average"
      )),
      
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','stationary',{priority:'event'}); return false;",
        "Stationary Series"
      )),
      
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','trend',{priority:'event'}); return false;",
        "Trend Forecasting"
      )),
      
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','time_series',{priority:'event'}); return false;",
        "Time Series Analysis"
      )),
      
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','data_center',{priority:'event'}); return false;",
        "Data Center"
      )),

      # Assignment 3 — separate group in the same sidebar
      tags$li(tags$div(
        class = "menu-label",
        style = "padding-top:22px; padding-bottom:6px;",
        "AGGREGATE PLANNING"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','aggregate_data',{priority:'event'}); return false;",
        "Aggregate Data Center"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','aggregate_heuristic',{priority:'event'}); return false;",
        "Heuristic Plans"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','aggregate_lp',{priority:'event'}); return false;",
        "Linear Programming"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','aggregate_transport',{priority:'event'}); return false;",
        "Transportation Method"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','aggregate_disaggregation',{priority:'event'}); return false;",
        "Disaggregation"
      )),

      tags$li(tags$div(
        class = "menu-label",
        style = "padding-top:22px; padding-bottom:6px;",
        "FACILITY LAYOUT"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','facility_fromto',{priority:'event'}); return false;",
        "From-to Chart"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','facility_assignment',{priority:'event'}); return false;",
        "Assignment Model - Hungarian Method"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','facility_craft',{priority:'event'}); return false;",
        "Pairwise Exchange (CRAFT)"
      )),

      tags$li(tags$div(
        class = "menu-label",
        style = "padding-top:22px; padding-bottom:6px;",
        "FACILITY LOCATION"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','location_rating_breakeven',{priority:'event'}); return false;",
        "Weighted Factor Rating & Break-even"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','location_load_gravity',{priority:'event'}); return false;",
        "Load-distance & Centre of Gravity"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','location_single_facility',{priority:'event'}); return false;",
        "Single New Facility"
      )),
      tags$li(tags$div(
        class = "menu-label",
        style = "padding-top:22px; padding-bottom:6px;",
        "INVENTORY PLANNING"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','inventory_abc',{priority:'event'}); return false;",
        "ABC Analysis"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','inventory_eoq',{priority:'event'}); return false;",
        "EOQ and Reorder Point"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','inventory_epq',{priority:'event'}); return false;",
        "Production Lot Size (EPQ)"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','inventory_discount',{priority:'event'}); return false;",
        "All-units Quantity Discount"
      )),
      tags$li(tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('active_page','inventory_newsvendor',{priority:'event'}); return false;",
        "Single-period (Newsvendor)"
      ))
    )
  ),
  
  div(
    class = "main-area",
    uiOutput("measurement_page_heading"),
    conditionalPanel(
      condition = "output.ppc_show_measurements === true",
      div(class = "measurement-settings",
        div(
          div(class = "measurement-title", "Units & Currency"),
          div(class = "measurement-note", "Choose or type a label. No conversion.")
        ),
        selectizeInput("ppc_product_unit", "Product Unit",
          choices = c("units", "pieces", "kg", "tonnes", "liters", "boxes"),
          selected = "units", width = "100%",
          options = list(create = TRUE, persist = FALSE, maxItems = 1)),
        selectizeInput("ppc_currency", "Currency",
          choices = c("currency units", "TRY", "USD", "EUR", "GBP"),
          selected = "currency units", width = "100%",
          options = list(create = TRUE, persist = FALSE, maxItems = 1))
      )
    ),
    uiOutput("page_content")
  )
)

server <- function(input, output, session) {
  
  shared_data <- reactiveVal(initial_data)
  # Assignment 3 data is independent from forecasting observations.
  shared_aggregate <- reactiveVal(NULL)
  current_page <- reactiveVal("overview")
  unit_settings <- reactive({
    list(product = ppc_unit_label(input$ppc_product_unit, "units"),
         currency = ppc_unit_label(input$ppc_currency, "currency units"))
  })
  output$ppc_show_measurements <- reactive({
    current_page() %in% c("aggregate_data", "aggregate_heuristic", "aggregate_lp", "aggregate_transport", "aggregate_disaggregation", "inventory_abc", "inventory_eoq", "inventory_epq", "inventory_discount", "inventory_newsvendor")
  })
  outputOptions(output, "ppc_show_measurements", suspendWhenHidden = FALSE)
  observe({
    session$sendCustomMessage("ppc_measurement_labels", unit_settings())
  })
  
  observeEvent(input$active_page, {
    current_page(input$active_page)
  }, ignoreInit = TRUE)

  observeEvent(input$back_to_overview, {
    current_page("overview")
  }, ignoreInit = TRUE)
  
  # Connect the central data module
  data_center_server("data_center", shared_data)
  aggregate_data_server("aggregate_data", shared_aggregate, unit_settings)
  
  measurement_module <- reactive({
    page <- current_page()
    switch(page,
      aggregate_data = ppc_ui_units(aggregate_data_ui("aggregate_data")),
      aggregate_heuristic = ppc_ui_units(aggregate_heuristic_ui("aggregate_heuristic")),
      aggregate_lp = ppc_ui_units(aggregate_lp_ui("aggregate_lp")),
      aggregate_transport = ppc_ui_units(aggregate_transport_ui("aggregate_transport")),
      aggregate_disaggregation = ppc_ui_units(aggregate_disaggregation_ui("aggregate_disaggregation")),
      inventory_abc = ppc_ui_units(inventory_abc_ui("inventory_abc")),
      inventory_eoq = ppc_ui_units(inventory_eoq_ui("inventory_eoq")),
      inventory_epq = ppc_ui_units(inventory_epq_ui("inventory_epq")),
      inventory_discount = ppc_ui_units(inventory_discount_ui("inventory_discount")),
      inventory_newsvendor = ppc_ui_units(inventory_newsvendor_ui("inventory_newsvendor")),
      NULL
    )
  })
  is_page_heading <- function(tag) {
    inherits(tag, "shiny.tag") &&
      "page-header" %in% strsplit(as.character(if (is.null(tag$attribs$class)) "" else tag$attribs$class), " ", fixed = TRUE)[[1L]]
  }
  output$measurement_page_heading <- renderUI({
    module <- measurement_module()
    if (is.null(module)) return(NULL)
    tagList(Filter(is_page_heading, module))
  })

  output$page_content <- renderUI({

    page <- current_page()

    module <- measurement_module()
    if (!is.null(module)) {
      return(tagList(Filter(function(tag) !is_page_heading(tag), module)))
    }

    # Common card helpers for the Overview and the five module-group pages.
    overview_card <- function(icon, title, description, page_id, action_label) {
      div(class = "module-card",
        div(class = "module-icon", icon),
        h4(title),
        p(description),
        tags$a(
          href = "#",
          class = "btn btn-primary btn-sm module-action",
          onclick = sprintf(
            "Shiny.setInputValue('active_page','%s',{priority:'event'}); return false;",
            page_id
          ),
          action_label
        )
      )
    }

    overview_section <- function(section_title, items) {
      cards <- lapply(items, function(item) {
        overview_card(
          item$icon, item$title, item$description,
          item$page, item$action
        )
      })
      tagList(
        h3(class = "section-title overview-section", section_title),
        div(class = "overview-grid", cards)
      )
    }

    forecasting_items <- list(
      list(icon="▦", title="Data Center", page="data_center", action="Open Data Center",
           description="Enter or update the shared historical observations used by the forecasting methods."),
      list(icon="◇", title="Learning Curve", page="learning", action="Continue to Learning Curve",
           description="Study how production time changes as cumulative production experience increases."),
      list(icon="▤", title="Moving Average", page="moving", action="Continue to Moving Average",
           description="Create simple and weighted moving-average forecasts from recent observations."),
      list(icon="✦", title="Stationary Series", page="stationary", action="Continue to Stationary Series",
           description="Apply smoothing and seasonal methods to series without a persistent trend."),
      list(icon="↗", title="Trend Forecasting", page="trend", action="Continue to Trend Forecasting",
           description="Model upward or downward patterns using regression and trend-adjusted smoothing."),
      list(icon="⌁", title="Time Series Analysis", page="time_series", action="Continue to Time Series Analysis",
           description="Explore descriptive statistics, autocorrelation, differencing, and ARIMA forecasts.")
    )

    aggregate_items <- list(
      list(icon="▤", title="Aggregate Data Center", page="aggregate_data", action="Start with Aggregate Data",
           description="Upload period demand and working days, and enter workforce, inventory, productivity, and cost assumptions."),
      list(icon="⇄", title="Heuristic Plans", page="aggregate_heuristic", action="Continue to Heuristic Plans",
           description="Compare Chase, Level, and Mixed workforce plans, including fractional and whole-worker results."),
      list(icon="∑", title="Linear Programming", page="aggregate_lp", action="Continue to Linear Programming",
           description="Minimize aggregate planning costs subject to workforce, production-capacity, and inventory constraints."),
      list(icon="▥", title="Transportation Method", page="aggregate_transport", action="Continue to Transportation Method",
           description="Allocate production sources to period demands and compare feasible and optimal transportation plans."),
      list(icon="⊞", title="Disaggregation", page="aggregate_disaggregation", action="Continue to Disaggregation",
           description="Split aggregate production into product families using the textbook square-root allocation rule.")
    )

    layout_items <- list(
      list(icon="⇥", title="From-to Chart", page="facility_fromto", action="Continue to From-to Chart",
           description="Convert department-to-department flows and distances into material-handling cost totals."),
      list(icon="▦", title="Assignment Model - Hungarian Method", page="facility_assignment", action="Continue to Assignment Model",
           description="Assign machines to locations while minimizing total assignment cost and respecting prohibited matches."),
      list(icon="⇄", title="Pairwise Exchange (CRAFT)", page="facility_craft", action="Continue to Pairwise Exchange",
           description="Evaluate pairwise department-location exchanges and improve the layout based on flow-distance cost.")
    )

    location_items <- list(
      list(icon="★", title="Weighted Factor Rating & Break-even", page="location_rating_breakeven", action="Continue to Location Evaluation",
           description="Rank candidate sites using weighted factors and compare their total-cost break-even points."),
      list(icon="⌖", title="Load-distance & Centre of Gravity", page="location_load_gravity", action="Continue to Load-distance",
           description="Compare candidate coordinates with weighted rectilinear or Euclidean distances and calculate the centre of gravity."),
      list(icon="◎", title="Single New Facility", page="location_single_facility", action="Continue to Single New Facility",
           description="Find a new facility location using the Weighted Median Rule and Weiszfeld Method.")
    )

    inventory_items <- list(
      list(icon="▥", title="ABC Analysis", page="inventory_abc", action="Continue to ABC Analysis",
           description="Classify uploaded items by annual dollar volume, cumulative percentage, and user-adjustable A/B/C limits."),
      list(icon="↻", title="EOQ and Reorder Point", page="inventory_eoq", action="Continue to EOQ and Reorder Point",
           description="Calculate order quantity, reorder point, orders per year, lead-time pipeline orders, and annual relevant cost."),
      list(icon="⚙", title="Production Lot Size (EPQ)", page="inventory_epq", action="Continue to EPQ",
           description="Determine production lot size, uptime, downtime, maximum inventory, and annual setup and holding cost."),
      list(icon="◇", title="All-units Quantity Discount", page="inventory_discount", action="Continue to Quantity Discount",
           description="Compare editable all-units price ranges using EOQ candidates and total annual cost including purchase cost."),
      list(icon="▣", title="Single-period (Newsvendor)", page="inventory_newsvendor", action="Continue to Newsvendor",
           description="Balance overage and underage costs to determine the order-up-to level for normal or discrete demand.")
    )

    group_definitions <- list(
      group_forecasting = list(
        title = "Forecasting",
        description = "Estimate future requirements using historical observations, trend, smoothing, seasonal, and time-series methods.",
        items = forecasting_items
      ),
      group_aggregate = list(
        title = "Aggregate Planning",
        description = "Translate demand and capacity assumptions into workforce, production, inventory, and cost plans.",
        items = aggregate_items
      ),
      group_layout = list(
        title = "Facility Layout",
        description = "Evaluate department flows, machine assignments, and alternative facility layouts.",
        items = layout_items
      ),
      group_location = list(
        title = "Facility Location",
        description = "Compare candidate sites and determine suitable locations using cost, distance, and optimization methods.",
        items = location_items
      ),
      group_inventory = list(
        title = "Inventory Planning",
        description = "Determine how much to order or produce, when to replenish, and the annual cost of the inventory policy.",
        items = inventory_items
      )
    )

    if (page == "overview") {

      group_cards <- list(
        list(icon="⌁", title="Forecasting", page="group_forecasting", action="Explore Forecasting",
             description="Estimate future demand and understand historical data patterns across six tools."),
        list(icon="⇄", title="Aggregate Planning", page="group_aggregate", action="Explore Aggregate Planning",
             description="Plan workforce, production, inventory, and costs with five planning tools."),
        list(icon="▦", title="Facility Layout", page="group_layout", action="Explore Facility Layout",
             description="Analyze material flows, machine assignments, and department arrangements."),
        list(icon="⌖", title="Facility Location", page="group_location", action="Explore Facility Location",
             description="Evaluate candidate sites and calculate suitable locations for facilities."),
        list(icon="▥", title="Inventory Planning", page="group_inventory", action="Explore Inventory Planning",
             description="Set order quantities, reorder points, production lots, discounts, and single-period policies.")
      )

      tagList(
        div(class="page-header",
          div(class="top-tag", "PRODUCTION & OPERATIONS"),
          h2("Production Planning and Control System"),
          p(class="page-description",
            "An interactive decision-support application for applying Production Planning and Control methods to forecasting, production, facility, and inventory decisions.")
        ),
        div(class="welcome-card overview-intro",
          h3("Turn Data into Better Decisions"),
          p("Explore the five main areas of the system. Select a category to see its tools, then continue to the method you need.")
        ),
        overview_section("Explore the System", group_cards),
        div(class="welcome-card overview-start",
          h4("Start with Data"),
          p("For forecasting and aggregate planning, begin by loading or entering the relevant shared data. You can then open any method from the sidebar or its category page."),
          div(class="overview-start-actions",
            tags$a(
              href = "#",
              class = "btn btn-primary btn-sm",
              onclick = "Shiny.setInputValue('active_page','data_center',{priority:'event'}); return false;",
              "Open Forecasting Data Center"
            ),
            tags$a(
              href = "#",
              class = "btn btn-primary btn-sm",
              onclick = "Shiny.setInputValue('active_page','aggregate_data',{priority:'event'}); return false;",
              "Open Aggregate Planning Data Center"
            )
          ),
          span(class="overview-start-note",
            "Facility Layout, Facility Location, and Inventory Planning collect their inputs within their respective methods.")
        )
      )

    } else if (page %in% names(group_definitions)) {

      group <- group_definitions[[page]]

      tagList(
        div(class="group-page-header",
          div(class="top-tag", "PRODUCTION & OPERATIONS"),
          h2(group$title),
          p(class="page-description", group$description),
          actionLink(
            "back_to_overview",
            label = "← Back to Overview",
            class = "btn btn-default btn-sm"
          )
        ),
        overview_section(paste(group$title, "Modules"), group$items)
      )

    } else if (page == "learning") {
      learning_ui("learning")
    } else if (page == "moving") {
      moving_average_ui("moving_average")
    } else if (page == "stationary") {
      stationary_ui("stationary")
    } else if (page == "trend") {
      trend_ui("trend")
    } else if (page == "time_series") {
      time_series_ui("time_series")
    } else if (page == "data_center") {
      data_center_ui("data_center")
    } else if (page == "facility_fromto") {
      facility_fromto_ui("facility_fromto")
    } else if (page == "facility_assignment") {
      facility_assignment_ui("facility_assignment")
    } else if (page == "facility_craft") {
      facility_craft_ui("facility_craft")
    } else if (page == "location_rating_breakeven") {
      location_rating_breakeven_ui("location_rating_breakeven")
    } else if (page == "location_load_gravity") {
      location_load_gravity_ui("location_load_gravity")
    } else if (page == "location_single_facility") {
      location_single_facility_ui("location_single_facility")
    }
  })

  # All forecasting modules use the same shared dataset
  learning_server("learning")
  moving_average_server("moving_average", shared_data)
  stationary_server("stationary", shared_data)
  trend_server("trend", shared_data)
  time_series_server("time_series", shared_data)

  # Assignment 3 methods share the same aggregate-planning inputs.
  aggregate_heuristic_server("aggregate_heuristic", shared_aggregate, unit_settings)
  aggregate_lp_server("aggregate_lp", shared_aggregate, unit_settings)
  aggregate_transport_server("aggregate_transport", shared_aggregate, unit_settings)
  aggregate_disaggregation_server("aggregate_disaggregation", shared_aggregate, unit_settings)

  # Assignment 4 modules
  facility_fromto_server("facility_fromto")
  facility_assignment_server("facility_assignment")
  facility_craft_server("facility_craft")
  location_rating_breakeven_server("location_rating_breakeven")
  location_load_gravity_server("location_load_gravity")
  location_single_facility_server("location_single_facility")

  # Assignment 5: Inventory Planning modules
  inventory_abc_server("inventory_abc", unit_settings)
  inventory_eoq_server("inventory_eoq", unit_settings)
  inventory_epq_server("inventory_epq", unit_settings)
  inventory_discount_server("inventory_discount", unit_settings)
  inventory_newsvendor_server("inventory_newsvendor", unit_settings)
}

shinyApp(ui = ui, server = server)
