# Assignment 5 - Production Lot Size (EPQ)

inventory_epq_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class="page-header",
      shiny::div(class="top-tag", "INVENTORY PLANNING"),
      shiny::h2("Production Lot Size (EPQ)"),
      shiny::p(class="page-description", "Calculate the economic production quantity for items manufactured inside the plant.")),
    shiny::div(class="content-panel",
      shiny::h4("1. Demand, Production, and Time Inputs"),
      shiny::fluidRow(
        shiny::column(4, shiny::numericInput(ns("demand"), "Demand Rate (units per selected time unit)", 1200, min=0.000001)),
        shiny::column(4, shiny::selectInput(ns("demand_unit"), "Demand Time Unit", c("Day"="day", "Week"="week", "Month"="month", "Year"="year"), selected="year")),
        shiny::column(4, shiny::numericInput(ns("working_days"), "Working Days per Year (days/year)", 250, min=1))
      ),
      shiny::fluidRow(
        shiny::column(6, shiny::numericInput(ns("production_rate"), "Production Rate P (units per selected time unit)", 300, min=0.000001)),
        shiny::column(6, shiny::selectInput(ns("production_unit"), "Production Rate Time Unit", c("Day"="day", "Week"="week", "Month"="month", "Year"="year"), selected="day"))
      ),
      shiny::p("All demand, lead-time, and production rates are converted to working days before calculation. A day is one working day; weeks use 52 periods/year and months use 12 periods/year."),
      shiny::h4("2. Cost Inputs"),
      shiny::fluidRow(
        shiny::column(4, shiny::numericInput(ns("setup_cost"), "Setup Cost (currency units/setup)", 100, min=0)),
        shiny::column(4, shiny::numericInput(ns("unit_cost"), "Unit Cost c (currency units/unit)", 20, min=0)),
        shiny::column(4, shiny::radioButtons(ns("holding_method"), "Holding Cost Input Method",
          choices=c("Direct annual h"="direct", "Annual rate I × unit cost c"="rate"), selected="direct", inline=TRUE))
      ),
      shiny::conditionalPanel(condition=sprintf("input['%s'] == 'direct'", ns("holding_method")),
        shiny::numericInput(ns("h_direct"), "Annual Holding Cost h (currency units/unit/year)", 4, min=0.000001)),
      shiny::conditionalPanel(condition=sprintf("input['%s'] == 'rate'", ns("holding_method")),
        shiny::numericInput(ns("interest_rate"), "Annual Carrying Rate I (%)", 20, min=0.000001, max=1000)),
      shiny::actionButton(ns("calculate"), "Calculate EPQ", class="btn-primary"),
      shiny::p(style="margin-top:12px;", shiny::textOutput(ns("status")))
    ),
    shiny::div(class="content-panel",
      shiny::h4("3. EPQ Results"),
      shiny::tableOutput(ns("result_table")),
      shiny::downloadButton(ns("download_policy"), "Download Policy Table (CSV)"),
      shiny::h4("4. Inventory Level During a Production Cycle"),
      shiny::plotOutput(ns("inventory_plot"), height="380px"),
      shiny::strong(shiny::textOutput(ns("summary")))
    )
  )
}

inventory_epq_server <- function(id, unit_settings = ppc_default_units) {
  shiny::moduleServer(id, function(input, output, session) {
    render_table_with_units <- function(expr, ...) {
      code <- substitute(expr)
      env <- parent.frame()
      shiny::renderTable(ppc_table_units(eval(code, envir = new.env(parent = env)), unit_settings()), ...)
    }
    render_text_with_units <- function(expr, ...) {
      code <- substitute(expr)
      env <- parent.frame()
      shiny::renderText(ppc_label(eval(code, envir = new.env(parent = env)), unit_settings()), ...)
    }

    result <- shiny::reactiveVal(NULL)
    status <- shiny::reactiveVal("Enter production and demand data, then calculate EPQ.")
    shiny::observeEvent(input$calculate, {
      tryCatch({
        vals <- c(input$demand, input$production_rate, input$working_days, input$setup_cost, input$unit_cost)
        if (anyNA(vals) || any(!is.finite(vals)) || input$demand <= 0 || input$production_rate <= 0 ||
            input$working_days <= 0 || input$setup_cost <= 0 || input$unit_cost < 0) stop("Enter complete, nonnegative inputs; demand, production rate, and working days must be positive.")
        H <- inventory_holding_cost(input$holding_method, input$h_direct, input$interest_rate, input$unit_cost)
        if (!is.finite(H) || H <= 0) stop("Annual holding cost must be greater than zero.")
        demand_day <- inventory_demand_to_daily(input$demand, input$demand_unit, input$working_days)
        production_day <- inventory_demand_to_daily(input$production_rate, input$production_unit, input$working_days)
        if (!is.finite(demand_day) || !is.finite(production_day) || production_day <= demand_day) {
          stop("Production rate P must be greater than demand rate lambda (P > lambda) after time-unit conversion.")
        }
        annual_demand <- demand_day * input$working_days
        factor <- 1 - demand_day / production_day
        q_exact <- sqrt(2 * annual_demand * input$setup_cost / (H * factor))
        q_policy <- ceiling(q_exact)
        max_inventory <- q_policy * factor
        uptime_days <- q_policy / production_day
        cycle_days <- q_policy / demand_day
        downtime_days <- max(0, cycle_days - uptime_days)
        setup_annual <- annual_demand / q_policy * input$setup_cost
        holding_annual <- H * max_inventory / 2
        total_annual <- setup_annual + holding_annual
        tbl <- data.frame(
          Metric=c("Annual Demand", "Production Rate P", "Demand Rate lambda", "EPQ (unrounded)", "Production Lot Size (rounded up)",
            "Uptime", "Downtime", "Maximum Inventory", "Annual Setup Cost", "Annual Holding Cost", "Annual Relevant Total Cost"),
          Value=c(annual_demand, production_day, demand_day, q_exact, q_policy, uptime_days, downtime_days,
            max_inventory, setup_annual, holding_annual, total_annual),
          Units=c("units/year", "units/working day", "units/working day", "units", "units", "working days", "working days",
            "units", "currency units/year", "currency units/year", "currency units/year"),
          check.names=FALSE
        )
        result(list(table=tbl, q=q_policy, demand_day=demand_day, production_day=production_day,
          max_inventory=max_inventory, uptime=uptime_days, downtime=downtime_days, cycle=cycle_days,
          setup=setup_annual, holding=holding_annual, total=total_annual))
        status("EPQ calculated. P > lambda was checked after converting both rates to working days.")
      }, error=function(e) { result(NULL); status(paste("Could not calculate EPQ:", conditionMessage(e))); shiny::showNotification(conditionMessage(e), type="error", duration=NULL) })
    })
    output$status <- shiny::renderText(status())
    output$result_table <- render_table_with_units({ shiny::req(result())$table }, striped=TRUE, bordered=TRUE, digits=2)
    output$summary <- render_text_with_units({
      r <- shiny::req(result())
      sprintf("Produce %d units per lot for %.2f working days, then use inventory for %.2f working days; maximum inventory is %.2f units.",
        r$q, r$uptime, r$downtime, r$max_inventory)
    })
    output$inventory_plot <- shiny::renderPlot({
      r <- shiny::req(result())
      t <- seq(0, r$cycle, length.out=250)
      level <- ifelse(t <= r$uptime,
        (r$production_day - r$demand_day) * t,
        r$max_inventory - r$demand_day * (t - r$uptime))
      level <- pmax(0, level)
      graphics::plot(t, level, type="l", lwd=2, col="#8B5CF6", ylim=c(0, max(r$max_inventory,1)*1.1),
        xlab="Time (working days)", ylab=ppc_label("Inventory (units)", unit_settings()), main="EPQ Inventory Cycle")
      graphics::abline(v=r$uptime, lty=2, col="#1E293B")
      graphics::legend("topright", legend=c("Inventory level", "End of production run"),
        col=c("#8B5CF6", "#1E293B"), lty=c(1,2), lwd=2, bty="n")
    })
    output$download_policy <- shiny::downloadHandler(
      filename=function() paste0("epq-policy-", Sys.Date(), ".csv"),
      content=function(file) inventory_policy_download(ppc_table_units(shiny::req(result())$table, unit_settings()), file))
  })
}
