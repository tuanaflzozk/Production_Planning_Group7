# Assignment 5 - EOQ and Reorder Point

inventory_eoq_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "page-header",
      shiny::div(class = "top-tag", "INVENTORY PLANNING"),
      shiny::h2("EOQ and Reorder Point"),
      shiny::p(class = "page-description", "Calculate the economic order quantity, reorder point, and annual relevant inventory cost.")),
    shiny::div(class = "content-panel",
      shiny::h4("1. Item and Time Inputs"),
      shiny::fluidRow(
        shiny::column(4, shiny::numericInput(ns("demand"), "Demand Rate (units per selected time unit)", 1200, min = 0.000001)),
        shiny::column(4, shiny::selectInput(ns("demand_unit"), "Demand Time Unit", c("Day"="day", "Week"="week", "Month"="month", "Year"="year"), selected="year")),
        shiny::column(4, shiny::numericInput(ns("working_days"), "Working Days per Year (days/year)", 250, min = 1))
      ),
      shiny::fluidRow(
        shiny::column(4, shiny::numericInput(ns("lead_time"), "Lead Time (selected lead-time units)", 2, min = 0)),
        shiny::column(4, shiny::selectInput(ns("lead_unit"), "Lead Time Unit", c("Day"="day", "Week"="week", "Month"="month", "Year"="year"), selected="week")),
        shiny::column(4, shiny::numericInput(ns("unit_cost"), "Unit Cost (currency units/unit)", 20, min = 0))
      ),
      shiny::p("All demand, lead-time, and production rates are converted to working days before calculation. A day is one working day; weeks use 52 periods/year and months use 12 periods/year."),
      shiny::h4("2. Cost Inputs"),
      shiny::fluidRow(
        shiny::column(6, shiny::numericInput(ns("ordering_cost"), "Ordering Cost (currency units/order)", 50, min = 0)),
        shiny::column(6, shiny::radioButtons(ns("holding_method"), "Holding Cost Input Method",
          choices = c("Direct annual h"="direct", "Annual rate I × unit cost c"="rate"), selected="direct", inline=TRUE))
      ),
      shiny::conditionalPanel(condition=sprintf("input['%s'] == 'direct'", ns("holding_method")),
        shiny::numericInput(ns("h_direct"), "Annual Holding Cost h (currency units/unit/year)", 4, min=0.000001)),
      shiny::conditionalPanel(condition=sprintf("input['%s'] == 'rate'", ns("holding_method")),
        shiny::numericInput(ns("interest_rate"), "Annual Carrying Rate I (%)", 20, min=0.000001, max=1000)),
      shiny::actionButton(ns("calculate"), "Calculate EOQ and Reorder Point", class="btn-primary"),
      shiny::p(style="margin-top:12px;", shiny::textOutput(ns("status")))
    ),
    shiny::div(class="content-panel",
      shiny::h4("3. Results"),
      shiny::tableOutput(ns("result_table")),
      shiny::downloadButton(ns("download_policy"), "Download Policy Table (CSV)"),
      shiny::h4("4. Inventory Level Over Time"),
      shiny::plotOutput(ns("inventory_plot"), height="380px"),
      shiny::strong(shiny::textOutput(ns("summary")))
    )
  )
}

inventory_eoq_server <- function(id, unit_settings = ppc_default_units) {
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
    status <- shiny::reactiveVal("Enter item data and calculate the policy.")
    shiny::observeEvent(input$calculate, {
      tryCatch({
        vals <- c(input$demand, input$working_days, input$lead_time, input$unit_cost, input$ordering_cost)
        if (anyNA(vals) || any(!is.finite(vals)) || input$demand <= 0 || input$working_days <= 0 ||
            input$lead_time < 0 || input$unit_cost < 0 || input$ordering_cost <= 0) stop("Enter complete, nonnegative input values; demand and working days must be positive.")
        H <- inventory_holding_cost(input$holding_method, input$h_direct, input$interest_rate, input$unit_cost)
        if (!is.finite(H) || H <= 0) stop("Annual holding cost must be greater than zero.")
        demand_day <- inventory_demand_to_daily(input$demand, input$demand_unit, input$working_days)
        annual_demand <- demand_day * input$working_days
        lead_days <- inventory_lead_to_days(input$lead_time, input$lead_unit, input$working_days)
        if (!is.finite(annual_demand) || annual_demand <= 0 || !is.finite(lead_days)) stop("Time conversion produced an invalid value.")
        q_exact <- sqrt(2 * annual_demand * input$ordering_cost / H)
        # Treat floating-point noise near a positive integer as that integer.
        # Otherwise always round upward, as required for whole-unit policies.
        ceil_policy <- function(x) {
          nearest <- round(x)
          tolerance <- 8 * .Machine$double.eps * max(1, abs(x))
          if (nearest > 0 && abs(x - nearest) <= tolerance) nearest else ceiling(x)
        }
        reorder_exact <- demand_day * lead_days
        if (!is.finite(q_exact) || q_exact <= 0 || !is.finite(reorder_exact) || reorder_exact < 0) {
          stop("EOQ or reorder point produced an invalid value.")
        }
        q_policy <- ceil_policy(q_exact)
        reorder_policy <- ceil_policy(reorder_exact)
        cycle_days <- q_policy / demand_day
        cycle_user_units <- cycle_days / inventory_period_days(input$demand_unit, input$working_days)
        # Count previous outstanding orders at the moment of placing a new order.
        # At coincident receipt and reorder times, assume the receipt occurs first.
        transit_orders <- max(0, ceil_policy(lead_days / cycle_days) - 1)
        on_hand_reorder <- reorder_policy - transit_orders * q_policy
        ordering_annual <- annual_demand / q_policy * input$ordering_cost
        holding_annual <- H * q_policy / 2
        total_annual <- ordering_annual + holding_annual
        tbl <- data.frame(
          Metric = c("Annual Demand", "Economic Order Quantity Q* (unrounded)", "Order Quantity (rounded up)",
            "Orders per Year (rounded policy)", "Time Between Orders", "Lead Time (working days)",
            "Reorder Point R (inventory position, unrounded)", "Reorder Point R (inventory position, rounded up)", "Orders Already in Transit",
            "On-hand Reorder Point",
            "Annual Ordering Cost", "Annual Holding Cost", "Annual Relevant Total Cost"),
          Value = c(annual_demand, q_exact, q_policy, annual_demand/q_policy, cycle_user_units,
            lead_days, reorder_exact, reorder_policy, transit_orders, on_hand_reorder,
            ordering_annual, holding_annual, total_annual),
          Units = c("units/year", "units", "units", "orders/year", paste0(input$demand_unit, "s"), "working days",
            "units", "units", "orders", "units", "currency units/year", "currency units/year", "currency units/year"),
          check.names=FALSE
        )
        result(list(table=tbl, q=q_policy, reorder=reorder_policy, on_hand_reorder=on_hand_reorder,
          annual_demand=annual_demand,
          demand_day=demand_day, cycle_days=q_policy/demand_day, lead_days=lead_days,
          cycle_user=cycle_user_units, transit=transit_orders, ordering=ordering_annual, holding=holding_annual,
          total=total_annual, demand_unit=input$demand_unit, working_days=input$working_days))
        status("EOQ and reorder-point policy calculated. Costs are based on the rounded order quantity.")
      }, error=function(e) { result(NULL); status(paste("Could not calculate policy:", conditionMessage(e))); shiny::showNotification(conditionMessage(e), type="error", duration=NULL) })
    })
    output$status <- shiny::renderText(status())
    output$result_table <- render_table_with_units({ shiny::req(result())$table }, striped=TRUE, bordered=TRUE, digits=2)
    output$summary <- render_text_with_units({
      r <- shiny::req(result())
      sprintf("Order %.0f units when the inventory position falls to %.0f units (on-hand stock: %.0f units). Orders are placed about every %.2f %s(s). %.0f previous order(s) are in transit at reorder time.",
        r$q, r$reorder, r$on_hand_reorder, r$cycle_user, r$demand_unit, r$transit)
    })
    output$inventory_plot <- shiny::renderPlot({
      r <- shiny::req(result())
      horizon <- max(2 * r$cycle_days, r$cycle_days * 2)
      t <- seq(0, horizon, length.out=400)
      level <- r$q - r$demand_day * (t %% r$cycle_days)
      ymax <- max(r$q, r$on_hand_reorder, 1) * 1.1
      graphics::plot(t, level, type="l", lwd=2, col="#8B5CF6", ylim=c(0,ymax),
        xlab="Time (working days)", ylab=ppc_label("On-hand Inventory (units)", unit_settings()), main="EOQ Inventory Cycle")
      graphics::abline(h=r$on_hand_reorder, col="#1E293B", lty=2, lwd=2)
      graphics::legend("topright", legend=c("On-hand inventory", "On-hand reorder point"),
        col=c("#8B5CF6", "#1E293B"), lty=c(1,2), lwd=2, bty="n")
    })
    output$download_policy <- shiny::downloadHandler(
      filename=function() paste0("eoq-reorder-policy-", Sys.Date(), ".csv"),
      content=function(file) inventory_policy_download(ppc_table_units(shiny::req(result())$table, unit_settings()), file))
  })
}
