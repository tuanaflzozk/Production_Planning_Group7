# Assignment 5 - ABC Analysis

inventory_abc_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "page-header",
      shiny::div(class = "top-tag", "INVENTORY PLANNING"),
      shiny::h2("ABC Analysis"),
      shiny::p(class = "page-description",
        "Classify inventory items by annual inventory value to identify the items that require the closest control.")),
    shiny::div(class = "content-panel",
      shiny::h4("1. Upload Item Data"),
      shiny::p("Upload a CSV or Excel file with Item Code, Annual Demand (units/year), and Unit Cost (currency units/unit)."),
      shiny::fileInput(ns("item_file"), "Choose CSV or Excel File", accept = c(".csv", ".xlsx", ".xls")),
      shiny::fluidRow(
        shiny::column(6, shiny::numericInput(ns("a_limit"), "A Class Limit (% of annual inventory value)", 80, min = 0.01, max = 99.99, step = 1)),
        shiny::column(6, shiny::numericInput(ns("b_limit"), "B Class Limit (% of annual inventory value)", 95, min = 0.02, max = 100, step = 1))
      ),
      shiny::actionButton(ns("calculate"), "Run ABC Analysis", class = "btn-primary"),
      shiny::p(style = "margin-top:12px;", shiny::textOutput(ns("status")))
    ),
    shiny::div(class = "content-panel",
      shiny::h4("2. ABC Classification Results"),
      shiny::tableOutput(ns("abc_table")),
      shiny::downloadButton(ns("download_csv"), "Download ABC Results (CSV)"),
      shiny::h4("3. Pareto Chart"),
      shiny::plotOutput(ns("pareto_plot"), height = "420px"),
      shiny::strong(shiny::textOutput(ns("summary")))
    )
  )
}

inventory_abc_server <- function(id, unit_settings = ppc_default_units) {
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

    status <- shiny::reactiveVal("Upload an item list, then run ABC Analysis.")
    result <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$calculate, {
      tryCatch({
        shiny::req(input$item_file)
        # Read CSV directly so the original headers and item codes are preserved.
        extension <- tolower(tools::file_ext(input$item_file$name))
        if (identical(extension, "csv")) {
          raw <- utils::read.csv(
            input$item_file$datapath, check.names = FALSE,
            colClasses = "character", fileEncoding = "UTF-8-BOM"
          )
          if (ncol(raw) == 1L) {
            raw <- utils::read.csv2(
              input$item_file$datapath, check.names = FALSE,
              colClasses = "character", fileEncoding = "UTF-8-BOM"
            )
          }
        } else {
          raw <- inventory_read_table(input$item_file$datapath, input$item_file$name)
        }
        if (nrow(raw) < 1L) stop("The uploaded item list is empty.")

        # Convert to lowercase BEFORE removing spaces, dots and punctuation.
        # Accept both original column labels and labels sanitized by R.
        normalize_header <- function(x) {
          gsub("[^a-z0-9]", "", tolower(trimws(as.character(x))))
        }
        headers <- normalize_header(names(raw))
        find_abc_column <- function(aliases) {
          matched <- which(headers %in% normalize_header(aliases))
          if (length(matched) != 1L) return(NA_integer_)
          matched
        }
        item_col <- find_abc_column(c("itemcode", "item", "sku", "itemid", "code"))
        demand_col <- find_abc_column(c("annualdemand", "annualdemandunitsyear", "demandperyear", "yearlydemand"))
        cost_col <- find_abc_column(c("unitcost", "unitcostcurrencyunitsunit", "costperunit", "unitprice", "price"))
        if (anyNA(c(item_col, demand_col, cost_col)) || length(unique(c(item_col, demand_col, cost_col))) != 3L) {
          stop(paste0("Required columns: Item Code, Annual Demand, and Unit Cost. Detected columns: ",
                      paste(names(raw), collapse = " | ")))
        }
        items <- data.frame(
          Item_Code = trimws(as.character(raw[[item_col]])),
          Annual_Demand = suppressWarnings(as.numeric(as.character(raw[[demand_col]]))),
          Unit_Cost = suppressWarnings(as.numeric(as.character(raw[[cost_col]]))),
          stringsAsFactors = FALSE
        )
        if (anyNA(items$Item_Code) || any(!nzchar(items$Item_Code)) ||
            anyNA(items$Annual_Demand) || any(!is.finite(items$Annual_Demand)) ||
            any(items$Annual_Demand < 0) || anyNA(items$Unit_Cost) ||
            any(!is.finite(items$Unit_Cost)) || any(items$Unit_Cost < 0)) {
          stop("Item codes must be present. Annual demand and unit cost must be nonnegative numeric values.")
        }
        if (anyDuplicated(items$Item_Code)) stop("Item codes must be unique.")
        if (length(input$a_limit) != 1L || length(input$b_limit) != 1L ||
            !is.finite(input$a_limit) || !is.finite(input$b_limit) ||
            input$a_limit <= 0 || input$b_limit <= input$a_limit || input$b_limit > 100) {
          stop("Class limits must satisfy 0 < A limit < B limit <= 100.")
        }
        items$Annual_Dollar_Volume <- items$Annual_Demand * items$Unit_Cost
        total_volume <- sum(items$Annual_Dollar_Volume)
        if (!is.finite(total_volume) || total_volume <= 0) stop("Total annual inventory value must be greater than zero.")
        items <- items[order(-items$Annual_Dollar_Volume, items$Item_Code), , drop = FALSE]
        items$Cumulative_Dollar_Volume <- cumsum(items$Annual_Dollar_Volume)
        items$Cumulative_Percent <- 100 * items$Cumulative_Dollar_Volume / total_volume
        items$Class <- ifelse(items$Cumulative_Percent <= input$a_limit, "A",
                       ifelse(items$Cumulative_Percent <= input$b_limit, "B", "C"))
        display <- data.frame(
          `Item Code` = items$Item_Code,
          `Annual Demand (units/year)` = items$Annual_Demand,
          `Unit Cost (currency units/unit)` = items$Unit_Cost,
          `Annual Inventory Value (currency units/year)` = items$Annual_Dollar_Volume,
          `Cumulative %` = items$Cumulative_Percent,
          Class = items$Class,
          check.names = FALSE
        )
        result(list(table = display, raw = items, total = total_volume,
                    a_limit = input$a_limit, b_limit = input$b_limit))
        status(sprintf("ABC analysis completed for %d items.", nrow(items)))
      }, error = function(e) {
        result(NULL)
        status(paste("Could not run ABC Analysis:", conditionMessage(e)))
        shiny::showNotification(conditionMessage(e), type = "error", duration = NULL)
      })
    })

    output$status <- shiny::renderText(status())
    output$abc_table <- render_table_with_units({ shiny::req(result())$table }, striped = TRUE, bordered = TRUE, digits = 2)
    output$summary <- render_text_with_units({
      r <- shiny::req(result())
      a_items <- sum(r$raw$Class == "A")
      a_share <- if (a_items) sum(r$raw$Annual_Dollar_Volume[r$raw$Class == "A"]) / r$total * 100 else 0
      sprintf("Class A contains %d item(s) and represents %.1f%% of total annual inventory value.", a_items, a_share)
    })
    output$pareto_plot <- shiny::renderPlot({
      r <- shiny::req(result())
      x <- r$raw$Annual_Dollar_Volume
      labels <- r$raw$Item_Code
      old <- graphics::par(mar = c(8, 4, 3, 4) + 0.1)
      on.exit(graphics::par(old), add = TRUE)
      mid <- graphics::barplot(x, names.arg = labels, las = 2, col = "#A78BFA",
        ylab = ppc_label("Annual Inventory Value (currency units/year)", unit_settings()), xlab = "Item Code",
        main = "ABC Analysis - Pareto Chart", cex.names = if (length(labels) > 15) 0.65 else 0.85)
      graphics::par(new = TRUE)
      cum <- 100 * cumsum(x) / sum(x)
      graphics::plot(mid, cum, type = "b", axes = FALSE, xlab = "", ylab = "",
        ylim = c(0, 100), col = "#1E293B", pch = 16, lwd = 2)
      graphics::axis(4, at = seq(0, 100, 20), las = 1)
      graphics::mtext("Cumulative %", side = 4, line = 2.5)
      graphics::abline(h = c(r$a_limit, r$b_limit), lty = 2, col = c("#7C3AED", "#64748B"))
      graphics::legend("bottomright", legend = c("Cumulative %", paste0("A limit: ", r$a_limit, "%"), paste0("B limit: ", r$b_limit, "%")),
        col = c("#1E293B", "#7C3AED", "#64748B"), lty = c(1, 2, 2), pch = c(16, NA, NA), bty = "n", cex = 0.8)
    })
    output$download_csv <- shiny::downloadHandler(
      filename = function() paste0("abc-analysis-", Sys.Date(), ".csv"),
      content = function(file) inventory_policy_download(ppc_table_units(shiny::req(result())$table, unit_settings()), file)
    )
  })
}
