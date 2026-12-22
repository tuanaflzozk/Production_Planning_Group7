# Assignment 5 - All-units Quantity Discount

inventory_discount_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class="page-header",
      shiny::div(class="top-tag", "INVENTORY PLANNING"),
      shiny::h2("All-units Quantity Discount"),
      shiny::p(class="page-description", "Compare all-units price breaks and select the order quantity with the lowest total annual cost.")),
    shiny::div(class="content-panel",
      shiny::h4("1. Demand and Cost Inputs"),
      shiny::fluidRow(
        shiny::column(4, shiny::numericInput(ns("demand"), "Demand Rate (units per selected time unit)", 1200, min=0.000001)),
        shiny::column(4, shiny::selectInput(ns("demand_unit"), "Demand Time Unit", c("Day"="day", "Week"="week", "Month"="month", "Year"="year"), selected="year")),
        shiny::column(4, shiny::numericInput(ns("working_days"), "Working Days per Year (days/year)", 250, min=1))
      ),
      shiny::fluidRow(
        shiny::column(6, shiny::numericInput(ns("ordering_cost"), "Ordering Cost (currency units/order)", 50, min=0.000001)),
        shiny::column(6, shiny::radioButtons(ns("holding_method"), "Holding Cost Input Method",
          choices=c("Direct annual h"="direct", "Annual rate I × unit cost c"="rate"), selected="rate", inline=TRUE))
      ),
      shiny::conditionalPanel(condition=sprintf("input['%s'] == 'direct'", ns("holding_method")),
        shiny::numericInput(ns("h_direct"), "Annual Holding Cost h (currency units/unit/year)", 2, min=0.000001)),
      shiny::conditionalPanel(condition=sprintf("input['%s'] == 'rate'", ns("holding_method")),
        shiny::numericInput(ns("interest_rate"), "Annual Carrying Rate I (%)", 20, min=0.000001, max=1000)),
      shiny::p("All demand, lead-time, and production rates are converted to working days before calculation. A day is one working day; weeks use 52 periods/year and months use 12 periods/year."),
      shiny::h4("2. Editable Price-break Table"),
      shiny::p("Enter quantity ranges in increasing order. Leave Max Qty blank for an unlimited upper range. Unit prices apply to every unit in the order."),
      shiny::uiOutput(ns("break_editor")),
      shiny::fluidRow(
        shiny::column(6, shiny::actionButton(ns("add_break"), "Add Price Range", class="btn-default")),
        shiny::column(6, shiny::actionButton(ns("remove_break"), "Remove Last Range", class="btn-default"))
      ),
      shiny::actionButton(ns("calculate"), "Calculate Quantity Discount Policy", class="btn-primary"),
      shiny::p(style="margin-top:12px;", shiny::textOutput(ns("status")))
    ),
    shiny::div(class="content-panel",
      shiny::h4("3. EOQ and Cost Comparison by Price Range"),
      shiny::tableOutput(ns("discount_table")),
      shiny::downloadButton(ns("download_policy"), "Download Policy Table (CSV)"),
      shiny::h4("4. Total Annual Cost Curves"),
      shiny::plotOutput(ns("cost_plot"), height="420px"),
      shiny::strong(shiny::textOutput(ns("summary")))
    )
  )
}

inventory_discount_server <- function(id, unit_settings = ppc_default_units) {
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

    price_breaks <- shiny::reactiveVal(data.frame(
      min_qty=c(1,100,500), max_qty=c("99","499",""), unit_price=c(10,9.5,9),
      stringsAsFactors=FALSE))
    result <- shiny::reactiveVal(NULL)
    status <- shiny::reactiveVal("Edit the price-break rows, then calculate the policy.")

    output$break_editor <- shiny::renderUI({
      br <- price_breaks()
      rows <- lapply(seq_len(nrow(br)), function(i) {
        shiny::fluidRow(
          shiny::column(4, shiny::numericInput(session$ns(paste0("break_min_",i)),
            if (i==1) "Min Qty (units)" else NULL, value=br$min_qty[i], min=1, step=1)),
          shiny::column(4, shiny::textInput(session$ns(paste0("break_max_",i)),
            if (i==1) "Max Qty (units; blank = unlimited)" else NULL, value=br$max_qty[i])),
          shiny::column(4, shiny::numericInput(session$ns(paste0("break_price_",i)),
            if (i==1) "Unit Price (currency units/unit)" else NULL, value=br$unit_price[i], min=0.000001))
        )
      })
      ppc_ui_units(do.call(shiny::tagList, rows))
    })

    collect_breaks <- function() {
      br <- price_breaks()
      if (!nrow(br)) stop("Enter at least one price range.")
      minv <- maxv <- price <- numeric(nrow(br))
      maxv[] <- NA_real_
      for (i in seq_len(nrow(br))) {
        minv[i] <- suppressWarnings(as.numeric(input[[paste0("break_min_",i)]]))
        mx_value <- input[[paste0("break_max_",i)]]
        mx <- if (is.null(mx_value)) "" else trimws(as.character(mx_value))
        maxv[i] <- if (!nzchar(mx)) NA_real_ else suppressWarnings(as.numeric(mx))
        price[i] <- suppressWarnings(as.numeric(input[[paste0("break_price_",i)]]))
      }
      data.frame(Min_Qty=minv, Max_Qty=maxv, Unit_Price=price)
    }

    shiny::observeEvent(input$add_break, {
      br <- tryCatch(collect_breaks(), error=function(e) price_breaks())
      last_min <- tail(br$Min_Qty,1)
      last_max <- tail(br$Max_Qty,1)
      new_min <- if (is.finite(last_max)) last_max + 1 else last_min + 1
      if (is.na(last_max)) br$Max_Qty[nrow(br)] <- new_min - 1
      price_breaks(rbind(data.frame(min_qty=br$Min_Qty, max_qty=ifelse(is.na(br$Max_Qty),"",as.character(br$Max_Qty)), unit_price=br$Unit_Price),
        data.frame(min_qty=new_min, max_qty="", unit_price=tail(br$Unit_Price,1))))
    })
    shiny::observeEvent(input$remove_break, {
      br <- tryCatch(collect_breaks(), error=function(e) price_breaks())
      if (nrow(br) > 1L) {
        br <- br[-nrow(br), , drop=FALSE]
        br$Max_Qty[nrow(br)] <- NA_real_
      }
      price_breaks(data.frame(min_qty=br$Min_Qty, max_qty=ifelse(is.na(br$Max_Qty),"",as.character(br$Max_Qty)), unit_price=br$Unit_Price))
    })

    shiny::observeEvent(input$calculate, {
      tryCatch({
        if (anyNA(c(input$demand,input$working_days,input$ordering_cost)) ||
            any(!is.finite(c(input$demand,input$working_days,input$ordering_cost))) ||
            input$demand <= 0 || input$working_days <= 0 || input$ordering_cost <= 0) stop("Demand, working days, and ordering cost must be positive.")
        br <- collect_breaks()
        if (anyNA(br$Min_Qty) || any(!is.finite(br$Min_Qty)) || any(br$Min_Qty < 1) ||
            any(abs(br$Min_Qty-round(br$Min_Qty)) > 1e-8)) stop("Minimum quantities must be positive whole units.")
        if (anyNA(br$Unit_Price) || any(!is.finite(br$Unit_Price)) || any(br$Unit_Price <= 0)) stop("Unit prices must be positive numeric values.")
        if (nrow(br) > 1L && any(diff(br$Min_Qty) <= 0)) stop("Price-break minimum quantities must be in strictly increasing order.")
        if (any(!is.na(br$Max_Qty) & (!is.finite(br$Max_Qty) | br$Max_Qty < br$Min_Qty | abs(br$Max_Qty-round(br$Max_Qty)) > 1e-8))) stop("Maximum quantities must be blank or whole units greater than or equal to the minimum.")
        if (nrow(br) > 1L) {
          if (any(!is.na(br$Max_Qty[-nrow(br)]) & br$Max_Qty[-nrow(br)] >= br$Min_Qty[-1L])) stop("Price ranges must not overlap; only the last range may have an unlimited maximum.")
          if (any(is.na(br$Max_Qty[-nrow(br)]))) stop("Only the final price range may have a blank maximum quantity.")
        }
        demand_day <- inventory_demand_to_daily(input$demand,input$demand_unit,input$working_days)
        D <- demand_day * input$working_days
        rows <- vector("list",nrow(br)); curves <- vector("list",nrow(br))
        for (i in seq_len(nrow(br))) {
          H <- if (identical(input$holding_method,"rate")) input$interest_rate/100*br$Unit_Price[i] else input$h_direct
          if (!is.finite(H) || H <= 0) stop("Holding cost must be positive for every price range.")
          eoq <- sqrt(2*D*input$ordering_cost/H)
          lo <- br$Min_Qty[i]; hi <- br$Max_Qty[i]
          candidate <- if (eoq < lo) lo else if (!is.na(hi) && eoq > hi) hi else ceiling(eoq)
          realizable <- eoq >= lo && (is.na(hi) || eoq <= hi)
          order_cost <- D/candidate*input$ordering_cost
          holding_cost <- H*candidate/2
          purchase_cost <- D*br$Unit_Price[i]
          total <- order_cost+holding_cost+purchase_cost
          rows[[i]] <- data.frame(Price_Range=i,Min_Qty=lo,Max_Qty=ifelse(is.na(hi),"Unlimited",as.character(hi)),
            Unit_Price=br$Unit_Price[i],EOQ=eoq,EOQ_Realizable=ifelse(realizable,"Yes","No"),
            Candidate_Order_Qty=candidate,Annual_Ordering_Cost=order_cost,Annual_Holding_Cost=holding_cost,
            Annual_Purchase_Cost=purchase_cost,Total_Annual_Cost=total,check.names=FALSE)
          upper <- if (is.na(hi)) max(lo+100,candidate*1.5,eoq*2) else hi
          if (upper <= lo) upper <- lo+1
          qgrid <- seq(lo,upper,length.out=160)
          curves[[i]] <- data.frame(Q=qgrid,Cost=D*br$Unit_Price[i]+D*input$ordering_cost/qgrid+H*qgrid/2,
                                    Price_Range=paste0("Range ",i," (",br$Unit_Price[i],")"))
        }
        tbl <- do.call(rbind,rows)
        best <- which.min(tbl$Total_Annual_Cost)
        result(list(table=tbl,curves=curves,best=tbl[best,,drop=FALSE],D=D))
        status("All price ranges evaluated. Candidate quantities are rounded to whole units and costs include purchase, ordering, and holding costs.")
      }, error=function(e) { result(NULL); status(paste("Could not calculate quantity discount:",conditionMessage(e))); shiny::showNotification(conditionMessage(e),type="error",duration=NULL) })
    })
    output$status <- shiny::renderText(status())
    output$discount_table <- render_table_with_units({ shiny::req(result())$table },striped=TRUE,bordered=TRUE,digits=2)
    output$summary <- render_text_with_units({
      r<-shiny::req(result()); b<-r$best
      sprintf("Best policy: order %d units at a unit price of %.2f; minimum total annual cost including purchase is %.2f currency units.",
        b$Candidate_Order_Qty,b$Unit_Price,b$Total_Annual_Cost)
    })
    output$cost_plot <- shiny::renderPlot({
      r<-shiny::req(result()); allx<-unlist(lapply(r$curves,`[[`,"Q")); ally<-unlist(lapply(r$curves,`[[`,"Cost"))
      colors<-rep(c("#8B5CF6","#2563EB","#059669","#D97706","#DC2626","#64748B"),length.out=length(r$curves))
      graphics::plot(range(allx),range(ally),type="n",xlab=ppc_label("Order Quantity (units)", unit_settings()),ylab=ppc_label("Total Annual Cost (currency units/year)", unit_settings()),main="All-units Quantity Discount Cost Curves")
      for(i in seq_along(r$curves)) graphics::lines(r$curves[[i]]$Q,r$curves[[i]]$Cost,col=colors[i],lwd=2)
      graphics::points(r$best$Candidate_Order_Qty,r$best$Total_Annual_Cost,pch=19,cex=1.2,col="#111827")
      graphics::legend("topright",legend=c(vapply(r$curves,function(x)x$Price_Range[[1L]],character(1)),"Best candidate"),
        col=c(colors,"#111827"),lty=c(rep(1,length(colors)),NA),pch=c(rep(NA,length(colors)),19),bty="n",cex=.8)
    })
    output$download_policy <- shiny::downloadHandler(
      filename=function() paste0("quantity-discount-policy-",Sys.Date(),".csv"),
      content=function(file) inventory_policy_download(ppc_table_units(shiny::req(result())$table, unit_settings()),file))
  })
}
