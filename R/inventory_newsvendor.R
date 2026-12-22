# Assignment 5 - Single-period Newsvendor

inventory_newsvendor_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class="page-header",
      shiny::div(class="top-tag", "INVENTORY PLANNING"),
      shiny::h2("Single-period (Newsvendor)"),
      shiny::p(class="page-description", "Choose a one-period order quantity by balancing overage and underage costs.")),
    shiny::div(class="content-panel",
      shiny::h4("1. Cost and Starting Inventory Inputs"),
      shiny::fluidRow(
        shiny::column(3, shiny::numericInput(ns("unit_cost"), "Unit Cost (currency units/unit)", 20, min=0.000001)),
        shiny::column(3, shiny::numericInput(ns("selling_price"), "Selling Price (currency units/unit)", 35, min=0.000001)),
        shiny::column(3, shiny::numericInput(ns("salvage_value"), "Salvage Value (currency units/unit)", 5, min=0)),
        shiny::column(3, shiny::numericInput(ns("penalty_cost"), "Lost-customer Penalty (currency units/unit; optional)", 0, min=0))
      ),
      shiny::numericInput(ns("starting_inventory"), "Starting Inventory u (units)", 0, min=0, step=1),
      shiny::h4("2. Demand Distribution"),
      shiny::radioButtons(ns("demand_type"), "Demand Model",
        choices=c("Normal distribution"="normal","Discrete demand table"="discrete"), selected="normal", inline=TRUE),
      shiny::conditionalPanel(condition=sprintf("input['%s'] == 'normal'",ns("demand_type")),
        shiny::fluidRow(
          shiny::column(6, shiny::numericInput(ns("mean_demand"), "Mean Demand (units per selling period)", 100, min=0)),
          shiny::column(6, shiny::numericInput(ns("sd_demand"), "Demand Standard Deviation (units)", 20, min=0.000001))
        )),
      shiny::conditionalPanel(condition=sprintf("input['%s'] == 'discrete'",ns("demand_type")),
        shiny::p("Enter one demand value and probability per line, or upload a CSV/Excel table with Demand and Probability columns. Probabilities must sum to 1."),
        shiny::textAreaInput(ns("demand_table_text"), "Demand, Probability (manual input)",
          value=paste("0, 0.10","50, 0.20","100, 0.40","150, 0.20","200, 0.10",sep="\n"), rows=5,width="100%"),
        shiny::fileInput(ns("demand_file"),"Optional discrete demand CSV or Excel file",accept=c(".csv",".xlsx",".xls"))
      ),
      shiny::actionButton(ns("calculate"), "Calculate Newsvendor Policy", class="btn-primary"),
      shiny::p(style="margin-top:12px;",shiny::textOutput(ns("status")))
    ),
    shiny::div(class="content-panel",
      shiny::h4("3. Newsvendor Results"),
      shiny::tableOutput(ns("result_table")),
      shiny::downloadButton(ns("download_policy"),"Download Policy Table (CSV)"),
      shiny::h4("4. Demand Distribution and Order-up-to Level"),
      shiny::plotOutput(ns("demand_plot"),height="380px"),
      shiny::strong(shiny::textOutput(ns("summary")))
    )
  )
}

inventory_newsvendor_server <- function(id, unit_settings = ppc_default_units) {
  shiny::moduleServer(id,function(input,output,session){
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

    result<-shiny::reactiveVal(NULL)
    status<-shiny::reactiveVal("Enter cost and demand information, then calculate the policy.")
    shiny::observeEvent(input$calculate,{
      tryCatch({
        vals<-c(input$unit_cost,input$selling_price,input$salvage_value,input$penalty_cost,input$starting_inventory)
        if(anyNA(vals)||any(!is.finite(vals))||input$unit_cost<=0||input$selling_price<=0||input$salvage_value<0||input$penalty_cost<0||input$starting_inventory<0) stop("Enter complete, nonnegative cost and inventory values.")
        co<-input$unit_cost-input$salvage_value
        cu<-input$selling_price-input$unit_cost+input$penalty_cost
        if(!is.finite(co)||co<=0) stop("Unit cost must be greater than salvage value so overage cost is positive.")
        if(!is.finite(cu)||cu<=0) stop("Underage cost must be positive. Check selling price and lost-customer penalty.")
        cr<-cu/(cu+co)
        if(!is.finite(cr)||cr<=0||cr>=1) stop("Critical ratio must be between 0 and 1.")
        demand_plot<-NULL
        if(identical(input$demand_type,"normal")){
          if(is.null(input$mean_demand)||is.null(input$sd_demand)||!is.finite(input$mean_demand)||!is.finite(input$sd_demand)||input$mean_demand<0||input$sd_demand<=0) stop("Normal demand mean must be nonnegative and standard deviation must be positive.")
          q_exact<-stats::qnorm(cr,mean=input$mean_demand,sd=input$sd_demand)
          distribution<-list(type="normal",mean=input$mean_demand,sd=input$sd_demand)
          expected_at<-function(q){z<-(q-input$mean_demand)/input$sd_demand; phi<-stats::dnorm(z); c(over=(q-input$mean_demand)*stats::pnorm(z)+input$sd_demand*phi,
            under=(input$mean_demand-q)*(1-stats::pnorm(z))+input$sd_demand*phi)}
        } else {
          if(!is.null(input$demand_file)){
            raw<-inventory_read_table(input$demand_file$datapath,input$demand_file$name)
            dc<-inventory_find_column(raw,c("demand","demandunits","quantity")); pc<-inventory_find_column(raw,c("probability","prob","probabilitymass"))
            if(anyNA(c(dc,pc))||dc==pc) stop("Discrete file must contain Demand and Probability columns.")
            dist<-data.frame(Demand=suppressWarnings(as.numeric(as.character(raw[[dc]]))),Probability=suppressWarnings(as.numeric(as.character(raw[[pc]]))))
          } else {
            lines<-strsplit(gsub("\\r","",input$demand_table_text),"\n",fixed=TRUE)[[1]]
            lines<-lines[nzchar(trimws(lines))]
            parts<-strsplit(lines,",",fixed=TRUE)
            if(any(lengths(parts)!=2L)) stop("Enter discrete demand as two comma-separated columns: demand, probability.")
            dist<-data.frame(Demand=vapply(parts,function(z)suppressWarnings(as.numeric(trimws(z[1]))),numeric(1)),
              Probability=vapply(parts,function(z)suppressWarnings(as.numeric(trimws(z[2]))),numeric(1)))
          }
          if(!nrow(dist)||anyNA(dist)||any(!is.finite(as.matrix(dist)))||any(dist$Demand<0)||any(dist$Probability<0)||any(abs(dist$Demand-round(dist$Demand))>1e-8)) stop("Discrete demand and probability values must be valid nonnegative numbers; demand must be whole units.")
          probability_total <- sum(dist$Probability)
          if(!is.finite(probability_total) || abs(probability_total-1)>1e-6) stop("Discrete demand probabilities must sum to 1.")
          dist$Probability <- dist$Probability / probability_total
          dist<-dist[order(dist$Demand),,drop=FALSE]
          q_index<-which(cumsum(dist$Probability)>=cr)[1]
          q_exact<-dist$Demand[q_index]
          distribution<-list(type="discrete",data=dist)
          expected_at<-function(q)c(over=sum(pmax(q-dist$Demand,0)*dist$Probability),under=sum(pmax(dist$Demand-q,0)*dist$Probability))
        }
        if(!is.finite(q_exact)) stop("The calculated optimal quantity is not finite.")
        target<-ceiling(max(0,q_exact))
        order_qty<-max(0,target-ceiling(input$starting_inventory))
        available<-max(target,ceiling(input$starting_inventory))
        exp_units<-expected_at(available)
        expected_cost<-co*exp_units["over"]+cu*exp_units["under"]
        tbl<-data.frame(
          Metric=c("Overage Cost c_o","Underage Cost c_u","Critical Ratio","Optimal Q* (unrounded)","Rounded Order-up-to Level","Starting Inventory","Units to Order","Expected Excess Units","Expected Shortage Units","Expected Overage/Underage Cost"),
          Value=c(co,cu,cr,q_exact,target,ceiling(input$starting_inventory),order_qty,exp_units["over"],exp_units["under"],expected_cost),
          Units=c("currency units/unit","currency units/unit","ratio","units","units","units","units","units/period","units/period","currency units/period"),check.names=FALSE)
        result(list(table=tbl,distribution=distribution,co=co,cu=cu,cr=cr,q_exact=q_exact,target=target,
          order=order_qty,starting=ceiling(input$starting_inventory),available=available,expected_cost=expected_cost,
          over=as.numeric(exp_units["over"]),under=as.numeric(exp_units["under"])))
        status("Newsvendor policy calculated. The target and order quantity are rounded up to whole units.")
      },error=function(e){result(NULL);status(paste("Could not calculate Newsvendor policy:",conditionMessage(e)));shiny::showNotification(conditionMessage(e),type="error",duration=NULL)})
    })
    output$status<-shiny::renderText(status())
    output$result_table<-render_table_with_units({shiny::req(result())$table},striped=TRUE,bordered=TRUE,digits=3)
    output$summary<-render_text_with_units({
      r<-shiny::req(result())
      sprintf("With %d units of starting inventory, order %d unit(s) to reach an order-up-to level of %d units; expected overage and underage cost is %.2f currency units per selling period.",
        r$starting,r$order,r$available,r$expected_cost)
    })
    output$demand_plot<-shiny::renderPlot({
      r<-shiny::req(result())
      if(identical(r$distribution$type,"normal")){
        d<-r$distribution; x<-seq(max(0,d$mean-4*d$sd),d$mean+4*d$sd,length.out=300)
        graphics::plot(x,stats::dnorm(x,d$mean,d$sd),type="l",lwd=2,col="#8B5CF6",
          xlab=ppc_label("Demand (units per selling period)", unit_settings()),ylab="Probability Density",main="Normal Demand and Order-up-to Level")
        graphics::abline(v=r$available,lty=2,lwd=2,col="#1E293B")
        graphics::legend("topright",legend=c("Demand density","Order-up-to level"),col=c("#8B5CF6","#1E293B"),lty=c(1,2),lwd=2,bty="n")
      }else{
        d<-r$distribution$data
        mid<-graphics::barplot(d$Probability,names.arg=d$Demand,col="#A78BFA",
          xlab=ppc_label("Demand (units per selling period)", unit_settings()),ylab="Probability",main="Discrete Demand Distribution")
        idx<-which.min(abs(d$Demand-r$available))
        graphics::abline(v=mid[idx],lty=2,lwd=2,col="#1E293B")
        graphics::legend("topright",legend="Order-up-to level (nearest demand bar)",col="#1E293B",lty=2,bty="n",cex=.8)
      }
    })
    output$download_policy<-shiny::downloadHandler(
      filename=function()paste0("newsvendor-policy-",Sys.Date(),".csv"),
      content=function(file)inventory_policy_download(ppc_table_units(shiny::req(result())$table, unit_settings()),file))
  })
}
