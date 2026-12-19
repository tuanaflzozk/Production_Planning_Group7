# Assignment 4 - Facility Layout: From-to Chart

facility_fromto_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    div(class = "page-header",
        h2("From-to Chart"),
        p("Calculate material handling costs between departments.")
    ),
    
    div(class = "content-panel",
        h4("Input Data"),
        
        textInput(
          ns("departments"),
          "Department Names (comma separated)",
          value = "A, B, C"
        ),
        
        textAreaInput(
          ns("trips"),
          "Trips Matrix",
          value = "0,20,10\n15,0,30\n5,10,0",
          rows = 5,
          width = "100%"
        ),
        
        textAreaInput(
          ns("distances"),
          "Distance Matrix",
          value = "0,5,8\n5,0,4\n8,4,0",
          rows = 5,
          width = "100%"
        ),
        
        numericInput(
          ns("unit_cost"),
          "Cost per Unit Distance",
          value = 2,
          min = 0
        ),
        
        actionButton(
          ns("calculate"),
          "Calculate From-to Chart",
          class = "btn-primary"
        )
    ),
    
    div(class = "content-panel",
        h4("Cost Matrix"),
        uiOutput(ns("cost_matrix")),
        h4(textOutput(ns("total_cost")))
    )
  )
}


facility_fromto_server <- function(id) {
  
  moduleServer(id, function(input, output, session) {
    
    parse_matrix <- function(text, n) {
      
      lines <- strsplit(
        trimws(text), "\n"
      )[[1]]
      
      rows <- lapply(lines, function(line) {
        suppressWarnings(
          as.numeric(
            trimws(strsplit(line, ",")[[1]])
          )
        )
      })
      
      validate(
        need(length(rows) == n,
             "Incorrect number of matrix rows."),
        
        need(all(lengths(rows) == n),
             "Incorrect number of matrix columns.")
      )
      
      mat <- do.call(rbind, rows)
      
      validate(
        need(all(is.finite(mat)),
             "Enter valid numeric values."),
        
        need(all(mat >= 0),
             "Matrix values cannot be negative.")
      )
      
      mat
    }
    
    result <- eventReactive(input$calculate, {
      
      departments <- trimws(
        strsplit(input$departments, ",")[[1]]
      )
      
      n <- length(departments)
      
      validate(
        need(n >= 2,
             "Enter at least two departments."),
        
        need(all(nzchar(departments)),
             "Department names cannot be empty."),
        
        need(!anyDuplicated(departments),
             "Department names must be unique."),
        
        need(is.finite(input$unit_cost) &&
               input$unit_cost >= 0,
             "Enter a valid unit cost.")
      )
      
      trips <- parse_matrix(input$trips, n)
      
      distances <- parse_matrix(
        input$distances, n
      )
      
      costs <- trips * distances * input$unit_cost
      
      validate(
        need(all(is.finite(costs)) &&
               is.finite(sum(costs)),
             "Calculated costs are too large.")
      )
      
      rownames(costs) <- departments
      colnames(costs) <- departments
      
      list(
        departments = departments,
        costs = costs,
        row_totals = rowSums(costs),
        column_totals = colSums(costs),
        total = sum(costs)
      )
    })
    
    
    output$cost_matrix <- renderUI({
      
      r <- result()
      
      costs <- r$costs
      departments <- r$departments
      n <- length(departments)
      
      largest <- max(costs)
      
      header <- tags$tr(
        tags$th("From / To"),
        
        lapply(departments, function(d) {
          tags$th(d)
        }),
        
        tags$th("Row Total")
      )
      
      body <- lapply(seq_len(n), function(i) {
        
        tags$tr(
          tags$th(departments[i]),
          
          lapply(seq_len(n), function(j) {
            
            highlight <- costs[i, j] == largest &&
              largest > 0
            
            tags$td(
              style = if (highlight) {
                paste(
                  "background-color: #DDD6FE;",
                  "font-weight: bold;",
                  "color: #5B21B6;"
                )
              } else {
                ""
              },
              
              format(round(costs[i, j], 2),
                     trim = TRUE)
            )
          }),
          
          tags$th(round(r$row_totals[i], 2))
        )
      })
      
      footer <- tags$tr(
        tags$th("Column Total"),
        
        lapply(r$column_totals, function(x) {
          tags$th(round(x, 2))
        }),
        
        tags$th(round(r$total, 2))
      )
      
      div(
        style = "overflow-x: auto;",
        
        tags$table(
          class = "table table-bordered",
          tags$thead(header),
          tags$tbody(body),
          tags$tfoot(footer)
        )
      )
    })
    
    
    output$total_cost <- renderText({
      
      paste(
        "Total Cost:",
        format(
          round(result()$total, 2),
          big.mark = ",",
          scientific = FALSE
        )
      )
    })
    
  })
}