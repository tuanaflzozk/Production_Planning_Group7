# Assignment 4 - Facility Layout: Assignment Model

facility_assignment_ui <- function(id) {
  
  ns <- NS(id)
  
  tagList(
    
    div(class = "page-header",
        h2("Assignment Model"),
        p("Find the minimum-cost assignment using the Hungarian Method.")
    ),
    
    div(class = "content-panel",
        
        h4("Input Data"),
        
        textInput(
          ns("machines"),
          "Machine Names (comma separated)",
          value = "Machine A, Machine B, Machine C"
        ),
        
        textInput(
          ns("locations"),
          "Location Names (comma separated)",
          value = "Location 1, Location 2, Location 3"
        ),
        
        textAreaInput(
          ns("costs"),
          "Cost Matrix (use M for prohibited assignments)",
          value = "8,4,7\n3,6,5\n9,8,2",
          rows = 6,
          width = "100%"
        ),
        
        actionButton(
          ns("solve"),
          "Solve Assignment Model",
          class = "btn-primary"
        )
    ),
    
    div(class = "content-panel",
        
        h4("Optimal Assignment"),
        
        textOutput(ns("dummy_info")),
        
        tableOutput(ns("assignment_table")),
        
        h4(textOutput(ns("total_cost")))
    )
  )
}


facility_assignment_server <- function(id) {
  
  moduleServer(id, function(input, output, session) {
    
    result <- eventReactive(input$solve, {
      
      machines <- trimws(
        strsplit(input$machines, ",")[[1]]
      )
      
      locations <- trimws(
        strsplit(input$locations, ",")[[1]]
      )
      
      m <- length(machines)
      n <- length(locations)
      
      validate(
        
        need(m >= 1 && n >= 1,
             "Enter machine and location names."),
        
        need(all(nzchar(machines)) &&
               all(nzchar(locations)),
             "Names cannot be empty."),
        
        need(!anyDuplicated(machines) &&
               !anyDuplicated(locations),
             "Names must be unique."),
        
        need(m <= n,
             "The number of locations must be at least the number of machines.")
      )
      
      lines <- strsplit(
        trimws(input$costs), "\n"
      )[[1]]
      
      rows <- lapply(lines, function(line) {
        
        trimws(strsplit(line, ",")[[1]])
        
      })
      
      validate(
        
        need(length(rows) == m,
             "Incorrect number of matrix rows."),
        
        need(all(lengths(rows) == n),
             "Incorrect number of matrix columns.")
      )
      
      raw_matrix <- do.call(rbind, rows)
      
      prohibited <- toupper(raw_matrix) == "M"
      
      cost_matrix <- matrix(
        suppressWarnings(as.numeric(raw_matrix)),
        nrow = m,
        ncol = n
      )
      
      allowed <- cost_matrix[!prohibited]
      
      validate(
        
        need(length(allowed) > 0,
             "No permitted assignments exist."),
        
        need(all(is.finite(allowed)),
             "Enter valid numeric costs or M."),
        
        need(all(allowed >= 0),
             "Costs cannot be negative.")
      )
      
      # Replace prohibited assignments with a penalty
      # greater than any feasible total cost.
      
      big_M <- (max(allowed) + 1) * (n + 1)
      
      validate(
        need(is.finite(big_M),
             "Cost values are too large.")
      )
      
      cost_matrix[prohibited] <- big_M
      
      # Add dummy machines if necessary.
      
      dummy_count <- n - m
      
      if (dummy_count > 0) {
        
        cost_matrix <- rbind(
          cost_matrix,
          matrix(
            0,
            nrow = dummy_count,
            ncol = n
          )
        )
        
        machines <- c(
          machines,
          paste("Dummy Machine", seq_len(dummy_count))
        )
      }
      
      # Solve using the Hungarian Method.
      
      assignment <- as.integer(
        clue::solve_LSAP(
          cost_matrix,
          maximum = FALSE
        )
      )
      
      selected_costs <- cost_matrix[
        cbind(seq_len(n), assignment)
      ]
      
      validate(
        
        need(
          !any(prohibited[
            cbind(seq_len(m), assignment[seq_len(m)])
          ]),
          "No feasible assignment exists without prohibited matches."
        )
      )
      
      assignment_table <- data.frame(
        
        Machine = machines,
        
        Location = locations[assignment],
        
        Cost = selected_costs,
        
        stringsAsFactors = FALSE
      )
      
      list(
        
        table = assignment_table,
        
        total = sum(selected_costs),
        
        dummy_count = dummy_count
      )
      
    })
    
    
    output$assignment_table <- renderTable({
      
      result()$table
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 2)
    
    
    output$total_cost <- renderText({
      
      paste(
        "Minimum Total Cost:",
        round(result()$total, 2)
      )
      
    })
    
    
    output$dummy_info <- renderText({
      
      if (result()$dummy_count > 0) {
        
        paste(
          result()$dummy_count,
          "dummy machine(s) added automatically."
        )
        
      } else {
        
        "No dummy machines required."
        
      }
      
    })
    
  })
}