# Assignment 4 - Facility Layout: Pairwise Exchange

facility_craft_ui <- function(id) {
  
  ns <- NS(id)
  
  tagList(
    
    div(class = "page-header",
        h2("Pairwise Exchange (CRAFT)"),
        p("Improve facility layout by exchanging department locations.")
    ),
    
    div(class = "content-panel",
        
        h4("Input Data"),
        
        textInput(
          ns("departments"),
          "Department Names (comma separated)",
          value = "A, B, C"
        ),
        
        textAreaInput(
          ns("coordinates"),
          "Department Coordinates (X, Y)",
          value = "0,0\n10,0\n2,0",
          rows = 5,
          width = "100%"
        ),
        
        textAreaInput(
          ns("flows"),
          "Flow Matrix",
          value = "0,10,1\n0,0,0\n0,0,0",
          rows = 6,
          width = "100%"
        ),
        
        actionButton(
          ns("calculate"),
          "Run Pairwise Exchange",
          class = "btn-primary"
        )
    ),
    
    div(class = "content-panel",
        
        h4("Initial Layout"),
        tableOutput(ns("initial_layout")),
        textOutput(ns("initial_cost")),
        
        h4("Iteration Details"),
        tableOutput(ns("iterations")),
        
        h4("Final Layout"),
        tableOutput(ns("final_layout")),
        
        h4(textOutput(ns("final_cost")))
    )
  )
}


facility_craft_server <- function(id) {
  
  moduleServer(id, function(input, output, session) {
    
    parse_matrix <- function(text, nr, nc) {
      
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
        
        need(length(rows) == nr,
             "Incorrect number of rows."),
        
        need(all(lengths(rows) == nc),
             "Incorrect number of columns.")
      )
      
      mat <- do.call(rbind, rows)
      
      validate(
        need(all(is.finite(mat)),
             "Enter valid numeric values.")
      )
      
      mat
    }
    
    
    calculate_cost <- function(coords, flows) {
      
      x <- coords[, 1]
      y <- coords[, 2]
      
      distance_matrix <-
        abs(outer(x, x, "-")) +
        abs(outer(y, y, "-"))
      
      sum(flows * distance_matrix)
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
             "Department names must be unique.")
      )
      
      coords <- parse_matrix(
        input$coordinates, n, 2
      )
      
      flows <- parse_matrix(
        input$flows, n, n
      )
      
      validate(
        need(all(flows >= 0),
             "Flow values cannot be negative.")
      )
      
      initial_coords <- coords
      
      initial_cost <- calculate_cost(
        coords, flows
      )
      
      validate(
        need(is.finite(initial_cost),
             "Calculated cost is too large.")
      )
      
      current_cost <- initial_cost
      
      pairs <- combn(seq_len(n), 2)
      
      iteration <- 1
      
      history <- list()
      
      
      repeat {
        
        best_cost <- current_cost
        
        best_coords <- coords
        
        best_index <- NA_integer_
        
        candidates <- list()
        
        
        for (k in seq_len(ncol(pairs))) {
          
          i <- pairs[1, k]
          j <- pairs[2, k]
          
          new_coords <- coords
          
          # Exchange department centroids.
          
          new_coords[c(i, j), ] <-
            coords[c(j, i), ]
          
          new_cost <- calculate_cost(
            new_coords, flows
          )
          
          validate(
            need(is.finite(new_cost),
                 "Calculated cost is too large.")
          )
          
          candidates[[k]] <- data.frame(
            
            Iteration = iteration,
            
            Exchange = paste(
              departments[i],
              departments[j],
              sep = " - "
            ),
            
            Current_Cost = current_cost,
            
            Candidate_Cost = new_cost,
            
            Cost_Reduction =
              current_cost - new_cost,
            
            Decision = "Not selected",
            
            stringsAsFactors = FALSE
          )
          
          
          if (new_cost < best_cost) {
            
            best_cost <- new_cost
            
            best_coords <- new_coords
            
            best_index <- k
          }
        }
        
        
        iteration_table <- do.call(
          rbind, candidates
        )
        
        
        if (is.na(best_index)) {
          
          iteration_table$Decision <-
            "No improvement"
          
          history[[iteration]] <-
            iteration_table
          
          break
        }
        
        
        iteration_table$Decision[best_index] <-
          "Selected"
        
        history[[iteration]] <-
          iteration_table
        
        coords <- best_coords
        
        current_cost <- best_cost
        
        iteration <- iteration + 1
      }
      
      
      list(
        
        initial_layout = data.frame(
          Department = departments,
          X = initial_coords[, 1],
          Y = initial_coords[, 2]
        ),
        
        initial_cost = initial_cost,
        
        iterations = do.call(
          rbind, history
        ),
        
        final_layout = data.frame(
          Department = departments,
          X = coords[, 1],
          Y = coords[, 2]
        ),
        
        final_cost = current_cost
      )
      
    })
    
    
    output$initial_layout <- renderTable({
      
      result()$initial_layout
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 2)
    
    
    output$initial_cost <- renderText({
      
      paste(
        "Initial Total Cost:",
        round(result()$initial_cost, 2)
      )
      
    })
    
    
    output$iterations <- renderTable({
      
      result()$iterations
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 2)
    
    
    output$final_layout <- renderTable({
      
      result()$final_layout
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 2)
    
    
    output$final_cost <- renderText({
      
      paste(
        "Final Total Cost:",
        round(result()$final_cost, 2)
      )
      
    })
    
  })
}