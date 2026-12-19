# Assignment 4 - Single New Facility

location_single_facility_ui <- function(id) {
  
  ns <- NS(id)
  
  tagList(
    
    div(class = "page-header",
        h2("Single New Facility"),
        p("Find the optimal location of a new facility.")
    ),
    
    div(class = "content-panel",
        
        h4("Input Data"),
        
        textInput(
          ns("points"),
          "Existing Point Names (comma separated)",
          value = "A, B, C"
        ),
        
        textAreaInput(
          ns("coordinates"),
          "Existing Point Coordinates (X, Y)",
          value = "2,2\n8,3\n4,8",
          rows = 5,
          width = "100%"
        ),
        
        textInput(
          ns("weights"),
          "Weights / Loads (comma separated)",
          value = "20,40,30"
        ),
        
        actionButton(
          ns("calculate"),
          "Calculate Optimal Locations",
          class = "btn-primary"
        )
    ),
    
    div(class = "content-panel",
        
        h3("Rectilinear Minisum - Weighted Median Rule"),
        
        h4("Sorted X Coordinates"),
        tableOutput(ns("sorted_x")),
        
        h4("Sorted Y Coordinates"),
        tableOutput(ns("sorted_y")),
        
        textOutput(ns("half_weight")),
        
        h4("Optimal Rectilinear Location"),
        tableOutput(ns("median_location")),
        
        h4(textOutput(ns("rectilinear_cost")))
    ),
    
    div(class = "content-panel",
        
        h3("Euclidean Minisum - Weiszfeld Method"),
        
        h4("Initial Centre of Gravity"),
        tableOutput(ns("gravity")),
        
        h4("Iteration Details"),
        tableOutput(ns("iterations")),
        
        textOutput(ns("convergence")),
        
        h4("Final Euclidean Location"),
        tableOutput(ns("euclidean_location")),
        
        h4(textOutput(ns("euclidean_cost")))
    )
  )
}


location_single_facility_server <- function(id) {
  
  moduleServer(id, function(input, output, session) {
    
    parse_numbers <- function(text) {
      
      suppressWarnings(
        as.numeric(
          trimws(strsplit(text, ",")[[1]])
        )
      )
    }
    
    
    weighted_median <- function(values, weights, names) {
      
      index <- order(values)
      
      sorted_values <- values[index]
      sorted_weights <- weights[index]
      
      cumulative <- cumsum(sorted_weights)
      
      half <- sum(weights) / 2
      
      position <- which(cumulative >= half)[1]
      
      table <- data.frame(
        
        Point = names[index],
        
        Coordinate = sorted_values,
        
        Weight = sorted_weights,
        
        Cumulative_Weight = cumulative,
        
        stringsAsFactors = FALSE
      )
      
      list(
        
        value = sorted_values[position],
        
        table = table
      )
    }
    
    
    result <- eventReactive(input$calculate, {
      
      points <- trimws(
        strsplit(input$points, ",")[[1]]
      )
      
      weights <- parse_numbers(input$weights)
      
      n <- length(points)
      
      validate(
        
        need(n >= 1,
             "Enter at least one existing point."),
        
        need(all(nzchar(points)),
             "Point names cannot be empty."),
        
        need(!anyDuplicated(points),
             "Point names must be unique."),
        
        need(length(weights) == n,
             "Enter one weight for each point."),
        
        need(all(is.finite(weights)) &&
               all(weights >= 0),
             "Enter valid nonnegative weights."),
        
        need(is.finite(sum(weights)) &&
               sum(weights) > 0,
             "Total weight must be positive and finite.")
      )
      
      
      lines <- strsplit(
        trimws(input$coordinates), "\n"
      )[[1]]
      
      rows <- lapply(lines, parse_numbers)
      
      validate(
        
        need(length(rows) == n,
             "Enter coordinates for every point."),
        
        need(all(lengths(rows) == 2),
             "Each row must contain X and Y.")
      )
      
      coords <- do.call(rbind, rows)
      
      validate(
        need(all(is.finite(coords)),
             "Enter valid numeric coordinates.")
      )
      
      
      # PART 1 - WEIGHTED MEDIAN RULE
      
      median_x <- weighted_median(
        coords[, 1], weights, points
      )
      
      median_y <- weighted_median(
        coords[, 2], weights, points
      )
      
      rect_x <- median_x$value
      rect_y <- median_y$value
      
      rect_cost <- sum(
        
        weights * (
          
          abs(coords[, 1] - rect_x) +
            
            abs(coords[, 2] - rect_y)
        )
      )
      
      
      # PART 2 - WEISZFELD METHOD
      
      # Remove zero-weight points from iteration.
      
      active <- weights > 0
      
      p <- coords[active, , drop = FALSE]
      
      w <- weights[active]
      
      
      # Initial centre of gravity.
      
      gravity_x <- sum(w * p[, 1]) / sum(w)
      
      gravity_y <- sum(w * p[, 2]) / sum(w)
      
      current <- c(gravity_x, gravity_y)
      
      tolerance <- 1e-6
      
      max_iterations <- 1000
      
      converged <- FALSE
      
      
      euclidean_objective <- function(location) {
        
        sum(
          
          w * sqrt(
            
            (p[, 1] - location[1])^2 +
              
              (p[, 2] - location[2])^2
          )
        )
      }
      
      
      history <- data.frame(
        
        Iteration = 0,
        
        X = current[1],
        
        Y = current[2],
        
        Total_Cost = euclidean_objective(current),
        
        Change = NA_real_
      )
      
      
      for (iteration in seq_len(max_iterations)) {
        
        dx <- p[, 1] - current[1]
        
        dy <- p[, 2] - current[2]
        
        distances <- sqrt(dx^2 + dy^2)
        
        coincident <- distances == 0
        
        other <- !coincident
        
        
        # Handle coincidence with an existing point.
        
        if (any(coincident)) {
          
          if (!any(other)) {
            
            converged <- TRUE
            break
          }
          
          residual <- c(
            
            sum(w[other] * dx[other] /
                  distances[other]),
            
            sum(w[other] * dy[other] /
                  distances[other])
          )
          
          residual_norm <- sqrt(sum(residual^2))
          
          coincident_weight <- sum(w[coincident])
          
          
          if (residual_norm <= coincident_weight) {
            
            converged <- TRUE
            break
          }
          
          
          adjusted_weights <-
            w[other] / distances[other]
          
          target <- c(
            
            sum(adjusted_weights * p[other, 1]) /
              sum(adjusted_weights),
            
            sum(adjusted_weights * p[other, 2]) /
              sum(adjusted_weights)
          )
          
          beta <- coincident_weight / residual_norm
          
          next_location <-
            (1 - beta) * target + beta * current
          
        } else {
          
          adjusted_weights <- w / distances
          
          next_location <- c(
            
            sum(adjusted_weights * p[, 1]) /
              sum(adjusted_weights),
            
            sum(adjusted_weights * p[, 2]) /
              sum(adjusted_weights)
          )
        }
        
        
        change <- sqrt(
          
          sum((next_location - current)^2)
        )
        
        
        validate(
          
          need(all(is.finite(next_location)) &&
                 is.finite(change),
               "Calculated values are too large.")
        )
        
        
        history <- rbind(
          
          history,
          
          data.frame(
            
            Iteration = iteration,
            
            X = next_location[1],
            
            Y = next_location[2],
            
            Total_Cost =
              euclidean_objective(next_location),
            
            Change = change
          )
        )
        
        
        current <- next_location
        
        
        if (change <= tolerance) {
          
          converged <- TRUE
          break
        }
      }
      
      
      list(
        
        sorted_x = median_x$table,
        
        sorted_y = median_y$table,
        
        half_weight = sum(weights) / 2,
        
        median_location = data.frame(
          X = rect_x,
          Y = rect_y
        ),
        
        rectilinear_cost = rect_cost,
        
        gravity = data.frame(
          X = gravity_x,
          Y = gravity_y
        ),
        
        iterations = history,
        
        euclidean_location = data.frame(
          X = current[1],
          Y = current[2]
        ),
        
        euclidean_cost =
          euclidean_objective(current),
        
        converged = converged
      )
      
    })
    
    
    output$sorted_x <- renderTable({
      
      result()$sorted_x
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 4)
    
    
    output$sorted_y <- renderTable({
      
      result()$sorted_y
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 4)
    
    
    output$half_weight <- renderText({
      
      paste(
        "Half of Total Weight:",
        result()$half_weight
      )
      
    })
    
    
    output$median_location <- renderTable({
      
      result()$median_location
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 4)
    
    
    output$rectilinear_cost <- renderText({
      
      paste(
        
        "Minimum Rectilinear Cost:",
        
        round(result()$rectilinear_cost, 4)
      )
      
    })
    
    
    output$gravity <- renderTable({
      
      result()$gravity
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 4)
    
    
    output$iterations <- renderTable({
      
      result()$iterations
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 6,
    na = "-")
    
    
    output$convergence <- renderText({
      
      if (result()$converged) {
        
        paste(
          
          "Converged after",
          
          nrow(result()$iterations) - 1,
          
          "iterations."
        )
        
      } else {
        
        "Maximum iterations reached. Result is approximate."
      }
      
    })
    
    
    output$euclidean_location <- renderTable({
      
      result()$euclidean_location
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 4)
    
    
    output$euclidean_cost <- renderText({
      
      paste(
        
        if (result()$converged)
          "Approximate Minimum Euclidean Cost:"
        else
          "Final Euclidean Cost (not converged):",
        
        round(result()$euclidean_cost, 4)
      )
      
    })
    
  })
}