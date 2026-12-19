# Assignment 4 - Weighted Factor Rating and Break-even

location_rating_breakeven_ui <- function(id) {
  
  ns <- NS(id)
  
  tagList(
    
    div(class = "page-header",
        h2("Weighted Factor Rating & Break-even"),
        p("Evaluate and compare candidate facility locations.")
    ),
    
    # PART 1 - WEIGHTED FACTOR RATING
    
    div(class = "content-panel",
        
        h3("Weighted Factor Rating"),
        
        textInput(
          ns("factors"),
          "Factors (comma separated)",
          value = "Labor, Transportation, Infrastructure"
        ),
        
        textInput(
          ns("weights"),
          "Factor Weights (comma separated)",
          value = "0.40, 0.35, 0.25"
        ),
        
        textInput(
          ns("rating_sites"),
          "Candidate Sites (comma separated)",
          value = "Site A, Site B"
        ),
        
        textAreaInput(
          ns("scores"),
          "Score Matrix (rows: factors, columns: sites)",
          value = "80,90\n90,70\n60,80",
          rows = 5,
          width = "100%"
        ),
        
        actionButton(
          ns("calculate_rating"),
          "Calculate Weighted Scores",
          class = "btn-primary"
        ),
        
        h4("Site Ranking"),
        
        tableOutput(ns("rating_table")),
        
        h4(textOutput(ns("best_rating_site")))
    ),
    
    # PART 2 - BREAK-EVEN ANALYSIS
    
    div(class = "content-panel",
        
        h3("Break-even Analysis"),
        
        textInput(
          ns("cost_sites"),
          "Candidate Sites (comma separated)",
          value = "Site A, Site B, Site C"
        ),
        
        textInput(
          ns("fixed_costs"),
          "Fixed Costs (comma separated)",
          value = "10000, 20000, 35000"
        ),
        
        textInput(
          ns("variable_costs"),
          "Variable Costs per Unit (comma separated)",
          value = "15, 10, 5"
        ),
        
        numericInput(
          ns("volume"),
          "Production Volume",
          value = 2500,
          min = 0
        ),
        
        actionButton(
          ns("calculate_breakeven"),
          "Calculate Break-even",
          class = "btn-primary"
        ),
        
        h4("Total Cost Comparison"),
        
        tableOutput(ns("cost_table")),
        
        h4(textOutput(ns("cheapest_site"))),
        
        h4("Crossover Volumes"),
        
        tableOutput(ns("crossover_table")),
        
        h4("Total Cost Lines"),
        
        plotOutput(ns("cost_plot"), height = "400px")
    )
  )
}


location_rating_breakeven_server <- function(id) {
  
  moduleServer(id, function(input, output, session) {
    
    parse_names <- function(text) {
      
      trimws(strsplit(text, ",")[[1]])
    }
    
    
    parse_numbers <- function(text) {
      
      suppressWarnings(
        as.numeric(
          trimws(strsplit(text, ",")[[1]])
        )
      )
    }
    
    
    # PART 1 - WEIGHTED FACTOR RATING
    
    rating_result <- eventReactive(
      input$calculate_rating, {
        
        factors <- parse_names(input$factors)
        
        sites <- parse_names(input$rating_sites)
        
        weights <- parse_numbers(input$weights)
        
        nf <- length(factors)
        ns <- length(sites)
        
        validate(
          
          need(nf >= 1 && ns >= 2,
               "Enter factors and at least two sites."),
          
          need(all(nzchar(factors)) &&
                 all(nzchar(sites)),
               "Names cannot be empty."),
          
          need(!anyDuplicated(factors) &&
                 !anyDuplicated(sites),
               "Names must be unique."),
          
          need(length(weights) == nf,
               "Enter one weight for each factor."),
          
          need(all(is.finite(weights)) &&
                 all(weights >= 0),
               "Enter valid nonnegative weights."),
          
          need(abs(sum(weights) - 1) < 0.000001,
               "Factor weights must sum to 1.")
        )
        
        
        lines <- strsplit(
          trimws(input$scores), "\n"
        )[[1]]
        
        rows <- lapply(lines, parse_numbers)
        
        validate(
          
          need(length(rows) == nf,
               "Incorrect number of score matrix rows."),
          
          need(all(lengths(rows) == ns),
               "Incorrect number of score matrix columns.")
        )
        
        scores <- do.call(rbind, rows)
        
        validate(
          
          need(all(is.finite(scores)) &&
                 all(scores >= 0),
               "Enter valid nonnegative scores.")
        )
        
        
        weighted_scores <- as.numeric(
          crossprod(weights, scores)
        )
        
        ranking <- data.frame(
          
          Site = sites,
          
          Weighted_Score = weighted_scores,
          
          Rank = rank(
            -weighted_scores,
            ties.method = "min"
          ),
          
          stringsAsFactors = FALSE
        )
        
        ranking <- ranking[
          order(ranking$Rank), ,
          drop = FALSE
        ]
        
        rownames(ranking) <- NULL
        
        list(
          
          table = ranking,
          
          best_sites = sites[
            weighted_scores == max(weighted_scores)
          ]
        )
        
      })
    
    
    output$rating_table <- renderTable({
      
      rating_result()$table
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 2)
    
    
    output$best_rating_site <- renderText({
      
      paste(
        "Highest Ranked Site:",
        paste(
          rating_result()$best_sites,
          collapse = ", "
        )
      )
      
    })
    
    
    # PART 2 - BREAK-EVEN ANALYSIS
    
    breakeven_result <- eventReactive(
      input$calculate_breakeven, {
        
        sites <- parse_names(input$cost_sites)
        
        fixed <- parse_numbers(input$fixed_costs)
        
        variable <- parse_numbers(
          input$variable_costs
        )
        
        volume <- input$volume
        
        n <- length(sites)
        
        validate(
          
          need(n >= 2,
               "Enter at least two candidate sites."),
          
          need(all(nzchar(sites)) &&
                 !anyDuplicated(sites),
               "Site names must be nonempty and unique."),
          
          need(length(fixed) == n &&
                 length(variable) == n,
               "Enter fixed and variable costs for each site."),
          
          need(all(is.finite(fixed)) &&
                 all(fixed >= 0),
               "Enter valid fixed costs."),
          
          need(all(is.finite(variable)) &&
                 all(variable >= 0),
               "Enter valid variable costs."),
          
          need(is.finite(volume) &&
                 volume >= 0,
               "Enter a valid production volume.")
        )
        
        
        total_cost <- fixed + variable * volume
        
        validate(
          need(all(is.finite(total_cost)),
               "Calculated costs are too large.")
        )
        
        
        cost_table <- data.frame(
          
          Site = sites,
          
          Fixed_Cost = fixed,
          
          Variable_Cost = variable,
          
          Production_Volume = volume,
          
          Total_Cost = total_cost,
          
          stringsAsFactors = FALSE
        )
        
        
        # Calculate all pairwise crossover volumes.
        
        pairs <- combn(seq_len(n), 2)
        
        crossover_rows <- list()
        
        crossover_values <- numeric(0)
        
        
        for (k in seq_len(ncol(pairs))) {
          
          i <- pairs[1, k]
          j <- pairs[2, k]
          
          denominator <- variable[i] - variable[j]
          
          q <- NA_real_
          
          if (denominator == 0) {
            
            if (fixed[i] == fixed[j]) {
              
              status <- "Identical cost lines"
              
            } else {
              
              status <- "Parallel cost lines"
            }
            
          } else {
            
            q <- (fixed[j] - fixed[i]) /
              denominator
            
            if (!is.finite(q)) {
              
              status <- "No finite crossover"
              
            } else if (q < 0) {
              
              status <- "Negative crossover"
              
            } else {
              
              status <- "Valid crossover"
              
              crossover_values <- c(
                crossover_values, q
              )
            }
          }
          
          
          crossover_rows[[k]] <- data.frame(
            
            Site_1 = sites[i],
            
            Site_2 = sites[j],
            
            Crossover_Volume = q,
            
            Status = status,
            
            stringsAsFactors = FALSE
          )
        }
        
        
        list(
          
          sites = sites,
          
          fixed = fixed,
          
          variable = variable,
          
          volume = volume,
          
          cost_table = cost_table,
          
          crossover_table = do.call(
            rbind, crossover_rows
          ),
          
          crossover_values = crossover_values,
          
          cheapest_sites = sites[
            total_cost == min(total_cost)
          ],
          
          minimum_cost = min(total_cost)
        )
        
      })
    
    
    output$cost_table <- renderTable({
      
      breakeven_result()$cost_table
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 2)
    
    
    output$cheapest_site <- renderText({
      
      r <- breakeven_result()
      
      paste0(
        
        "Cheapest Site: ",
        
        paste(
          r$cheapest_sites,
          collapse = ", "
        ),
        
        " | Total Cost: ",
        
        round(r$minimum_cost, 2)
      )
      
    })
    
    
    output$crossover_table <- renderTable({
      
      breakeven_result()$crossover_table
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 2,
    na = "-")
    
    
    output$cost_plot <- renderPlot({
      
      r <- breakeven_result()
      
      max_volume <- max(
        c(1, r$volume, r$crossover_values)
      ) * 1.2
      
      q <- seq(
        0, max_volume,
        length.out = 200
      )
      
      costs <- sapply(
        seq_along(r$sites),
        function(i) {
          
          r$fixed[i] + r$variable[i] * q
        }
      )
      
      colors <- rep(
        c("#8B5CF6", "#2563EB", "#059669",
          "#DC2626", "#D97706", "#64748B"),
        length.out = length(r$sites)
      )
      
      matplot(
        
        q, costs,
        
        type = "l",
        
        lty = 1,
        
        lwd = 2,
        
        col = colors,
        
        xlab = "Production Volume",
        
        ylab = "Total Cost",
        
        main = "Break-even Analysis"
      )
      
      abline(
        v = r$volume,
        lty = 2,
        col = "gray40"
      )
      
      points(
        rep(r$volume, length(r$sites)),
        r$fixed + r$variable * r$volume,
        col = colors,
        pch = 19
      )
      
      legend(
        
        "topleft",
        
        legend = r$sites,
        
        col = colors,
        
        lty = 1,
        
        lwd = 2,
        
        bty = "n"
      )
      
    })
    
  })
}