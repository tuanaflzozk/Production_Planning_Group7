# Assignment 4 - Load-distance and Centre of Gravity

location_load_gravity_ui <- function(id) {
  
  ns <- NS(id)
  
  tagList(
    
    div(class = "page-header",
        h2("Load-distance & Centre of Gravity"),
        p("Evaluate candidate facility locations using weighted distances.")
    ),
    
    div(class = "content-panel",
        
        h4("Existing Points"),
        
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
          ns("loads"),
          "Loads (comma separated)",
          value = "20,40,30"
        ),
        
        h4("Candidate Sites"),
        
        textInput(
          ns("sites"),
          "Candidate Site Names (comma separated)",
          value = "Site 1, Site 2, Site 3"
        ),
        
        textAreaInput(
          ns("site_coordinates"),
          "Candidate Site Coordinates (X, Y)",
          value = "4,4\n6,4\n5,6",
          rows = 5,
          width = "100%"
        ),
        
        radioButtons(
          ns("distance_type"),
          "Distance Method",
          choices = c(
            "Rectilinear Distance" = "rectilinear",
            "Euclidean Distance" = "euclidean"
          ),
          selected = "rectilinear"
        ),
        
        actionButton(
          ns("calculate"),
          "Calculate Load-distance & Centre of Gravity",
          class = "btn-primary"
        )
    ),
    
    div(class = "content-panel",
        
        h4("Load-distance Scores"),
        
        textOutput(ns("selected_method")),
        
        tableOutput(ns("load_distance_table")),
        
        h4(textOutput(ns("best_site"))),
        
        h4("Centre of Gravity"),
        
        tableOutput(ns("gravity_table"))
    )
  )
}


location_load_gravity_server <- function(id) {
  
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
    
    
    parse_coordinates <- function(text, n) {
      
      lines <- strsplit(
        trimws(text), "\n"
      )[[1]]
      
      rows <- lapply(lines, parse_numbers)
      
      validate(
        
        need(length(rows) == n,
             "Enter coordinates for every point or site."),
        
        need(all(lengths(rows) == 2),
             "Each coordinate row must contain X and Y.")
      )
      
      mat <- do.call(rbind, rows)
      
      validate(
        
        need(all(is.finite(mat)),
             "Enter valid numeric coordinates.")
      )
      
      mat
    }
    
    
    result <- eventReactive(input$calculate, {
      
      points <- parse_names(input$points)
      
      sites <- parse_names(input$sites)
      
      loads <- parse_numbers(input$loads)
      
      n <- length(points)
      
      m <- length(sites)
      
      validate(
        
        need(n >= 1 && m >= 1,
             "Enter existing points and candidate sites."),
        
        need(all(nzchar(points)) &&
               all(nzchar(sites)),
             "Names cannot be empty."),
        
        need(!anyDuplicated(points) &&
               !anyDuplicated(sites),
             "Names must be unique."),
        
        need(length(loads) == n,
             "Enter one load for each existing point."),
        
        need(all(is.finite(loads)) &&
               all(loads >= 0),
             "Loads must be valid nonnegative numbers."),
        
        need(is.finite(sum(loads)) &&
               sum(loads) > 0,
             "Total load must be positive and finite.")
      )
      
      
      coords <- parse_coordinates(
        input$coordinates, n
      )
      
      site_coords <- parse_coordinates(
        input$site_coordinates, m
      )
      
      
      # Calculate load-distance scores.
      
      scores <- numeric(m)
      
      for (j in seq_len(m)) {
        
        dx <- abs(
          coords[, 1] - site_coords[j, 1]
        )
        
        dy <- abs(
          coords[, 2] - site_coords[j, 2]
        )
        
        
        if (input$distance_type == "rectilinear") {
          
          distances <- dx + dy
          
        } else {
          
          distances <- sqrt(dx^2 + dy^2)
        }
        
        
        scores[j] <- sum(loads * distances)
      }
      
      
      # Calculate centre of gravity.
      
      gravity_x <- sum(
        loads * coords[, 1]
      ) / sum(loads)
      
      gravity_y <- sum(
        loads * coords[, 2]
      ) / sum(loads)
      
      
      validate(
        
        need(all(is.finite(scores)) &&
               is.finite(gravity_x) &&
               is.finite(gravity_y),
             "Calculated values are too large.")
      )
      
      
      load_distance_table <- data.frame(
        
        Site = sites,
        
        X = site_coords[, 1],
        
        Y = site_coords[, 2],
        
        Load_Distance_Score = scores,
        
        stringsAsFactors = FALSE
      )
      
      
      gravity_table <- data.frame(
        
        X = gravity_x,
        
        Y = gravity_y
      )
      
      
      list(
        
        table = load_distance_table,
        
        gravity = gravity_table,
        
        method = input$distance_type,
        
        best_sites = sites[
          abs(scores - min(scores)) <=
            1e-10 * max(1, abs(min(scores)))
        ],
        
        minimum_score = min(scores)
      )
      
    })
    
    
    output$selected_method <- renderText({
      
      if (result()$method == "rectilinear") {
        
        "Distance Method: Rectilinear Distance"
        
      } else {
        
        "Distance Method: Euclidean Distance"
      }
      
    })
    
    
    output$load_distance_table <- renderTable({
      
      result()$table
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 4)
    
    
    output$best_site <- renderText({
      
      r <- result()
      
      paste0(
        
        "Lowest Load-distance Score: ",
        
        paste(r$best_sites, collapse = ", "),
        
        " | Score: ",
        
        round(r$minimum_score, 4)
      )
      
    })
    
    
    output$gravity_table <- renderTable({
      
      result()$gravity
      
    }, striped = TRUE,
    bordered = TRUE,
    digits = 4)
    
  })
}