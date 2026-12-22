# Shared helpers for Assignment 5 - Inventory Planning.
# Uses only base R, shiny, and the existing readxl dependency for Excel input.

inventory_period_days <- function(unit, working_days_year) {
  switch(as.character(unit),
    day = 1,
    week = working_days_year / 52,
    month = working_days_year / 12,
    year = working_days_year,
    stop("Unsupported time unit.")
  )
}

inventory_demand_to_daily <- function(rate, unit, working_days_year) {
  rate / inventory_period_days(unit, working_days_year)
}

inventory_lead_to_days <- function(value, unit, working_days_year) {
  value * inventory_period_days(unit, working_days_year)
}

inventory_holding_cost <- function(method, direct_h, interest_percent, unit_cost) {
  if (identical(method, "rate")) {
    as.numeric(interest_percent) / 100 * as.numeric(unit_cost)
  } else {
    as.numeric(direct_h)
  }
}

inventory_read_table <- function(path, filename) {
  ext <- tolower(tools::file_ext(filename))
  if (identical(ext, "csv")) {
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  } else if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Excel input requires the readxl package. Install it with install.packages('readxl').")
    }
    as.data.frame(readxl::read_excel(path, sheet = 1), stringsAsFactors = FALSE)
  } else {
    stop("Please upload a CSV, XLSX, or XLS file.")
  }
}

inventory_normalize_names <- function(x) {
  gsub("[^a-z0-9]", "", tolower(names(x)))
}

inventory_find_column <- function(data, candidates) {
  nm <- inventory_normalize_names(data)
  hit <- match(candidates, nm, nomatch = 0L)
  hit <- hit[hit > 0L]
  if (length(hit)) hit[[1L]] else NA_integer_
}

inventory_policy_download <- function(data, filename) {
  utils::write.csv(data, filename, row.names = FALSE, na = "")
}


# Presentation-only measurement settings; no numerical unit or currency conversion.
ppc_default_units <- function() list(product = "units", currency = "currency units")
ppc_unit_label <- function(value, fallback) {
  if (is.null(value) || length(value) != 1L || is.na(value)) return(fallback)
  value <- trimws(as.character(value))
  if (!nzchar(value) || nchar(value) > 24L ||
      !grepl("^[[:alnum:] ._-]+$", value)) return(fallback)
  value
}
ppc_label <- function(x, settings) {
  singular <- if (identical(settings$product, "units")) "unit" else settings$product
  x <- gsub("lead-time units", "@@PPC_LT@@", x, fixed = TRUE)
  x <- gsub("time units", "@@PPC_TIME@@", x, fixed = TRUE)
  x <- gsub("currency units", "@@PPC_MONEY@@", x, fixed = TRUE)
  x <- gsub("product units", "@@PPC_PRODUCT@@", x, fixed = TRUE)
  x <- gsub("\\bunits\\b", "@@PPC_PRODUCT@@", x, perl = TRUE)
  x <- gsub("(/\\s*|per |capacity )unit\\b", "\\1@@PPC_SINGLE@@", x, perl = TRUE)
  x <- gsub("@@PPC_PRODUCT@@", settings$product, x, fixed = TRUE)
  x <- gsub("@@PPC_SINGLE@@", singular, x, fixed = TRUE)
  x <- gsub("@@PPC_MONEY@@", settings$currency, x, fixed = TRUE)
  x <- gsub("@@PPC_TIME@@", "time units", x, fixed = TRUE)
  gsub("@@PPC_LT@@", "lead-time units", x, fixed = TRUE)
}
ppc_table_units <- function(data, settings) {
  if (!is.data.frame(data)) return(data)
  if (all(c("Price_Range", "Candidate_Order_Qty", "Total_Annual_Cost") %in% names(data))) {
    headings <- c(Price_Range = "Price Range", Min_Qty = "Min Qty (units)",
      Max_Qty = "Max Qty (units)", Unit_Price = "Unit Price (currency units/unit)",
      EOQ = "EOQ (units)", EOQ_Realizable = "EOQ Realizable",
      Candidate_Order_Qty = "Candidate Qty (units)",
      Annual_Ordering_Cost = "Annual Ordering Cost (currency units/year)",
      Annual_Holding_Cost = "Annual Holding Cost (currency units/year)",
      Annual_Purchase_Cost = "Annual Purchase Cost (currency units/year)",
      Total_Annual_Cost = "Total Annual Cost (currency units/year)")
    z <- names(data)
    names(data) <- ifelse(z %in% names(headings), unname(headings[z]), z)
  }
  if ("Units" %in% names(data) && is.character(data$Units)) {
    data$Units <- ppc_label(data$Units, settings)
  }
  names(data) <- ppc_label(names(data), settings)
  data
}
# Mark static label text; do not touch any numeric or text input values.
ppc_ui_units <- function(tag) {
  if (inherits(tag, "shiny.tag")) {
    wrap <- tag$name %in% c("label", "p")
    tag$children <- lapply(tag$children, function(child) {
      if (wrap && is.character(child) && !inherits(child, "html") &&
          length(child) == 1L && grepl("\\bunit(s)?\\b", child, perl = TRUE)) {
        do.call(shiny::tags$span, c(setNames(list(child), "data-ppc-unit-label"), list(child)))
      } else {
        ppc_ui_units(child)
      }
    })
  } else if (inherits(tag, "shiny.tag.list") || (is.list(tag) && !is.object(tag))) {
    tag[] <- lapply(tag, ppc_ui_units)
  }
  tag
}
