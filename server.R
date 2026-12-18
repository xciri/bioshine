
server <- function(input, output, session) {
  
#api state
  last_updated <- reactiveVal(NULL)
  api_status <- reactiveVal("Connecting...")
  
  
#Data acquisition

# 1. Populate diseases once when the session starts
observe({
    diseases <- tryCatch(
      fetch_nndss_diseases(area = "US RESIDENTS"),
      error = function(e) "Pertussis"
    )
    default_disease <- if ("Pertussis" %in% diseases) "Pertussis" else diseases[1]
    updateSelectInput(
      session, "disease",
      choices = diseases,
      selected = default_disease
    )
  })
  # 2. Cascade: update available years whenever disease changes
  observeEvent(input$disease, {
    req(nzchar(input$disease))
    years <- tryCatch(
      fetch_nndss_years(disease = input$disease, area = "US RESIDENTS"),
      error = function(e) integer(0)
    )
    req(length(years) > 0)
    current_year <- suppressWarnings(as.integer(isolate(input$year)))
    selected_year <- if (!is.na(current_year) && current_year %in% years) {
      current_year
    } else {
      years[1] # most recent year (sorted DESC)
    }
    updateSelectInput(
      session, "year",
      choices = years,
      selected = selected_year
    )
  })
  
disease_data <- reactive({
    
  req(input$disease, input$year)
  
    invalidateLater(
      REFRESH_INTERVAL,
      session
    )
    
    input$refresh
    
    api_status("Connecting...")
    
    tryCatch({
      
      raw <- fetch_nndss(
        disease = input$disease,
        area = "US RESIDENTS",
        year = as.integer(input$year)
      )
      
      clean <- process_nndss(raw)
      
      last_updated(Sys.time())
      api_status("Connected")
      
      clean
      
    }, error = function(e) {
      
      api_status("Error")
      
      validate(
        need(FALSE, conditionMessage(e))
      )
      
    })
    
  })
  
  
#Statistical model
  trend_model <- reactive({
    
    data <- disease_data()
    
    validate(
      need(
        sum(is.finite(data$cases)) >= 10,
        "Insufficient observations for regression."
      ),
      need(
        any(data$cases > 0, na.rm = TRUE),
        "No positive case counts."
      )
    )
    
    fit_poisson_trend(
      data,
      family = quasipoisson(link = "log")
    )
    
  })
  
  
#Results
  trend_stats <- reactive({
    
    summarize_trend(trend_model())
    
  })
  
  trend_diagnostics <- reactive({
    
    diagnose_trend(trend_model())
    
  })
  
  
#Overview outputs
  output$total_cases <- renderText({
    
    data <- disease_data()
    
    data <- data[order(data$date), ]
    
    cases <- tail(data$cumulative_cases, 1)
    
    if (length(cases) == 0 || is.na(cases)) {
      return("Unavailable")
    }
    
    format(cases, big.mark = ",")
    
  })
  
  output$weekly_change <- renderText({
    
    sprintf(
      "%+.2f%%",
      trend_stats()$weekly_change
    )
    
  })
  
  output$api_status <- renderText({
    
    api_status()
    
  })
  
  output$last_updated <- renderText({
    
    req(last_updated())
    
    paste(
      "Last retrieved:",
      format(
        last_updated(),
        "%Y-%m-%d %H:%M:%S"
      )
    )
    
  })
  
  output$disease_plot <- renderPlot({
    
    plot_weekly_cases(disease_data())
    
  })
  
  output$cumulative_plot <- renderPlot({
    
    plot_cumulative_cases(disease_data())
    
  })
  
  output$disease_table <- renderTable({
    
    data <- disease_data()
    
    data <- data[order(data$date), ]
    
    tail(data, 10)
    
  })
  
  
# STATISTICAL ANALYSIS OUTPUTS
  output$trend_growth <- renderText({
    
    sprintf(
      "%+.2f%%",
      trend_stats()$weekly_change
    )
    
  })
  
  output$p_value <- renderText({
    
    format.pval(
      trend_stats()$p_value,
      digits = 3,
      eps = 0
    )
    
  })
  
  output$dispersion <- renderText({
    
    sprintf(
      "%.3f",
      trend_stats()$dispersion
    )
    
  })
  
  output$trend_ci <- renderText({
    
    stats <- trend_stats()
    
    sprintf(
      "%.2f%% to %.2f%%",
      stats$lower_ci,
      stats$upper_ci
    )
    
  })
  
  output$statistical_plot <- renderPlot({
    
    plot_poisson_trend(
      disease_data(),
      trend_model()
    )
    
  })
  
  output$trend_interpretation <- renderText({
    
    interpret_trend(trend_model())
    
  })
  
  output$autocorrelation <- renderText({
    
    sprintf(
      "p = %.4f",
      trend_diagnostics()$autocorrelation_p
    )
    
  })
  
  output$acf_plot <- renderPlot({
    
    res <- residuals(
      trend_model(),
      type = "pearson"
    )
    
    acf(
      res,
      lag.max = 20,
      main = "Residual Autocorrelation"
    )
    
  })
  
  output$diagnostics_table <- renderTable({
    
    d <- trend_diagnostics()
    s <- trend_stats()
    
    data.frame(
      
      Diagnostic = c(
        "Model family",
        "Observations",
        "Pearson dispersion",
        "Trend significance",
        "Overdispersion",
        "Residual autocorrelation",
        "Seasonality"
      ),
      
      Result = c(
        s$model_family,
        d$observations,
        round(d$dispersion, 3),
        
        if (s$significant)
          "Significant"
        else
          "Not significant",
        
        if (d$overdispersion)
          "Detected - adjustment applied"
        else
          "Not flagged",
        
        if (d$autocorrelation_detected)
          "Detected"
        else
          "Not detected",
        
        "Not evaluated"
      )
      
    )
    
  })
  
}
