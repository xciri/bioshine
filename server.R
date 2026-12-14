server <- function(input, output, session) {
  
  # Track refresh time
  last_updated <- reactiveVal(Sys.time())
  
  # Generate temporary test data
  disease_data <- reactive({
    
    input$refresh
    
    req(input$disease, input$date_range)
    
    dates <- seq(
      from = input$date_range[1],
      to = input$date_range[2],
      by = "day"
    )
    
    data.frame(
      date = dates,
      disease = input$disease,
      cases = rpois(length(dates), lambda = 100)
    )
  })
  
  # Update refresh timestamp
  observeEvent(input$refresh, {
    last_updated(Sys.time())
  })
  
  # Total reported cases
  output$total_cases <- renderText({
    format(
      sum(disease_data()$cases),
      big.mark = ","
    )
  })
  
  # Placeholder metrics
  output$weekly_change <- renderText({
    "N/A"
  })
  
  output$api_status <- renderText({
    "Demo Mode"
  })
  
  # Last refresh timestamp
  output$last_updated <- renderText({
    paste(
      "Last refresh:",
      format(last_updated(), "%Y-%m-%d %H:%M:%S")
    )
  })
  
  # Disease trend plot
  output$disease_plot <- renderPlot({
    
    data <- disease_data()
    
    plot(
      data$date,
      data$cases,
      type = "l",
      col = "steelblue",
      lwd = 2,
      xlab = "Date",
      ylab = "Reported Cases",
      main = input$disease
    )
  })
  
  # Surveillance table
  output$disease_table <- renderTable({
    head(disease_data(), 10)
  })
  
}