ui <- page_sidebar(
  
  title = "Disease Surveillance Platform",
  
  theme = bs_theme(
    version = 5,
    bootswatch = "darkly"
  ),
  
  sidebar = sidebar(
    
    selectInput(
      "disease",
      "Select Disease",
      choices = c(
        "Influenza",
        "COVID-19",
        "Measles",
        "RSV"
      )
    ),
    
    dateRangeInput(
      "date_range",
      "Reporting Period",
      start = Sys.Date() - 90,
      end = Sys.Date()
    ),
    
    actionButton(
      "refresh",
      "Refresh Data"
    ),
    
    hr(),
    
    textOutput("last_updated")
  ),
  
  layout_columns(
    
    value_box(
      title = "Reported Cases",
      value = textOutput("total_cases")
    ),
    
    value_box(
      title = "Weekly Change",
      value = textOutput("weekly_change")
    ),
    
    value_box(
      title = "API Status",
      value = textOutput("api_status")
    )
  ),
  
  card(
    card_header("Disease Trends"),
    plotOutput("disease_plot")
  ),
  
  card(
    card_header("Surveillance Data"),
    tableOutput("disease_table")
  )
)