ui <- page_sidebar(
  
  title = "BioShine | Disease Surveillance",
  
  theme = bs_theme(
    version = 5,
    bootswatch = "darkly"
  ),
  
  # =====================================
  # SIDEBAR
  # =====================================
  
  sidebar = sidebar(
    
    selectInput(
      "disease",
      "Disease",
      choices = c("Loading..." = ""),
      selected = ""
    ),
    
    selectInput(
      "year",
      "Reporting Year",
      choices = c("Loading..." = ""),
      selected = ""
    ),
    
    actionButton(
      "refresh",
      "Refresh Data"
    ),
    
    hr(),
    
    textOutput("last_updated"),
    
    hr(),
    
    helpText("Data source: CDC NNDSS"),
    helpText("Reported counts may be provisional.")
    
  ),
  
  # =====================================
  # DASHBOARD TABS
  # =====================================
  
  navset_card_tab(
    
    # -----------------------------------
    # TAB 1: DISEASE OVERVIEW
    # -----------------------------------
    
    nav_panel(
      
      "Disease Overview",
      
      layout_columns(
        
        value_box(
          title = "Reported Cases (YTD)",
          value = textOutput("total_cases")
        ),
        
        value_box(
          title = "Estimated Weekly Growth",
          value = textOutput("weekly_change")
        ),
        
        value_box(
          title = "API Status",
          value = textOutput("api_status")
        )
        
      ),
      
      card(
        card_header("Weekly Disease Trends"),
        plotOutput(
          "disease_plot",
          height = "400px"
        )
      ),
      
      card(
        card_header("Cumulative Reported Cases"),
        plotOutput(
          "cumulative_plot",
          height = "350px"
        )
      ),
      
      card(
        card_header("Surveillance Data"),
        tableOutput("disease_table")
      )
      
    ),
    
    # -----------------------------------
    # TAB 2: STATISTICAL ANALYSIS
    # -----------------------------------
    
    nav_panel(
      
      "Statistical Analysis",
      
      layout_columns(
        
        value_box(
          title = "Estimated Weekly Growth",
          value = textOutput("trend_growth")
        ),
        
        value_box(
          title = "Trend p-value",
          value = textOutput("p_value")
        ),
        
        value_box(
          title = "Pearson Dispersion",
          value = textOutput("dispersion")
        )
        
      ),
      
      card(
        card_header("Quasi-Poisson Regression"),
        
        plotOutput(
          "statistical_plot",
          height = "450px"
        )
      ),
      
      card(
        
        card_header(
          "Automated Statistical Assessment"
        ),
        
        textOutput("trend_interpretation"),
        
        hr(),
        
        layout_columns(
          
          value_box(
            title = "95% Confidence Interval",
            value = textOutput("trend_ci")
          ),
          
          value_box(
            title = "Residual Autocorrelation",
            value = textOutput("autocorrelation")
          )
          
        )
        
      ),
      
      card(
        card_header("Residual Autocorrelation"),
        plotOutput(
          "acf_plot",
          height = "300px"
        )
      ),
      
      card(
        card_header("Model Diagnostics"),
        tableOutput("diagnostics_table")
      )
      
    )
    
  )
  
)
