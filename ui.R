library(shiny)
library(DT)
library(ggplot2)

ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("
      body {
        background-color: #f4f7f4;
        font-family: Arial, sans-serif;
      }

      .main-title {
        color: #397D54;
        font-weight: bold;
        text-align: right;
        margin: 15px 25px 25px 0;
      }

      .navigation-panel {
        background: white;
        padding: 18px;
        border-radius: 10px;
        border: 1px solid #dce5dc;
        margin-bottom: 18px;
      }

      .mode-button {
        width: 100%;
        margin-bottom: 10px;
        text-align: left;
        font-weight: bold;
        border-radius: 7px;
        padding: 12px;
      }

      .mode-button-active {
        background-color: #397D54 !important;
        color: white !important;
        border-color: #397D54 !important;
      }

      .mode-button-inactive {
        background-color: #edf3ed !important;
        color: #397D54 !important;
        border-color: #dce5dc !important;
      }

      .filter-heading {
        color: #397D54;
        font-weight: bold;
        margin-top: 20px;
        margin-bottom: 12px;
      }

      .top-navigation {
        background: white;
        padding: 12px;
        border: 1px solid #dce5dc;
        border-radius: 10px;
        margin-bottom: 20px;
      }

      .nav-tabs > li > a {
        color: #397D54 !important;
        font-weight: bold;
        border-radius: 6px 6px 0 0;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover {
        color: white !important;
        background-color: #397D54 !important;
        border-color: #397D54 !important;
      }

      .content-card {
        background: white;
        padding: 18px;
        border: 1px solid #dce5dc;
        border-radius: 10px;
        margin-bottom: 18px;
      }

      .section-title {
        color: #397D54;
        font-weight: bold;
        margin-top: 5px;
        margin-bottom: 18px;
      }

      .metric-card {
        background: white;
        border: 1px solid #dce5dc;
        border-left: 5px solid #397D54;
        border-radius: 8px;
        padding: 15px;
        margin-bottom: 15px;
        min-height: 100px;
      }

      .metric-label {
        color: #68776b;
        font-size: 13px;
      }

      .metric-value {
        color: #397D54;
        font-size: 25px;
        font-weight: bold;
      }

      .btn-success {
        background-color: #397D54;
        border-color: #397D54;
      }

      .btn-success:hover {
        background-color: #2d6342;
        border-color: #2d6342;
      }

      .help-text {
        color: #68776b;
        font-size: 12px;
      }

      .shiny-output-error {
        color: #a94442;
      }
    "))
  ),
  
  fluidRow(
    column(
      width = 12,
      h2(
        "Wildlife Population Demographic Decision-Support System",
        class = "main-title"
      )
    )
  ),
  
  fluidRow(
    
    # LEFT NAVIGATION AND SHARED FILTERS
    column(
      width = 3,
      
      div(
        class = "navigation-panel",
        
        h4("NAVIGATION", class = "filter-heading"),
        
        actionButton(
          "individual_mode",
          "Individual Registry",
          icon = icon("paw"),
          class = "mode-button mode-button-active"
        ),
        
        actionButton(
          "population_mode",
          "Population Analyses",
          icon = icon("chart-line"),
          class = "mode-button mode-button-inactive"
        ),
        
        tags$hr(),
        
        h4("SHARED FILTERS", class = "filter-heading"),
        
        selectInput(
          "park_filter",
          "Park / Management Area",
          choices = "All Parks",
          selected = "All Parks"
        ),
        
        selectInput(
          "species_filter",
          "Species",
          choices = "All Species",
          selected = "All Species"
        ),
        
        selectInput(
          "sex_filter",
          "Sex",
          choices = "All",
          selected = "All"
        ),
        
        selectInput(
          "age_class_filter",
          "Age Class",
          choices = "All",
          selected = "All"
        ),
        
        actionButton(
          "reset_filters",
          "Reset Filters",
          icon = icon("refresh"),
          class = "btn-default btn-sm"
        ),
        
        tags$hr(),
        
        h4("DATA STATUS", class = "filter-heading"),
        
        textOutput("data_status"),
        
        br(),
        
        p(
          class = "help-text",
          "Filters are shared between Individual Registry and Population Analyses."
        )
      )
    ),
    
    # MAIN DASHBOARD AREA
    column(
      width = 9,
      
      uiOutput("mode_tabs")
    )
  )
)
