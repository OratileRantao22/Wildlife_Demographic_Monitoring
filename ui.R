
# =========================================================
# WILDLIFE POPULATION MANAGEMENT SYSTEM
# USER INTERFACE
# =========================================================

library(shiny)
library(shinydashboard)
library(DT)

ui <- dashboardPage(
  
  skin = "green",
  
  dashboardHeader(
    title = "Wildlife Population Management System",
    titleWidth = 330
  ),
  
  dashboardSidebar(
    width = 260,
    
    sidebarMenu(
      id = "main_tabs",
      
      menuItem("Population Overview",
               tabName = "overview",
               icon = icon("dashboard")),
      
      menuItem("Demographic Dynamics",
               tabName = "dynamics",
               icon = icon("exchange")),
      
      menuItem("Population Growth",
               tabName = "growth",
               icon = icon("line-chart")),
      
      menuItem("Population Viability",
               tabName = "viability",
               icon = icon("heartbeat")),
      
      menuItem("Harvest Analysis",
               tabName = "harvest",
               icon = icon("balance-scale")),
      
      menuItem("Data Management",
               tabName = "data",
               icon = icon("database"))
    ),
    
    hr(),
    
    h4("Data Upload", style = "padding-left: 15px;"),
    
    fileInput(
      "population_file",
      "Upload Excel Workbook",
      accept = c(".xlsx", ".xls")
    ),
    
    uiOutput("upload_status"),
    
    hr(),
    
    h4("Population Filters", style = "padding-left: 15px;"),
    
    selectInput(
      "species_filter",
      "Species",
      choices = c("All Species"),
      selected = "All Species"
    ),
    
    selectInput(
      "sex_filter",
      "Sex",
      choices = c("All", "Male", "Female", "Unknown"),
      selected = "All"
    ),
    
    selectInput(
      "age_filter",
      "Age Class",
      choices = c(
        "All",
        "Calf",
        "Juvenile",
        "Subadult",
        "Adult",
        "Unknown"
      ),
      selected = "All"
    )
  ),
  
  dashboardBody(
    
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f5f7f5;
        }

        .main-header .logo {
          font-weight: bold;
          font-size: 17px;
        }

        .main-sidebar {
          background-color: #203b2b;
        }

        .skin-green .sidebar-menu > li.active > a {
          border-left-color: #91b96e;
          background-color: #315a40;
        }

        .box {
          border-top: 3px solid #397D54;
          border-radius: 6px;
          box-shadow: 0 2px 5px rgba(0,0,0,0.06);
        }

        .box-title {
          color: #315a40;
          font-weight: bold;
        }

        .section-heading {
          color: #315a40;
          font-weight: bold;
          margin-top: 5px;
          margin-bottom: 15px;
        }

        .small-box {
          border-radius: 6px;
        }

        .dataTables_wrapper {
          overflow-x: auto;
        }
      "))
    ),
    
    tabItems(
      
      # ===================================================
      # 1. POPULATION OVERVIEW
      # ===================================================
      
      tabItem(
        tabName = "overview",
        
        h2("Population Overview",
           class = "section-heading"),
        
        fluidRow(
          valueBoxOutput("total_population", width = 3),
          valueBoxOutput("male_population", width = 3),
          valueBoxOutput("female_population", width = 3),
          valueBoxOutput("species_count", width = 3)
        ),
        
        fluidRow(
          box(
            title = "Population by Species",
            width = 6,
            status = NULL,
            plotOutput("species_plot", height = 300)
          ),
          
          box(
            title = "Population by Sex",
            width = 6,
            status = NULL,
            plotOutput("sex_plot", height = 300)
          )
        ),
        
        fluidRow(
          box(
            title = "Population by Age Class",
            width = 6,
            status = NULL,
            plotOutput("age_class_plot", height = 300)
          ),
          
          box(
            title = "Population by Age Category",
            width = 6,
            status = NULL,
            plotOutput("age_category_plot", height = 300)
          )
        ),
        
        fluidRow(
          box(
            title = "Population Summary",
            width = 12,
            DTOutput("population_summary")
          )
        )
      ),
      
      # ===================================================
      # 2. DEMOGRAPHIC DYNAMICS
      # ===================================================
      
      tabItem(
        tabName = "dynamics",
        
        h2("Demographic Dynamics",
           class = "section-heading"),
        
        p(
          "Monitor the events that cause wildlife populations to increase or decrease."
        ),
        
        fluidRow(
          valueBoxOutput("birth_count", width = 3),
          valueBoxOutput("mortality_count", width = 3),
          valueBoxOutput("immigration_count", width = 3),
          valueBoxOutput("emigration_count", width = 3)
        ),
        
        fluidRow(
          box(
            title = "Recruitment Records",
            width = 6,
            status = NULL,
            DTOutput("recruitment_table")
          ),
          
          box(
            title = "Mortality Records",
            width = 6,
            status = NULL,
            DTOutput("mortality_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Immigration Records",
            width = 6,
            status = NULL,
            DTOutput("immigration_table")
          ),
          
          box(
            title = "Emigration Records",
            width = 6,
            status = NULL,
            DTOutput("emigration_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Demographic Events Over Time",
            width = 12,
            status = NULL,
            plotOutput("demographic_trend", height = 350)
          )
        ),
        
        fluidRow(
          box(
            title = "Population Balance",
            width = 12,
            status = NULL,
            DTOutput("population_balance")
          )
        )
      ),
      
      # ===================================================
      # 3. POPULATION GROWTH
      # ===================================================
      
      tabItem(
        tabName = "growth",
        
        h2("Population Growth",
           class = "section-heading"),
        
        fluidRow(
          box(
            title = "Projection Parameters",
            width = 4,
            status = NULL,
            
            numericInput(
              "growth_years",
              "Projection Period (years)",
              value = 10,
              min = 1,
              max = 50
            ),
            
            sliderInput(
              "growth_survival",
              "Annual Survival Rate",
              min = 0.01,
              max = 1,
              value = 0.90,
              step = 0.01
            ),
            
            numericInput(
              "growth_fecundity",
              "Births per Adult Female per Year",
              value = 0.5,
              min = 0,
              max = 5,
              step = 0.05
            ),
            
            numericInput(
              "growth_immigration",
              "Annual Immigration (animals)",
              value = 0,
              min = 0,
              step = 1
            ),
            
            numericInput(
              "growth_emigration",
              "Annual Emigration (animals)",
              value = 0,
              min = 0,
              step = 1
            ),
            
            numericInput(
              "growth_harvest",
              "Annual Harvest / Removals",
              value = 0,
              min = 0,
              step = 1
            ),
            
            helpText(
              "These are scenario assumptions, not automatically estimated rates."
            )
          ),
          
          box(
            title = "Projected Population",
            width = 8,
            status = NULL,
            plotOutput("growth_plot", height = 350)
          )
        ),
        
        fluidRow(
          valueBoxOutput("growth_initial", width = 4),
          valueBoxOutput("growth_final", width = 4),
          valueBoxOutput("growth_change", width = 4)
        ),
        
        fluidRow(
          box(
            title = "Projection Results",
            width = 12,
            DTOutput("growth_table")
          )
        )
      ),
      
      # ===================================================
      # 4. POPULATION VIABILITY
      # ===================================================
      
      tabItem(
        tabName = "viability",
        
        h2("Population Viability",
           class = "section-heading"),
        
        fluidRow(
          box(
            title = "Simulation Parameters",
            width = 4,
            status = NULL,
            
            numericInput(
              "viability_years",
              "Simulation Period (years)",
              value = 20,
              min = 1,
              max = 50
            ),
            
            sliderInput(
              "viability_survival",
              "Annual Survival Rate",
              min = 0.01,
              max = 1,
              value = 0.90,
              step = 0.01
            ),
            
            numericInput(
              "viability_fecundity",
              "Births per Adult Female per Year",
              value = 0.5,
              min = 0,
              max = 5,
              step = 0.05
            ),
            
            numericInput(
              "viability_immigration",
              "Annual Immigration",
              value = 0,
              min = 0,
              step = 1
            ),
            
            numericInput(
              "viability_emigration",
              "Annual Emigration",
              value = 0,
              min = 0,
              step = 1
            ),
            
            numericInput(
              "viability_threshold",
              "Management Threshold",
              value = 10,
              min = 0,
              step = 1
            ),
            
            actionButton(
              "run_viability",
              "Run Viability Simulation",
              icon = icon("play"),
              class = "btn-success"
            )
          ),
          
          box(
            title = "Population Viability Results",
            width = 8,
            status = NULL,
            
            valueBoxOutput("viability_risk", width = 6),
            valueBoxOutput("viability_final", width = 6),
            
            plotOutput("viability_plot", height = 300)
          )
        ),
        
        fluidRow(
          box(
            title = "Simulation Results",
            width = 12,
            DTOutput("viability_table")
          )
        )
      ),
      
      # ===================================================
      # 5. HARVEST ANALYSIS
      # ===================================================
      
      tabItem(
        tabName = "harvest",
        
        h2("Harvest and Off-take Analysis",
           class = "section-heading"),
        
        fluidRow(
          box(
            title = "Harvest Scenario",
            width = 4,
            status = NULL,
            
            numericInput(
              "harvest_males",
              "Proposed Adult Male Removals per Year",
              value = 0,
              min = 0
            ),
            
            numericInput(
              "harvest_females",
              "Proposed Adult Female Removals per Year",
              value = 0,
              min = 0
            ),
            
            numericInput(
              "harvest_years",
              "Assessment Period (years)",
              value = 10,
              min = 1,
              max = 50
            ),
            
            actionButton(
              "run_harvest",
              "Run Harvest Scenario",
              icon = icon("play"),
              class = "btn-success"
            ),
            
            helpText(
              "This is a scenario comparison, not a sustainable harvest quota recommendation."
            )
          ),
          
          box(
            title = "Harvest Scenario Comparison",
            width = 8,
            status = NULL,
            plotOutput("harvest_plot", height = 350)
          )
        ),
        
        fluidRow(
          box(
            title = "Harvest Scenario Results",
            width = 12,
            DTOutput("harvest_table")
          )
        )
      ),
      
      # ===================================================
      # 6. DATA MANAGEMENT
      # ===================================================
      
      tabItem(
        tabName = "data",
        
        h2("Data Management",
           class = "section-heading"),
        
        fluidRow(
          valueBoxOutput("animal_records", width = 3),
          valueBoxOutput("recruitment_records", width = 3),
          valueBoxOutput("mortality_records", width = 3),
          valueBoxOutput("movement_records", width = 3)
        ),
        
        fluidRow(
          box(
            title = "Animal Register",
            width = 12,
            status = NULL,
            DTOutput("animal_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Population Census",
            width = 12,
            status = NULL,
            DTOutput("census_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Workbook Information",
            width = 12,
            status = NULL,
            verbatimTextOutput("workbook_information")
          )
        )
      )
    )
  )
)