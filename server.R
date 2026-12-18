# ============================================================
# WILDLIFE POPULATION DEMOGRAPHIC DECISION-SUPPORT SYSTEM
# SERVER SCRIPT
# Save as: server.R
# ============================================================

library(shiny)
library(DT)
library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)
library(lubridate)
library(stringr)
library(shinydashboard)

server <- function(input, output, session) {
  
  # ==========================================================
  # 1. REACTIVE DATA STORAGE
  # ==========================================================
  
  animal_data <- reactiveVal(data.frame())
  event_data <- reactiveVal(data.frame())
  sighting_data <- reactiveVal(data.frame())
  group_data <- reactiveVal(data.frame())
  
  upload_status <- reactiveVal("No workbook uploaded yet.")
  upload_summary <- reactiveVal("")
  
  entry_message <- reactiveVal(NULL)
  entry_success <- reactiveVal(FALSE)
  
  current_mode <- reactiveVal("individual")
  
  # ==========================================================
  # 2. HELPER FUNCTIONS
  # ==========================================================
  
  clean_names <- function(data) {
    nm <- tolower(names(data))
    nm <- gsub("[^a-z0-9]+", "_", nm)
    nm <- gsub("^_|_$", "", nm)
    names(data) <- nm
    data
  }
  
  get_column <- function(data, possible_names) {
    matches <- intersect(possible_names, names(data))
    if (length(matches) == 0) return(NULL)
    matches[1]
  }
  
  add_missing_column <- function(data, column, default = NA) {
    if (!column %in% names(data)) {
      data[[column]] <- default
    }
    data
  }
  
  safe_date <- function(x) {
    
    if (inherits(x, "Date")) {
      return(x)
    }
    
    if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) {
      return(as.Date(x))
    }
    
    if (is.numeric(x)) {
      return(as.Date(x, origin = "1899-12-30"))
    }
    
    suppressWarnings(as.Date(x))
  }
  
  # ==========================================================
  # 3. STANDARDISE ANIMAL DATA
  # ==========================================================
  
  standardise_animals <- function(data) {
    
    data <- clean_names(data)
    
    aliases <- list(
      animal_id = c("animal_id", "individual_id", "id", "tag_id"),
      species = c("species", "common_name"),
      sex = c("sex", "gender"),
      dob = c("dob", "date_of_birth", "birth_date"),
      age = c("age", "age_years"),
      age_class = c("age_class", "ageclass"),
      age_category = c("age_category", "age_group"),
      park = c("park", "management_area", "management_park"),
      population_status = c("population_status", "status"),
      notch = c("notch", "ear_notch"),
      location = c("location", "last_seen_location")
    )
    
    for (standard_name in names(aliases)) {
      source_name <- get_column(data, aliases[[standard_name]])
      
      if (!is.null(source_name) && source_name != standard_name) {
        names(data)[names(data) == source_name] <- standard_name
      }
    }
    
    required <- c(
      "animal_id", "species", "sex", "dob", "age",
      "age_class", "age_category", "park",
      "population_status", "notch", "location"
    )
    
    for (column in required) {
      data <- add_missing_column(data, column)
    }
    
    data$animal_id <- as.character(data$animal_id)
    data$species <- as.character(data$species)
    data$sex <- as.character(data$sex)
    data$park <- as.character(data$park)
    data$age_class <- as.character(data$age_class)
    data$age_category <- as.character(data$age_category)
    data$population_status <- as.character(data$population_status)
    data$notch <- as.character(data$notch)
    data$location <- as.character(data$location)
    
    data$dob <- safe_date(data$dob)
    data$age <- suppressWarnings(as.numeric(data$age))
    
    missing_age <- is.na(data$age) & !is.na(data$dob)
    
    data$age[missing_age] <-
      as.numeric(Sys.Date() - data$dob[missing_age]) / 365.25
    
    data
  }
  
  # ==========================================================
  # 4. STANDARDISE EVENT DATA
  # ==========================================================
  
  standardise_events <- function(data) {
    
    data <- clean_names(data)
    
    aliases <- list(
      event_type = c("event_type", "event", "event_category", "type"),
      date = c("date", "event_date", "record_date"),
      animal_id = c("animal_id", "individual_id", "id"),
      species = c("species"),
      park = c("park", "management_area"),
      count = c("count", "number", "quantity", "individuals"),
      immigration_type = c("immigration_type", "immigration_source"),
      cause = c("cause", "reason", "mortality_cause"),
      notes = c("notes", "comments")
    )
    
    for (standard_name in names(aliases)) {
      source_name <- get_column(data, aliases[[standard_name]])
      
      if (!is.null(source_name) && source_name != standard_name) {
        names(data)[names(data) == source_name] <- standard_name
      }
    }
    
    required <- c(
      "event_type", "date", "animal_id", "species",
      "park", "count", "immigration_type", "cause", "notes"
    )
    
    for (column in required) {
      data <- add_missing_column(data, column)
    }
    
    data$event_type <- tolower(trimws(as.character(data$event_type)))
    data$animal_id <- as.character(data$animal_id)
    data$species <- as.character(data$species)
    data$park <- as.character(data$park)
    data$immigration_type <- as.character(data$immigration_type)
    data$count <- suppressWarnings(as.numeric(data$count))
    data$count[is.na(data$count)] <- 1
    data$date <- safe_date(data$date)
    
    data
  }
  
  # ==========================================================
  # 5. STANDARDISE SIGHTINGS
  # ==========================================================
  
  standardise_sightings <- function(data) {
    
    data <- clean_names(data)
    
    aliases <- list(
      animal_id = c("animal_id", "individual_id", "id"),
      date = c("date", "sighting_date", "observation_date"),
      species = c("species"),
      park = c("park", "management_area"),
      location = c("location", "last_seen_location"),
      notes = c("notes", "comments", "observation_notes")
    )
    
    for (standard_name in names(aliases)) {
      source_name <- get_column(data, aliases[[standard_name]])
      
      if (!is.null(source_name) && source_name != standard_name) {
        names(data)[names(data) == source_name] <- standard_name
      }
    }
    
    for (column in c(
      "animal_id", "date", "species", "park", "location", "notes"
    )) {
      data <- add_missing_column(data, column)
    }
    
    data$date <- safe_date(data$date)
    
    data
  }
  
  # ==========================================================
  # 6. STANDARDISE GROUP DATA
  # ==========================================================
  
  standardise_groups <- function(data) {
    
    data <- clean_names(data)
    
    aliases <- list(
      group_id = c("group_id", "herd_id", "pack_id"),
      date = c("date", "census_date", "survey_date"),
      species = c("species"),
      park = c("park", "management_area"),
      group_size = c("group_size", "size", "number_of_animals"),
      location = c("location", "site")
    )
    
    for (standard_name in names(aliases)) {
      source_name <- get_column(data, aliases[[standard_name]])
      
      if (!is.null(source_name) && source_name != standard_name) {
        names(data)[names(data) == source_name] <- standard_name
      }
    }
    
    for (column in c(
      "group_id", "date", "species", "park", "group_size", "location"
    )) {
      data <- add_missing_column(data, column)
    }
    
    data$group_size <- suppressWarnings(as.numeric(data$group_size))
    data$date <- safe_date(data$date)
    
    data
  }
  
  # ==========================================================
  # 7. EXCEL WORKBOOK UPLOAD
  # ==========================================================
  
  observeEvent(input$upload_file, {
    
    req(input$upload_file)
    
    upload_status("Uploading workbook...")
    upload_summary("")
    
    tryCatch({
      
      path <- input$upload_file$datapath
      sheets <- readxl::excel_sheets(path)
      
      imported <- list()
      
      for (sheet in sheets) {
        imported[[tolower(trimws(sheet))]] <-
          readxl::read_excel(path, sheet = sheet) |>
          as.data.frame()
      }
      
      find_sheet <- function(possible_names) {
        
        matches <- intersect(possible_names, names(imported))
        
        if (length(matches) == 0) {
          return(data.frame())
        }
        
        imported[[matches[1]]]
      }
      
      animals <- find_sheet(c(
        "animals", "animal_registry", "registry", "individuals"
      ))
      
      events <- find_sheet(c(
        "events", "demographic_events", "population_events"
      ))
      
      sightings <- find_sheet(c(
        "sightings", "sighting_log", "follow_ups", "followups"
      ))
      
      groups <- find_sheet(c(
        "groups", "group_census", "group_data"
      ))
      
      if (nrow(animals) == 0) {
        stop("No Animals or Animal Registry worksheet was found.")
      }
      
      animals <- standardise_animals(animals)
      events <- standardise_events(events)
      sightings <- standardise_sightings(sightings)
      groups <- standardise_groups(groups)
      
      if (!"animal_id" %in% names(animals)) {
        stop("The animal registry does not contain an Animal ID column.")
      }
      
      animal_data(animals)
      event_data(events)
      sighting_data(sightings)
      group_data(groups)
      
      upload_status("Workbook uploaded successfully.")
      
      upload_summary(paste(
        "Animals:", nrow(animals),
        "| Events:", nrow(events),
        "| Sightings:", nrow(sightings),
        "| Groups:", nrow(groups)
      ))
      
      showNotification(
        "Workbook successfully uploaded.",
        type = "message",
        duration = 5
      )
      
    }, error = function(e) {
      
      upload_status("Workbook upload failed.")
      upload_summary(e$message)
      
      showNotification(
        paste("Upload error:", e$message),
        type = "error",
        duration = 10
      )
    })
    
  })
  
  output$upload_status <- renderText({
    upload_status()
  })
  
  output$upload_summary <- renderText({
    upload_summary()
  })
  
  # ==========================================================
  # 8. NAVIGATION
  # ==========================================================
  
  observeEvent(input$individual_mode, {
    current_mode("individual")
  })
  
  observeEvent(input$population_mode, {
    current_mode("population")
  })
  
  output$mode_tabs <- renderUI({
    
    if (current_mode() == "individual") {
      
      div(
        class = "top-navigation",
        
        tabsetPanel(
          id = "individual_tabs",
          
          tabPanel(
            "Population Overview",
            value = "overview",
            br(),
            uiOutput("individual_overview")
          ),
          
          tabPanel(
            "Demographics",
            value = "demographics",
            br(),
            uiOutput("demographics_content")
          ),
          
          tabPanel(
            "Sighting Log",
            value = "sightings",
            br(),
            uiOutput("sighting_content")
          ),
          
          tabPanel(
            "Data Management",
            value = "data",
            br(),
            uiOutput("data_management_content")
          ),
          
          tabPanel(
            "Glossary",
            value = "glossary",
            br(),
            uiOutput("glossary_content")
          )
        )
      )
      
    } else {
      
      div(
        class = "top-navigation",
        
        tabsetPanel(
          id = "population_tabs",
          
          tabPanel(
            "Population Viability",
            value = "viability",
            br(),
            uiOutput("viability_content")
          ),
          
          tabPanel(
            "Harvest",
            value = "harvest",
            br(),
            uiOutput("harvest_content")
          ),
          
          tabPanel(
            "Growth",
            value = "growth",
            br(),
            uiOutput("growth_content")
          ),
          
          tabPanel(
            "Glossary",
            value = "population_glossary",
            br(),
            uiOutput("glossary_content")
          )
        )
      )
    }
  })
  
  # ==========================================================
  # 9. SHARED FILTERS
  # ==========================================================
  
  observe({
    
    animals <- animal_data()
    
    if (nrow(animals) == 0) return()
    
    parks <- sort(unique(na.omit(animals$park)))
    species <- sort(unique(na.omit(animals$species)))
    sexes <- sort(unique(na.omit(animals$sex)))
    age_classes <- sort(unique(na.omit(animals$age_class)))
    
    updateSelectInput(
      session, "park_filter",
      choices = c("All Parks", parks),
      selected = if (
        !is.null(input$park_filter) &&
        input$park_filter %in% c("All Parks", parks)
      ) input$park_filter else "All Parks"
    )
    
    updateSelectInput(
      session, "species_filter",
      choices = c("All Species", species),
      selected = if (
        !is.null(input$species_filter) &&
        input$species_filter %in% c("All Species", species)
      ) input$species_filter else "All Species"
    )
    
    updateSelectInput(
      session, "sex_filter",
      choices = c("All", sexes),
      selected = if (
        !is.null(input$sex_filter) &&
        input$sex_filter %in% c("All", sexes)
      ) input$sex_filter else "All"
    )
    
    updateSelectInput(
      session, "age_class_filter",
      choices = c("All", age_classes),
      selected = if (
        !is.null(input$age_class_filter) &&
        input$age_class_filter %in% c("All", age_classes)
      ) input$age_class_filter else "All"
    )
  })
  
  observeEvent(input$reset_filters, {
    
    updateSelectInput(session, "park_filter", selected = "All Parks")
    updateSelectInput(session, "species_filter", selected = "All Species")
    updateSelectInput(session, "sex_filter", selected = "All")
    updateSelectInput(session, "age_class_filter", selected = "All")
  })
  
  # ==========================================================
  # 10. FILTERED DATA
  # ==========================================================
  
  filtered_animals <- reactive({
    
    data <- animal_data()
    
    if (nrow(data) == 0) return(data)
    
    if (!is.null(input$park_filter) &&
        input$park_filter != "All Parks") {
      data <- data |> filter(park == input$park_filter)
    }
    
    if (!is.null(input$species_filter) &&
        input$species_filter != "All Species") {
      data <- data |> filter(species == input$species_filter)
    }
    
    if (!is.null(input$sex_filter) &&
        input$sex_filter != "All") {
      data <- data |> filter(sex == input$sex_filter)
    }
    
    if (!is.null(input$age_class_filter) &&
        input$age_class_filter != "All") {
      data <- data |> filter(age_class == input$age_class_filter)
    }
    
    data
  })
  
  filtered_events <- reactive({
    
    data <- event_data()
    
    if (nrow(data) == 0) return(data)
    
    if (!is.null(input$park_filter) &&
        input$park_filter != "All Parks") {
      data <- data |> filter(park == input$park_filter)
    }
    
    if (!is.null(input$species_filter) &&
        input$species_filter != "All Species") {
      data <- data |> filter(species == input$species_filter)
    }
    
    data
  })
  
  filtered_sightings <- reactive({
    
    data <- sighting_data()
    
    if (nrow(data) == 0) return(data)
    
    if (!is.null(input$park_filter) &&
        input$park_filter != "All Parks") {
      data <- data |> filter(park == input$park_filter)
    }
    
    if (!is.null(input$species_filter) &&
        input$species_filter != "All Species") {
      data <- data |> filter(species == input$species_filter)
    }
    
    data
  })
  
  filtered_groups <- reactive({
    
    data <- group_data()
    
    if (nrow(data) == 0) return(data)
    
    if (!is.null(input$park_filter) &&
        input$park_filter != "All Parks") {
      data <- data |> filter(park == input$park_filter)
    }
    
    if (!is.null(input$species_filter) &&
        input$species_filter != "All Species") {
      data <- data |> filter(species == input$species_filter)
    }
    
    data
  })
  
  # ==========================================================
  # 11. DATA STATUS
  # ==========================================================
  
  output$data_status <- renderText({
    
    if (nrow(animal_data()) == 0) {
      return("No workbook uploaded")
    }
    
    paste(
      "Animals:", nrow(animal_data()),
      "\nEvents:", nrow(event_data()),
      "\nSightings:", nrow(sighting_data()),
      "\nGroups:", nrow(group_data())
    )
  })
  
  # ==========================================================
  # 12. POPULATION OVERVIEW
  # ==========================================================
  
  output$individual_overview <- renderUI({
    
    data <- filtered_animals()
    
    if (nrow(data) == 0) {
      
      return(
        div(
          class = "content-card",
          h4("Population Overview", class = "section-title"),
          p("Upload an animal registry workbook to view population information.")
        )
      )
    }
    
    total_animals <- nrow(data)
    
    male_count <- sum(
      tolower(data$sex) %in% c("male", "m"),
      na.rm = TRUE
    )
    
    female_count <- sum(
      tolower(data$sex) %in% c("female", "f"),
      na.rm = TRUE
    )
    
    species_count <- length(unique(na.omit(data$species)))
    
    tagList(
      
      fluidRow(
        column(
          3,
          div(
            class = "metric-card",
            div(class = "metric-label", "Registered Animals"),
            div(class = "metric-value", total_animals)
          )
        ),
        
        column(
          3,
          div(
            class = "metric-card",
            div(class = "metric-label", "Male Animals"),
            div(class = "metric-value", male_count)
          )
        ),
        
        column(
          3,
          div(
            class = "metric-card",
            div(class = "metric-label", "Female Animals"),
            div(class = "metric-value", female_count)
          )
        ),
        
        column(
          3,
          div(
            class = "metric-card",
            div(class = "metric-label", "Species"),
            div(class = "metric-value", species_count)
          )
        )
      ),
      
      div(
        class = "content-card",
        h4("Population Structure", class = "section-title"),
        plotOutput("overview_sex_plot", height = "300px")
      ),
      
      div(
        class = "content-card",
        h4("Population by Species", class = "section-title"),
        plotOutput("overview_species_plot", height = "300px")
      ),
      
      div(
        class = "content-card",
        h4("Demographic Events", class = "section-title"),
        DTOutput("overview_events_table")
      )
    )
  })
  
  output$overview_sex_plot <- renderPlot({
    
    data <- filtered_animals()
    
    validate(need(nrow(data) > 0, "No animal data available."))
    
    plot_data <- data |>
      mutate(sex = ifelse(is.na(sex) | sex == "", "Unknown", sex)) |>
      count(sex)
    
    ggplot(plot_data, aes(x = sex, y = n, fill = sex)) +
      geom_col() +
      labs(x = "Sex", y = "Number of Animals") +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  output$overview_species_plot <- renderPlot({
    
    data <- filtered_animals()
    
    validate(need(nrow(data) > 0, "No animal data available."))
    
    species_summary <- data |>
      filter(!is.na(species), species != "") |>
      count(species, sort = TRUE)
    
    validate(need(nrow(species_summary) > 0, "No species data available."))
    
    ggplot(
      species_summary,
      aes(x = reorder(species, -n), y = n)
    ) +
      geom_col(fill = "#397D54", width = 0.7) +
      labs(
        x = "Species",
        y = "Number of Animals",
        title = "Animals by Species"
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(
          angle = 45,
          hjust = 1,
          size = 10
        ),
        axis.title = element_text(face = "bold"),
        plot.title = element_text(face = "bold")
      )
  })
  
  output$overview_events_table <- renderDT({
    
    data <- filtered_events()
    
    if (nrow(data) == 0) {
      return(datatable(
        data.frame(Message = "No demographic event records available.")
      ))
    }
    
    datatable(
      data,
      options = list(pageLength = 5, scrollX = TRUE)
    )
  })
  
  # ==========================================================
  # 13. DEMOGRAPHICS
  # ==========================================================
  
  output$demographics_content <- renderUI({
    
    div(
      class = "content-card",
      
      h4("Population Demographics", class = "section-title"),
      
      fluidRow(
        column(
          6,
          h5("Age Distribution"),
          plotOutput("age_distribution", height = "300px")
        ),
        
        column(
          6,
          h5("Age Pyramid"),
          plotOutput("age_pyramid", height = "300px")
        )
      ),
      
      tags$hr(),
      
      fluidRow(
        column(
          6,
          h5("Group Sizes"),
          plotOutput("group_size_plot", height = "300px")
        )
      ),
      
      tags$hr(),
      
      h5("Demographic Event Summary"),
      DTOutput("demographic_events_table")
    )
  })
  
  output$age_distribution <- renderPlot({
    
    data <- filtered_animals() |>
      filter(!is.na(age), is.finite(age))
    
    validate(need(nrow(data) > 0, "No age data available."))
    
    ggplot(data, aes(x = age)) +
      geom_histogram(
        bins = 12,
        fill = "#397D54",
        color = "white"
      ) +
      labs(x = "Age (years)", y = "Number of Animals") +
      theme_minimal()
  })
  
  
  output$age_pyramid <- renderPlot({
    
    data <- filtered_animals() |>
      filter(
        !is.na(age_class),
        !is.na(sex),
        trimws(age_class) != "",
        trimws(sex) != ""
      )
    
    validate(need(
      nrow(data) > 0,
      "Age class and sex data are required."
    ))
    
    # Set the required age-class order
    age_order <- c(
      "Adult",
      "Subadult",
      "Juvenile",
      "Calf"
    )
    
    pyramid <- data |>
      mutate(
        age_class = case_when(
          tolower(trimws(age_class)) == "adult" ~ "Adult",
          tolower(trimws(age_class)) == "subadult" ~ "Subadult",
          tolower(trimws(age_class)) == "juvenile" ~ "Juvenile",
          tolower(trimws(age_class)) == "calf" ~ "Calf",
          TRUE ~ NA_character_
        ),
        sex_group = case_when(
          tolower(trimws(sex)) %in% c("male", "m") ~ "Male",
          tolower(trimws(sex)) %in% c("female", "f") ~ "Female"
         
        )
      ) |>
      filter(!is.na(age_class)) |>
      mutate(
        age_class = factor(age_class, levels = age_order),
        sex_group = factor(
          sex_group,
          levels = c("Male", "Female")
        )
      ) |>
      count(age_class, sex_group) |>
      complete(
        age_class,
        sex_group,
        fill = list(n = 0)
      ) |>
      mutate(
        pyramid_count = ifelse(
          sex_group == "Male",
          -n,
          n
        )
      )
    
    validate(need(
      nrow(pyramid) > 0,
      "No recognised age classes were found."
    ))
    
    ggplot(
      pyramid,
      aes(
        x = age_class,
        y = pyramid_count,
        fill = sex_group
      )
    ) +
      geom_col(position = "identity", width = 0.7) +
      coord_flip() +
      scale_x_discrete(
        limits = rev(age_order),
        drop = FALSE
      ) +
      scale_y_continuous(
        labels = function(x) abs(x)
      ) +
      labs(
        x = "Age Class",
        y = "Number of Animals",
        fill = "Sex"
      ) +
      theme_minimal() +
      theme(
        axis.text = element_text(size = 11),
        axis.title = element_text(face = "bold"),
        legend.position = "bottom"
      )
  })
  
  
  output$group_size_plot <- renderPlot({
    
    data <- filtered_groups() |>
      filter(!is.na(group_size), is.finite(group_size))
    
    validate(need(
      nrow(data) > 0,
      "No group census data available."
    ))
    
    ggplot(data, aes(x = group_size)) +
      geom_histogram(
        bins = 10,
        fill = "#397D54",
        color = "white"
      ) +
      labs(
        x = "Group Size",
        y = "Number of Groups"
      ) +
      theme_minimal()
  })
  
  output$demographic_events_table <- renderDT({
    
    data <- filtered_events()
    
    if (nrow(data) == 0) {
      return(datatable(
        data.frame(Message = "No demographic events available.")
      ))
    }
    
    summary_data <- data |>
      group_by(event_type) |>
      summarise(
        Total = sum(count, na.rm = TRUE),
        Records = n(),
        .groups = "drop"
      )
    
    datatable(summary_data, options = list(pageLength = 8))
  })
  
  # ==========================================================
  # 14. SIGHTING LOG
  # ==========================================================
  
  output$sighting_content <- renderUI({
    
    div(
      class = "content-card",
      
      h4(
        "Wildlife Follow-up and Sighting Log",
        class = "section-title"
      ),
      
      p(
        "Review recorded animal sightings, last-seen information",
        "and follow-up observations."
      ),
      
      DTOutput("sighting_table")
    )
  })
  
  output$sighting_table <- renderDT({
    
    data <- filtered_sightings()
    
    if (nrow(data) == 0) {
      return(datatable(
        data.frame(Message = "No sighting records available.")
      ))
    }
    
    datatable(
      data,
      options = list(pageLength = 10, scrollX = TRUE),
      filter = "top"
    )
  })
  
  # ==========================================================
  # 15. DATA MANAGEMENT
  # ==========================================================
  
  output$data_management_content <- renderUI({
    
    div(
      class = "content-card",
      
      h4("Animal Registry Management", class = "section-title"),
      
      p(
        "Upload an Excel workbook containing the animal registry",
        "and optional demographic worksheets."
      ),
      
      fileInput(
        "upload_file",
        "Upload demographic workbook",
        accept = c(".xlsx", ".xls")
      ),
      
      div(
        class = "content-card",
        h5("Workbook Upload Status"),
        textOutput("upload_status"),
        textOutput("upload_summary"),
        textOutput("data_status")
      ),
      
      tags$hr(),
      
      h5("Add Animal / Record Demographic Event"),
      
      p(
        "Use this form to register an animal and record a birth,",
        "mortality, immigration or emigration event."
      ),
      
      fluidRow(
        column(
          6,
          textInput(
            "animal_id",
            "Animal ID",
            placeholder = "e.g. LION-001"
          )
        ),
        column(
          6,
          selectInput(
            "animal_species",
            "Species",
            choices = c(
              "Lion", "Elephant", "Rhino", "Leopard",
              "Buffalo", "Giraffe", "Zebra", "Wild Dog", "Other"
            )
          )
        )
      ),
      
      fluidRow(
        column(
          6,
          selectInput(
            "animal_sex",
            "Sex",
            choices = c("Unknown", "Male", "Female")
          )
        ),
        column(
          6,
          textInput("animal_park", "Name of Park")
        )
      ),
      
      textInput(
        "animal_location",
        "Location",
        placeholder = "Enter location, area or GPS coordinates"
      ),
      
      selectInput(
        "event_type",
        "Type of Event",
        choices = c(
          "Birth", "Mortality", "Immigration", "Emigration"
        )
      ),
      
      conditionalPanel(
        condition = "input.event_type == 'Birth'",
        dateInput(
          "birth_date",
          "Date of Birth",
          value = Sys.Date()
        )
      ),
      
      conditionalPanel(
        condition = "input.event_type == 'Mortality'",
        dateInput(
          "death_date",
          "Date of Death",
          value = Sys.Date()
        )
      ),
      
      conditionalPanel(
        condition = "input.event_type == 'Immigration'",
        dateInput(
          "arrival_date",
          "Date of Arrival",
          value = Sys.Date()
        ),
        radioButtons(
          "immigration_type",
          "Type of Immigration",
          choices = c("Natural", "Artificial"),
          inline = TRUE
        )
      ),
      
      conditionalPanel(
        condition = "input.event_type == 'Emigration'",
        dateInput(
          "departure_date",
          "Date Animal Left",
          value = Sys.Date()
        ),
        radioButtons(
          "emigration_type",
          "Type of Emigration",
          choices = c("Natural", "Artificial"),
          inline = TRUE
        )
      ),
      
      fluidRow(
        column(
          6,
          dateInput(
            "recorded_date",
            "Date Recorded",
            value = Sys.Date()
          )
        ),
        column(
          6,
          textInput(
            "recorded_time",
            "Time Recorded (24-hour format)",
            value = format(Sys.time(), "%H:%M")
          )
        )
      ),
      
      textAreaInput(
        "event_notes",
        "Additional Notes",
        placeholder = "Enter additional information...",
        rows = 3
      ),
      
      actionButton(
        "save_animal_event",
        "Save Animal / Event",
        icon = icon("save"),
        class = "btn-success"
      ),
      
      br(),
      br(),
      
      tags$hr(),
      
      h5("Animal Registry"),
      
      p(
        class = "help-text",
        "Select rows in the table to delete registry records."
      ),
      
      actionButton(
        "delete_animals",
        "Delete Selected Animals",
        class = "btn-danger btn-sm"
      ),
      
      br(),
      br(),
      
      downloadButton(
        "download_registry",
        "Download Filtered Registry"
      ),
      
      br(),
      br(),
      
      DTOutput("registry_table")
    )
  })
  
  output$animal_entry_status <- renderUI({
    
    message <- entry_message()
    
    if (is.null(message)) return(NULL)
    
    if (entry_success()) {
      div(
        class = "alert alert-success",
        icon("check-circle"),
        message
      )
    } else {
      div(
        class = "alert alert-danger",
        icon("exclamation-circle"),
        message
      )
    }
  })
  
  # ==========================================================
  # 16. SAVE ANIMAL AND DEMOGRAPHIC EVENT
  # ==========================================================
  
  observeEvent(input$save_animal_event, {
    
    entry_message(NULL)
    entry_success(FALSE)
    
    if (is.null(input$animal_id) ||
        trimws(input$animal_id) == "") {
      entry_message("Please enter an Animal ID.")
      return()
    }
    
    if (is.null(input$animal_park) ||
        trimws(input$animal_park) == "") {
      entry_message("Please enter the name of the park.")
      return()
    }
    
    if (is.null(input$animal_location) ||
        trimws(input$animal_location) == "") {
      entry_message("Please enter the animal's location.")
      return()
    }
    
    event_date <- NULL
    event_subtype <- NA_character_
    population_status <- "Active"
    date_of_birth <- as.Date(NA)
    
    if (input$event_type == "Birth") {
      event_date <- input$birth_date
      date_of_birth <- input$birth_date
    } else if (input$event_type == "Mortality") {
      event_date <- input$death_date
      population_status <- "Deceased"
    } else if (input$event_type == "Immigration") {
      event_date <- input$arrival_date
      event_subtype <- input$immigration_type
    } else if (input$event_type == "Emigration") {
      event_date <- input$departure_date
      event_subtype <- input$emigration_type
      population_status <- "Emigrated"
    }
    
    if (is.null(event_date) || is.na(event_date)) {
      entry_message("Please enter the relevant event date.")
      return()
    }
    
    if (is.null(input$recorded_time) ||
        !grepl(
          "^([01][0-9]|2[0-3]):[0-5][0-9]$",
          input$recorded_time
        )) {
      entry_message("Please enter time in HH:MM format, e.g. 14:30.")
      return()
    }
    
    animal_id <- trimws(input$animal_id)
    animals <- animal_data()
    
    if (nrow(animals) == 0) {
      animals <- standardise_animals(data.frame())
    }
    
    existing <- nrow(animals) > 0 &&
      animal_id %in% as.character(animals$animal_id)
    
    animal_record <- data.frame(
      animal_id = animal_id,
      species = input$animal_species,
      sex = input$animal_sex,
      dob = as.Date(date_of_birth),
      age = NA_real_,
      age_class = NA_character_,
      age_category = NA_character_,
      park = input$animal_park,
      population_status = population_status,
      notch = NA_character_,
      location = input$animal_location,
      stringsAsFactors = FALSE
    )
    
    if (!existing) {
      animals <- bind_rows(animals, animal_record)
    } else {
      idx <- which(animals$animal_id == animal_id)
      
      animals$park[idx] <- input$animal_park
      animals$location[idx] <- input$animal_location
      animals$population_status[idx] <- population_status
    }
    
    animal_data(animals)
    
    recorded_at <- as.POSIXct(
      paste(input$recorded_date, input$recorded_time),
      format = "%Y-%m-%d %H:%M",
      tz = "Africa/Johannesburg"
    )
    
    event_record <- data.frame(
      event_id = paste0(
        "EVT-", format(Sys.time(), "%Y%m%d%H%M%S"),
        "-", animal_id
      ),
      event_type = tolower(input$event_type),
      date = as.Date(event_date),
      recorded_at = recorded_at,
      animal_id = animal_id,
      species = input$animal_species,
      park = input$animal_park,
      location = input$animal_location,
      count = 1,
      immigration_type = if (
        input$event_type %in% c("Immigration", "Emigration")
      ) event_subtype else NA_character_,
      cause = if (input$event_type == "Mortality") {
        input$event_notes
      } else {
        NA_character_
      },
      notes = input$event_notes,
      stringsAsFactors = FALSE
    )
    
    events <- event_data()
    
    event_data(bind_rows(events, event_record))
    
    entry_success(TRUE)
    
    entry_message(paste(
      input$event_type,
      "record for animal",
      animal_id,
      "was successfully saved."
    ))
    
    showNotification(
      "Animal and demographic event saved successfully.",
      type = "message"
    )
  })
  
  # ==========================================================
  # 17. ADD ANIMAL TO REGISTRY
  # ==========================================================
  
  observeEvent(input$add_animal, {
    
    req(input$new_animal_id)
    
    if (trimws(input$new_animal_id) == "") {
      showNotification(
        "Please enter an Animal ID.",
        type = "error"
      )
      return()
    }
    
    data <- animal_data()
    
    if (nrow(data) > 0 &&
        input$new_animal_id %in% data$animal_id) {
      
      showNotification(
        "That Animal ID already exists.",
        type = "error"
      )
      return()
    }
    
    dob <- safe_date(input$new_dob)
    
    age <- if (!is.na(dob)) {
      as.numeric(Sys.Date() - dob) / 365.25
    } else {
      NA_real_
    }
    
    new_record <- data.frame(
      animal_id = input$new_animal_id,
      species = input$new_species,
      sex = input$new_sex,
      dob = dob,
      age = age,
      age_class = input$new_age_class,
      age_category = NA_character_,
      park = input$new_park,
      population_status = "Active",
      notch = input$new_notch,
      location = NA_character_,
      stringsAsFactors = FALSE
    )
    
    animal_data(bind_rows(data, new_record))
    
    entry_success(TRUE)
    entry_message("Animal successfully added to the registry.")
    
    showNotification(
      "Animal added to the registry.",
      type = "message"
    )
    
    updateTextInput(session, "new_animal_id", value = "")
  })
  
  # ==========================================================
  # 18. DELETE ANIMALS
  # ==========================================================
  
  output$registry_table <- renderDT({
    
    datatable(
      filtered_animals(),
      selection = "multiple",
      options = list(pageLength = 10, scrollX = TRUE),
      filter = "top"
    )
  })
  
  observeEvent(input$delete_animals, {
    
    selected <- input$registry_table_rows_selected
    displayed <- filtered_animals()
    
    if (length(selected) == 0) {
      showNotification(
        "Select at least one animal to delete.",
        type = "warning"
      )
      return()
    }
    
    selected_ids <- displayed$animal_id[selected]
    
    updated <- animal_data() |>
      filter(!animal_id %in% selected_ids)
    
    animal_data(updated)
    
    showNotification(
      paste(length(selected_ids), "animal record(s) deleted."),
      type = "message"
    )
  })
  
  output$download_registry <- downloadHandler(
    
    filename = function() {
      paste0("Wildlife_Animal_Registry_", Sys.Date(), ".csv")
    },
    
    content = function(file) {
      write.csv(filtered_animals(), file, row.names = FALSE)
    }
  )
  
  # ==========================================================
  # 19. POPULATION VIABILITY
  # ==========================================================
  
  output$viability_content <- renderUI({
    
    div(
      class = "content-card",
      
      h4("Population Viability Analysis", class = "section-title"),
      
      p(
        "This section provides a simplified deterministic population",
        "projection using the recorded demographic events."
      ),
      
      sliderInput(
        "projection_years",
        "Projection Period (Years)",
        min = 1,
        max = 30,
        value = 10
      ),
      
      plotOutput("viability_plot", height = "350px"),
      
      DTOutput("viability_table"),
      
      br(),
      
      p(
        class = "help-text",
        "This is a simplified trend projection, not a formal stochastic PVA."
      )
    )
  })
  
  population_projection <- reactive({
    
    animals <- filtered_animals()
    events <- filtered_events()
    
    if (nrow(animals) == 0) return(data.frame())
    
    current_population <- nrow(animals)
    
    annual_net_change <- 0
    
    if (nrow(events) > 0) {
      
      events <- events |>
        mutate(
          event_type = tolower(event_type),
          immigration_type = tolower(immigration_type),
          direction = case_when(
            str_detect(event_type, "birth|recruit") ~ 1,
            str_detect(event_type, "immigration") ~ 1,
            str_detect(event_type, "mortality|death") ~ -1,
            str_detect(event_type, "emigration") ~ -1,
            str_detect(event_type, "harvest") ~ -1,
            TRUE ~ 0
          )
        )
      
      total_change <- sum(
        events$count * events$direction,
        na.rm = TRUE
      )
      
      dated_events <- events |> filter(!is.na(date))
      
      years_observed <- if (nrow(dated_events) > 0) {
        max(1, length(unique(year(dated_events$date))))
      } else {
        1
      }
      
      annual_net_change <- total_change / years_observed
    }
    
    projection_period <- input$projection_years
    
    if (is.null(projection_period)) {
      projection_period <- 10
    }
    
    years <- 0:projection_period
    
    projected <- current_population +
      annual_net_change * years
    
    projected[projected < 0] <- 0
    
    data.frame(
      Year = years,
      Projected_Population = round(projected)
    )
  })
  
  output$viability_plot <- renderPlot({
    
    data <- population_projection()
    
    validate(need(
      nrow(data) > 0,
      "Upload animal registry data first."
    ))
    
    ggplot(
      data,
      aes(x = Year, y = Projected_Population)
    ) +
      geom_line(
        color = "#397D54",
        linewidth = 1.2
      ) +
      geom_point(
        color = "#397D54",
        size = 2
      ) +
      labs(
        x = "Years from Present",
        y = "Projected Population"
      ) +
      theme_minimal()
  })
  
  output$viability_table <- renderDT({
    
    data <- population_projection()
    
    datatable(
      data,
      options = list(pageLength = 10)
    )
  })
  
  # ==========================================================
  # 20. HARVEST ANALYSIS
  # ==========================================================
  
  output$harvest_content <- renderUI({
    
    div(
      class = "content-card",
      
      h4("Population Harvest Analysis", class = "section-title"),
      
      p(
        "Review recorded harvest events and compare them with",
        "the registered population size."
      ),
      
      fluidRow(
        column(
          4,
          div(
            class = "metric-card",
            div(class = "metric-label", "Registered Population"),
            div(
              class = "metric-value",
              textOutput("harvest_population", inline = TRUE)
            )
          )
        ),
        
        column(
          4,
          div(
            class = "metric-card",
            div(class = "metric-label", "Recorded Harvest"),
            div(
              class = "metric-value",
              textOutput("harvest_total", inline = TRUE)
            )
          )
        ),
        
        column(
          4,
          div(
            class = "metric-card",
            div(class = "metric-label", "Harvest as % of Population"),
            div(
              class = "metric-value",
              textOutput("harvest_rate", inline = TRUE)
            )
          )
        )
      ),
      
      plotOutput("harvest_plot", height = "300px"),
      
      DTOutput("harvest_table"),
      
      br(),
      
      p(
        class = "help-text",
        "This percentage is descriptive only. It is not a sustainable",
        "harvest quota or management recommendation."
      )
    )
  })
  
  harvest_events <- reactive({
    
    filtered_events() |>
      filter(str_detect(tolower(event_type), "harvest"))
  })
  
  output$harvest_population <- renderText({
    nrow(filtered_animals())
  })
  
  output$harvest_total <- renderText({
    
    data <- harvest_events()
    
    if (nrow(data) == 0) return(0)
    
    sum(data$count, na.rm = TRUE)
  })
  
  output$harvest_rate <- renderText({
    
    population <- nrow(filtered_animals())
    harvest <- sum(harvest_events()$count, na.rm = TRUE)
    
    if (population == 0) return("N/A")
    
    paste0(round((harvest / population) * 100, 2), "%")
  })
  
  output$harvest_plot <- renderPlot({
    
    data <- harvest_events() |>
      filter(!is.na(date))
    
    validate(need(
      nrow(data) > 0,
      "No dated harvest records available."
    ))
    
    annual <- data |>
      mutate(year = lubridate::year(date)) |>
      group_by(year) |>
      summarise(
        harvested = sum(count, na.rm = TRUE),
        .groups = "drop"
      )
    
    ggplot(annual, aes(x = year, y = harvested)) +
      geom_col(fill = "#397D54") +
      labs(
        x = "Year",
        y = "Number Harvested"
      ) +
      theme_minimal()
  })
  
  output$harvest_table <- renderDT({
    
    data <- harvest_events()
    
    if (nrow(data) == 0) {
      return(datatable(
        data.frame(Message = "No harvest records available.")
      ))
    }
    
    datatable(
      data,
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
  
  # ==========================================================
  # 21. POPULATION GROWTH
  # ==========================================================
  
  output$growth_content <- renderUI({
    
    div(
      class = "content-card",
      
      h4("Population Growth Analysis", class = "section-title"),
      
      p(
        "Explore recruitment, mortality, immigration and emigration",
        "to understand recorded population change."
      ),
      
      plotOutput("growth_plot", height = "350px"),
      
      DTOutput("growth_table"),
      
      br(),
      
      h5("Population Change Components"),
      
      DTOutput("growth_components")
    )
  })
  
  growth_summary <- reactive({
    
    events <- filtered_events()
    
    if (nrow(events) == 0) return(data.frame())
    
    events |>
      mutate(
        event_type = tolower(event_type),
        immigration_type = tolower(immigration_type),
        
        category = case_when(
          str_detect(event_type, "birth|recruit") ~ "Recruitment",
          
          str_detect(event_type, "immigration") &
            str_detect(immigration_type, "natural") ~
            "Natural Immigration",
          
          str_detect(event_type, "immigration") &
            str_detect(immigration_type, "artificial") ~
            "Artificial Immigration",
          
          str_detect(event_type, "immigration") ~
            "Immigration",
          
          str_detect(event_type, "mortality|death") ~
            "Mortality",
          
          str_detect(event_type, "emigration") ~
            "Emigration",
          
          str_detect(event_type, "harvest") ~
            "Harvest",
          
          TRUE ~ "Other"
        ),
        
        direction = case_when(
          category %in% c(
            "Recruitment",
            "Natural Immigration",
            "Artificial Immigration",
            "Immigration"
          ) ~ 1,
          
          category %in% c(
            "Mortality",
            "Emigration",
            "Harvest"
          ) ~ -1,
          
          TRUE ~ 0
        )
      ) |>
      group_by(category) |>
      summarise(
        Total = sum(count, na.rm = TRUE),
        Net_Contribution = sum(count * direction, na.rm = TRUE),
        .groups = "drop"
      )
  })
  
  output$growth_plot <- renderPlot({
    
    data <- growth_summary()
    
    validate(need(
      nrow(data) > 0,
      "No demographic event records available."
    ))
    
    ggplot(
      data,
      aes(
        x = reorder(category, Total),
        y = Total
      )
    ) +
      geom_col(fill = "#397D54") +
      coord_flip() +
      labs(
        x = "Demographic Component",
        y = "Recorded Number of Events"
      ) +
      theme_minimal()
  })
  
  output$growth_table <- renderDT({
    
    data <- growth_summary()
    
    if (nrow(data) == 0) {
      return(datatable(
        data.frame(Message = "No demographic events available.")
      ))
    }
    
    datatable(
      data,
      options = list(pageLength = 10)
    )
  })
  
  output$growth_components <- renderDT({
    
    data <- growth_summary()
    
    if (nrow(data) == 0) {
      return(datatable(
        data.frame(Message = "No demographic events available.")
      ))
    }
    
    datatable(
      data |>
        select(category, Total, Net_Contribution),
      colnames = c(
        "Demographic Component",
        "Recorded Total",
        "Net Population Contribution"
      ),
      options = list(dom = "t")
    )
  })
  
  # ==========================================================
  # 22. GLOSSARY
  # ==========================================================
  
  output$glossary_content <- renderUI({
    
    div(
      class = "content-card",
      
      h4("Wildlife Demographic Glossary", class = "section-title"),
      
      DTOutput("glossary_table")
    )
  })
  
  output$glossary_table <- renderDT({
    
    glossary <- data.frame(
      
      Term = c(
        "Population",
        "Recruitment",
        "Mortality",
        "Natural Immigration",
        "Artificial Immigration",
        "Emigration",
        "Population Growth",
        "Population Viability",
        "Harvest",
        "Age Structure",
        "Group Size",
        "Density Dependence"
      ),
      
      Definition = c(
        "The number of individuals of a species in a defined area.",
        "The addition of new individuals through births or recruitment.",
        "The number of individuals that die within the population.",
        "Individuals entering a population through natural movement.",
        "Individuals introduced into a population through management or translocation.",
        "Individuals leaving a population.",
        "The change in population size over a defined period.",
        "The likelihood that a population can persist over time.",
        "The removal of animals through an authorised management process.",
        "The distribution of individuals among different age classes.",
        "The number of individuals recorded within a social or ecological group.",
        "Population processes that change as population density changes."
      ),
      
      stringsAsFactors = FALSE
    )
    
    datatable(
      glossary,
      options = list(
        pageLength = 12,
        searching = TRUE,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
}
