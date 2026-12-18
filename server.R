
# =========================================================
# WILDLIFE POPULATION MANAGEMENT SYSTEM
# SERVER
# =========================================================

library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
library(lubridate)
library(stringr)


# =========================================================
# 1. HELPER FUNCTIONS
# =========================================================

clean_column_names <- function(x) {
  
  x <- tolower(x)
  
  x <- gsub("[^a-z0-9]+", "_", x)
  
  x <- gsub("^_|_$", "", x)
  
  x
}


get_column <- function(data, possible_names, default = NA) {
  
  existing <- names(data)
  
  possible_names <- clean_column_names(possible_names)
  
  selected <- intersect(possible_names, existing)
  
  if (length(selected) == 0) {
    return(rep(default, nrow(data)))
  }
  
  data[[selected[1]]]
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
  
  x <- as.character(x)
  
  result <- suppressWarnings(
    as.Date(
      lubridate::parse_date_time(
        x,
        orders = c(
          "ymd",
          "dmy",
          "mdy",
          "Ymd",
          "dmY",
          "mdY"
        )
      )
    )
  )
  
  result
}


clean_text <- function(x) {
  
  x <- as.character(x)
  
  x <- trimws(x)
  
  x[x == ""] <- NA
  
  x
}


empty_table <- function(columns) {
  
  result <- as.data.frame(
    setNames(
      replicate(
        length(columns),
        character(0),
        simplify = FALSE
      ),
      columns
    )
  )
  
  result
}


# =========================================================
# 2. ANIMAL REGISTER PROCESSING
# =========================================================

process_animal_sheet <- function(data, sheet_name) {
  
  names(data) <- clean_column_names(names(data))
  
  animal_id <- get_column(
    data,
    c(
      "id_name",
      "animal_id",
      "id",
      "name",
      "animal_number",
      "tag_number"
    )
  )
  
  species <- get_column(
    data,
    c(
      "species",
      "animal_species"
    ),
    default = sheet_name
  )
  
  sex <- get_column(
    data,
    c(
      "sex",
      "gender"
    ),
    default = "Unknown"
  )
  
  dob <- safe_date(
    get_column(
      data,
      c(
        "date_of_birth",
        "dob",
        "birth_date"
      )
    )
  )
  
  age <- suppressWarnings(
    as.numeric(
      get_column(
        data,
        c(
          "age_years",
          "age",
          "age_in_years"
        )
      )
    )
  )
  
  age_class <- get_column(
    data,
    c(
      "age_class",
      "age_group"
    ),
    default = "Unknown"
  )
  
  age_category <- get_column(
    data,
    c(
      "age_category",
      "category"
    ),
    default = "Unknown"
  )
  
  notch <- get_column(
    data,
    c(
      "notch",
      "notch_status"
    ),
    default = "Not Recorded"
  )
  
  management_area <- get_column(
    data,
    c(
      "management_area",
      "reserve",
      "park",
      "area"
    ),
    default = "Not Specified"
  )
  
  population_status <- get_column(
    data,
    c(
      "population_status",
      "status"
    ),
    default = "Active"
  )
  
  animals <- data.frame(
    
    Animal_ID = clean_text(animal_id),
    
    Species = clean_text(species),
    
    Sex = clean_text(sex),
    
    DOB = dob,
    
    Age = age,
    
    Age_Class = clean_text(age_class),
    
    Age_Category = clean_text(age_category),
    
    Notch = clean_text(notch),
    
    Management_Area = clean_text(management_area),
    
    Population_Status = clean_text(population_status),
    
    Source_Sheet = sheet_name,
    
    stringsAsFactors = FALSE
  )
  
  # Remove rows without animal identification
  
  animals <- animals %>%
    filter(
      !is.na(Animal_ID),
      !is.na(Species)
    )
  
  # Standardise sex
  
  animals$Sex <- case_when(
    
    tolower(animals$Sex) %in%
      c("m", "male") ~ "Male",
    
    tolower(animals$Sex) %in%
      c("f", "female") ~ "Female",
    
    TRUE ~ "Unknown"
  )
  
  # Calculate age when missing
  
  missing_age <- is.na(animals$Age) &
    !is.na(animals$DOB)
  
  animals$Age[missing_age] <- as.numeric(
    difftime(
      Sys.Date(),
      animals$DOB[missing_age],
      units = "days"
    )
  ) / 365.25
  
  # Standardise age classes when not supplied
  
  missing_class <- is.na(animals$Age_Class) |
    animals$Age_Class == "Unknown"
  
  animals$Age_Class[missing_class & !is.na(animals$Age)] <-
    ifelse(
      animals$Age[missing_class & !is.na(animals$Age)] < 1,
      "Calf",
      ifelse(
        animals$Age[missing_class & !is.na(animals$Age)] < 4,
        "Juvenile",
        ifelse(
          animals$Age[missing_class & !is.na(animals$Age)] < 7,
          "Subadult",
          "Adult"
        )
      )
    )
  
  animals$Age_Class[
    is.na(animals$Age_Class)
  ] <- "Unknown"
  
  animals$Age_Category[
    is.na(animals$Age_Category)
  ] <- "Unknown"
  
  animals$Notch[
    is.na(animals$Notch)
  ] <- "Not Recorded"
  
  animals$Population_Status[
    is.na(animals$Population_Status)
  ] <- "Active"
  
  animals$Management_Area[
    is.na(animals$Management_Area)
  ] <- "Not Specified"
  
  animals
}


# =========================================================
# 3. EVENT SHEET PROCESSING
# =========================================================

process_recruitment <- function(data) {
  
  if (is.null(data)) {
    return(data.frame())
  }
  
  names(data) <- clean_column_names(names(data))
  
  result <- data.frame(
    
    Event_ID = clean_text(
      get_column(data, c("event_id"))
    ),
    
    Animal_ID = clean_text(
      get_column(data, c("animal_id", "id_name", "id"))
    ),
    
    Species = clean_text(
      get_column(data, c("species"))
    ),
    
    Event_Date = safe_date(
      get_column(data, c("event_date", "date"))
    ),
    
    Recruitment_Type = clean_text(
      get_column(data, c("recruitment_type", "type"))
    ),
    
    Management_Area = clean_text(
      get_column(data, c("management_area", "area"))
    ),
    
    Mother_ID = clean_text(
      get_column(data, c("mother_id", "dam_id"))
    ),
    
    Sex = clean_text(
      get_column(data, c("sex"))
    ),
    
    Status = clean_text(
      get_column(data, c("status", "confirmation_status"))
    ),
    
    Notes = clean_text(
      get_column(data, c("notes", "remarks"))
    ),
    
    stringsAsFactors = FALSE
  )
  
  result
}


process_mortality <- function(data) {
  
  if (is.null(data)) {
    return(data.frame())
  }
  
  names(data) <- clean_column_names(names(data))
  
  data.frame(
    
    Event_ID = clean_text(
      get_column(data, c("event_id"))
    ),
    
    Animal_ID = clean_text(
      get_column(data, c("animal_id", "id_name", "id"))
    ),
    
    Species = clean_text(
      get_column(data, c("species"))
    ),
    
    Date_of_Death = safe_date(
      get_column(data, c("date_of_death", "date"))
    ),
    
    Age_Class = clean_text(
      get_column(data, c("age_class_at_death", "age_class"))
    ),
    
    Sex = clean_text(
      get_column(data, c("sex"))
    ),
    
    Cause_of_Death = clean_text(
      get_column(data, c("cause_of_death", "cause"))
    ),
    
    Confirmation_Status = clean_text(
      get_column(data, c("confirmation_status", "status"))
    ),
    
    Management_Area = clean_text(
      get_column(data, c("management_area", "area"))
    ),
    
    Notes = clean_text(
      get_column(data, c("notes", "remarks"))
    ),
    
    stringsAsFactors = FALSE
  )
}


process_immigration <- function(data) {
  
  if (is.null(data)) {
    return(data.frame())
  }
  
  names(data) <- clean_column_names(names(data))
  
  data.frame(
    
    Event_ID = clean_text(
      get_column(data, c("event_id"))
    ),
    
    Animal_ID = clean_text(
      get_column(data, c("animal_id", "id_name", "id"))
    ),
    
    Species = clean_text(
      get_column(data, c("species"))
    ),
    
    Arrival_Date = safe_date(
      get_column(data, c("arrival_date", "date"))
    ),
    
    Immigration_Type = clean_text(
      get_column(data, c("immigration_type", "type"))
    ),
    
    Origin_Area = clean_text(
      get_column(data, c("origin_area", "origin"))
    ),
    
    Destination_Area = clean_text(
      get_column(data, c("destination_area", "destination"))
    ),
    
    Sex = clean_text(
      get_column(data, c("sex"))
    ),
    
    Age_Class = clean_text(
      get_column(data, c("age_class"))
    ),
    
    Movement_Reason = clean_text(
      get_column(data, c("movement_reason", "reason"))
    ),
    
    Confirmation_Status = clean_text(
      get_column(data, c("confirmation_status", "status"))
    ),
    
    Notes = clean_text(
      get_column(data, c("notes", "remarks"))
    ),
    
    stringsAsFactors = FALSE
  )
}


process_emigration <- function(data) {
  
  if (is.null(data)) {
    return(data.frame())
  }
  
  names(data) <- clean_column_names(names(data))
  
  data.frame(
    
    Event_ID = clean_text(
      get_column(data, c("event_id"))
    ),
    
    Animal_ID = clean_text(
      get_column(data, c("animal_id", "id_name", "id"))
    ),
    
    Species = clean_text(
      get_column(data, c("species"))
    ),
    
    Departure_Date = safe_date(
      get_column(data, c("departure_date", "date"))
    ),
    
    Emigration_Type = clean_text(
      get_column(data, c("emigration_type", "type"))
    ),
    
    Origin_Area = clean_text(
      get_column(data, c("origin_area", "origin"))
    ),
    
    Destination_Area = clean_text(
      get_column(data, c("destination_area", "destination"))
    ),
    
    Sex = clean_text(
      get_column(data, c("sex"))
    ),
    
    Age_Class = clean_text(
      get_column(data, c("age_class"))
    ),
    
    Movement_Reason = clean_text(
      get_column(data, c("movement_reason", "reason"))
    ),
    
    Confirmation_Status = clean_text(
      get_column(data, c("confirmation_status", "status"))
    ),
    
    Notes = clean_text(
      get_column(data, c("notes", "remarks"))
    ),
    
    stringsAsFactors = FALSE
  )
}


process_census <- function(data) {
  
  if (is.null(data)) {
    return(data.frame())
  }
  
  names(data) <- clean_column_names(names(data))
  
  data.frame(
    
    Census_ID = clean_text(
      get_column(data, c("census_id"))
    ),
    
    Species = clean_text(
      get_column(data, c("species"))
    ),
    
    Census_Date = safe_date(
      get_column(data, c("census_date", "date"))
    ),
    
    Management_Area = clean_text(
      get_column(data, c("management_area", "area"))
    ),
    
    Population_Count = suppressWarnings(
      as.numeric(
        get_column(data, c("population_count", "count"))
      )
    ),
    
    Survey_Method = clean_text(
      get_column(data, c("survey_method", "method"))
    ),
    
    Data_Status = clean_text(
      get_column(data, c("data_status", "status"))
    ),
    
    Notes = clean_text(
      get_column(data, c("notes", "remarks"))
    ),
    
    stringsAsFactors = FALSE
  )
}


# =========================================================
# 4. COMPLETE WORKBOOK PROCESSING
# =========================================================

process_workbook <- function(file) {
  
  sheets <- readxl::excel_sheets(file)
  
  sheet_names <- tolower(trimws(sheets))
  
  event_sheet_names <- c(
    "instructions",
    "recruitment",
    "mortality",
    "immigration",
    "emigration",
    "population census"
  )
  
  animal_sheet_names <- sheets[
    !(sheet_names %in% event_sheet_names)
  ]
  
  animal_list <- lapply(
    animal_sheet_names,
    function(sheet) {
      
      raw <- readxl::read_excel(
        file,
        sheet = sheet
      )
      
      process_animal_sheet(raw, sheet)
    }
  )
  
  animal_data <- bind_rows(animal_list)
  
  # Keep one register row per animal ID.
  # If an animal appears in more than one register sheet,
  # the first occurrence is retained.
  
  animal_data <- animal_data %>%
    distinct(Animal_ID, .keep_all = TRUE)
  
  get_sheet <- function(sheet_name) {
    
    matched <- which(
      tolower(trimws(sheets)) == tolower(sheet_name)
    )
    
    if (length(matched) == 0) {
      return(NULL)
    }
    
    readxl::read_excel(
      file,
      sheet = sheets[matched[1]]
    )
  }
  
  recruitment_data <- process_recruitment(
    get_sheet("Recruitment")
  )
  
  mortality_data <- process_mortality(
    get_sheet("Mortality")
  )
  
  immigration_data <- process_immigration(
    get_sheet("Immigration")
  )
  
  emigration_data <- process_emigration(
    get_sheet("Emigration")
  )
  
  census_data <- process_census(
    get_sheet("Population Census")
  )
  
  list(
    
    animals = animal_data,
    
    recruitment = recruitment_data,
    
    mortality = mortality_data,
    
    immigration = immigration_data,
    
    emigration = emigration_data,
    
    census = census_data,
    
    sheets = sheets,
    
    animal_sheets = animal_sheet_names
  )
}


# =========================================================
# 5. POPULATION PROJECTION FUNCTION
# =========================================================

project_population <- function(
    initial_population,
    years,
    survival,
    fecundity,
    immigration,
    emigration,
    harvest = 0,
    female_proportion = 0.5) {
  
  population <- max(0, initial_population)
  
  results <- data.frame(
    Year = 0,
    Population = population,
    Births = 0,
    Deaths = 0,
    Immigration = 0,
    Emigration = 0,
    Harvest = 0
  )
  
  for (year in seq_len(years)) {
    
    births <- population *
      female_proportion *
      fecundity
    
    deaths <- population *
      (1 - survival)
    
    new_population <- population +
      births -
      deaths +
      immigration -
      emigration -
      harvest
    
    new_population <- max(0, new_population)
    
    results <- rbind(
      results,
      data.frame(
        Year = year,
        Population = new_population,
        Births = births,
        Deaths = deaths,
        Immigration = immigration,
        Emigration = emigration,
        Harvest = harvest
      )
    )
    
    population <- new_population
  }
  
  results
}


# =========================================================
# 6. SHINY SERVER
# =========================================================

server <- function(input, output, session) {
  
  # -------------------------------------------------------
  # Workbook upload
  # -------------------------------------------------------
  
  workbook_data <- reactive({
    
    req(input$population_file)
    
    validate(
      need(
        file.exists(input$population_file$datapath),
        "The uploaded workbook could not be found."
      )
    )
    
    tryCatch(
      
      process_workbook(
        input$population_file$datapath
      ),
      
      error = function(e) {
        
        showNotification(
          paste(
            "Workbook error:",
            e$message
          ),
          type = "error",
          duration = NULL
        )
        
        NULL
      }
    )
  })
  
  
  output$upload_status <- renderUI({
    
    req(input$population_file)
    
    data <- workbook_data()
    
    if (is.null(data)) {
      
      return(
        tags$p(
          "Workbook could not be processed.",
          style = "color: #ff7777; padding: 10px;"
        )
      )
    }
    
    tags$p(
      paste(
        "Workbook loaded:",
        nrow(data$animals),
        "animal records"
      ),
      style = "color: #a8e6a1; padding: 10px;"
    )
  })
  
  
  # -------------------------------------------------------
  # Species filter
  # -------------------------------------------------------
  
  observeEvent(workbook_data(), {
    
    data <- workbook_data()
    
    req(data)
    
    species <- sort(
      unique(
        na.omit(data$animals$Species)
      )
    )
    
    updateSelectInput(
      session,
      "species_filter",
      choices = c("All Species", species),
      selected = "All Species"
    )
    
  })
  
  
  # -------------------------------------------------------
  # Filtered animal records
  # -------------------------------------------------------
  
  filtered_animals <- reactive({
    
    req(workbook_data())
    
    data <- workbook_data()$animals
    
    if (!is.null(input$species_filter) &&
        input$species_filter != "All Species") {
      
      data <- data %>%
        filter(
          Species == input$species_filter
        )
    }
    
    if (!is.null(input$sex_filter) &&
        input$sex_filter != "All") {
      
      data <- data %>%
        filter(
          Sex == input$sex_filter
        )
    }
    
    if (!is.null(input$age_filter) &&
        input$age_filter != "All") {
      
      data <- data %>%
        filter(
          Age_Class == input$age_filter
        )
    }
    
    data
  })
  
  
  # -------------------------------------------------------
  # Filtered event records
  # -------------------------------------------------------
  
  filter_species <- function(data) {
    
    if (is.null(data) || nrow(data) == 0) {
      return(data)
    }
    
    if (!is.null(input$species_filter) &&
        input$species_filter != "All Species" &&
        "Species" %in% names(data)) {
      
      data <- data %>%
        filter(
          Species == input$species_filter
        )
    }
    
    data
  }
  
  
  recruitment_data <- reactive({
    req(workbook_data())
    filter_species(workbook_data()$recruitment)
  })
  
  mortality_data <- reactive({
    req(workbook_data())
    filter_species(workbook_data()$mortality)
  })
  
  immigration_data <- reactive({
    req(workbook_data())
    filter_species(workbook_data()$immigration)
  })
  
  emigration_data <- reactive({
    req(workbook_data())
    filter_species(workbook_data()$emigration)
  })
  
  census_data <- reactive({
    req(workbook_data())
    filter_species(workbook_data()$census)
  })
  
  
  # -------------------------------------------------------
  # Current population
  # -------------------------------------------------------
  
  active_animals <- reactive({
    
    data <- filtered_animals()
    
    data %>%
      filter(
        tolower(Population_Status) %in%
          c("active", "alive", "present")
      )
  })
  
  
  # =======================================================
  # 7. POPULATION OVERVIEW
  # =======================================================
  
  output$total_population <- renderValueBox({
    
    valueBox(
      value = nrow(active_animals()),
      subtitle = "Total Active Population",
      icon = icon("paw"),
      color = "green"
    )
  })
  
  
  output$male_population <- renderValueBox({
    
    valueBox(
      value = sum(
        active_animals()$Sex == "Male",
        na.rm = TRUE
      ),
      subtitle = "Male Animals",
      icon = icon("mars"),
      color = "blue"
    )
  })
  
  
  output$female_population <- renderValueBox({
    
    valueBox(
      value = sum(
        active_animals()$Sex == "Female",
        na.rm = TRUE
      ),
      subtitle = "Female Animals",
      icon = icon("venus"),
      color = "purple"
    )
  })
  
  
  output$species_count <- renderValueBox({
    
    valueBox(
      value = n_distinct(active_animals()$Species),
      subtitle = "Species Represented",
      icon = icon("leaf"),
      color = "olive"
    )
  })
  
  
  output$species_plot <- renderPlot({
    
    data <- active_animals()
    
    validate(
      need(nrow(data) > 0, "No animal records available.")
    )
    
    ggplot(
      data,
      aes(
        x = Species,
        fill = Species
      )
    ) +
      geom_bar() +
      labs(
        x = NULL,
        y = "Number of Animals"
      ) +
      theme_minimal() +
      theme(
        legend.position = "none",
        axis.text.x = element_text(
          angle = 30,
          hjust = 1
        )
      )
  })
  
  
  output$sex_plot <- renderPlot({
    
    data <- active_animals()
    
    validate(
      need(nrow(data) > 0, "No animal records available.")
    )
    
    ggplot(
      data,
      aes(
        x = Sex,
        fill = Sex
      )
    ) +
      geom_bar() +
      labs(
        x = NULL,
        y = "Number of Animals"
      ) +
      theme_minimal()
  })
  
  
  output$age_class_plot <- renderPlot({
    
    data <- active_animals()
    
    validate(
      need(nrow(data) > 0, "No animal records available.")
    )
    
    ggplot(
      data,
      aes(
        x = Age_Class,
        fill = Age_Class
      )
    ) +
      geom_bar() +
      labs(
        x = NULL,
        y = "Number of Animals"
      ) +
      theme_minimal()
  })
  
  
  output$age_category_plot <- renderPlot({
    
    data <- active_animals()
    
    validate(
      need(nrow(data) > 0, "No animal records available.")
    )
    
    ggplot(
      data,
      aes(
        x = Age_Category,
        fill = Age_Category
      )
    ) +
      geom_bar() +
      labs(
        x = NULL,
        y = "Number of Animals"
      ) +
      theme_minimal()
  })
  
  
  output$population_summary <- renderDT({
    
    data <- active_animals()
    
    summary_data <- data %>%
      group_by(Species) %>%
      summarise(
        Total = n(),
        Males = sum(Sex == "Male", na.rm = TRUE),
        Females = sum(Sex == "Female", na.rm = TRUE),
        Unknown_Sex = sum(Sex == "Unknown", na.rm = TRUE),
        .groups = "drop"
      )
    
    datatable(
      summary_data,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  # =======================================================
  # 8. DEMOGRAPHIC DYNAMICS
  # =======================================================
  
  confirmed_recruitment <- reactive({
    
    data <- recruitment_data()
    
    if (nrow(data) == 0) {
      return(data)
    }
    
    data %>%
      filter(
        tolower(Status) == "confirmed"
      )
  })
  
  
  confirmed_births <- reactive({
    
    data <- confirmed_recruitment()
    
    if (nrow(data) == 0) {
      return(data)
    }
    
    data %>%
      filter(
        grepl(
          "birth",
          Recruitment_Type,
          ignore.case = TRUE
        )
      )
  })
  
  
  confirmed_mortality <- reactive({
    
    data <- mortality_data()
    
    if (nrow(data) == 0) {
      return(data)
    }
    
    data %>%
      filter(
        tolower(Confirmation_Status) == "confirmed"
      )
  })
  
  
  confirmed_immigration <- reactive({
    
    data <- immigration_data()
    
    if (nrow(data) == 0) {
      return(data)
    }
    
    data %>%
      filter(
        tolower(Confirmation_Status) == "confirmed"
      )
  })
  
  
  confirmed_emigration <- reactive({
    
    data <- emigration_data()
    
    if (nrow(data) == 0) {
      return(data)
    }
    
    data %>%
      filter(
        tolower(Confirmation_Status) == "confirmed"
      )
  })
  
  
  output$birth_count <- renderValueBox({
    
    valueBox(
      nrow(confirmed_births()),
      "Confirmed Births",
      icon = icon("child"),
      color = "green"
    )
  })
  
  
  output$mortality_count <- renderValueBox({
    
    valueBox(
      nrow(confirmed_mortality()),
      "Confirmed Deaths",
      icon = icon("heartbeat"),
      color = "red"
    )
  })
  
  
  output$immigration_count <- renderValueBox({
    
    data <- confirmed_immigration()
    
    valueBox(
      nrow(data),
      "Confirmed Immigration",
      icon = icon("sign-in"),
      color = "blue"
    )
  })
  
  
  output$emigration_count <- renderValueBox({
    
    data <- confirmed_emigration()
    
    valueBox(
      nrow(data),
      "Confirmed Emigration",
      icon = icon("sign-out"),
      color = "yellow"
    )
  })
  
  
  output$recruitment_table <- renderDT({
    
    datatable(
      recruitment_data(),
      options = list(
        pageLength = 5,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  output$mortality_table <- renderDT({
    
    datatable(
      mortality_data(),
      options = list(
        pageLength = 5,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  output$immigration_table <- renderDT({
    
    datatable(
      immigration_data(),
      options = list(
        pageLength = 5,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  output$emigration_table <- renderDT({
    
    datatable(
      emigration_data(),
      options = list(
        pageLength = 5,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  output$demographic_trend <- renderPlot({
    
    births <- confirmed_births() %>%
      transmute(
        Date = Event_Date,
        Event = "Birth"
      )
    
    deaths <- confirmed_mortality() %>%
      transmute(
        Date = Date_of_Death,
        Event = "Mortality"
      )
    
    immigration <- confirmed_immigration() %>%
      transmute(
        Date = Arrival_Date,
        Event = paste(
          "Immigration",
          Immigration_Type
        )
      )
    
    emigration <- confirmed_emigration() %>%
      transmute(
        Date = Departure_Date,
        Event = paste(
          "Emigration",
          Emigration_Type
        )
      )
    
    events <- bind_rows(
      births,
      deaths,
      immigration,
      emigration
    ) %>%
      filter(!is.na(Date)) %>%
      mutate(
        Year = lubridate::year(Date)
      ) %>%
      count(Year, Event, name = "Records")
    
    validate(
      need(
        nrow(events) > 0,
        "No dated demographic events are available."
      )
    )
    
    ggplot(
      events,
      aes(
        x = Year,
        y = Records,
        colour = Event,
        group = Event
      )
    ) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      scale_x_continuous(
        breaks = scales::pretty_breaks()
      ) +
      labs(
        x = "Year",
        y = "Number of Events",
        colour = "Event Type"
      ) +
      theme_minimal()
  })
  
  
  output$population_balance <- renderDT({
    
    births <- nrow(confirmed_births())
    
    deaths <- nrow(confirmed_mortality())
    
    immigration <- confirmed_immigration()
    
    natural_immigration <- sum(
      tolower(immigration$Immigration_Type) == "natural",
      na.rm = TRUE
    )
    
    managed_immigration <- sum(
      tolower(immigration$Immigration_Type) == "managed",
      na.rm = TRUE
    )
    
    emigration <- confirmed_emigration()
    
    natural_emigration <- sum(
      tolower(emigration$Emigration_Type) == "natural",
      na.rm = TRUE
    )
    
    managed_emigration <- sum(
      tolower(emigration$Emigration_Type) == "managed",
      na.rm = TRUE
    )
    
    balance <- data.frame(
      
      Demographic_Process = c(
        "Births",
        "Mortality",
        "Natural Immigration",
        "Managed Immigration",
        "Natural Emigration",
        "Managed Emigration"
      ),
      
      Recorded_Events = c(
        births,
        deaths,
        natural_immigration,
        managed_immigration,
        natural_emigration,
        managed_emigration
      ),
      
      Population_Impact = c(
        births,
        -deaths,
        natural_immigration,
        managed_immigration,
        -natural_emigration,
        -managed_emigration
      )
    )
    
    datatable(
      balance,
      options = list(
        paging = FALSE,
        searching = FALSE,
        info = FALSE
      ),
      rownames = FALSE
    )
  })
  
  
  # =======================================================
  # 9. POPULATION GROWTH
  # =======================================================
  
  growth_results <- reactive({
    
    data <- active_animals()
    
    initial_population <- nrow(data)
    
    female_adults <- sum(
      data$Sex == "Female" &
        data$Age_Class == "Adult",
      na.rm = TRUE
    )
    
    female_proportion <- if (initial_population > 0) {
      female_adults / initial_population
    } else {
      0
    }
    
    project_population(
      
      initial_population = initial_population,
      
      years = input$growth_years,
      
      survival = input$growth_survival,
      
      fecundity = input$growth_fecundity,
      
      immigration = input$growth_immigration,
      
      emigration = input$growth_emigration,
      
      harvest = input$growth_harvest,
      
      female_proportion = female_proportion
    )
  })
  
  
  output$growth_plot <- renderPlot({
    
    data <- growth_results()
    
    ggplot(
      data,
      aes(
        x = Year,
        y = Population
      )
    ) +
      geom_line(
        linewidth = 1.2,
        colour = "#397D54"
      ) +
      geom_point(
        size = 2,
        colour = "#397D54"
      ) +
      labs(
        x = "Year",
        y = "Projected Population"
      ) +
      theme_minimal()
  })
  
  
  output$growth_initial <- renderValueBox({
    
    valueBox(
      round(growth_results()$Population[1]),
      "Starting Population",
      icon = icon("users"),
      color = "blue"
    )
  })
  
  
  output$growth_final <- renderValueBox({
    
    data <- growth_results()
    
    valueBox(
      round(tail(data$Population, 1)),
      "Projected Final Population",
      icon = icon("paw"),
      color = "green"
    )
  })
  
  
  output$growth_change <- renderValueBox({
    
    data <- growth_results()
    
    change <- tail(data$Population, 1) -
      data$Population[1]
    
    valueBox(
      round(change, 1),
      "Projected Population Change",
      icon = icon("line-chart"),
      color = ifelse(change >= 0, "green", "red")
    )
  })
  
  
  output$growth_table <- renderDT({
    
    datatable(
      growth_results(),
      options = list(
        pageLength = 15,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  # =======================================================
  # 10. POPULATION VIABILITY
  # =======================================================
  
  viability_output <- reactiveVal(NULL)
  
  
  observeEvent(input$run_viability, {
    
    data <- active_animals()
    
    initial_population <- nrow(data)
    
    female_adults <- sum(
      data$Sex == "Female" &
        data$Age_Class == "Adult",
      na.rm = TRUE
    )
    
    female_proportion <- if (initial_population > 0) {
      female_adults / initial_population
    } else {
      0
    }
    
    simulations <- 200
    
    years <- input$viability_years
    
    simulation_matrix <- matrix(
      0,
      nrow = simulations,
      ncol = years + 1
    )
    
    simulation_matrix[, 1] <- initial_population
    
    for (sim in seq_len(simulations)) {
      
      population <- initial_population
      
      for (year in seq_len(years)) {
        
        survivors <- rbinom(
          1,
          size = max(0, round(population)),
          prob = input$viability_survival
        )
        
        adult_females <- survivors *
          female_proportion
        
        births <- rpois(
          1,
          lambda = max(
            0,
            adult_females * input$viability_fecundity
          )
        )
        
        population <- max(
          0,
          survivors +
            births +
            input$viability_immigration -
            input$viability_emigration
        )
        
        simulation_matrix[sim, year + 1] <- population
      }
    }
    
    result <- data.frame(
      
      Year = 0:years,
      
      Mean = apply(
        simulation_matrix,
        2,
        mean
      ),
      
      Lower_5 = apply(
        simulation_matrix,
        2,
        quantile,
        probs = 0.05
      ),
      
      Upper_95 = apply(
        simulation_matrix,
        2,
        quantile,
        probs = 0.95
      )
    )
    
    final_population <- simulation_matrix[, years + 1]
    
    risk <- mean(
      final_population <
        input$viability_threshold
    ) * 100
    
    viability_output(
      
      list(
        results = result,
        risk = risk,
        final_population = mean(final_population),
        simulations = simulations
      )
    )
    
  })
  
  
  output$viability_risk <- renderValueBox({
    
    result <- viability_output()
    
    if (is.null(result)) {
      
      return(
        valueBox(
          "Not run",
          "Threshold Risk",
          icon = icon("warning"),
          color = "yellow"
        )
      )
    }
    
    valueBox(
      paste0(round(result$risk, 1), "%"),
      "Simulations Below Threshold",
      icon = icon("exclamation-triangle"),
      color = "red"
    )
  })
  
  
  output$viability_final <- renderValueBox({
    
    result <- viability_output()
    
    if (is.null(result)) {
      
      return(
        valueBox(
          "Not run",
          "Mean Final Population",
          icon = icon("paw"),
          color = "blue"
        )
      )
    }
    
    valueBox(
      round(result$final_population, 1),
      "Mean Final Population",
      icon = icon("paw"),
      color = "green"
    )
  })
  
  
  output$viability_plot <- renderPlot({
    
    result <- viability_output()
    
    validate(
      need(
        !is.null(result),
        "Select your parameters and run the simulation."
      )
    )
    
    ggplot(
      result$results,
      aes(
        x = Year,
        y = Mean
      )
    ) +
      geom_ribbon(
        aes(
          ymin = Lower_5,
          ymax = Upper_95
        ),
        fill = "#91B96E",
        alpha = 0.25
      ) +
      geom_line(
        colour = "#397D54",
        linewidth = 1.2
      ) +
      labs(
        x = "Year",
        y = "Population"
      ) +
      theme_minimal()
  })
  
  
  output$viability_table <- renderDT({
    
    result <- viability_output()
    
    validate(
      need(
        !is.null(result),
        "No simulation results available."
      )
    )
    
    datatable(
      result$results,
      options = list(
        pageLength = 15,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  # =======================================================
  # 11. HARVEST ANALYSIS
  # =======================================================
  
  harvest_output <- eventReactive(
    input$run_harvest,
    {
      
      data <- active_animals()
      
      initial_population <- nrow(data)
      
      female_adults <- sum(
        data$Sex == "Female" &
          data$Age_Class == "Adult",
        na.rm = TRUE
      )
      
      male_adults <- sum(
        data$Sex == "Male" &
          data$Age_Class == "Adult",
        na.rm = TRUE
      )
      
      female_proportion <- if (initial_population > 0) {
        female_adults / initial_population
      } else {
        0
      }
      
      survival <- input$growth_survival
      
      fecundity <- input$growth_fecundity
      
      years <- input$harvest_years
      
      no_harvest <- project_population(
        
        initial_population,
        years,
        survival,
        fecundity,
        input$growth_immigration,
        input$growth_emigration,
        0,
        female_proportion
      )
      
      proposed_harvest <- project_population(
        
        initial_population,
        years,
        survival,
        fecundity,
        input$growth_immigration,
        input$growth_emigration,
        input$harvest_males +
          input$harvest_females,
        female_proportion
      )
      
      comparison <- data.frame(
        
        Year = 0:years,
        
        No_Harvest = no_harvest$Population,
        
        Proposed_Harvest = proposed_harvest$Population
      )
      
      list(
        
        comparison = comparison,
        
        male_adults = male_adults,
        
        female_adults = female_adults
      )
    }
  )
  
  
  output$harvest_plot <- renderPlot({
    
    result <- harvest_output()
    
    validate(
      need(
        !is.null(result),
        "Set the harvest parameters and run the scenario."
      )
    )
    
    comparison <- result$comparison
    
    plot_data <- comparison %>%
      pivot_longer(
        cols = c(
          No_Harvest,
          Proposed_Harvest
        ),
        names_to = "Scenario",
        values_to = "Population"
      )
    
    ggplot(
      plot_data,
      aes(
        x = Year,
        y = Population,
        colour = Scenario
      )
    ) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      labs(
        x = "Year",
        y = "Projected Population",
        colour = "Scenario"
      ) +
      theme_minimal()
  })
  
  
  output$harvest_table <- renderDT({
    
    result <- harvest_output()
    
    validate(
      need(
        !is.null(result),
        "No harvest results available."
      )
    )
    
    datatable(
      result$comparison,
      options = list(
        pageLength = 15,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  # =======================================================
  # 12. DATA MANAGEMENT
  # =======================================================
  
  output$animal_records <- renderValueBox({
    
    valueBox(
      nrow(workbook_data()$animals),
      "Animal Records",
      icon = icon("paw"),
      color = "green"
    )
  })
  
  
  output$recruitment_records <- renderValueBox({
    
    valueBox(
      nrow(workbook_data()$recruitment),
      "Recruitment Records",
      icon = icon("child"),
      color = "blue"
    )
  })
  
  
  output$mortality_records <- renderValueBox({
    
    valueBox(
      nrow(workbook_data()$mortality),
      "Mortality Records",
      icon = icon("heartbeat"),
      color = "red"
    )
  })
  
  
  output$movement_records <- renderValueBox({
    
    valueBox(
      nrow(workbook_data()$immigration) +
        nrow(workbook_data()$emigration),
      "Movement Records",
      icon = icon("exchange"),
      color = "purple"
    )
  })
  
  
  output$animal_table <- renderDT({
    
    datatable(
      filtered_animals(),
      options = list(
        pageLength = 15,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  output$census_table <- renderDT({
    
    datatable(
      census_data(),
      options = list(
        pageLength = 10,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  output$workbook_information <- renderPrint({
    
    data <- workbook_data()
    
    cat("WILDLIFE POPULATION MANAGEMENT SYSTEM\n")
    cat("--------------------------------------\n\n")
    
    cat("Worksheets detected:\n")
    
    print(data$sheets)
    
    cat("\nAnimal register worksheets:\n")
    
    print(data$animal_sheets)
    
    cat("\nAnimal records:", nrow(data$animals), "\n")
    
    cat("Recruitment records:", nrow(data$recruitment), "\n")
    
    cat("Mortality records:", nrow(data$mortality), "\n")
    
    cat("Immigration records:", nrow(data$immigration), "\n")
    
    cat("Emigration records:", nrow(data$emigration), "\n")
    
    cat("Population census records:", nrow(data$census), "\n")
  })
  
}