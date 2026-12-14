# ================================================================
# HOSPITAL OUTCOMES & READMISSION EXPLORER
# BHDS2010 - Assignment 4: Shiny App
#
# Research question:
# How are patient demographics, hospital length of stay,
# admission characteristics, and diabetes treatment patterns
# associated with hospital readmission?
#
# Dataset:
# Diabetes 130-US Hospitals, 1999-2008
# UCI Machine Learning Repository
# ================================================================


# ------------------------------------------------
# 1. Load dataset
# ------------------------------------------------

library(shiny)
library(ggplot2)
library(dplyr)
library(DT)


# ------------------------------------------------
# 2. Load and clean data
# ------------------------------------------------

diabetes <- read.csv(
  "data/diabetic_data.csv",
  stringsAsFactors = FALSE,
  na.strings = c("?", "")
)

ids_mapping <- read.csv(
  "data/IDS_mapping.csv",
  header = FALSE,
  stringsAsFactors = FALSE,
  fill = TRUE,
  colClasses = "character"
)

# Replace question mark placeholders and empty strings with NA in all character columns.

diabetes_clean <- diabetes

diabetes_clean[] <- lapply(diabetes_clean, function(x) {
  if (is.character(x)) {
    x <- trimws(x)
    x[x == "?"] <- NA
    x[x == ""] <- NA
  }
  x
})


# ------------------------------------------------
# 3. Create lookup tables
# ------------------------------------------------

# The mapping file contains three sections.
# This function extracts each section by its header rather than relying on fixed row numbers.

get_lookup <- function(mapping, section_name) {
  
  first_col <- trimws(mapping[[1]])
  
  start <- which(first_col == section_name)
  
  if (length(start) != 1) {
    stop(paste("Could not find mapping section:", section_name))
  }
  
  header_rows <- which(
    grepl("_id$", first_col)
  )
  
  next_headers <- header_rows[header_rows > start]
  
  end <- if (length(next_headers) > 0) {
    min(next_headers)
  } else {
    nrow(mapping) + 1
  }
  
  section <- mapping[
    (start + 1):(end - 1),
    ,
    drop = FALSE
  ]
  
  ids <- trimws(as.character(section[[1]]))
  descriptions <- trimws(as.character(section[[2]]))
  
  keep <- !is.na(ids) &
    grepl("^[0-9]+$", ids) &
    !is.na(descriptions) &
    descriptions != ""
  
  data.frame(
    id = as.integer(ids[keep]),
    description = descriptions[keep],
    stringsAsFactors = FALSE
  )
}

# Extract all three mapping sections.

admission_type_map <- get_lookup(
  ids_mapping,
  "admission_type_id"
)

discharge_map <- get_lookup(
  ids_mapping,
  "discharge_disposition_id"
)

admission_source_map <- get_lookup(
  ids_mapping,
  "admission_source_id"
)


# ------------------------------------------------
# 4. Add readable category labels
# ------------------------------------------------

diabetes_clean$admission_type <-
  admission_type_map$description[
    match(
      as.integer(diabetes_clean$admission_type_id),
      admission_type_map$id
    )
  ]

diabetes_clean$discharge_disposition <-
  discharge_map$description[
    match(
      as.integer(diabetes_clean$discharge_disposition_id),
      discharge_map$id
    )
  ]

diabetes_clean$admission_source <-
  admission_source_map$description[
    match(
      as.integer(diabetes_clean$admission_source_id),
      admission_source_map$id
    )
  ]

# Give unmatched mapping codes a readable label.

diabetes_clean$admission_type[
  is.na(diabetes_clean$admission_type)
] <- "Unknown / unmapped"

diabetes_clean$discharge_disposition[
  is.na(diabetes_clean$discharge_disposition)
] <- "Unknown / unmapped"

diabetes_clean$admission_source[
  is.na(diabetes_clean$admission_source)
] <- "Unknown / unmapped"


# ------------------------------------------------
# 5. Prepare age and readmission variables
# ------------------------------------------------

age_levels <- c(
  "[0-10)", "[10-20)", "[20-30)", "[30-40)",
  "[40-50)", "[50-60)", "[60-70)", "[70-80)",
  "[80-90)", "[90-100)"
)

diabetes_clean$age <- factor(
  diabetes_clean$age,
  levels = age_levels,
  ordered = TRUE
)

# Original three-category readmission outcome:
# <30 = readmitted within 30 days
# >30 = readmitted after 30 days
# NO  = no recorded readmission

diabetes_clean$readmitted <- factor(
  diabetes_clean$readmitted,
  levels = c("<30", ">30", "NO")
)

# Binary outcome for analyses focused on 30-day readmission.
# "No" combines >30 and NO.

diabetes_clean$readmitted_30 <- ifelse(
  diabetes_clean$readmitted == "<30",
  "Yes",
  "No"
)

diabetes_clean$readmitted_30 <- factor(
  diabetes_clean$readmitted_30,
  levels = c("No", "Yes")
)


# ------------------------------------------------
# 6. Helper function for safe percentages
# ------------------------------------------------

safe_rate <- function(x) {
  
  if (length(x) == 0 || all(is.na(x))) {
    return(NA_real_)
  }
  
  mean(x == "Yes", na.rm = TRUE) * 100
}


# ------------------------------------------------
# 7. User Interface
# ------------------------------------------------

ui <- fluidPage(
  
  titlePanel(
    "Hospital Outcomes & Readmission Explorer"
  ),
  
  p(
    "Explore hospital encounters among patients with diabetes.",
    "Investigate how demographics, admission characteristics,",
    "hospital stays, and treatment patterns are associated",
    "with readmission."
  ),
  
  p(
    strong("Dataset: "),
    "Diabetes 130-US Hospitals (1999-2008),",
    "UCI Machine Learning Repository."
  ),
  
  sidebarLayout(
    
    # --------------------------------------------
    # Sidebar filters
    # --------------------------------------------
    
    sidebarPanel(
      
      h4("Explore the Data"),
      
      helpText(
        "Select one or more categories in each filter.",
        "All categories are selected by default."
      ),
      
      selectInput(
        "age",
        "Age Group:",
        choices = age_levels,
        selected = age_levels,
        multiple = TRUE
      ),
      
      selectInput(
        "gender",
        "Gender:",
        choices = sort(unique(na.omit(diabetes_clean$gender))),
        selected = sort(unique(na.omit(diabetes_clean$gender))),
        multiple = TRUE
      ),
      
      selectInput(
        "race",
        "Race:",
        choices = sort(unique(na.omit(diabetes_clean$race))),
        selected = sort(unique(na.omit(diabetes_clean$race))),
        multiple = TRUE
      ),
      
      selectInput(
        "admission",
        "Admission Type:",
        choices = sort(unique(diabetes_clean$admission_type)),
        selected = sort(unique(diabetes_clean$admission_type)),
        multiple = TRUE
      ),
      
      selectInput(
        "readmission",
        "Readmission Status:",
        choices = c("<30", ">30", "NO"),
        selected = c("<30", ">30", "NO"),
        multiple = TRUE
      ),
      
      sliderInput(
        "stay",
        "Length of Hospital Stay (Days):",
        min = 1,
        max = 14,
        value = c(1, 14),
        step = 1
      ),
      
      actionButton(
        "reset",
        "Reset All Filters",
        icon = icon("refresh")
      ),
      
      br(),
      br(),
      
      helpText(
        "Note: Readmission percentages represent encounters,",
        "not unique patients."
      )
    ),
    
    # --------------------------------------------
    # Main application content
    # --------------------------------------------
    
    mainPanel(
      
      tabsetPanel(
        
        # ========================================
        # Tab 1: Overview
        # ========================================
        
        tabPanel(
          
          "Overview",
          
          br(),
          
          h3("Hospital Encounter Overview"),
          
          p(
            "Summary statistics update automatically",
            "when filters are changed."
          ),
          
          fluidRow(
            
            column(
              6,
              wellPanel(
                h4("Total Encounters"),
                h2(textOutput("total_encounters"))
              )
            ),
            
            column(
              6,
              wellPanel(
                h4("Unique Patients"),
                h2(textOutput("unique_patients"))
              )
            )
          ),
          
          fluidRow(
            
            column(
              6,
              wellPanel(
                h4("30-Day Readmission Rate"),
                h2(textOutput("readmission_rate"))
              )
            ),
            
            column(
              6,
              wellPanel(
                h4("Average Hospital Stay"),
                h2(textOutput("average_stay"))
              )
            )
          ),
          
          hr(),
          
          h4("Readmission Distribution"),
          
          plotOutput("overview_plot"),
          
          hr(),
          
          h4("Key Statistics"),
          
          tableOutput("overview_table"),
          
          br(),
          
          p(
            "The 30-day readmission rate is the percentage",
            "of filtered encounters classified as <30."
          )
        ),
        
        
        # ========================================
        # Tab 2: Demographics
        # ========================================
        
        tabPanel(
          
          "Demographics",
          
          br(),
          
          h3("Readmission Across Demographic Groups"),
          
          p(
            "Explore differences in 30-day readmission",
            "percentages across age and gender groups."
          ),
          
          h4("Readmission by Age Group"),
          
          plotOutput("age_plot"),
          
          hr(),
          
          h4("Readmission by Gender"),
          
          plotOutput("gender_plot"),
          
          hr(),
          
          h4("Readmission by Race"),
          
          plotOutput("race_plot")
        ),
        
        
        # ========================================
        # Tab 3: Hospital Stays
        # ========================================
        
        tabPanel(
          
          "Hospital Stays",
          
          br(),
          
          h3("Hospital Length of Stay"),
          
          p(
            "Compare hospital stay duration between",
            "encounters with and without recorded",
            "readmission within 30 days."
          ),
          
          plotOutput("stay_plot"),
          
          hr(),
          
          h4("Length of Stay Summary"),
          
          tableOutput("stay_summary"),
          
          hr(),
          
          h4("Welch Two-Sample t-Test"),
          
          p(
            "This test compares mean hospital stay",
            "between the two 30-day readmission groups."
          ),
          
          verbatimTextOutput("stay_test")
        ),
        
        
        # ========================================
        # Tab 4: Admission and Readmission
        # ========================================
        
        tabPanel(
          
          "Admission Analysis",
          
          br(),
          
          h3("Readmission by Admission Type"),
          
          plotOutput("admission_plot"),
          
          hr(),
          
          h4("Admission Type Summary"),
          
          tableOutput("admission_summary"),
          
          hr(),
          
          h4("Chi-Square Test of Independence"),
          
          p(
            "This test examines whether admission type",
            "and 30-day readmission status are associated."
          ),
          
          verbatimTextOutput("admission_test"),
          
          hr(),
          
          h4("Original Readmission Categories"),
          
          plotOutput("readmission_plot")
        ),
        
        
        # ========================================
        # Tab 5: Treatment
        # ========================================
        
        tabPanel(
          
          "Treatment",
          
          br(),
          
          h3("Diabetes Treatment Patterns"),
          
          p(
            "Explore how medication changes and",
            "diabetes medication use are associated",
            "with 30-day readmission."
          ),
          
          h4("Readmission by Medication Change"),
          
          plotOutput("change_plot"),
          
          hr(),
          
          h4("Readmission by Diabetes Medication Use"),
          
          plotOutput("med_plot"),
          
          hr(),
          
          h4("Treatment Summary"),
          
          tableOutput("treatment_summary")
        ),
        
        
        # ========================================
        # Tab 6: Data Explorer
        # ========================================
        
        tabPanel(
          
          "Data Explorer",
          
          br(),
          
          h3("Explore Hospital Encounter Records"),
          
          p(
            "Search, sort, and filter the records",
            "using the interactive table."
          ),
          
          downloadButton(
            "download_data",
            "Download Filtered Data"
          ),
          
          br(),
          br(),
          
          DTOutput("data_table")
        )
      )
    )
  )
)


# ------------------------------------------------
# Sever Logic
# ------------------------------------------------

server <- function(input, output, session) {
  
  
  # --------------------------------------------
  # Rest filters
  # --------------------------------------------
  
  observeEvent(input$reset, {
    
    updateSelectInput(
      session,
      "age",
      selected = age_levels
    )
    
    updateSelectInput(
      session,
      "gender",
      selected = sort(unique(na.omit(diabetes_clean$gender)))
    )
    
    updateSelectInput(
      session,
      "race",
      selected = sort(unique(na.omit(diabetes_clean$race)))
    )
    
    updateSelectInput(
      session,
      "admission",
      selected = sort(unique(diabetes_clean$admission_type))
    )
    
    updateSelectInput(
      session,
      "readmission",
      selected = c("<30", ">30", "NO")
    )
    
    updateSliderInput(
      session,
      "stay",
      value = c(1, 14)
    )
  })
  
  
  # --------------------------------------------
  # Reactive filtered dataset
  # --------------------------------------------
  
  filtered_data <- reactive({
    
    req(
      length(input$age) > 0,
      length(input$gender) > 0,
      length(input$race) > 0,
      length(input$admission) > 0,
      length(input$readmission) > 0
    )
    
    diabetes_clean %>%
      filter(
        age %in% input$age,
        gender %in% input$gender,
        race %in% input$race,
        admission_type %in% input$admission,
        readmitted %in% input$readmission,
        time_in_hospital >= input$stay[1],
        time_in_hospital <= input$stay[2]
      )
  })
  
  
  # --------------------------------------------
  # Helper for empty data outputs
  # --------------------------------------------
  
  check_data <- function(df) {
    
    validate(
      need(
        nrow(df) > 0,
        "No encounters match the selected filters. Please adjust your selections."
      )
    )
  }
  
  
  # ============================================
  # Tab 1: Overview
  # ============================================
  
  output$total_encounters <- renderText({
    
    format(
      nrow(filtered_data()),
      big.mark = ","
    )
  })
  
  
  output$unique_patients <- renderText({
    
    df <- filtered_data()
    
    format(
      length(unique(df$patient_nbr)),
      big.mark = ","
    )
  })
  
  
  output$readmission_rate <- renderText({
    
    df <- filtered_data()
    
    check_data(df)
    
    paste0(
      round(safe_rate(df$readmitted_30), 2),
      "%"
    )
  })
  
  
  output$average_stay <- renderText({
    
    df <- filtered_data()
    
    check_data(df)
    
    paste(
      round(mean(df$time_in_hospital, na.rm = TRUE), 2),
      "days"
    )
  })
  
  
  output$overview_plot <- renderPlot({
    
    df <- filtered_data()
    
    check_data(df)
    
    ggplot(
      df,
      aes(x = readmitted, fill = readmitted)
    ) +
      
      geom_bar() +
      
      labs(
        title = "Distribution of Readmission Status",
        x = "Readmission Status",
        y = "Number of Encounters",
        fill = "Status"
      ) +
      
      theme_minimal()
  })
  
  
  output$overview_table <- renderTable({
    
    df <- filtered_data()
    
    check_data(df)
    
    data.frame(
      Metric = c(
        "Total Encounters",
        "Unique Patients",
        "30-Day Readmission Rate",
        "Average Length of Stay",
        "Median Length of Stay"
      ),
      
      Value = c(
        format(nrow(df), big.mark = ","),
        format(length(unique(df$patient_nbr)), big.mark = ","),
        paste0(round(safe_rate(df$readmitted_30), 2), "%"),
        paste(round(mean(df$time_in_hospital), 2), "days"),
        paste(median(df$time_in_hospital), "days")
      )
    )
  })
  
  
  # ============================================
  # Tab 2: Demographics
  # ============================================
  
  output$age_plot <- renderPlot({
    
    df <- filtered_data()
    
    check_data(df)
    
    age_summary <- df %>%
      group_by(age) %>%
      summarise(
        Encounters = n(),
        Readmission_Rate = safe_rate(readmitted_30),
        .groups = "drop"
      )
    
    ggplot(
      age_summary,
      aes(x = age, y = Readmission_Rate)
    ) +
      
      geom_col(fill = "steelblue") +
      
      geom_text(
        aes(label = paste0(round(Readmission_Rate, 1), "%")),
        vjust = -0.4,
        size = 3
      ) +
      
      labs(
        title = "30-Day Readmission by Age Group",
        x = "Age Group",
        y = "Readmission Percentage"
      ) +
      
      theme_minimal() +
      
      theme(
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        )
      ) +
      
      expand_limits(y = max(age_summary$Readmission_Rate, na.rm = TRUE) * 1.15)
  })
  
  
  output$gender_plot <- renderPlot({
    
    df <- filtered_data()
    
    check_data(df)
    
    gender_summary <- df %>%
      group_by(gender) %>%
      summarise(
        Readmission_Rate = safe_rate(readmitted_30),
        .groups = "drop"
      )
    
    ggplot(
      gender_summary,
      aes(x = gender, y = Readmission_Rate, fill = gender)
    ) +
      
      geom_col() +
      
      labs(
        title = "30-Day Readmission by Gender",
        x = "Gender",
        y = "Readmission Percentage"
      ) +
      
      theme_minimal() +
      
      theme(legend.position = "none")
  })
  
  
  output$race_plot <- renderPlot({
    
    df <- filtered_data()
    
    check_data(df)
    
    race_summary <- df %>%
      filter(!is.na(race)) %>%
      group_by(race) %>%
      summarise(
        Readmission_Rate = safe_rate(readmitted_30),
        .groups = "drop"
      )
    
    validate(
      need(
        nrow(race_summary) > 0,
        "No race information is available for these filters."
      )
    )
    
    ggplot(
      race_summary,
      aes(
        x = reorder(race, Readmission_Rate),
        y = Readmission_Rate
      )
    ) +
      
      geom_col(fill = "darkseagreen") +
      
      coord_flip() +
      
      labs(
        title = "30-Day Readmission by Race",
        x = "Race",
        y = "Readmission Percentage"
      ) +
      
      theme_minimal()
  })
  
  
  # ============================================
  # Tab 3: Hospital Stays
  # ============================================
  
  output$stay_plot <- renderPlot({
    
    df <- filtered_data()
    
    check_data(df)
    
    ggplot(
      df,
      aes(
        x = readmitted_30,
        y = time_in_hospital,
        fill = readmitted_30
      )
    ) +
      
      geom_boxplot(alpha = 0.8) +
      
      labs(
        title = "Hospital Length of Stay by 30-Day Readmission",
        x = "30-Day Readmission",
        y = "Length of Stay (Days)",
        fill = "Readmission"
      ) +
      
      theme_minimal()
  })
  
  
  output$stay_summary <- renderTable({
    
    df <- filtered_data()
    
    check_data(df)
    
    df %>%
      group_by(readmitted_30) %>%
      summarise(
        Encounters = n(),
        Mean_Stay = round(mean(time_in_hospital), 2),
        Median_Stay = median(time_in_hospital),
        SD_Stay = round(sd(time_in_hospital), 2),
        .groups = "drop"
      )
  })
  
  
  output$stay_test <- renderPrint({
    
    df <- filtered_data()
    
    check_data(df)
    
    group_counts <- table(df$readmitted_30)
    
    validate(
      need(
        all(c("No", "Yes") %in% names(group_counts)) &&
          all(group_counts[c("No", "Yes")] >= 2),
        "At least two encounters in each readmission group are needed for the t-test."
      )
    )
    
    test_result <- t.test(
      time_in_hospital ~ readmitted_30,
      data = df
    )
    
    print(test_result)
    
    cat(
      "\nInterpretation:\n",
      "The Welch two-sample t-test compares the average hospital stay",
      "between encounters with and without a recorded readmission",
      "within 30 days. A p-value below 0.05 indicates evidence",
      "of a difference in the group means.\n"
    )
  })
  
  
  # ============================================
  # Tab 4: Admission and Readmission
  # ============================================
  
  output$admission_plot <- renderPlot({
    
    df <- filtered_data()
    
    check_data(df)
    
    admission_summary <- df %>%
      group_by(admission_type) %>%
      summarise(
        Readmission_Rate = safe_rate(readmitted_30),
        .groups = "drop"
      )
    
    ggplot(
      admission_summary,
      aes(
        x = reorder(admission_type, Readmission_Rate),
        y = Readmission_Rate
      )
    ) +
      
      geom_col(fill = "mediumpurple") +
      
      coord_flip() +
      
      labs(
        title = "30-Day Readmission by Admission Type",
        x = "Admission Type",
        y = "Readmission Percentage"
      ) +
      
      theme_minimal()
  })
  
  
  output$admission_summary <- renderTable({
    
    df <- filtered_data()
    
    check_data(df)
    
    df %>%
      group_by(admission_type) %>%
      summarise(
        Encounters = n(),
        Readmitted_Within_30_Days = sum(
          readmitted_30 == "Yes",
          na.rm = TRUE
        ),
        Readmission_Rate = round(
          safe_rate(readmitted_30),
          2
        ),
        .groups = "drop"
      )
  })
  
  
  output$admission_test <- renderPrint({
    
    df <- filtered_data()
    
    check_data(df)
    
    test_data <- df %>%
      filter(
        !is.na(admission_type),
        !is.na(readmitted_30)
      )
    
    admission_tab <- table(
      test_data$admission_type,
      test_data$readmitted_30
    )
    
    admission_tab <- admission_tab[
      rowSums(admission_tab) > 0,
      colSums(admission_tab) > 0,
      drop = FALSE
    ]
    
    validate(
      need(
        nrow(admission_tab) >= 2 &&
          ncol(admission_tab) == 2,
        "At least two admission types and both readmission groups are needed."
      )
    )
    
    test_result <- suppressWarnings(
      chisq.test(admission_tab, correct = FALSE)
    )
    
    print(test_result)
    
    if (any(test_result$expected < 5)) {
      
      cat(
        "\nCaution: Some expected cell counts are below 5.",
        "The chi-square approximation may be unreliable.",
        "Interpret this result cautiously.\n"
      )
      
    } else {
      
      cat(
        "\nAll expected cell counts are at least 5.",
        "The chi-square approximation is more appropriate.\n"
      )
    }
    
    cat(
      "\nInterpretation:\n",
      "The chi-square test evaluates whether admission type",
      "and 30-day readmission status are associated.",
      "A small p-value provides evidence of an association,",
      "not evidence of causation.\n"
    )
  })
  
  
  output$readmission_plot <- renderPlot({
    
    df <- filtered_data()
    
    check_data(df)
    
    ggplot(
      df,
      aes(x = readmitted, fill = readmitted)
    ) +
      
      geom_bar() +
      
      labs(
        title = "Original Readmission Categories",
        x = "Readmission Category",
        y = "Number of Encounters",
        fill = "Category"
      ) +
      
      theme_minimal()
  })
  
  
  # ============================================
  # Tab 5: Treatment
  # ============================================
  
  output$change_plot <- renderPlot({
    
    df <- filtered_data()
    
    check_data(df)
    
    change_summary <- df %>%
      filter(!is.na(change)) %>%
      group_by(change) %>%
      summarise(
        Readmission_Rate = safe_rate(readmitted_30),
        .groups = "drop"
      )
    
    ggplot(
      change_summary,
      aes(x = change, y = Readmission_Rate, fill = change)
    ) +
      
      geom_col() +
      
      labs(
        title = "30-Day Readmission by Medication Change",
        x = "Medication Change",
        y = "Readmission Percentage"
      ) +
      
      theme_minimal() +
      
      theme(legend.position = "none")
  })
  
  
  output$med_plot <- renderPlot({
    
    df <- filtered_data()
    
    check_data(df)
    
    med_summary <- df %>%
      filter(!is.na(diabetesMed)) %>%
      group_by(diabetesMed) %>%
      summarise(
        Readmission_Rate = safe_rate(readmitted_30),
        .groups = "drop"
      )
    
    ggplot(
      med_summary,
      aes(x = diabetesMed, y = Readmission_Rate, fill = diabetesMed)
    ) +
      
      geom_col() +
      
      labs(
        title = "30-Day Readmission by Diabetes Medication Use",
        x = "Diabetes Medication Prescribed",
        y = "Readmission Percentage"
      ) +
      
      theme_minimal() +
      
      theme(legend.position = "none")
  })
  
  
  output$treatment_summary <- renderTable({
    
    df <- filtered_data()
    
    check_data(df)
    
    change_results <- df %>%
      filter(!is.na(change)) %>%
      group_by(change) %>%
      summarise(
        Encounters = n(),
        Readmission_Rate = round(safe_rate(readmitted_30), 2),
        .groups = "drop"
      ) %>%
      mutate(
        Variable = "Medication Change",
        Category = change
      ) %>%
      select(Variable, Category, Encounters, Readmission_Rate)
    
    medication_results <- df %>%
      filter(!is.na(diabetesMed)) %>%
      group_by(diabetesMed) %>%
      summarise(
        Encounters = n(),
        Readmission_Rate = round(safe_rate(readmitted_30), 2),
        .groups = "drop"
      ) %>%
      mutate(
        Variable = "Diabetes Medication",
        Category = diabetesMed
      ) %>%
      select(Variable, Category, Encounters, Readmission_Rate)
    
    bind_rows(
      change_results,
      medication_results
    )
  })
  
  
  # ============================================
  # Tab 6: Data Explorer
  # ============================================
  
  output$data_table <- renderDT({
    
    df <- filtered_data()
    
    check_data(df)
    
    # Exclude patient and encounter identifiers
    # from the user-facing table.
    
    display_data <- df %>%
      select(
        age,
        gender,
        race,
        admission_type,
        admission_source,
        time_in_hospital,
        num_lab_procedures,
        num_procedures,
        num_medications,
        number_outpatient,
        number_emergency,
        number_inpatient,
        change,
        diabetesMed,
        readmitted,
        readmitted_30
      )
    
    datatable(
      display_data,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        autoWidth = TRUE
      ),
      rownames = FALSE,
      filter = "top",
      caption = "Filtered Hospital Encounter Records"
    )
  })
  
  
  # --------------------------------------------
  # Download filtered data
  # --------------------------------------------
  
  output$download_data <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "filtered_hospital_readmission_data_",
        Sys.Date(),
        ".csv"
      )
    },
    
    content = function(file) {
      
      df <- filtered_data()
      
      # Do not include direct record identifiers
      # in the downloaded user-facing dataset.
      
      download_df <- df %>%
        select(
          -encounter_id,
          -patient_nbr
        )
      
      write.csv(
        download_df,
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )
  
}


# ------------------------------------------------
# Launch Shiny App
# ------------------------------------------------

shinyApp(
  ui = ui,
  server = server
)