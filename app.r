library(shiny)
library(shinydashboard)
library(DT)
library(httr)
library(jsonlite)
library(dplyr)
library(ggplot2)
library(tidyr)

ui <- dashboardPage(
  dashboardHeader(title = "Event Feedback Survey"),

  dashboardSidebar(
    sidebarMenu(
      menuItem("Event Survey", tabName = "survey", icon = icon("clipboard")),
      menuItem("Admin Panel", tabName = "admin", icon = icon("cog"))
    )
  ),

  dashboardBody(
    tags$head(
      tags$style(HTML("
        .datepicker {
          z-index: 1151 !important;
        }
        .form-group {
          margin-bottom: 25px;
        }
        .box-body {
          padding-top: 20px;
        }
      "))
    ),
    tabItems(
      tabItem(tabName = "survey",
        fluidRow(
          box(
            title = "Event Feedback Survey",
            status = "primary",
            solidHeader = TRUE,
            width = 12,

            h4("Thank you for attending our event! Please share your feedback."),
            br(),

            textInput("student_id", "Student ID:", placeholder = "Enter your student ID"),

            dateInput("event_date", "Date of the Event:",
                     value = Sys.Date(), max = Sys.Date()),

            selectInput("event_location", "Event Location (City):",
                       choices = list(
                         "Cookeville, TN" = "cookeville",
                         "Nashville, TN" = "nashville",
                         "Murfreesboro, TN" = "murfreesboro",
                         "Knoxville, TN" = "knoxville",
                         "Memphis, TN" = "memphis"
                       )),

            br(),
            h4("Please rate your experience:"),

            radioButtons("satisfaction_overall",
                        "How satisfied were you with the overall event?",
                        choices = list(
                          "Very Dissatisfied" = 1,
                          "Dissatisfied" = 2,
                          "Neutral" = 3,
                          "Satisfied" = 4,
                          "Very Satisfied" = 5
                        ),
                        selected = character(0)),

            radioButtons("satisfaction_organization",
                        "How satisfied were you with the organization and logistics of the event?",
                        choices = list(
                          "Very Dissatisfied" = 1,
                          "Dissatisfied" = 2,
                          "Neutral" = 3,
                          "Satisfied" = 4,
                          "Very Satisfied" = 5
                        ),
                        selected = character(0)),

            br(),
            actionButton("submit_survey", "Submit Survey", class = "btn-primary btn-lg"),
            br(), br(),

            uiOutput("submission_message")
          )
        )
      ),

      tabItem(tabName = "admin",
        fluidRow(
          box(
            title = "Survey Responses Overview",
            status = "info",
            solidHeader = TRUE,
            width = 12,

            actionButton("refresh_data", "Refresh Data", class = "btn-info"),
            downloadButton("download_csv", "Download CSV", class = "btn-success"),
            actionButton("load_example", "Load Example Data", class = "btn-warning"),
            actionButton("clear_data", "Clear All Data", class = "btn-danger"),
            br(), br(),
            valueBoxOutput("total_responses", width = 3),
            valueBoxOutput("avg_satisfaction", width = 3),
            valueBoxOutput("avg_temperature", width = 3),
            valueBoxOutput("rainy_days", width = 3)
          )
        ),

        fluidRow(
          box(
            title = "Satisfaction vs Temperature",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("temp_satisfaction_plot", height = 300)
          ),
          box(
            title = "Satisfaction by Weather Condition",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("condition_satisfaction_plot", height = 300)
          )
        ),

        fluidRow(
          box(
            title = "Satisfaction Trends Over Time",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotOutput("time_satisfaction_plot", height = 300)
          )
        ),

        fluidRow(
          box(
            title = "Detailed Survey Responses",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            DT::dataTableOutput("survey_table")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {

  # City coordinates (latitude, longitude)
  city_coords <- list(
    cookeville = list(lat = 36.1628, lon = -85.5016),
    nashville = list(lat = 36.1627, lon = -86.7816),
    murfreesboro = list(lat = 35.8456, lon = -86.3903),
    knoxville = list(lat = 35.9606, lon = -83.9207),
    memphis = list(lat = 35.1495, lon = -90.0490)
  )

  # Initialize CSV file if it doesn't exist
  csv_file <- "survey_responses.csv"
  if (!file.exists(csv_file)) {
    initial_data <- data.frame(
      timestamp = character(),
      student_id = character(),
      event_date = character(),
      event_location = character(),
      satisfaction_overall = integer(),
      satisfaction_organization = integer(),
      weather_temp_f = numeric(),
      weather_condition = character(),
      weather_precipitation = numeric(),
      weather_humidity = numeric(),
      weather_wind_speed = numeric(),
      stringsAsFactors = FALSE
    )
    write.csv(initial_data, csv_file, row.names = FALSE)
  }

  # Function to get historical weather data from Open-Meteo
  get_historical_weather <- function(location, date) {
    tryCatch({
      coords <- city_coords[[location]]

      # Format date as YYYY-MM-DD
      date_str <- as.character(date)

      # Open-Meteo Historical Weather API
      url <- paste0(
        "https://archive-api.open-meteo.com/v1/archive?",
        "latitude=", coords$lat,
        "&longitude=", coords$lon,
        "&start_date=", date_str,
        "&end_date=", date_str,
        "&daily=temperature_2m_mean,precipitation_sum,relative_humidity_2m_mean,wind_speed_10m_max,weather_code",
        "&temperature_unit=fahrenheit",
        "&wind_speed_unit=mph",
        "&precipitation_unit=inch",
        "&timezone=America/Chicago"
      )

      response <- GET(url)

      if (status_code(response) == 200) {
        data <- fromJSON(content(response, "text"))

        if (!is.null(data$daily)) {
          # Weather code mapping (WMO codes)
          weather_code <- data$daily$weather_code[1]
          precip <- data$daily$precipitation_sum[1]

          # Adjust condition based on actual precipitation
          # If precipitation is minimal (<0.01 inch), override drizzle/rain codes
          condition <- case_when(
            weather_code == 0 ~ "Clear sky",
            weather_code %in% c(1, 2, 3) ~ "Partly cloudy",
            weather_code %in% c(45, 48) ~ "Foggy",
            weather_code %in% c(51, 53, 55) & precip < 0.01 ~ "Clear sky",
            weather_code %in% c(51, 53, 55) ~ "Drizzle",
            weather_code %in% c(61, 63, 65) & precip < 0.05 ~ "Partly cloudy",
            weather_code %in% c(61, 63, 65) ~ "Rain",
            weather_code %in% c(71, 73, 75) ~ "Snow",
            weather_code %in% c(80, 81, 82) & precip < 0.05 ~ "Partly cloudy",
            weather_code %in% c(80, 81, 82) ~ "Rain showers",
            weather_code %in% c(95, 96, 99) ~ "Thunderstorm",
            TRUE ~ "Unknown"
          )

          return(list(
            temperature = round(data$daily$temperature_2m_mean[1], 1),
            condition = condition,
            precipitation = round(data$daily$precipitation_sum[1], 2),
            humidity = round(data$daily$relative_humidity_2m_mean[1], 1),
            wind_speed = round(data$daily$wind_speed_10m_max[1], 1)
          ))
        }
      }

      # Return NA values if API fails
      return(list(
        temperature = NA,
        condition = "Data unavailable",
        precipitation = NA,
        humidity = NA,
        wind_speed = NA
      ))

    }, error = function(e) {
      return(list(
        temperature = NA,
        condition = "Error fetching data",
        precipitation = NA,
        humidity = NA,
        wind_speed = NA
      ))
    })
  }

  # Handle survey submission
  observeEvent(input$submit_survey, {
    req(input$student_id, input$event_location, input$satisfaction_overall, input$satisfaction_organization)

    # Get historical weather data
    weather <- get_historical_weather(input$event_location, input$event_date)

    # Save to CSV
    new_response <- data.frame(
      timestamp = Sys.time(),
      student_id = input$student_id,
      event_date = as.character(input$event_date),
      event_location = input$event_location,
      satisfaction_overall = as.integer(input$satisfaction_overall),
      satisfaction_organization = as.integer(input$satisfaction_organization),
      weather_temp_f = weather$temperature,
      weather_condition = weather$condition,
      weather_precipitation = weather$precipitation,
      weather_humidity = weather$humidity,
      weather_wind_speed = weather$wind_speed,
      stringsAsFactors = FALSE
    )

    if (file.exists(csv_file)) {
      existing_data <- read.csv(csv_file, stringsAsFactors = FALSE)

      # Add missing columns to existing data if they don't exist
      if (!("weather_temp_f" %in% names(existing_data))) {
        existing_data$weather_temp_f <- NA
        existing_data$weather_condition <- NA
        existing_data$weather_precipitation <- NA
        existing_data$weather_humidity <- NA
        existing_data$weather_wind_speed <- NA
      }

      # Ensure both dataframes have the same columns in the same order
      all_cols <- union(names(existing_data), names(new_response))
      existing_data <- existing_data[, all_cols[all_cols %in% names(existing_data)]]
      new_response <- new_response[, all_cols[all_cols %in% names(new_response)]]

      updated_data <- rbind(existing_data, new_response)
    } else {
      updated_data <- new_response
    }

    write.csv(updated_data, csv_file, row.names = FALSE)

    # Display success message
    output$submission_message <- renderUI({
      div(
        style = "color: green; font-weight: bold; margin-top: 20px;",
        icon("check-circle"),
        " Thank you for your feedback! Your survey has been submitted successfully."
      )
    })

    showNotification("Survey submitted successfully!", type = "message")
  })

  # Load survey data for admin panel
  survey_data <- reactive({
    input$refresh_data
    if (file.exists(csv_file)) {
      read.csv(csv_file, stringsAsFactors = FALSE)
    } else {
      data.frame()
    }
  })

  # Value boxes
  output$total_responses <- renderValueBox({
    data <- survey_data()
    valueBox(
      nrow(data),
      "Total Responses",
      icon = icon("clipboard-check"),
      color = "blue"
    )
  })

  output$avg_satisfaction <- renderValueBox({
    data <- survey_data()
    if (nrow(data) > 0) {
      avg_sat <- round(mean(data$satisfaction_overall, na.rm = TRUE), 2)
      valueBox(
        avg_sat,
        "Avg Overall Satisfaction",
        icon = icon("star"),
        color = if(avg_sat >= 4) "green" else if(avg_sat >= 3) "yellow" else "red"
      )
    } else {
      valueBox(
        "N/A",
        "Avg Overall Satisfaction",
        icon = icon("star"),
        color = "blue"
      )
    }
  })

  output$avg_temperature <- renderValueBox({
    data <- survey_data()
    if (nrow(data) > 0 && "weather_temp_f" %in% names(data)) {
      avg_temp <- round(mean(data$weather_temp_f, na.rm = TRUE), 1)
      valueBox(
        paste0(avg_temp, "°F"),
        "Avg Temperature",
        icon = icon("temperature-half"),
        color = "orange"
      )
    } else {
      valueBox(
        "N/A",
        "Avg Temperature",
        icon = icon("temperature-half"),
        color = "orange"
      )
    }
  })

  output$rainy_days <- renderValueBox({
    data <- survey_data()
    if (nrow(data) > 0 && "weather_condition" %in% names(data)) {
      rainy <- sum(grepl("rain|drizzle|storm", data$weather_condition, ignore.case = TRUE), na.rm = TRUE)
      valueBox(
        rainy,
        "Rainy Events",
        icon = icon("cloud-rain"),
        color = "light-blue"
      )
    } else {
      valueBox(
        0,
        "Rainy Events",
        icon = icon("cloud-rain"),
        color = "light-blue"
      )
    }
  })

  # Temperature vs Satisfaction scatter plot
  output$temp_satisfaction_plot <- renderPlot({
    data <- survey_data()
    if (nrow(data) > 0 && "weather_temp_f" %in% names(data)) {
      ggplot(data, aes(x = weather_temp_f, y = satisfaction_overall)) +
        geom_point(size = 3, alpha = 0.6, color = "#3498db") +
        geom_smooth(method = "lm", se = TRUE, color = "#e74c3c", linetype = "dashed") +
        labs(x = "Temperature (°F)", y = "Overall Satisfaction",
             title = "Does temperature affect satisfaction?") +
        scale_y_continuous(breaks = 1:5, limits = c(0.5, 5.5)) +
        theme_minimal() +
        theme(plot.title = element_text(hjust = 0.5, face = "bold"))
    } else {
      ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = "No data available", size = 6) +
        theme_void()
    }
  })

  # Weather condition vs Satisfaction boxplot
  output$condition_satisfaction_plot <- renderPlot({
    data <- survey_data()
    if (nrow(data) > 0 && "weather_condition" %in% names(data)) {
      ggplot(data, aes(x = weather_condition, y = satisfaction_overall, fill = weather_condition)) +
        geom_boxplot(alpha = 0.7) +
        geom_jitter(width = 0.2, alpha = 0.5, size = 2) +
        labs(x = "Weather Condition", y = "Overall Satisfaction",
             title = "Satisfaction by weather condition") +
        scale_y_continuous(breaks = 1:5, limits = c(0.5, 5.5)) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1),
              legend.position = "none",
              plot.title = element_text(hjust = 0.5, face = "bold"))
    } else {
      ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = "No data available", size = 6) +
        theme_void()
    }
  })

  # Time series of satisfaction
  output$time_satisfaction_plot <- renderPlot({
    data <- survey_data()
    if (nrow(data) > 0) {
      data$event_date <- as.Date(data$event_date)

      # Reshape data for plotting both satisfaction metrics
      data_long <- data %>%
        select(event_date, satisfaction_overall, satisfaction_organization) %>%
        pivot_longer(cols = c(satisfaction_overall, satisfaction_organization),
                    names_to = "metric", values_to = "score") %>%
        mutate(metric = ifelse(metric == "satisfaction_overall",
                              "Overall Satisfaction",
                              "Organization Satisfaction"))

      ggplot(data_long, aes(x = event_date, y = score, color = metric, group = metric)) +
        geom_line(size = 1.2) +
        geom_point(size = 3) +
        labs(x = "Event Date", y = "Satisfaction Score",
             title = "Satisfaction trends over time",
             color = "Metric") +
        scale_y_continuous(breaks = 1:5, limits = c(0.5, 5.5)) +
        scale_color_manual(values = c("#3498db", "#2ecc71")) +
        theme_minimal() +
        theme(plot.title = element_text(hjust = 0.5, face = "bold"),
              legend.position = "bottom")
    } else {
      ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = "No data available", size = 6) +
        theme_void()
    }
  })

  # Display survey data in admin panel
  output$survey_table <- DT::renderDataTable({
    data <- survey_data()
    if (nrow(data) > 0) {
      # Parse timestamp - handle both datetime strings and Unix epoch
      data$timestamp <- sapply(data$timestamp, function(ts) {
        tryCatch({
          # Check if it's a numeric Unix timestamp
          if (!is.na(suppressWarnings(as.numeric(ts)))) {
            numeric_ts <- as.numeric(ts)
            # If it's a large number, treat as Unix timestamp
            if (numeric_ts > 1000000000) {
              return(format(as.POSIXct(numeric_ts, origin = "1970-01-01"), "%Y-%m-%d %H:%M:%S"))
            }
          }
          # Try parsing as datetime string
          parsed <- as.POSIXct(ts, format = "%Y-%m-%d %H:%M:%S")
          if (!is.na(parsed)) {
            return(format(parsed, "%Y-%m-%d %H:%M:%S"))
          }
          # If all else fails, return as-is
          return(as.character(ts))
        }, error = function(e) {
          return(as.character(ts))
        })
      })
      data
    } else {
      data.frame("No data available" = "Submit some surveys to see data here")
    }
  }, options = list(scrollX = TRUE, pageLength = 25))

  # Download handler for CSV
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("survey_responses_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(survey_data(), file, row.names = FALSE)
    }
  )

  # Load example data
  observeEvent(input$load_example, {
    # Create example data with realistic trends
    # Pattern: Hotter days and rainy days tend to have lower satisfaction
    example_data <- data.frame(
      timestamp = seq(as.POSIXct("2025-06-01 09:00:00"), as.POSIXct("2025-09-30 17:00:00"), length.out = 30),
      student_id = sample(10000:99999, 30),
      event_date = as.character(seq(as.Date("2025-06-01"), as.Date("2025-09-30"), length.out = 30)),
      event_location = sample(c("cookeville", "nashville", "murfreesboro", "knoxville", "memphis"), 30, replace = TRUE),
      satisfaction_overall = c(5, 4, 5, 3, 4, 5, 2, 3, 4, 5, 4, 3, 5, 4, 2, 3, 5, 4, 3, 5, 4, 2, 3, 4, 5, 3, 4, 5, 4, 3),
      satisfaction_organization = c(5, 4, 4, 3, 5, 5, 2, 4, 4, 5, 5, 4, 5, 4, 3, 3, 5, 4, 4, 5, 4, 2, 4, 4, 5, 4, 4, 5, 5, 4),
      weather_temp_f = c(72, 75, 68, 88, 78, 70, 92, 85, 76, 69, 73, 82, 71, 77, 95, 86, 74, 79, 84, 72, 80, 93, 87, 81, 73, 83, 78, 70, 75, 82),
      weather_condition = c("Clear sky", "Partly cloudy", "Clear sky", "Clear sky", "Partly cloudy",
                           "Clear sky", "Clear sky", "Clear sky", "Partly cloudy", "Clear sky",
                           "Clear sky", "Partly cloudy", "Clear sky", "Clear sky", "Clear sky",
                           "Partly cloudy", "Clear sky", "Partly cloudy", "Partly cloudy", "Clear sky",
                           "Partly cloudy", "Clear sky", "Clear sky", "Partly cloudy", "Clear sky",
                           "Rain", "Drizzle", "Clear sky", "Partly cloudy", "Rain"),
      weather_precipitation = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0.15, 0.02, 0, 0, 0.22),
      weather_humidity = c(65, 68, 62, 75, 70, 64, 78, 73, 69, 63, 66, 72, 64, 70, 80, 74, 67, 71, 73, 65, 71, 79, 75, 72, 66, 82, 76, 63, 68, 81),
      weather_wind_speed = c(5.2, 6.1, 4.8, 7.5, 6.3, 5.0, 8.2, 7.1, 6.5, 4.9, 5.5, 6.8, 5.1, 6.4, 8.5, 7.3, 5.8, 6.7, 7.0, 5.3, 6.9, 8.1, 7.4, 6.6, 5.4, 9.2, 7.8, 5.0, 6.2, 8.9),
      stringsAsFactors = FALSE
    )

    write.csv(example_data, csv_file, row.names = FALSE)
    showNotification("Example data loaded successfully! Check out the visualizations.", type = "message")
  })

  # Clear all data
  observeEvent(input$clear_data, {
    showModal(modalDialog(
      title = "Confirm Data Deletion",
      "Are you sure you want to delete ALL survey responses? This action cannot be undone.",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_clear", "Yes, Delete All Data", class = "btn-danger")
      )
    ))
  })

  # Confirm clear data
  observeEvent(input$confirm_clear, {
    if (file.exists(csv_file)) {
      # Create empty dataframe with correct structure
      empty_data <- data.frame(
        timestamp = character(),
        student_id = character(),
        event_date = character(),
        event_location = character(),
        satisfaction_overall = integer(),
        satisfaction_organization = integer(),
        weather_temp_f = numeric(),
        weather_condition = character(),
        weather_precipitation = numeric(),
        weather_humidity = numeric(),
        weather_wind_speed = numeric(),
        stringsAsFactors = FALSE
      )
      write.csv(empty_data, csv_file, row.names = FALSE)
      showNotification("All survey data has been cleared.", type = "warning")
      removeModal()
    }
  })
}

shinyApp(ui = ui, server = server)