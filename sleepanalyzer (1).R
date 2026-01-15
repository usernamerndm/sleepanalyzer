# --- 0. Package Management ---
required_packages <- c("shiny", "RSQLite", "ggplot2", "dplyr", "tidyr", "bslib", "bsicons", "DT", "writexl")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages) > 0) install.packages(new_packages)

library(shiny)
library(RSQLite)
library(ggplot2)
library(dplyr)
library(tidyr) 
library(bslib)
library(bsicons)
library(DT)
library(writexl)

# --- 1. Database Connection ---
con <- dbConnect(RSQLite::SQLite(), "sleep_tracker_v4.sqlite")

dbExecute(con, "
  CREATE TABLE IF NOT EXISTS sleep_logs (
    date TEXT PRIMARY KEY,
    sleep_duration_hrs REAL,
    time_in_bed_hrs REAL,
    sleep_quality INTEGER,
    exercise_mins INTEGER,
    caffeine_cups INTEGER,
    screen_time_hrs REAL,
    sleep_latency_mins INTEGER,
    morning_sun INTEGER,
    wake_up_hour INTEGER
  )
")

# --- 2. UI Design ---
ui <- page_navbar(
  title = "Rest & Rhythm",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#2c3e50"),
  
  header = tags$head(
    tags$style(HTML("
      .insight-card { border-radius: 10px; border-left: 6px solid; margin-bottom: 20px; box-shadow: 0 4px 6px rgba(0,0,0,0.1); }
      .priority-high { border-left-color: #dc3545; background-color: #fff5f5; }
      .priority-mod { border-left-color: #fd7e14; background-color: #fffaf5; }
      .priority-low { border-left-color: #28a745; background-color: #f5fff6; }
      .stats-box { background: #f8f9fa; border-radius: 8px; padding: 15px; text-align: center; border: 1px solid #dee2e6; }
      
      .clinical-header-bg { 
        background: linear-gradient(90deg, #2c3e50 0%, #34495e 100%);
        padding: 12px 15px;
        margin: -1rem -1rem 1rem -1rem; /* Aligns with card edges */
        border-top-left-radius: 0.375rem;
        border-top-right-radius: 0.375rem;
        display: flex;
        align-items: center;
        gap: 10px;
        color: white;
        font-weight: 600;
        text-transform: uppercase;
        letter-spacing: 0.5px;
        border-bottom: 2px solid #3498db;
      }
    "))
  ),
  
  nav_panel("Daily Input",
            layout_sidebar(
              sidebar = sidebar(
                title = "Morning Entry",
                dateInput("date", "Log Date:", value = Sys.Date()),
                numericInput("wake_hour", "Wake Time (Military 0-23):", 7, min=0, max=23),
                checkboxInput("sunlight", "Got 15m Morning Sun?", FALSE),
                sliderInput("latency", "Minutes to fall asleep:", 0, 60, 20),
                hr(),
                sliderInput("duration", "Actual Sleep (Hrs):", 0, 15, 7, step = 0.5),
                sliderInput("bed_time", "Total Time in Bed (Hrs):", 0, 15, 8, step = 0.5),
                sliderInput("quality", "Sleep Quality (1-10):", 1, 10, 7),
                hr(),
                numericInput("caffeine", "Yesterday's Caffeine (Cups):", 0, min=0),
                numericInput("exercise", "Yesterday's Exercise (Mins):", 30, min=0),
                numericInput("screen", "Yesterday's Screen Time (Hrs):", 2, min=0),
                actionButton("save", "Sync Entry", class = "btn-primary w-100 mt-2")
              ),
              layout_column_wrap(
                width = 1/3,
                value_box(title = "Sleep Efficiency", value = textOutput("efficiency_val"), showcase = bs_icon("percent"), theme = "primary"),
                value_box(title = "Circadian Sync", value = textOutput("sun_stat"), showcase = bs_icon("sun"), theme = "warning"),
                value_box(title = "Clinical Status", value = textOutput("clinical_status"), showcase = bs_icon("heart-pulse"), theme = "info")
              ),
              card(
                
                div(class = "clinical-header-bg",
                    bs_icon("activity", size = "1.2em"),
                    "Clinical Efficiency Trend Analysis"
                ),
                plotOutput("efficiencyPlot", height = "250px")
              )
            )
  ),
  
  nav_panel("AI Insights",
            layout_column_wrap(
              width = 1,
              card(
                card_header(bs_icon("cpu"), "Clinical Insight Engine"),
                uiOutput("advanced_ai_ui")
              )
            )
  ),
  
  nav_panel("Cardiac Analysis",
            layout_column_wrap(
              width = 1/2,
              card(
                card_header(bs_icon("lightning"), "Latency Analysis"),
                plotOutput("circadianPlot"),
                card_footer("Comparison of sleep onset speed vs. morning light exposure.")
              ),
              card(
                card_header(bs_icon("heart"), "Cardiac Recovery Explanation"),
                p("Sleep is the only period where the heart can achieve 'parasympathetic dominance.'"),
                tags$ul(
                  tags$li("Morning Sun: Sets the cortisol-melatonin timer."),
                  tags$li("Exercise: Boosts heart rate variability (HRV)."),
                  tags$li("Caffeine: Blocks adenosine, keeping the heart in a 'stressed' state.")
                )
              )
            )
  ),
  
  nav_panel("History & Export", 
            card(
              card_header(
                div(class = "d-flex justify-content-between align-items-center",
                    span(bs_icon("table"), " Historical Data Management"),
                    div(
                      downloadButton("download_csv", "Export CSV", class = "btn-sm"),
                      downloadButton("download_excel", "Export Excel", class = "btn-sm btn-success")
                    )
                )
              ),
              DTOutput("historyTable")
            )
  )
)

# --- 3. Server Logic ---
server <- function(input, output, session) {
  
  refresh_data <- reactiveVal(0)
  
  get_data <- reactive({
    refresh_data()
    df <- dbGetQuery(con, "SELECT * FROM sleep_logs ORDER BY date DESC")
    if(nrow(df) > 0) {
      df$date <- as.Date(df$date)
      df$efficiency <- (df$sleep_duration_hrs / df$time_in_bed_hrs) * 100
      df$efficiency[is.nan(df$efficiency) | is.infinite(df$efficiency)] <- 0
    }
    return(df)
  })
  
  # Save Action
  observeEvent(input$save, {
    dbExecute(con, "INSERT OR REPLACE INTO sleep_logs VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
              list(as.character(input$date), input$duration, input$bed_time, input$quality, 
                   input$exercise, input$caffeine, input$screen, input$latency, 
                   as.integer(input$sunlight), input$wake_hour))
    refresh_data(refresh_data() + 1)
    showNotification("Bio-data Synced Successfully")
  })
  
  # Delete Logic
  observeEvent(input$delete_row, {
    dbExecute(con, "DELETE FROM sleep_logs WHERE date = ?", list(input$delete_row))
    refresh_data(refresh_data() + 1)
    showNotification("Record Deleted", type = "warning")
  })
  
  # Edit Logic
  observeEvent(input$edit_row, {
    row_to_edit <- dbGetQuery(con, "SELECT * FROM sleep_logs WHERE date = ?", list(input$edit_row))
    
    showModal(modalDialog(
      title = paste("Edit Entry for", row_to_edit$date),
      numericInput("edit_duration", "Sleep Duration (Hrs):", row_to_edit$sleep_duration_hrs, step = 0.5),
      sliderInput("edit_quality", "Sleep Quality (1-10):", 1, 10, row_to_edit$sleep_quality),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("save_edit", "Confirm Changes", class = "btn-primary")
      )
    ))
    
    observeEvent(input$save_edit, {
      dbExecute(con, "UPDATE sleep_logs SET sleep_duration_hrs = ?, sleep_quality = ? WHERE date = ?",
                list(input$edit_duration, input$edit_quality, row_to_edit$date))
      removeModal()
      refresh_data(refresh_data() + 1)
      showNotification("Record Updated Successfully")
    }, once = TRUE)
  })
  
  # Export Handlers
  output$download_csv <- downloadHandler(
    filename = function() { paste0("Sleep_Data_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(get_data(), file, row.names = FALSE) }
  )
  
  output$download_excel <- downloadHandler(
    filename = function() { paste0("Sleep_Data_", Sys.Date(), ".xlsx") },
    content = function(file) { writexl::write_xlsx(get_data(), file) }
  )
  
  # Full AI Insight Engine Logic
  output$advanced_ai_ui <- renderUI({
    df <- get_data()
    if(nrow(df) < 5) return(div(class="p-4 text-center", h5("Insufficient Data"), p("Log 5+ days to activate Advanced Clinical Analysis.")))
    
    avg_eff <- mean(df$efficiency)
    avg_lat <- mean(df$sleep_latency_mins)
    sun_lat <- mean(df$sleep_latency_mins[df$morning_sun == 1], na.rm=T)
    no_sun_lat <- mean(df$sleep_latency_mins[df$morning_sun == 0], na.rm=T)
    caffeine_cor <- cor(df$caffeine_cups, df$sleep_quality, use="complete.obs")
    
    recent_df <- head(df, 7)
    sleep_debt <- sum(7.5 - recent_df$sleep_duration_hrs)
    
    insights <- list()
    
    # Debt Insight
    if(sleep_debt > 5) {
      insights[[1]] <- div(class="insight-card priority-high p-4",
                           h5(bs_icon("exclamation-octagon"), "High Accumulation of Sleep Debt"),
                           p(paste0("You have a deficit of ", round(sleep_debt, 1), " hours this week.")),
                           tags$small("Action: Prioritize a recovery night with 8+ hours of sleep."))
    }
    
    # Sun Insight
    if(!is.na(sun_lat) && !is.na(no_sun_lat) && sun_lat < no_sun_lat) {
      diff <- round(no_sun_lat - sun_lat)
      insights[[2]] <- div(class="insight-card priority-low p-4",
                           h5(bs_icon("sun"), "Strong Circadian Response"),
                           p(paste0("Sunlight reduces your fall-asleep time by ", diff, " minutes.")),
                           tags$small("Action: Keep getting sun within 30 mins of waking."))
    }
    
    # Caffeine Insight
    if(!is.na(caffeine_cor) && caffeine_cor < -0.4) {
      insights[[3]] <- div(class="insight-card priority-mod p-4",
                           h5(bs_icon("cup-hot"), "Caffeine Conflict Detected"),
                           p("Caffeine is correlating with lower sleep quality in your logs."),
                           tags$small("Action: Try a 10:00 AM caffeine cutoff for 3 days."))
    }
    
    # General Stats
    insights[[length(insights) + 1]] <- layout_column_wrap(
      width = 1/2,
      div(class="stats-box", h6("Avg Efficiency"), h3(paste0(round(avg_eff, 1), "%")), p("Target: >85%")),
      div(class="stats-box", h6("Onset Latency"), h3(paste0(round(avg_lat, 1), "m")), p("Target: 15-20m"))
    )
    
    tagList(insights)
  })
  
  # History Table with Action Buttons
  output$historyTable <- renderDT({
    df <- get_data()
    req(nrow(df) > 0)
    df$actions <- paste0(
      '<div class="btn-group">',
      '<button class="btn btn-outline-primary btn-sm" onclick="Shiny.setInputValue(\'edit_row\', \'', df$date, '\', {priority: \'event\'})">Edit</button>',
      '<button class="btn btn-outline-danger btn-sm" onclick="Shiny.setInputValue(\'delete_row\', \'', df$date, '\', {priority: \'event\'})">Del</button>',
      '</div>'
    )
    datatable(df, escape = FALSE, selection = 'none', options = list(pageLength = 10, autoWidth = TRUE))
  })
  
  # Graphs & Values
  output$circadianPlot <- renderPlot({
    df <- get_data(); req(nrow(df) > 0)
    ggplot(df, aes(x=factor(morning_sun), y=sleep_latency_mins, fill=factor(morning_sun))) +
      geom_boxplot(alpha=0.6) + geom_jitter(width=0.1) +
      scale_fill_manual(values=c("#bdc3c7", "#f1c40f"), labels=c("No Sun", "Morning Sun"), name="") +
      theme_minimal() + labs(x="", y="Mins to Fall Asleep")
  })
  
  output$efficiencyPlot <- renderPlot({
    df <- get_data(); req(nrow(df) > 0)
    ggplot(df, aes(x=date, y=efficiency)) + geom_line(color="#2c3e50", size=1) + 
      geom_hline(yintercept = 85, color="red", linetype="dashed") + 
      theme_minimal() + labs(y="Efficiency %", x="Date")
  })
  
  output$efficiency_val <- renderText({
    df <- get_data(); if(nrow(df)==0) return("N/A")
    paste0(round(mean(df$efficiency), 1), "%")
  })
  
  output$sun_stat <- renderText({
    df <- get_data(); if(nrow(df)==0) return("N/A")
    paste0(round(mean(df$morning_sun)*100), "%")
  })
  
  output$clinical_status <- renderText({
    df <- get_data(); if(nrow(df)==0) return("N/A")
    if(mean(df$efficiency) >= 85) "Optimal" else "Below Target"
  })
}

shinyApp(ui, server)