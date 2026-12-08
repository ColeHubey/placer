library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(glue)
library(leaflet)
library(lubridate)
library(hanoverbase)
library(tigris)
library(sf)
library(DT)

source("Unbroken.R")
source("Chautauqua.R")
source("Regatta.R")
source("SSCB.R")
source("AllEvents.R")
source("Correlation.R")
source("Radar.R")

# ////////////////////////////////////////////////////////////////////////////
# UI
# ////////////////////////////////////////////////////////////////////////////

ui <- dashboardPage(
  skin = "red",
  
  dashboardHeader(title = "Tabs"),
  
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("Events", tabName = "events"),
      menuItem("Compared", tabName = "compared"),
      menuItem("Correlation", tabName = "correlation"),
      menuItem("Radar Charts", tabName = "radar")
    )
  ),
  dashboardBody(
    tabItems(
      # //////////////////////////////////////////////////////////////////////
      # Events Tab
      # //////////////////////////////////////////////////////////////////////
      tabItem(
        tabName = "events",
        fluidRow(
          box(
            width = 3,
            sliderInput(
              "top_n",
              "Top N Cities",
              min = 5,
              max = 25,
              value = 10
            ),
            selectizeInput(
              "city_ranks",
              "Show Ranks",
              choices = setNames(1:25, paste("Rank", 1:25)),
              selected = 1:10,
              multiple = TRUE
            ),
            checkboxInput(
              "show_lm",
              "Add Linear Model",
              value = FALSE
            ),
            tags$hr(),
            h4("Notes"),
            tags$ul(
              tags$li("Top N selects the highest-ranked cities based on the most recent year of data."),
              tags$li("Show Ranks allows specific city ranks to be included or excluded from the analysis."),
              tags$li("Net Gain is the difference between the first and most recent year of available data."),
              tags$li("Visitors/Year is the slope of a linear trend line and estimates the average annual increase or decrease in visitors."),
              tags$li("Growth %/Year measures the average annual percentage change in visitors."),
              tags$li("Trend Strength (R²) measures how consistently a city follows a linear trend. Values closer to 1 indicate a more stable and predictable trend."),
              tags$li("The Linear Model checkbox option shows the estimated trend for each city."),
              tags$li("The chart uses a logarithmic y-axis, making it easier to compare cities with heavily differing attendance.")
            )
          ),
          box(
            width = 9,
            tabsetPanel(
              tabPanel(
                "Unbroken",
                plotOutput("unbroken_plot"),
                tableOutput("unbroken_table")
              ),
              tabPanel(
                "SSCB",
                plotOutput("sscb_plot"),
                tableOutput("sscb_table")
              ),
              tabPanel(
                "Regatta",
                plotOutput("regatta_plot"),
                tableOutput("regatta_table")
              ),
              tabPanel(
                "Chautauqua",
                plotOutput("chautauqua_plot"),
                tableOutput("chautauqua_table")
              )
            )
          )
        )
      ),
      
      # //////////////////////////////////////////////////////////////////////
      # Compared Tab
      # //////////////////////////////////////////////////////////////////////
      
      tabItem(
        tabName = "compared",
        fluidRow(
          box(
            width = 3,
            sliderInput(
              "compare_top_n",
              "Top N Cities",
              min = 1,
              max = 25,
              value = 10,
              step = 1
            ),
            checkboxGroupInput(
              "compare_years",
              "Years",
              choices = c(
                "2024" = 2024,
                "2025" = 2025,
                "2026" = 2026
              ),
              selected = 2024
            ),
            checkboxGroupInput(
              "compare_events",
              "Events",
              choices = c(
                "Chautauqua",
                "Regatta",
                "SSCB",
                "Unbroken"
              ),
              selected = c(
                "Chautauqua",
                "Regatta",
                "SSCB"
              )
            ),
            checkboxInput(
              "show_pct",
              "Show Percentages",
              value = FALSE
            ),
            tags$hr(),
            h4("Notes"),
            p("Compare the top cities across multiple events and years."),
            p("Cities highlighted in yellow appear in only one selected year's Top N list."),
            p("Use multiple years to identify cities that entered or left the rankings over time."),
            p("Enable 'Show Percentages' to include the percentage contribution from each city.")
          ),
          box(
            width = 9,
            conditionalPanel(
              condition = "input.compare_years.includes('2024')",
              h3("2024"),
              DTOutput("all2024_table")
            ),
            conditionalPanel(
              condition = "input.compare_years.includes('2025')",
              h3("2025"),
              DTOutput("all2025_table")
            ),
            conditionalPanel(
              condition = "input.compare_years.includes('2026')",
              h3("2026"),
              DTOutput("all2026_table")
            )
          )
        )
      ),
      # //////////////////////////////////////////////////////////////////////
      # Correlation Tab
      # //////////////////////////////////////////////////////////////////////
      tabItem(
        tabName = "correlation",
        fluidRow(
          box(
            width = 3,
            selectInput(
              "corr_event1",
              "First Event",
              choices = c(
                "Chautauqua",
                "Regatta",
                "SSCB",
                "Unbroken"
              )
            ),
            selectInput(
              "corr_event2",
              "Second Event",
              choices = c(
                "Chautauqua",
                "Regatta",
                "SSCB",
                "Unbroken"
              ),
              selected = "Regatta"
            ),
            selectInput(
              "corr_year",
              "Year",
              choices = c(2024, 2025, 2026),
              selected = 2026
            ),
            
            tags$hr(),
            
            h4("Notes"),
            tags$ul(
              tags$li("Correlation measures the strength of the relationship between city attendance in two events."),
              tags$li("Values near 1 indicate a strong positive relationship."),
              tags$li("Values near 0 indicate little or no relationship."),
              tags$li("Values near -1 indicate an inverse relationship."),
              tags$li("Each point represents a city appearing in both events."),
              tags$li("Madison and Hanover have been taken out as they were heavy outliers in every graph and skewing the results.")
            )
          ),
          box(
            width = 9,
            plotOutput("correlation_plot"),
            verbatimTextOutput("correlation_text")
          )
        )
      ), 
      # //////////////////////////////////////////////////////////////////////
      # Radar Tab
      # //////////////////////////////////////////////////////////////////////
      tabItem(
        tabName = "radar",
        fluidRow(
          box(
            width = 3,
            selectInput(
              "radar_year",
              "Year",
              choices = 2022:2026,
              selected = 2026
            ),
            selectizeInput(
              "radar_city1",
              "City 1",
              choices = NULL,
              multiple = FALSE,
              options = list(
                create = FALSE,
                placeholder = "Type any city..."
              )
            ),
            selectizeInput(
              "radar_city2",
              "City 2",
              choices = NULL,
              multiple = FALSE,
              options = list(
                create = FALSE,
                placeholder = "Type any city..."
              )
            ),
            tags$hr(),
            
            h4("Notes"),
            tags$ul(
              tags$li("Each radar chart shows a city's event profile for the selected year."),
              tags$li("Radar charts highlight the relative strengths of events within a city."),
              tags$li("Each city's strongest event is scaled to 100 for easier comparison."),
              tags$li("Charts should be compared by shape, not area."),
              tags$li("Cities with similar shapes tend to have similar attendance patterns across events."),
              tags$li("A dominant spike suggests the city primarily contributes visitors to one event."),
              tags$li("A more circular shape indicates attendance is distributed across multiple events."),
              tags$li("Events that were not held in a selected year are displayed as 0."),
              tags$li("The two charts can be used to compare how different cities participate across events.")
            )
          ),
          column(
            width = 6,
            box(
              width = 12,
              plotOutput("radar_plot1")
            )
          ),
          
          column(
            width = 6,
            box(
              width = 12,
              plotOutput("radar_plot2")
            )
          )
        )
      )
    )
  )
)

# ////////////////////////////////////////////////////////////////////////////
# Server
# ////////////////////////////////////////////////////////////////////////////

server <- function(input, output, session) {
  
  observe({
    updateSelectizeInput(
      session,
      "city_ranks",
      choices = setNames(
        seq_len(input$top_n),
        paste("Rank", seq_len(input$top_n))
      ),
      selected = seq_len(input$top_n)
    )
  })
  
  output$unbroken_plot <- renderPlot({
    unbroken_plot(
      show_lm = input$show_lm,
      top_n = input$top_n,
      ranks = as.numeric(input$city_ranks)
    )
  })
  
  output$sscb_plot <- renderPlot({
    SSCB_plot(
      show_lm = input$show_lm,
      top_n = input$top_n,
      ranks = as.numeric(input$city_ranks)
    )
  })
  
  output$regatta_plot <- renderPlot({
    regatta_plot(
      show_lm = input$show_lm,
      top_n = input$top_n,
      ranks = as.numeric(input$city_ranks)
    )
  })
  
  output$chautauqua_plot <- renderPlot({
    chautauqua_plot(
      show_lm = input$show_lm,
      top_n = input$top_n,
      ranks = as.numeric(input$city_ranks)
    )
  })
  
  output$unbroken_table <- renderTable({
    unbroken_numbers(
      top_n = input$top_n,
      ranks = as.numeric(input$city_ranks)
    )
  })
  
  output$sscb_table <- renderTable({
    SSCB_numbers(
      top_n = input$top_n,
      ranks = as.numeric(input$city_ranks)
    )
  })
  
  output$regatta_table <- renderTable({
    regatta_numbers(
      top_n = input$top_n,
      ranks = as.numeric(input$city_ranks)
    )
  })
  
  output$chautauqua_table <- renderTable({
    chautauqua_numbers(
      top_n = input$top_n,
      ranks = as.numeric(input$city_ranks)
    )
  })
  
  comparison_tables <- reactive({
    years <- as.numeric(input$compare_years)
    lapply(setNames(years, years), function(year) {
      
      events <- if(year == 2024) {
        intersect(
          c("Chautauqua", "Regatta", "SSCB"),
          input$compare_events
        )
      } else {
        intersect(
          c("Chautauqua", "Regatta", "SSCB", "Unbroken"),
          input$compare_events
        )
      }
      
      build_event_table(
        year = year,
        events = events,
        top_n = input$compare_top_n
      )
    })
    
  })
  
  unique_cities <- reactive({
    if (length(input$compare_years) <= 1) {
      return(character(0))
    }
    
    tables <- comparison_tables()
    
    cities <- bind_rows(tables)$City
    city_counts <- table(cities)
    
    names(
      city_counts[
        city_counts == 1
      ]
    )
  })
  
  render_comparison_table <- function(year) {
    renderDT({
      req(as.character(year) %in% names(comparison_tables()))
      
      df <- comparison_tables()[[as.character(year)]]
      
      if (!input$show_pct) {
        df <- df %>%
          select(-ends_with("Pct"))
      }
      
      df$UniqueCity <- df$City %in% unique_cities()
      
      datatable(
        df,
        rownames = FALSE,
        options = list(
          pageLength = 25,
          dom = "t",
          columnDefs = list(
            list(
              visible = FALSE,
              targets = which(names(df) == "UniqueCity") - 1
            )
          )
        )
      ) %>%
        formatStyle(
          "UniqueCity",
          target = "row",
          backgroundColor = styleEqual(
            TRUE,
            "#FFF59D"
          )
        )
    })
  }
  output$all2024_table <- render_comparison_table(2024)
  output$all2025_table <- render_comparison_table(2025)
  output$all2026_table <- render_comparison_table(2026)
  
  output$correlation_plot <- renderPlot({
      correlation_plot(
        input$corr_year,
        input$corr_event1,
        input$corr_event2
      )
  })

  output$correlation_text <- renderText({
    paste(
      "Correlation:",
      round(
        correlation_value(
          year = input$corr_year,
          event1 = input$corr_event1,
          event2 = input$corr_event2
        ),
        3
      )
    )
  })
  
  observe({
    
    files <- c(
      "data/SpecificEvents/Event Visitors By Origin SSCB 2022 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin SSCB 2023 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin Chautauqua 2024 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin Regatta 2024 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin SSCB 2024 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin Chautauqua 2025 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin Regatta 2025 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin SSCB 2025 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin Unbroken 2025 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin Chautauqua 2026 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin Regatta 2026 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin SSCB 2026 zcta.csv",
      "data/SpecificEvents/Event Visitors By Origin Unbroken 2026 zcta.csv"
    )
    
    all_cities <- bind_rows(
      lapply(files, function(file) {
        
        if (!file.exists(file)) {
          return(NULL)
        }
        
        read_csv(
          file,
          show_col_types = FALSE
        ) %>%
          select(City)
        
      })
    ) %>%
      pull(City) %>%
      unique() %>%
      sort()
    
    top_cities <- build_event_table(
      year = as.numeric(input$radar_year),
      events = c(
        "Chautauqua",
        "Regatta",
        "SSCB",
        "Unbroken"
      ),
      top_n = 25
    ) %>%
      pull(City)
    
    cities <- c(
      top_cities,
      setdiff(all_cities, top_cities)
    )
    
    updateSelectizeInput(
      session,
      "radar_city1",
      choices = cities,
      server = FALSE
    )
    
    updateSelectizeInput(
      session,
      "radar_city2",
      choices = cities,
      server = FALSE
    )
    
  })
  
  output$radar_plot1 <- renderPlot({
    req(input$radar_city1)
    radar_plot(
      year = input$radar_year,
      city = input$radar_city1
    )
  })
  
  output$radar_plot2 <- renderPlot({
    req(input$radar_city2)
    radar_plot(
      year = input$radar_year,
      city = input$radar_city2
    )
  })
}

# ////////////////////////////////////////////////////////////////////////////
# Run App
# ////////////////////////////////////////////////////////////////////////////

shinyApp(
  ui = ui,
  server = server
)