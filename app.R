# -----------------------------------------------------------------------------
# STA 404 Final Project - Shiny App
# Are National Parks Getting Overcrowded? U.S. National Park Visitation, 1979-2025
# Author: Isabelle Hennessy
#
# This app lets users explore National Park visitation data through a README tab
# and four interactive visualizations:
#   1. Map             - where visitors go
#   2. Trends          - how visits changed over time
#   3. Seasonality     - which months are busiest
#   4. Fastest Growing - which parks grew the most
#
# Data: park_data.RData (created by data_prep.R), which contains
#   - park_monthly: one row per park per month
#   - park_yearly: one row per park per year
#
# To run: keep app.R and park_data.RData in the same folder, then click
# "Run App" in RStudio
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Load Packages
# -----------------------------------------------------------------------------
library(shiny)   # builds the web app
library(bslib)   # page_navbar(), cards, sidebars, and the app theme
library(dplyr)   # data filtering and summarizing
library(ggplot2) # static charts 
library(leaflet) # interactive map
library(plotly)  # interactive charts with hover tooltips
library(scales)  # nice number labels (commas, percents)

# -----------------------------------------------------------------------------
# Load Data
# -----------------------------------------------------------------------------
# park_data.RData contains two data frames: park_monthly and park_yearly
load("park_data.RData")

# Add shorter park names for menus and labels
# (e.g. "Yellowstone National Park" -> "Yellowstone")
# sub removes " National Park" and anything after it
park_yearly <- park_yearly %>% mutate(ShortName = sub(" National Park.*", "", ParkName))
park_monthly <- park_monthly %>% mutate(ShortName = sub(" National Park.*", "", ParkName))

# -----------------------------------------------------------------------------
# Choices for the input widgets
# -----------------------------------------------------------------------------
# The names on the left are what users see in the menus;
# the values on the right are the column names used in the code
measure_choices <- c("Recreation Visits"   = "RecreationVisits",
                     "Tent campers"        = "TentCampers",
                     "RV campers"          = "RVCampers",
                     "Backcountry campers" = "Backcountry")

# turns a column name back into its readable label
# (e.g. "TentCampers" -> "Tent campers" for titles and popups)
measure_name <- function(code) names(measure_choices)[measure_choices == code]

# Region menu: "All regions" first, then each region in alphabetical order
region_choices <- c("All regions", sort(unique(park_yearly$Region)))

# Park menu for the Trends tab, in alphabetical order
park_choices <- sort(unique(park_yearly$ShortName))

# First and last years in the data, used for year sliders and menus
year_min <- min(park_yearly$Year)
year_max <- max(park_yearly$Year)

# -----------------------------------------------------------------------------
# Colors and shared chart style
# -----------------------------------------------------------------------------
# Greens match the HW4 static charts I created
green_dark <- "#1B4332"
green_mid <- "#40916C"

# Color palette for comparing 5 parks on the Trends tab: forest green, sky blue,
# sand, rose, indigo
park_colors <- c("#117733", "#88CCEE", "#DDCC77", "#CC6677", "#332288")

# Shared ggplot theme so every chart has the same look:
# bold left-aligned title, gray supporting text, minimal gridlines
theme_parks <- function() {
  theme_minimal(base_size = 18) +
    theme(plot.title.position = "plot",
          plot.title = element_text(face = "bold", size = 22),
          plot.subtitle = element_text(color = "gray40", size = 16),
          plot.caption = element_text(color = "gray50", size = 13), 
          axis.title = element_text(color = "gray40"),
          axis.text = element_text(color = "gray40"),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(color = "gray92"))
}

# Keeps only the chosen region, or all rows if "All regions" is selected.
# Used by the Map, Seasonality, and Fastest Growing tabs.
filter_region <- function(df, region) {
  if(region == "All regions") df else filter(df, Region == region)
}

# -----------------------------------------------------------------------------
# User interface (UI): what the user sees
# -----------------------------------------------------------------------------
# page_navbar() creates a navigation bar with one tab per nav_panel()
ui <- page_navbar(
  title = "Are National Parks Getting Overcrowded?",
  theme = bs_theme(
    version = 5, 
    bg = "#FAF8F2",                            # off-white background
    fg = "#2B2B2B",                            # dark gray text
    primary = "#2D6A4F",                       # green buttons, sliders, links
    "navbar-bg" = "#1B4332",                   # dark green navigation bar
    base_font = font_google("Lato"),           # body font
    heading_font = font_google("Oswald") # heading font
    ),
  
  # ---------- README Tab ----------
  # Overview of the app, what each tab shows, data sources, and notes
  nav_panel("README",

    # three highlight boxes with main numbers from the story
    layout_columns(
      value_box(title = "National Parks", value = "63",
                p("monthly visits from 1979 to 2025"), theme = "primary"),
      value_box(title = "Record Year", value = "94.3M visits",
                p("in 2024, after the 2020 COVID-19 dip"), theme = "primary"),
      value_box(title = "Glacier in July + August", value = "~48%",
                p("of the park's 2024 visitors"), theme = "primary")
    ),

    # overview and key findings side by side
    layout_columns(
      card(
        card_header("About This App"),
        p("This app explores whether America's National Parks are becoming overcrowded. It
          uses monthly visitation data for all 63 U.S. National Parks from 1979 to 2025
          to look at how many people visit, where they go, and when they arrive."),
        tags$ul(
          tags$li(strong("Map: "), "where visitors go. Circle size shows visits for the chosen year, visit type, and region."),
          tags$li(strong("Trends: "), "how visits changed over time for up to 5 parks, including the 2020 COVID-19 dip."),
          tags$li(strong("Seasonality: "), "which months bring the crowds at the most-visited parks."),
          tags$li(strong("Fastest Growing: "), "which parks grew the most between any two years.")
        )
      ),
      card(
        card_header("Key Findings"),
        tags$ul(
          tags$li("Visits grew for decades, dropped sharply in 2020, then bounced back to a record in 2024."),
          tags$li("Northern parks like Glacier and Yellowstone get most of their visitors in July and August."),
          tags$li("Desert parks like Joshua Tree show the opposite pattern and are busiest in winter and spring.")
        )
      )
    ),

    # data sources and notes
    card(
      card_header("Data Sources and Notes"),
      tags$ul(
        tags$li("National Park Service. NPS Visitor Use Statistics Data Package, 2025. ",
                a("Data.gov", href = "https://catalog.data.gov/dataset/nps-visitor-use-statistics-data-package-2025",
                  target = "_blank")),
        tags$li("National Park Service. Administrative Boundaries Centroids of National Park System Units. ",
                a("Data.gov", href = "https://catalog.data.gov/dataset/administrative-boundaries-centroids-of-national-park-system-units",
                  target = "_blank")),
        tags$li("Negative correction values in the raw data were set to 0."),
        tags$li("New River Gorge became a National Park in 2020 and was added by its park code,
                since the location file still lists it as a National Preserve."),
        tags$li("Chiricahua became the 64th National Park in October 2026, after this
                data was published, so it is not included."),
        tags$li("Regions are the National Park Service regions listed in the location file.")
      )
    )
  ),
  # ---------- Map Tab ----------
  # Inputs: year, visit type, region
  # Outputs: leaflet map with one circle per park, sized by visits
  nav_panel("Map",
    layout_sidebar(
      sidebar = sidebar(width = 275,
        # sep = "" stops the slider from showing years as "2,024"
        sliderInput("map_year", "Year", min = year_min, max = year_max, 
                    value = year_max, step = 1, sep = ""),
        selectInput("map_measure", "Visit type", choices = measure_choices, selected = "RecreationVisits"),
        selectInput("map_region", "Region", choices = region_choices, selected = "All regions"),
        helpText("Circle size shows the number of visits. Hover for the park name, click for details.")
      ),
      card(
        card_header(textOutput("map_title")),    # title changes with the inputs
        leafletOutput("park_map", height = 550) # the map
      )
    )
  ),
  
  # ---------- Trends Tab ----------
  # Inputs: parks to compare, year range, total vs. growth index
  # Output: interactive line chart (plotly) with hover tooltips
  nav_panel("Trends",
    layout_sidebar(
      sidebar = sidebar(width = 275,
        # multiple = TRUE lets users pick several parks; maxItems limits it to 5
        # so the chart stays readable and each park gets its own color
        selectizeInput("trend_parks", "Parks (up to 5)", choices = park_choices,
                       selected = c("Glacier", "Great Smoky Mountains", "Grand Canyon"), 
                       multiple = TRUE, 
                       options = list(maxItems = 5, 
                                      plugins = list("remove_button"),
                                      placeholder = "Type or choose parks...")),
        # a slider with two values creates a year range
        sliderInput("trend_years", "Years", min = year_min, max = year_max, 
                    value = c(year_min, year_max), step = 1, sep = ""),
        # the growth index lets parks of very different sizes be compared fairly
        radioButtons("trend_scale", "Show", 
                     choices = c("Total visits" = "total",
                                 "Growth index (first year = 100)" = "index"), 
                     selected = "total"),
        helpText("Choose up to 5 parks to see their visits over time (click x to remove one).
                 Hover over a point for exact values. The gray band marks 2020 (COVID-19 closures).")
      ), 
      card(
        card_header(textOutput("trend_title")), # title changes with the years
        plotlyOutput("trend_plot", height = 550)
      )
    )
  ),
  
  # ---------- Seasonality Tab ----------
  # Inputs: year, region, number of parks
  # Output: heatmap of each park's share of yearly visits by month
  nav_panel("Seasonality",
    layout_sidebar(
      sidebar = sidebar(width = 275,
        # years listed newest first so recent years are easy to find
        selectInput("season_year", "Year", choices = year_max:year_min, selected = 2024),
        selectInput("season_region", "Region", choices = region_choices, selected = "All regions"),
        sliderInput("season_n", "Number of parks (most visited)", min = 5, max = 20,
                    value = 15, step = 1),
        helpText("Darker green = a bigger share of that park's yearly visits.
                 Parks are sorted from most to least summer-heavy.")
      ), 
      card(
        card_header(textOutput("season_title")), # title changes with the year
        plotlyOutput("season_plot", height = 600))
    )
  ),
  
  # ---------- Fastest Growing Tab ----------
  # Inputs: start year, end year, region, number of parks
  # Output: bar chart of percent change in visits between the two years
  nav_panel("Fastest Growing",
    layout_sidebar(
      sidebar = sidebar(width = 275,
        selectInput("grow_start", "Start Year", choices = year_min:year_max, selected = 2014),
        selectInput("grow_end", "End year", choices = year_min:year_max, selected = 2024),
        selectInput("grow_region", "Region", choices = region_choices, selected = "All regions"), 
        sliderInput("grow_n", "Number of parks", min = 5, max = 20, value = 10, step = 1),
        helpText("Percent change in recreation visits between the two years.
                 Parks with no visits in the start year are left out.")
      ),
      card(
        card_header(textOutput("grow_title")), # title changes with the years
        plotlyOutput("grow_plot", height = 600))
    )
  )
)

# -----------------------------------------------------------------------------
# Server: builds the outputs from the user's inputs
# -----------------------------------------------------------------------------
# Every render function below re-runs automatically when one of the 
# inputs it uses (input$...) changes. 
server <- function(input, output, session) {
  # ---------- Map Tab ----------
  
  # Card title, e.g. "Recreation visits by park, 2025 (All regions)"
  output$map_title <- renderText({
    paste0(measure_name(input$map_measure), " by park, ", input$map_year,
           " (", input$map_region, ")")
  })
  
  # The leaflet map
  output$park_map <- renderLeaflet({
    # parks for the chosen year and region
    map_data <- park_yearly %>%
      filter(Year == input$map_year) %>%
      filter_region(input$map_region)
    
    # message if no parks match the selection
    validate(need(nrow(map_data) > 0, "No parks match this selection. Try another year or region."))
    
    # copy the chosen visit type into a column called "value"
    map_data$value <- map_data[[input$map_measure]]
    
    # message if no park has any visits of this type
    validate(need(max(map_data$value) > 0, "No visits of this type for this year and region. Try another selection."))
    
    # circle size: square root so the circle's area matches visits
    map_data$radius <- 3 + 27 * sqrt(map_data$value / max(map_data$value))
    
    park_map <- leaflet(map_data) %>%
      addTiles() %>% # default background map
      addCircleMarkers(lng = ~lon, lat = ~lat, radius = ~radius, 
                       color = "white", weight = 1, 
                       fillColor = green_dark, fillOpacity = 0.6,
                       label = ~ShortName, # shown on hover
                       popup = ~paste0("<b>", ShortName,"</b><br>", State, " (", Region, ")<br>",
                                       measure_name(input$map_measure), ": ", comma(value))) # shown on click
    
    # Zoom in on the lower 48 states when showing all regions
    # (for one region, the map zooms to fit those parks automatically)
    if(input$map_region == "All regions") {
      park_map <- park_map %>% setView(lng = -98.5, lat = 39.8, zoom = 4)
    }
    
    park_map # show the map
  })
  
  # ---------- Trends Tab ----------
  output$trend_plot <- renderPlotly({
    # message until at least one park is chosen
    validate(need(length(input$trend_parks) > 0, "Choose at least one park to see its visits over time."))
    
    # yearly visits for the chosen parks and years
    trend_data <- park_yearly %>%
      filter(ShortName %in% input$trend_parks,
             Year >= input$trend_years[1], 
             Year <= input$trend_years[2])
    
    # total visits, or growth index (each park's first year with visits = 100)
    if (input$trend_scale == "index") {
      trend_data <- trend_data %>%
        group_by(ShortName) %>%
        mutate(Value = RecreationVisits / first(RecreationVisits[RecreationVisits >0]) * 100) %>%
        ungroup()
      y_label <- "Growth index (first year = 100)"
    } else {
      trend_data$Value <- trend_data$RecreationVisits
      y_label <- "Recreation visits"
    }
    
    trend <- ggplot(trend_data, aes(x = Year, y = Value, color = ShortName, 
                                    group = ShortName, # keeps one line per park
                                    text = paste0(ShortName, "<br>", Year, ": ", comma(round(Value)))))
    
    # gray band for 2020 if it is in chosen years
    if (input$trend_years[1] <= 2020 & input$trend_years[2] >= 2020) {
      trend <- trend + annotate("rect", xmin = 2019.5, xmax = 2020.5, 
                        ymin = 0, ymax = max(trend_data$Value, na.rm = TRUE),
                        fill = "gray90")
    }
    
    trend <- trend +
      geom_line(linewidth = 1) +
      geom_point(size = 1.5) +
      scale_color_manual(values = park_colors) +
      scale_y_continuous(labels = label_comma()) +
      labs(x = "Year", y = y_label, color = "Park") +
      theme_parks()
    
    ggplotly(trend, tooltip = "text") %>% # show hover text
      layout(legend = list(orientation = "h", y = -0.2)) # legend below the chart
  })
  
  # trend card title
  output$trend_title <- renderText({
    # wording changes based on input
    if(input$trend_scale == "index") {
      shown <- "Growth Index (first year = 100)"
    } else {
      shown <- "Total Recreation Visits"
    }
    
    # joins chosen parks into one line
    parks <- paste(input$trend_parks, collapse = ", ")
    
    paste0(shown, ", ", input$trend_years[1], " to ", input$trend_years[2], ": ", parks)
  })
  
  # seasonality card title
  output$season_title <- renderText({
    paste0("Share of Each Park's Recreation Visits by Month, ", input$season_year, 
          " (", input$season_region, ")")
  })
  
  # fastest growing card title
  output$grow_title <- renderText({
    paste0("Percent Change in Recreation Visits, ", input$grow_start, " to ", input$grow_end,
          " (", input$grow_region, ")")
  })
  
  # ---------- Seasonality Tab ----------
  output$season_plot <- renderPlotly({
    # most-visited parks in the chosen year and region
    top_parks <- park_yearly %>%
      filter(Year == input$season_year, RecreationVisits > 0 ) %>%
      filter_region(input$season_region) %>%
      arrange(desc(RecreationVisits)) %>%
      head(input$season_n)
    
    # message if no parks have visits for this year and region
    validate(need(nrow(top_parks) > 0, "No parks have visits for this year and region. Try another selection."))
    
    # monthly visits as a share of each park's yearly total
    season <- park_monthly %>%
      filter(Year == input$season_year, UnitCode %in% top_parks$UnitCode) %>%
      group_by(ShortName) %>%
      mutate(Share = RecreationVisits / sum(RecreationVisits)) %>%
      ungroup()
    
    # order parks from most to least busy during summer (Jun-Aug)
    park_order <- season %>%
      group_by(ShortName) %>%
      summarise(Summer = sum(ifelse(Month %in% 6:8, Share, 0)))
    
    season <- season %>%
      left_join(park_order, by = "ShortName")
    
    season_chart <- ggplot(season, aes(x = Month, y = reorder(ShortName, Summer), fill = Share,
                                       text = paste0(ShortName, "<br>", month.abb[Month], ": ",
                                                     percent(Share, accuracy = 1), " of the year's visits<br>",
                                                     comma(RecreationVisits), " visits"))) +
      geom_tile(color = "white", linewidth = 0.8) +
      scale_fill_gradientn(colors = c("#F1F7F3", "#95D5B2", "#40916C", "#1B4332"),
                           labels = label_percent(), name = "Share of\nyear's visits") +
      scale_x_continuous(breaks = 1:12, labels = month.abb, expand = c(0,0)) +
      labs(x = "Month", y = NULL) +
      theme_parks() +
      theme(panel.grid = element_blank())
    
    ggplotly(season_chart, tooltip = "text") # show hover text
  })
  
  # ---------- Fastest Growing Tab ----------
  output$grow_plot <- renderPlotly({
    # message if the years are in the wrong order
    validate(need(as.numeric(input$grow_end) > as.numeric(input$grow_start),
                  "Please choose an end year that is after the start year."))
    
    # visits in the start year and end year
    start_data <- park_yearly %>%
      filter(Year == input$grow_start) %>%
      select(ShortName, Region, StartVisits = RecreationVisits)
    
    end_data <- park_yearly %>%
      filter(Year == input$grow_end) %>%
      select(ShortName, EndVisits = RecreationVisits)
    
    # join the two years and calculate percent change
    growth <- start_data %>%
      inner_join(end_data, by = "ShortName") %>%
      filter_region(input$grow_region) %>%
      filter(StartVisits > 0) %>%
      mutate(PctChange = (EndVisits - StartVisits) / StartVisits) %>%
      arrange(desc(PctChange)) %>%
      head(input$grow_n)
    
    # message if no parks have data for both years
    validate(need(nrow(growth) > 0, "No parks have data for both years. Try different years or regions."))
    
    grow_chart <- ggplot(growth, aes(x = PctChange, y = reorder(ShortName, PctChange),
                       text = paste0(ShortName, ": ", percent(PctChange, accuracy = 1), "<br>",
                                     input$grow_start, ": ", comma(StartVisits), " visits<br>",
                                     input$grow_end, ": ", comma(EndVisits), " visits"))) +
      geom_col(aes(fill = PctChange == max(PctChange)), show.legend = FALSE) +
      scale_fill_manual(values = c("FALSE" = green_mid, "TRUE" = green_dark)) +
      # percent labels at the end of each bar
      geom_text(aes(x = PctChange + max(abs(PctChange)) * 0.04,
                    label = percent(PctChange, accuracy = 1)),
                color = green_dark, fontface = "bold", size = 5) +
      scale_x_continuous(labels = label_percent(),
                         expand = expansion(mult = c(0, 0.15))) +
      labs(x = "Percent change", y = NULL) +
      theme_parks() +
      theme(legend.position = "none")
      
      ggplotly(grow_chart, tooltip = "text") # show hover text
  })
}

# -----------------------------------------------------------------------------
# Run the app
# -----------------------------------------------------------------------------
shinyApp(ui, server)


