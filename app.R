# Load required libraries
library(shiny)
library(bslib)
library(leaflet)
library(dplyr)
library(ggplot2)
library(sf)
library(scales)
library(shinyWidgets)
library(readr)
library(shinydashboard)

# Load the dataset
df_final <- read_csv("dataset_for_visualization_111325.csv")


# Function to create aggregated flows from filtered data
create_flow_sf <- function(filtered_data) {
  if (nrow(filtered_data) == 0) {
    # Return empty sf object with correct structure
    empty_sf <- data.frame(
      origin_county = character(0),
      origin_state = character(0),
      destination_county = character(0),
      destination_state = character(0),
      Movement_Count = integer(0),
      Total_Animal_Count = integer(0)
    ) %>%
      st_as_sf(geometry = st_sfc(), crs = 4326)
    return(empty_sf)
  }
  
  # Aggregate by route only (after filtering)
  flows <- filtered_data %>%
    group_by(
      origin_county, origin_state, origin_centroid_lon, origin_centroid_lat,
      destination_county, destination_state, destination_centroid_lon, destination_centroid_lat
    ) %>%
    summarise(
      Movement_Count = n(),
      Total_Animal_Count = sum(num_animals, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(!is.na(origin_centroid_lon) & !is.na(destination_centroid_lon))
  
  # Create line geometries for flows
  flows_sf <- flows %>%
    rowwise() %>%
    mutate(
      geometry = list(
        st_linestring(
          matrix(c(origin_centroid_lon, origin_centroid_lat,
                   destination_centroid_lon, destination_centroid_lat), 
                 ncol = 2, byrow = TRUE)
        )
      )
    ) %>%
    ungroup() %>%
    st_as_sf(crs = 4326)
  
  return(flows_sf)
}

# Verify data loading
tryCatch({
  cat("Raw data loaded! Records:", nrow(df_final), "\n")
  cat("Available purposes:", paste(sort(unique(df_final$purpose)), collapse = ", "), "\n")
  cat("Date range: months", paste(sort(unique(df_final$month)), collapse = ", "), "\n")
  cat("ICVI values:", paste(sort(unique(df_final$icvi)), collapse = ", "), "\n")
}, error = function(e) {
  stop("Error examining data: ", e$message)
})

# Helper function to calculate totals
totals <- function(aggregated_data) {
  if (nrow(aggregated_data) == 0) {
    return(list(moves = 0, pigs = 0))
  }
  
  # Drop geometry if it's an sf object, otherwise use as-is
  if ("sf" %in% class(aggregated_data)) {
    data_summary <- aggregated_data %>%
      st_drop_geometry() %>%
      summarise(
        moves = sum(Movement_Count, na.rm = TRUE),
        pigs = sum(Total_Animal_Count, na.rm = TRUE)
      )
  } else {
    data_summary <- aggregated_data %>%
      summarise(
        moves = sum(Movement_Count, na.rm = TRUE),
        pigs = sum(Total_Animal_Count, na.rm = TRUE)
      )
  }
  
  return(as.list(data_summary))
}

# ── SIDEBAR ─────────────────────────────────────────────────────────────────
side <- sidebar(
  title = h3("Guide"),
  width = 300,
  p("This dashboard visualizes pig movements based on Interstate Certificates of Veterinary Inspection (ICVI) data and Commuter Herd Aggrement (CHA) data for Ohio in 2023."),
  p("Each line represents movement between county centroids. Line thickness indicates number of animals moved."),
  p("Use the filters below; click map features for details."),
  hr(),
  h4("Data Filters"),
  
  radioButtons(
    inputId = "imp",
    label   = "Export (0) / Import (1)",           
    choices = c("Export" = 0, "Import" = 1),       
    selected = 1,                                   
    inline = TRUE                                   
  ),
  
  pickerInput(
    inputId = "purpose",
    label = "Select Purpose(s)",
    choices = NULL,  # Will be populated dynamically
    selected = NULL,
    multiple = TRUE,
    options = list(
      `actions-box` = TRUE,
      `none-selected-text` = "All purposes",
      `select-all-text` = "Select all",
      `deselect-all-text` = "Deselect all"
    )
  ),
  
  pickerInput(
    inputId = "months",
    label = "Select Month(s)",
    choices = setNames(sprintf("%02d", 1:12), month.name),  # "01", "02", "03", ...  
    selected = sprintf("%02d", 1:12),
    multiple = TRUE,
    options = list(
      `actions-box` = TRUE,
      `none-selected-text` = "No months selected"
    )
  ),
  
  radioButtons("icvi", "Data Source",
               choices = c("ICVI" = 1, "CHA" = 0, "All" = "all"), 
               selected = "all",
               inline = TRUE),
  
  hr(),
  p(em("Pig Movement Analysis Dashboard"))
)

# ── MAIN DASHBOARD CONTENT ──────────────────────────────────────────────────
dashboard_page <- tagList(
  ## ROW 1 ---- map + value boxes
  fluidRow(
    column(
      width = 9,
      leafletOutput("map", height = "70vh")
    ),
    column(
      width = 3,
      valueBoxOutput("box_moves"),
      valueBoxOutput("box_pigs")
    )
  ),
  
  tags$br(),
  
  ## ROW 2 ---- top-5 bar chart
  fluidRow(
    column(
      width = 6,
      plotOutput("dest_chart", height = 300)
    ),
    column(
      width = 6,
      plotOutput("origin_chart", height = 300)
    )
  )
)

# ── UI ──────────────────────────────────────────────────────────────────────
ui <- page_navbar(
  title = tags$div(
    "🐷 Pig Movement Analysis Dashboard"
  ),
  bg = "#666666",
  inverse = TRUE,
  theme = bs_theme(
    bootswatch = "flatly",
    primary = "#BB0000",
    secondary = "#666666"
  ),
  
  # ---- the single navigation panel ----
  nav_panel("Dashboard", dashboard_page),
  
  # ---- slide-out sidebar ----
  sidebar = side
)

# ── SERVER ──────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  
  # Use raw data (not pre-aggregated)
  raw_data <- reactive({
    df_final
  })
  
  # Update purpose choices based on raw data
  observe({
    if (nrow(df_final) > 0) {
      purpose_choices <- sort(unique(df_final$purpose))
      purpose_choices <- purpose_choices[!is.na(purpose_choices)]
      updatePickerInput(
        session, "purpose",
        choices = purpose_choices,
        selected = purpose_choices  # Select all purposes by default
      )
    }
  })
  
  # First filter raw data, then aggregate by route
  sel <- reactive({
    req(raw_data())
    data <- raw_data()
    
    if (nrow(data) == 0) return(create_flow_sf(data))
    
    # If no purpose is selected, return empty results
    if (is.null(input$purpose) || length(input$purpose) == 0) {
      return(create_flow_sf(data[0, ]))
    }
    
    # If no months are selected, return empty results  
    if (is.null(input$months) || length(input$months) == 0) {
      return(create_flow_sf(data[0, ]))
    }
    
    # STEP 1: Filter raw data based on user selections
    filtered_data <- data
    
    # Filter by import/export
    filtered_data <- filtered_data %>%
      filter(Import == as.integer(input$imp)) 
    
    # Filter by purpose
    filtered_data <- filtered_data %>% filter(purpose %in% input$purpose)
    
    # Filter by month
    filtered_data <- filtered_data %>% filter(month %in% input$months)
    
    # Filter by ICVI
    if (input$icvi != "all") {
      filtered_data <- filtered_data %>% filter(icvi == as.integer(input$icvi))
    }
    
    # STEP 2: Aggregate filtered data by route only
    aggregated_flows <- create_flow_sf(filtered_data)
    
    return(aggregated_flows)
  })
  
  # Value boxes -------------------------------------------------------------
  output$box_moves <- renderValueBox({
    v <- totals(sel())
    valueBox(
      subtitle = "Movements",
      value = tags$div(
        style = "display: flex; align-items: center; justify-content: center;",
        icon("truck", style = "margin-right: 10px;"),
        span(format(v$moves, big.mark = ","))
      ),
      icon = NULL
    )
  })
  output$box_pigs <- renderValueBox({
    v <- totals(sel())
    valueBox(
      subtitle = "Animals moved",
      value = tags$div(
        style = "display: flex; align-items: center; justify-content: center;",
        icon("piggy-bank", style = "margin-right: 10px;"),
        span(format(v$pigs, big.mark = ","))
      ),
      icon = NULL
    )
  })
  
  # Map ---------------------------------------------------------------------
  output$map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles("CartoDB.Positron") %>%
      fitBounds(-125, 25, -66, 50) %>%
      setView(lng = -83.0, lat = 40.0, zoom = 6)  # Centered on Ohio
  })
  
  observe({
    dat <- sel()
    
    leafletProxy("map") %>% clearGroup("flows") %>% clearControls()
    
    if (nrow(dat) == 0) {
      return()
    }
    
    # Calculate line weights and opacity based on animal counts
    wt <- rescale(sqrt(dat$Total_Animal_Count), to = c(1, 8))
    opac <- rescale(dat$Total_Animal_Count, to = c(0.3, 1))
    
    leafletProxy("map", data = dat) %>%
      addPolylines(
        weight = wt,
        color = "#BB0000",
        opacity = opac,
        group = "flows",
        popup = ~paste0(
          "<b>Route:</b> ", origin_county, ", ", origin_state, 
          " → ", destination_county, ", ", destination_state, "<br>",
          "<b>Total Animals:</b> ", format(Total_Animal_Count, big.mark = ","), "<br>",
          "<b>Total Movements:</b> ", Movement_Count, "<br>",
          "<i>(Aggregated from filtered selections)</i>"
        ),
        label = ~paste0(format(Total_Animal_Count, big.mark = ","), " animals")
      ) %>%
      addLegend(
        "topright",
        pal = colorNumeric("Reds", dat$Total_Animal_Count),
        values = dat$Total_Animal_Count,
        title = "Animals Moved",
        opacity = 1
      )
  })
  
  # Bar charts --------------------------------------------------------------
  output$dest_chart <- renderPlot({
    dat <- sel()
    
    if (nrow(dat) == 0) {
      return(ggplot() + 
               labs(title = "Top 5 Destination States") +
               theme_minimal())
    }
    
    chart_data <- dat %>%
      st_drop_geometry() %>%
      group_by(destination_state) %>%
      summarise(Animals = sum(Total_Animal_Count), .groups = "drop") %>%
      arrange(desc(Animals)) %>%
      slice_head(n = 5)
    
    ggplot(chart_data, aes(reorder(destination_state, Animals), Animals)) +
      geom_col(fill = "#BB0000", alpha = 0.8) +
      coord_flip() +
      labs(x = NULL, y = "Animals Moved",
           title = "Top 5 Destination States") +
      theme_minimal(base_size = 12) +
      scale_y_continuous(labels = scales::comma)
  })
  
  output$origin_chart <- renderPlot({
    dat <- sel()
    
    if (nrow(dat) == 0) {
      return(ggplot() + 
               labs(title = "Top 5 Origin States") +
               theme_minimal())
    }
    
    chart_data <- dat %>%
      st_drop_geometry() %>%
      group_by(origin_state) %>%
      summarise(Animals = sum(Total_Animal_Count), .groups = "drop") %>%
      arrange(desc(Animals)) %>%
      slice_head(n = 5)
    
    ggplot(chart_data, aes(reorder(origin_state, Animals), Animals)) +
      geom_col(fill = "#228B22", alpha = 0.8) +
      coord_flip() +
      labs(x = NULL, y = "Animals Moved",
           title = "Top 5 Origin States") +
      theme_minimal(base_size = 12) +
      scale_y_continuous(labels = scales::comma)
  })
}

# ── RUN APP ──────────────────────────────────────────────────────────────────
# The app now follows the correct filtering and aggregation logic:
# 1. Filter raw data based on user selections (purpose, month, icvi)
# 2. Aggregate filtered data by route (origin → destination)
# 3. Display aggregated flows on map and charts
# 
# Simply run:
shinyApp(ui = ui, server = server)