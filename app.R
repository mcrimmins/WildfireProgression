# ==============================================================================
# Title:        Interactive Wildfire Progression Dashboard
# Description:  A Shiny application that integrates satellite thermal detections
#               (MODIS), official fire perimeters (MTBS), and incident management 
#               reports (ICS-209-PLUS) to visualize the spatio-temporal lifecycle 
#               of wildfires. Features synchronized mapping and time-series analysis.
# Author:       Mike Crimmins, Univ of Arizona/Gemini-Pro
# Date:         4/16/26
# Version:      1.0
#
# Data Sources: 
#   - NASA FIRMS (MODIS Active Fire Data)
#   - MTBS (Monitoring Trends in Burn Severity)
#   - NIFC / FAMWeb (ICS-209-PLUS Incident Status Summaries)
#
# Required Packages: shiny, bslib, leaflet, plotly, dplyr, sf, lubridate, viridis
# ==============================================================================

library(shiny)
library(bslib)
library(leaflet)
library(plotly)
library(dplyr)
library(sf)
library(lubridate)
library(viridis)

# ---------------------------------------------------------
# 1. Load Data
# ---------------------------------------------------------
load(file.path("data", "fire_time_series_db.rda"))
load(file.path("data", "fire_perimeters_db.rda"))
load(file.path("data", "unified_pixel_dataset.rda"))

final_perimeters_spatial <- st_as_sf(final_perimeters_spatial) %>%
  rename(mtbs_event_id = event_id)

# --- UPDATED: Added FINAL_ACRES and DISCOVERY_DATE, fixed distinct() ---
fire_lookup <- master_dataset %>%
  st_drop_geometry() %>%
  mutate(year = year(acq_date)) %>%
  select(mtbs_event_id, INCIDENT_NAME, POO_STATE, year, FINAL_ACRES, DISCOVERY_DATE) %>%
  distinct(mtbs_event_id, .keep_all = TRUE) %>%
  mutate(display_name = paste0(INCIDENT_NAME, " (", POO_STATE, ")")) %>%
  arrange(year, INCIDENT_NAME)

# ---------------------------------------------------------
# 2. User Interface (UI)
# ---------------------------------------------------------
ui <- page_navbar(
  title = "Interactive Wildfire Progression Dashboard -- EXPERIMENTAL",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  # ==========================================
  # TAB 1: DASHBOARD
  # ==========================================
  nav_panel(
    title = "Dashboard",
    layout_sidebar(
      sidebar = sidebar(
        width = 350,
        h4("Controls"),
        selectInput("year_select", "1. Select Year:", 
                    choices = sort(unique(fire_lookup$year), decreasing = TRUE),
                    selected = 2020), 
        
        selectInput("fire_select", "2. Select Fire (or click map):", 
                    choices = NULL),
        
        hr(),
        h5("Map Settings"),
        radioButtons("map_color", "Color Satellite Detections By:",
                     choices = c("Days Since Ignition" = "days", 
                                 "FRP (Fire Radiative Power)" = "frp")),
        
        hr(),
        h5("Time Series Settings"),
        checkboxGroupInput("metrics_select", "3. Select Metrics to Plot:",
                           choices = c(
                             "Sat: Daily Detections (Bar)" = "detections",
                             "Sat: FRP Distribution (Boxplot)" = "frp_box",
                             "Sat: Est. Detected Area" = "sat_area",
                             "ICS: Burned Area (Acres)" = "acres",
                             "ICS: Spread Rate (Acres/Day)" = "spread",
                             "ICS: Assigned Personnel" = "personnel",
                             "ICS: Estimated Cost ($M)" = "cost",
                             "ICS: Aerial Resources" = "aerial",
                             "ICS: Evacuations" = "evac",
                             "ICS: Threatened Structures" = "threat",
                             "ICS: Destroyed Structures" = "destroy"
                           ),
                           selected = c("detections", "frp_box", "acres", "personnel")
        )
      ),
      
      layout_columns(
        col_widths = c(12, 12),
        
        # Top Card: Leaflet Map
        card(
          full_screen = TRUE,
          card_header("Spatial Progression"),
          leafletOutput("fire_map", height = "450px")
        ),
        
        # Bottom Card: Interactive Plots
        card(
          full_screen = TRUE,
          fill = FALSE, 
          card_header("Daily Progression Time Series (Synced Time Axes)"),
          div(style = "overflow-y: auto; height: 100%;", 
              uiOutput("dynamic_plot_ui")
          )
        )
      )
    )
  ),
  
  # ==========================================
  # TAB 2: ABOUT / DOCUMENTATION
  # ==========================================
  nav_panel(
    title = "About",
    layout_columns(
      col_widths = 12,
      card(
        card_header(h3("About This Dashboard")),
        card_body(
          h4("Datasets Used"),
          tags$ul(
            tags$li(HTML("<b><a href='https://firms.modaps.eosdis.nasa.gov/' target='_blank'>NASA FIRMS (MODIS)</a>:</b> The Moderate Resolution Imaging Spectroradiometer (MODIS) sensor detects active fires (thermal anomalies) from space. Each detection represents the center of a nominal ~1 km pixel where fire activity was observed, though the actual pixel footprint varies with scan angle.")),
            tags$li(HTML("<b><a href='https://burnseverity.cr.usgs.gov/direct-download' target='_blank'>MTBS (Monitoring Trends in Burn Severity)</a>:</b> MTBS (Monitoring Trends in Burn Severity): A multi-agency program that maps burn severity and final fire perimeters for large fires across the United States (typically >1,000 acres in the West, >500 acres in the East). These perimeters are derived post-fire and represent the official mapped footprint.")),
            tags$li(HTML("<b><a href='https://research.fs.usda.gov/firelab/products/dataandtools/ics-209-plus' target='_blank'>ICS-209-PLUS Reports</a>:</b> Official daily “Incident Status Summary” reports filed by Incident Command. These provide operational and management metrics such as estimated incident size, suppression costs, personnel assigned, and damaged or destroyed structures. Values are often estimates and may be revised over time."))
          ),
          
          hr(),
          
          h4("Data Processing & Integration"),
          tags$p("This dashboard combines spatial satellite observations with administrative reports to provide a holistic view of a wildfire's lifecycle. Key processing steps include:"),
          tags$ul(
            tags$li(HTML("<b>Spatio-Temporal Filtering:</b> Satellite detections are spatially clipped to the final MTBS perimeter and filtered using the fire’s active date range to isolate the incident. Because MTBS perimeters are mapped post-fire, this step represents a retrospective filtering approach.")),
            tags$li(HTML("<b>Robust Area Estimation:</b> Satellite-detected area is estimated using the physical footprint of each MODIS pixel. Rather than assuming a fixed 1 km² area, the processing accounts for scan and track dimensions, which expand toward the swath edges (the “bow-tie” effect), before converting to acres."))
          ),
          
          hr(),
          
          h4("Interpreting the Charts"),
          tags$p("By stacking these metrics with a shared timeline, you can observe the relationship between the physical fire behavior and the human response:"),
          tags$ul(
            tags$li(HTML("<b>Fire Radiative Power (FRP):</b> Measured in megawatts (MW), FRP represents the rate of radiative energy release from the fire. Higher values generally indicate more intense combustion and active fire behavior.")),
            tags$li(HTML("<b>Sat Area vs. ICS Acres:</b> The <i>Sat Area Estimate</i> represents the footprint of thermal detections from satellite observations. The ICS Acres line reflects the incident size reported by command staff, which may be based on mapping, modeling, or field estimates. A reporting lag is common, where satellite data captures rapid growth before it is reflected in official reports.")),
            tags$li(HTML("<b>Resource Allocation:</b> Comparing “Sat: Daily Detections” with “ICS: Assigned Personnel” provides insight into how resource mobilization tracks with observed fire activity. This comparison can highlight response timing relative to periods of rapid fire growth.")),
            
            hr(),
            
            h4("Contact Information"),
            tags$p("This dashboard is EXPERIMENTAL and was developed to explore the intersection of spatial satellite data and administrative wildfire reporting."),
            tags$ul(
              tags$li(HTML("<b>Author:</b> Mike Crimmins")),
              tags$li(HTML("<b>Email:</b> <a href='mailto:crimmins@arizona.edu'>crimmins@arizona.edu</a>")),
              tags$li(HTML("<b>GitHub:</b> <a href='https://github.com/mcrimmins' target='_blank'>github.com/mcrimmins</a>")),
              tags$li(HTML("<b>Website:</b> <a href='https://cales.arizona.edu/climate/' target='_blank'>https://cales.arizona.edu/climate/</a>"))
            )
          )
        )
      )
    )
  )
)

# ---------------------------------------------------------
# 3. Server Logic
# ---------------------------------------------------------
server <- function(input, output, session) {
  
  # -- A. Dynamic UI Updates --
  observeEvent(input$year_select, {
    fires_in_year <- fire_lookup %>% filter(year == as.numeric(input$year_select))
    choices_list <- setNames(fires_in_year$mtbs_event_id, fires_in_year$display_name)
    
    # Check if the year is 2020, and if so, find the BIGHORN (AZ) fire ID
    default_fire <- NULL
    if (input$year_select == "2020") {
      bighorn_id <- fires_in_year %>% 
        filter(grepl("BIGHORN", INCIDENT_NAME, ignore.case = TRUE), POO_STATE == "AZ") %>% 
        pull(mtbs_event_id)
      
      if (length(bighorn_id) > 0) {
        default_fire <- bighorn_id[1]
      }
    }
    
    # Update the dropdown, applying the default_fire if we found it
    updateSelectInput(session, "fire_select", 
                      choices = choices_list, 
                      selected = default_fire)
  })
  
  observeEvent(input$fire_map_shape_click, {
    clicked_id <- input$fire_map_shape_click$id
    if (!is.null(clicked_id)) {
      updateSelectInput(session, "fire_select", selected = clicked_id)
    }
  })
  
  # -- B. Reactive Data --
  # --- UPDATED: Left Join metadata so popups have data to display ---
  year_perimeters <- reactive({
    req(input$year_select)
    fires_in_year <- fire_lookup %>% filter(year == as.numeric(input$year_select))
    
    final_perimeters_spatial %>% 
      filter(mtbs_event_id %in% fires_in_year$mtbs_event_id) %>%
      left_join(fires_in_year, by = "mtbs_event_id")
  })
  
  selected_fire_pixels <- reactive({
    req(input$fire_select)
    st_as_sf(master_dataset %>% filter(mtbs_event_id == input$fire_select))
  })
  
  selected_fire_ts <- reactive({
    req(input$fire_select)
    final_analysis_timeseries %>% filter(mtbs_event_id == input$fire_select)
  })
  
  # -- C. Render Leaflet Map --
  output$fire_map <- renderLeaflet({
    leaflet() %>%
      # 1. Add the different basemap layers and assign them to groups
      addProviderTiles(providers$CartoDB.Positron, group = "Light Map") %>%
      addProviderTiles(providers$Esri.WorldTopoMap, group = "Terrain") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      
      # 2. Add the control widget to toggle between them
      addLayersControl(
        baseGroups = c("Light Map", "Terrain", "Satellite"),
        options = layersControlOptions(collapsed = FALSE), 
        position = "bottomleft"
      ) %>%
      setView(lng = -98.58, lat = 39.82, zoom = 4)
  })
  
  # --- UPDATED: Styled Map Polygons and Popups ---
  observe({
    req(year_perimeters())
    
    # Construct the HTML for the popups using your exact column names
    fire_popups <- paste0(
      "<div style='min-width: 150px;'>",
      "<h4 style='color: #d35400; margin-top: 0; margin-bottom: 5px;'>", year_perimeters()$INCIDENT_NAME, "</h4>",
      "<b>Acres:</b> ", formatC(year_perimeters()$FINAL_ACRES, format="f", big.mark=",", digits=0), "<br>",
      "<b>State:</b> ", year_perimeters()$POO_STATE, "<br>",
      "<b>Discovered:</b> ", as.Date(year_perimeters()$DISCOVERY_DATE),
      "</div>"
    )
    
    leafletProxy("fire_map") %>%
      clearGroup("background_perims") %>%
      addPolygons(
        data = year_perimeters(), 
        layerId = ~mtbs_event_id, 
        group = "background_perims",
        color = "#40E0D0",      # Cyan/Turquoise outline
        weight = 2,             # Outline thickness
        fillColor = "#E69A45",  # Orange/Tan fill
        fillOpacity = 0.5,      # Semi-transparent
        popup = fire_popups,
        highlightOptions = highlightOptions(
          weight = 3, 
          color = "white", 
          fillOpacity = 0.7, 
          bringToFront = TRUE
        )
      )
  })
  
  # --- UPDATED: Styled specifically selected fire and reset controls ---
  observe({
    req(input$fire_select, year_perimeters())
    
    target_perim <- year_perimeters() %>% filter(mtbs_event_id == input$fire_select)
    req(nrow(target_perim) == 1) 
    
    pixels <- selected_fire_pixels()
    
    if(input$map_color == "days") {
      pal <- colorNumeric(palette = "inferno", domain = pixels$days_since_ign, reverse = TRUE)
      color_val <- ~pal(days_since_ign)
      legend_title <- "Days Since Ignition"
      legend_vals <- pixels$days_since_ign
    } else {
      pal <- colorNumeric(palette = "YlOrRd", domain = pixels$frp)
      color_val <- ~pal(frp)
      legend_title <- "FRP (MW)"
      legend_vals <- pixels$frp
    }
    
    bbox <- st_bbox(target_perim)
    
    leafletProxy("fire_map") %>%
      clearGroup("selected_fire") %>% 
      
      # Keep the same cyan/orange styling for the actively selected fire
      addPolygons(
        data = target_perim, 
        group = "selected_fire",
        color = "#40E0D0", 
        weight = 3, 
        fillColor = "#E69A45", 
        fillOpacity = 0.5
      ) %>%
      addCircleMarkers(data = pixels, group = "selected_fire",
                       radius = 3, stroke = FALSE, fillOpacity = 0.8,
                       fillColor = color_val,
                       popup = ~paste("Date:", acq_date, "<br>FRP:", frp, "<br>Days Since Ign:", days_since_ign)) %>%
      clearControls() %>% 
      # Re-add your legend and basemap switcher so they don't get cleared
      addLegend("bottomright", pal = pal, values = legend_vals, title = legend_title, opacity = 1) %>%
      addLayersControl(
        baseGroups = c("Light Map", "Terrain", "Satellite"),
        options = layersControlOptions(collapsed = FALSE), 
        position = "bottomleft" 
      ) %>%
      flyToBounds(lng1 = bbox[[1]], lat1 = bbox[[2]], lng2 = bbox[[3]], lat2 = bbox[[4]])
  })
  
  # -- D. Render Plotly Subplots --
  
  output$dynamic_plot_ui <- renderUI({
    req(input$metrics_select)
    plot_height <- length(input$metrics_select) * 175 + 50
    plotlyOutput("plot_metrics_combined", height = paste0(plot_height, "px"))
  })
  
  output$plot_metrics_combined <- renderPlotly({
    req(selected_fire_ts(), selected_fire_pixels())
    ts <- selected_fire_ts()
    
    pixels <- selected_fire_pixels() %>% st_drop_geometry() 
    req(length(input$metrics_select) > 0)
    
    plot_list <- list()
    
    if ("detections" %in% input$metrics_select) {
      daily_counts <- pixels %>% count(acq_date, name = "count")
      plot_list$detections <- plot_ly(daily_counts, x = ~acq_date, y = ~count, type = 'bar', 
                                      marker = list(color = '#ffa500'), name = 'Total Detections') %>% 
        layout(yaxis = list(title = "Total Detections"))
    }
    
    if ("frp_box" %in% input$metrics_select) {
      plot_list$frp_box <- plot_ly(pixels, x = ~acq_date, y = ~frp, type = 'box', 
                                   color = I("#8b0000"), name = 'FRP (MW)', 
                                   marker = list(size = 2)) %>% 
        layout(yaxis = list(title = "FRP (MW)"))
    }
    
    if ("sat_area" %in% input$metrics_select) plot_list$sat_area <- plot_ly(ts, x = ~acq_date, y = ~daily_detected_acres_estimate, type = 'scatter', mode = 'lines+markers', name = 'Sat Area Est', line = list(color = '#e67e22')) %>% layout(yaxis = list(title = "Sat Acres"))
    if ("acres" %in% input$metrics_select) plot_list$acres <- plot_ly(ts, x = ~acq_date, y = ~daily_acres, type = 'scatter', mode = 'lines+markers', name = 'ICS Acres', line = list(color = '#2c3e50')) %>% layout(yaxis = list(title = "ICS Acres"))
    if ("spread" %in% input$metrics_select) plot_list$spread <- plot_ly(ts, x = ~acq_date, y = ~daily_new_acres, type = 'scatter', mode = 'lines+markers', name = 'Spread Rate', line = list(color = '#34495e')) %>% layout(yaxis = list(title = "Acres/Day"))
    if ("personnel" %in% input$metrics_select) plot_list$personnel <- plot_ly(ts, x = ~acq_date, y = ~daily_personnel, type = 'scatter', mode = 'lines+markers', name = 'Personnel', line = list(color = '#8e44ad')) %>% layout(yaxis = list(title = "Personnel"))
    if ("cost" %in% input$metrics_select) plot_list$cost <- plot_ly(ts, x = ~acq_date, y = ~est_cost_m, type = 'scatter', mode = 'lines+markers', name = 'Cost ($M)', line = list(color = '#27ae60')) %>% layout(yaxis = list(title = "Cost ($M)"))
    if ("aerial" %in% input$metrics_select) plot_list$aerial <- plot_ly(ts, x = ~acq_date, y = ~aerial_resources, type = 'scatter', mode = 'lines+markers', name = 'Aerial Res', line = list(color = '#2980b9')) %>% layout(yaxis = list(title = "Aerial Res"))
    if ("evac" %in% input$metrics_select) plot_list$evac <- plot_ly(ts, x = ~acq_date, y = ~evacuations, type = 'scatter', mode = 'lines+markers', name = 'Evacuations', line = list(color = '#f39c12')) %>% layout(yaxis = list(title = "Evacuations"))
    if ("threat" %in% input$metrics_select) plot_list$threat <- plot_ly(ts, x = ~acq_date, y = ~threatened_structures, type = 'scatter', mode = 'lines+markers', name = 'Threatened Str', line = list(color = '#d35400')) %>% layout(yaxis = list(title = "Threatened Str"))
    if ("destroy" %in% input$metrics_select) plot_list$destroy <- plot_ly(ts, x = ~acq_date, y = ~destroyed_structures, type = 'scatter', mode = 'lines+markers', name = 'Destroyed Str', line = list(color = '#c0392b')) %>% layout(yaxis = list(title = "Destroyed Str"))
    
    subplot(plot_list, nrows = length(plot_list), shareX = TRUE, titleY = TRUE) %>%
      layout(hovermode = "x unified",
             xaxis = list(title = "Date"),
             showlegend = FALSE)
  })
}

# ---------------------------------------------------------
# 4. Run the App
# ---------------------------------------------------------
shinyApp(ui = ui, server = server)