# ==============================================================================
# FIRE PROGRESSION MASTER WORKFLOW
# Inputs: ICS-209-PLUS (CSVs), MTBS (Shapefile), FIRMS (CSV)
# Outputs: Compact Perimeters, Daily Time Series Database for Visualization
# ==============================================================================

# ---------------------------------------------------------
# 0. Setup and Libraries
# ---------------------------------------------------------
library(tidyverse)
library(data.table)
library(lubridate)
library(sf)
library(geos)

# ---------------------------------------------------------
# 1. Process ICS-209 Data (Incident & Daily Sitreps)
# ---------------------------------------------------------
message("--- Starting Phase 1: ICS-209 Processing ---")

# Load data
incidents <- fread(file.path("data", "ics209-plus-wf_incidents_1999to2020.csv"))
sitreps <- fread(file.path("data", "ics209-plus-wf_sitreps_1999to2020.csv"))

# Extract MTBS crosswalk and clean incidents
inc_dt <- as.data.table(incidents)
inc_dt[, mtbs_event_id := sub("\\(.*", "", LRGST_MTBS_FIRE_INFO)]
inc_clean <- unique(inc_dt[, .(INCIDENT_ID, mtbs_event_id, INCIDENT_NAME, 
                               POO_LATITUDE, POO_LONGITUDE, DISCOVERY_DATE, 
                               FINAL_ACRES, POO_STATE)], by = "INCIDENT_ID")

# Aggregate Daily Sitreps
sit_dt <- as.data.table(sitreps)
sit_dt[, REPORT_TO_DATE := as.IDate(REPORT_TO_DATE)]
daily_progression <- sit_dt[, .(
  daily_acres = max(ACRES, na.rm = TRUE),
  daily_new_acres = sum(NEW_ACRES, na.rm = TRUE),
  max_pct_contained = max(PCT_CONTAINED_COMPLETED, na.rm = TRUE),
  daily_personnel = max(TOTAL_PERSONNEL, na.rm = TRUE),
  threatened_structures = max(STR_THREATENED, na.rm = TRUE),
  est_cost = max(EST_IM_COST_TO_DATE, na.rm = TRUE),
  destroyed_structures = max(STR_DESTROYED, na.rm = TRUE),
  evacuations = max(NUM_EVACUATED, na.rm = TRUE),
  aerial_resources = max(TOTAL_AERIAL, na.rm = TRUE)
), by = .(INCIDENT_ID, REPORT_TO_DATE)]

# Join and finalize daily metrics
setkey(daily_progression, INCIDENT_ID)
setkey(inc_clean, INCIDENT_ID)
daily_progression <- inc_clean[daily_progression]

daily_progression[, `:=`(
  est_cost_m = est_cost / 1e6,
  days_since_ign = as.numeric(REPORT_TO_DATE - min(REPORT_TO_DATE, na.rm = TRUE))
), by = INCIDENT_ID]

# Clean Infinites
for (j in seq_len(ncol(daily_progression))) {
  set(daily_progression, which(is.infinite(daily_progression[[j]])), j, NA)
}

save(daily_progression, file = file.path("data", "processed_daily_progression.rda"))
rm(incidents, sitreps, inc_dt, inc_clean, sit_dt)
gc()

# ---------------------------------------------------------
# 2. Process and Simplify MTBS Perimeters
# ---------------------------------------------------------
message("--- Starting Phase 2: MTBS Spatial Processing ---")

# Load shapefile
mtbs <- st_read("./data/mtbs_perimeter_data/mtbs_perims_DD.shp", quiet = TRUE)

# Filter to active fires present in the ICS-209 dataset
active_fire_ids <- unique(daily_progression$mtbs_event_id)
mtbs_filtered <- mtbs %>% filter(event_id %in% active_fire_ids)
message(sprintf("Filtered MTBS: %d of %d perimeters retained.", nrow(mtbs_filtered), nrow(mtbs)))

# Simplify geometries using geos
mtbs_geos <- as_geos_geometry(mtbs_filtered)
mtbs_geos_simple <- geos_simplify(mtbs_geos, tolerance = 0.001)

mtbs_compact <- mtbs_filtered
st_geometry(mtbs_compact) <- st_as_sfc(mtbs_geos_simple, crs = st_crs(mtbs_filtered))

# Check size reduction
orig_size <- object.size(mtbs_filtered)
comp_size <- object.size(mtbs_compact)
message(sprintf("MTBS simplified: %.2f MB to %.2f MB", orig_size/1e6, comp_size/1e6))

save(mtbs_compact, file = file.path("data", "mtbs_compact.rda"))
rm(mtbs, mtbs_filtered, mtbs_geos, mtbs_geos_simple)
gc()

# ---------------------------------------------------------
# 3. FIRMS Satellite Integration (Spatial Join)
# ---------------------------------------------------------
message("--- Starting Phase 3: FIRMS Satellite Processing ---")

firms_raw <- fread("data/DL_FIRE_M-C61_740917/fire_archive_M-C61_740917.csv")

# Filter for standard vegetation fires and confidence > 30
firms_dt <- firms_raw[type == 0 & confidence > 30] 

# Convert to sf object (NAD83 to match MTBS)
firms_sf <- st_as_sf(firms_dt, coords = c("longitude", "latitude"), crs = 4269)

# Point-in-Polygon Join: Keep only pixels inside our active perimeters
firms_spatial <- st_join(firms_sf, mtbs_compact[, "event_id"], join = st_intersects)
firms_on_fire <- firms_spatial %>% filter(!is.na(event_id))

rm(firms_raw, firms_dt, firms_sf, firms_spatial)
gc()

# ---------------------------------------------------------
# 4. Temporal Join & Final Aggregation for Plotting
# ---------------------------------------------------------
message("--- Starting Phase 4: Temporal Integration & Output Formatting ---")

# Format dates for join
firms_on_fire_dt <- firms_on_fire %>%
  mutate(acq_date = as.IDate(acq_date))

# Create the pixel-level Master Dataset
master_dataset <- firms_on_fire_dt %>%
  rename(mtbs_event_id = event_id) %>%
  inner_join(daily_progression, by = c("mtbs_event_id", "acq_date" = "REPORT_TO_DATE"))

message(paste("Unified dataset contains", nrow(master_dataset), "active fire pixels with daily ICS metrics."))

# Aggregate pixels into daily metrics for the time-series plots
daily_satellite_summaries <- master_dataset %>%
  st_drop_geometry() %>% 
  as.data.table() %>%
  group_by(mtbs_event_id, acq_date) %>%
  summarize(
    daily_max_frp = max(frp, na.rm = TRUE),
    # Multiply scan by track for each pixel to get actual square kilometers, 
    # sum them for the day, then multiply by 247.1 to convert to acres
    daily_detected_acres_estimate = sum(scan * track, na.rm = TRUE) * 247.1, 
    .groups = "drop"
  )

# Build Final Databases for Faceted Figures
final_analysis_timeseries <- daily_satellite_summaries %>%
  inner_join(daily_progression, by = c("mtbs_event_id", "acq_date" = "REPORT_TO_DATE")) %>%
  as.data.table()

final_perimeters_spatial <- mtbs_compact %>%
  select(event_id, geometry) %>%
  as_tibble()

# Export final analytical datasets
save(final_analysis_timeseries, file = file.path("data", "fire_time_series_db.rda"))
save(final_perimeters_spatial, file = file.path("data", "fire_perimeters_db.rda"))
save(master_dataset, file = file.path("data", "unified_pixel_dataset.rda"))

message("--- Pipeline Complete. Data ready for visualization. ---")
#########




####### VISUALIZATION CODE (Separate Section for Clarity) #######
# load saved rda files
load(file.path("data", "fire_time_series_db.rda"))
load(file.path("data", "fire_perimeters_db.rda"))
load(file.path("data", "unified_pixel_dataset.rda"))


##### create figure
library(ggplot2)
library(patchwork)
library(dplyr)
library(sf)

create_fire_dashboard <- function(target_fire_id) {
  
  # ---------------------------------------------------------
  # 1. Filter Data for the Specific Fire
  # ---------------------------------------------------------
  polygon_data <- mtbs_compact %>% filter(event_id == target_fire_id)
  point_data <- master_dataset %>% filter(mtbs_event_id == target_fire_id)
  ts_data <- final_analysis_timeseries %>% filter(mtbs_event_id == target_fire_id)
  
  # Grab the fire name for the title (handle case where name might be missing)
  fire_name <- if(nrow(point_data) > 0) unique(point_data$INCIDENT_NAME)[1] else target_fire_id
  
  # ---------------------------------------------------------
  # 2. Build the Spatial Map (Panel A)
  # ---------------------------------------------------------
  plot_a <- ggplot() +
    geom_sf(data = polygon_data, fill = "white", color = "black", linewidth = 0.5) +
    geom_sf(data = point_data, aes(color = days_since_ign), size = 1.5, alpha = 0.8) +
    scale_color_viridis_c(name = "Days Since Ignition", option = "inferno", direction = -1) +
    theme_void() + 
    theme(legend.position = "bottom") +
    labs(title = paste("(a)", fire_name, "MTBS Perimeter and Detections"))
  
  # ---------------------------------------------------------
  # 3. Build the Time Series Plots (Panels B through K)
  # ---------------------------------------------------------
  # Common theme for the small plots to keep them clean
  ts_theme <- theme_classic() + 
    theme(axis.title.x = element_blank(),
          plot.title = element_text(size = 10, face = "bold"))
  
  # (b) Simple Fire Spread Rate
  plot_b <- ggplot(ts_data, aes(x = acq_date, y = daily_new_acres)) +
    geom_line() + geom_point(size = 1) +
    ts_theme + labs(title = "(b) ICS Spread Rate", y = "Acres/Day")
  
  # (c) Cumulative Burned Area
  plot_c <- ggplot(ts_data, aes(x = acq_date, y = daily_acres)) +
    geom_line() + geom_point(size = 1) +
    ts_theme + labs(title = "(c) ICS Burned Area", y = "Acres")
  
  # (d) Threatened Structures
  plot_d <- ggplot(ts_data, aes(x = acq_date, y = threatened_structures)) +
    geom_line() + geom_point(size = 1) +
    ts_theme + labs(title = "(d) Threatened Structures", y = "# Structures")
  
  # (e) Estimated IM Costs
  plot_e <- ggplot(ts_data, aes(x = acq_date, y = est_cost_m)) +
    geom_line() + geom_point(size = 1) +
    ts_theme + labs(title = "(e) Estimated IM Costs ($ Millions)", y = "Cost ($M)")
  
  # (f) Destroyed Structures
  plot_f <- ggplot(ts_data, aes(x = acq_date, y = destroyed_structures)) +
    geom_line() + geom_point(size = 1) +
    ts_theme + labs(title = "(f) Destroyed Structures", y = "# Structures")
  
  # (g) Total Assigned Personnel
  plot_g <- ggplot(ts_data, aes(x = acq_date, y = daily_personnel)) +
    geom_line() + geom_point(size = 1) +
    ts_theme + labs(title = "(g) Total Assigned Personnel", y = "# Personnel")
  
  # (h) Evacuations Ordered
  plot_h <- ggplot(ts_data, aes(x = acq_date, y = evacuations)) +
    geom_line() + geom_point(size = 1) +
    ts_theme + labs(title = "(h) Evacuations Ordered", y = "# Evacuations")
  
  # (i) Total Aerial Resources
  plot_i <- ggplot(ts_data, aes(x = acq_date, y = aerial_resources)) +
    geom_line() + geom_point(size = 1) +
    ts_theme + labs(title = "(i) Total Aerial Resources", y = "# Aerial")
  
  # (j) Satellite Detected Area (NEW)
  plot_j <- ggplot(ts_data, aes(x = acq_date, y = daily_detected_acres_estimate)) +
    geom_line() + geom_point(size = 1) +
    ts_theme + theme(axis.title.x = element_text()) +
    labs(title = "(j) Sat. Detected Area (Est.)", x = "Report Date", y = "Acres")
  
  # (k) Daily Maximum FRP (NEW)
  plot_k <- ggplot(ts_data, aes(x = acq_date, y = daily_max_frp)) +
    geom_line() + geom_point(size = 1) +
    ts_theme + theme(axis.title.x = element_text()) +
    labs(title = "(k) Max Fire Radiative Power", x = "Report Date", y = "FRP (MW)")
  
  # ---------------------------------------------------------
  # 4. Assemble the Dashboard
  # ---------------------------------------------------------
  # We now have 5 plots stacked in each of the right-hand columns
  dashboard <- plot_a + 
    (plot_b / plot_d / plot_f / plot_h / plot_j) + 
    (plot_c / plot_e / plot_g / plot_i / plot_k) +
    plot_layout(widths = c(2, 1, 1))
  
  return(dashboard)
}

# Generate the dashboard
dash <- create_fire_dashboard("VA3859507831020001029")

dash

# Since we added more plots, we might need to increase the height slightly so they don't squish
ggsave("shenandoah_complex_dashboard.png", plot = dash, width = 14, height = 10, dpi = 300)


#######
library(stringr)

# ---------------------------------------------------------
# Helper Function: Generate Dashboard by Fire Name
# ---------------------------------------------------------
plot_fire_by_name <- function(target_name) {
  
  # 1. Search for the name (case-insensitive) in the master dataset
  matches <- final_analysis_timeseries %>%
    filter(str_detect(toupper(INCIDENT_NAME), toupper(target_name))) %>%
    # Pull relevant info to help you identify the right fire
    select(mtbs_event_id, INCIDENT_NAME, POO_STATE, DISCOVERY_DATE, FINAL_ACRES) %>%
    distinct() %>%
    arrange(desc(DISCOVERY_DATE))
  
  # 2. Handle the results
  if (nrow(matches) == 0) {
    stop("❌ No fires found matching that name. Try a partial name (e.g., 'SHENANDOAH' instead of 'SHENANDOAH COMPLEX').")
    
  } else if (nrow(matches) > 1) {
    message("⚠️ Multiple fires found with that name! Here are your options:")
    print(matches)
    message("\nCopy the desired 'mtbs_event_id' from above and run:")
    message("create_fire_dashboard('PASTE_ID_HERE')")
    
  } else {
    message(paste("✅ Found exactly one match! Generating dashboard for:", matches$INCIDENT_NAME[1]))
    
    # Run your existing plotting function using the identified ID
    dash <- create_fire_dashboard(matches$mtbs_event_id[1])
    return(dash)
  }
}

# If there is only one match, this will instantly return the plot!
my_plot <- plot_fire_by_name("BIGHORN")
my_plot

# Generate the dashboard
dash <- create_fire_dashboard("AZ3237811092720200606")

dash

# Since we added more plots, we might need to increase the height slightly so they don't squish
ggsave("bighorn_stats.png", plot = dash, width = 14, height = 10, dpi = 300)
########