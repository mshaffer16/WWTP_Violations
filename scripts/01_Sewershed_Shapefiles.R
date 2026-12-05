### 01_Sewershed_Shapefiles.R
# AUTHOR: Marlee Shaffer, PhD
# DATE CREATED: May 17, 2026
# LAST UPDATED: May 28, 2026
# USE: Takes the EPA Sewersheds Data and links the polygons to the NDPES IDs. 
#      Generates an un-ticked multi-region map layout ensuring boundaries overlay points.

## INPUTS
# Downloaded in script: Current Release data 
# Evaluated from pipeline: ECHO_Clean.csv

##  OUTPUTS:
# sewershed_metadata.rds 
# national_sewershed_dashboard.png

## SECTIONS: 
# 0. Download Sewershed Shapefiles
# 1. Check Layers and Load Polygons
# 2. Load Crosswalk Table
# 3. Join to Polygons
# 4. Process Spatial Data & Filter Jurisdictions
# 5. Build Dynamic Multi-Region Map Layers
# 6. Save Outputs 

library(sf)
library(ggplot2)
library(dplyr)
library(readr)
library(patchwork)

# ==============================================================================
# 0. Download Sewershed Shapefiles (if needed)
# ==============================================================================
sewershed_zip_url <- "https://github.com/USEPA/Sewersheds/raw/main/Current_Release.zip"
dest_zip          <- file.path(echo_dir, "Current_Release.zip")
sewershed_path    <- file.path(echo_dir, "sewersheds_shapefiles")

if (!file.exists(dest_zip)) {
  message("Downloading EPA National Sewershed data (this may take a moment)...")
  download.file(sewershed_zip_url, destfile = dest_zip, mode = "wb")
  unzip(dest_zip, exdir = sewershed_path)
  message("Unzipped sewershed shapefiles successfully.")
}

# ==============================================================================
# 1. Check Layers and Load Polygons
# ==============================================================================
st_layers(file.path(sewershed_path, "V_1_1.gpkg"))

message("Loading sewershed spatial polygons...")
sewershed_polygons <- st_read(
  file.path(sewershed_path, "V_1_1.gpkg"), 
  layer = "sewersheds"
) %>% 
  rename_with(tolower)

# ==============================================================================
# 2. Load Crosswalk Table
# ==============================================================================
message("Loading CWNS-to-NPDES crosswalk...")
crosswalk_raw <- read_csv(
  file.path(sewershed_path, "CWNS_NPDES_Crosswalk.csv"),
  col_types = cols(.default = col_character())
) %>% 
  rename_with(tolower)

# Clean the crosswalk to ensure clean joining keys
cwns_npdes_bridge <- crosswalk_raw %>%
  dplyr::select(
    cwns_id,
    npdes_id = permit_number
  ) %>%
  filter(!is.na(cwns_id), !is.na(npdes_id)) %>%
  distinct(npdes_id, .keep_all = TRUE) # Ensure 1-to-1 or 1-to-many lookup

# ==============================================================================
# 3. Join to Polygons
# ==============================================================================
sewersheds_with_npdes <- sewershed_polygons %>%
  inner_join(cwns_npdes_bridge, by = "cwns_id")

if ("state_code" %in% names(sewersheds_with_npdes)) {
  sewersheds_with_npdes <- sewersheds_with_npdes %>% mutate(state = state_code)
} else if ("state_alpha" %in% names(sewersheds_with_npdes)) {
  sewersheds_with_npdes <- sewersheds_with_npdes %>% mutate(state = state_alpha)
} else if ("st" %in% names(sewersheds_with_npdes)) {
  sewersheds_with_npdes <- sewersheds_with_npdes %>% mutate(state = st)
} else {
  # If it is already named 'state', just keep it as-is
  message("  [NOTE] State column already named 'state' or unidentifiable.")
}

message("Successfully linked ", nrow(sewersheds_with_npdes), " sewershed polygons to NPDES permits!")

# ==============================================================================
# 4. Process Spatial Data & Filter Jurisdictions
# ==============================================================================
message("Loading and projecting facility coordinates...")
echo_potw <- read_csv(file.path(proc_dir, "ECHO_Clean.csv"), col_types = cols(.default = col_character()))

if (!"permit_status_code" %in% names(echo_potw)) {
  message("  [NOTE] permit_status_code not found in ECHO_Clean.csv — adding 'UNK' placeholder.")
  echo_potw <- echo_potw %>% mutate(permit_status_code = "UNK")
} else {
  echo_potw <- echo_potw %>%
    mutate(permit_status_code = coalesce(permit_status_code, "UNK"))
}

# Convert POTW data frame to an sf spatial object
potw_sf <- echo_potw %>%
  mutate(lon = as.numeric(lon), lat = as.numeric(lat)) %>%
  filter(!is.na(lon), !is.na(lat)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4269) # NAD83 base assumption

# Define clear geopolitical boundary sets
conus_states <- c(
  "AL","AR","AZ","CA","CO","CT","DC","DE","FL","GA","IA","ID","IL","IN","KS",
  "KY","LA","MA","MD","ME","MI","MN","MO","MS","MT","NC","ND","NE","NH","NJ",
  "NM","NV","NY","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT","VA","VT",
  "WA","WI","WV","WY"
)

# Custom specialized projections for layout components
crs_conus  <- st_crs("+proj=aea +lat_1=29.5 +lat_2=45.5 +lat_0=37.5 +lon_0=-96 +x_0=0 +y_0=0 +datum=NAD83 +units=m +no_defs")
crs_alaska <- st_crs("+proj=aea +lat_1=55 +lat_2=65 +lat_0=50 +lon_0=-154 +x_0=0 +y_0=0 +datum=NAD83 +units=m +no_defs")
crs_hawaii <- st_crs("+proj=aea +lat_1=8 +lat_2=18 +lat_0=13 +lon_0=-157 +x_0=0 +y_0=0 +datum=NAD83 +units=m +no_defs")

# ==============================================================================
# 5. Build Dynamic Multi-Region Map Layers
# ==============================================================================
message("Rendering separate regional map projections...")

# Core mapping function ensuring points hide below hollow borders, ticks removed via theme_void
build_status_layered_map <- function(pts_sf, poly_sf, regional_crs, show_legend = FALSE, limit_to_polygons = FALSE) {
  
  # Project components safely to the target local CRS
  pts_projected  <- st_transform(pts_sf, regional_crs)
  poly_projected <- st_transform(poly_sf, regional_crs)
  
  p <- ggplot() +
    # Layer 1 (BOTTOM): POTW Points color-coded by their active/inactive status flag
    geom_sf(data = pts_projected, 
            aes(color = permit_status_code), # <-- Dynamic Status Coloring
            shape = 16,                      # Standard solid circle
            size = 0.9, 
            alpha = 0.6) +
    
    # Layer 2 (TOP): Sewersheds changed to a crisp, neutral charcoal frame 
    # This prevents color collisions with your point statuses
    geom_sf(data = poly_projected, 
            aes(linetype = "Sewershed Boundary (V1.1)"), 
            fill = NA, 
            color = "#2B2D42",               
            linewidth = 0.35) +
    
    # Define a clean, distinct color palette for permit statuses
    scale_color_manual(
      values = c(
        "EFF" = "#1B9E77",  # Vibrant Green for Active/Effective
        "EXP" = "#D95F02",  # Bright Orange for Expired
        "TRM" = "#7570B3",  # Deep Purple for Terminated
        "ADC" = "#E7298A",  # Pink for Administrative Closeouts
        "PND" = "#E6AB02",  # Yellow-Gold for Pending
        "NON" = "#666666",   # Muted Gray for None/Unspecified
        "UNK" = "#AAAAAA"   # Unknown
      ), 
      name = "Permit Status",
      na.value = "#A6CEE3"  # Light blue fallback for missing data strings
    ) +
    
    scale_linetype_manual(values = c("Sewershed Boundary (V1.1)" = "solid"), name = "Boundaries") +
    theme_void() + 
    theme(
      panel.background = element_rect(fill = "#F8F9FA", color = NA),
      plot.title       = element_text(size = 10, face = "bold", hjust = 0.05, vjust = -1),
      plot.margin      = margin(2, 2, 2, 2, "pt")
    )
  
  # Keep the bounding box constraint to slice away far-flung broken coordinates
  if (limit_to_polygons && nrow(poly_projected) > 0) {
    bbox <- st_bbox(poly_projected)
    p <- p + coord_sf(xlim = c(bbox["xmin"], bbox["xmax"]), 
                      ylim = c(bbox["ymin"], bbox["ymax"]), 
                      expand = TRUE, datum = NA)
  } else {
    p <- p + coord_sf(datum = NA)
  }
  
  if (!show_legend) p <- p + theme(legend.position = "none")
  return(p)
}

# --- Build Individual Visual Subplots ---
plot_conus <- build_status_layered_map(
  pts_sf = potw_sf %>% filter(fac_state %in% conus_states),
  poly_sf = sewersheds_with_npdes %>% filter(state %in% conus_states),
  regional_crs = crs_conus, 
  show_legend = TRUE,
  limit_to_polygons = TRUE
) + 
  theme(legend.position = "bottom", 
        legend.box = "vertical",
        plot.title = element_text(face = "bold", size = 16, hjust = 0.5)) + 
  labs(title = "CONUS ECHO POTWS and EPA Sewershed Boundaries")

# ==============================================================================
# 6. Save Outputs
# ==============================================================================
message("Writing data models and final visual dashboard layers to disk...")

saveRDS(sewersheds_with_npdes, file.path(proc_dir, "sewershed_metadata.rds"))

ggsave(
  filename = file.path(proc_dir, "national_sewershed_dashboard.png"),
  plot     = plot_conus,
  width    = 12,
  height   = 9,
  dpi      = 400,
  bg       = "white"
)

message("\n--- Script Complete: Outputs saved successfully! ---")

state_poly <- sewersheds_with_npdes %>% filter(state == "PA")
state_pts  <- potw_sf %>% filter(fac_state == "PA")

# Calculate a tight bounding box around state of interest
state_bbox <- st_bbox(st_transform(state_poly, crs_conus))

state_zoom_map <- ggplot() +
  geom_sf(
    data = st_transform(state_pts, crs_conus), 
    aes(color = permit_status_code), 
    shape = 16, 
    size = 1.5,
    alpha = 0.75
  ) +
  geom_sf(
    data = st_transform(state_poly, crs_conus), 
    fill = NA, 
    color = "#2B2D42", # Sleek charcoal line
    linewidth = 0.5
  ) +

  scale_color_manual(
    values = c(
      "EFF" = "#1B9E77",  # Vibrant Green for Active/Effective
      "EXP" = "#D95F02",  # Bright Orange for Expired
      "TRM" = "#7570B3",  # Deep Purple for Terminated
      "ADC" = "#E7298A",  # Pink for Administrative Closeouts
      "PND" = "#E6AB02",  # Yellow-Gold for Pending
      "NON" = "#666666"   # Muted Gray for None/Unspecified
    ), 
    name = "Permit Status",
    na.value = "#A6CEE3"
  ) +

  coord_sf(
    xlim = c(state_bbox["xmin"], state_bbox["xmax"]), 
    ylim = c(state_bbox["ymin"], state_bbox["ymax"]), 
    datum = NA
  ) +
  
  theme_minimal() + 
  theme(
    plot.title       = element_text(face = "bold", size = 12),
    plot.background  = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "#F8F9FA", color = NA),
    legend.position  = "right"
  )

# Display the map locally to your console layout
print(state_zoom_map)

ggsave(
  filename = file.path(proc_dir, "state_potw_sewershed.png"),
  plot     = state_zoom_map,
  width    = 8,
  height   = 5,
  dpi      = 400,
  bg       = "white"
)

