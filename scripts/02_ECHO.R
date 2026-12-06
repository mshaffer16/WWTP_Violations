### 02_ECHO_Violations_Master.R
# AUTHOR: Marlee Shaffer, PhD
# DATE CREATED: April 2, 2026
# LAST UPDATED: Decemeber 5, 2026
# USE: Takes ECHO data from multiple source files and produces two outputs:
#   (A) echo_panel.rds: 1 row per facility × year (panel format)
#   (B) echo_clean.rds: 1 row per facility, cross-sectional (for BRF modeling)

# SECTIONS:
# 0.  User Inputs and Checkpoint Creation
# 1.  Facility Metadata: FRS
# 2.  FRS Coordinates
# 3.  Outfall Coordinates
# 4.  SIC/NAICS from NPDES
# 5.  Permit Attributes
# 6.  Permit Components + Limits
# 7.  Effluent & Compliance Violations
# 8.  SNC Flags
# 9.  Formal Enforcement
# 10. DMR Reporting Completeness
# 11. Build Facility Structural Registry (Spine)
# 12. Aggregate Violations (panel + cross-sectional)
# 13. Assemble Panel Dataset (facility × year)
# 14. Assemble Cross-Sectional Dataset (facility level)
# 15. POTW Filter
# 16. QC Diagnostics
# 17. Save Outputs

# ==============================================================================
# 0. User Inputs and Checkpoint Creation
# ==============================================================================
STUDY_START <- as.Date("1993-01-01")
STUDY_END   <- as.Date("2023-12-31")
STUDY_YEARS <- 1993:2023

# Set RESUME_FROM to the last successfully completed checkpoint index.
RESUME_FROM <- 10   # <-- currently good through section 10

# Checkpoint resume loader — runs unconditionally at startup
chk <- function(n, label, obj_name) {
  path <- file.path(proc_dir, sprintf("chk_%02d_%s.rds", n, label))
  if (RESUME_FROM >= n && file.exists(path)) {
    message(sprintf("[RESUME] Loading checkpoint %d: %s", n, label))
    assign(obj_name, readRDS(path), envir = .GlobalEnv)
  }
}

chk(1,  "frs_universe",    "frs_universe")
chk(2,  "frs_coords",      "frs_coords_npdes")
chk(3,  "outfall_coords",  "outfall_coords")
chk(4,  "sic_naics",       "chk4")
chk(5,  "icis_permits",    "icis_permits")
chk(6,  "permit_limits",   "chk6")
chk(7,  "eff_violations",  "eff_violations")
chk(8,  "qncr",            "chk8")
chk(9,  "enforcement",     "chk9")
chk(10, "dmr",             "chk10")

# Unpack named list checkpoints loaded above
if (exists("chk4")) { permit_industry_universe <- chk4 }
if (exists("chk6")) { regulatory_universe <- chk6 }
if (exists("chk8")) { qncr_annual <- chk8$annual_lagged; qncr_facility <- chk8$facility }
if (exists("chk9")) {
  enforcement_timeline <- chk9$timeline
  enforcement_annual   <- chk9$annual
  enforcement_facility <- chk9$facility
}
if (exists("chk10")) { dmr_annual <- chk10$annual; dmr_facility <- chk10$facility }

# =============================================================================
# 1. Facility Metadata: FRS
# =============================================================================
# FRS is the master EPA facility registry. ICIS and NPDES are subsets of FRS.
# FRS covers all environmental programs, so it needs to be filtered to 
# NPDES-permitted facilities with POTW SIC/NAICS codes.

if (RESUME_FROM < 1) {
  message("1. Facility Metadata: FRS")
  
  # Fast Database Stream Processing via DuckDB
  message("\n--- Validating DuckDB Virtual Views ---")
  
  # Re-open DuckDB connection if it was lost (e.g. R was restarted after 00_Setup)
  if (!exists("con") || !DBI::dbIsValid(con)) {
    message("  [INFO] DuckDB connection not found — re-opening...")
    con <- DBI::dbConnect(duckdb::duckdb())
  }
  
  # Build frs_base from FRS_FACILITIES.csv
  # frs_base is the raw facility table that all Section 1 joins build on.
  message("  Reading FRS_FACILITIES.csv...")
  fac_path <- file.path(frs_dir, "FRS_FACILITIES.csv")
  if (!file.exists(fac_path)) stop("FRS_FACILITIES.csv not found at: ", fac_path)
  
  # Actual column names
  frs_header <- read_csv(fac_path, n_max = 0,
                         col_types = cols(.default = col_character()),
                         progress = FALSE) %>%
    rename_with(make_clean_names) %>%
    names()
  
  message("  FRS_FACILITIES columns: ", paste(frs_header, collapse = ", "))
  
  # Coordinate columns
  lat_col <- intersect(frs_header, c("latitude83", "latitude_measure", "fac_lat",
                                     "latitudedecimal", "lat"))[1]
  lon_col <- intersect(frs_header, c("longitude83", "longitude_measure", "fac_long",
                                     "longitudedecimal", "lon"))[1]
  
  if (is.na(lat_col) || is.na(lon_col)) {
    stop("Cannot find lat/lon columns in FRS_FACILITIES.csv.\n",
         "Available columns: ", paste(frs_header, collapse = ", "))
  }
  message("  Using coordinate columns: lat=", lat_col, "  lon=", lon_col)
  
  # Name/location columns
  name_col    <- intersect(frs_header, c("primary_name",   "facility_name", "fac_name"))[1]
  state_col   <- intersect(frs_header, c("state_code",     "fac_state",     "state"))[1]
  county_col  <- intersect(frs_header, c("county_name",    "fac_county",    "county"))[1]
  zip_col     <- intersect(frs_header, c("zip_code",       "fac_zip",       "postal_code"))[1]
  region_col  <- intersect(frs_header, c("epa_region_code","fac_epa_region","epa_region"))[1]
  
  # Build the select vector from whatever actually exists
  keep_cols <- na.omit(c("registry_id", lat_col, lon_col,
                         name_col, state_col, county_col, zip_col, region_col))
  
  frs_base <- read_csv(
    fac_path,
    col_types = cols(.default = col_character()),
    na        = c("", "NA", "N/A", "NULL", "."),
    progress  = FALSE
  ) %>%
    rename_with(make_clean_names) %>%
    filter(!is.na(registry_id)) %>%
    select(all_of(keep_cols)) %>%
    # Rename coordinate cols to canonical lat/lon
    rename(lat = all_of(lat_col),
           lon = all_of(lon_col)) %>%
    mutate(lat = as.numeric(lat),
           lon = as.numeric(lon)) %>%
    # Rename optional descriptor cols to canonical names if present
    { if (!is.na(name_col)   && name_col   != "fac_name")
      rename(., fac_name   = all_of(name_col))   else . } %>%
    { if (!is.na(state_col)  && state_col  != "fac_state")
      rename(., fac_state  = all_of(state_col))  else . } %>%
    { if (!is.na(county_col) && county_col != "fac_county")
      rename(., fac_county = all_of(county_col)) else . } %>%
    { if (!is.na(zip_col)    && zip_col    != "fac_zip")
      rename(., fac_zip    = all_of(zip_col))    else . } %>%
    { if (!is.na(region_col) && region_col != "fac_epa_region")
      rename(., fac_epa_region = all_of(region_col)) else . }
  
  message("  frs_base: ", format(nrow(frs_base), big.mark = ","), " facilities loaded")
  
  # Append raw_prog to your required views collection
  required_views <- list(
    raw_fac   = "FRS_FACILITIES.csv",
    raw_naics = "FRS_NAICS_CODES.csv",
    raw_sic   = "FRS_SIC_CODES.csv",
    raw_prog  = "FRS_PROGRAM_LINKS.csv"
  )
  
  for (view_name in names(required_views)) {
    if (!dbExistsTable(con, view_name)) {
      csv_file_name <- required_views[[view_name]]
      csv_path <- file.path(frs_dir, csv_file_name)
      
      if (file.exists(csv_path)) {
        message("  Registering missing view [", view_name, "] from: ", csv_file_name)
        dbExecute(con, sprintf("
        CREATE OR REPLACE VIEW %s AS 
        SELECT * FROM read_csv_auto('%s', ALL_VARCHAR=TRUE);
      ", view_name, csv_path))
      } else {
        stop("  CRITICAL ERROR: Source file not found for view [", view_name, "] at: ", csv_path)
      }
    } else {
      message("  View [", view_name, "] is already active in current session.")
    }
  }
  
  # Process NAICS Codes
  message("  Processing NAICS classifications...")
  frs_naics <- tbl(con, "raw_naics") %>%
    rename_with(make_clean_names) %>%
    filter(!is.na(registry_id)) %>%
    select(registry_id, naics_code) %>%
    collect() %>%
    group_by(registry_id) %>%
    summarise(
      naics_codes        = paste(unique(naics_code), collapse = "|"),
      # Explicitly isolate wastewater utilities vs overall water sector
      is_potw_naics      = any(naics_code == "221320", na.rm = TRUE),
      is_water_sector    = any(str_starts(as.character(naics_code), "2213"), na.rm = TRUE),
      .groups = "drop"
    )
  
  # Process SIC Codes
  message("  Processing SIC classifications...")
  frs_sic_clean <- tbl(con, "raw_sic") %>%
    rename_with(make_clean_names) %>%
    filter(!is.na(registry_id)) %>%
    select(registry_id, sic_code) %>%
    collect() %>%
    group_by(registry_id) %>%
    summarise(
      sic_codes   = paste(unique(sic_code), collapse = "|"),
      is_potw_sic = any(sic_code %in% c("4952", "4941", "4953"), na.rm = TRUE),
      .groups = "drop"
    )
  
  # Process Program Links
  # This is needed to connect to the sewershed shapefiles
  message("  Building cross-program bridge (NPDES & CWNS)...")
  frs_programs <- tbl(con, "raw_prog") %>%
    rename_with(make_clean_names) %>%
    filter(!is.na(registry_id)) %>%
    select(registry_id, pgm_sys_acrnm, pgm_sys_id) %>%
    collect() %>%
    group_by(registry_id) %>%
    summarise(
      programs  = paste(unique(pgm_sys_acrnm), collapse = "|"),
      has_npdes = any(pgm_sys_acrnm %in% c("NPDES", "ICIS-NPDES"), na.rm = TRUE),
      
      # Retain all tracking permit strings
      npdes_ids = paste(unique(pgm_sys_id[pgm_sys_acrnm %in% c("NPDES", "ICIS-NPDES")]), collapse = "|"),
      
      # Establish a deterministic single primary permit to prevent cross-validation leakage
      npdes_id_primary = pgm_sys_id[pgm_sys_acrnm %in% c("NPDES", "ICIS-NPDES")][1],
      
      # CRITICAL ADDITION: Extract the CWNS tracking ID to link your GeoPackage sewershed boundaries!
      cwns_id_primary  = pgm_sys_id[pgm_sys_acrnm == "CWNS"][1],
      .groups = "drop"
    )
  
  dbDisconnect(con, shutdown = TRUE)
  
  # Assemble Master Universe
  message("  Assembling master FRS cross-sectional universe...")
  frs_universe <- frs_base %>%
    left_join(frs_naics,     by = "registry_id") %>%
    left_join(frs_sic_clean, by = "registry_id") %>%
    left_join(frs_programs,  by = "registry_id")
  
  # Diagnostics
  message("  FRS universe: ", nrow(frs_universe), " facilities")
  message("  With NPDES link: ", sum(frs_universe$has_npdes, na.rm = TRUE))
  message("  With Linked Sewershed (CWNS): ", sum(!is.na(frs_universe$cwns_id_primary)))
  message("  With POTW SIC:   ", sum(frs_universe$is_potw_sic, na.rm = TRUE))
  message("  With Sewage NAICS (221320): ", sum(frs_universe$is_potw_naics, na.rm = TRUE))
  
  saveRDS(frs_universe, file.path(proc_dir, "chk_01_frs_universe.rds"))
  message("  [CHECKPOINT] Saved chk_01_frs_universe.rds")
}

# =============================================================================
# 2. FRS COORDINATES: NPDES ID BRIDGE
# =============================================================================
if (RESUME_FROM < 2) {
  message("\n2. FRS coordinates: NPDES ID Bridge")
  
  frs_coords_npdes <- frs_universe %>%
    # Filter for valid coordinate pairs and primary wastewater permits
    filter(
      has_npdes, 
      !is.na(lat), 
      !is.na(lon),
      !is.na(npdes_id_primary), 
      npdes_id_primary != ""
    ) %>%
    # Select the primary permit ID alongside the tracking IDs
    select(
      npdes_id = npdes_id_primary, 
      cwns_id  = cwns_id_primary,
      frs_lat  = lat, 
      frs_lon  = lon, 
      registry_id
    ) %>%
    # Safety deduplication check: Ensure no duplicate NPDES records exist
    group_by(npdes_id) %>%
    dplyr::slice(1) %>%
    ungroup()
  
  message("  FRS coords cleanly matched to ", nrow(frs_coords_npdes), " primary NPDES IDs")
  message("  Sewershed links preserved: ", sum(!is.na(frs_coords_npdes$cwns_id)))
  
  saveRDS(frs_coords_npdes, file.path(proc_dir, "chk_02_frs_coords.rds"))
  message("  [CHECKPOINT] Saved chk_02_frs_coords.rds")
} 

# Checks
frs_coords_npdes <- readRDS(file.path(proc_dir, "chk_02_frs_coords.rds"))
message("Total NPDES facilities with coords: ", nrow(frs_coords_npdes))
message("% with valid CONUS coords: ", round(
  mean(between(frs_coords_npdes$frs_lon, -130, -60) & 
         between(frs_coords_npdes$frs_lat,  23,   52), na.rm = TRUE) * 100, 1), "%")
message("Missing lat: ", sum(is.na(frs_coords_npdes$frs_lat)))

# Total NPDES facilities with coords: 893906
# % with valid CONUS coords: 98.7%
# Missing lat: 0

# =============================================================================
# 3. OUTFALL COORDINATES (fallback for missing FRS coords)
# =============================================================================
if (RESUME_FROM < 3) {
  message("\n--- 3. Outfall coordinates (fallback) ---")
  
  outfall_path <- file.path(npdes_dir, "NPDES_PERM_FEATURE_COORDS.csv")
  
  outfall_raw <- read_csv(
    outfall_path,
    col_select = any_of(c(
      "EXTERNAL_PERMIT_NMBR", "PERM_FEATURE_NMBR",
      "LATITUDE_MEASURE", "LONGITUDE_MEASURE"
    )),
    col_types = cols(
      EXTERNAL_PERMIT_NMBR = col_character(),
      PERM_FEATURE_NMBR    = col_character(),
      LATITUDE_MEASURE     = col_double(),
      LONGITUDE_MEASURE    = col_double()
    ),
    na = c("", "NA", "N/A", "NULL", ".")
  ) %>% rename_with(make_clean_names)
  
  outfall_coords <- outfall_raw %>%
    rename(npdes_id = external_permit_nmbr) %>%
    filter(
      !is.na(npdes_id),
      !is.na(latitude_measure),
      !is.na(longitude_measure),
      latitude_measure  != 0,
      longitude_measure != 0,
      between(latitude_measure,  -15,  72),
      between(longitude_measure, -180, -60)
    ) %>%
    group_by(npdes_id) %>%
    summarise(
      out_lat = mean(latitude_measure, na.rm = TRUE),
      out_lon = mean(longitude_measure, na.rm = TRUE),
      .groups = "drop"
    )
  
  message("  Valid fallback outfall coordinate profiles loaded: ", nrow(outfall_coords))
  saveRDS(outfall_coords, file.path(proc_dir, "chk_03_outfall_coords.rds"))
  message("  [CHECKPOINT] Saved chk_03_outfall_coords.rds")
}

# Checks
outfall_coords <- readRDS(file.path(proc_dir, "chk_03_outfall_coords.rds"))
message("Outfall fallback profiles: ", nrow(outfall_coords))
message("Coord range — lat: ", round(min(outfall_coords$out_lat),1), 
        " to ", round(max(outfall_coords$out_lat),1))

# Outfall fallback profiles: 226307
# Coord range — lat: -14.3 to 71.3

# =============================================================================
# 4. SIC / NAICS FROM NPDES (permit-level, more specific than FRS)
# =============================================================================
if (RESUME_FROM < 4) {
  message("\n4. NPDES-level SIC/NAICS")
  
  # Define Strict Wastewater Classifications
  # SIC 4952 = Sewerage Systems (POTWs). 
  # Excluded: 4941 (Water Supply) and 4953 (Refuse Systems / Landfills)
  WASTEWATER_SICS  <- c("4952") 
  
  # NAICS 221320 = Sewage Treatment Facilities.
  # Excluded: 221310 (Water Supply) and 221330 (Steam/Air-Conditioning Supply)
  WASTEWATER_NAICS <- c("221320")
  
  # Permit SIC Codes 
  sic_path <- file.path(npdes_dir, "NPDES_SICS.csv")
  
  sics_by_permit <- read_csv(
    sic_path,
    col_select = any_of(c("EXTERNAL_PERMIT_NMBR", "NPDES_ID", "PERMIT_ID", 
                          "SIC_CODE", "SIC", "SIC_CD")),
    col_types = cols(.default = col_character()),
    na = c("", "NA", "N/A", "NULL", "."),
    progress = FALSE
  ) %>% 
    rename_with(make_clean_names) %>% 
    rename_with(~ "npdes_id", .cols = any_of(c("npdes_id", "external_permit_nmbr", "permit_id"))) %>% 
    rename_with(~ "sic_code", .cols = any_of(c("sic_code", "sic", "sic_cd"))) %>% 
    filter(!is.na(npdes_id), !is.na(sic_code)) %>% 
    group_by(npdes_id) %>% 
    summarise(
      permit_sic_codes   = paste(unique(sic_code), collapse = "|"),
      permit_is_potw_sic = any(sic_code %in% WASTEWATER_SICS, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Permit NAICS Codes
  naics_path <- file.path(npdes_dir, "NPDES_NAICS.csv")
  
  naics_by_permit <- read_csv(
    naics_path,
    col_select = any_of(c("EXTERNAL_PERMIT_NMBR", "NPDES_ID", "PERMIT_ID", 
                          "NAICS_CODE", "NAICS", "NAICS_CD")),
    col_types = cols(.default = col_character()),
    na = c("", "NA", "N/A", "NULL", "."),
    progress = FALSE
  ) %>% 
    rename_with(make_clean_names) %>% 
    rename_with(~ "npdes_id", .cols = any_of(c("npdes_id", "external_permit_nmbr", "permit_id"))) %>% 
    rename_with(~ "naics_code", .cols = any_of(c("naics_code", "naics", "naics_cd"))) %>% 
    filter(!is.na(npdes_id), !is.na(naics_code)) %>% 
    group_by(npdes_id) %>% 
    summarise(
      permit_naics_codes   = paste(unique(naics_code), collapse = "|"),
      permit_is_potw_naics = any(naics_code %in% WASTEWATER_NAICS, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Consolidate into a Unified Flat Lookup Table
  message("  Consolidating permit industry classifications...")
  permit_industry_universe <- full_join(sics_by_permit, naics_by_permit, by = "npdes_id") %>% 
    mutate(
      # Coalesce flags into a definitive, logical model filter
      is_clean_wastewater_sector = coalesce(permit_is_potw_sic, FALSE) | coalesce(permit_is_potw_naics, FALSE)
    )
  
  message("  Total unique permits processed: ", nrow(permit_industry_universe))
  message("  Verified clean wastewater permits: ", sum(permit_industry_universe$is_clean_wastewater_sector))
  
  saveRDS(permit_industry_universe, file.path(proc_dir, "chk_04_sic_naics.rds"))
  message("  [CHECKPOINT] Saved chk_04_sic_naics.rds")
} 

# Checks
chk4 <- readRDS(file.path(proc_dir, "chk_04_sic_naics.rds"))
message("Total permits: ",    nrow(chk4))
# Total permits: 643598
message("POTW permits: ",     sum(chk4$is_clean_wastewater_sector))
# POTW permits: 50344
message("SIC-only POTWs: ",   sum(chk4$permit_is_potw_sic  & !chk4$permit_is_potw_naics, na.rm=TRUE))
# SIC-only POTWs: 169
message("NAICS-only POTWs: ", sum(!chk4$permit_is_potw_sic &  chk4$permit_is_potw_naics, na.rm=TRUE))
# NAICS-only POTWs: 517
message("Both flags: ",       sum(chk4$permit_is_potw_sic  &  chk4$permit_is_potw_naics, na.rm=TRUE))
# Both flags: 13496

# =============================================================================
# 5. PERMIT ATTRIBUTES: ICIS_PERMITS.csv
# =============================================================================
if (RESUME_FROM < 5) {
  message("\n 5. Permit attributes (ICIS_PERMITS)")
  
  # Stream Input Using Optimized Variable Selection
  icis_permits_path <- file.path(npdes_dir, "ICIS_PERMITS.csv")
  
  icis_permits_raw <- read_csv(
    icis_permits_path,
    col_select = any_of(c(
      "EXTERNAL_PERMIT_NMBR", "VERSION_NMBR", "EFFECTIVE_DATE", "EXPIRATION_DATE",
      "ISSUE_DATE", "ORIGINAL_ISSUE_DATE", "TOTAL_DESIGN_FLOW_NMBR", 
      "ACTUAL_AVERAGE_FLOW_NMBR", "MAJOR_MINOR_STATUS_FLAG", "PERMIT_TYPE_CODE",
      "PERMIT_STATUS_CODE", "FACILITY_TYPE_INDICATOR", "RNC_TRACKING_FLAG",
      "PRETREATMENT_INDICATOR_CODE", "RAD_WBD_HUC12S", "STATE_WATER_BODY", "STATE_WATER_BODY_NAME"
    )),
    col_types = cols(.default = col_character()),
    na = c("", "NA", "N/A", "NULL", ".")
  ) %>% rename_with(make_clean_names)
  
  # Deal with dates properly
  parse_echo_date <- function(x) {
    suppressWarnings(coalesce(
      ymd(x),                                 
      mdy(x),                                 
      dmy(x),
      parse_date_time(x, orders = c("d-b-y", "d-b-Y", "dby", "dbY"), quiet = TRUE) %>% as.Date()
    ))
  }
  
  # Standardize Continuous and Categorical Features
  message("  Parsing longitudinal permit engineering tracking records...")
  icis_permits_processed <- icis_permits_raw %>%
    mutate(
      npdes_id               = external_permit_nmbr,
      version_nmbr           = as.integer(version_nmbr),
      
      permit_effective_date  = parse_echo_date(effective_date),
      permit_expiration_date = parse_echo_date(expiration_date),
      permit_issue_date      = parse_echo_date(issue_date),
      permit_original_date   = parse_echo_date(original_issue_date),
      
      design_flow_mgd        = as.numeric(total_design_flow_nmbr),
      actual_avg_flow_mgd    = as.numeric(actual_average_flow_nmbr),
      
      permit_major           = major_minor_status_flag == "M",
      is_municipal           = facility_type_indicator == "MUN",
      
      has_pretreatment       = !is.na(pretreatment_indicator_code) & 
        !(pretreatment_indicator_code %in% c("", "0", "N")),
      
      rnc_tracked            = rnc_tracking_flag == "Y",
      
      huc12_primary          = str_extract(coalesce(rad_wbd_huc12s, ""), "^[0-9]{12}")
    ) %>%
    filter(!is.na(npdes_id), !is.na(version_nmbr)) %>%
    select(
      npdes_id, version_nmbr, permit_type_code, permit_status_code,
      permit_effective_date, permit_expiration_date, permit_issue_date, permit_original_date,
      design_flow_mgd, actual_avg_flow_mgd, permit_major, is_municipal,
      has_pretreatment, rnc_tracked, huc12_primary, state_water_body, state_water_body_name
    )
  
  # Establish Time-Varying Intervals for Panel Alignment
  message("  Constructing version-controlled validity timeline intervals...")
  icis_permits_timeline <- icis_permits_processed %>%
    arrange(npdes_id, version_nmbr) %>%
    group_by(npdes_id) %>%
    mutate(
      # The start window is when this specific permit version goes active
      version_start = coalesce(permit_effective_date, permit_issue_date),
      
      # The end window is the day before the NEXT version takes over.
      # If it's the latest version, it extends out past our study horizon.
      version_end = lead(version_start) - 1,
      version_end = coalesce(version_end, as.Date("2026-12-31")) 
    ) %>%
    ungroup() %>%
    mutate(
      # Calculate time-variant facility age relative to version initialization
      facility_age_yrs = as.numeric(difftime(version_start, 
                                             coalesce(permit_original_date, version_start), 
                                             units = "days")) / 365.25,
      facility_age_yrs = if_else(facility_age_yrs < 0 | is.na(facility_age_yrs), 0, facility_age_yrs),
      
      # Clean and trim the loading ratio feature to remove raw reporting data noise
      hydraulic_loading_ratio = actual_avg_flow_mgd / design_flow_mgd,
      hydraulic_loading_ratio = case_when(
        is.na(hydraulic_loading_ratio) | is.infinite(hydraulic_loading_ratio) | hydraulic_loading_ratio < 0 ~ NA_real_,
        hydraulic_loading_ratio > 3.0 ~ 3.0, # Cap severe reporting noise outliers at 300% capacity
        TRUE ~ hydraulic_loading_ratio
      )
    )
  
  message("  Permit tracking versions structured for panel: ", nrow(icis_permits_timeline))
  message("  Unique facility footprints captured: ", length(unique(icis_permits_timeline$npdes_id)))
  
  saveRDS(icis_permits_timeline, file.path(proc_dir, "chk_05_icis_permits.rds"))
  message("  [CHECKPOINT] Saved chk_05_icis_permits.rds")
}

icis <- readRDS(file.path(proc_dir, "chk_05_icis_permits.rds"))
message("Permit versions: ",   nrow(icis))
# Permit versions: 1645982
message("Unique facilities: ", n_distinct(icis$npdes_id))
# Unique facilities: 1154646
message("Missing design flow: ", round(mean(is.na(icis$design_flow_mgd)) * 100, 1), "%")
# Missing design flow: 83%
message("Major permits: ",     sum(icis$permit_major, na.rm = TRUE))
# Major permits: 30578

# =============================================================================
# 6. PERMIT COMPONENTS + LIMITS
# =============================================================================
# NPDES_PERM_COMPONENTS.csv has only 3 columns in this download:
#   external_permit_nmbr, component_type_code, component_type_desc
#   permit program components (STORMWATER, PRETREATMENT, BIOSOLIDS, POTW, etc.)

if (RESUME_FROM < 6) {
  message("\n 6. Permit components")
  
  perm_comp_path <- file.path(npdes_dir, "NPDES_PERM_COMPONENTS.csv")
  
  perm_comp_raw <- read_csv(
    perm_comp_path,
    col_select = any_of(c("EXTERNAL_PERMIT_NMBR", "COMPONENT_TYPE_CODE", "COMPONENT_TYPE_DESC")),
    col_types = cols(.default = col_character()),
    na = c("", "NA", "N/A", "NULL", ".")
  ) %>% rename_with(make_clean_names)
  
  perm_components <- perm_comp_raw %>%
    rename(npdes_id = external_permit_nmbr) %>%
    filter(!is.na(npdes_id)) %>%
    group_by(npdes_id) %>%
    summarise(
      component_types       = paste(unique(na.omit(component_type_code)), collapse = "|"),
      has_stormwater_comp   = any(str_detect(toupper(coalesce(component_type_code, "")), "SW|STORM"), na.rm = TRUE),
      has_pretreatment_comp = any(str_detect(toupper(coalesce(component_type_code, "")), "PT|PRETREAT"), na.rm = TRUE),
      has_biosolids_comp    = any(str_detect(toupper(coalesce(component_type_code, "")), "BS|BIOSOL"), na.rm = TRUE),
      has_cso_comp          = any(str_detect(toupper(coalesce(component_type_code, "")), "CSO"), na.rm = TRUE),
      .groups = "drop"
    )
  
  message("\n Permit limits")
  limits_path <- file.path(npdes_dir, "NPDES_LIMITS.csv")
  
  if (file.exists(limits_path)) {
    
    limits_raw <- read_csv(
      limits_path,
      col_select = any_of(c(
        "EXTERNAL_PERMIT_NMBR", "PARAMETER_CODE", "PARAMETER_DESC",
        "LIMIT_TYPE_CODE", "STAY_TYPE_CODE", "LIMIT_SEASON_ID"
      )),
      col_types = cols(.default = col_character()),
      na        = c("", "NA", "N/A", "NULL", "."),
      progress  = TRUE
    ) %>% rename_with(make_clean_names)
    
    permit_limits <- limits_raw %>%
      rename(npdes_id = external_permit_nmbr) %>%
      filter(
        # Exclude stayed parameters and purely informational monitoring parameters
        is.na(stay_type_code) | stay_type_code == "",
        toupper(coalesce(limit_type_code, "")) %in% c("ENF", "IMP", "", "REQ")
      ) %>%
      mutate(
        p_code = coalesce(parameter_code, ""),
        p_desc = toupper(coalesce(parameter_desc, ""))
      ) %>%
      group_by(npdes_id) %>%
      summarise(
        # Nutrients (Code 00610 = Ammonia, 00600 = Total Nitrogen, etc.)
        has_n_limit = any(p_code %in% c("00610", "00625", "00600", "00630", "00546") | 
                            str_detect(p_desc, "NITROGEN|NITRATE|NITRITE|NH3|AMMONIA|TKN|\\bTN\\b"), na.rm = TRUE),
        
        has_p_limit = any(p_code %in% c("00665", "00671", "49571") | 
                            str_detect(p_desc, "PHOSPHOR|\\bTP\\b|\\bTDP\\b"), na.rm = TRUE),
        
        # Core Conventional Pollutants (Code 00310 = BOD5, 00530 = TSS)
        has_bod_limit = any(p_code %in% c("00310", "00344", "80082") | 
                              str_detect(p_desc, "BOD|CBOD|BIOCHEM"), na.rm = TRUE),
        
        has_tss_limit = any(p_code %in% c("00530", "00535", "00545") | 
                              str_detect(p_desc, "TSS|TOTAL SUSP|RESIDUE"), na.rm = TRUE),
        
        # Pathogens (Code 00612 = Fecal Coliform, 74055 = E. Coli)
        has_pathogen_limit = any(p_code %in% c("00612", "74055", "31616", "51594") | 
                                   str_detect(p_desc, "COLIFORM|E\\.?COLI|FECAL|ENTEROCOC"), na.rm = TRUE),
        
        # Heavy Metals
        has_metals_limit = any(p_code %in% c("01051", "01042", "01092", "01027", "01034", "71900") | 
                                 str_detect(p_desc, "\\bLEAD\\b|\\bCOPPER\\b|ZINC|CADMIUM|CHROMIUM|MERCURY|ARSENIC|NICKEL"), na.rm = TRUE),
        
        # Structural Complexity Indexes
        n_limited_params    = n_distinct(parameter_code, na.rm = TRUE),
        has_seasonal_limits = any(!is.na(limit_season_id) & limit_season_id != "", na.rm = TRUE),
        .groups = "drop"
      )
    
  } else {
    message("  [WARNING] NPDES_LIMITS.csv fallback initialized.")
    permit_limits <- tibble(
      npdes_id            = character(),
      has_n_limit         = logical(),
      has_p_limit         = logical(),
      has_bod_limit       = logical(),
      has_tss_limit       = logical(),
      has_pathogen_limit  = logical(),
      has_metals_limit    = logical(),
      n_limited_params    = integer(),
      has_seasonal_limits = logical()
    )
  }
  
  message("  Assembling single feature table...")
  regulatory_universe <- full_join(perm_components, permit_limits, by = "npdes_id") %>%
    mutate(across(starts_with("has_"), ~ coalesce(.x, FALSE))) %>%
    mutate(n_limited_params = coalesce(n_limited_params, 0L))
  
  message("  Total parsed regulatory profiles: ", nrow(regulatory_universe))
  message("  Facilities carrying active CSO overflows: ", sum(regulatory_universe$has_cso_comp))
  
  saveRDS(regulatory_universe, file.path(proc_dir, "chk_06_permit_limits.rds"))
  message("  [CHECKPOINT] Saved chk_06_permit_limits.rds")
}

# Checks
chk6 <- readRDS(file.path(proc_dir, "chk_06_permit_limits.rds"))
message("Regulatory profiles: ", nrow(chk6))
# Regulatory profiles: 834922
message("Has N limit: ",   sum(chk6$has_n_limit,        na.rm=TRUE))
# Has N limit: 47563
message("Has P limit: ",   sum(chk6$has_p_limit,        na.rm=TRUE))
# Has P limit: 31224
message("Has CSO: ",       sum(chk6$has_cso_comp,       na.rm=TRUE))
# Has CSO: 856
message("Has stormwater: ",sum(chk6$has_stormwater_comp,na.rm=TRUE))
# Has stormwater: 704759

# =============================================================================
# 7. EFFLUENT & COMPLIANCE VIOLATIONS — NPDES_EFF_VIOLATIONS.csv
# =============================================================================
# Isolates physical effluent limit exceedances from administrative paper-work 
# omissions (M&R). Generates clean, distinct target label footprints to ensure 
# your Random Forest model evaluates clear, unpolluted physical signals.

if (RESUME_FROM < 7) {
  message("\n7. Effluent and Compliance Violations")
  
  eff_viol_path <- file.path(npdes_dir, "NPDES_EFF_VIOLATIONS.csv")
  
  # Column Selection
  eff_viol_raw <- read_csv(
    eff_viol_path,
    col_select = any_of(c(
      "NPDES_ID", "EXTERNAL_PERMIT_NMBR", "PERMIT_ID", 
      "MONITORING_PERIOD_END_DATE", 
      "PARAMETER_CODE", "PARAMETER_DESC", 
      "VIOLATION_CODE", "RNC_DETECTION_CODE",
      "DAYS_LATE", "NODI_CODE"
    )),
    col_types = cols(.default = col_character()),
    na = c("", "NA", "N/A", "NULL", "."),
    progress = TRUE
  ) %>% 
    rename_with(make_clean_names) %>%
    rename_with(~ "npdes_id", .cols = any_of(c("npdes_id", "external_permit_nmbr", "permit_id")))
  
  message("  Raw event rows loaded: ", nrow(eff_viol_raw))
  
  #  Clean Formats & Parameter Classification 
  eff_violations_processed <- eff_viol_raw %>%
    mutate(
      monitoring_period_end_date = coalesce(
        ymd(monitoring_period_end_date),
        mdy(monitoring_period_end_date)
      ),
      year = year(monitoring_period_end_date),
      
      # Handle days_late safely since it exists in your schema
      days_late = as.numeric(days_late),
      days_late = if_else(is.na(days_late) | days_late < 0, 0, days_late),
      
      p_code      = coalesce(parameter_code, ""),
      param_upper = toupper(coalesce(parameter_desc, ""))
    ) %>%
    filter(
      !is.na(npdes_id),
      monitoring_period_end_date >= STUDY_START,
      monitoring_period_end_date <= STUDY_END
    ) %>%
    # Parameter Classification Engine
    mutate(
      viol_type = case_when(
        p_code %in% c("00610", "00625", "00600", "00630", "00546") | 
          str_detect(param_upper, "NITROGEN|NITRATE|NITRITE|NH3|AMMONIA|TKN|\\bTN\\b") ~ "nutrient_n",
        
        p_code %in% c("00665", "00671", "49571") | 
          str_detect(param_upper, "PHOSPHOR|\\bTP\\b|\\bTDP\\b|\\bSRP\\b")             ~ "nutrient_p",
        
        p_code %in% c("00310", "00344", "80082") | 
          str_detect(param_upper, "BOD|CBOD|BIOCHEM.*OXYGEN")                          ~ "bod",
        
        p_code %in% c("00530", "00535", "00545") | 
          str_detect(param_upper, "TSS|TOTAL SUSP")                                    ~ "tss",
        
        p_code %in% c("00612", "74055", "31616", "51594") | 
          str_detect(param_upper, "COLIFORM|E\\.?COLI|ENTEROCOC|FECAL")                 ~ "pathogen",
        
        p_code %in% c("01051", "01042", "01092", "01027", "01034", "71900") | 
          str_detect(param_upper, "\\bLEAD\\b|\\bCOPPER\\b|ZINC|CADMIUM|CHROMIUM")     ~ "metals",
        
        p_code == "00300" | str_detect(param_upper, "DISSOLVED OXYGEN|\\bDO\\b")       ~ "dissolved_oxygen",
        p_code == "00400" | str_detect(param_upper, "\\bPH\\b")                        ~ "ph",
        p_code == "00056" | str_detect(param_upper, "\\bFLOW\\b|DISCHARGE RATE")       ~ "flow",
        TRUE                                                                           ~ "other"
      ),
      
      # Clean Target Evaluation Framework using available columns
      is_effluent_viol = coalesce(rnc_detection_code == "E", violation_code %in% c("E90", "C20", "E00")) & !violation_code %in% c("D10", "D90"),
      is_mr_viol       = coalesce(rnc_detection_code == "D", violation_code %in% c("D10", "D11", "D12", "D13", "D90"))
    )
  
  # Roll Up Events to Monthly Facility Observations
  message("  Rolling up individual violations to facility-month records...")
  eff_violations_summary <- eff_violations_processed %>%
    group_by(npdes_id, monitoring_period_end_date, year) %>%
    summarise(
      total_effluent_violations = sum(is_effluent_viol, na.rm = TRUE),
      total_mr_violations       = sum(is_mr_viol, na.rm = TRUE),
      
      # Adjusted logic: Drop max exceedance calculation, but capture structural tags
      mean_days_late            = mean(days_late, na.rm = TRUE),
      primary_nodi_code         = paste(unique(nodi_code[!is.na(nodi_code)]), collapse = "|"),
      violated_types            = paste(unique(viol_type[is_effluent_viol]), collapse = "|"),
      
      label_any_effluent_viol   = any(is_effluent_viol, na.rm = TRUE),
      label_any_mr_viol         = any(is_mr_viol, na.rm = TRUE),
      .groups = "drop"
    )
  
  message("  Clean records in study frame: ", nrow(eff_violations_summary))
  message("  Unique facility-months with effluent violations: ", sum(eff_violations_summary$label_any_effluent_viol))
  
  saveRDS(eff_violations_summary, file.path(proc_dir, "chk_07_eff_violations.rds"))
  message("  [CHECKPOINT] Saved chk_07_eff_violations.rds")
}

# Checks
eff <- readRDS(file.path(proc_dir, "chk_07_eff_violations.rds"))
message("Facility-month records: ",   format(nrow(eff), big.mark=","))
# Facility-month records: 2,774,112
message("Any effluent violation: ",   format(sum(eff$label_any_effluent_viol), big.mark=","))
# Any effluent violation: 1,142,765
message("Violation prevalence: ",     round(mean(eff$label_any_effluent_viol)*100, 1), "%")
# Violation prevalence: 41.2%
message("Unique facilities: ",        n_distinct(eff$npdes_id))
# Unique facilities: 116145
message("Year range: ",               min(eff$year, na.rm=TRUE), "-", max(eff$year, na.rm=TRUE))
# Year range: 1993-2023

# Violation type breakdown
eff %>% 
  filter(label_any_effluent_viol) %>%
  pull(violated_types) %>%
  str_split("\\|") %>%
  unlist() %>%
  table() %>%
  sort(decreasing = TRUE) %>%
  print()

# =============================================================================
# 8. SNC FLAGS — NPDES_QNCR_HISTORY.csv
# =============================================================================
if (RESUME_FROM < 8) {
  message("\n8. Quarterly noncompliance (SNC)")
  
  qncr_path <- file.path(npdes_dir, "NPDES_QNCR_HISTORY.csv")
  
  # Read and rename columns
  qncr_raw <- read_csv(
    qncr_path,
    col_select = any_of(c(
      "NPDES_ID", "EXTERNAL_PERMIT_NMBR", "PERMIT_ID", 
      "YEARQTR", "YEAR_QTR",                           
      "HLRNC", "SNC_FLAG", "RNC_TRACKING_FLAG", "QNCR_STATUS_CODE",
      # Include your new engineered violation count vectors
      "NUME90Q", "NUMCVDT", "NUMSVCD", "NUMPSCH", "NUMD8090Q"
    )),
    col_types = cols(.default = col_character()),
    na = c("", "NA", "N/A", "NULL", "."),
    progress = FALSE
  ) %>% 
    rename_with(make_clean_names) %>%
    rename_with(~ "npdes_id", .cols = any_of(c("npdes_id", "external_permit_nmbr", "permit_id"))) %>%
    rename_with(~ "yearqtr_val", .cols = any_of(c("yearqtr", "year_qtr"))) %>%
    rename_with(~ "raw_snc_indicator", .cols = any_of(c("qncr_status_code", "hlrnc", "snc_flag", "rnc_tracking_flag")))
  
  message("  Raw history records loaded: ", nrow(qncr_raw))
  
  # Clean Formats
  qncr_processed <- qncr_raw %>%
    filter(!is.na(npdes_id), !is.na(yearqtr_val)) %>%
    mutate(
      year    = as.integer(str_sub(yearqtr_val, 1, 4)),
      quarter = as.integer(str_sub(yearqtr_val, 5, 5)),
      
      # Safely convert character counts to clean model-ready numbers
      num_effluent_viols  = coalesce(as.numeric(nume90q), 0),
      num_schedule_viols  = coalesce(as.numeric(numcvdt), 0),
      num_single_ev_viols = coalesce(as.numeric(numsvcd), 0),
      num_perm_sch_viols  = coalesce(as.numeric(numpsch), 0),
      num_reporting_viols = coalesce(as.numeric(numd8090q), 0)
    ) %>%
    filter(year %in% STUDY_YEARS) %>%
    mutate(
      # Evaluate whether the quarter was flagged as an active Significant Non-Compliance window
      is_snc = toupper(coalesce(raw_snc_indicator, "")) %in% c("S", "Y", "E", "X")
    )
  
  # Lagged Rolling Annual Histories
  # Summarizes metrics across all four quarters of year T, then shifts the 
  # timeline forward by 1 year so it functions as a predictor for year T+1.
  message("  Generating lagged compliance history matrices...")
  qncr_annual_lagged <- qncr_processed %>%
    group_by(npdes_id, year) %>%
    summarise(
      any_snc_year          = any(is_snc, na.rm = TRUE),
      n_snc_quarters         = sum(is_snc, na.rm = TRUE),
      total_effluent_viols  = sum(num_effluent_viols, na.rm = TRUE),
      total_schedule_viols  = sum(num_schedule_viols, na.rm = TRUE),
      total_single_ev_viols = sum(num_single_ev_viols, na.rm = TRUE),
      total_reporting_viols = sum(num_reporting_viols, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      match_year = year + 1
    ) %>%
    select(
      npdes_id, 
      year = match_year, 
      hist_prev_year_any_snc       = any_snc_year,
      hist_prev_year_snc_qtrs      = n_snc_quarters,
      hist_prev_year_effluent_cnt  = total_effluent_viols,
      hist_prev_year_schedule_cnt  = total_schedule_viols,
      hist_prev_year_single_ev_cnt = total_single_ev_viols,
      hist_prev_year_reporting_cnt = total_reporting_viols
    ) %>%
    filter(year %in% STUDY_YEARS)
  
  # Cross-Sectional Lifetime Profile
  # Creates a long-term baseline profile for every utility across the country.
  qncr_facility_profile <- qncr_processed %>%
    group_by(npdes_id) %>%
    summarise(
      hist_lifetime_any_snc        = any(is_snc, na.rm = TRUE),
      hist_lifetime_snc_qtrs       = sum(is_snc, na.rm = TRUE),
      hist_lifetime_effluent_cnt   = sum(num_effluent_viols, na.rm = TRUE),
      hist_lifetime_schedule_cnt   = sum(num_schedule_viols, na.rm = TRUE),
      hist_lifetime_single_ev_cnt  = sum(num_single_ev_viols, na.rm = TRUE),
      hist_lifetime_reporting_cnt  = sum(num_reporting_viols, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Consolidate and Save 
  message("  Unique facilities evaluated in QNCR profile: ", nrow(qncr_facility_profile))
  message("  Facilities flagged with chronic SNC histories: ", sum(qncr_facility_profile$hist_lifetime_any_snc))
  
  saveRDS(
    list(annual_lagged = qncr_annual_lagged, facility = qncr_facility_profile),
    file.path(proc_dir, "chk_08_qncr.rds")
  )
  message("  [CHECKPOINT] Saved chk_08_qncr.rds")
}

# Checks
chk8 <- readRDS(file.path(proc_dir, "chk_08_qncr.rds"))
message("Annual lagged rows: ",  format(nrow(chk8$annual_lagged), big.mark=","))
# Annual lagged rows: 2,159,756
message("Facility profiles: ",   format(nrow(chk8$facility),      big.mark=","))
# Facility profiles: 553,126
message("Ever SNC: ",            sum(chk8$facility$hist_lifetime_any_snc))
# Ever SNC: 31365
message("% ever SNC: ",          round(mean(chk8$facility$hist_lifetime_any_snc)*100,1), "%")
# % ever SNC: 5.7%

# ==============================================================================
# 9. FORMAL ENFORCEMENT — consent orders
# ==============================================================================
if (RESUME_FROM < 9) {
  message("\n9. Formal enforcement")
  
  enf_path <- file.path(npdes_dir, "NPDES_FORMAL_ENFORCEMENT_ACTIONS.csv")
  
  enforcement_raw <- read_csv(
    enf_path,
    col_select = any_of(c(
      "NPDES_ID", "SETTLEMENT_ENTERED_DATE", "ENF_TYPE_CODE", "ENF_TYPE_DESC",
      "FED_PENALTY_ASSESSED_AMT", "STATE_LOCAL_PENALTY_AMT"
    )),
    col_types = cols(.default = col_character()),
    na = c("", "NA", "N/A", "NULL", "."),
    progress = FALSE
  ) %>%
    rename_with(make_clean_names) %>%
    rename_with(~ "npdes_id",    .cols = any_of(c("npdes_id", "external_permit_nmbr"))) %>%
    rename_with(~ "raw_date_str",.cols = any_of(c("settlement_entered_date", "settlement_date", "action_date"))) %>%
    rename_with(~ "raw_type_str",.cols = any_of(c("enf_type_code", "action_type")))
  
  message("  Raw enforcement records: ", nrow(enforcement_raw))
  
  enforcement_clean <- enforcement_raw %>%
    filter(!is.na(npdes_id), !is.na(raw_date_str)) %>%
    mutate(
      action_date      = suppressWarnings(coalesce(mdy(raw_date_str), ymd(raw_date_str))),
      action_year      = year(action_date),
      fed_penalty      = coalesce(as.numeric(fed_penalty_assessed_amt), 0),
      state_penalty    = coalesce(as.numeric(state_local_penalty_amt), 0),
      total_penalty    = fed_penalty + state_penalty,
      raw_type_str     = toupper(coalesce(raw_type_str, "")),
      raw_desc_upper   = toupper(coalesce(enf_type_desc, "")),
      is_consent_order = str_detect(raw_type_str, "CO|CD|AO") |
        str_detect(raw_desc_upper, "CONSENT|ORDER|DECREE")
    ) %>%
    filter(!is.na(action_date), action_year >= (min(STUDY_YEARS) - 5))
  
  # Rolling oversight intervals (3 yr for consent orders, 1 yr for others)
  enforcement_timeline <- enforcement_clean %>%
    select(npdes_id, action_date, is_consent_order, total_penalty) %>%
    arrange(npdes_id, action_date) %>%
    mutate(
      oversight_start = action_date,
      oversight_end   = if_else(is_consent_order,
                                action_date + days(1095),
                                action_date + days(365))
    )
  
  # Annual summary (for panel)
  enforcement_annual <- enforcement_clean %>%
    filter(action_year %in% STUDY_YEARS) %>%
    group_by(npdes_id, year = as.integer(action_year)) %>%
    summarise(
      any_enforcement_year      = TRUE,
      any_consent_order_year    = any(is_consent_order, na.rm = TRUE),
      total_penalties_year      = sum(total_penalty,    na.rm = TRUE),
      total_formal_actions_year = n(),
      .groups = "drop"
    )
  
  # Facility lifetime profile (for cross-section)
  enforcement_facility <- enforcement_clean %>%
    group_by(npdes_id) %>%
    summarise(
      hist_total_formal_actions = n(),
      hist_ever_consent_order   = any(is_consent_order),
      hist_total_penalties_paid = sum(total_penalty, na.rm = TRUE),
      hist_max_single_penalty   = max(total_penalty, na.rm = TRUE),
      .groups = "drop"
    )
  
  message("  Unique enforcement profiles: ", nrow(enforcement_facility))
  message("  Facilities with consent orders: ", sum(enforcement_facility$hist_ever_consent_order))
  message("  Total penalties tracked: $",
          format(sum(enforcement_facility$hist_total_penalties_paid), big.mark = ","))
  
  saveRDS(
    list(timeline = enforcement_timeline,
         annual   = enforcement_annual,
         facility = enforcement_facility),
    file.path(proc_dir, "chk_09_enforcement.rds")
  )
  message("  [CHECKPOINT] Saved chk_09_enforcement.rds")
}

# Raw enforcement records: 111229
# Unique enforcement profiles: 48285
# Facilities with consent orders: 27668
# Total penalties tracked: $9,578,979,365

# ==============================================================================
# 10. DMR REPORTING COMPLETENESS — npdes_dmrs_fy20XX.zip
# ==============================================================================
if (RESUME_FROM < 10) {
  message("\n10. DMR reporting completeness")
  
  dmr_zips <- list.files(
    echo_dir,
    pattern = "npdes_dmrs_fy20(1[0-9]|2[0-3])\\.zip",
    full.names = TRUE
  )
  message("  Found ", length(dmr_zips), " DMR archives")
  
  temp_chunk_dir <- file.path(proc_dir, "temp_dmr_chunks")
  if (!dir.exists(temp_chunk_dir)) dir.create(temp_chunk_dir, recursive = TRUE)
  
  process_dmr_chunk <- function(chunk, pos) {
    if (nrow(chunk) == 0) return(NULL)
    chunk %>%
      filter(!is.na(EXTERNAL_PERMIT_NMBR), !is.na(MONITORING_PERIOD_END_DATE)) %>%
      mutate(
        period_date = suppressWarnings(
          parse_date_time(MONITORING_PERIOD_END_DATE,
                          orders = c("mdy", "ymd", "mdy HMS", "ymd HMS"))
        ),
        year = year(period_date)
      ) %>%
      filter(year %in% STUDY_YEARS, !is.na(period_date)) %>%
      mutate(
        nodi_clean      = toupper(coalesce(NODI_CODE, "")),
        is_no_discharge = nodi_clean == "C"
      ) %>%
      select(npdes_id = EXTERNAL_PERMIT_NMBR, period_date, year, is_no_discharge)
  }
  
  for (i in seq_along(dmr_zips)) {
    b_name <- basename(dmr_zips[i])
    message(sprintf("  [%d/%d] Streaming: %s", i, length(dmr_zips), b_name))
    
    zip_contents <- unzip(dmr_zips[i], list = TRUE)
    dmr_csv      <- zip_contents$Name[str_detect(zip_contents$Name, "(?i)\\.csv$")][1]
    if (is.na(dmr_csv)) { message("    -> No CSV found. Skipping."); next }
    
    tryCatch({
      chunked_summary <- read_csv_chunked(
        unz(dmr_zips[i], dmr_csv),
        callback   = DataFrameCallback$new(process_dmr_chunk),
        chunk_size = 150000,
        col_types  = cols_only(
          EXTERNAL_PERMIT_NMBR       = col_character(),
          MONITORING_PERIOD_END_DATE = col_character(),
          NODI_CODE                  = col_character()
        ),
        na       = c("", "NA", "N/A", "NULL", "."),
        progress = FALSE
      )
      if (!is.null(chunked_summary) && nrow(chunked_summary) > 0) {
        chunk_summary <- chunked_summary %>%
          group_by(npdes_id, year, period_date) %>%
          summarise(is_inactive_no_flow = any(is_no_discharge, na.rm = TRUE), .groups = "drop")
        saveRDS(chunk_summary, file.path(temp_chunk_dir, paste0("chunk_", i, ".rds")))
        message(sprintf("Cached %s monthly profiles",
                        format(nrow(chunk_summary), big.mark = ",")))
        rm(chunk_summary)
      }
      rm(chunked_summary)
    }, error = function(e) message("[ERROR] ", e$message))
    gc()
  }
  
  # Re-assemble cached chunks
  message("  Re-assembling cached chunks...")
  cached_files <- list.files(temp_chunk_dir, pattern = "\\.rds$", full.names = TRUE)
  if (length(cached_files) == 0) stop("No DMR chunks cached — check STUDY_YEARS and zip contents.")
  
  dmr_monthly_compiled <- map_dfr(cached_files, readRDS)
  
  dmr_annual <- dmr_monthly_compiled %>%
    group_by(npdes_id, year) %>%
    summarise(
      n_months_submitted    = n_distinct(period_date),
      pct_complete_year     = pmin(n_months_submitted / 12, 1.0),
      has_no_discharge_year = any(is_inactive_no_flow, na.rm = TRUE),
      .groups = "drop"
    )
  
  dmr_facility <- dmr_annual %>%
    group_by(npdes_id) %>%
    summarise(
      n_years_reporting = n_distinct(year),
      pct_dmr_complete  = mean(pct_complete_year, na.rm = TRUE),
      has_no_discharge  = any(has_no_discharge_year, na.rm = TRUE),
      .groups = "drop"
    )
  
  rm(dmr_monthly_compiled); gc()
  unlink(temp_chunk_dir, recursive = TRUE)
  
  message("  DMR completeness computed for ",
          format(nrow(dmr_facility), big.mark = ","), " facilities.")
  saveRDS(list(annual = dmr_annual, facility = dmr_facility),
          file.path(proc_dir, "chk_10_dmr.rds"))
  message("  [CHECKPOINT] Saved chk_10_dmr.rds")
}

# Checks 
chk10 <- readRDS(file.path(proc_dir, "chk_10_dmr.rds"))

# Annual summary
message("Annual DMR rows: ",     format(nrow(chk10$annual),   big.mark = ","))
message("Unique facilities: ",   format(n_distinct(chk10$annual$npdes_id), big.mark = ","))
message("Year range: ",          min(chk10$annual$year), "–", max(chk10$annual$year))

# Facility profile
message("Facility profiles: ",   format(nrow(chk10$facility), big.mark = ","))
message("Mean DMR completeness: ",
        round(mean(chk10$facility$pct_dmr_complete, na.rm = TRUE) * 100, 1), "%")
message("Facilities with no-discharge years: ",
        sum(chk10$facility$has_no_discharge, na.rm = TRUE))

# Completeness distribution
quantile(chk10$facility$pct_dmr_complete, 
         probs = c(0, 0.1, 0.25, 0.5, 0.75, 0.9, 1), 
         na.rm = TRUE) %>% round(2) %>% print()

message("Annual component rows: ", format(nrow(chk10$annual), big.mark = ","))
message("Years covered: ", paste(sort(unique(chk10$annual$year)), collapse = ", "))
message("Avg months submitted per facility-year: ",
        round(mean(chk10$annual$n_months_submitted, na.rm = TRUE), 1))

# ==============================================================================
# 11. BUILD FACILITY SPINE
# ==============================================================================
if (RESUME_FROM < 11) {
  message("\n11. Building facility spine")
  
  # ICIS EXTERNAL_PERMIT_NMBR matches QNCR, DMR, and EFF_VIOLATIONS. 
    if (!exists("outfall_coords") || is.null(outfall_coords)) {
    outfall_coords <- tibble(npdes_id = character(), out_lat = numeric(), out_lon = numeric())
  }
  
  # One row per ICIS facility (most recent permit version)
  icis_spine <- icis_permits %>%
    arrange(npdes_id, desc(coalesce(permit_effective_date, as.Date("1900-01-01")))) %>%
    group_by(npdes_id) %>%
    dplyr::slice(1) %>%
    ungroup()
  
  message("  ICIS spine facilities: ", format(nrow(icis_spine), big.mark = ","))
  
  # Build FRS lookup keyed on ALL known NPDES IDs per facility
  # frs_universe$npdes_ids is a pipe-separated list of every permit ID FRS knows
  # about for each registry
  frs_lookup <- frs_universe %>%
    filter(has_npdes, !is.na(npdes_ids), npdes_ids != "") %>%
    select(registry_id, fac_name, fac_state, fac_county, fac_zip,
           fac_epa_region, lat, lon,
           naics_codes, is_water_sector, sic_codes, is_potw_sic,
           is_potw_naics, programs, npdes_ids) %>%
    mutate(npdes_id = str_split(npdes_ids, "\\|")) %>%
    tidyr::unnest(npdes_id) %>%
    mutate(npdes_id = str_trim(npdes_id)) %>%
    filter(!is.na(npdes_id), npdes_id != "") %>%
    group_by(npdes_id) %>%
    dplyr::slice(1) %>%
    ungroup() %>%
    select(-npdes_ids)
  
  message("  FRS lookup entries: ", format(nrow(frs_lookup), big.mark = ","))
  message("  ICIS IDs in FRS lookup: ",
          round(mean(icis_spine$npdes_id %in% frs_lookup$npdes_id)*100,1), "%")
  
  # Assemble spine
  facility_spine <- icis_spine %>%
    # FRS metadata (coordinates, state, county, SIC/NAICS from FRS)
    left_join(frs_lookup, by = "npdes_id") %>%
    # Permit-level SIC/NAICS from NPDES files (more specific than FRS)
    left_join(
      permit_industry_universe %>% select(
        npdes_id,
        npdes_sic_codes     = permit_sic_codes,
        is_potw_sic_npdes   = permit_is_potw_sic,
        npdes_naics_codes   = permit_naics_codes,
        is_potw_naics_npdes = permit_is_potw_naics
      ),
      by = "npdes_id"
    ) %>%
    # POTW flag: any of the four classification signals
    mutate(
      is_potw = coalesce(is_potw_sic,        FALSE) |
        coalesce(is_potw_sic_npdes,   FALSE) |
        coalesce(is_water_sector,     FALSE) |
        coalesce(is_potw_naics_npdes, FALSE) |
        coalesce(is_municipal,        FALSE)
    ) %>%
    # Regulatory components & limits
    left_join(regulatory_universe, by = "npdes_id") %>%
    # Coordinate fallback: FRS first, then outfall centroid
    left_join(outfall_coords, by = "npdes_id") %>%
    mutate(
      out_lat = if ("out_lat" %in% names(.)) as.numeric(out_lat) else NA_real_,
      out_lon = if ("out_lon" %in% names(.)) as.numeric(out_lon) else NA_real_,
      coord_source = case_when(
        !is.na(lat)     ~ "FRS",
        !is.na(out_lat) ~ "outfall",
        TRUE            ~ "missing"
      ),
      lat = coalesce(lat, out_lat),
      lon = coalesce(lon, out_lon)
    ) %>%
    select(-out_lat, -out_lon) %>%
    # Size class with state-median imputation for missing design flow
    mutate(
      log_design_flow_mgd = log10(coalesce(design_flow_mgd, 0.001) + 0.001),
      size_class = factor(
        case_when(
          is.na(design_flow_mgd)  ~ NA_character_,
          design_flow_mgd <= 0.1  ~ "very_small",
          design_flow_mgd <= 1.0  ~ "small",
          design_flow_mgd <= 10.0 ~ "medium",
          design_flow_mgd >  10.0 ~ "large",
          TRUE                    ~ NA_character_
        ),
        levels  = c("very_small", "small", "medium", "large"),
        ordered = TRUE
      )
    )
  
  message("  Facility spine rows: ", format(nrow(facility_spine), big.mark = ","))
  saveRDS(facility_spine, file.path(proc_dir, "chk_11_spine.rds"))
  message("  [CHECKPOINT] Saved chk_11_spine.rds")
  
} else if (file.exists(file.path(proc_dir, "chk_11_spine.rds"))) {
  message("[RESUME] Loading checkpoint 11: facility spine")
  facility_spine <- readRDS(file.path(proc_dir, "chk_11_spine.rds"))
}

# Checks 
spine <- readRDS(file.path(proc_dir, "chk_11_spine.rds"))

# Size and POTW filter
message("Total spine rows:      ", format(nrow(spine),               big.mark = ","))
message("POTW facilities:       ", format(sum(spine$is_potw, na.rm=TRUE), big.mark = ","))
message("Non-POTW:              ", format(sum(!spine$is_potw, na.rm=TRUE), big.mark = ","))

# Coordinate coverage
message("Coord source breakdown:")
print(count(spine, coord_source))

# Operational variable coverage (among POTWs only)
potw <- filter(spine, is_potw)
message("Missing design flow:   ", round(mean(is.na(potw$design_flow_mgd))*100,1), "%")
message("Missing facility age:  ", round(mean(is.na(potw$facility_age_yrs))*100,1), "%")
message("Has pretreatment:      ", sum(potw$has_pretreatment, na.rm=TRUE))
message("Has N limit:           ", sum(potw$has_n_limit,      na.rm=TRUE))
message("Has CSO:               ", sum(potw$has_cso_comp,     na.rm=TRUE))

# Size class distribution
message("Size class distribution:")
print(count(potw, size_class))

# Join coverage — what % of POTWs got each checkpoint joined
message("% POTWs with permit attributes: ",
        round(mean(!is.na(potw$permit_status_code))*100,1), "%")
message("% POTWs with any limit data:    ",
        round(mean(!is.na(potw$has_n_limit))*100,1), "%")

# ==============================================================================
# 12. AGGREGATE VIOLATIONS
# ==============================================================================
message("\n12. Aggregating violations: panel format")

# Helper to detect violation types inside the compiled string column
has_viol_type <- function(violated_types_col, pattern) {
  any(str_detect(coalesce(violated_types_col, ""), pattern), na.rm = TRUE)
}

viol_by_year <- eff_violations %>%
  group_by(npdes_id, year) %>%
  summarise(
    # Primary label
    any_effluent_viol = any(total_effluent_violations > 0, na.rm = TRUE),
    any_mr_viol       = any(total_mr_violations       > 0, na.rm = TRUE),
    # Sub-labels (swap any of these as BRF label without restructuring)
    viol_nutrient_n   = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "nutrient_n"),  na.rm = TRUE),
    viol_nutrient_p   = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "nutrient_p"),  na.rm = TRUE),
    viol_bod          = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "bod"),         na.rm = TRUE),
    viol_tss          = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "tss"),         na.rm = TRUE),
    viol_pathogen     = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "pathogen"),    na.rm = TRUE),
    viol_metals       = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "metals"),      na.rm = TRUE),
    viol_do_ph        = any(total_effluent_violations > 0 &
                              (str_detect(coalesce(violated_types,""), "dissolved_oxygen") |
                                 str_detect(coalesce(violated_types,""), "ph")),        na.rm = TRUE),
    n_effluent_viols  = sum(total_effluent_violations, na.rm = TRUE),
    n_viol_months     = n_distinct(monitoring_period_end_date[total_effluent_violations > 0]),
    .groups = "drop"
  ) %>%
  mutate(across(starts_with("any_") | starts_with("viol_"), as.integer))

message("  Facility-years with any effluent violation: ", sum(viol_by_year$any_effluent_viol))

#  Cross-sectional aggregation
message("\nAggregating violations: cross-sectional")

viol_by_facility <- eff_violations %>%
  group_by(npdes_id) %>%
  summarise(
    any_effluent_viol = any(total_effluent_violations > 0, na.rm = TRUE),
    any_mr_viol       = any(total_mr_violations       > 0, na.rm = TRUE),
    viol_nutrient_n   = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "nutrient_n"),  na.rm = TRUE),
    viol_nutrient_p   = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "nutrient_p"),  na.rm = TRUE),
    viol_bod          = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "bod"),         na.rm = TRUE),
    viol_tss          = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "tss"),         na.rm = TRUE),
    viol_pathogen     = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "pathogen"),    na.rm = TRUE),
    viol_metals       = any(total_effluent_violations > 0 &
                              str_detect(coalesce(violated_types,""), "metals"),      na.rm = TRUE),
    viol_do_ph        = any(total_effluent_violations > 0 &
                              (str_detect(coalesce(violated_types,""), "dissolved_oxygen") |
                                 str_detect(coalesce(violated_types,""), "ph")),        na.rm = TRUE),
    n_viol_months     = n_distinct(monitoring_period_end_date[total_effluent_violations > 0]),
    n_viol_years      = n_distinct(year[total_effluent_violations > 0]),
    first_viol_year   = if (any(total_effluent_violations > 0)) {
      as.integer(min(year[total_effluent_violations > 0], na.rm = TRUE))
    } else { NA_integer_ },
    .groups = "drop"
  ) %>%
  mutate(across(starts_with("any_") | starts_with("viol_"), as.integer))

message("Viol by year rows:      ", format(nrow(viol_by_year),     big.mark=","))
message("Viol by facility rows:  ", format(nrow(viol_by_facility), big.mark=","))
#  Facilities with any effluent violation: 61374
message("Any effluent (panel):   ", format(sum(viol_by_year$any_effluent_viol),     big.mark=","))
message("Any effluent (xsec):    ", format(sum(viol_by_facility$any_effluent_viol), big.mark=","))

# Violation type breakdown (cross-sectional)
viol_by_facility %>%
  select(starts_with("viol_")) %>%
  summarise(across(everything(), sum, na.rm=TRUE)) %>%
  pivot_longer(everything()) %>%
  arrange(desc(value)) %>%
  print()
# name            value
# viol_tss        36970
# viol_do_ph      29518
# viol_bod        25640
# viol_nutrient_n 17537
# viol_pathogen   17510
# viol_metals      6567
# viol_nutrient_p  3860

# ==============================================================================
# 13. ASSEMBLE PANEL DATASET (facility × year)
# ==============================================================================
message("\n 13. Assembling panel dataset")

# One row per facility in the spine (no duplicates)
clean_spine <- facility_spine %>%
  group_by(npdes_id) %>%
  dplyr::slice(1) %>%
  ungroup()

potw_ids <- clean_spine %>%
  filter(is_potw, !is.na(npdes_id)) %>%
  pull(npdes_id)

facility_year_grid <- tibble(npdes_id = potw_ids) %>%
  crossing(year = STUDY_YEARS)

echo_panel <- facility_year_grid %>%
  left_join(clean_spine,        by = "npdes_id") %>%
  left_join(viol_by_year,       by = c("npdes_id", "year")) %>%
  left_join(qncr_annual,        by = c("npdes_id", "year")) %>%
  left_join(enforcement_annual, by = c("npdes_id", "year")) %>%
  left_join(dmr_annual,         by = c("npdes_id", "year")) %>%
  mutate(
    across(starts_with("any_") | starts_with("viol_"), ~ replace_na(.x, 0L)),
    across(starts_with("any_") | starts_with("viol_"), as.integer),
    any_enforcement_year   = replace_na(any_enforcement_year,   FALSE),
    any_consent_order_year = replace_na(any_consent_order_year, FALSE)
  )

message("Panel rows:        ", format(nrow(echo_panel), big.mark=","))
message("Panel facilities:  ", format(n_distinct(echo_panel$npdes_id), big.mark=","))
message("Years in panel:    ", paste(range(echo_panel$year), collapse="–"))

# Check key joins landed
message("SNC join coverage: ", 
        round(mean(!is.na(echo_panel$hist_prev_year_any_snc))*100,1), "%")
message("DMR join coverage: ", 
        round(mean(!is.na(echo_panel$pct_dmr_complete))*100,1), "%")
message("Enf join coverage: ", 
        round(mean(!is.na(echo_panel$any_enforcement_year))*100,1), "%")

# ==============================================================================
# 14. ASSEMBLE CROSS-SECTIONAL DATASET (facility level)
# ==============================================================================
message("\n14. Assembling cross-sectional dataset")

echo_full <- clean_spine %>%
  left_join(viol_by_facility,     by = "npdes_id") %>%
  left_join(qncr_facility,        by = "npdes_id") %>%
  left_join(enforcement_facility, by = "npdes_id") %>%
  left_join(dmr_facility,         by = "npdes_id") %>%
  mutate(
    across(starts_with("any_") | starts_with("viol_"), ~ replace_na(.x, 0L)),
    across(starts_with("any_") | starts_with("viol_"), as.integer)
  )

message("Cross-section rows: ", format(nrow(echo_full), big.mark=","))

# Check all driver categories present
driver_check <- echo_full %>%
  select(any_of(c("log_design_flow_mgd","facility_age_yrs",
                  "hist_lifetime_any_snc","pct_dmr_complete",
                  "has_n_limit","has_cso_comp"))) %>%
  summarise(across(everything(), ~ round(mean(is.na(.))*100,1)))
message("Missing % for key drivers:")
print(pivot_longer(driver_check, everything(), 
                   names_to="var", values_to="pct_missing"))

# ==============================================================================
# 15. POTW FILTER
# ==============================================================================
message("\n15. POTW filter")

echo_panel_potw <- echo_panel %>% filter(is_potw)
echo_potw       <- echo_full  %>% filter(is_potw)

message("  Panel:         ", nrow(echo_panel), " → ", nrow(echo_panel_potw), " rows")
message("  Cross-section: ", nrow(echo_full),  " → ", nrow(echo_potw),       " facilities")
message("Panel after POTW filter:  ", format(nrow(echo_panel_potw), big.mark=","))
message("Xsec after POTW filter:   ", format(nrow(echo_potw),       big.mark=","))
message("Violation prevalence:     ", 
        round(mean(echo_potw$any_effluent_viol, na.rm=TRUE)*100,1), "%")

# Annual trend — make sure no year has 0 facilities
echo_panel_potw %>%
  group_by(year) %>%
  summarise(n = n(), pct_viol = round(mean(any_effluent_viol)*100,1)) %>%
  print(n=35)

# ==============================================================================
# 16. QC DIAGNOSTICS
# ==============================================================================
message("\n16. QC Diagnostics")

message("\n  Cross-sectional violation prevalence (%):")
echo_potw %>%
  select(any_effluent_viol, any_mr_viol, starts_with("viol_")) %>%
  summarise(across(everything(),
                   list(n   = ~ sum(.x, na.rm = TRUE),
                        pct = ~ round(mean(.x, na.rm = TRUE) * 100, 1)))) %>%
  pivot_longer(everything(), names_to = "metric", values_to = "value") %>%
  print(n = 40)

message("\n  Panel — annual violation rate (% facilities per year):")
echo_panel_potw %>%
  group_by(year) %>%
  summarise(
    pct_viol     = round(mean(any_effluent_viol, na.rm = TRUE) * 100, 1),
    n_facilities = n(),
    .groups = "drop"
  ) %>%
  print(n = 35)

message("\n  Key variable missingness (cross-sectional, %):")
echo_potw %>%
  select(any_of(c("lat", "lon", "design_flow_mgd", "facility_age_yrs",
                  "pct_dmr_complete", "any_effluent_viol",
                  "hist_lifetime_any_snc", "hist_total_formal_actions"))) %>%
  summarise(across(everything(), ~ round(mean(is.na(.)) * 100, 1))) %>%
  pivot_longer(everything(), names_to = "var", values_to = "pct_missing") %>%
  print()

message("\n  Coordinate source breakdown:")
print(count(echo_potw, coord_source))

message("\n  Size class distribution (cross-sectional):")
print(count(echo_potw, size_class))

message("\n  SNC prevalence (cross-sectional):")
echo_potw %>%
  summarise(
    n_any_snc = sum(hist_lifetime_any_snc, na.rm = TRUE),
    pct_snc   = round(mean(hist_lifetime_any_snc, na.rm = TRUE) * 100, 1)
  ) %>%
  print()

# ==============================================================================
# 17. SAVE OUTPUTS
# ==============================================================================
message("\n17. Saving outputs")

saveRDS(echo_panel_potw, file.path(proc_dir, "01_echo_panel.rds"))
saveRDS(echo_potw,       file.path(proc_dir, "01_echo_clean.rds"))
saveRDS(echo_full,       file.path(proc_dir, "01_echo_prefilt.rds"))
write_csv(echo_potw,     file.path(proc_dir, "ECHO_Clean.csv"))

message("  01_echo_panel.rds   — ",
        format(nrow(echo_panel_potw), big.mark = ","), " rows (facility × year, POTW only)")
message("  01_echo_clean.rds   — ",
        format(nrow(echo_potw),       big.mark = ","), " facilities (cross-sectional, POTW only)")
message("  01_echo_prefilt.rds — ",
        format(nrow(echo_full),       big.mark = ","), " facilities (pre-POTW filter)")
