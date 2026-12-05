### 00_CWA_Setup.R
# AUTHOR: Marlee Shaffer, PhD
# DATE CREATED: March 31, 2026
# LAST UPDATED: April 8, 2026
# USES: This script loads all of the necessary libraries and sets up the necessary
#       directories for running the spatiotemporal analysis on CWA violations

## INPUTS
# No inputs are required for this script 

## OUTPUTS
# No outputs are created

## SECTIONS
# 0. Load Libraries
# 1. Set Up Directories 

# ==============================================================================
# 0. Load Libraries 
# ==============================================================================
# Core Data Cleaning 
library(tidyverse)
library(lubridate)
library(janitor)
library(janitor)
library(readxl)
library(writexl)
library(data.table)
library(duckdb)
library(DBI)

# Spatial Libraries
library(sf)
library(terra)
library(exactextractr)
library(tigris)
library(rmapshaper)
library(nhdplusTools) 
library(ggspatial)

# Data Access 
library(prism)
library(tidycensus)

# Modeling with RF and Analysis
library(tidymodels)
library(themis)
library(ranger)
library(glmnet)
library(iml)
library(vip)
library(probably)
library(pROC)
library(caret)
library(ROSE)

# Visualization
library(ggplot2)
library(patchwork)
library(ggridges)
library(scales)
library(glue)
library(RColorBrewer)
library(ggrepel)

# ==============================================================================
# 1. Set Up Directories
# ==============================================================================
# Creates base directory based on the OS used
select_comp <- function(comp_type){
  if (comp_type == "PC"){
    direct_start <- "C:/Users/marle/OneDrive/Desktop/WWTP_Violations"
  } else if (comp_type == "MAC"){
    direct_start <- "/Users/marlee/Desktop/WWTP_Violations"
  }
  else {
    return("Incorrect computer type - please select PC or MAC")
  }
  return(direct_start)
}

# Select the computer type that is being used. 
# NOTE: The folder directories must match exactly for both computers for this 
# to work correctly. 
comp_type <- ifelse(.Platform$OS.type == "windows", "PC", "MAC")
direct_start <- select_comp(comp_type)

# Set working directory
setwd(direct_start)
out_dir <- file.path(direct_start, "processed_data")
dir.create(out_dir, showWarnings = FALSE)

# Set up raw data directory to ECHO data, NDPES data, and FRS data
echo_dir <- file.path(direct_start, "raw_data", "ECHO_Data")
npdes_dir <- file.path(echo_dir, "npdes_downloads")
frs_dir  <- file.path(echo_dir, "frs_downloads")
prism_dir <- file.path(direct_start, "raw_data", "PRISM_Data")
proc_dir <- file.path(direct_start, "processed_data")
sewershed_path <- file.path(echo_dir, "sewersheds_shapefiles")

# Base directory for new folders
spatio_start <- file.path(direct_start, "Spatiotemporal")

# Create folders
dir.create(file.path(spatio_start, "scripts"), showWarnings = FALSE)
dir.create(file.path(spatio_start, "processed_data"), showWarnings = FALSE)
dir.create(file.path(spatio_start, "plots"), showWarnings = FALSE)
dir.create(file.path(spatio_start, "results"), showWarnings = FALSE)
dir.create(file.path(spatio_start, "models"), showWarnings = FALSE)

# Create a set seed for reproducability 
set.seed(1056)
