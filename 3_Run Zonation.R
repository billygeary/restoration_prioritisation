# Load packages
library(ZonationR)
library(terra)
library(dplyr)
library(tidyr)

# Custom ZonationR functions that i've developed to allow additional functionality
source("zonation_functions.R")

# Location of species rasters
raster_dir    <- "X:/Projects/restoration/"
current = list.files(paste0(raster_dir, "extant/"), pattern=".tif", full=T)
combined = list.files(paste0(raster_dir, "combined/"), pattern=".tif", full=T)
full = list.files(paste0(raster_dir, "full_extent/"), pattern=".tif", full=T)

############################################################
#### Scenario 1: Basic no weighting, retention function ####
############################################################
## The directory where your Zonation run is going to be saved
scen_dir = "C:/Users/geary/OneDrive - The University of Melbourne/Research/Projects/2026/restoration_prioritisation/z_runs/s0"

# This whole set of code needs to be run together. 
# It creates the various Zonation input files and then in the last step, 
# It will call Zonation from R
withr::with_dir(scen_dir, {

  # Generate the feature list for Zonation based on the full extant habitat
  # This uses a custom function I wrote as ZonationR isn't set up for retention yet
  # Replace weight = 1 with a vector of weights once developed (rows in same oreder as species_file_dir rasters)
  feature_list_mod(spp_file_dir = paste0(raster_dir, "full_extent/"), 
                   weight = 1, 
                   retention = TRUE)
  
  # Generate the retention list for Zonation based on the combined maps
  retention_list_mod(spp_file_dir = paste0(raster_dir, "combined/"))
  
  
  # Create Zonation settings file
  # Must point to the feature list, retention link and hierarchic mask layer. 
  settings_file_mod(feature_list_file = "feature_list.txt", 
                retention_link_file = "retention_link.txt",
                hierarchic_mask_layer = "hierarchic_mask.tif")
  
  # Create the Zonation command file
  # CAZ2 = Core Area Zonation 2
  # h = hierachical mask layer
  # w = weights can be applied when ready
  # r = retention zonation
  command_file_mod(zonation_path = "C:/Program Files/Zonation5",
               marginal_loss_mode = "CAZ2",
               flags = "hwr")
  
  ## Run Zonation
  run_command_file(".")
})


# Have a quick look at the ranking map output
# At the moment it will look a bit funny due to the hierachic mask - we need to edit
a = rast("~/OneDrive - The University of Melbourne/Research/Projects/2026/restoration_prioritisation/z_runs/s0/output/rankmap.tif")
plot(a)  

# Read in the hierarchic mask 
hierarchic_mask_layer = rast("~/OneDrive - The University of Melbourne/Research/Projects/2026/restoration_prioritisation/z_runs/s0/hierarchic_mask.tif")
plot(hierarchic_mask_layer)

# Keep only cleared cells (hierarchic_mask_layer == 0) as the prioritisation
# only occurred where hierarchic_mask_layer = 0. 
cleared_rank <- mask(a, hierarchic_mask_layer, maskvalues = 1)
plot(cleared_rank)

# Rescale to 0-1 among cleared cells only (1 = highest restoration priority)
rng <- global(cleared_rank, c("min", "max"), na.rm = TRUE) # Get the min and max
restoration_priority <- (cleared_rank - rng$min) / (rng$max - rng$min) # Rescale
plot(restoration_priority) 

# Look at the Top 10% only
b=restoration_priority
b = ifel(b<0.9, 0, 1) 
plot(b)
