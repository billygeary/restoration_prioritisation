#################################################################
#### Step 2: Make intact and degraded feature layers         ####
#################################################################

# Load packages
library(sf)
library(terra)
library(tidyverse)

# Load in SNES maps
snes_path = "C:/Users/geary/OneDrive - The University of Melbourne/Research/Projects/2026/epbc_cumulative_impacts/data/SNES_Public.gdb"
vector_layers <- terra::vector_layers(snes_path)
snes = read_sf(snes_path, "SNES_Public")

# Filter to just the species we want to focus on (i.e. not marine)
# Select what presence category. For this i think we should have may occur too
# as it captures more of each species' potential past habitat
snes_filtered = snes %>% 
  # Use this to filter species if we want
  filter(is.na(MARINE)) %>%
  filter(PRESENCE_CATEGORY %in% c("Species or species habitat likely to occur", 
                                  "Species or species habitat may occur"))

# ============================================================
# Create the analysis mask of all of Australia
# ============================================================
aus_shp = read_sf("input_data/Australia Outline.shp")

# Define resolution as 0.02 decimal degrees (can be changed)
raster_template <- rast(vect(aus_shp), res = 0.02)
aus_mask = rasterize(aus_shp, raster_template, touches = TRUE)
 
writeRaster(aus_mask, "input_data/australia_mask.tif", overwrite=TRUE)

aus_mask = rast("input_data/australia_mask.tif")

# Where are you going to save the species rasters
raster_dir    <- "X:/Projects/restoration/"
species_ranges <- vect(snes_filtered)

# ============================================================
# Extant Native Veg mask (from Step 1)
# ============================================================
nvis = rast("input_data/veg_extant.tif")
nvis[nvis == 0] <- NA
# Get into same CRS etc as the analysis mask
nvis = project(nvis, aus_mask, method = "near")
nvis_re = resample(nvis, aus_mask, method = "near")

# ============================================================
# LOOP: Read in each species and save
# ============================================================
snes_filtered$species_id = 1:nrow(snes_filtered)
species_ids = snes_filtered$species_id

# Before the loop: 1 = native vegetation remains, 0 = cleared
# (handles nvis_re being either NA or 0 where vegetation is gone)
nvis_ok <- ifel(!is.na(nvis_re) & nvis_re > 0, 1, 0)

analysis_mask <- rasterize(species_ranges, aus_mask, field = 1, background = NA)
analysis_mask <- mask(analysis_mask, aus_mask)   # drop ocean / outside Australia where species are mapped
writeRaster(analysis_mask, "input_data/analysis_mask.tif", overwrite=TRUE)

#### Create the hierachcial mask. 
# This is needed in Zonation as it identified what areas of Australia are 
# A part of a speices' range, but are intact vs. degraded as we only want the 
# prioritisation to look at the degraded areas, but consider what portion of a 
# species range is intact
hier <- ifel(nvis_ok == 1, 1, 0)
hier <- mask(hier, analysis_mask)   # keep NA outside any species' range
plot(hier) # check it out
writeRaster(hier, "input_data/hierarchic_mask.tif", overwrite = TRUE, datatype = "INT1U")

# Set up folders for each species' raster that will be created
dir.create(paste0(raster_dir, "full_extent/"), showWarnings = FALSE, recursive = TRUE)
dir.create(paste0(raster_dir, "extant/"),      showWarnings = FALSE, recursive = TRUE)
dir.create(paste0(raster_dir, "combined/"),    showWarnings = FALSE, recursive = TRUE)

# Loop through each species
# This loop goes through each species' SNES polygon and rasterises and modifies based on the NVIS map
# full_extent: Full rasterized species range
# extant: historical range intersected with remaining native vegetation
# combined: 1 = extant, 0.5 = cleared (restoration potential), 0 = never habitat
for (sp in seq_along(species_ids)) {
  
  message(sprintf("Species %s (%d of %d)", species_ids[sp], sp, length(species_ids)))
  
  sp_vect <- tryCatch(
    species_ranges[sp, ],
    error = function(e) {
      write_csv(
        data.frame(species_id = species_ids[sp], year = NA, 
                   stage = "load_polygon", error = conditionMessage(e)),
        error_path, append = file.exists(error_path), col_names = !file.exists(error_path)
      )
      NULL
    }
  )
  
  if (is.null(sp_vect)) next
  
  filename <- paste0(sp_vect$LISTED_TAXON_ID, "_", sp_vect$SCIENTIFIC_NAME)
  filename <- gsub("/", "-", filename)
  filename <- gsub(" ", "_", filename)
  
  # Historical range: 1 = range, 0 = not range, NA outside Australia
  sp_historical <- rasterize(sp_vect, aus_mask, field = 1, background = 0)
  sp_historical <- mask(sp_historical, aus_mask)
  names(sp_historical) <- filename
  
  # Extant: historical range intersected with remaining native vegetation
  sp_extant <- sp_historical * nvis_ok
  names(sp_extant) <- filename
  
  # Combined: 1 = extant, 0.5 = cleared (restoration potential), 0 = never habitat
  sp_combined <- sp_extant + 0.5 * (sp_historical - sp_extant)
  names(sp_combined) <- filename
  
  writeRaster(sp_historical, paste0(raster_dir, "full_extent/", filename, ".tif"), overwrite = TRUE)
  writeRaster(sp_extant,     paste0(raster_dir, "extant/",      filename, ".tif"), overwrite = TRUE)
  writeRaster(sp_combined,   paste0(raster_dir, "combined/",    filename, ".tif"), overwrite = TRUE)
  
  rm(sp_vect, sp_historical, sp_extant, sp_combined)
  gc()
}

#### End Script #### 