#################################################################
#### Step 1: Define native vegetation and cleared landscapes ####
#################################################################

# This script takes the NVIS spatial dataset and defines which NVIS categories 
# Are to be considered native vegetation and which are to be considered cleared. 
# For the purpose of this restoration analysis, the native vegetation is intact 
# and the cleared land is 'degraded' and therefore available for restoration. 
# This layer is used to modify the species and ecosystem maps to identify 
# what is intact and what is 'degraded'

# Can be updated with the Global Ecosystem Typology when time comes. 

# Load packages 
library(terra)

# Path of NVIS geodatabase
gdb_path <- "/Users/geary/Downloads/NVIS_V7_0_AUST_RASTERS_EXT_ALL/NVIS_V7_0_AUST_EXT.gdb"

# List all sub-datasets (including rasters) within the GDB
layers <- sds(gdb_path)
print(layers)

# Extract your specific raster layer of vegetation that you want
my_raster <- rast(gdb_path, subds = "NVIS7_0_AUST_EXT_MVS_ALB")

# View the raster properties
print(my_raster)

# Get the NVIS codes from the raster
lv <- terra::levels(my_raster)[[1]]
ids <- seq_len(nrow(lv))
nvis_codes <- lv$Value

# Here, we use the classify function define which NVIS codes are "native" (value = 1)
# And which are cleared (value = 0)
# Non vegetation NVIS classes are NA

# From, To, Becomes
reclass_matrix <- matrix(c(
  1,  41, 1,   # NVIS vegetation codes 2–42 -> native
  42, 42, 1,   # naturally bare / rock etc -> native
  43, 43, NA,  # salt lakes -> non-veg
  44, 44, NA,  # freshwater/lakes -> non-veg
  45, 45, 1,   # mulga woodlands -> native
  46, 46, NA,  # sea/estuaries -> non-veg
  47, 77, 1,   # NVIS vegetation codes 48–78 -> native
  78, 81, 0,   # regrowth/modified classes -> treated as cleared (0)
  82, 82, 1,   # unclassified native vegetation -> treated as native
  83, 83, 0,   # 83 = Cleared non-native 
  84, 84, 1    # 84 = Unknown
), byrow = TRUE, ncol = 3)

# Perform the reclassification
veg_extent <- classify(my_raster, reclass_matrix, right = TRUE, others = NA)

# 6. Generate a quick check plot
plot(veg_extent, col = c("#f4f1de", "#0a9396"), main = "Australia Native Vegetation Extent (NVIS 7) - Binary")

# Save to your location
writeRaster(veg_extent, "/Users/geary/Library/CloudStorage/OneDrive-TheUniversityofMelbourne/Research/Projects/2026/restoration_prioritisation/input_data/veg_extant.tif")
