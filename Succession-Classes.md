The code below is used to process LANDFIRE's [Succession Class](https://landfire.gov/vegetation/sclass) data.

## Load packages and assign value for charts

```{r load packages}
library(forcats)
library(foreign)
library(raster)
library(sf)
library(terra)
library(tidyverse)

landscape_name <- "Allegheny National Forest"

```

## Read in shapefile of Area of Interest (AOI); read, crop and mask raster data; and read raw attribute table

```{r read datasets}
# Read the shapefile from the "inputs/" directory
shp <- st_read("inputs/aoi/") %>% 
  # Transform the coordinate reference system to EPSG:5070
  st_transform(crs = 5070) %>%
  # Union all geometries into a single geometry
  st_union() %>%
  # Convert the result back to an sf object
  st_sf()

# Convert the sf object to a SpatVector object
vect(shp)

# Plot the shapefile
plot(shp)

# Crop and mask the input raster to the area of interest shapefile
scls_aoi <- rast("inputs/LF2022_SClass_230_CONUS/LC22_SCla_230.tif") %>%
  crop(shp) %>%
  mask(shp)


scls_conus_atts <- read.csv("inputs/LF2022_SClass_230_CONUS/LF22_SCla_230.csv")

```

## Build attribute table, write files to outputs folder

```{r build scls raster table, write files}

# Set the levels of the raster object 'scls_aoi' to 'scls_conus_atts'
levels(scls_aoi)[[1]] <- scls_conus_atts

# Set the active category of 'scls_aoi' to "VALUE"
activeCat(scls_aoi) <- "VALUE"

# Extract values from 'scls_aoi' as a dataframe, remove NAs, and process the data
scls_aoi_atts <- values(scls_aoi, dataframe = TRUE, na.rm = TRUE) %>%
  table(dnn = "VALUE") %>%
  as.data.frame() %>%
  mutate_all(as.character) %>%
  mutate_all(as.integer) %>%
  left_join(cats(scls_aoi)[[1]], by = "VALUE") %>%
  filter(Freq != 0) %>%
  mutate(
    ACRES = round((Freq * 900 / 4046.86), 0),  # Convert frequency to acres
    REL_PERCENT = round((Freq / sum(Freq)), 3) * 100  # Calculate relative percentage
  )

# Write the raster object to a file
writeRaster(scls_aoi, "outputs/scls_aoi.tif",
            gdal = c("COMPRESS=NONE", "TFW=YES"),
            datatype = "INT2S",
            overwrite = TRUE)

# Write the attribute table to a DBF file
write.dbf(scls_aoi_atts, "outputs/scls_aoi.tif.vat.dbf")

# Write the attribute table to a CSV file
write.csv(scls_aoi_atts, "outputs/scls_aoi_attributes.csv")

```




