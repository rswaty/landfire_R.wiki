The code below is used to process LANDFIRE's [Existing Vegetation Height](https://landfire.gov/vegetation/evh) data.

**Important: in an effort to make maps and charts accessible, Sarah Hagen of The Nature Conservancy's LANDFIRE team created a custom color ramp that we will use in raster processing.  I then created a custom color file for use in the chart.  Please use these files:**

* [Accessible Color Ramp Attribute Table for EVH Raster](https://github.com/user-attachments/files/16459881/LF22_EVH_230_acc.csv)
* [Accessible Color Ramp for binned EVH chart](https://github.com/user-attachments/files/16459752/evh_group_acc.csv)


Save them into your 'inputs' subdirectory. 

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

evc_aoi <- rast("inputs/LF2022_EVC_230_CONUS/LC22_EVC_230.tif") %>%
  crop(shp) %>%
  mask(shp)


evc_conus_atts <- read.csv("inputs/LF22_EVC_230_acc.csv")

```
## Build attribute table, write files to outputs folder

```{r build EVH raster table, write files}

# Load the CSV file containing attributes for the EVC data
evh_conus_atts <- read.csv("inputs/LF22_EVH_230_acc.csv")

# Assign the attribute table to the raster levels
levels(evh_aoi)[[1]] <- evh_conus_atts

# Set the active category for the raster to "VALUE"
activeCat(evc_aoi) <- "VALUE"

# Extract values from the raster, convert to a dataframe, and process
evh_aoi_atts <- values(evh_aoi, dataframe = TRUE, na.rm = TRUE) %>%  # Extract values from the raster as a dataframe, removing NA values
  table(dnn = "VALUE") %>%  # Create a frequency table of the values
  as.data.frame() %>%  # Convert the table to a dataframe
  mutate_all(as.character) %>%  # Convert all columns to character type
  mutate_all(as.integer) %>%  # Convert all columns to integer type
  left_join(cats(evc_aoi)[[1]], by = "VALUE") %>%  # Join with the raster categories by "VALUE"
  filter(Freq != 0) %>%  # Filter out rows with a frequency of 0
  mutate(ACRES = round((Freq * 900 / 4046.86), 0),  # Calculate acres and round to the nearest integer
         REL_PERCENT = round((Freq / sum(Freq)), 3) * 100)  # Calculate relative percentage and round to 3 decimal places

# Write the processed raster to a file
writeRaster(evh_aoi, "outputs/evh_aoi.tif",
            gdal = c("COMPRESS=NONE", "TFW=YES"),  # Specify GDAL options
            datatype = "INT2S",  # Set the data type to signed 16-bit integer
            overwrite = TRUE)  # Allow overwriting of existing files

# Write the attribute table to a DBF file
write.dbf(evh_aoi_atts, "outputs/evh_aoi.tif.vat.dbf")

```

## Quick ggplot chart of top EVCs

"Quick" is a bit of a misnomer, though R does make it that way.  Myles Walimaa did the hard work of grouping the really fine classification of the EVC data so that the chart would be legible.  

**NOTE: we do use the custom color file above for accessibility. And, this chart only presents the 'present' groups.**

```{r make EVH chart}



```


