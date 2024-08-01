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
# Load necessary libraries
library(dplyr)
library(ggplot2)
library(forcats)

# Create a new dataframe 'evhname' with additional columns 'type' and 'height_m'
evhname <- evh_aoi_atts %>% 
  mutate(
    type = case_when(
      VALUE %in% 11 ~ "Open Water",
      VALUE %in% 12 ~ "Snow / Ice",
      VALUE %in% 13:25 ~ "Developed",
      VALUE %in% 31 ~ "Barren",
      VALUE %in% 60:70 ~ "Agriculture",
      VALUE %in% 32 ~ "Quarries",
      VALUE %in% 100 ~ "Sparse Vegetation",
      VALUE %in% 101:199 ~ "Tree",
      VALUE %in% 201:299 ~ "Shrub",
      VALUE %in% 301:399 ~ "Herb",
      TRUE ~ "Other"
    ),
    height_m = case_when(
      type == "Tree" ~ VALUE - 100,
      type == "Shrub" ~ (VALUE - 200) / 10,
      type == "Herb" ~ (VALUE - 300) / 10,
      TRUE ~ 0
    ) %>% as.character() %>% as.numeric()
  )

# Define bin breaks for grouping
breaks <- c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85, 90, 95, 100)

# Create intervals for grouping and summarize data
evhgroup <- evhname %>%
  mutate(
    interval = cut(height_m, breaks, include.lowest = TRUE, right = FALSE,
                   labels = c("0", "0.1-0.2", "0.2-0.3", "0.3-0.4", "0.4-0.5", "0.5-0.6", "0.6-0.7", "0.7-0.8", "0.8-0.9", "0.9-1.0", "1-5", "5-10", "10-15", "15-20", "20-25", "25-30", "30-35", "35-40", "40-45", "45-50", "50-55", "55-60", "60-65", "65-70", "70-75", "75-80", "80-85", "85-90", "90-95", "95-100")),
    type = factor(type, levels = c("Tree", "Shrub", "Herb", "Open Water", "Snow / Ice", "Developed", "Agriculture", "Sparse Vegetation", "Barren", "Quarries", "Other"))
  ) %>%
  group_by(type, interval) %>%
  summarise(
    COUNT = sum(Freq),
    acres = sum(ACRES),
    rel_percent = sum(REL_PERCENT)
  )

# Add label and legend names based on condition
evhgroup <- evhgroup %>%
  mutate(
    label = if_else(type %in% c("Tree", "Shrub", "Herb"),
                    paste0(type, " Height = ", interval, " m"), as.character(type)),
    legend = if_else(type %in% c("Tree", "Shrub", "Herb", "Open Water"),
                     type, as.factor("Other"))
  )

# Turn current label order to factors
evhlabel.list <- evhgroup$label
evhgroup <- evhgroup %>%
  mutate(label = fct_rev(factor(label, evhlabel.list)))

# Join in custom columns to color bars by specific label
evh_group_cols <- read.csv("inputs/evh_group_acc.csv")
evhgroup <- left_join(evhgroup, evh_group_cols, by = "label")

# Reorder labels
evhgroup$label <- factor(evhgroup$label, levels = rev(evhgroup$label))

# Filter out rows with relative percentage less than 0.01
evhgroup <- evhgroup %>%
  filter(rel_percent > 0.01)

# Plot the data
evhChart <- ggplot(data = evhgroup, aes(x = label, y = rel_percent, fill = colors)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Existing Vegetation Height",
    subtitle = landscape_name,
    caption = "\nData from landfire.gov.",
    x = "",
    y = "Percent of landscape"
  ) +
  scale_fill_identity() +
  coord_flip() +
  theme_bw()

# Display the plot
evhChart

# Save the plot
ggsave("outputs/evhclass_barplot.png", width = 12, height = 9)


```


