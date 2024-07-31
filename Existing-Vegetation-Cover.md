The code below is used to process LANDFIRE's [Existing Vegetation Cover](https://landfire.gov/vegetation/evc) data.

**Important: in an effort to make maps and charts accessible, Sarah Hagen of The Nature Conservancy's LANDFIRE team created a custom color ramp that we will use in raster processing.  I then created a custom color file for use in the chart.  Please use these files:**

*  [Accessible Color Ramp Attribute Table for EVC Raster](https://github.com/user-attachments/files/16446329/LF22_EVC_230_acc.csv)
*  [Accessible Color Ramp for binned EVC chart](https://github.com/user-attachments/files/16446332/evc_group_acc.csv)

Save them into your 'inputs' subdirectory. 

## Load packages and assign value for charts

```{r load packages}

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

```{r build EVC raster table, write files}
# Load the CSV file containing attributes for the EVC data
evc_conus_atts <- read.csv("inputs/LF22_EVC_230_acc.csv")

# Assign the attribute table to the raster levels
levels(evc_aoi)[[1]] <- evc_conus_atts

# Set the active category for the raster to "VALUE"
activeCat(evc_aoi) <- "VALUE"

# Extract values from the raster, convert to a dataframe, and process
evc_aoi_atts <- values(evc_aoi, dataframe = TRUE, na.rm = TRUE) %>%  # Extract values from the raster as a dataframe, removing NA values
  table(dnn = "VALUE") %>%  # Create a frequency table of the values
  as.data.frame() %>%  # Convert the table to a dataframe
  mutate_all(as.character) %>%  # Convert all columns to character type
  mutate_all(as.integer) %>%  # Convert all columns to integer type
  left_join(cats(evc_aoi)[[1]], by = "VALUE") %>%  # Join with the raster categories by "VALUE"
  filter(Freq != 0) %>%  # Filter out rows with a frequency of 0
  mutate(ACRES = round((Freq * 900 / 4046.86), 0),  # Calculate acres and round to the nearest integer
         REL_PERCENT = round((Freq / sum(Freq)), 3) * 100)  # Calculate relative percentage and round to 3 decimal places

# Write the processed raster to a file
writeRaster(evc_aoi, "outputs/evc_aoi2.tif",
            gdal = c("COMPRESS=NONE", "TFW=YES"),  # Specify GDAL options
            datatype = "INT2S",  # Set the data type to signed 16-bit integer
            overwrite = TRUE)  # Allow overwriting of existing files

# Write the attribute table to a DBF file
write.dbf(evc_aoi_atts, "outputs/evc_aoi.tif.vat.dbf")

```

## Quick ggplot chart of top EVCs

"Quick" is a bit of a misnomer, though R does make it that way.  Myles Walimaa did the hard work of grouping the really fine classification of the EVC data so that the chart would be legible.  

**NOTE: we do use the custom color file above for accessibility. And, this chart only presents the 'present' groups. **

```{r make EVC chart}
# Load necessary libraries
library(dplyr)
library(ggplot2)
library(forcats)

# Create "type" column based on conditions
evcname <- evc_aoi_atts %>% 
  mutate(type = case_when(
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
  ))

# Create reverse substr() function
revSubstr <- function(x, start, stop) {
  x <- strsplit(x, "")
  sapply(x, function(x) paste(rev(rev(x)[start:stop]), collapse = ""), USE.NAMES = FALSE)
}

# Create cover column based on 2nd and 3rd to last VALUEs of CLASSNAMES
# If "Other" type, make 0
evcname <- evcname %>% 
  mutate(cover = as.numeric(if_else(VALUE > 100,
                                    revSubstr(evcname$CLASSNAMES, start = 2, stop = 3),
                                    "0")))

# Create bin breaks for grouping
breaks <- seq(0, 100, 10)

# Create intervals for grouping and summarize
# Also create factor order for "type"
evcgroup <- evcname %>%
  mutate(interval = cut(cover, breaks, include.lowest = TRUE, right = TRUE,
                        labels = c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", 
                                   "70-79", "80-89", "90-100")),
         type = factor(type, levels = c("Tree", "Shrub", "Herb", "Open Water", "Snow / Ice", 
                                        "Developed", "Agriculture", "Sparse Vegetation", 
                                        "Barren", "Quarries", "Other"))) %>%
  group_by(type, interval) %>%
  summarize(COUNT = sum(Freq),
            acres = sum(ACRES),
            rel_percent = sum(REL_PERCENT))

# Add label and legend names based on condition
evcgroup <- evcgroup %>% 
  mutate(label = if_else(type %in% c("Tree", "Shrub", "Herb"),
                         paste0(type, " Cover = ", interval, "%"), as.character(type)),
         legend = if_else(type %in% c("Tree", "Shrub", "Herb", "Open Water"),
                          type, as.factor("Other")))

# Turn current label order to factors
evclabel.list <- evcgroup$label
evcgroup <- evcgroup %>% 
  mutate(label = fct_rev(factor(label, evclabel.list)))

# Join in custom cols column to color bars by specific label
evc_group_cols <- read.csv("inputs/evc_group_acc.csv")
evcgroup <- left_join(evcgroup, evc_group_cols, by = "label")

# Reorder labels
evcgroup$label <- factor(evcgroup$label, levels = rev(evcgroup$label))

# Filter out low relative percentages
evcgroup <- evcgroup %>%
  filter(rel_percent > 0.01)

# Plot
evcChart <- ggplot(data = evcgroup, aes(x = label, y = rel_percent, fill = colors)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Existing Vegetation Cover",
    caption = "Data from landfire.gov",
    x = "Amount of landscape",
    y = "Most dominant lifeform"
  ) +
  scale_fill_identity() +
  coord_flip() +
  theme_classic(base_size = 12) +
  theme(legend.position = "none")

# Display the plot
print(evcChart)

# Save the plot
ggsave("outputs/evcclass_barplot.png", width = 12, height = 9)


```


