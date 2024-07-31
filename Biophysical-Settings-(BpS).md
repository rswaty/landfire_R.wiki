The code below is used to process LANDFIRE's [Biophysical Settings](https://landfire.gov/vegetation/bps) data.

## Load packages and assign value for charts

```{r load packages}

library(foreign)
library(raster)
library(sf)
library(terra)
library(tidyverse)

landscape_name <- "Allegheny National Forest"

```

## Read in shapefile of Area of Interest (AOI), raster data and raw attribute table, then crop and mask raster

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

# Load the raster file from the specified path
bps_aoi <- rast("inputs/LF2020_BPS_220_CONUS/LC20_BPS_220.tif") %>%
  # Crop the raster to the extent of the shapefile
  crop(shp) %>%
  # Mask the raster using the shapefile
  mask(shp)

# Read the CSV file containing attributes into a dataframe
bps_conus_atts <- read.csv("inputs/LF2020_BPS_220_CONUS/LF20_BPS_220.csv")


```

## Build attribute table, write files to outputs folder


```{r build and write attribute table and more}
# Assign the first level of bps_aoi to bps_conus_atts
levels(bps_aoi)[[1]] <- bps_conus_atts

# Set the active category of bps_aoi to "VALUE"
activeCat(bps_aoi) <- "VALUE"

# Extract values from bps_aoi as a dataframe, remove NAs, and create a frequency table
bps_aoi_atts <- values(bps_aoi, dataframe = TRUE, na.rm = TRUE) %>%
  table(dnn = "VALUE") %>%
  as.data.frame() %>%
  # Convert all columns to character type
  mutate_all(as.character) %>%
  # Convert all columns to integer type
  mutate_all(as.integer) %>%
  # Join with the first category of bps_aoi by "VALUE"
  left_join(cats(bps_aoi)[[1]], by = "VALUE") %>%
  # Filter out rows where frequency is not zero
  filter(Freq != 0) %>%
  # Calculate acres and relative percentage
  mutate(ACRES = round((Freq * 900 / 4046.86), 0),
         REL_PERCENT = round((Freq / sum(Freq)), 3) * 100) %>%
  # Arrange the dataframe in descending order of relative percentage
  arrange(desc(REL_PERCENT))

# Write the bps_aoi raster to a file with options for reading into ArcGIS Pro and QGIS.
writeRaster(bps_aoi, "outputs/bps_aoi.tif",
            gdal = c("COMPRESS=NONE", "TFW=YES"),
            datatype = "INT2S",
            overwrite = TRUE)

# Write the bps_aoi_atts dataframe to a DBF file
write.dbf(bps_aoi_atts, "outputs/bps_aoi.tif.vat.dbf")

# Write the bps_aoi_atts dataframe to a CSV file
write.csv(bps_aoi_atts, "outputs/bps_aoi_attributes.csv")
```
## Write files for mapping BpS data in QGIS

**Use this code with caution.**  We often make quick maps of the top most BpSs for a place by the BpS name.  This can mask information such as the more rare BpSs and the fact that many landscapes will have multiple variants of a BpS if the landscape crosses LANDFIRE [Map Zones](https://www.landfirereview.org/IMG/USmapzones-v1_July2015.jpg)

Code based on instructions at https://pvanb.wordpress.com/2014/02/05/creating-a-qgis-color-map-from-text-file/.  There now more raster attribute functions in QGIS which may make this step for mapping unnecessary. 

```{r make color file for QGIS}
# Filter out rows where BPS_NAME is "Open Water" or "Barren-Rock/Sand/Clay"
summary_bps_name <- bps_aoi_atts %>%
   subset(BPS_NAME != "Open Water" & BPS_NAME != "Barren-Rock/Sand/Clay") %>%
   # Group by BPS_NAME
   group_by(BPS_NAME) %>%
   # Summarize the total relative percentage for each BPS_NAME
   summarise(bps_name_totals = sum(REL_PERCENT)) %>%
   # Ungroup the dataframe
   ungroup()

# Filter groups where the total relative percentage is greater than or equal to 1
top_groups <- summary_bps_name %>%
  filter(bps_name_totals >= 1)

# Filter the original attributes dataframe to include only the top groups
filtered_bps_name_groups <- bps_aoi_atts %>%
   filter(BPS_NAME %in% top_groups$BPS_NAME)

# Create a color file dataframe with an additional column 'z' set to 255
bps_color_file <- filtered_bps_name_groups %>%
       add_column(z = 255) %>%
       # Select specific columns and arrange by BPS_NAME
       dplyr::select(
              VALUE,
              R,
              G,
              B,
              z,
              BPS_NAME)  %>%
       arrange(BPS_NAME) 

# Define a vector of geography names to be removed from BPS_NAME
geographies <- c(
                "Boreal ",
                "Central Interior and Appalachian ",
                "Great Lakes ",
                "Laurentian ",
                "Laurentian-Acadian ",
                "North-Central Interior ")

# Remove the specified geography names from BPS_NAME
bps_color_file$BPS_NAME <- gsub(paste(geographies, collapse = "|"), "", bps_color_file$BPS_NAME)

# Write the color file dataframe to a text file without row names, column names, or quotes
write.table(bps_color_file, file = "outputs/bps_color_file.txt", sep = ",",
                row.names = FALSE, col.names = FALSE, quote = FALSE)

```
## Test code for making maps of each BPS in the processed raster

This code is relatively untested, not commented well and has tons of room for improvement-please help us!

```{r make individual maps of BpSs}


## from https://tmieno2.github.io/R-as-GIS-for-Economists/geom-raster.html

## try ggplot

library(ggspatial)
library(maps)
library(sf)
library(tidyverse)
library(terra)

bps_atts <- read.csv("data/bps_aoi_attributes.csv")
bps_r <- rast("data/bps_aoi.tif") 

shp <- st_read("data/allegheny_nf.shp") %>% 
  st_transform(crs = 5070) %>%
  st_union() %>%
  st_sf()


# convert to dataframe

bps_df <- as.data.frame(bps_r, xy = TRUE)

# try a little wrangling and other work

geographies <- c(
  "Appalachian ",
  "Boreal",
  "Central Interior and Appalachian ",
  "Central Appalachian ",
  "Laurentian ",
  "Laurentian-Acadian ",
  "North-Central Interior ",
  "South-Central Interior ")

bps_atts$BPS_NAME <- gsub(paste(geographies, collapse = "|"), "", bps_atts$BPS_NAME)

bps_df_atts <- left_join(bps_df, bps_atts) 

top_bpss <- bps_df_atts %>%
  group_by(BPS_NAME) %>%
  summarize(mean_percent = mean(REL_PERCENT)) %>%
  arrange(desc(mean_percent)) %>%
  filter(mean_percent > 5)

top_bpss <- top_bpss$BPS_NAME

# crete final dataframe to map
bpss_to_map <- bps_df_atts %>%
  filter(BPS_NAME %in% top_bpss)

ggplot() +
  geom_raster(data = bpss_to_map, aes(x = x, y = y)) +
  geom_sf(data = shp, fill = NA) +
  facet_wrap(BPS_NAME ~ .) + 
  theme_bw()  +
  labs(
    title = "Top Biophysical Settings",
    subtitle = "Allegheny NF",
    x = "",
    y = "",
    caption = "Represents dominant vegetation systems pre-European colonization. \n Based on LANDFIRE's Biophysical Settings.  Data available at https://www.landfire.gov/viewer. Randy Swaty, Ecologist, rswaty@tnc.org") + 
  theme(axis.text.x = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks = element_blank(),
        panel.grid = element_blank()) +
  annotation_scale(unit_category = 'imperial',
                   style = 'ticks') 

```

## Quick ggplot chart of top BpSs

**Use this code with caution.**  We often make quick charts of the top most BpSs for a place by the BpS name.  This can mask information such as the more rare BpSs and the fact that many landscapes will have multiple variants of a BpS if the landscape crosses LANDFIRE [Map Zones](https://www.landfirereview.org/IMG/USmapzones-v1_July2015.jpg)

```{ggplot chart of BpS data}
bpsname10 <- bps_aoi_atts %>%
  group_by(BPS_NAME) %>%
  summarize(ACRES = sum(ACRES),
            REL_PERCENT = sum(REL_PERCENT)) %>%
  arrange(desc(REL_PERCENT)) %>%
  top_n(n = 10, wt = REL_PERCENT)

# plot
bps_chart <- 
  ggplot(data = bpsname10, aes(x = BPS_NAME, y = REL_PERCENT)) +
  geom_bar(stat = "identity", fill = "#4a4a48") +
  coord_flip() +
  scale_x_discrete(limits = rev(bpsname10$BPS_NAME)) +
  theme_bw(base_size = 14) +
  labs(
    title = "Top 10 Biophysical Settings",
    subtitle = landscape_name,
    x = "",
    y = "Percent",
    caption = "Represents dominant vegetation systems pre-European colonization. /n Based on LANDFIRE's Biophysical Settings.  Data available at https://www.landfire.gov/viewer. Randy Swaty, Ecologist, rswaty@tnc.org") +
  theme(plot.title.position = "plot", #NEW parameter. Apply for subtitle too.
        plot.caption.position =  "plot",
        panel.grid.minor.y = element_blank(),
        panel.grid.major.y = element_blank())
  

bps_chart

# if the plot looks good, save it
ggsave("outputs/bpsChart.png", width = 12, height = 5)

```







