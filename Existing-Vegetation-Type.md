The code below is used to process LANDFIRE's [Existing Vegetation Type-Ecological Systems](https://landfire.gov/vegetation/evt) data.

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

# Load and process the raster data
evt_aoi <- rast("inputs/LF2022_EVT_230_CONUS/LC22_EVT_230.tif") %>%  # Load the raster file
  crop(shp) %>%  # Crop the raster to the extent of the shapefile 'shp'
  mask(shp)  # Mask the raster using the shapefile 'shp'

# Load the CSV file containing attributes for the EVT data
evt_conus_atts <- read.csv("inputs/LF2022_EVT_230_CONUS/LF23_EVT_240.csv")  # Read the CSV file into a dataframe

```

## Build attribute table, write files to outputs folder

```{r build and write attribute table and more}
# Assign the attribute table to the raster levels
levels(evt_aoi)[[1]] <- evt_conus_atts

# Set the active category for the raster to "VALUE"
activeCat(evt_aoi) <- "VALUE"

# Extract values from the raster, convert to a dataframe, and process
evt_aoi_atts <- values(evt_aoi, dataframe = TRUE, na.rm = TRUE) %>%  # Extract values from the raster as a dataframe, removing NA values
  table(dnn = "VALUE") %>%  # Create a frequency table of the values
  as.data.frame() %>%  # Convert the table to a dataframe
  mutate_all(as.character) %>%  # Convert all columns to character type
  mutate_all(as.integer) %>%  # Convert all columns to integer type
  left_join(cats(evt_aoi)[[1]], by = "VALUE") %>%  # Join with the raster categories by "VALUE"
  filter(Freq != 0) %>%  # Filter out rows with a frequency of 0
  mutate(ACRES = round((Freq * 900 / 4046.86), 0),  # Calculate acres and round to the nearest integer
         REL_PERCENT = round((Freq / sum(Freq)), 3) * 100)  # Calculate relative percentage and round to 3 decimal places

# Write the processed raster to a file
writeRaster(evt_aoi, "outputs/evt_aoi.tif",
            gdal = c("COMPRESS=NONE", "TFW=YES"),  # Specify GDAL options
            datatype = "INT2S",  # Set the data type to signed 16-bit integer
            overwrite = TRUE)  # Allow overwriting of existing files

# Write the attribute table to a DBF file
write.dbf(evt_aoi_atts, "outputs/evt_aoi.tif.vat.dbf")

# Write the attribute table to a CSV file
write.csv(evt_aoi_atts, "outputs/evt_aoi_attributes.csv")

```

## Write files for mapping BpS data in QGIS

**Use this code with caution.**  We often make quick maps of the top most EVTs for a place by the EVT name.  This can mask information such as the more rare BpSs. 

Code based on instructions at https://pvanb.wordpress.com/2014/02/05/creating-a-qgis-color-map-from-text-file/.  There now more raster attribute functions in QGIS which may make this step for mapping unnecessary. 

```{r make color file for QGIS}
# Create a color file for use in QGIS
EVTColorFile <- evt_aoi_atts %>%
  subset(EVT_NAME != "Open Water" & EVT_NAME != "Barren-Rock/Sand/Clay") %>%  # Exclude specific EVT names
  top_n(n = 10, wt = REL_PERCENT) %>%  # Select the top 10 entries based on relative percentage
  add_column(z = 255) %>%  # Add a new column 'z' with a constant value of 255
  dplyr::select(VALUE,  # Select specific columns for the output
                R,
                G,
                B,
                z,
                EVT_NAME)

# Write the color file to a text file
write.table(EVTColorFile, file = "outputs/EVTColorFile.txt", sep = ",",  # Specify the file path and separator
            row.names = FALSE, col.names = FALSE, quote = FALSE)  # Exclude row and column names, and disable quoting

```

## Quick ggplot chart of top EVTs

```{r make EVT chart with ggplot}
evt_aoi_atts <- read.csv("outputs/evt_aoi_attributes.csv")

evtname10 <- evt_aoi_atts %>%
  group_by(EVT_NAME) %>%
  summarize(ACRES = sum(ACRES),
            REL_PERCENT = sum(REL_PERCENT)) %>%
  arrange(desc(REL_PERCENT)) %>%
  top_n(n = 10, wt = REL_PERCENT)

# plot
evt_chart <- 
  ggplot(data = evtname10, aes(x = EVT_NAME, y = REL_PERCENT)) +
  geom_bar(stat = "identity", fill = "#5c5163") +
  coord_flip() +
  scale_x_discrete(limits = rev(evtname10$EVT_NAME)) +
  theme_bw() +
  labs(
    title = "Top 10 Existing Vegetation Types",
    subtitle = landscape_name,
    x = "",
    y = "Percent",
    caption = "Represents dominant vegetation systems as of 2020. /n Based on LANDFIRE's Existing Vegetation Type data.  Data available at https://www.landfire.gov/viewer. Randy Swaty, Ecologist, rswaty@tnc.org") +
  theme(plot.title.position = "plot", #NEW parameter. Apply for subtitle too.
        plot.caption.position =  "plot",
        panel.grid.minor.y = element_blank(),
        panel.grid.major.y = element_blank())
  

evt_chart

ggsave("outputs/evtChart.png", width = 12, height = 5)

```
