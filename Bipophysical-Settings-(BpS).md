The code below is used to process LANDFIRE's [Biophysical Settings](https://landfire.gov/vegetation/bps) data.


## Load in area of interest shapefile for crop and mask operations

```{r read shapefile}
# Read the shapefile from the "inputs/" directory
shp <- st_read("inputs/") %>% 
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

```

## 