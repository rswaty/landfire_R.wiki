Welcome to the landfire_R wiki!  Basically we want to share R code we use to process [LANDFIRE](https://landfire.gov/) in hopes of speeding up your work.  Most of the basic data processing code was initially written by GIS Analyst [Myles Walimaa](https://mwalimaa.github.io/portfolio/) then updated to the terra package and wrapped up here for you by Randy Swaty.  We'd love your comments and contributions.

## How to interact with this wiki

For the most part we are assuming understanding of the input LANDFIRE datasets, a fair amount of R proficiency and file organization.  We will use the following basic conventions:

1. input datasets will be in a directory named 'data', with subdirectories for specific datasets, e.g., 'data/LF2020_BPS_220_CONUS/LF2020_BPS_220_CONUS/Tif/LC20_BPS_220.tif'
2. we will install all dependencies on every page (e.g., packages and area of interest shapefiles if used)
3. we will save outputs to a directory named 'outputs'
4. as written most code generates files with 'generic' file names, e.g., 'bps_aoi.tif'.  Be careful to name outputs as appropriate if working on multiple landscapes to insure you don't confuse outputs.  I often have landscape-specific r-studio projects with all inputs, code and outputs.

## The fine print

We currently use this code often, but things break, packages get updated, and we may make improvements we forget to upload here.  Additionally, many LANDFIRE datasets are being updated annually (!) so input dataset names will always need to be checked. 
