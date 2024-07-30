Welcome to the landfire_R wiki!  Basically we want to share R code we use to process [LANDFIRE](https://landfire.gov/) data in hopes of speeding up your work.  Most of the basic data processing code was initially written by GIS Analyst [Myles Walimaa](https://mwalimaa.github.io/portfolio/) then updated to the terra package and wrapped up here for you by Randy Swaty.  We'd love your comments and contributions.

## How to interact with this Wiki today

**For the most part we are assuming understanding of the input LANDFIRE datasets, a fair amount of R proficiency and file organization.  We will use the following basic conventions:**

1. Input datasets will be in a directory named 'inputs', with subdirectories for specific datasets, e.g., 'data/LF2020_BPS_220_CONUS/LF2020_BPS_220_CONUS/Tif/LC20_BPS_220.tif'
2. We will install all dependencies on every page (e.g., packages and area of interest shapefiles if used).  There will likely be packages installed at the top of each page that you will not need, depending on the code chunk(s) you use.
3. We will save outputs to a directory named 'outputs'
4. As written most code generates files with 'generic' file names, e.g., 'bps_aoi.tif'.  Be careful to name outputs as appropriate if working on multiple landscapes to insure you don't confuse outputs.  We often have landscape-specific r-studio projects with all inputs, code and outputs.

## Getting data

We assume that you already have the datasets of interest.  

There are multiple ways to get LANDFIRE data including:

1. How the data was obtained for this wiki: downloading [CONUS-wide datasets](https://landfire.gov/data/FullExtentDownloads).  We often do this as we work on multiple landscapes across the US. 
2. [rlandfire](https://github.com/bcknr/rlandfire) package which works super well to ingest single or multiple LANDFIRE datasets for a single landscape.  
3. [LANDFIRE data viewer](https://www.landfire.gov/viewer/).  This tool allows you to download the datasets from an online interface.  This can be an effective way to grab LANDFIRE data for single landscapes.

**Our code relies on .csv files for building attribute tables.  If you use the LANDFIRE data viewer or the rlandfire package you will need to download separately by visiting the page for each input dataset, e.g., 'https://landfire.gov/sites/default/files/CSV/LF2020/LF20_BPS_220.csv'**


## Data for this Wiki
ADD DATA FOR THIS WIKI 

## The fine print

We currently use this code often, but things break, packages get updated, and we may make improvements we forget to upload here.  Additionally, many LANDFIRE datasets are being updated annually (!) so input dataset names will always need to be checked. 

[aoi.zip](https://github.com/user-attachments/files/16418594/aoi.zip)

