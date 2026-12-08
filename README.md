# hurricane-helene-data

This project contains all of the resources, data, scripts, outputs used/created thus far for the case study on hurricane Helene for validating social vulnerability indices in hazard impact data.

## Folders

### Shapefiles

Shapefiles created from the QGIS map, which contains polygon geometry for the counties within the defined study area.

### QGIS Map

Shapefiles and QGIS mapping files that were used to define a study area based on the data. Counties were evaluated based on if data was present within them. As more data is added, the study area may change.

### HurricaneData

Contains all of the data regarding hurricane Helene. Includes NOAA storm data, US Disaste declaration data, High Water Mark (flood) data, and a landslide inventory from the US army corps of engineers.

### Outputs

Outputs created from the various R scripts. Includes demographic data files, as well as rendered maps in HTML format that displays most of the data within this project

## Other Files

"USGS_NWS_LS_hazard_20240924T1200Z_0928T1200Z" - TIF file of landslide hazard estimate from hurricane Helene (link to file here: <https://www.sciencebase.gov/catalog/item/66feded8d34e80be174ab8d4>)

"Subregions-in-Appalachia_2021_Data.xlsx" - List of appalachia subregions that are displayed on the main map by area.

Project.R - Initial project file that was used for the earlier maps and testing

Mapping.R - Script that reads all of the data and builds and fills an HTML map dashboard

CensusData.R - Retrieves and saves census data to the Outputs folder. 
