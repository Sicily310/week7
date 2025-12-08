library(here)
library(janitor)
library(sf)
library(tidyverse)
LondonWards <- st_read(here::here("statistical-gis-boundaries-london","ESRI","London_Ward.shp"))
LondonWardsMerged <- st_read(here::here("statistical-gis-boundaries-london","ESRI","London_Ward_CityMerged.shp"))%>%
  st_transform(.,27700)
WardData <- read_csv("https://data.london.gov.uk/download/f33fb38c-cb37-48e3-8298-84c0d3cc5a6c/772d2d64-e8c6-46cb-86f9-e52b4c7851bc/ward-profiles-excel-version.csv",
                         locale = locale(encoding = "latin1"),
                         na = c("NA", "n/a")) %>% 
  clean_names()

LondonWardsMerged <- LondonWardsMerged %>% 
  left_join(WardData, 
            by = c("GSS_CODE" = "new_code"))%>%
  dplyr::distinct(GSS_CODE, .keep_all = T)%>%
  dplyr::select(GSS_CODE, ward_name, average_gcse_capped_point_scores_2014)
st_crs(LondonWardsMerged)
