library(here)
library(janitor)
library(sf)
library(tidyverse)
library(tmap)
library(spdep)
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
BluePlaque <- st_read("open-plaques-all-2017-06-19.csv")
BluePlaquess <- BluePlaque %>%
  dplyr::select(id, title, latitude, longitude) %>%
  mutate(
    latitude = na_if(latitude, ""),
    longitude = na_if(longitude, "")
  ) %>%
  filter(!is.na(latitude), !is.na(longitude))
BluePlaques <- st_as_sf(
  BluePlaquess,
  coords = c("longitude", "latitude"),
  crs = 4326       
)
BluePlaquesMap <- BluePlaques%>%
  st_transform(.,27700)
tmap_mode("plot")
tm_shape(LondonWardsMerged) +
  tm_polygons(fill_alpha = 0.5) +
  tm_shape(BluePlaques) +
  tm_dots(fill = "blue", size=0.1)
summary(BluePlaques)
BluePlaquesMap <- distinct(BluePlaquesMap)
BluePlaquesSub <- st_intersection(BluePlaquesMap, LondonWardsMerged)
tmap_mode("plot")
tm_shape(LondonWardsMerged) +
  tm_polygons(fill_alpha = 0.5)+
  tm_shape(BluePlaquesSub) +
  tm_dots(fill = "blue", size=0.1)
example<-st_intersects(LondonWardsMerged, BluePlaquesSub)

example
BluePlaques_with_ward <- st_join(
  BluePlaquesMap,
  LondonWardsMerged,
  join = st_within   
)
BluePlaques_clean <- BluePlaques_with_ward %>% 
  filter(!is.na(ward_name))
check_example <- BluePlaques_clean%>%
 filter(ward_name=="Kingston upon Thames - Coombe Hill")
points_sf_joined <- LondonWardsMerged%>%
  mutate(n = lengths(st_intersects(., BluePlaquesSub)))%>%
  janitor::clean_names()%>%
  #calculate area
  mutate(area=st_area(.))%>%
  #then density of the points per ward
  mutate(density=n/area)%>%
  #select density and some other variables 
  dplyr::select(density, ward_name, gss_code, n, average_gcse_capped_point_scores_2014)
points_sf_joined<- points_sf_joined %>%                    
  group_by(gss_code) %>%         
  summarise(density = first(density),
            wardname= first(ward_name),
            plaquecount= first(n))

tm_shape(points_sf_joined) +
  tm_polygons(
    fill = "density",
    fill.scale = tm_scale_intervals(
      values = "brewer.blues",
      style="jenks"),
    # set the legend
    fill.legend = tm_legend(title="Blue Plaque Density",
                            title.size=0.85,
                            size=0.8,
                            # plot outside of the main map
                            #explained below
                            position=tm_pos_out("right", 
                                                "center",
                                                pos.v = "center")))
coordsW <- points_sf_joined%>%
  st_centroid()%>%
  st_geometry()

plot(coordsW,axes=TRUE)
LWard_nb <- points_sf_joined %>%
  poly2nb(., queen=T)
summary(LWard_nb)
plot(LWard_nb, st_geometry(coordsW), col="red")
#add a map underneath
plot(points_sf_joined$geometry, add=T)
Lward.lw <- LWard_nb %>%
  nb2mat(., style="B")

sum(Lward.lw)
sum(Lward.lw[1,])
