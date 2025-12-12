library(here)
library(janitor)
library(sf)
library(tidyverse)
library(tmap)
library(spdep)
library(RColorBrewer)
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
Lward.lw <- LWard_nb %>%
  nb2listw(., style="C")
I_LWard_Global_Density <- points_sf_joined %>%
  pull(density) %>%
  as.vector()%>%
  moran.test(., Lward.lw)

I_LWard_Global_Density
C_LWard_Global_Density <- 
  points_sf_joined %>%
  pull(density) %>%
  as.vector()%>%
  geary.test(., Lward.lw)

C_LWard_Global_Density
G_LWard_Global_Density <- 
  points_sf_joined %>%
  pull(density) %>%
  as.vector()%>%
  globalG.test(., Lward.lw)

G_LWard_Global_Density
I_LWard_Local_count <- points_sf_joined %>%
  pull(plaquecount) %>%
  as.vector()%>%
  localmoran(., Lward.lw)%>%
  as_tibble()

I_LWard_Local_Density <- points_sf_joined %>%
  pull(density) %>%
  as.vector()%>%
  localmoran(., Lward.lw)%>%
  as_tibble()

#what does the output (the localMoran object) look like?
slice_head(I_LWard_Local_Density, n=5)
points_sf_joined <- points_sf_joined %>%
  mutate(plaque_count_I = as.numeric(I_LWard_Local_count$Ii))%>%
  mutate(plaque_count_Iz =as.numeric(I_LWard_Local_count$Z.Ii))%>%
  mutate(density_I =as.numeric(I_LWard_Local_Density$Ii))%>%
  mutate(density_Iz =as.numeric(I_LWard_Local_Density$Z.Ii))
breaks1<-c(-1000,-2.58,-1.96,-1.65,1.65,1.96,2.58,1000)
MoranColours<- rev(brewer.pal(7, "RdGy"))
tm_shape(points_sf_joined) +
  tm_polygons(
    fill = "plaque_count_Iz",
    fill.scale = tm_scale_intervals(values = "brewer.br_bg",
                                    midpoint = "NA",
                                    style = "fixed",
                                    breaks=breaks1),
    fill.legend = tm_legend(title="Local Moran's I, Blue Plaques in London",
                            title.size=0.85,
                            size=0.8,
                            # plot outside of the main map
                            #explained below
                            position=tm_pos_out("right", 
                                                "center",
                                                pos.v = "center")))
Gi_LWard_Local_Density <- points_sf_joined %>%
  pull(density) %>%
  as.vector()%>%
  localG(., Lward.lw)

head(Gi_LWard_Local_Density)
points_sf_joined <- points_sf_joined %>%
  mutate(density_G = as.numeric(Gi_LWard_Local_Density))
tm_shape(points_sf_joined) +
  tm_polygons(
    fill = "density_G",
    fill.scale = tm_scale_intervals(values = "brewer.br_bg",
                                    midpoint = "NA",
                                    style = "fixed",
                                    breaks=breaks1),
    fill.legend = tm_legend(title="Gi*, Blue Plaques in London",
                            title.size=0.85,
                            size=0.8,
                            # plot outside of the main map
                            #explained below
                            position=tm_pos_out("right", 
                                                "center",
                                                pos.v = "center")))
slice_head(points_sf_joined, n=2)
Datatypelist <- LondonWardsMerged %>% 
  st_drop_geometry()%>%
  summarise_all(class) %>%
  pivot_longer(everything(), 
               names_to="All_variables", 
               values_to="Variable_class")

Datatypelist
I_LWard_Local_GCSE <- LondonWardsMerged %>%
  arrange(GSS_CODE)%>%
  pull(average_gcse_capped_point_scores_2014) %>%
  as.vector()%>%
  localmoran(., Lward.lw)%>%
  as_tibble()

points_sf_joined <- points_sf_joined %>%
  arrange(gss_code)%>%
  mutate(GCSE_LocIz = as.numeric(I_LWard_Local_GCSE$Z.Ii))

tm_shape(points_sf_joined) +
  tm_polygons(
    fill = "GCSE_LocIz",
    fill.scale = tm_scale_intervals(values = "brewer.br_bg",
                                    midpoint = "NA",
                                    style = "fixed",
                                    breaks=breaks1),
    fill.legend = tm_legend(title="Local Moran's I, GCSE Scores",
                            title.size=0.85,
                            size=0.8,
                            # plot outside of the main map
                            #explained below
                            position=tm_pos_out("right", 
                                                "center",
                                                pos.v = "center")))
G_LWard_Local_GCSE <- LondonWardsMerged %>%
  dplyr::arrange(GSS_CODE)%>%
  dplyr::pull(average_gcse_capped_point_scores_2014) %>%
  as.vector()%>%
  localG(., Lward.lw)

points_sf_joined <- points_sf_joined %>%
  dplyr::arrange(gss_code)%>%
  dplyr::mutate(GCSE_LocGiz = as.numeric(G_LWard_Local_GCSE))


tm_shape(points_sf_joined) +
  tm_polygons(
    fill = "GCSE_LocGiz",
    fill.scale = tm_scale_intervals(values = "brewer.br_bg",
                                    midpoint = "NA",
                                    style = "fixed",
                                    breaks=breaks1),
    fill.legend = tm_legend(title="Gi*, GCSE Scores",
                            title.size=0.85,
                            size=0.8,
                            # plot outside of the main map
                            #explained below
                            position=tm_pos_out("right", 
                                                "center",
                                                pos.v = "center")))
