library(ggplot2)
library(dplyr)
library(tidyr)
library(terra)
library(sf)
library(mapview)
library(raster)
library(sp)


###extrair os pixels do ano de 1985###

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

object = read.csv2("tabela_color.csv", sep = ",")

View(object)

object_sf = object %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)%>%
  st_transform(31983)%>%
  st_buffer(dist = 1000)

mapbiomas1985 <- raster("brazil_coverage_1985.tif")

object_sf_4326 <- st_transform(object_sf, crs(mapbiomas1985))

object_sf_4326 <- object_sf_4326[!st_is_empty(object_sf_4326), ]

object_sp <- as(object_sf_4326, "Spatial")

raster_cropped <- crop(mapbiomas1985, object_sp, mask=T)

head(raster_cropped)

mapView(raster_cropped)+
  mapView(object_sf_4326, zcol="ano")

raster_extracted <- extract(raster_cropped, object_sp, na.rm=TRUE, df=TRUE)

raster_extracted = raster::extract(raster_cropped, object_sp, na.rm = TRUE, df = TRUE) 

tabela_extract <- raster_extracted %>%
  filter(!is.na(brazil_coverage_1985))%>%
  count(ID, classe = brazil_coverage_1985, name = "n_pixels" )

tabela_wide <- tabela_extract %>%
  pivot_wider(names_from = classe, values_from = n_pixels, values_fill = 0)%>%
  dplyr::rename("3-Forest_1985" = 2, "4-Savanna_Fomation_1985"=14, "5-Mangrove_1985" = 3, "6-Floodable_Formation_1985" = 4, "11-Wetland_1985"=15, "12-Grassland_1985" = 7, "29-RockyOutcrop_1985" = 8,  "15-Pasture_1985"=9, "41-OtherTemporaryPond_1985"=6, "21-MosaicOfUse_1985"=16, "24-UrbanArea_1985"=10, "30-Mining_1985"=13, "25-OtherNonVegetable_1985"=11, "33-RiverLakeOcean_1985"=5)

write.csv2(tabela_wide, "pixels_mapbiomas_1985.csv", row.names = FALSE)


###extrair os pixels do ano de 2000###

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

object = read.csv2("tabela_color.csv", sep = ",")

object_sf = object %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)%>%
  st_transform(31983)%>%
  st_buffer(dist = 1000)

mapbiomas2000 <- raster("brazil_coverage_2000.tif")

object_sf_4326 <- st_transform(object_sf, crs(mapbiomas2000))

object_sf_4326 <- object_sf_4326[!st_is_empty(object_sf_4326), ]

object_sp <- as(object_sf_4326, "Spatial")

raster_cropped <- crop(mapbiomas2000, object_sp, mask=T)

head(raster_cropped)

mapView(raster_cropped)+
  mapView(object_sf_4326, zcol="ano")

raster_extracted <- extract(raster_cropped, object_sp, na.rm=TRUE, df=TRUE)

raster_extracted = raster::extract(raster_cropped, object_sp, na.rm = TRUE, df = TRUE) 

tabela_extract <- raster_extracted %>%
  filter(!is.na(brazil_coverage_2000))%>%
  count(ID, classe = brazil_coverage_2000, name = "n_pixels" )

tabela_wide <- tabela_extract %>%
  pivot_wider(names_from = classe, values_from = n_pixels, values_fill = 0)%>%
  dplyr::rename("3-Forest_2000" = 2, "4-Savanna_Fomation_2000"=13, "5-Mangrove_2000" = 3, "6-Floodable_Formation_2000" = 4, "11-Wetland_2000"=14, "12-Grassland_2000" = 7, "29-RockyOutcrop_2000" = 8,  "15-Pasture_2000"=9, "41-OtherTemporaryPond_2000"=12, "21-MosaicOfUse_2000"=15, "24-UrbanArea_2000"=10, "30-Mining_2000"=5, "25-OtherNonVegetable_2000"=11, "33-RiverLakeOcean_2000"=6, "39-Soybean_2000"=16, "9-ForestPlantation_2000"=17)

write.csv2(tabela_wide, "pixels_mapbiomas_2000.csv", row.names = FALSE)


###extrair os pixels do ano de 2015###

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

object = read.csv2("tabela_color.csv", sep = ",")

object_sf = object %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)%>%
  st_transform(31983)%>%
  st_buffer(dist = 1000)

mapbiomas2015 <- raster("brazil_coverage_2015.tif")

object_sf_4326 <- st_transform(object_sf, crs(mapbiomas2015))

object_sf_4326 <- object_sf_4326[!st_is_empty(object_sf_4326), ]

object_sp <- as(object_sf_4326, "Spatial")

raster_cropped <- crop(mapbiomas2015, object_sp, mask=T)

head(raster_cropped)

mapView(raster_cropped)+
  mapView(object_sf_4326, zcol="ano")

raster_extracted <- extract(raster_cropped, object_sp, na.rm=TRUE, df=TRUE)

raster_extracted = raster::extract(raster_cropped, object_sp, na.rm = TRUE, df = TRUE) 

tabela_extract <- raster_extracted %>%
  filter(!is.na(brazil_coverage_2015))%>%
  count(ID, classe = brazil_coverage_2015, name = "n_pixels" )

tabela_wide <- tabela_extract %>%
  pivot_wider(names_from = classe, values_from = n_pixels, values_fill = 0)%>%
  dplyr::rename("3-Forest_2015" = 2, "4-Savanna_Fomation_2015"=15, "5-Mangrove_2015" = 3, "6-Floodable_Formation_2015" = 4, "11-Wetland_2015"=7, "12-Grassland_2015" = 8, "29-RockyOutcrop_2015" = 9,  "15-Pasture_2015"=11, "41-OtherTemporaryPond_2015"=14, "21-MosaicOfUse_2015"=16, "24-UrbanArea_2015"=12, "30-Mining_2015"=5, "25-OtherNonVegetable_2015"=13, "33-RiverLakeOcean_2015"=6, "39-Soybean_2015"=17, "9-ForestPlantation_2015"=18)

write.csv2(tabela_wide, "pixels_mapbiomas_2015.csv", row.names = FALSE)


###extrair os pixels do ano de 2024### 

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

object = read.csv2("tabela_color.csv", sep = ",")

object_sf = object %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)%>%
  st_transform(31983)%>%
  st_buffer(dist = 1000)

mapbiomas2024 <- raster("brazil_coverage_2024.tif")

object_sf_4326 <- st_transform(object_sf, crs(mapbiomas2024))

object_sf_4326 <- object_sf_4326[!st_is_empty(object_sf_4326), ]

object_sp <- as(object_sf_4326, "Spatial")

raster_cropped <- crop(mapbiomas2024, object_sp, mask=T)

head(raster_cropped)

mapView(raster_cropped)+
  mapView(object_sf_4326, zcol="ano")

raster_extracted <- extract(raster_cropped, object_sp, na.rm=TRUE, df=TRUE)

raster_extracted = raster::extract(raster_cropped, object_sp, na.rm = TRUE, df = TRUE) 

tabela_extract <- raster_extracted %>%
  filter(!is.na(brazil_coverage_2024))%>%
  count(ID, classe = brazil_coverage_2024, name = "n_pixels" )

tabela_wide <- tabela_extract %>%
  pivot_wider(names_from = classe, values_from = n_pixels, values_fill = 0)%>%
  dplyr::rename("3-Forest_2024" = 2, "4-Savanna_Fomation_2024"=14, "5-Mangrove_2024" = 3, "6-Floodable_Formation_2024" = 4, "11-Wetland_2024"=15, "12-Grassland_2024" = 8, "29-RockyOutcrop_2024" = 9,  "15-Pasture_2024"=10, "41-OtherTemporaryPond_2024"=17, "21-MosaicOfUse_2024"=16, "24-UrbanArea_2024"=11, "30-Mining_2024"=5, "25-OtherNonVegetable_2024"=12, "33-RiverLakeOcean_2024"=7, "39-Soybean_2024"=13, "9-ForestPlantation_2024"=18, "32-Hypersaline_2024"=6)

write.csv2(tabela_wide, "pixels_mapbiomas_2024.csv", row.names = FALSE)


############juntar as tabelas de todos os anos#################

library(sf)
library(dplyr)
library(terra)
library(mapview)
library(stars)

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

tabela_1985 <- read.csv2(file.path("pixels_mapbiomas_1985.csv"), stringsAsFactors = FALSE)

tabela_2000 <- read.csv2(file.path("pixels_mapbiomas_2000.csv"), stringsAsFactors = FALSE)

tabela_2015 <- read.csv2(file.path("pixels_mapbiomas_2015.csv"), stringsAsFactors = FALSE)

tabela_2024 <- read.csv2(file.path("pixels_mapbiomas_2024.csv"), stringsAsFactors = FALSE)

tabela_1985$ID <- as.character(tabela_1985$ID)
tabela_2000$ID <- as.character(tabela_2000$ID)
tabela_2015$ID <- as.character(tabela_2015$ID)
tabela_2024$ID <- as.character(tabela_2024$ID)

setdiff(tabela_2024$ID, tabela_1985$ID)

tabela_1985$ID <- trimws(tabela_1985$ID)
tabela_2000$ID <- trimws(tabela_2000$ID)
tabela_2015$ID <- trimws(tabela_2015$ID)
tabela_2024$ID <- trimws(tabela_2024$ID)

sapply(list(tabela_1985, tabela_2024), function(x) class(x$ID))

length(intersect(tabela_1985$ID, tabela_2024$ID))

length(setdiff(tabela_2024$ID, tabela_1985$ID))

all(tabela_2024$ID %in% tabela_1985$ID)

tabela_pixels <- tabela_1985 %>%
  left_join(tabela_2000, by = "ID")%>%
  left_join(tabela_2015, by = "ID")%>%
  left_join(tabela_2024, by = "ID")

names(tabela_pixels)

tail(names(tabela_pixels))

write.csv2(tabela_pixels, "tabela_pixels.csv", row.names = FALSE)


################vamos juntar a tabela dos pixels com coord geográficas e morfotipos##############################
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
coordenadas <- read.csv("tabela_color.csv", stringsAsFactors = FALSE)

names(coordenadas)

coordenadas <- coordenadas %>%
  rename(ID= indivíduo) %>%
  dplyr::select(ID, latitude, longitude, morfotipo)%>%
  mutate(latitude=as.numeric(gsub(",", ".",latitude)), longitude = as.numeric(gsub(",", ".", longitude)), latitude = case_when(ID == 99 ~ -9.58445,ID == 100 ~ -7.09264,TRUE ~ latitude),longitude = case_when(ID == 99 ~ -55.92094,ID == 100 ~ -48.20129,TRUE ~ longitude))

coordenadas$ID <- as.character(coordenadas$ID)

tabela_pixels <- tabela_pixels %>%
  left_join(coordenadas, by = "ID")

write.csv2(tabela_pixels, "tabela_final.csv", row.names = FALSE)

