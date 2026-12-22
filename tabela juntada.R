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

tabela_final <- tabela_1985 %>%
  left_join(tabela_2000, by = "ID")%>%
  left_join(tabela_2015, by = "ID")%>%
  left_join(tabela_2024, by = "ID")

names(tabela_final)

tail(names(tabela_final))

write.csv2(tabela_final, "tabela_final.csv", row.names = FALSE)
