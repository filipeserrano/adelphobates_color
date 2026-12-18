#### landscape and color - Camila Cason & Filipe C. Serrano ####

library(ggplot2)
library(dplyr)
library(tidyr)
library(terra)
library(sf)
library(mapview)
library(raster)
library(geobr)


#### load data #####

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

## carregar tabela
tabela_landuse = read.csv("tabela_completa.csv", sep = ";") %>% 
  dplyr::mutate(
    morfotipo = trimws(morfotipo),
    latitude = as.numeric(gsub(",", ".",latitude)),
    longitude = as.numeric(gsub(",", ".",longitude))) %>% 
  dplyr::distinct(latitude, longitude, .keep_all = T) 

table(tabela_landuse$morfotipo)


# filtrar só floresta e transformar a tabela noutro formato
tabela_landuse_forest = tabela_landuse %>% 
  dplyr::select(ID, morfotipo, starts_with("X3.Forest_")) %>% # selecionar só colunas com "Forest"
  pivot_longer(cols = starts_with("X3.Forest_"),
               names_to = "Year",
               values_to = "Forest_Cover",
               names_pattern = "Forest_(\\d+)") %>% 
  dplyr::filter(morfotipo != "wine") %>% # removendo "wine", so 1 registro
  dplyr::left_join(tabela_landuse %>% 
                     dplyr::select(ID, latitude, longitude))  %>% 
  dplyr::mutate(Year = as.numeric(gsub(".*_", "", Year))) %>% 
  dplyr::mutate(latitude = case_when(ID == 99 ~ -9.58445,
                                     ID == 100 ~ -7.09264,
                                     TRUE ~ latitude),
                longitude = case_when(ID == 99 ~ -55.92094,
                                      ID == 100 ~ -48.20129,
                                      TRUE ~ longitude))# %>% dplyr::filter(morfotipo != "white-spotted")

# definindo cores
frog_colors = c(
  "orange" = "orange",
  "red" = "red3",
  "yellow" = "yellow2",
  "light sky blue" = "skyblue",
  "black" = "black",
  "yellow with black vermiculations" = "gold3",
  "black with a varied cream pattern" = "grey40",
  "black with blue to green spots" = "darkcyan",
  "white-spotted" = "grey80"
)


unique(tabela_landuse_forest$morfotipo)

table(tabela_landuse_forest$morfotipo)

#transpor a informação de número de indivíduos em cada morfotipo em um gráfico de barras

tabela_grafico <- tabela_landuse_forest %>%
  distinct(ID, .keep_all = TRUE) %>%
  count(morfotipo)

ggplot(tabela_grafico, aes(x=morfotipo, y=n))+
  geom_col(aes(fill = morfotipo), color = "black", alpha = 0.8)+
  scale_fill_manual(values = frog_colors, name = "Morphotype")+
  theme_classic()+
  theme(axis.text.x = element_text(size = 7, angle = 40, hjust = 1),
        axis.text.y = element_text(size = 12),
        axis.title.x = element_text(size = 15),
        axis.title.y = element_text(size = 15),
        legend.text = element_text(size = 8),
        legend.title = element_text(size = 9),
        legend.key.size = unit(0.3, "cm")
  )+
  labs(x = "Morphotype",
       y = "Number of individuals")

# plotar a mudança de forest cover ao longo dos anos
ggplot(tabela_landuse_forest, aes(x = Year, y = Forest_Cover,color = as.factor(morfotipo), group = morfotipo)) +
  stat_smooth (geom="line", alpha=0.8, size=1.3, method = "glm") +
  # geom_smooth(se = F, method = "glm", size = 2.2, aes(alpha = .4)) +
  scale_color_manual(values = frog_colors, name = "Morphotype") +
  theme_classic() +
  theme(axis.text.x = element_text(size = 12),
        axis.text.y = element_text(size = 12),
        axis.title.x = element_text(size = 15),
        axis.title.y = element_text(size = 15)
  ) +
  coord_cartesian(ylim = c(1000, 3300))+
  labs(x = "Year",
       y = "Forest cover (nr of pixels)")


library(janitor)
library(nlme)

# corrigir alguns pontos para as distâncias entre eles não serem 0
tabela_landuse_forest_jittered = tabela_landuse_forest %>%
  mutate(
    latitude = latitude + runif(n(), -1e-7, 1e-7),
    longitude = longitude + runif(n(), -1e-7, 1e-7)
  )



# corremos um modelo linear misto 
# (misto porque estamos a incluir o ID - a avisar que nem todos os pontos são iguais porque os pontos de cada ID devem ser mais semelhantes entre si)
# incluindo essa "correlation" para avisar que alguns pontos são próximos logo também devem ser mais semelhantes do que pontos distantes


lme_spatial0 = lme(Forest_Cover ~ 1, 
                   random = ~ 1 | ID, 
                   correlation = corExp(form = ~ longitude + latitude, nugget = T),
                   data = tabela_landuse_forest_jittered)

lme_spatial1 = lme(Forest_Cover ~ Year, 
                   random = ~ 1 | ID, 
                   correlation = corExp(form = ~ longitude + latitude, nugget = T),
                   data = tabela_landuse_forest_jittered)

lme_spatial2 = lme(Forest_Cover ~ -1 +morfotipo, 
                   random = ~ 1 | ID, 
                   correlation = corExp(form = ~ longitude + latitude, nugget = T),
                   data = tabela_landuse_forest_jittered)

lme_spatial3 = lme(Forest_Cover ~ -1 + Year + morfotipo, 
                   random = ~ 1 | ID, 
                   correlation = corExp(form = ~ longitude + latitude, nugget = T),
                   data = tabela_landuse_forest_jittered)

lme_spatial_full = lme(Forest_Cover ~ -1 + Year * morfotipo, 
                       random = ~ 1 | ID, 
                       correlation = corExp(form = ~ longitude + latitude, nugget = T),
                       data = tabela_landuse_forest_jittered)



# aqui é o resultado do modelo

AIC(lme_spatial0, lme_spatial1, lme_spatial2, lme_spatial3,lme_spatial_full )

summary(lme_spatial_full)

library(emmeans)
library(rnaturalearth)
library(patchwork)
frog_slopes = emtrends(lme_spatial_full, 
                       specs = ~ morfotipo, 
                       var = "Year")

# nesta parte comparamos as cores, usando os resultados do modelo

df_slopes_results = as.data.frame(frog_slopes)

ggplot(df_slopes_results, aes(x = reorder(morfotipo, Year.trend), y = Year.trend, 
                              color = morfotipo)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.3, size = 1.2) +
  geom_point(size = 2.5) +
  scale_color_manual(values = frog_colors) +
  coord_flip() +
  theme_classic() +
  labs(title = "",
       subtitle = "",
       x = "Morphotype",
       y = "Annual Change in Forest Pixels (Slope)") +
  theme(legend.position = "none",
        axis.text.x = element_text(size = 12),
        axis.text.y = element_text(size = 12),
        axis.title.x = element_text(size = 14),
        axis.title.y = element_text(size = 14)
  ) 

# fazemos o mapa #

tabela_landuse_forest_sf = tabela_landuse_forest %>% 
  distinct(ID, .keep_all = T) %>% 
  sf::st_as_sf( coords = c("longitude", "latitude"), crs = 4326)

mapView(tabela_landuse_forest_sf, z = "morfotipo")


br_states = st_read("estados_BR/BR_UF_2024.shp")
latina_america = st_read("Lim_america_do_sul_IBGE_2021/Lim_america_do_sul_2021.shp")

amazonia_legal <- st_read("Limites_Amazonia_Legal_2024_shp/Limites_Amazonia_Legal_2024.shp")
amazonia_legal <- st_transform(amazonia_legal, 4326)

names(br_states)
br_states <- br_states [, c("SIGLA_UF", "geometry")]
centroides_estados <- st_centroid(br_states)

sigla_states <- br_states %>%
  st_point_on_surface() %>%
  mutate(
    x= st_coordinates(.)[,1],
    y= st_coordinates(.)[,2]
  ) %>%
  st_drop_geometry()

sigla_states <- sigla_states %>%
 mutate(
   x = ifelse(SIGLA_UF == "AC", x + 0.1, x),
   y = ifelse(SIGLA_UF == "AC", y + 0.3, y)
   )
 
mapa_central <- ggplot() +
  geom_sf(
    data = latina_america,
    linewidth = 0.4,
    fill = "white",
    color = "grey40"
  ) +
  geom_sf(
    data = br_states,
    linewidth = 0.4,
    fill = "white",
    color = "grey40"
  ) +
  geom_sf(
    data = amazonia_legal,
    linewidth = 0.84,
    fill = NA,
    color = "darkred"
   )+
  geom_sf(
    data = tabela_landuse_forest_sf,
    aes(fill = morfotipo),
    shape = 21,
    size = 3.6,
    color = "black",
    stroke = 0.32,
    alpha = 0.62
  ) +
  geom_text(
    data = sigla_states%>%
      dplyr::filter(SIGLA_UF %in% c("AM", "PA", "RO", "AC", "RR", "AP", "TO", "MA", "MT")),
    aes(x = x, y=y, label=SIGLA_UF),
    size = 3.2,
    fontface = "bold",
    color = "black"
  ) +
  scale_fill_manual(
    values = frog_colors,
    name = "Morphotype"
  ) +
  coord_sf(
    expand = TRUE,
    xlim = c(-58, -44),
    ylim = c(-13, 6)
  ) +
  theme_classic() +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    axis.title = element_blank()
  )

mapa_total <- ggplot()+
  geom_sf(
    data = latina_america,
    fill= "white",
    color = "black",
    linewidth = 0.27
  )+
  geom_rect(
    aes(
      xmin= -58,
      xmax= -44,
      ymin= -13,
      ymax = 6
    ),
    fill = NA,
    color = "red3",
    linewidth = 0.6
  )+
  theme_void()

mapa_final <- mapa_central+
  inset_element(
    mapa_total,
    left = 0.02,
    bottom = 0.72,
    right = 1.7,
    top= 0.95
  )
mapa_final


citation()
