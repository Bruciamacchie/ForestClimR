
librarian::shelf(terra,sf,stars,tidyverse,rnaturalearth)

europe <- st_read("/Users/maxm5/pCloud Drive/Base AFI/Administrateur/Traitement R/data/SIG/General/Europe.shp") |>
  group_by() |>
  summarise() |>
  st_sf() |>
  st_transform(4326)

# --- Paramètres --------------------------------------------------
fichier_raster <- "/Users/maxm5/Downloads/Beck_KG_V1/Beck_KG_V1_future_conf_0p0083.tif"
emprise_europe <- ext(europe)   # xmin, xmax, ymin, ymax (lon/lat)
crs_carte      <- "EPSG:3035"              # projection équivalente ETRS89-LAEA

# --- Légende officielle (code, sigle, couleur RGB, libellé français) ---
legende <- tribble(
  ~code, ~sigle, ~r,   ~g,   ~b,   ~libelle,
  1, "Af",  0,   0,   255, "Équatorial humide",
  2, "Am",  0,   120, 255, "Équatorial de mousson",
  3, "Aw",  70,  170, 250, "Tropical à saison sèche",
  4, "BWh", 255, 0,   0,   "Désertique chaud",
  5, "BWk", 255, 150, 150, "Désertique froid",
  6, "BSh", 245, 165, 0,   "Semi-aride chaud",
  7, "BSk", 255, 220, 100, "Semi-aride froid",
  8, "Csa", 255, 255, 0,   "Méditerranéen, été chaud",
  9, "Csb", 200, 200, 0,   "Méditerranéen, été tempéré",
  10, "Csc", 150, 150, 0,   "Méditerranéen, été froid",
  11, "Cwa", 150, 255, 150, "Tempéré, hiver sec, été chaud",
  12, "Cwb", 100, 200, 100, "Tempéré, hiver sec, été tempéré",
  13, "Cwc", 50,  150, 50,  "Tempéré, hiver sec, été froid",
  14, "Cfa", 200, 255, 80,  "Subtropical humide",
  15, "Cfb", 100, 255, 80,  "Tempéré océanique",
  16, "Cfc", 50,  200, 0,   "Océanique subpolaire",
  17, "Dsa", 255, 0,   255, "Continental, été sec et chaud",
  18, "Dsb", 200, 0,   200, "Continental, été sec et tempéré",
  19, "Dsc", 150, 50,  150, "Continental, été sec et froid",
  20, "Dsd", 150, 100, 150, "Continental, été sec, hiver très froid",
  21, "Dwa", 170, 175, 255, "Continental, hiver sec, été chaud",
  22, "Dwb", 90,  120, 220, "Continental, hiver sec, été tempéré",
  23, "Dwc", 75,  80,  180, "Continental, hiver sec, été froid",
  24, "Dwd", 50,  0,   135, "Continental, hiver sec et très froid",
  25, "Dfa", 0,   255, 255, "Continental humide, été chaud",
  26, "Dfb", 55,  200, 255, "Continental humide, été tempéré",
  27, "Dfc", 0,   125, 125, "Subarctique",
  28, "Dfd", 0,   70,  95,  "Subarctique, hiver très froid",
  29, "ET",  178, 178, 178, "Toundra",
  30, "EF",  102, 102, 102, "Calotte glaciaire"
) |>
  mutate(couleur = rgb(r, g, b, maxColorValue = 255),
         etiquette = paste0(sigle, " – ", libelle))

# --- Données : raster + fond de carte ----------------------------
kg <- rast(fichier_raster) |>
  crop(europe) |>
  mask(europe)
names(kg) <- "code"

kg[kg == 0] <- NA                              # 0 = océan dans ce jeu de données


# Reprojeter (méthode "near" obligatoire pour des classes)
kg_proj   <- project(kg, crs_carte, method = "near")
europe_proj <- st_transform(europe, crs_carte)

# Ne garder que les classes présentes, dans l'ordre officiel
presentes <- legende |> filter(code %in% unique(kg$code))
df$etiquette <- factor(df$etiquette, levels = presentes$etiquette)

# --- Carte -------------------------------------------------------

ggplot() +
  geom_sf(data=europe_proj, fill=NA) +
  geom_spatraster(data=kg_proj, na.rm =TRUE) +
  theme_void() +
  coord_sf(crs = crs_carte) +
  scale_fill_manual(values = setNames(presentes$couleur, presentes$etiquette),
                    name = NULL)



carte <- ggplot() +
  geom_sf(data = pays_proj, fill = "grey95", colour = NA) +
  geom_raster(data = df, aes(x = x, y = y, fill = etiquette)) +
  geom_sf(data = pays_proj, fill = NA, colour = "grey30", linewidth = 0.15) +
  scale_fill_manual(values = setNames(presentes$couleur, presentes$etiquette),
                    name = NULL) +
  coord_sf(crs = crs_carte,
           xlim = st_bbox(st_transform(st_as_sfc(st_bbox(c(xmin = -13, xmax = 45,
                                                           ymin = 35, ymax = 71),
                                                         crs = 4326)), crs_carte))[c(1, 3)],
           ylim = st_bbox(st_transform(st_as_sfc(st_bbox(c(xmin = -13, xmax = 45,
                                                           ymin = 35, ymax = 71),
                                                         crs = 4326)), crs_carte))[c(2, 4)],
           expand = FALSE) +
  labs(title = "Classification climatique de Köppen-Geiger en Europe",
       subtitle = "Période 1980-2016",
       caption = "Données : Beck et al. (2018), Scientific Data ; fond : Natural Earth") +
  theme_void(base_size = 11) +
  theme(legend.position = "right",
        legend.text = element_text(size = 8),
        plot.title = element_text(face = "bold"),
        plot.background = element_rect(fill = "white", colour = NA))

print(carte)

ggsave("carte_koppen_europe.png", carte, width = 11, height = 8, dpi = 300)


shp <- climatezones |>
  st_as_sf(coords = c("Lon", "Lat"), crs=4326) |>
  st_intersection(europe) |>
  st_transform(2154) |>
  st_as_stars()

plot(shp)
