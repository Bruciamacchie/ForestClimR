librarian::shelf(tidyverse, ForestClim, sf, easyclimate, terra, patchwork,
                 tidyterra)

############## BASE METEO MOIS #####################

dispNew <- st_read('/Users/maxm5/pCloud Drive/Base AFI/Administrateur/Traitement R/data/SIG/General/AFI_stands_perimeter_L93.gpkg')
dispOld <- st_read('/Users/maxm5/pCloud Drive/Base AFI/Administrateur/Traitement R/data/SIG/General/Dispositifs/Dispositifs.gpkg')

ListeNew = sort(unique(dispNew$NumDisp))
ListeOld = sort(unique(dispOld$Num))
diff <- setdiff(ListeNew, ListeOld)

dispNew <- dispNew |>
  rename(Num = NumDisp)

AddMeteoMois <- data.frame()


for (i in 1:length(diff)) {
  dispositif <- dispNew |>
    filter(Num == diff[i])

  df <- extractClimateMonthly(dispositif, "1993-01", "2022-12") |>
    mutate(Num = diff[i]) |>
    dplyr::select(Num,Année,Mois,Pluie,Tmax,Tmin)

  AddMeteoMois <- rbind(AddMeteoMois, df)
  print(paste0("Traitement du dispositif ...",dispositif$Nom, "... terminé"))
}

load('/Users/maxm5/pCloud Drive/Base AFI/Meteo/MeteoMois.Rdata')
MeteoMois <- rbind(MeteoMois, AddMeteoMois)

save(MeteoMois, file="MeteoMois14.Rdata")


############## BASE METEO JOUR #####################

AddMeteoJour <- data.frame()
début = "1993-01-01"
fin = "1993-12-31"
# fin = "2022-12-31"

for (i in 1:2) {
  dispositif <- dispNew[i, ]

  df <- extractClimateDaily(dispositif, début, fin) |>
    mutate(Num = dispositif$Num) |>
    dplyr::select(Num,Année,Mois,Jour,Pluie,Tmax,Tmin)

  AddMeteoJour <- rbind(AddMeteoJour, df)
  print(paste0("Traitement du dispositif ...",dispositif$Nom, "... terminé"))
}

save(AddMeteoJour, file="MeteoJour0.Rdata")

############## DIAGRAMME OMBROTHERMIQUE #####################
# load('/Users/maxm5/pCloud Drive/Base AFI/Meteo/MeteoMois.Rdata')
legend = data.frame(Période = seq(0,5),
                    Légende = c("1993-1997","1998-2002","2003-2007","2008-2012","2013-2017","2018-2022"))
debut = 1993
df <- MeteoMois |>
  mutate(Année = as.numeric(Année)) |>
  mutate(Période = floor((Année-debut)/5)) |>
  left_join(legend, by = join_by(Période)) |>
  mutate(Légende = as.factor(Légende))

listeClimat <- unique(df$Num)

dossier_sortie <- '/Users/maxm5/pCloud Drive/Base AFI/Meteo/GraphOmbro'
dir.create(dossier_sortie, recursive = TRUE, showWarnings = FALSE)

for (i in 1:length(listeClimat)) {
  NumDisp = listeClimat[i]

  tab <- df |>
    filter(Num == NumDisp) |>
    mutate(Temp = (Tmax + Tmin)/2) |>
    group_by(Période, Mois) |>
    summarise(across(c(Pluie, Temp), mean)) |>
    left_join(legend, by = join_by(Période))

  p <- GraphOmbro(tab$Temp, tab$Pluie, factor(tab$Légende))

  ggsave(
    filename = file.path(dossier_sortie, paste0(NumDisp, "-GraphOmbro.pdf")),
    plot = p,
    width = 8,
    height = 6,
    units = "in"
  )
}

############## CREATION STACK METEO #####################
france <- st_read('/Users/maxm5/pCloud Drive/Bureau/GeoData/Limites/FranceWGS84.gpkg') |>
  st_transform(4326)
# --------------- Vent
rep = "/Users/maxm5/pCloudSync/Packages/ForestClimR/sfcWind_data"
ans <- CreateRasterAn(rep, france)
ans <- ans * 3.6
save(ans, file = "VentAns.Rdata")

mois <- CreateRasterMois(rep, france)
mois <- mois * 3.6
save(mois, file = "VentMois.Rdata")

# --------------- Tmax
rep = "/Users/maxm5/pCloudSync/Packages/ForestClimR/tasmax_data"
ans <- CreateRasterAn(rep, france)
ans <- ans - 273.15
save(ans, file = "tmaxAns.Rdata")

mois <- CreateRasterMois(rep, france)
mois <- mois - 273.15
save(mois, file = "tmaxMois.Rdata")

plot(ans[["y_1999"]])
plot(mois[["ym_199912"]])



################# BASE CHELSA Climate ##############
france <- st_read('/Users/maxm5/pCloud Drive/Bureau/GeoData/Limites/FranceWGS84.gpkg', quiet=TRUE) |>
  st_transform(4326)

getDailyTempCHELSA("1993-01-01","2024-12-31",france,"tasmin")
getDailyTempCHELSA("1993-01-01","2024-12-31",france,"tasmax")
getDailyVentCHELSA("1993-01-01","2024-12-31",france)
getDailyPluieCHELSA("1993-01-01","2024-12-31",france)



############# SCOLYTES ############

# --------- Test rapidité
load("~/pCloudSync/Packages/ForestClimR/MeteoJour0.Rdata")

library(microbenchmark)
temps <- microbenchmark(
  Scolyte_base(AddMeteoJour),
  Scolyte(AddMeteoJour),
  times=1000L
  )

# --------- Cartes
rep = "/Users/maxm5/pCloudSync/Packages/ForestClimR"

p1 <- Solyte_gen(rep, 2018)
p2 <- Solyte_gen(rep, 2019)
p3 <- Solyte_gen(rep, 2020)
p4 <- Solyte_gen(rep, 2021)

s <- c(p1,p2,p3,p4)

ggplot() +
  geom_spatraster(data = s) +
  facet_wrap(~lyr, ncol = 2) +
  # coord_sf(crs = 2154) +
  scale_fill_whitebox_c(
    palette = "bl_yl_rd",
    direction = 1,
    n.breaks = 6
  ) +
  theme_void() +
  labs(fill="Nb")

writeRaster(p1, "scolyte_generations_2018.tif", overwrite = TRUE)
writeRaster(p4, "scolyte_generations_2021.tif", overwrite = TRUE)


writeRaster(r_generations_2020, paste0("scolyte_generations_", annee, ".tif"), overwrite = TRUE)

################## MOIS ####################
rep <- '/Users/maxm5/pCloud Drive/Base AFI/Meteo/tasmax_data'
france <- st_read('/Users/maxm5/pCloud Drive/Bureau/GeoData/Limites/FranceWGS84.gpkg') |>
  st_transform(4326)

r <-  CreateRasterMois


tm <- geodata::worldclim_country("france", var="tavg", res=10, path=tempdir())
pr <- geodata::worldclim_country("france", var="prec", res=10, path = tempdir())
kg <- koppen_raster(tm, pr)
plot(kg)

ggplot() +
  geom_spatraster(data=kg) +
  theme_void()



mar <- st_read('/Users/maxm5/Downloads/Forets_WGS84_LayerToKML.kmz')


