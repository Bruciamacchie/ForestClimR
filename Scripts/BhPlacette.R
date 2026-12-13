librarian::shelf(tidyverse,readxl,sf,terra,stars)

pla <- read_excel("/Users/maxm1/pCloudSync/EnCours/Possibilités/Data/Foret3/PA_placettes.xlsx") |>
  st_as_sf(coords=c("QX_PLAG","QY_PLAG"), crs=2154)

plot(st_geometry(pla))

df <- map |>
  select(Année, Mois, BH) |>
  st_intersection(pla) |>
  st_drop_geometry() |>
  filter(Année >= 2016 & Année <= 2020) |>
  filter(Mois >= 4 & Mois <= 9) |>
  group_by(CCOD_PLA) |>
  summarise(BH = sum(BH)/5)

