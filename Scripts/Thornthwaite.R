librarian::shelf(tidyverse, sf)

########### IMPORT #########
# load("/Users/maxm1/pCloudSync/Cours/APT3/MicroProjetsR/2023/Sujet3/Parroy.Rdata")

########### CALCULS #########
#--------------- Calcul de l'ETP -------------
polys <- carte |>
  arrange(ID) |>
  group_by(ID) |>
  slice(1) |>
  dplyr::select(ID)

plot(st_geometry(polys))

tab <- carte |>
  st_drop_geometry() |>
  mutate(Tmoy  = (Tmax+Tmin)/2) |>
    group_by(ID, Année, Mois) |>
    summarise(Tmoy = mean(Tmoy),
              Pluie = mean(Pluie),
              i     = (Tmoy/5)^1.514) |>
  group_by(ID, Année) |>
  mutate(I = sum(i, na.rm=T)) |>
  mutate(alpha = 0.016*I+0.5,
         ETP = ifelse(10*Tmoy/I <=0, 0, 16*(10*Tmoy/I)^alpha),
         BH = Pluie - ETP)

map <- tab |>
  left_join(polys, by = join_by(ID)) |>
  st_sf()

########### Dessins #########
map1 <- map |>
  filter(Année >= 2017) |>
  filter(Mois >=5 & Mois <=9)

ggplot() +
  geom_sf(data=map1, aes(fill=BH, color=BH)) +
  facet_grid(Année ~ Mois) +
  theme_void() +
  scale_fill_gradient2(low='red', mid='white', high="darkblue", midpoint=-50) +
  scale_color_gradient2(low='red', mid='white', high="darkblue", midpoint=-50)


