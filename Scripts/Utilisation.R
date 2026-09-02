librarian::shelf(tidyverse, ForestClimR)

load("/Users/maxm5/MeteoMois.Rdata")

tab <- MeteoMois |>
  filter(Num == 7) |>
  mutate(Temp = (Tmax + Tmin)/2) |>
  group_by(Mois) |>
  summarise(across(c(Pluie, Temp), mean))


GraphOmbro(tab$Temp, tab$Pluie)
