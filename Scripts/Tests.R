df_test <- data.frame(
  Date = seq(as.Date("2020-01-01"), as.Date("2020-12-31"), by = "day"),
  Tmin = runif(366, -5, 15),
  Tmax = runif(366, 5, 35)
)

res_dplyr <- Scolyte(df_test)
res_base  <- Scolyte_base(df_test)

all.equal(res_dplyr, res_base, check.attributes = FALSE)
# doit renvoyer TRUE

temps <- microbenchmark(
  Scolyte(df_test),
  Scolyte_base(df_test),
  times=100L
)


france <- st_read('/Users/maxm5/pCloud Drive/Bureau/GeoData/Limites/FranceWGS84.gpkg', quiet=T) |>
  st_transform(4326)
fichiers <- list.files("/Users/maxm5/Desktop/Test", full.names = TRUE)

shp = france

for (i in seq_along(fichiers)) {

  tryCatch({
    r <- rast(fichiers[i]) |>
      crop(shp) |>
      mask(shp)
    tab <- as.data.frame(r)

    r_crop <- crop(r, shp)
    r_crop <- mas


    if(var %in% c("tasmax", "tasmin")) {
      r_crop = r_crop - 273.15
    }
    if(var == "sfcWind") {
      r_crop = r_crop * 3.6
    }
    writeRaster(r_crop, dest, overwrite = TRUE)
  }, error = function(e) message("Échec pour ", dates[i]))

  print(paste("Traitement du n°", i, sep = ""))
}
