#' Gréation des données météo par année
#'
#' @description La fonction créée une pile de rasters de données météo.
#'
#' @format Stack.
#'
#' @import tidyverse
#' @import sf
#' @import terra
#'
#' @author Max Bruciamacchie
#' @export

# shp = france
CreateRasterAn <- function(rep, shp) {
  # Liste tous les fichiers .tif du dossier rep
  fichiers <- list.files(rep, pattern = "\\.tif$", full.names = TRUE)
  fichiers <- fichiers[order(fichiers)]

  r <- rast(fichiers)
  dates <- str_extract(names(r), "\\d{2}_\\d{2}_\\d{4}") |>
    as.Date(format = "%d_%m_%Y")
  time(r) <- dates
  print("Import terminé .........")

  # Calcule le max par années, pixel par pixel
  r_max <- tapp(r, index = "years", fun = "max", na.rm = TRUE)
  print("Calculs des max par année terminés .........")

  r_year <- r_max |>
    crop(shp) |>
    mask(shp)
  print("Découpage terminé .........")

  return(r_year)
}
