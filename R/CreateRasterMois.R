#' Gréation des données météo par mois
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
CreateRasterMois <- function(rep, shp) {
  # Liste tous les fichiers .tif du dossier rep
  fichiers <- list.files(rep, pattern = "\\.tif$", full.names = TRUE)
  fichiers <- fichiers[order(fichiers)]

  r <- rast(fichiers)
  dates <- str_extract(names(r), "\\d{2}_\\d{2}_\\d{4}") |>
    as.Date(format = "%d_%m_%Y")
  time(r) <- dates
  print("Import terminé .........")

  # Calcule le max par mois et année, pixel par pixel
  r_max <- tapp(r, index = "yearmonths", fun = "max", na.rm = TRUE)
  print("Calculs des max par mois et année terminés .........")

  r_month <- r_max |>
    crop(shp) |>
    mask(shp)
  print("Découpage terminé .........")

  return(r_month)
}





