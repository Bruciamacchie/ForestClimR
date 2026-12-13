#' Récupération données de vent CHELSA par jour
#'
#' @description La fonction getDailyVentCHELSA permet de récupérer les variables climatiques du
#' serveur CHELSA par jour sur un périmètre donné.
#'
#' @format stack (pile de rasters).
#'
#' @import tidyverse
#' @import sf
#' @import terra
#'
#' @examples
#' getDailyVentCHELSA("1993-01-01","1993-01-02","sfcWind",france)
#'
#' @source \url{https://github.com/VeruGHub/easyclimate}
#'
#' @author Max Bruciamacchie
#' @export

# début = "1993-01-01"
# fin   = "2024-12-31"
# shp = france

getDailyVentCHELSA <- function(début,fin,shp) {
  # Génère toutes les dates de la période voulue
  dates <- seq(as.Date(début), as.Date(fin), by = "day")

  # Construit les URLs vsicurl correspondantes
  base_url <- "/vsicurl/https://os.unil.cloud.switch.ch/chelsa02/chelsa/global/daily/sfcWind"

  build_url <- function(d) {
    yyyy <- format(d, "%Y")
    mm   <- format(d, "%m")
    dd   <- format(d, "%d")
    file.path(base_url, yyyy,
              paste0("CHELSA_sfcWind","_",
                     dd, "_", mm, "_", yyyy, "_V.2.1.tif"))
  }

  urls <- vapply(dates, build_url, character(1))
  out = "sfcWind_data"

  dir.create(out, showWarnings = FALSE)

  for (i in seq_along(urls)) {
    dest <- file.path(out, basename(urls[i]))
    if (file.exists(dest)) next

    tryCatch({
      r <- rast(urls[i]) |>
        crop(shp) |>
        mask(shp)

      r <- r * 3.6

      writeRaster(r, dest, overwrite = TRUE)
    }, error = function(e) message("Échec pour ", dates[i]))

    print(paste("Traitement du n°", dates[i], sep = ""))
  }
}
