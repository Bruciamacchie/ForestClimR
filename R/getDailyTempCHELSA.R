#' Récupération données de temp CHELSA par jour
#'
#' @description La fonction getDailyTempCHELSA permet de récupérer les variables climatiques du
#' serveur CHELSA par jour sur un périmètre donné.
#'
#' @format stack (pile de rasters).
#'
#' @import tidyverse
#' @import sf
#' @import terra
#'
#' @examples
#' getDailyTempCHELSA("1993-01-01","1993-01-02","tasmax",france)
#'
#' @source \url{https://github.com/VeruGHub/easyclimate}
#'
#' @author Max Bruciamacchie
#' @export

# début = "1993-01-01"
# fin   = "2025-08-29"
# shp = france
# var = "tasmin"

getDailyTempCHELSA <- function(début,fin,shp,var) {
  # Génère toutes les dates de la période voulue
  dates <- seq(as.Date(début), as.Date(fin), by = "day")

  # Construit les URLs vsicurl correspondantes
  base_url <- "/vsicurl/https://os.unil.cloud.switch.ch/chelsa02/chelsa/global/daily"
  base_url <- paste(base_url, var, sep="/")

  build_url <- function(d) {
    yyyy <- format(d, "%Y")
    mm   <- format(d, "%m")
    dd   <- format(d, "%d")
    file.path(base_url, yyyy,
              paste0("CHELSA_",var,"_",
                     dd, "_", mm, "_", yyyy, "_V.2.1.tif"))
  }

  urls <- vapply(dates, build_url, character(1))
  out = paste(var,"data", sep="_")

  dir.create(out, showWarnings = FALSE)

  for (i in seq_along(urls)) {
    dest <- file.path(out, basename(urls[i]))
    if (file.exists(dest)) next

    tryCatch({
      r <- rast(urls[i]) |>
        crop(shp) |>
        mask(shp)

      r <- r - 273.15

      writeRaster(r, dest, overwrite = TRUE)
    }, error = function(e) message("Échec pour ", dates[i]))

    print(paste("Traitement du n°", dates[i], sep = ""))
  }

}
