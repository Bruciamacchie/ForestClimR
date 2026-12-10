#' Carte du nombre de génération annuelle de scolytes
#'
#' @description La fonction renvoie un raster.
#'
#' @format spatraster
#'
#' @import tidyverse
#' @import sf
#' @import terra
#'
#' @author Max Bruciamacchie
#' @export




Solyte_gen <- function(rep, an) {
  # ---------- select raster année
  rep1 = paste(rep,"tasmax_data", sep="/")
  fichiers <- list.files(rep1, pattern = as.character(an), full.names = TRUE)
  fichiers <- fichiers[order(fichiers)]
  r_tmax <- rast(fichiers)
  dates <- str_extract(names(r_tmax), "\\d{2}_\\d{2}_\\d{4}") |>
    as.Date(format = "%d_%m_%Y")
  time(r_tmax) <- dates

  rep2 = paste(rep,"tasmin_data", sep="/")
  fichiers <- list.files(rep1, pattern = as.character(an), full.names = TRUE)
  fichiers <- fichiers[order(fichiers)]
  r_tmin <- rast(fichiers)
  dates <- str_extract(names(r_tmin), "\\d{2}_\\d{2}_\\d{4}") |>
    as.Date(format = "%d_%m_%Y")
  time(r_tmin) <- dates

  # --------- Matrices : chaque ligne = un pixel, chaque colonne = un jour
  m_tmin <- values(r_tmin)
  m_tmax <- values(r_tmax)

  n_pixels <- nrow(m_tmin)
  n_gen <- rep(NA_real_, n_pixels)

  # --------- Traitement par pixel
  for (i in seq_len(n_pixels)) {
    tmin_vec <- m_tmin[i, ]
    tmax_vec <- m_tmax[i, ]

    if (all(is.na(tmin_vec)) || all(is.na(tmax_vec))) next  # pixel océan/NA -> on saute
    df <- data.frame(Date = dates, Tmin = tmin_vec, Tmax = tmax_vec)
    res <- tryCatch(Scolyte_base(df), error = function(e) NULL)
    n_gen[i] <- if (is.null(res) || nrow(res) == 0) 0 else nrow(res)

    if (i %% 50000 == 0) message(i, "/", n_pixels, " pixels traités")
  }

  # --------- Reconstruire un raster à partir du vecteur de résultats
  r_generations <- rast(r_tmin, nlyrs = 1)
  values(r_generations) <- n_gen
  names(r_generations) <- paste0("generations_", an)

  return(r_generations)
}




