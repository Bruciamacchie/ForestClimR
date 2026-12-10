#' Calcule les degres-jours d'un jour donne au-dessus d'un seuil
#'
#' @description La fonction peut être utilisée dans un dplyr::mutate.
#'
#' @param tmin temperature minimale journaliere (deg C)
#' @param tmax temperature maximale journaliere (deg C)
#' @param seuil seuil de developpement (deg C)
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export

calc_degres_jours <- function(tmin, tmax, seuil = SEUIL_DEV) {
  tmoy <- (tmin + tmax) / 2
  dj <- pmax(tmoy - seuil, 0)
  return(dj)
}
