#' Indice de secheresse estivale
#'
#' @description Is = PE / M  (PE = pluies d'ete en mm, M en °C)
#'
#' @param P_annuel somme des précipitations annuelles (mm)
#' @param M moyenne des maxima du mois le plus chaud (°C)
#' @param mois_ete Par défaut mois_ete = 6:8, juin, juillet, aout (hemisphere Nord)
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export

indice_secheresse_estivale <- function(P, M, mois_ete = 6:8) {
  PE <- sum(P[mois_ete], na.rm = TRUE)
  list(PE = PE, Is = PE / M)
}
