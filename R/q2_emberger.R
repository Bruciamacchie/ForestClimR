#' Quotient pluviothermique
#'
#' @description Formule d'Emberger (1955) : Q2 = 2000 P / (M^2 - m^2), M et m en Kelvin.
#'
#' @param P_annuel somme des précipitations annuelles (mm)
#' @param M moyenne des maxima du mois le plus chaud (°C)
#' @param m moyenne des minima du mois le plus froid (°C)
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export

q2_emberger <- function(P_annuel, M, m) {
  MK <- M + 273.15
  mK <- m + 273.15
  2000 * P_annuel / (MK^2 - mK^2)
}
