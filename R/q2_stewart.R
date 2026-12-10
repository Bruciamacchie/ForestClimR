#' Quotient pluviothermique
#'
#' @description Formule simplifiee de Stewart (1969) : Q2 = 3.43 P / (M - m), M et m en °C
#'
#' @param P_annuel somme des précipitations annuelles (mm)
#' @param M moyenne des maxima du mois le plus chaud (°C)
#' @param m moyenne des minima du mois le plus froid (°C)
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export

q2_stewart <- function(P_annuel, M, m) {
  3.43 * P_annuel / (M - m)
}
