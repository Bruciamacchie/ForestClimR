#' Etages bioclimatiques
#'
#' @description Classification Emberger
#'
#' @param Q2 : coefficient ombrothermique Emberger
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export

etage_bioclimatique <- function(Q2,
                                seuils = c(10, 45, 70, 110, 150),
                                etages = c("saharien", "aride", "semi-aride",
                                           "subhumide", "humide", "perhumide")) {
  as.character(cut(Q2, breaks = c(-Inf, seuils, Inf), labels = etages,
                   right = FALSE))
}
