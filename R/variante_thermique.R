#' Etages bioclimatiques - Variantes thermiques
#'
#' @description Classification Emberger variantes hiver
#'
#' @param Q2 : coefficient ombrothermique Emberger
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export


variante_thermique <- function(m,
                               seuils = c(-3, 0, 3, 7),
                               variantes = c("hiver tres froid", "hiver froid",
                                             "hiver frais", "hiver tempere",
                                             "hiver chaud")) {
  as.character(cut(m, breaks = c(-Inf, seuils, Inf), labels = variantes,
                   right = FALSE))
}
