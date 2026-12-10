#' Libelles courts des principaux types
#'
#' @description Correspondance code / libelle
#'
#' @param code
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export

libelle_koppen <- function(code) {
  lib <- c(
    Af = "equatorial humide", Am = "tropical de mousson",
    Aw = "tropical a saison seche",
    BWh = "desertique chaud", BWk = "desertique froid",
    BSh = "steppique chaud", BSk = "steppique froid",
    Csa = "mediterraneen a ete chaud", Csb = "mediterraneen a ete tempere",
    Csc = "mediterraneen a ete frais",
    Cwa = "subtropical humide a hiver sec", Cwb = "tempere a hiver sec",
    Cwc = "tempere froid a hiver sec",
    Cfa = "subtropical humide", Cfb = "oceanique", Cfc = "oceanique frais",
    ET = "toundra", EF = "glaciaire"
  )
  out <- lib[code]
  out[is.na(out)] <- ifelse(substr(code[is.na(out)], 1, 1) == "D",
                            "continental", NA)
  unname(out)
}
