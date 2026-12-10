#' Indices climatiques d'Emberger
#'
#' @description Indices : Quotient pluviothermique Q2, Q2 simplifie de Stewart,
#' Indice de secheresse estivale, Etage bioclimatique et variante thermique (hiver),
#' Type climatique de Koppen-Geiger (Peel et al., 2007)
#'
#' @param df : colonnes attendues : station, mois (1-12), P, Tmax, Tmin
#' Donnees d'entree : 12 valeurs mensuelles (de janvier a decembre)
#' @param mois_ete Par défaut mois_ete = 6:8, juin, juillet, aout (hemisphere Nord)
#' @param hemisphere: "N" (ete = avril-septembre) ou "S" (ete = octobre-mars)
#' @param seuil_froid 0 °C (Peel et al.) ou -3 °C (Koppen original)
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export

emberger_multi <- function(df, mois_ete = 6:8, hemisphere = "N",seuil_froid = 0) {

  # emberger_Mm <- function(Tmax, Tmin) {
  #   list(M = max(Tmax, na.rm = TRUE), m = min(Tmin, na.rm = TRUE))
  # }

  res <- lapply(split(df, df$station), function(d) {
    d <- d[order(d$mois), ]
    emberger(d$P, d$Tmax, d$Tmin, station = d$station[1], mois_ete = mois_ete,
             Tmoy = if ("Tmoy" %in% names(d)) d$Tmoy else NULL,
             hemisphere = hemisphere, seuil_froid = seuil_froid)
  })
  do.call(rbind, res)
}







