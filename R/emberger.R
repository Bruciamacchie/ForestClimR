#' Climat selon Emberger
#'
#' @description Classification Emberger
#'
#' @param P : précipitations mensuelles (mm)
#' @param Tmax : température maximale mensuelle (°C)
#' @param Tmin : température minimale mensuelle (°C)
#' @param Tmoy : (facultatif) temperatures moyennes (°C), sinon (Tmax + Tmin) / 2
#' @param mois_ete Par défaut mois_ete = 6:8, juin, juillet, aout (hemisphere Nord)
#' @param station regroupement possible
#' @param hemisphere: "N" (ete = avril-septembre) ou "S" (ete = octobre-mars)
#' @param seuil_froid 0 °C (Peel et al.) ou -3 °C (Koppen original)
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export

emberger <- function(P, Tmax, Tmin, station = "station", mois_ete = 6:8,
                     Tmoy = NULL, hemisphere = "N", seuil_froid = 0) {

  M = max(Tmax, na.rm = TRUE)
  m = min(Tmin, na.rm = TRUE)

  if (is.null(Tmoy)) Tmoy <- (Tmax + Tmin) / 2
  kg  <- koppen_geiger(Tmoy, P, hemisphere, seuil_froid)
  Pa  <- sum(P, na.rm = TRUE)
  Q2  <- q2_emberger(Pa, M, m)
  Q2s <- q2_stewart(Pa, M, m)
  ise <- indice_secheresse_estivale(P, M, mois_ete)

  data.frame(
    station        = station,
    P_annuel_mm    = Pa,
    M_degC         = M,
    m_degC         = m,
    Q2_Emberger    = round(Q2, 1),
    Q2_Stewart     = round(Q2s, 1),
    PE_mm          = ise$PE,
    Is             = round(ise$Is, 2),
    mediterraneen  = ise$Is < 7,
    etage          = etage_bioclimatique(Q2),
    variante       = variante_thermique(m),
    koppen         = kg,
    koppen_libelle = libelle_koppen(kg),
    stringsAsFactors = FALSE
  )
}
