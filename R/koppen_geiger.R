#' Indice de secheresse estivale
#'
#' @description Is = PE / M  (PE = pluies d'ete en mm, M en °C)
#'
#' @param Tmoy : temperatures moyennes mensuelles (°C)
#' @param P Précipitations mensuelles (mm)
#' @param hemisphere: "N" (ete = avril-septembre) ou "S" (ete = octobre-mars)
#' @param seuil_froid 0 °C (Peel et al.) ou -3 °C (Koppen original)
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export

koppen_geiger <- function(Tmoy, P, hemisphere = "N", seuil_froid = 0) {

  ete    <- if (hemisphere == "N") 4:9 else c(10:12, 1:3)
  hiver  <- setdiff(1:12, ete)

  MAT    <- mean(Tmoy)
  MAP    <- sum(P)
  Thot   <- max(Tmoy)
  Tcold  <- min(Tmoy)
  Tmon10 <- sum(Tmoy > 10)
  Pdry   <- min(P)
  Psdry  <- min(P[ete]);   Pswet <- max(P[ete])
  Pwdry  <- min(P[hiver]); Pwwet <- max(P[hiver])

  # Seuil d'aridite (mm) selon la saison des pluies
  Pth <- if (sum(P[hiver]) >= 0.7 * MAP) {
    2 * MAT
  } else if (sum(P[ete]) >= 0.7 * MAP) {
    2 * MAT + 28
  } else {
    2 * MAT + 14
  }

  # E : climats polaires
  if (Thot < 10) return(if (Thot > 0) "ET" else "EF")

  # B : climats secs
  if (MAP < 10 * Pth) {
    l2 <- if (MAP < 5 * Pth) "W" else "S"
    l3 <- if (MAT >= 18) "h" else "k"
    return(paste0("B", l2, l3))
  }

  # A : climats tropicaux
  if (Tcold >= 18) {
    if (Pdry >= 60) return("Af")
    if (Pdry >= 100 - MAP / 25) return("Am")
    return("Aw")
  }

  # C (tempere) ou D (continental)
  l1 <- if (Tcold > seuil_froid) "C" else "D"

  l2 <- if (Psdry < 40 && Psdry < Pwwet / 3) {
    "s"
  } else if (Pwdry < Pswet / 10) {
    "w"
  } else {
    "f"
  }

  l3 <- if (Thot >= 22) {
    "a"
  } else if (Tmon10 >= 4) {
    "b"
  } else if (l1 == "D" && Tcold < -38) {
    "d"
  } else {
    "c"
  }

  paste0(l1, l2, l3)
}
