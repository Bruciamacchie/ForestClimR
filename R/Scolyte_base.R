#' Calcule le nombre de génération de scolytes par année
#'
#' @description La fonction peut être utilisée dans un dplyr::mutate.
#'
#' @param df = data.frame contenant tmin et tmax temperatures minimale et maximale journaliere (deg C).
#' @param SEUIL_DEV = temp (deg C) en dessous de laquelle les larves sont inactives.
#' @param DJ_GENERATION = somme des températures (deg C) au-dessus de SEUIL_DEV.
#' @param SEUIL_VOL_MIN = si le paramètre DJ_GENERATION est atteint, seuil de température (deg C)
#'  pour un départ possible.
#' @param SEUIL_VOL_OPT_MIN = seuil mini de température (deg C) pour un départ optimal.
#' @param SEUIL_VOL_OPT_MAX = seuil max de température (deg C) pour un départ optimal.
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export

Scolyte_base <- function(df,
                         SEUIL_DEV         = 8.3,
                         SEUIL_VOL_MIN     = 16,
                         SEUIL_VOL_OPT_MIN = 20,
                         SEUIL_VOL_OPT_MAX = 30,
                         DJ_GENERATION     = 600) {

  calc_degres_jours <- function(tmin, tmax, seuil = SEUIL_DEV) {
    tmoy <- (tmin + tmax) / 2
    dj <- pmax(tmoy - seuil, 0)
    return(dj)
  }

  Tmin <- as.numeric(df$Tmin)
  Tmax <- as.numeric(df$Tmax)
  n    <- length(Tmax)

  # Degrés-jours et cumul
  dj_jour  <- calc_degres_jours(Tmin, Tmax)
  dj_cumul <- cumsum(dj_jour)

  # Equivalent de dplyr::lead(Tmax) : décalage d'un cran, NA au dernier
  Tmax_lead <- c(Tmax[-1], NA)

  # Classification du vol (ordre de priorité respecté : optimal écrase possible)
  vol <- rep("inactif", n)

  idx_possible <- which(Tmax >= SEUIL_VOL_MIN & Tmax_lead >= SEUIL_VOL_MIN)
  vol[idx_possible] <- "possible"

  idx_optimal <- which(Tmax >= SEUIL_VOL_OPT_MIN & Tmax_lead >= SEUIL_VOL_OPT_MIN &
                         Tmax <= SEUIL_VOL_OPT_MAX & Tmax_lead <= SEUIL_VOL_OPT_MAX)
  vol[idx_optimal] <- "optimal"

  # Génération
  generation <- floor(dj_cumul / DJ_GENERATION)

  # filter(generation > 0) & filter(vol != "inactif")
  keep <- generation > 0 & vol != "inactif"

  if (!any(keep)) {
    out <- df[0, ]
    out$dj_jour    <- numeric(0)
    out$dj_cumul   <- numeric(0)
    out$vol        <- character(0)
    out$generation <- numeric(0)
    return(out)
  }

  idx_keep <- which(keep)
  gen_keep <- generation[idx_keep]

  # group_by(generation) %>% slice(1) : 1ère occurrence de chaque génération,
  # dans l'ordre où elles apparaissent
  first_idx <- idx_keep[!duplicated(gen_keep)]

  out <- df[first_idx, , drop = FALSE]
  out$dj_jour    <- dj_jour[first_idx]
  out$dj_cumul   <- dj_cumul[first_idx]
  out$vol        <- vol[first_idx]
  out$generation <- generation[first_idx]

  out
}
