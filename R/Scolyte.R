#' @description Calcule la date d'une génération de scolytes.
#'
#' @param df data.frame qui contient 3 variables : Date, Tmin et Tmax
#'
#' @return data.frame contenant les dates d'envol des différentes generations de scolytes
#'
#' @import tidyverse
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#'
#' @export

Scolyte <- function(df,
                    SEUIL_DEV         = 8.3,      # Seuil de developpement (deg C)
                    SEUIL_VOL_MIN     = 16,     # Seuil bas de vol de dispersion (deg C)
                    SEUIL_VOL_OPT_MIN = 20,     # Borne basse de l'optimum de vol (deg C)
                    SEUIL_VOL_OPT_MAX = 30,     # Borne haute de l'optimum de vol (deg C)
                    DJ_GENERATION     = 600)    # Degres-jours necessaires pour une generation complete)
  {
  calc_degres_jours <- function(tmin, tmax, seuil = SEUIL_DEV) {
    tmoy <- (tmin + tmax) / 2
    dj <- pmax(tmoy - seuil, 0)
    return(dj)
  }

  out <- df |>
    ungroup() |>
    # arrange(Date) %>%
    mutate(Tmin = as.numeric(Tmin),
           Tmax = as.numeric(Tmax)) |>
    mutate(dj_jour   = calc_degres_jours(Tmin, Tmax)) |>
    mutate(dj_cumul  = cumsum(dj_jour)) |>
    mutate(vol = case_when(
      Tmax >= SEUIL_VOL_OPT_MIN &lead(Tmax >= SEUIL_VOL_OPT_MIN) &
      Tmax <= SEUIL_VOL_OPT_MAX & lead(Tmax) <= SEUIL_VOL_OPT_MAX ~ "optimal",
      Tmax >= SEUIL_VOL_MIN &lead(Tmax >= SEUIL_VOL_MIN)          ~ "possible",
      TRUE                                                        ~ "inactif"
    )) |>
    mutate(generation = floor(dj_cumul / DJ_GENERATION)) |>
    filter(generation > 0) |>
    filter(vol != "inactif") |>
    group_by(generation) |>
    slice(1)

  return(out)
}




