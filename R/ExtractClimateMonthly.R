#' Récupération données WolrdClim par mois
#'
#' @description La fonction extractClimate permet de récupérer les variables Tmin, Tmax et Prec
#' par mois sur un périmètre donné.
#'
#' @format Data frame contenant 5 variables.
#'
#' @import tidyverse
#' @import sf
#'
#' @examples
#' res <- ExtractClimateMonthly(perim, "2002-01-01", "2022-12-31")
#'
#' @source \url{https://github.com/VeruGHub/easyclimate}
#'
#' @author Max Bruciamacchie
#' @export


ExtractClimateMonthly <- function(shp, début, fin) {
  zone <- shp |>
    st_transform(2154) |>
    st_buffer(dist = 1000) |>
    st_transform(4326)

  ex <- get_monthly_climate(coords = st_as_sfc(st_bbox(zone)),
                          climatic_var = c("Tmin", "Tmax", "Prcp"),
                          period = c(paste(début, fin, sep=":")),
                          output = "df")

  tab <- ex |>
    mutate(Année = str_sub(date, start = 1, end = 4)) |>
    mutate(Mois = str_sub(date, start = 6, end = 7)) |>
    group_by(Année, Mois) |>
    summarise(Pluie = mean(Prcp),
              Tmax = mean(Tmax),
              Tmin = mean(Tmin))

  return(tab)
}
