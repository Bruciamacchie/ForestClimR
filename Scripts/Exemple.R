
exemple <- data.frame(
  station = rep(c("Station A", "Station B"), each = 12),
  mois    = rep(1:12, 2),
  P    = c(75, 60, 55, 50, 40, 20, 8, 15, 55, 90, 85, 80,     # A
           40, 35, 30, 25, 15,  5, 1,  3, 15, 30, 40, 45),    # B
  Tmax = c(12, 13, 16, 18, 22, 27, 30, 30, 26, 21, 16, 13,
           17, 19, 22, 25, 29, 34, 38, 37, 33, 27, 22, 18),
  Tmin = c( 3,  4,  6,  8, 12, 16, 19, 19, 16, 12,  7,  4,
            6,  7, 10, 12, 16, 20, 23, 23, 20, 15, 10,  7)
)



tab <- exemple |> filter(station == "Station A")


q2_emberger <- function(P_annuel, M, m) {
  MK <- M + 273.15
  mK <- m + 273.15
  2000 * P_annuel / (MK^2 - mK^2)
}

q2_emberger(sum(tab$P), max(tab$Tmax), min(tab$Tmin))

q2_stewart <- function(P_annuel, M, m) {
  3.43 * P_annuel / (M - m)
}

q2_stewart(sum(tab$P), max(tab$Tmax), min(tab$Tmin))


# ---- Indice de secheresse estivale ----------------------------------------

# Is = PE / M  (PE = pluies d'ete en mm, M en °C)
# Climat mediterraneen si Is < 7 (Emberger) ; seuil plus strict Is < 5 (Daget)
# mois_ete : juin, juillet, aout par defaut (hemisphere Nord)
indice_secheresse_estivale <- function(P, M, mois_ete = 6:8) {
  PE <- sum(P[mois_ete], na.rm = TRUE)
  list(PE = PE, Is = PE / M)
}

indice_secheresse_estivale(tab$P, max(tab$Tmax))

