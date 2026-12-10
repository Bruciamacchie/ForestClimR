###########################################################################################################
#####                                    Fonction GraphOmbro                                         #####
###########################################################################################################
#' Diagramme ombrothermique
#'
#' @description Edition d'un diagramme ombrothermique à partir d'informations mensuelles sur les températures
#' et les précipitations.
#'
#' @return La fonction renvoie graphique au format ggplot.
#'
#' @import ggplot2
#'
#' @param temp = vecteur contenant les températures
#' @param precip = vecteur contenant les précipitations
#'
#' @examples
#' Precipitation = c(92,82,70,64,49,38,29,31,46,68,96,106)
#' Temperature = c(6.4,7.6,9.6,11.6,15.4,18.3,20.8,20.9,18.1,14.2,9.4,7.3)
#' ClimatOmbro(Precipitation, Temperature)
#'
#' @author Bruciamacchie Max et étudiants FIF
#'
#' @export


GraphOmbro <- function(temp, precip, period) {
  Mois = c("Jan.","Fev.","Mar.","Avr.","Mai.","Juin","Jui.","Aou.","Sep.","Oct.","Nov.","Dec.")
  tab <- data.frame(Mois, precip, temp, period)
  tab$Mois <- factor(tab$Mois, levels=Mois)

  p <- ggplot(tab, aes(x = Mois)) +
    geom_area(aes(y = temp*2, group = 1), fill = "yellow") +
    geom_bar(aes(y = precip), stat='identity', fill='lightblue', color='blue') +
    geom_line(aes(y = temp*2, group = 1), color = "red") +
    geom_point(aes(y = temp*2), colour = "red") +
    scale_y_continuous(sec.axis = sec_axis(~./2, name = "Température")) +
    labs(x="", y="Précipitation") + theme_bw() +
    theme(axis.text.y = element_text(color = "blue")) +
    theme(axis.title.y = element_text(color = "blue")) +
    theme(axis.text.y.right = element_text(color = "red")) +
    theme(axis.title.y.right = element_text(color = "red")) +
    facet_wrap(~period, ncol=2)

  return(p)
}
