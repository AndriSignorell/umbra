
#' Weizenerträge konventioneller und biologischer Betriebe
#'
#' Erzeugt Hektarerträge von Weizenfeldern zusammen mit Stickstoffdüngung,
#' Niederschlag und Bewirtschaftungsform.
#'
#' `r .weizenMeta$description`
#'
#' @param n anzahl der zu erzeugenden Felder.
#'
#' @return ein gelabelter `data.frame` mit folgenden Variablen:
#'
#' `r .rdVariables(.weizenMeta$variables)`
#'
#' @details
#' Der Ertrag folgt einem linearen Modell: 25 dt/ha Grundertrag, 0.15 dt/ha
#' je kg Stickstoff, 0.02 dt/ha je mm Niederschlag; biologisch bewirtschaftete
#' Felder liegen bei gleicher Düngung 8 dt/ha tiefer. Die Streuung beträgt
#' 5 dt/ha. Biobetriebe düngen deutlich weniger, die beiden Prädiktoren
#' Düngung und Bewirtschaftung sind also korreliert.
#'
#' Geeignete Verfahren sind bivariate Analysen, Gruppenvergleiche sowie
#' einfache und multiple lineare Regression mit einer Dummy-Variablen.
#'
#' @concept 1.4 Kennzahlen
#' @concept 1.5 Bivariate Datenanalyse
#' @concept 1.14 t-Tests
#' @concept 1.18 Einfache lineare Regression
#' @concept 1.19 Multiple lineare Regression
#'
#' @export
weizen <- function(n = 120) {

  n <- .assertSampleSize(n, max = 50000L)

  res <- .simulateWeizen(n)

  .labelEmulData(res, meta = .weizenMeta)
}




# == internal helper functions ==========================================


.weizenMeta <- list(

  description = paste(
    "Eine landwirtschaftliche Beratungsstelle hat die Weizenertr\u00e4ge",
    "von Feldern konventioneller und biologischer Betriebe im Mittelland",
    "zusammengetragen. Biobetriebe ernten bekanntlich weniger, d\u00fcngen",
    "aber auch weniger Stickstoff. Die Beraterinnen m\u00f6chten wissen, wie",
    "gross der Ertragsunterschied bei gleicher D\u00fcngung und gleichem",
    "Niederschlag noch ist."
  ),

  variables = c(
    ertrag         = "Kornertrag in dt pro ha",
    stickstoff     = "Stickstoffd\u00fcngung in kg pro ha",
    niederschlag   = "Niederschlag w\u00e4hrend der Vegetationsperiode in mm",
    bewirtschaftung = "Bewirtschaftungsform des Betriebs"
  )
)


.simulateWeizen <- function(n) {

  bewirtschaftung <- factor(
    sample(c("konventionell", "bio"), size = n, replace = TRUE,
           prob = c(0.65, 0.35)),
    levels = c("konventionell", "bio"))

  bio <- bewirtschaftung == "bio"

  # organic farms fertilise far less: the two predictors are correlated
  stickstoff <- round(ifelse(bio,
                             stats::rnorm(n, mean = 45, sd = 20),
                             stats::rnorm(n, mean = 135, sd = 35)))
  stickstoff <- pmax(stickstoff, 0)

  niederschlag <- round(stats::runif(n, 400, 900), -1)

  ertrag <- round(
    25 + 0.15 * stickstoff + 0.02 * niederschlag - 8 * bio +
      stats::rnorm(n, 0, 5), 1)

  data.frame(ertrag, stickstoff, niederschlag, bewirtschaftung)
}
