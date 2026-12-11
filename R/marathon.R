
#' Laufzeiten an einem Stadtmarathon
#'
#' Erzeugt Zielzeiten von Marathonläuferinnen und -läufern zusammen mit
#' Trainingsumfang, Alter und Geschlecht.
#'
#' `r .marathonMeta$description`
#'
#' @param n anzahl der zu erzeugenden Läuferinnen und Läufer.
#'
#' @return ein gelabelter `data.frame` mit folgenden Variablen:
#'
#' `r .rdVariables(.marathonMeta$variables)`
#'
#' @details
#' Die Zielzeit folgt einem linearen Modell: 300 Minuten Grundzeit, je
#' Trainingskilometer pro Woche 1.2 Minuten weniger, je Altersjahr 0.8
#' Minuten mehr, Frauen 15 Minuten langsamer als Männer. Die Streuung
#' beträgt 18 Minuten.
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
marathon <- function(n = 250) {

  n <- .assertSampleSize(n, max = 50000L)

  res <- .simulateMarathon(n)

  .labelEmulData(res, meta = .marathonMeta)
}




# == internal helper functions ==========================================


.marathonMeta <- list(

  description = paste(
    "Ein Laufclub m\u00f6chte seinen Mitgliedern bei der Vorbereitung auf",
    "den n\u00e4chsten Stadtmarathon realistische Zielzeiten nennen k\u00f6nnen.",
    "Dazu wurden bei der letzten Austragung Teilnehmende nach ihrem",
    "w\u00f6chentlichen Trainingsumfang in den drei Monaten vor dem Lauf",
    "befragt. Der Trainer ist \u00fcberzeugt, dass vor allem der",
    "Trainingsumfang z\u00e4hlt; ob Alter und Geschlecht dar\u00fcber hinaus",
    "eine Rolle spielen, ist umstritten."
  ),

  variables = c(
    zielzeit   = "Zielzeit in Minuten",
    training   = "durchschnittlicher Trainingsumfang in km pro Woche",
    alter      = "Alter in Jahren",
    geschlecht = "Geschlecht der laufenden Person"
  )
)


.simulateMarathon <- function(n) {

  geschlecht <- factor(
    sample(c("m", "w"), size = n, replace = TRUE, prob = c(0.6, 0.4)),
    levels = c("m", "w"))

  training <- round(pmin(pmax(stats::rnorm(n, mean = 50, sd = 18), 15), 110))
  alter <- round(pmin(pmax(stats::rnorm(n, mean = 42, sd = 10), 20), 75))

  zielzeit <- round(
    300 - 1.2 * training + 0.8 * alter +
      c(m = 0, w = 15)[as.character(geschlecht)] +
      stats::rnorm(n, 0, 18))

  data.frame(zielzeit, training, alter, geschlecht)
}
