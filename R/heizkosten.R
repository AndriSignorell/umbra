
#' Heizkosten von Einfamilienhäusern
#'
#' Erzeugt jährliche Heizkosten von Einfamilienhäusern zusammen mit
#' Wohnfläche, Gebäudealter, Anzahl Bewohner und Dämmstandard.
#'
#' `r .heizkostenMeta$description`
#'
#' @param n anzahl der zu erzeugenden Häuser.
#'
#' @return ein gelabelter `data.frame` mit folgenden Variablen:
#'
#' `r .rdVariables(.heizkostenMeta$variables)`
#'
#' @details
#' Die Heizkosten folgen einem linearen Modell: 400 CHF Grundkosten, 12 CHF
#' je Quadratmeter Wohnfläche, 8 CHF je Jahr Gebäudealter und 40 CHF je Bewohner.
#' Gegenüber einem ungedämmten Haus spart eine teilweise Dämmung 300 CHF,
#' eine volle 550 CHF. Die Streuung beträgt 250 CHF.
#'
#' Geeignete Verfahren sind bivariate Analysen, Varianzanalyse und multiple
#' lineare Regression mit Dummy-Variablen.
#'
#' @concept 1.4 Kennzahlen
#' @concept 1.5 Bivariate Datenanalyse
#' @concept 1.16 Varianzanalyse
#' @concept 1.19 Multiple lineare Regression
#'
#' @export
heizkosten <- function(n = 150) {

  n <- .assertSampleSize(n, max = 50000L)

  res <- .simulateHeizkosten(n)

  .labelEmulData(res, meta = .heizkostenMeta)
}




# == internal helper functions ==========================================


.heizkostenMeta <- list(

  description = paste(
    "Ein Energieversorger will seinen Kunden zeigen, wie viel eine",
    "Geb\u00e4uded\u00e4mmung tats\u00e4chlich einspart. Er hat dazu f\u00fcr",
    "eine Stichprobe von Einfamilienh\u00e4usern mit \u00d6lheizung die",
    "Heizkosten eines Jahres zusammen mit einigen Merkmalen der H\u00e4user",
    "erfasst. Dass gr\u00f6ssere und \u00e4ltere H\u00e4user mehr kosten, ist",
    "unbestritten; die Frage ist, wie viel die D\u00e4mmung nach Abzug dieser",
    "Einfl\u00fcsse noch ausmacht."
  ),

  variables = c(
    kosten   = "Heizkosten eines Jahres in CHF",
    flaeche  = "beheizte Wohnfl\u00e4che in Quadratmetern",
    alter    = "Alter des Geb\u00e4udes in Jahren",
    bewohner = "Anzahl im Haus wohnender Personen",
    daemmung = "D\u00e4mmstandard des Geb\u00e4udes"
  )
)


.simulateHeizkosten <- function(n) {

  daemmung <- factor(
    sample(c("keine", "teilweise", "voll"), size = n,
           replace = TRUE, prob = c(0.3, 0.4, 0.3)),
    levels = c("keine", "teilweise", "voll"))

  flaeche <- round(pmin(pmax(stats::rnorm(n, mean = 145, sd = 35), 70), 280))
  alter <- round(pmin(pmax(stats::rgamma(n, shape = 3, scale = 12), 2), 120))
  bewohner <- pmin(stats::rpois(n, 2.5) + 1L, 7L)

  kosten <- round(
    400 + 12 * flaeche + 8 * alter + 40 * bewohner +
      c(0, -300, -550)[as.integer(daemmung)] +
      stats::rnorm(n, 0, 250), -1)

  data.frame(kosten, flaeche, alter, bewohner, daemmung)
}
