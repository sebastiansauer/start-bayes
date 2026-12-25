# Schemata für das Foliendeck 0400-Verteilungen (nur Folien, nicht im Buch).
# Aufruf aus dem Projektordner: Rscript slides/abbildungen/0400-Verteilungen.R
# Farben, Theme und Bausteine kommen aus _common.R (über .Rprofile).
library(ggplot2)
library(patchwork)
options(plot_medium = "folien")
theme_set(theme_med("folien"))

speichern <- function(plot, name, hoehe) {
  ggsave(file.path("slides/abbildungen", paste0("0400-Verteilungen-", name, ".png")),
         plot, width = 7.5, height = hoehe, dpi = 200, bg = "white")
}

flaeche <- function(f, von, bis, titel, x = NULL) {
  d <- data.frame(x = seq(von, bis, length.out = 400))
  d$y <- f(d$x)
  ggplot(d, aes(x, y)) +
    geom_area(fill = mittelgrau) +
    labs(subtitle = titel, x = x, y = NULL) +
    ohne_y_achse() + ohne_gitter()
}
saeulen <- function(d, titel, x = NULL) {
  ggplot(d, aes(factor(k), p)) +
    geom_col(fill = mittelgrau, width = 0.85) +
    labs(subtitle = titel, x = x, y = NULL) +
    ohne_y_achse() + ohne_gitter()
}

# Überblick: Form der vier Verteilungen
ueberblick <- (flaeche(\(x) dunif(x, 0, 3), 0, 3, "Gleichverteilung") +
  coord_cartesian(ylim = c(0, 0.5)) |
  saeulen(data.frame(k = 0:9, p = dbinom(0:9, 9, 0.7)), "Binomialverteilung")) /
  (flaeche(\(x) 2 * dnorm(x), 0, 4, "Halbe Normalverteilung") |
     flaeche(dexp, 0, 4, "Exponentialverteilung"))
speichern(ueberblick, "ueberblick", 4.4)

# Gleichverteilung: diskret und stetig
gleich <- (saeulen(data.frame(k = 1:6, p = 1 / 6), "diskret", "Augenzahl eines Würfels") +
  coord_cartesian(ylim = c(0, 0.25))) |
  (flaeche(\(x) dunif(x, 0, 3), 0, 3, "stetig", "Wert (x)") +
     coord_cartesian(ylim = c(0, 0.5)))
speichern(gleich, "gleichverteilung", 2.8)

# dbinom vs. pbinom: n = 3 Züge, p = 2/5
bin <- function(auswahl, titel, wert) {
  d <- data.frame(k = 0:3, p = dbinom(0:3, 3, 2 / 5))
  d$farbe <- ifelse(d$k %in% auswahl, blue, mittelgrau)
  ggplot(d, aes(factor(k), p, fill = I(farbe))) +
    geom_col(width = 0.85) +
    geom_text(aes(label = sprintf("%.2f", p)), vjust = -0.4, size = 6) +
    labs(title = titel, subtitle = wert, x = "Anzahl Treffer (k)", y = NULL) +
    ohne_y_achse() + ohne_gitter() + coord_cartesian(ylim = c(0, 0.5))
}
speichern(
  bin(2, "dbinom(x = 2, ...)", sprintf("genau 2 Treffer: %.2f", dbinom(2, 3, 2 / 5))) |
    bin(0:2, "pbinom(q = 2, ...)", sprintf("höchstens 2 Treffer: %.2f", pbinom(2, 3, 2 / 5))),
  "dbinom-pbinom", 3.6)

# 2 von 4 Freunden: 12 geordnete Paare, davon 6 verschiedene
paare <- expand.grid(platz1 = LETTERS[1:4], platz2 = LETTERS[1:4])
paare <- subset(paare, platz1 != platz2)
paare$neu <- as.integer(paare$platz1) < as.integer(paare$platz2)
freunde <- ggplot(paare, aes(platz1, platz2)) +
  geom_tile(aes(fill = I(ifelse(neu, blue, hellgrau))), color = "white", linewidth = 2) +
  geom_text(aes(label = paste0(platz1, platz2), color = I(ifelse(neu, "white", dunkelgrau))),
            size = 8, fontface = "bold") +
  scale_y_discrete(limits = rev) +
  labs(x = "1. Platz", y = "2. Platz") +
  ohne_gitter()
ggsave("slides/abbildungen/0400-Verteilungen-freunde.png", freunde,
       width = 4.5, height = 4.2, dpi = 200, bg = "white")

# Exponentialverteilung: größeres lambda, schnellerer Verfall
raten <- c(0.5, 1, 2)
ex <- expand.grid(x = seq(0, 5, 0.02), rate = raten)
ex$y <- dexp(ex$x, ex$rate)
mw <- data.frame(rate = raten, m = 1 / raten)
beschriftung <- function(d) factor(sprintf("λ = %.1f", d$rate))
ex$feld <- beschriftung(ex)
mw$feld <- beschriftung(mw)
expo <- ggplot(ex, aes(x, y)) +
  geom_area(fill = mittelgrau) +
  geom_vline(data = mw, aes(xintercept = m), color = blue, linewidth = 1.2) +
  geom_text(data = mw, aes(x = m + 0.15, y = 1.8, label = sprintf("1/λ = %.1f", m)),
            hjust = 0, size = 6, fontface = "bold", color = textfarbe(blue)) +
  facet_wrap(~feld) +
  labs(x = "Wert (x)", y = NULL) +
  ohne_y_achse() + ohne_gitter() + tufte_aus()
speichern(expo, "exponential-raten", 3.1)
