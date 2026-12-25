# Schemata für das Foliendeck 0900-lineare-modelle (nur Folien, nicht im Buch).
# Aufruf aus dem Projektordner: Rscript slides/abbildungen/0900-lineare-modelle.R
# Farben, Theme und Bausteine kommen aus _common.R (über .Rprofile).
library(ggplot2)
options(plot_medium = "folien")
theme_set(theme_med("folien"))

speichern <- function(plot, name, hoehe, breite = 7.5) {
  ggsave(file.path("slides/abbildungen", paste0("0900-lineare-modelle-", name, ".png")),
         plot, width = breite, height = hoehe, dpi = 200, bg = "white")
}

# Punktschätzer vs. Post-Verteilung für das Regressionsgewicht (Schema)
d <- data.frame(x = seq(-3.3, 3.3, 0.01))
d$y <- dnorm(d$x)
feld <- function(plot, titel) {
  plot + labs(subtitle = titel, x = "Wert des Parameters", y = NULL) +
    scale_x_continuous(breaks = NULL, limits = c(-3.4, 3.4)) +
    coord_cartesian(ylim = c(0, 0.42)) +
    ohne_y_achse() + ohne_gitter() + tufte_aus()
}
library(patchwork)
p_fb <- feld(ggplot() + annotate("point", x = 0, y = 0.015, size = 7, color = dunkelgrau),
             "Frequentistisch: ein Punkt") |
  feld(ggplot(d, aes(x, y)) + geom_area(fill = blue), "Bayes: eine Verteilung")
speichern(p_fb, "punkt-vs-verteilung", 2.9)

# Linearer Zusammenhang: konstanter Zuwachs b je Einheit von X (Schema)
stufen <- data.frame(x = 1:3, y = 1:3)
p_lin <- ggplot() +
  geom_abline(intercept = 0, slope = 1, color = trendfarbe, linewidth = trend_linienbreite) +
  geom_segment(data = stufen, aes(x = x, xend = x + 1, y = y, yend = y), color = mittelgrau, linewidth = 1) +
  geom_segment(data = stufen, aes(x = x + 1, xend = x + 1, y = y, yend = y + 1), color = orange, linewidth = 1.5) +
  geom_text(data = stufen, aes(x = x + 0.5, y = y - 0.22), label = "+1", size = 6.5, color = dunkelgrau) +
  geom_text(data = stufen, aes(x = x + 1.12, y = y + 0.4), label = "+b", hjust = 0, size = 6.5,
            fontface = "bold", color = textfarbe(orange)) +
  scale_x_continuous(breaks = NULL) + scale_y_continuous(breaks = NULL) +
  coord_cartesian(xlim = c(0.4, 4.7), ylim = c(0.4, 4.5)) +
  labs(x = "X", y = "Y") + ohne_gitter()
speichern(p_lin, "linear", 4.2, 4.8)

# Achsenabschnitt und Steigung im zentrierten Modell (Werte: m_adelie_starkes_beta1)
b0 <- 190; b1 <- 6.5
p_beta <- ggplot() +
  geom_abline(intercept = b0, slope = b1, color = trendfarbe, linewidth = trend_linienbreite) +
  referenzlinie(xintercept = 0) +
  annotate("segment", x = 0, xend = 1, y = b0, yend = b0, color = mittelgrau, linewidth = 1) +
  annotate("segment", x = 1, xend = 1, y = b0, yend = b0 + b1, color = orange, linewidth = 1.5) +
  annotate("point", x = 0, y = b0, size = 5, color = dunkelgrau) +
  annotate("text", x = -0.08, y = b0 + 1.1, label = "β₀", hjust = 1, size = 8, fontface = "bold", color = dunkelgrau) +
  annotate("text", x = 1.07, y = b0 + b1 / 2, label = "β₁", hjust = 0, size = 8, fontface = "bold",
           color = textfarbe(orange)) +
  annotate("text", x = 0.5, y = b0 - 1, label = "1 kg", size = 6.5, color = dunkelgrau) +
  scale_x_continuous(breaks = c(-1, 0, 1)) +
  coord_cartesian(xlim = c(-1, 1.35), ylim = c(183, 199)) +
  labs(x = "Körpermasse, zentriert [kg]", y = "Mittlere Flossenlänge [mm]") + ohne_gitter()
speichern(p_beta, "beta0-beta1", 4.4, 4.8)
