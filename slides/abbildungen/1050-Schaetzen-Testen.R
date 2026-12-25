# Schemata für das Foliendeck 1050-Schaetzen-Testen (nur Folien, nicht im Buch).
# Aufruf aus dem Projektordner: Rscript slides/abbildungen/1050-Schaetzen-Testen.R
# Farben, Theme und Bausteine kommen aus _common.R (über .Rprofile).
library(ggplot2)
options(plot_medium = "folien")
theme_set(theme_med("folien"))

speichern <- function(plot, name, hoehe, breite = 7.5) {
  ggsave(file.path("slides/abbildungen", paste0("1050-Schaetzen-Testen-", name, ".png")),
         plot, width = breite, height = hoehe, dpi = 200, bg = "white")
}

# Punkt- und Bereichsschätzung (Schema)
p_s <- ggplot() +
  annotate("point", x = 1.4, y = 2, size = 6, color = dunkelgrau) +
  annotate("segment", x = 0.6, xend = 2.2, y = 1, linewidth = 4, color = blue) +
  annotate("text", x = 1.4, y = 2.38, size = 6.5, color = dunkelgrau, label = "Punktschätzung: „Best Guess“") +
  annotate("text", x = 1.4, y = 1.38, size = 6.5, fontface = "bold", color = textfarbe(blue),
           label = "Bereichsschätzung: plausible Werte") +
  scale_x_continuous(breaks = 0, labels = "0 (kein Effekt)", limits = c(-0.6, 3.2)) +
  referenzlinie(xintercept = 0) +
  coord_cartesian(ylim = c(0.7, 2.6)) +
  labs(x = "Größe des Effekts", y = NULL) + ohne_y_achse()
speichern(p_s, "punkt-und-bereich", 2.8)

# ROPE-Entscheidungsregel: Lage des 95 %-HDI zum ROPE (Schema)
r <- data.frame(y = 3:1, von = c(-0.6, 1.8, 0.2), bis = c(0.5, 3.4, 2.0),
                farbe = c(dunkelgrau, blue, mittelgrau),
                text = c("innerhalb: Annahme", "außerhalb: Ablehnung", "sonst: keine Entscheidung"))
r$schrift <- ifelse(r$farbe == blue, textfarbe(blue), dunkelgrau)
p_r <- ggplot(r) +
  annotate("rect", xmin = -1, xmax = 1, ymin = 0.5, ymax = 3.5, fill = hellgrau) +
  annotate("text", x = 0, y = 3.8, label = "ROPE", size = 6.5, fontface = "bold", color = dunkelgrau) +
  geom_segment(aes(x = von, xend = bis, y = y, yend = y, color = I(farbe)), linewidth = 4) +
  geom_text(aes(x = 3.8, y = y, label = text, color = I(schrift)), hjust = 0, size = 6.5, fontface = "bold") +
  scale_x_continuous(breaks = 0, labels = "0", limits = c(-1.3, 8.6)) +
  coord_cartesian(ylim = c(0.5, 3.95)) +
  labs(x = "95 %-HDI des Effekts", y = NULL) +
  ohne_y_achse() + ohne_gitter() + theme(axis.title.x = element_text(hjust = 0.1))
speichern(p_r, "rope-regel", 3.2)

# R² und sigma: gleiche Gerade, unterschiedliche Streuung (simulierte Daten)
options(tufte_streu = FALSE)  # Schema: ohne Range-Frame und Rug
set.seed(42)
x <- runif(80, 0, 10)
e <- rnorm(80)
sim <- rbind(data.frame(x, y = 2 + x + 0.9 * e, feld = "R² hoch, σ klein"),
             data.frame(x, y = 2 + x + 4 * e, feld = "R² gering, σ groß"))
sim$feld <- factor(sim$feld, levels = unique(sim$feld))
p_r2 <- ggplot(sim, aes(x, y)) +
  geom_point() + geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  facet_wrap(~feld) +
  scale_x_continuous(breaks = NULL) + scale_y_continuous(breaks = NULL) +
  labs(x = "UV", y = "AV") + ohne_gitter() + tufte_aus()
speichern(p_r2, "r2-und-sigma", 3.6)
