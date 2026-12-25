# Schemata für das Foliendeck 1000-metrische-AV (nur Folien, nicht im Buch).
# Aufruf aus dem Projektordner: Rscript slides/abbildungen/1000-metrische-AV.R
# Farben, Theme und Bausteine kommen aus _common.R (über .Rprofile).
library(ggplot2)
options(plot_medium = "folien")
theme_set(theme_med("folien"))

speichern <- function(plot, name, hoehe, breite = 7.5) {
  ggsave(file.path("slides/abbildungen", paste0("1000-metrische-AV-", name, ".png")),
         plot, width = breite, height = hoehe, dpi = 200, bg = "white")
}

# Binäre UV: Achsenabschnitt = Mittelwert der Referenzgruppe, Steigung = Unterschied
kidiq <- read.csv("data/kidiq.csv")
mw <- tapply(kidiq$kid_score, kidiq$mom_hs, mean)
d <- data.frame(x = c(0, 1), y = as.numeric(mw))
p_b <- ggplot(d, aes(x, y)) +
  annotate("segment", x = 0, xend = 1, y = d$y[1], yend = d$y[1], color = mittelgrau, linetype = "dashed") +
  geom_line(color = trendfarbe, linewidth = trend_linienbreite) +
  annotate("segment", x = 1, xend = 1, y = d$y[1], yend = d$y[2] - 0.5, color = orange, linewidth = 1.5) +
  geom_point(size = 6, color = dunkelgrau) +
  annotate("text", x = 0, y = d$y[1] - 1.7, label = "β₀ = 78", size = 7, fontface = "bold", color = dunkelgrau) +
  annotate("text", x = 1.05, y = mean(d$y), label = "β₁ = 12", hjust = 0, size = 7, fontface = "bold",
           color = textfarbe(orange)) +
  scale_x_continuous(breaks = 0:1, labels = c("0\n(ohne)", "1\n(mit)"), limits = c(-0.25, 1.5)) +
  coord_cartesian(ylim = c(75, 93)) +
  labs(x = "Schulabschluss der Mutter (mom_hs)", y = "Mittlerer IQ des Kindes") + ohne_gitter()
speichern(p_b, "beta-binaer", 4.3, 5)

# Interaktion: gleiche vs. unterschiedliche Steigung (Schema)
g <- rbind(
  data.frame(feld = "Keine Interaktion: parallel", gr = c("a", "b"), a = c(1, 2), b = c(1, 1)),
  data.frame(feld = "Interaktion: nicht parallel", gr = c("a", "b"), a = c(0.4, 2.4), b = c(1.6, 0.6)))
g$feld <- factor(g$feld, levels = unique(g$feld))
g$farbe <- ifelse(g$gr == "a", blue, orange)
p_i <- ggplot(g) +
  geom_segment(aes(x = 0, xend = 3, y = a, yend = a + 3 * b, color = I(farbe)), linewidth = 1.6) +
  geom_text(aes(x = 3.1, y = a + 3 * b, label = ifelse(gr == "a", "ohne", "mit"),
                color = I(textfarbe(farbe))), hjust = 0, size = 6.5, fontface = "bold") +
  facet_wrap(~feld) +
  scale_x_continuous(breaks = NULL, limits = c(0, 3.9)) + scale_y_continuous(breaks = NULL) +
  labs(x = "IQ der Mutter", y = "IQ des Kindes; Mutter ohne / mit Schulabschluss") +
  ohne_gitter() + theme(strip.text = element_text(size = 15))
speichern(p_i, "interaktion", 3.4)
