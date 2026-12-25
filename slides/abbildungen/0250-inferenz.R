# Schemata für das Foliendeck 0250-inferenz (nur Folien, nicht im Buch).
# Aufruf aus dem Projektordner: Rscript slides/abbildungen/0250-inferenz.R
# Farben, Theme und Bausteine kommen aus _common.R (über .Rprofile).
library(ggplot2)
options(plot_medium = "folien")
theme_set(theme_med("folien"))

speichern <- function(plot, name, hoehe) {
  ggsave(file.path("slides/abbildungen", paste0("0250-inferenz-", name, ".png")),
         plot, width = 7.5, height = hoehe, dpi = 200, bg = "white")
}

# Konfidenzintervall: Punktschätzer vs. Schätzbereich (Steigung aus lm_ali)
lm_ali <- lm(y ~ x, data = read.csv("data/noten2.csv"))
b1 <- unname(coef(lm_ali)[2])
ki <- unname(confint(lm_ali)[2, ])
p_ki <- ggplot() +
  annotate("point", x = b1, y = 2, size = 6, color = dunkelgrau) +
  annotate("segment", x = ki[1], xend = ki[2], y = 1, linewidth = 4, color = blue) +
  annotate("text", x = b1, y = 2.4, size = 6.5, color = dunkelgrau,
           label = sprintf("Punktschätzer: %.1f", b1)) +
  annotate("text", x = b1, y = 1.4, size = 6.5, fontface = "bold", color = textfarbe(blue),
           label = sprintf("95 %%-Schätzbereich: %.1f bis %.1f", ki[1], ki[2])) +
  scale_x_continuous(limits = c(0.5, 1.3), breaks = seq(0.5, 1.3, 0.2)) +
  coord_cartesian(ylim = c(0.7, 2.6)) +
  labs(x = "Steigung (Klausurpunkte pro Stunde Lernzeit)", y = NULL) +
  ohne_y_achse()
speichern(p_ki, "konfidenzintervall", 2.9)

# p-Wert: Fläche "mindestens so extrem" unter der Nullhypothese (Schema)
beob <- 1.7
kurve <- data.frame(x = seq(-3.6, 3.6, 0.01))
kurve$dichte <- dnorm(kurve$x)
p_p <- ggplot(kurve, aes(x, dichte)) +
  geom_area(data = subset(kurve, x >= beob), fill = orange) +
  geom_area(data = subset(kurve, x <= -beob), fill = orange) +
  geom_line(linewidth = 1.2) +
  referenzlinie(xintercept = beob) +
  annotate("text", x = beob + 0.1, y = 0.33, hjust = 0, size = 6.5, color = dunkelgrau,
           label = "beobachtetes\nErgebnis", lineheight = 0.9) +
  annotate("text", x = 2.2, y = 0.13, hjust = 0, size = 6.5, fontface = "bold",
           color = textfarbe(orange), label = "p-Wert =\nbeide Flächen", lineheight = 0.9) +
  scale_x_continuous(breaks = 0, labels = "kein Effekt", limits = c(-3.6, 4.6)) +
  labs(x = "Mögliche Ergebnisse, wenn die Nullhypothese gilt", y = NULL) +
  ohne_y_achse() + tufte_aus()
speichern(p_p, "p-wert", 3.2)

# Signifikanz: Liegt die Null im Schätzbereich? (Schema)
sig <- data.frame(y = c(2, 1), von = c(0.5, -0.6), bis = c(2.1, 1.0),
                  farbe = c(blue, mittelgrau),
                  text = c("signifikant", "nicht signifikant"),
                  schrift = c(textfarbe(blue), dunkelgrau))
p_sig <- ggplot(sig) +
  referenzlinie(xintercept = 0) +
  geom_segment(aes(x = von, xend = bis, y = y, yend = y, color = I(farbe)), linewidth = 4) +
  geom_text(aes(x = 2.4, y = y, label = text, color = I(schrift)),
            hjust = 0, size = 6.5, fontface = "bold") +
  scale_x_continuous(breaks = 0, labels = "0 (kein Effekt)", limits = c(-1.2, 4.6)) +
  coord_cartesian(ylim = c(0.5, 2.5)) +
  labs(x = "Schätzbereich für den Effekt", y = NULL) +
  ohne_y_achse()
speichern(p_sig, "signifikanz", 2.7)
