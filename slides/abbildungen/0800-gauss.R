# Schemata für das Foliendeck 0800-gauss (nur Folien, nicht im Buch).
# Aufruf aus dem Projektordner: Rscript slides/abbildungen/0800-gauss.R
# Farben, Theme und Bausteine kommen aus _common.R (über .Rprofile).
library(ggplot2)
options(plot_medium = "folien")
theme_set(theme_med("folien"))

speichern <- function(plot, name, hoehe, breite = 7.5) {
  ggsave(file.path("slides/abbildungen", paste0("0800-gauss-", name, ".png")),
         plot, width = breite, height = hoehe, dpi = 200, bg = "white")
}

# Zwei Parameter: Mittelwert und Streuung einer Normalverteilung (Schema)
d <- data.frame(x = seq(-3.3, 3.3, 0.01))
d$y <- dnorm(d$x)
p_n <- ggplot(d, aes(x, y)) +
  geom_area(fill = hellgrau) +
  annotate("segment", x = 0, xend = 0, y = 0, yend = dnorm(0), color = blue, linewidth = 1.5) +
  annotate("segment", x = 0, xend = 1, y = dnorm(1), yend = dnorm(1), color = orange, linewidth = 1.5,
           arrow = arrow(length = unit(0.12, "in"), ends = "both", type = "closed")) +
  annotate("text", x = 0, y = 0.435, label = "Mittelwert μ", size = 7, fontface = "bold", color = textfarbe(blue)) +
  annotate("text", x = 1.15, y = dnorm(1), label = "Streuung σ", hjust = 0, size = 7, fontface = "bold",
           color = textfarbe(orange)) +
  scale_x_continuous(breaks = NULL, limits = c(-3.3, 3.6)) +
  labs(x = "Flossenlänge", y = NULL) +
  ohne_y_achse() + ohne_gitter() + tufte_aus()
speichern(p_n, "mu-und-sigma", 3.1)
