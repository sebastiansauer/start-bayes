# Schemata für das Foliendeck 0500-Globusversuch (nur Folien, nicht im Buch).
# Aufruf aus dem Projektordner: Rscript slides/abbildungen/0500-Globusversuch.R
# Farben, Theme und Bausteine kommen aus _common.R (über .Rprofile).
library(ggplot2)
options(plot_medium = "folien")
theme_set(theme_med("folien"))

speichern <- function(plot, name, hoehe, breite = 7.5) {
  ggsave(file.path("slides/abbildungen", paste0("0500-Globusversuch-", name, ".png")),
         plot, width = breite, height = hoehe, dpi = 200, bg = "white")
}

# Wie gut passen 6 Treffer bei 9 Würfen zu drei Hypothesen?
hyp <- c(0.7, 1 / 3, 0)
titel <- c("π = 0.7", "π = 1/3", "π = 0")
d <- expand.grid(k = 0:9, h = seq_along(hyp))
d$p <- dbinom(d$k, 9, hyp[d$h])
d$feld <- factor(titel[d$h], levels = titel)
d$an <- d$k == 6
p_h <- ggplot(d, aes(factor(k), p, fill = I(ifelse(an, blue, mittelgrau)))) +
  geom_col(width = 0.85) +
  geom_text(data = subset(d, an), aes(y = pmax(p, 0), label = ifelse(p == 0, "0", sprintf("%.3f", p))),
            vjust = -0.5, nudge_x = ifelse(subset(d, an)$p > 0 & subset(d, an)$p < 0.1, 1.2, 0),
            size = 6, fontface = "bold", color = textfarbe(blue)) +
  facet_wrap(~feld) +
  scale_x_discrete(breaks = c("0", "3", "6", "9")) +
  coord_cartesian(ylim = c(0, 0.42)) +
  labs(x = "Anzahl Wasser (W) bei 9 Würfen", y = NULL) +
  ohne_y_achse() + ohne_gitter()
speichern(p_h, "likelihood-hypothesen", 3.2)
