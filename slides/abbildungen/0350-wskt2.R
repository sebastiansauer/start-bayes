# Schemata für das Foliendeck 0350-wskt2 (nur Folien, nicht im Buch).
# Aufruf aus dem Projektordner: Rscript slides/abbildungen/0350-wskt2.R
# Farben, Theme und Bausteine kommen aus _common.R (über .Rprofile).
library(ggplot2)
options(plot_medium = "folien")
theme_set(theme_med("folien"))

speichern <- function(plot, name, hoehe, breite = 7.5) {
  ggsave(file.path("slides/abbildungen", paste0("0350-wskt2-", name, ".png")),
         plot, width = breite, height = hoehe, dpi = 200, bg = "white")
}

# Würfel: günstige Augenzahlen hervorgehoben
wuerfel <- function(treffer) {
  d <- data.frame(auge = 1:6)
  d$an <- d$auge %in% treffer
  ggplot(d, aes(auge, 1)) +
    geom_tile(aes(fill = I(ifelse(an, blue, hellgrau))), color = "white", linewidth = 3) +
    geom_text(aes(label = auge, color = I(ifelse(an, "white", dunkelgrau))),
              size = 13, fontface = "bold", nudge_y = 0.12) +
    geom_text(aes(label = "1/6", color = I(ifelse(an, "white", dunkelgrau))),
              size = 6.5, nudge_y = -0.28) +
    coord_equal() + theme_leer()
}
speichern(wuerfel(c(2, 4, 6)), "wuerfel-gerade", 1.4)
speichern(wuerfel(1:2), "wuerfel-disjunkt", 1.4)
