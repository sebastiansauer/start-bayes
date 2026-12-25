# Schemata für das Foliendeck 0200-zielarten (nur Folien, nicht im Buch).
# Aufruf aus dem Projektordner: Rscript slides/abbildungen/0200-zielarten.R
# Farben, Theme und Bausteine kommen aus _common.R (über .Rprofile).
library(ggplot2)
options(plot_medium = "folien")
theme_set(theme_med("folien"))

speichern <- function(plot, name, hoehe, breite = 7.5) {
  ggsave(file.path("slides/abbildungen", paste0("0200-zielarten-", name, ".png")),
         plot, width = breite, height = hoehe, dpi = 200, bg = "white")
}

# Studie A: Anteil Überlebender mit/ohne Medikament (Zahlen: tbl-studie-a)
studie <- data.frame(
  gruppe = factor(c("Männer", "Frauen", "Gesamt"), levels = c("Gesamt", "Frauen", "Männer")),
  mit = c(81 / 87, 192 / 263, 273 / 350),
  ohne = c(234 / 270, 55 / 80, 289 / 350))
lang <- rbind(
  data.frame(gruppe = studie$gruppe, anteil = studie$mit, arm = "mit", besser = studie$mit > studie$ohne),
  data.frame(gruppe = studie$gruppe, anteil = studie$ohne, arm = "ohne", besser = studie$ohne > studie$mit))
lang$farbe <- ifelse(lang$arm == "mit", blue, mittelgrau)
lang$schrift <- ifelse(lang$arm == "mit", textfarbe(blue), dunkelgrau)
p_a <- ggplot(lang, aes(anteil, gruppe)) +
  geom_line(aes(group = gruppe), color = gitterfarbe, linewidth = 2) +
  geom_point(aes(color = I(farbe)), size = 6) +
  geom_text(aes(label = sprintf("%s %.0f %%", arm, 100 * anteil), color = I(schrift),
                hjust = ifelse(besser, -0.2, 1.2)), size = 6.5, fontface = "bold") +
  scale_x_continuous(limits = c(0.56, 1.06), breaks = NULL) +
  labs(x = "Anteil Überlebender mit und ohne Medikament", y = NULL) +
  ohne_gitter() + theme(axis.line.x = element_blank(), axis.text.y = element_text(size = 19))
speichern(p_a, "studie-a-anteile", 3.4)
