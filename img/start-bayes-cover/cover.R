# Cover "Start:Bayes!" -- Priori x Likelihood ∝ Posteriori, berechnet statt gezeichnet
#
# Aufruf aus dem Projektordner:  Rscript img/start-bayes-cover/cover.R
# Ausgabe: start-bayes-cover-neu.png (2100 x 3000 px, 7 x 10 Zoll bei 300 dpi)
#          start-bayes-cover-neu.pdf (Vektor, fuer den Druck)
#
# Inhalt: Globusversuch aus dem Buch, 6 x Wasser bei 9 Wuerfen.
# Drei Prioris (gleichverteilt, Stufe bei 0.5, spitz um 0.5), dieselbe Likelihood,
# Posteriori per Gitterapproximation. Alle Kurven sind auf Flaeche 1 normiert und
# teilen eine y-Achse -- so sieht man, dass die Posteriori schmaler/hoeher wird.

if (!exists("okabe_linie")) source("_common.R")
library(ggplot2)
grDevices::pdf(NULL)  # ggplotGrob() soll kein Rplots.pdf anlegen

# Cover-Ausnahme vom Buch-Stil: keine Tufte-Hooks, kein y-Titel oben
options(tufte_streu = FALSE, tufte_linie = FALSE, y_label_oben = FALSE)

# --- Daten ------------------------------------------------------------------
w <- 6; n <- 9
p <- sort(c(seq(0, 1, length.out = 2001), 0.5 - 1e-9))  # Stufe senkrecht zeichnen

prioris <- list(
  "1" = rep(1, length(p)),
  "2" = ifelse(p < 0.5, 0, 1),
  "3" = exp(-5 * abs(p - 0.5))
)

normiere <- function(y) y / (sum(y) * (1 / (length(p) - 1)))

lik <- normiere(dbinom(w, n, p))

d <- do.call(rbind, lapply(names(prioris), function(z) {
  prior <- normiere(prioris[[z]])
  post  <- normiere(prior * lik)
  data.frame(
    zeile  = z,
    spalte = rep(c("Priori", "Likelihood", "Posteriori"), each = length(p)),
    p      = rep(p, 3),
    dichte = c(prior, lik, post)
  )
}))
d$spalte <- factor(d$spalte, levels = c("Priori", "Likelihood", "Posteriori"))

spaltenfarben <- c(Priori = zinnober, Likelihood = blue, Posteriori = green)

# --- 3x3-Raster ---------------------------------------------------------------
raster <- ggplot(d, aes(p, dichte, colour = spalte, fill = spalte)) +
  geom_area(alpha = 0.25, colour = NA, position = "identity") +
  geom_line(linewidth = 1.1, lineend = "round") +
  geom_hline(yintercept = 0, colour = dunkelgrau, linewidth = 0.4) +
  facet_grid(zeile ~ spalte) +
  scale_colour_manual(values = spaltenfarben, guide = "none") +
  scale_fill_manual(values = spaltenfarben, guide = "none") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  theme_void() +
  theme(strip.text = element_blank(),
        panel.spacing.x = unit(0.35, "in"),
        panel.spacing.y = unit(0.3, "in"))

# --- Gesamtseite (7 x 10 Zoll, Koordinaten in Zoll) -------------------------
logo <- grid::rasterGrob(png::readPNG("img/Golem_hex.png"), interpolate = TRUE)

# Raster: x 0.75 .. 6.25, y 1.6 .. 6.4; Spaltenmitten fuer die Koepfe
rx <- c(0.75, 6.25); spalt <- 0.35
bw <- (diff(rx) - 2 * spalt) / 3
mitte <- rx[1] + bw / 2 + (0:2) * (bw + spalt)
fuge  <- rx[1] + bw + spalt / 2 + (0:1) * (bw + spalt)
kopf_y <- 6.7

cover <- ggplot() +
  coord_cartesian(xlim = c(0, 7), ylim = c(0, 10), expand = FALSE) +
  ggtext::geom_richtext(
    aes(x = 3.5, y = 8.85),
    label = paste0("Start<span style='color:", blue, "'>:</span>Bayes!"),
    family = "Lato", fontface = "bold", size = 23, colour = fast_schwarz,
    fill = NA, label.colour = NA) +
  annotate("text", x = 3.5, y = 8.05,
           label = "Einführung in die Bayes-Statistik mit R",
           family = "Lato", size = 7, colour = fast_schwarz) +
  annotation_custom(logo, xmin = 3.0, xmax = 4.0, ymin = 7.05, ymax = 7.65) +
  annotate("text", x = mitte, y = kopf_y,
           label = c("Priori", "Likelihood", "Posteriori"),
           family = "Lato", fontface = "bold", size = 5.5,
           colour = okabe_text[c(5, 2, 3)]) +
  annotate("text", x = fuge, y = kopf_y, label = c("×", "∝"),
           family = "Lato", size = 7, colour = dunkelgrau) +
  annotation_custom(ggplotGrob(raster),
                    xmin = rx[1], xmax = rx[2], ymin = 1.6, ymax = 6.45) +
  annotate("text", x = 3.5, y = 0.85, label = "Sebastian Sauer",
           family = "Lato", fontface = "bold", size = 11, colour = fast_schwarz) +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(0, 0, 0, 0))

ziel <- "img/start-bayes-cover/start-bayes-cover-neu"
ggsave(paste0(ziel, ".png"), cover, width = 7, height = 10, dpi = 300,
       device = ragg::agg_png)
ggsave(paste0(ziel, ".pdf"), cover, width = 7, height = 10, device = cairo_pdf)

# Kontrolle: Gipfelhoehen der Posteriori je Zeile
print(tapply(d$dichte[d$spalte == "Posteriori"], d$zeile[d$spalte == "Posteriori"], max))
