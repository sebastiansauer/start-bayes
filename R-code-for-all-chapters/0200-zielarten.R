library(tidyverse)
library(easystats)
library(nycflights13)
library(ggrepel)
library(gt)
library(dagitty)
library(knitr)


noten2 <- read.csv("data/noten2.csv")
lm_ali <- lm(y ~ x, data = noten2)

lm1_b0 <- coef(lm_ali)[1]
lm1_b2 <- coef(lm_ali)[2]

ali_punkte <- predict(lm_ali, newdata = data.frame(x=42))
ali_vorhersageintervall <- predict(lm_ali, newdata =  data.frame(x=42),
                                    interval = "prediction", level = 0.95)

#noten2 <- read.csv(noten2, "data/noten2.csv")


mw_x <- mean(noten2$x)
mw_y <- mean(noten2$y)
ali_text_col <- textfarbe(ycol)   # lesbare Textvariante der Punktfarbe

# Basis: Punkte, Mittelwerte (gestrichelt), Regressionsgerade, Ali (orange)
p_ali_basis <-
  ggplot(noten2, aes(x, y)) +
  geom_point() +
  referenzlinie(xintercept = mw_x) +
  referenzlinie(yintercept = mw_y) +
  geom_abline(slope = coef(lm_ali)[2], intercept = coef(lm_ali)[1],
              color = beta1col, linewidth = trend_linienbreite) +
  annotate("point", x = 42, y = ali_punkte, color = ycol, size = 3.5) +
  scale_x_continuous(breaks = c(20, 40, 60, 80, 100)) +
  labs(x = "Lernzeit [h] (x)", y = "Klausurpunkte (y)")

# "Ali" als Text in freiem Raum, geschwungener Pfeil zum orangen Punkt
ali_beschriftung <- function(lx, ly, dx, dy, curv) {
  list(
    annotate("text", x = lx, y = ly, label = "Ali", fontface = "bold",
             size = 6, color = ali_text_col),
    annotate("curve", x = lx + dx, y = ly + dy, xend = 42, yend = ali_punkte,
             curvature = curv, color = ali_text_col, linewidth = 0.7,
             arrow = arrow(length = unit(0.12, "inches"), type = "closed"))
  )
}

# (a) Mittelwert-Beschriftung am Rand (außerhalb der Punktwolke)
p_ali_punktschaetzung <-
  p_ali_basis +
  annotate("text", x = Inf, y = mw_y, label = sprintf("MW: %.0f", mw_y),
           hjust = -0.15, size = 5, color = dunkelgrau) +
  annotate("text", x = mw_x, y = -Inf, label = sprintf("MW: %.0f", mw_x),
           hjust = -0.1, vjust = -0.6, size = 5, color = dunkelgrau) +
  ali_beschriftung(30, 110, 2.5, -1, -0.3) +
  coord_cartesian(clip = "off") +
  theme(plot.margin = margin(0.2, 2.2, 0.2, 0.2, "cm"))

p_ali_punktschaetzung

# (b) herangezoomt: Mittelwert-Beschriftung innen, Rest der Daten wird abgeschnitten
p_ali_basis +
  annotate("text", x = 32.8, y = mw_y, label = sprintf("MW: %.0f", mw_y),
           hjust = 0, vjust = -0.5, size = 5, color = dunkelgrau) +
  annotate("text", x = mw_x, y = -Inf, label = sprintf("MW: %.0f", mw_x),
           hjust = 1.1, vjust = -0.6, size = 5, color = dunkelgrau) +
  annotate("errorbar", x = 42, width = 0.8,
           ymin = ali_vorhersageintervall[1, "lwr"],
           ymax = ali_vorhersageintervall[1, "upr"],
           color = ycol) +
  ali_beschriftung(35.5, 60, 1.4, 1.5, -0.35) +
  scale_y_continuous(breaks = c(60, 80, 100)) +
  coord_cartesian(xlim = c(32, 52), ylim = c(55, 112))

studie_a <-
  tibble::tribble(
     ~ Gruppe,      ~`Mit Medikament`,         ~`Ohne Medikament`,
"Männer",    "81/87 überlebt (93%)", "234/270 überlebt (87%)",
"Frauen",  "192/263 überlebt (73%)",   "55/80 überlebt (69%)",
"Gesamt",  "273/350 überlebt (78%)", "289/350 überlebt (83%)"
  ) 


studie_a |> 
  gt()

source("R-Code/kausalstudie1.R")
plot_kausalstudie_a



dag_studie_a <-
  dagitty("dag{
          gender -> drug
          drug -> recovery
          gender -> recovery
          }
      ")

coordinates(dag_studie_a) <-
  list(x = c(gender = 0, drug = 0, recovery  = 1),
       y = c(gender = 0, drug = 1, recovery = 0.5))


par(cex = 2.2)
plot(dag_studie_a)

studie_b <- 
  tibble::tribble(
~ Gruppe,          ~`Ohne Medikament`,          ~`Mit Medikament`,
"geringer Blutdruck",    "81/87 überlebt (93%)", "234/270 überlebt (87%)",
"hoher Blutdruck",  "192/263 überlebt (73%)",   "55/80 überlebt (69%)",
"Gesamt",  "273/350 überlebt (78%)", "289/350 überlebt (83%)"
  )

studie_b |>
  knitr::kable() |>
  kableExtra::kable_styling(full_width = FALSE) |>
  kableExtra::column_spec(1, width = "2.5cm") |>
  kableExtra::column_spec(2, width = "4.2cm") |>
  kableExtra::column_spec(3, width = "4.2cm")

dag_studie_b <-
  dagitty("dag{
          drug -> pressure
          drug -> toxic
          pressure -> recovery
          toxic -> recovery
          }
      ")


coordinates(dag_studie_b) <-
  list(x = c(drug = 0, pressure = 1, toxic = 1, recovery  = 2),
       y = c(drug = 1, pressure = 0, toxic = 2, recovery = 1))


par(cex = 2.2)
plot(dag_studie_b)

data(mtcars)

mtcars$am <- factor(mtcars$am)

ggplot(mtcars) +
  aes(x = hp, y = mpg) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Motorleistung [PS] (hp)", y = "Kraftstoffeffizienz [mpg] (mpg)")

# Statt ggplot-Standard-Legende (ausserhalb des Diagramms) steht die
# Zuordnung Farbe/Gruppe direkt an den Linienenden, in den buchweit
# verwendeten Standardfarben Dunkelblau/Orange.
am_colors <- c("0" = orange, "1" = blue)
am_shapes <- c("0" = 16, "1" = 17)  # Gruppen auch per Symbol (Kreis, Dreieck)

am_labels <-
  mtcars %>%
  group_by(am) %>%
  group_modify(~{
    fit <- lm(mpg ~ hp, data = .x)
    hp_max <- max(.x$hp)
    tibble(hp = hp_max, mpg = predict(fit, newdata = tibble(hp = hp_max)))
  }) %>%
  ungroup() %>%
  mutate(label = paste0("am = ", am),
         textfarbe = textfarbe(am_colors[as.character(am)]))

ggplot(mtcars) +
  aes(x = hp, y = mpg, color = am, fill = am) +
  geom_point(aes(shape = am)) +
  geom_smooth(method = "lm") +
  geom_text(
    data = am_labels,
    aes(x = hp, y = mpg, label = label, color = I(textfarbe)),
    hjust = 0, nudge_x = 5, fontface = "bold", size = 5,
    show.legend = FALSE
  ) +
  scale_color_manual(values = am_colors, guide = "none") +
  scale_fill_manual(values = am_colors, guide = "none") +
  scale_shape_manual(values = am_shapes, guide = "none") +
  # Schlüssel (Symbol + Farbe je Gruppe) im y-Titel, s. gruppen_schluessel() in _common.R
  labs(x = "Motorleistung [PS] (hp)",
       y = paste0("Kraftstoffeffizienz [mpg] (mpg); Getriebeart ",
                  gruppen_schluessel(c("am = 0", "am = 1"), am_colors, am_shapes))) +
  coord_cartesian(clip = "off") +
  theme(plot.margin = margin(5.5, 44, 5.5, 5.5))

library(exams2forms)

quiz_inferenz_files <- list(
  "exr/zielarten-stat-schoice/zielarten-stat-schoice.Rmd",
  "exr/zielart-beschreiben-definition-schoice/zielart-beschreiben-definition-schoice.Rmd",
  "exr/zielart-vorhersagen-punkt-bereich-schoice/zielart-vorhersagen-punkt-bereich-schoice.Rmd",
  "exr/erklaeren-population-vs-kausal-schoice/erklaeren-population-vs-kausal-schoice.Rmd",
  "exr/simpson-paradox-schoice/simpson-paradox-schoice.Rmd",
  "exr/mediator-vs-confounder-schoice/mediator-vs-confounder-schoice.Rmd",
  "exr/modell-definition-schoice/modell-definition-schoice.Rmd",
  "exr/effekt-definition-nicht-kausal-schoice/effekt-definition-nicht-kausal-schoice.Rmd",
  "exr/regr-spezialfaelle-schoice/regr-spezialfaelle-schoice.Rmd",
  "exr/regressionsgleichung-berechnen-schoice/regressionsgleichung-berechnen-schoice.Rmd"
)

exams2forms(quiz_inferenz_files, n = 1)
