library(rstanarm)   # Bayes-Modelle
library(tidyverse)
library(easystats)
library(palmerpenguins)  # Datensatz "penguins"

library(icons)
library(gt)
library(ggridges)
library(plotly)
library(patchwork)
library(plotly)
library(dagitty)

data(penguins, package = "palmerpenguins")
penguins_nona <-
  penguins |> drop_na(sex, body_mass_g)  # keine fehlenden Werte

m_penguins_sex <- 
  stan_glm(body_mass_g ~ sex, data = penguins_nona)

parameters(m_penguins_sex) |>
  select(1,2,4,5,6) |>
  print_md()

m_penguins_sex_post <-
  m_penguins_sex |> 
  as_tibble()

m_penguins_sex_post |> 
  count(sexmale_positiv = sexmale > 0)

knitr::include_graphics("img/5v5531.jpg")

source("funs/plot_rope_hdi.R")
rope_hdi_grid()

ojs_define(farben_rope = list(blau = blue, rope = zinnober, hdi = fast_schwarz, grau = dunkelgrau))

m_penguins_species <- stan_glm(body_mass_g ~ species, 
                  data = penguins, 
                  refresh = 0,  # unterdrückt Ausgabe der Posteriori-Stichproben
                  seed = 42  # zur Reproduzierbarkeit
                  )

rope(m_penguins_species) |>
  dplyr::select(-Component, -Effects, -CI) |>
  print_md()

plot(rope(m_penguins_species)) +
  scale_fill_intervall() +
  labs(title = NULL, x = "Mögliche Parameterwerte", y = NULL)

parameters(m_penguins_species) |> 
  plot() +
  geom_rect(aes(xmin = 0-80, xmax = 0+80, ymin = -Inf, ymax = Inf),
              fill = blue, alpha = 0.2, color = NA) +
  labs(x = "Koeffizient", y = NULL)

plot(rope(m_penguins_species, range = c(-200, 200))) +
  scale_fill_intervall() +
  labs(title = NULL, x = "Mögliche Parameterwerte", y = NULL)

rope(m_penguins_species, range = c(-500, 500), ci = .89, ci_method = "HDI") |>
  dplyr::select(-Effects, -Component, -CI) |>
  print_md()

d_peng <- penguins |> tidyr::drop_na(body_mass_g)
m_lm <- lm(body_mass_g ~ species, data = d_peng)

ss_total     <- sum((d_peng$body_mass_g - mean(d_peng$body_mass_g))^2)  # Fehler Nullmodell
ss_residuen  <- sum(residuals(m_lm)^2)                                  # Fehler Modell

r2_hand <- 1 - ss_residuen / ss_total
r2_hand

set.seed(42)
d_vis <- d_peng |>
  group_by(species) |>
  slice_sample(n = 20) |>
  ungroup() |>
  mutate(
    x = as.numeric(species) + runif(n(), -0.25, 0.25),
    mw_gesamt = mean(body_mass_g)
  ) |>
  group_by(species) |>
  mutate(mw_gruppe = mean(body_mass_g)) |>
  ungroup()

d_mw <- d_vis |> distinct(species, mw_gruppe) |> mutate(x = as.numeric(species))

p_basis <- ggplot(d_vis, aes(x = x)) +
  scale_x_continuous(breaks = 1:3, labels = levels(d_vis$species)) +
  labs(x = NULL, y = "Körpergewicht (g)")

p_null <- p_basis +
  geom_segment(aes(xend = x, y = body_mass_g, yend = mw_gesamt), color = errorcol) +
  geom_point(aes(y = body_mass_g)) +
  geom_segment(aes(x = 0.6, xend = 3.4, y = mw_gesamt[1], yend = mw_gesamt[1]),
               color = modelcol, linewidth = 1) +
  ggtitle("Nullmodell: Gesamtmittelwert")

p_mod <- p_basis +
  geom_segment(aes(xend = x, y = body_mass_g, yend = mw_gruppe), color = errorcol) +
  geom_point(aes(y = body_mass_g)) +
  geom_segment(data = d_mw, aes(x = x - 0.4, xend = x + 0.4, y = mw_gruppe, yend = mw_gruppe),
               color = modelcol, linewidth = 1) +
  ggtitle("Modell: Mittelwert je Art")

op <- options(tufte_streu = FALSE)  # hier kein Rug/Range-Frame: Striche sind die Information
p_null + p_mod
options(op)

m_penguins_species_r2 <-
  m_penguins_species |> 
  r2_posterior() |> 
  as_tibble()

hdi(m_penguins_species_r2) |>  # Intervallgrenzen der Post-Verteilung von R2
  plot()  # visualisieren

r2(m_penguins_species)

library(exams2forms)

quiz_schaetzen_testen_files <- list(
  "exr/pruefen-vs-schaetzen-unterschied-schoice/pruefen-vs-schaetzen-unterschied-schoice.Rmd",
  "exr/popper-falsifikation-schoice/popper-falsifikation-schoice.Rmd",
  "exr/rope-entscheidungsregel-schoice/rope-entscheidungsregel-schoice.Rmd",
  "exr/rope-default-grenze-rechnung-schoice/rope-default-grenze-rechnung-schoice.Rmd",
  "exr/rope-chinstrap-gentoo-interpretation-schoice/rope-chinstrap-gentoo-interpretation-schoice.Rmd",
  "exr/robo-professor-rope-schoice/robo-professor-rope-schoice.Rmd",
  "exr/bayes-r2-vs-frequentistisch-schoice/bayes-r2-vs-frequentistisch-schoice.Rmd",
  "exr/vorteil-parameterschaetzung-schoice/vorteil-parameterschaetzung-schoice.Rmd",
  "exr/pd-anteil-post-stichproben-schoice/pd-anteil-post-stichproben-schoice.Rmd",
  "exr/nullhypothesen-kritik-schoice/nullhypothesen-kritik-schoice.Rmd"
)

exams2forms(quiz_schaetzen_testen_files, n = 1)
