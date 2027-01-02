library(rstanarm)   # Bayes-Modelle
library(tidyverse)  # Datenjudo
library(easystats)  # Statistik-Komfort
library(palmerpenguins)  # Datensatz "penguins"

#library(icons)
library(gt)
library(ggridges)
library(plotly)
library(patchwork)
library(plotly)
library(dagitty)

data("kidiq", package = "rstanarm")

mein_modell <- "dag{
mom_hs -> kid_score
u -> kid_score
}"

par(cex = 1.5)
plot(graphLayout(mein_modell))

m_kid_hs <- stan_glm(
  kid_score ~ mom_hs, 
  data = kidiq)

prior_summary(m_kid_hs)

parameters(m_kid_hs) |>
  select(1,2,4,5) |>
  print_md()

# kidiq |>
#   group_by(mom_hs) |>
#   summarise(kid_score_avg =
#               mean(kid_score))

kidiq |> 
  group_by(mom_hs) |> 
  summarise(kid_score_avg = 
              mean(kid_score)) |> 
  display()

# estimate_relation(m_kid_hs) |> plot()

m_kid_hs_g1_mean <- as.numeric(coef(m_kid_hs)[1]) |> round(0)
m_kid_hs_g2_mean <- as.numeric(coef(m_kid_hs)[1] + coef(m_kid_hs)[2]) |> round(0)

farben_mk <- c("0" = blue, "1" = orange)
formen_mk <- c("0" = 16, "1" = 17)  # Kreis, Dreieck
mittel_mk <- data.frame(mom_hs = c(0, 1),
                        kid_score = as.numeric(tapply(kidiq$kid_score, kidiq$mom_hs, mean)),
                        fuell = unname(farben_mk),
                        form = c(21, 24))  # gefüllte Formen mit Rand

ggplot(kidiq) +
  aes(x = mom_hs, y = kid_score) +
  geom_violin(aes(group = mom_hs), width = 0.6, color = NA, alpha = .35) +
  geom_jitter(aes(color = factor(mom_hs), shape = factor(mom_hs)),
              width = 0.1, size = 1.5, alpha = .5) +
  geom_abline(slope = coef(m_kid_hs)[2],
              intercept = coef(m_kid_hs)[1],
              color = dunkelgrau, linewidth = trend_linienbreite) +
  scale_x_continuous(breaks = c(0, 1)) +
  geom_point(data = mittel_mk, aes(fill = I(fuell), shape = I(form)),
             color = fast_schwarz, size = 7, stroke = 1) +  # Mittelwerte mit dunklem Rand
  referenzlinie(yintercept = tapply(kidiq$kid_score, kidiq$mom_hs, mean)) +
  scale_y_continuous(breaks = c(m_kid_hs_g1_mean, m_kid_hs_g2_mean)) +
  scale_color_manual(values = farben_mk, guide = "none") +
  scale_shape_manual(values = formen_mk, guide = "none") +
  labs(x = "Schulabschluss der Mutter (mom_hs)",
       # Schlüssel (Symbol + Farbe je Gruppe) im y-Titel, s. _common.R
       y = paste0("IQ des Kindes (kid_score);<br>Mutter ",
                  gruppen_schluessel(c("ohne", "mit"), farben_mk, formen_mk),
                  " Schulabschluss"))


# rope(m_kid_hs, range = c(-5, 5))

rope(m_kid_hs, range = c(-5, 5)) |> plot() +
  scale_fill_intervall() +
  labs(title = NULL, x = "Mögliche Parameterwerte", y = NULL)
parameters(m_kid_hs) |> 
  plot() +
  geom_rect(aes(xmin = 0-2, xmax = 0+2, ymin = -Inf, ymax = Inf),
              fill = blue, alpha = 0.2, color = NA) +
  labs(x = "Koeffizient", y = NULL)

m_kid_hs_post <-
  m_kid_hs |> 
  as_tibble() 

names(m_kid_hs_post) <- c("Achsenabschnitt", "momhs", "sigma")  # schönere Namen

m_kid_hs_post |> 
 # rename(momhs = mom_hs) |> 
  slice_sample(n=5) |> 
  gt() |> 
  fmt_number(1:3, decimals = 1)

pi_mom_hs <-
  m_kid_hs_post |>
  reframe(pi_95 = quantile(momhs, c(.025, .975)))

pi_mom_hs

mein_modell <- "dag{
mom_hs -> kid_score
u -> kid_score
mom_iq -> kid_score
}"

par(cex = 1.5)
plot(graphLayout(mein_modell))

describe_distribution(kidiq)

describe_distribution(kidiq) |> 
  as.data.frame() |>
  select(-Skewness, -Kurtosis, -n_Missing) |> 
  knitr::kable() 

m_kid_iq <-
  stan_glm(kid_score ~ mom_iq, data = kidiq)

m_kid_iq |> 
  parameters()

m_kid_iq |>
  parameters() |>
  select(1,2,4,5) |>
  print_md()

kidiq |> 
  ggplot(aes(x = mom_iq, y = kid_score)) +
  geom_point() +
  geom_abline(slope = coef(m_kid_iq)[2],
              intercept = coef(m_kid_iq)[1],
              color = beta1col, linewidth = trend_linienbreite) +
  labs(x = "IQ der Mutter (mom_iq)", y = "IQ des Kindes (kid_score)")

plot(estimate_relation(m_kid_iq)) +
  geom_point(data = kidiq, aes(x = mom_iq, y = kid_score)) +
  labs(x = "IQ der Mutter (mom_iq)", y = "IQ des Kindes (kid_score)")

m_kid_iq_hs <- 
  stan_glm(
    kid_score ~ mom_iq + mom_hs, 
    refresh = 0,
    data = kidiq)

parameters(m_kid_iq_hs) |>
  select(1,2,4,5) |>
  print_md()

coef(m_kid_iq_hs)

coef(m_kid_iq_hs)[3]

kidiq2 <-
  kidiq |> 
  mutate(mom_hs = as.factor(mom_hs))

m_kid_iq_hs_f <- 
  stan_glm(
    kid_score ~ mom_iq + mom_hs, 
    refresh = 0,
    data = kidiq2)

pred <- estimate_relation(m_kid_iq_hs_f)

# Gruppen per Farbe UND Symbol; Blau/Orange statt Orange/Hellblau, da
# Letztere im Graustufendruck fast identisch hell sind.
# Legende entfällt: Labels direkt an den Geraden, Schlüssel im y-Titel.
farben_hs <- c("0" = blue, "1" = orange)
formen_hs <- c("0" = 16, "1" = 17)  # Kreis, Dreieck
namen_hs  <- c("0" = "ohne", "1" = "mit")

labels_hs <-
  as.data.frame(pred) |>
  group_by(mom_hs) |>
  filter(mom_iq == max(mom_iq)) |>
  ungroup() |>
  mutate(label = paste(namen_hs[as.character(mom_hs)], "Abschluss"),
         textfarbe = textfarbe(farben_hs[as.character(mom_hs)]))

ggplot(as.data.frame(pred), aes(x = mom_iq)) +
  geom_ribbon(aes(ymin = CI_low, ymax = CI_high, fill = mom_hs), alpha = .2) +
  geom_point(data = kidiq2,
             aes(y = kid_score, color = mom_hs, shape = mom_hs),
             alpha = .4, size = 1.3) +  # gegen Overplotting
  geom_line(aes(y = Predicted, color = mom_hs), linewidth = trend_linienbreite) +
  geom_label(data = labels_hs,  # weißer Grund: lesbar über den Punkten
             aes(y = Predicted, label = label, color = I(textfarbe)),
             hjust = 0, nudge_x = 1.5, fontface = "bold", size = 3.8) +
  scale_color_manual(values = farben_hs, guide = "none") +
  scale_fill_manual(values = farben_hs, guide = "none") +
  scale_shape_manual(values = formen_hs, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.02, 0.35))) +
  labs(x = "IQ der Mutter (mom_iq)",
       # Schlüssel (Symbol + Farbe je Gruppe) im y-Titel, s. _common.R
       y = paste0("IQ des Kindes (kid_score);<br>Mutter ",
                  gruppen_schluessel(namen_hs, farben_hs, formen_hs),
                  " Schulabschluss (mom_hs)"))

mein_modell <- "dag{
u -> kid_score
mom_iq -> kid_score
mom_hs -> kid_score
}"

par(cex = 1.5)
plot(graphLayout(mein_modell))

# Moderationsskizze: Pfeil von mom_hs auf den Pfeil mom_iq -> kid_score
knoten <- tibble::tibble(
  x = c(0, 2, 1),
  y = c(0, 0, 1),
  label = c("mom_iq", "kid_score", "mom_hs")
)
ggplot(knoten, aes(x, y)) +
  annotate("segment", x = 0.35, xend = 1.6, y = 0, yend = 0,
           arrow = arrow(length = unit(0.1, "inches"), type = "closed"),
           colour = dunkelgrau) +
  annotate("segment", x = 1, xend = 1, y = 0.85, yend = 0.04,
           arrow = arrow(length = unit(0.1, "inches"), type = "closed"),
           colour = dunkelgrau) +
  geom_text(aes(label = label), size = 5, colour = dunkelgrau) +
  scale_x_continuous(limits = c(-0.4, 2.45)) +
  scale_y_continuous(limits = c(-0.25, 1.15)) +
  theme_leer()

m_kid_iq_x_hs <- 
  stan_glm(kid_score ~ mom_iq + mom_hs + mom_hs:mom_iq, 
           data = kidiq, 
           refresh = 0)

model_parameters(m_kid_iq_x_hs) |>
  select(1,2,4,5) |>
  print_md()

# Streudiagramm mit je einer Regressionsgeraden pro Schulabschluss-Gruppe:
# Gruppen per Farbe und Symbol, Label am Geradenende, Schlüssel im y-Titel.
# Die Geraden kommen aus model.matrix() %*% coef(), damit die Koeffizienten
# per Name statt per Position zugeordnet werden (die Reihenfolge der
# Koeffizienten hängt von der Formel ab).
plot_hs_geraden <- function(modell, daten, xvar, xbereich, xlab) {
  daten <- mutate(daten, mom_hs = factor(mom_hs))
  linien <-
    expand_grid(mom_hs = c(0, 1), x = xbereich) |>
    rename("{xvar}" := x)
  linien$kid_score <-
    drop(model.matrix(delete.response(terms(modell)), linien) %*% coef(modell))
  linien <- mutate(linien, mom_hs = factor(mom_hs))
  enden <-
    linien |>
    filter(.data[[xvar]] == max(.data[[xvar]])) |>
    mutate(label = paste(namen_hs[as.character(mom_hs)], "Abschluss"),
           textfarbe = textfarbe(farben_hs[as.character(mom_hs)]))

  ggplot(daten, aes(x = .data[[xvar]], y = kid_score)) +
    geom_point(aes(color = mom_hs, shape = mom_hs), alpha = .5, size = 1.5) +
    geom_line(data = linien, aes(color = mom_hs), linewidth = trend_linienbreite) +
    geom_label(data = enden,
               aes(label = label, color = I(textfarbe)),
               hjust = 0, nudge_x = diff(xbereich) * .015,
               fontface = "bold", size = 3.8) +
    scale_color_manual(values = farben_hs, guide = "none") +
    scale_shape_manual(values = formen_hs, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0.02, 0.25))) +
    labs(x = xlab,
         y = paste0("IQ des Kindes (kid_score);<br>Mutter ",
                    gruppen_schluessel(namen_hs, farben_hs, formen_hs),
                    " Schulabschluss (mom_hs)"))
}

plot_hs_geraden(m_kid_iq_x_hs, kidiq, "mom_iq", c(0, 140),
                xlab = "IQ der Mutter (mom_iq)")

kidiq <-
  kidiq |> 
  mutate(mom_iq_c = mom_iq - mean(mom_iq))

m_kid_hs_x_iqc <- stan_glm(kid_score ~ mom_hs + mom_iq_c + mom_hs:mom_iq_c, 
                  data = kidiq, 
                  refresh = 0)

coef(m_kid_hs_x_iqc)  # nur die Punktschätzer für die Koeffizienten ausgeben

parameters(m_kid_hs_x_iqc) |>
  select(1,2,4,5) |>
  print_md()

plot_hs_geraden(m_kid_hs_x_iqc, kidiq, "mom_iq_c", range(kidiq$mom_iq_c),
                xlab = "Zentrierter IQ der Mutter (mom_iq_c)") +
  referenzlinie(xintercept = 0)

new <- tibble(mom_hs = 0, mom_iq = mean(kidiq$mom_iq))
pred_new <- predict(m_kid_iq_x_hs, newdata = new)
mean(pred_new)

new <- tibble(mom_hs = 0, mom_iq_c = 0)
pred_new <- predict(m_kid_hs_x_iqc, newdata = new)
mean(pred_new)

parameters(m_kid_hs_x_iqc) |>
  select(1,2,4,5) |>
  print_md()

parameters(m_kid_hs_x_iqc, ci_method = "hdi") |>
  select(1,2,4,5) |>
  print_md()

mein_modell <- "dag{
g -> y
u -> y
}"

par(cex = 1.5)
plot(graphLayout(mein_modell))

penguins |> 
  select(body_mass_g, species) |> 
  group_by(species) |> 
  describe_distribution(range = FALSE, iqr = FALSE)

# Artnamen in den Farben der Violinen aus @fig-penguines1 (lesbare Textvariante)
species_linie <- c(Adelie = blue, Chinstrap = rotviolett, Gentoo = orange)
species_farben <- setNames(textfarbe(species_linie), names(species_linie))
faerbe_species <- function(x) {
  farbe <- species_farben[as.character(x)]
  if (knitr::is_latex_output()) {
    paste0("\\textcolor[HTML]{", sub("#", "", farbe), "}{\\textbf{", x, "}}")
  } else {
    paste0('<span style="color:', farbe, '; font-weight:bold;">', x, "</span>")
  }
}

penguins |>
  select(body_mass_g, species) |>
  group_by(species) |>
  describe_distribution() |>
  as.data.frame() |>
  select(-Skewness, -Kurtosis, -n_Missing, -Variable) |>
  mutate(species = faerbe_species(species)) |>
  knitr::kable()

# Raincloud: halbe Dichte ("Wolke"), Box, Einzelwerte ("Regen")
ggplot(penguins, aes(x = species, y = body_mass_g, fill = species)) +
  ggdist::stat_halfeye(adjust = 0.8, width = 0.6, justification = -0.2,
                         .width = 0, point_colour = NA) +  # Wolke
  geom_boxplot(width = 0.12, outlier.shape = NA, alpha = 0.6) +
  ggdist::stat_dots(aes(colour = species), side = "left", justification = 1.15,
                    width = 0.5, binwidth = 60, overflow = "keep", show.legend = FALSE) +  # Regen
  scale_fill_manual(values = species_linie) +  # wie in @tbl-penguins
  scale_colour_manual(values = species_linie) +
  labs(x = "Pinguinart (species)",
       y = "Körpergewicht [g] (body_mass_g)") +
  theme(legend.position = "none")  # Legende überflüssig: Arten stehen auf der x-Achse

options(mc.cores = parallel::detectCores())  # Turbo einschalten

m_mass_species <- stan_glm(body_mass_g ~ species, 
                  data = penguins, 
refresh = 0,  # unterdrückt Ausgabe der Posteriori-Stichproben
                  )

m_mass_species |> parameters() 

m_mass_species |>
  parameters() |>
  select(1,2,4,5) |>
  print_md()

plot(bayestestR::hdi(m_mass_species)) +
  scale_fill_intervall()

prior_summary(m_mass_species)

m_mass_species_prior <- stan_glm(
  body_mass_g ~ species, 
  data = penguins, 
  refresh = 0,
  prior = normal(location = c(0, 0),  # betas, Mittelwert
                 scale = c(500, 500)),  # betas, Streuung
  prior_intercept = normal(3000, 500),  # Achsenabschnitt bei zentrierten UV, Mittelwert und Streuung
  prior_aux = exponential(0.001)
)
coef(m_mass_species_prior)

m_mass_species_zprior <- stan_glm(
  body_mass_g ~ species, 
  data = penguins, 
  refresh = 0,
  prior = normal(location = c(0, 0),  # betas, Mittelwert
                 scale = c(2.5, 2.5),  # betas, Streuung
                 autoscale = TRUE),  # in z-Einheiten
  prior_intercept = normal(3000, 2.5,   # Achsenabschnitt bei zentrierten UV, Mittelwert und Streuung
                           autoscale = TRUE), 
  prior_aux = exponential(1, autoscale = TRUE)
)
coef(m_mass_species_zprior)

sigma(m_mass_species_prior)

# kidiq |>
#   correlation(bayesian = TRUE)

kidiq |> 
  correlation(bayesian = TRUE) |> 
  select(1,2,3,5,6) |> 
  display()

# kidiq |>
#   correlation(bayesian = TRUE) |>
#   summary()

kidiq |>
  correlation(bayesian = TRUE) |>
  summary() |> 
  display()

kidiq |>
  correlation(bayesian = TRUE) |>
  summary() |>
  plot()

m_kid_iq <- stan_glm(kid_score ~ mom_iq, data = kidiq, refresh = 0)
m_kid_age <- stan_glm(kid_score ~ mom_age, data = kidiq, refresh = 0)

parameters(m_kid_iq) |> 
  select(1,2,4,5) |> 
  print_md()

parameters(m_kid_age) |> 
  select(1,2,4,5) |> 
  print_md()

p1 <- 
  kidiq |> 
  ggplot(aes(x = mom_iq, y = kid_score)) +
  geom_point() +
  geom_abline(intercept = coef(m_kid_iq)[1],
              slope = coef(m_kid_iq)[2],
              color = beta1col, linewidth = trend_linienbreite) +
  labs(title = "m_kid_iq",
       x = "IQ der Mutter (mom_iq)", y = "IQ des Kindes (kid_score)")

p2 <-
kidiq |> 
  ggplot(aes(x = mom_age, y = kid_score)) +
  geom_point() +
  geom_abline(intercept = coef(m_kid_age)[1],
              slope = coef(m_kid_age)[2],
              color = beta1col, linewidth = trend_linienbreite) +
  labs(title = "m_kid_age",
       x = "Alter der Mutter\n[Jahre] (mom_age)", y = "IQ des Kindes (kid_score)")

plots(p1, p2)

m_kid_iq_age <- stan_glm(kid_score ~ mom_iq + mom_age, 
                  data = kidiq, 
                  refresh = 0)
parameters(m_kid_iq_age)

parameters(m_kid_iq_age) |> 
  select(1,2,4,5) |> 
  print_md()

lm1_coef <- coef(m_kid_iq_age)
x1_seq <- seq(min(kidiq$mom_iq), max(kidiq$mom_iq), length.out = 25)
x2_seq <- seq(min(kidiq$mom_age), max(kidiq$mom_age), length.out = 25)

z <- t(outer(x1_seq, x2_seq, 
              function(x,y) lm1_coef[1]+lm1_coef[2]*x+lm1_coef[3]*y))

if (knitr:::is_html_output()) {
plot_ly(width = 800, height = 500,
  x=~x1_seq, y=~x2_seq, z=~z,type="surface") |>
  add_trace(data=kidiq, 
            x=~mom_iq, y=~mom_age, z=~kid_score, 
            mode="markers", 
            type="scatter3d",
            marker = list(color = green, 
                          opacity=0.7, 
                          size = 1,
                          symbol=105)) |> 
  layout(scene = list(
    aspectmode = "manual", 
    aspectratio = list(x=1, y=1, z=1),
    xaxis = list(title = "mom_iq"),
    yaxis = list(title = "mom_age"),
    zaxis = list(title = "kid_score")))
}

if (knitr:::is_latex_output()) {
  knitr::include_graphics("img/m109-plotly.jpg")
}

kidiq <-
  kidiq |>
  mutate(pred_m_kid_iq_age = predict(m_kid_iq_age))

grid1 <- expand_grid(mom_iq = x1_seq, mom_age =  x2_seq) |> 
  mutate(pred_m_kid_iq_age = predict(m_kid_iq_age, newdata = data.frame(mom_iq,
                                                              mom_age)))

ggplot(aes(x = mom_iq, y = mom_age), data = grid1) +
  geom_raster(aes(fill = pred_m_kid_iq_age)) +
 # geom_point(aes(color = kid_score_pred)) +
  # Ausnahme: blaue statt graue Sequenzskala, damit die grauen Datenpunkte
  # auch auf den dunklen Kacheln sichtbar bleiben
  scale_fill_distiller(palette = "Blues", direction = 1) +
  geom_point(data = kidiq) +
  labs(x = "IQ der Mutter (mom_iq)",
       y = "Alter der Mutter [Jahre] (mom_age)",
       fill = "Vorhergesagter IQ des Kindes (pred_m_kid_iq_age)")

ggplot(data.frame(x=NA, y=NA)) +
  theme(panel.background = element_rect(fill = himmelblau, colour = NA))

kidiq2 <- 
  kidiq |> 
  mutate(mom_iq_z = ((mom_iq - mean(mom_iq)) / sd(mom_iq)))  |>  # z-Transformation
  select(mom_iq, mom_iq_z) 

kidiq2 |> 
  head()

kidiq_z <- 
  standardize(kidiq, append = TRUE)  # z-transformiert alle numerischen Werte

standardize(kidiq, append = TRUE) |> 
  select(1,2,3,4) |> 
  head() |> 
  display()

# kidiq |>
#   standardize(select = c("mom_iq", "mom_age", "kid_score"))

# kidiq |>
#   mutate(mom_iq_z2 = scale(mom_iq),
#          mom_age_z2 = scale(mom_age),
#          kid_score_z2 = scale(kid_score))

kidiq |> 
  mutate(mom_iq_z2 = scale(mom_iq),
         mom_age_z2 = scale(mom_age),
         kid_score_z2 = scale(kid_score)) |> 
  select(mom_iq, mom_iq_z2) |> 
  head()

m_kid_iqz_agez <- stan_glm(kid_score ~ mom_iq_z + mom_age_z, 
                   data = kidiq_z, 
                   refresh = 0)
parameters(m_kid_iqz_agez)

parameters(m_kid_iqz_agez) |> 
  select(1,2,4,5) |> 
  print_md()

m_kidz_iqz_agez <- stan_glm(kid_score_z ~ mom_iq_z + mom_age_z, 
                   data = kidiq_z, 
                   refresh = 0)
coef(m_kidz_iqz_agez)

# parameters(m_kidz_iqz_agez)

parameters(m_kidz_iqz_agez) |>
  select(1,2,4,5) |>
  print_md()

plot(eti(m_kidz_iqz_agez)) +
  scale_fill_intervall()

r2(m_kidz_iqz_agez)

interpret_r2(0.2)  # aus `easystats`

prior_summary(m_kidz_iqz_agez)  # aus rstanarm

kidiq <-
  kidiq |>
  mutate(mom_iq_c = mom_iq - mean(mom_iq))

m_hs_iqc <-
  stan_glm(
    mom_hs ~ mom_iq_c,
    family = binomial(),  # logistische Regression
    prior = normal(0, 0.1),
    prior_intercept = normal(0, 1.5),
    seed = 42,
    refresh = 0,
    data = kidiq)

parameters(m_hs_iqc)

parameters(m_hs_iqc) |>
  select(1, 2, 4, 5) |>
  print_md()

m_hs_iqc_b <- coef(m_hs_iqc)
m_hs_iqc_or <- exp(10 * quantile(as_tibble(m_hs_iqc)$mom_iq_c, c(.5, .025, .975)))
m_hs_iqc_p <- apply(
  posterior_epred(m_hs_iqc, newdata = tibble(mom_iq_c = c(80, 100, 120) - mean(kidiq$mom_iq))),
  2, median)

d_m_hs_iqc <-
  tibble(mom_iq = seq(min(kidiq$mom_iq), max(kidiq$mom_iq), length.out = 200)) |>
  mutate(mom_iq_c = mom_iq - mean(kidiq$mom_iq))
p_m_hs_iqc <- posterior_epred(m_hs_iqc, newdata = d_m_hs_iqc)
d_m_hs_iqc |>
  mutate(p = apply(p_m_hs_iqc, 2, median),
         lo = apply(p_m_hs_iqc, 2, quantile, probs = .025),
         hi = apply(p_m_hs_iqc, 2, quantile, probs = .975)) |>
  ggplot(aes(x = mom_iq)) +
  geom_jitter(data = kidiq, aes(y = mom_hs), height = .03, width = 0, alpha = .25) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = trendfarbe, alpha = .2) +
  geom_line(aes(y = p), color = trendfarbe, linewidth = trend_linienbreite) +
  scale_y_continuous(breaks = seq(0, 1, by = .25)) +
  labs(x = "IQ der Mutter (mom_iq)", y = "Pr(Schulabschluss)") +
  tufte_aus()

# pak::pak("sebastiansauer/prada")  # `pak` können Sie mit `install.packages("pak")` installieren
# library(prada)

library(prada)

is_in_tolerance(asis = 77.56,  # Ihr Wert
                tobe = 77,   # Referenzwert
                tol_rel = .05,   # relative Toleranz
                tol_abs = .10 * sd(kidiq$kid_score)  # absolute Toleranz
                )

m_kidz_iqz <- 
  stan_glm(kid_score_z ~ mom_iq_z , data = kidiq_z, refresh = 0)
coef(m_kidz_iqz)

kidiq_z |> 
  select(kid_score, mom_iq, kid_score_z, mom_iq_z) |> 
  correlation() |> 
  display()

kidiq <-
  kidiq |> 
  mutate(m_kidz_iqz_pred = predict(m_kidz_iqz),  # vorhergesagten Werte
         m_kidz_iqz_resid = resid(m_kidz_iqz))  # Residuen

kidiq |> 
  ggplot(aes(x = m_kidz_iqz_pred, y = m_kidz_iqz_resid)) +
  geom_hline(color = "white", yintercept = 0, linewidth = 2) +
  referenzlinie(yintercept = c(-1, 1)) +
  geom_point() +
  geom_smooth() +
  labs(x = "Vorhergesagte Werte (m_kidz_iqz_pred)", y = "Residuen (m_kidz_iqz_resid)")

pp_check(m_kidz_iqz)


kidiq3 <- 
  kidiq |> 
  standardize(append = TRUE) |> 
  sample_n(size = 300)


m_agez_iqz <- stan_glm(mom_age_z ~ mom_iq_z, data = kidiq3, refresh = 0, chains = 1)
m_iqz_agez <- stan_glm(mom_iq_z ~ mom_age_z, data = kidiq3, refresh = 0, chains = 1)

kidiq3 <-
  kidiq3 |> 
  mutate(mom_age_resid = resid(m_agez_iqz)) |> 
  mutate(mom_iq_resid = resid(m_iqz_agez))


m_kidz_ageres <- stan_glm(kid_score_z ~ mom_age_resid, data = kidiq3, refresh = 0, chains = 1)
m_kidz_iqres <- stan_glm(kid_score_z ~ mom_iq_resid, data = kidiq3, refresh = 0, chains = 1)


kidiq3 <-
  kidiq3 |> 
  mutate(m_kidz_ageres_resid = resid(m_kidz_ageres)) |> 
  mutate(m_kidz_iqres_resid = resid(m_kidz_iqres))

m_agez_iqz_plot <-
  kidiq3 |> 
  ggplot() +
  aes(x = mom_iq_z, y = mom_age_z) +
  geom_point() +
  geom_abline(slope = coef(m_agez_iqz)[2],
              intercept = coef(m_agez_iqz)[1],
              color = beta1col, linewidth = trend_linienbreite) +
  geom_segment(aes(y = predict(m_agez_iqz),
                   x = mom_iq_z,
                   xend = mom_iq_z,
                   yend = mom_age_z),
               color = orange,
               alpha = .3) +
  scale_x_continuous(limits = c(-3, 3)) +
  scale_y_continuous(limits = c(-2, 2)) +
  labs(x = "IQ Mutter (mom_iq_z)", y = "Alter Mutter (mom_age_z)")


m_iqz_agez_plot <-
  kidiq3 |> 
  ggplot() +
  aes(y = mom_iq_z, x = mom_age_z) +
  geom_point() +
  geom_abline(slope = coef(m_iqz_agez)[2],
              intercept = coef(m_iqz_agez)[1],
              color = beta1col, linewidth = trend_linienbreite) +
  geom_segment(aes(y = predict(m_iqz_agez),
                   x = mom_age_z,
                   xend = mom_age_z,
                   yend = mom_iq_z),
               color = orange,
               alpha = .3)  +
  scale_x_continuous(limits = c(-3, 3)) +
  scale_y_continuous(limits = c(-2, 2)) +
  labs(x = "Alter Mutter (mom_age_z)", y = "IQ Mutter (mom_iq_z)")


m_kidz_ageres_plot <-
  kidiq3 |>
  ggplot() +
  aes(x = mom_age_resid, y = kid_score_z) +
  geom_point() +
  geom_abline(slope = coef(m_kidz_ageres)[2],
              intercept = coef(m_kidz_ageres)[1],
              color = beta1col, linewidth = trend_linienbreite)   +
  scale_x_continuous(limits = c(-3, 3)) +
  scale_y_continuous(limits = c(-2, 2)) +
  labs(x = "Residuen Alter Mutter", y = "IQ Kind (kid_score_z)")



m_kidz_iqres_plot <-
  kidiq3 |> 
  ggplot() +
  aes(x = mom_iq_resid, y = kid_score_z) +
  geom_point() +
  geom_abline(slope = coef(m_kidz_iqres)[2],
              intercept = coef(m_kidz_iqres)[1],
              color = beta1col, linewidth = trend_linienbreite)  +
  scale_x_continuous(limits = c(-3, 3)) +
  scale_y_continuous(limits = c(-2, 2)) +
  labs(x = "Residuen IQ Mutter", y = "IQ Kind (kid_score_z)")


plots(m_agez_iqz_plot, m_iqz_agez_plot, m_kidz_ageres_plot, m_kidz_iqres_plot, 
      n_rows = 2, tags = "A",
      caption = "Alle Variablen sind z-standardisiert. Die vertikalen Balken zeigen die Residuen.",
      guides = "collect")

mtcars2 <-
  mtcars |> 
  standardize()

m13a <- stan_glm(disp ~ wt, data = mtcars2, refresh = 0, chains = 1)
m13b <- stan_glm(wt ~ disp, data = mtcars2, refresh = 0, chains = 1)

mtcars2 <-
  mtcars |> 
  mutate(m13a_resid = resid(m13a)) |> 
  mutate(m13b_resid = resid(m13b))


m13c <- stan_glm(mpg ~ m13a_resid, data = mtcars2, refresh = 0, chains = 1)
m13d <- stan_glm(mpg ~ m13b_resid, data = mtcars2, refresh = 0, chains = 1)


mtcars2 <-
  mtcars2 |> 
  mutate(m13c_resid = resid(m13c)) |> 
  mutate(m13d_resid = resid(m13d))

m13a_plot <-
  mtcars2 |> 
  ggplot() +
  aes(x = wt, y = disp) +
  geom_point(alpha = .5) +
  geom_abline(slope = coef(m13a)[2],
              intercept = coef(m13a)[1],
              color = beta1col) +
  geom_segment(aes(y = predict(m13a),
                   x = wt,
                   xend = wt,
                   yend = disp),
               color = errorcol) +
  labs(x = "Fahrzeuggewicht [1000 lbs] (wt)", y = "Hubraum [cu.in.] (disp)")



m13b_plot <- 
mtcars2 |> 
  ggplot() +
  aes(y = wt, x = disp) +
  geom_point(alpha = .5) +
  geom_abline(slope = coef(m13b)[2],
              intercept = coef(m13b)[1],
              color = beta1col) +
  geom_segment(aes(y = predict(m13b),
                   x = disp,
                   xend = disp,
                   yend = wt),
               color = errorcol) +
  labs(x = "Hubraum [cu.in.] (disp)", y = "Fahrzeuggewicht [1000 lbs] (wt)")

m13c_plot <-
  mtcars2 |>
  ggplot() +
  aes(x = m13a_resid, y = mpg) +
  geom_point(alpha = .5) +
  geom_abline(slope = coef(m13c)[2],
              intercept = coef(m13c)[1],
              color = beta1col)  +
  scale_x_continuous(limits = c(-1,1)) +
  labs(x = "Residuen Gewicht (m13a_resid)", y = "Kraftstoffeffizienz [mpg] (mpg)")



m13d_plot <-
  mtcars2 |> 
  ggplot() +
  aes(x = m13b_resid, y = mpg) +
  geom_point(alpha = .5) +
  geom_abline(slope = coef(m13d)[2],
              intercept = coef(m13d)[1],
              color = beta1col)   +
  scale_x_continuous(limits = c(-1,1)) +
  labs(x = "Residuen Hubraum (m13b_resid)", y = "Kraftstoffeffizienz [mpg] (mpg)")


# plots(m13a_plot, m13b_plot, m13c_plot, m13d_plot, n_rows = 2, tags = "A",
#       guides = "collect")

stan_glm(mpg ~ hp + cyl, data = mtcars, refresh = 0) |> coef()

lm(mpg ~ hp + cyl, data = mtcars) |> coef()

penguins <- penguins |> 
  mutate(species = factor(species))

levels(penguins$species)

library(forcats)
penguins <- penguins |> 
  mutate(species = factor(species),
    species = fct_relevel(species, "Gentoo"))

levels(penguins$species)

m_mass_species_ref <- stan_glm(body_mass_g ~ species, data = penguins, refresh = 0)
bayestestR::hdi(m_mass_species_ref)

m_mass_species_ref <- stan_glm(body_mass_g ~ species, data = penguins, refresh = 0)
bayestestR::hdi(m_mass_species_ref) |> display()

if (knitr:::is_html_output()) {
  knitr::include_graphics("https://media.giphy.com/media/XIqCQx02E1U9W/giphy.gif")
}

library(exams2forms)

quiz_metrische_av_files <- list(
  "exr/regr-yb-interpretation-schoice/regr-yb-interpretation-schoice.Rmd",
  "exr/statistischer-vs-kausaler-effekt-schoice/statistischer-vs-kausaler-effekt-schoice.Rmd",
  "exr/multiple-regr-kontrolle-schoice/multiple-regr-kontrolle-schoice.Rmd",
  "exr/interaktion-konzept-schoice/interaktion-konzept-schoice.Rmd",
  "exr/zentrieren-mit-interaktion-schoice/zentrieren-mit-interaktion-schoice.Rmd",
  "exr/z-standardisierung-vergleich-schoice/z-standardisierung-vergleich-schoice.Rmd",
  "exr/vollstandardisiertes-modell-interpretation-schoice/vollstandardisiertes-modell-interpretation-schoice.Rmd",
  "exr/vorhersage-yb-berechnen-schoice/vorhersage-yb-berechnen-schoice.Rmd",
  "exr/vorhersage-interaktion-berechnen-schoice/vorhersage-interaktion-berechnen-schoice.Rmd",
  "exr/rope-konzept-schoice/rope-konzept-schoice.Rmd"
)

exams2forms(quiz_metrische_av_files, n = 1)
