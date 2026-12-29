library(tidyverse)
library(easystats)
library(rstanarm)  # Bayes-Golem
library(ggpubr)  # Datenvisualisierung
library(palmerpenguins)  # Pinguin-Daten

library("latex2exp")
library("patchwork")
library("gt")

adelie <- penguins |>   # <1>
  filter(species == "Adelie") |>   # <2>
  drop_na(flipper_length_mm, body_mass_g) |>   # <3>
  mutate(body_mass_kg = body_mass_g / 1000)  # <4>

adelie |> 
  select(bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_kg) |> 
  describe_distribution()

adelie |> 
  select(bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_kg) |> 
  describe_distribution() |> 
  as.data.frame() |>
  select(-Skewness, -Kurtosis, -n_Missing, -IQR) |>
  knitr::kable()

adelie |> 
  select(flipper_length_mm, body_mass_kg, bill_length_mm, sex) |> 
  summarise(across(everything(), ~ sum(is.na(.x)))) |> 
  pivot_longer(everything(), names_to = "Variable", values_to = "Fehlende Werte") |>
  mutate(Variable = recode(Variable, flipper_length_mm = "Flossenlänge", body_mass_kg = "Körpermasse",
                           bill_length_mm = "Schnabellänge", sex = "Geschlecht")) |>
  ggbarplot(x = "Variable", y = "Fehlende Werte")

# adelie |>
#   select(bill_length_mm, flipper_length_mm, body_mass_kg) |>
#   pivot_longer(everything(), names_to = "Variable", values_to = "Wert") |>
#   gghistogram(x = "Wert", facet.by = "Variable", scales = "free")

adelie |> 
  select(bill_length_mm, flipper_length_mm, body_mass_kg) |>
  pivot_longer(cols = everything(), names_to = "variable", values_to = "value") |>  # Pivot to long format
  ggplot(aes(x = value)) +
  geom_histogram(aes(y = after_stat(density))) +  # Histogram with density scaling
  geom_density(color = trendfarbe, linewidth = trend_linienbreite) +  # Dichte als Kernaussage (blau)
  facet_wrap(~ variable, scales = "free") + # Faceting by variable, free scales for each facet
  scale_y_continuous(breaks = NULL) +
  labs(y = "Wahrscheinlichkeitsdichte")

adelie |> 
  count(sex) |> 
  mutate(Anteil = n / sum(n))

adelie |> 
  count(sex) |> 
  ggbarplot(x = "sex", y = "n")

adelie |> 
  select(flipper_length_mm, body_mass_kg, bill_length_mm, bill_depth_mm) |> 
  correlation() |> 
  summary() |> 
  plot()

adelie |>
  ggplot(
       aes(x = body_mass_kg, y = flipper_length_mm)) +
  geom_point(alpha = .4) +
  geom_smooth(method = "lm") +
  labs(x = "Körpermasse [kg] (body_mass_kg)", y = "Flossenlänge [mm] (flipper_length_mm)")

# ggscatter(adelie,
#           x = "body_mass_kg", y = "flipper_length_mm",
#           xlab = "Körpermasse [kg] (body_mass_kg)", ylab = "Flossenlänge [mm] (flipper_length_mm)",
#           add = "reg.line")

ggscatter(adelie,
          x = "body_mass_kg", y = "flipper_length_mm",
          add = "reg.line",
          color = dunkelgrau,
          alpha = .7,
          add.params = list(color = blue, se = TRUE))  # color for the regression line


adelie |>
  ggplot(aes(x = body_mass_kg, y = flipper_length_mm)) +
  geom_point(alpha = .4) +
  geom_smooth(method = "lm") +
  labs(x = "Körpermasse [kg] (body_mass_kg)", y = "Flossenlänge [mm] (flipper_length_mm)")

# adelie_zentriert <-
#   adelie |>
#   mutate(body_mass_kg_c = body_mass_kg - mean(body_mass_kg))

adelie_zentriert <- 
  adelie |> 
  mutate(body_mass_kg_c = as.numeric(center(body_mass_kg)))

adelie_zentriert |> 
  mutate(id = 1:n()) |> 
  select(id, body_mass_kg, body_mass_kg_c, flipper_length_mm) |> 
  slice_head(n=3) |> 
  gt() |> 
  fmt_number(columns = c(body_mass_kg, body_mass_kg_c), decimals = 2) |> 
  fmt_number(columns = flipper_length_mm, decimals = 0)

adelie_zentriert |> 
  select(body_mass_kg, body_mass_kg_c) |> 
  ggplot() +
  geom_histogram(aes(x = body_mass_kg), bins = 20) +
  geom_histogram(aes(x = body_mass_kg_c), fill = dunkelgrau, bins = 20) +
  geom_segment(x = mean(adelie_zentriert$body_mass_kg),
               xend = 0, 
               y = 20, yend = 20, 
               arrow = arrow(length = unit(0.2, "cm"), type = "closed"),
               color = orange, linewidth = trend_linienbreite) +
  referenzlinie(xintercept = c(0, mean(adelie_zentriert$body_mass_kg)), colour = orange) +
  annotate("label", x = 0, y = 5, label = "Körpermasse zentriert") +
  annotate("label", x = mean(adelie_zentriert$body_mass_kg), y = 5, label = "Körpermasse")  +
  labs(caption = "Die vertikalen gepunkteten Linien zeigen die Mittelwerte der Verteilungen.")

m_adelie_masse_c <-
  stan_glm(
    flipper_length_mm ~ body_mass_kg_c,  # Regressionsformel
    prior = normal(0, 10),  # Regressionsgewicht (beta 1)
    prior_intercept = normal(200, 20),  # beta 0
    prior_aux = exponential(0.1),  # sigma
    refresh = 0,  # zeig mir keine Details
    data = adelie_zentriert)

parameters(m_adelie_masse_c)

parameters(m_adelie_masse_c) |>
  select(1,2,4,5) |>
  print_md()

m_adelie_starkes_beta1 <-
  stan_glm(
    flipper_length_mm ~ body_mass_kg_c,  # Regressionsformel
    prior = normal(5, 3),  # Regressionsgewicht (beta 1)
    prior_intercept = normal(200, 20),  # beta 0
    prior_aux = exponential(0.1),  # sigma
    refresh = 0,  # zeig mir keine Details
    data = adelie_zentriert)

# Posteriori-Vert. berechnen:
m_adelie_starkes_beta1 <-
  stan_glm(
    flipper_length_mm ~ body_mass_kg_c,  # Regressionsformel
    prior = normal(5, 3),  # Regressionsgewicht (beta 1)
    prior_intercept = normal(200, 20),  # mu
    prior_aux = exponential(0.1),  # sigma
    refresh = 0,  # zeig mir keine Details
    seed = 42,  # lege die Zufallszahlen fest für Reproduzierbarkeit
    data = adelie_zentriert)

# m_adelie_starkes_beta1_post <-
# m_adelie_starkes_beta1 |>
#   as_tibble() |>
#   head()

m_adelie_starkes_beta1_post <- 
m_adelie_starkes_beta1 |> 
  as_tibble()

m_adelie_starkes_beta1 |>  
  as_tibble() |> 
  mutate(id = row_number(), .before = 1) |>
  head(n=3) |> 
  gt() |> 
  fmt_number(columns = 2:4, decimals = 1)

parameters(m_adelie_starkes_beta1) |> 
  select(1,2,4,5, 6) |> 
  display()

plot(p_direction(m_adelie_starkes_beta1))

adelie_zentriert |>
  ggplot() +
  aes(x = body_mass_kg_c, y = flipper_length_mm) +
  geom_point() +
  geom_abline(
    slope = 6.6,  # Median beta 1
    intercept = 190,  # Median beta 0
    color = beta1col)

# m_adelie_starkes_beta1 |>
#   parameters()

m_adelie_starkes_beta1_post |>
  ggplot(aes(x = body_mass_kg_c)) +
  geom_density(fill = mittelgrau) +
  labs(x = expression("Steigungskoeffizient für Körpermasse [mm/kg] (" * beta[1] * ")"), y = "Wahrscheinlichkeitsdichte (d)")

# m_adelie_starkes_beta1_post |>
#   summarise(map_b1 = map_estimate(body_mass_kg_c))

m_adelie_starkes_beta1_post |>
  ggplot(aes(x = sigma)) +
  geom_density(fill = mittelgrau) +
  labs(x = expression("Streuung der Flossenlänge [mm] (" * sigma * ")"), y = "Wahrscheinlichkeitsdichte (d)")

m_adelie_starkes_beta1_hdi <- 
  m_adelie_starkes_beta1_post |> 
  select(body_mass_kg_c) |>  # analog für `select(sigma)`
  hdi()   # analog mit eti()

plot(m_adelie_starkes_beta1_hdi, data = m_adelie_starkes_beta1_post)

get_sigma(m_adelie_starkes_beta1)

adelie_zentriert |>
  ggplot(aes(x = body_mass_kg_c,
             y = flipper_length_mm)) +
  geom_point() +
  geom_abline(
    data = m_adelie_starkes_beta1_post |>
      slice_head(n = 10),
    aes(slope = body_mass_kg_c,
        intercept = `(Intercept)`),
    alpha = .3) +
  labs(x = "Körpermasse zentriert [kg] (body_mass_kg_c)", y = "Flossenlänge [mm] (flipper_length_mm)")

adelie_zentriert |>
  ggplot(aes(x = body_mass_kg_c,
             y = flipper_length_mm)) +
  geom_point() +
  geom_abline(
    data = m_adelie_starkes_beta1_post |>
      slice_head(n = 100),
     aes(slope = body_mass_kg_c,
        intercept = `(Intercept)`),
    alpha = .1) +
  labs(x = "Körpermasse zentriert [kg] (body_mass_kg_c)", y = "Flossenlänge [mm] (flipper_length_mm)")

adelie_zentriert |>
  ggplot(aes(x = body_mass_kg_c,
             y = flipper_length_mm)) +
  geom_point() +
  geom_abline(
    data = m_adelie_starkes_beta1_post |>
      slice_head(n = 1e3),
     aes(slope = body_mass_kg_c,
        intercept = `(Intercept)`),
    alpha = .01) +
  labs(x = "Körpermasse zentriert [kg] (body_mass_kg_c)", y = "Flossenlänge [mm] (flipper_length_mm)")

adelie_zentriert |>
  ggplot(aes(x = body_mass_kg_c, y = flipper_length_mm)) +
  geom_point() +
  geom_abline(
    data = m_adelie_starkes_beta1_post |> slice_head(n = 10),
    aes(slope = body_mass_kg_c, intercept = `(Intercept)`),
    alpha = .3) +
  labs(x = "Körpermasse zentriert [kg] (body_mass_kg_c)", y = "Flossenlänge [mm] (flipper_length_mm)")

adelie_zentriert |>
  ggplot(aes(x = body_mass_kg_c, y = flipper_length_mm)) +
  geom_point() +
  geom_abline(
    data = m_adelie_starkes_beta1_post |> slice_head(n = 100),
    aes(slope = body_mass_kg_c, intercept = `(Intercept)`),
    alpha = .1) +
  labs(x = "Körpermasse zentriert [kg] (body_mass_kg_c)", y = "Flossenlänge [mm] (flipper_length_mm)")

adelie_zentriert |>
  ggplot(aes(x = body_mass_kg_c, y = flipper_length_mm)) +
  geom_point() +
  geom_abline(
    data = m_adelie_starkes_beta1_post |> slice_head(n = 1e3),
    aes(slope = body_mass_kg_c, intercept = `(Intercept)`),
    alpha = .01) +
  labs(x = "Körpermasse zentriert [kg] (body_mass_kg_c)", y = "Flossenlänge [mm] (flipper_length_mm)")

estimate_expectation(m_adelie_starkes_beta1, by = "body_mass_kg_c") |>  # Regressionsgerade
  plot() +
  geom_point(data = adelie_zentriert, aes(x = body_mass_kg_c, y = flipper_length_mm)) # Punkte

m_adelie_starkes_beta1_post |> 
  summarise(
    q_50 = quantile(`(Intercept)`, prob = .5),
    q_90 = quantile(`(Intercept)`, prob = .9),
    q_05 = quantile(`(Intercept)`, prob = .95))

m_adelie_starkes_beta1 |> 
  eti(ci = .5)

m_adelie_starkes_beta1_post |> 
  count(gross = `(Intercept)` >= 190) |> 
  mutate(prop = n / sum(n))

wskt_gross <- 
  m_adelie_starkes_beta1_post |> 
  count(gross = `(Intercept)` >= 190) |> 
  mutate(prop = n / sum(n)) |> 
  pull(prop) |>
  nth(2) |>
  round(2)

m_adelie_starkes_beta1_post |> 
  count(klein = (`(Intercept)` <= 189.5)) |> 
  mutate(prop = n / sum(n))

wskt_klein <- 
  m_adelie_starkes_beta1_post |> 
  count(klein = `(Intercept)` <= 189.5) |> 
  mutate(prop = n / sum(n)) |> 
  pull(prop) |>
  nth(2) |>
  round(2)

# Eine Farbe pro Wert der Körpermasse, gemeinsam für Abb. A und B (Okabe-Ito, ohne Gelb)
masse_werte <- c(3.2, 3.7, 4.2, 4.7)  # kg; 3.7 kg ist (gerundet) die mittlere Körpermasse
farben_masse <- setNames(okabe_linie[1:4], as.character(masse_werte))

adelie <-
  adelie |> 
  mutate(body_mass_kg_c = body_mass_kg - mean(body_mass_kg))

m_adelie_masse_c <- 
  stan_glm(flipper_length_mm ~ body_mass_kg_c, 
           prior = normal(0, 10),
           prior_intercept = normal(200, 20),  # mu
           prior_aux = exponential(0.1),  # sigma
           refresh = FALSE,  # bitte nicht so viel Ausgabe drucken
           data = adelie)

m_adelie_masse_c_prior_pred <-
    stan_glm(flipper_length_mm ~ body_mass_kg_c, 
           prior_intercept = normal(200, 20),  # mu
           prior_aux = exponential(0.1),  # sigma
           refresh = FALSE, 
           prior_PD = TRUE,   # THIS LINE MAKES A PRIOR PRED
           data = adelie)

stan_glm(flipper_length_mm ~ body_mass_kg_c, 
           prior = normal(0, 10),
           prior_intercept = normal(0, 20),  # mu
           prior_aux = exponential(0.1),  # sigma
           refresh = FALSE,  # bitte nicht so viel Ausgabe drucken
           data = adelie)

m_adelie_masse_ca_prior_pred <-
    stan_glm(flipper_length_mm ~ body_mass_kg_c, 
           prior_intercept = normal(0, 20),  # mu
           prior_aux = exponential(0.1),  # sigma
           refresh = FALSE, 
           prior_PD = TRUE,   # THIS LINE MAKES A PRIOR PRED
           data = adelie)

# # print(m_adelie_masse_c)
# # summary(m_adelie_masse_c_prior_pred)
# # write_rds(m_adelie_masse_c, "objects/m_adelie_masse_c.rds")
# # write_rds(m_adelie_masse_ca, "objects/m_adelie_masse_ca.rds")

m_adelie_masse_c_post <- 
  m_adelie_masse_c |> 
  as_tibble()

m_adelie_masse_c_post <- 
m_adelie_masse_c_post |> 
  mutate(mu37 = `(Intercept)`,
         mu32 = mu37 - 0.5 * body_mass_kg_c,
         mu42 = mu37 + 0.5 * body_mass_kg_c,
         mu47 = mu37 + 1.0 * body_mass_kg_c)


m_adelie_masse_c_post_long <-
  m_adelie_masse_c_post |>
  select(mu32, mu37, mu42, mu47) |>
  pivot_longer(everything(),
               names_to = "Masse",
               values_to = "f") |> 
  mutate(Masse = recode(Masse, mu32 = "3.2", mu37 = "3.7", mu42 = "4.2", mu47 = "4.7"))

m_adelie_masse_c_post_long_summary <-
  m_adelie_masse_c_post_long |> 
  group_by(Masse) |> 
  summarise(
    m = mean(f),
    s = sd(f)) |> 
  mutate(
    ci_low = m - 2*s,
    ci_high = m + 2*s)

p_post_at <-
  m_adelie_masse_c_post_long |> 
  ggplot() +
  aes(x = f) +
  geom_density(aes(fill = Masse), color = NA, alpha = .8) +
  geom_segment(data = m_adelie_masse_c_post_long_summary,
               aes(x = ci_low, xend = ci_high, y = 0, yend = 0),
               color = dunkelgrau, linewidth = 1.2) +
  geom_text(data = m_adelie_masse_c_post_long_summary |> 
              mutate(farbe_text = okabe_text[1:4]),
            aes(x = m, y = Inf, label = paste(sub(".", ",", Masse, fixed = TRUE), "kg"), color = farbe_text),
            vjust = 1.2, fontface = "bold") +
  scale_fill_manual(values = farben_masse, guide = "none") +
  scale_color_identity() +
  scale_y_continuous(breaks = NULL, expand = expansion(mult = c(0.02, 0.15))) +
  labs(
       caption = "Graue Balken: Mittelwert ± 2 SD der Post-Verteilung",
       x = expression("Mittlere Flossenlänge [mm] (" * mu * ")"),
       y = "Wahrscheinlichkeitsdichte (d)") +
  tufte_aus()

# Panel A: Gerade und 95%-Band aus der Post-Verteilung von m_adelie_masse_c,
# dazu die Post-Verteilungen von mu bei 3.2, 3.7, 4.2, 4.7 kg -- dieselben wie in Panel B,
# nur horizontal überhöht (sonst wären sie unsichtbar schmal)
ueberhoehung_kg <- 0.25

mu_band <-
  tibble(body_mass_kg = seq(min(adelie$body_mass_kg), max(adelie$body_mass_kg),
                      length.out = 100)) |>
  mutate(mu = map(body_mass_kg, \(w) m_adelie_masse_c_post$`(Intercept)` +
                    m_adelie_masse_c_post$body_mass_kg_c * (w - mean(adelie$body_mass_kg))),
         m  = map_dbl(mu, mean),
         lo = map_dbl(mu, \(x) quantile(x, .025)),
         hi = map_dbl(mu, \(x) quantile(x, .975)))

dichte_tab <- function(h) {
  d <- density(h, n = 128)
  tibble(f = d$x, dichte = d$y)
}

dichten_A <-
  m_adelie_masse_c_post_long |>
  group_by(Masse) |>
  reframe(dichte_tab(f)) |>
  mutate(w = as.numeric(Masse),
         x = w + dichte / max(dichte) * ueberhoehung_kg)

mu_punkte <-
  m_adelie_masse_c_post_long_summary |>
  mutate(w = as.numeric(Masse))

plot_condition_with_cond_post <-
  adelie |>
  ggplot(aes(x = body_mass_kg, y = flipper_length_mm)) +
  geom_point(alpha = .4) +
  geom_ribbon(data = mu_band, aes(x = body_mass_kg, ymin = lo, ymax = hi),
              inherit.aes = FALSE, fill = trendfarbe, alpha = .2) +
  geom_line(data = mu_band, aes(x = body_mass_kg, y = m), inherit.aes = FALSE,
            color = trendfarbe, linewidth = trend_linienbreite) +
  geom_polygon(data = dichten_A, aes(x = x, y = f, fill = Masse, group = Masse),
               inherit.aes = FALSE, alpha = .35) +
  geom_path(data = dichten_A, aes(x = x, y = f, color = Masse, group = Masse),
            inherit.aes = FALSE) +
  geom_point(data = mu_punkte, aes(x = w, y = m, color = Masse),
             inherit.aes = FALSE, size = 3) +
  scale_color_manual(values = farben_masse, guide = "none") +
  scale_fill_manual(values = farben_masse, guide = "none") +
  labs(x = "Körpermasse [kg] (body_mass_kg)",
       y = "Flossenlänge [mm] (flipper_length_mm)",
       caption = "Blaues Band: 95 % der Post-Verteilung von μ; Breite der Verteilungen überhöht")

plots(plot_condition_with_cond_post, p_post_at,
      n_rows = 2, tags = "A")

mu37 <- 
  m_adelie_masse_c |> 
  as_tibble() |> 
  mutate(mu37 = `(Intercept)`)

mu37 |>
  ggplot(aes(x = mu37)) +
  geom_density() +
  labs(y = "Wahrscheinlichkeitsdichte")

mu37 |>
  ggplot(aes(x = mu37)) +
  geom_density() +
  scale_y_continuous(NULL, breaks = NULL) +
  xlab(expression(mu["flipper | mass = 3.7"])) +
  scale_x_continuous(limits = c(186, 198))

mu42 <-
  mu37 |>
  mutate(mu42 = `(Intercept)` + 0.5 * body_mass_kg_c)

head(mu42)

mu42 |>
  ggplot(aes(x = mu42)) +
  geom_density() +
  scale_y_continuous(NULL, breaks = NULL) +
  xlab(expression(mu["flipper | mass = 4.2"])) +
  scale_x_continuous(limits = c(186, 198))

#|echo: false
mu42 |>
  eti(ci = .9)

mu42_eti <- quantile(mu42$mu42, probs = c(.05, .95))

mu37 |>
  summarise(q_95 = quantile(mu37, prob = .95))

m_adelie_prior_pred <-
  stan_glm(
    flipper_length_mm ~ body_mass_kg_c,
    prior = normal(0, 10),  # beta 1
    prior_intercept = normal(200, 20),  # beta 0
    prior_aux = exponential(0.1),  # sigma
    prior_PD = TRUE,  # Schalter für die Priori-Prädiktiv-Verteilung
    refresh = 0,
    seed = 42,
    data = adelie_zentriert)

m_adelie_prior_pred_draws <- 
  m_adelie_prior_pred |> 
  as_tibble() |> 
  rename(b0 = `(Intercept)`,
         b1 = body_mass_kg_c)

adelie_zentriert |> 
  ggplot(aes(x = body_mass_kg_c, y = flipper_length_mm)) +
  geom_point() +
  geom_abline(
    data = slice_sample(m_adelie_prior_pred_draws, n = 50),
    aes(intercept = b0, slope = b1),
    alpha = .3) +
  coord_cartesian(ylim = c(100, 300))

m_adelie_prior_pred2 <-
  stan_glm(
    flipper_length_mm ~ body_mass_kg_c,
    prior = normal(5, 3),  # beta 1
    prior_intercept = normal(200, 20),  # beta 0
    prior_aux = exponential(0.1),  # sigma
    prior_PD = TRUE,
    refresh = 0,
    seed = 42,
    data = adelie_zentriert)

m_adelie_prior_pred2_draws <- 
  m_adelie_prior_pred2 |> 
  as_tibble() |> 
  rename(b0 = `(Intercept)`,
         b1 = body_mass_kg_c)

adelie_zentriert |> 
  ggplot(aes(x = body_mass_kg_c, y = flipper_length_mm)) +
  geom_point() +
  geom_abline(
    data = slice_sample(m_adelie_prior_pred2_draws, n = 50),
    aes(intercept = b0, slope = b1),
    alpha = .3) +
  coord_cartesian(ylim = c(100, 300))

# estimate_prediction(m_adelie_masse_c, by = "body_mass_kg_c") |> plot()
# estimate_relation(m_adelie_masse_c, by = "body_mass_kg_c") |> plot()

estimate_prediction(m_adelie_masse_c, by = "body_mass_kg_c") |> plot()
estimate_relation(m_adelie_masse_c, by = "body_mass_kg_c") |> plot()

estimate_prediction(
  m_adelie_masse_c, 
  data = tibble(body_mass_kg_c = 0), 
  seed = 42)

masse_df <- tibble(body_mass_kg_c = seq(-1, 1, by = .5))

estimate_prediction(
  m_adelie_masse_c, 
  data = masse_df,
  seed = 42)

pp_check(m_adelie_masse_c)  # aus rstanarm

ppv_mittel <- 
  posterior_predict(
    m_adelie_masse_c, 
    newdata = tibble(body_mass_kg_c = 0)) |> 
  as_tibble() |> 
  rename(flipper_length_mm = `1`)

ppv_mittel |> 
  summarise(
    q_10 = quantile(flipper_length_mm, prob = .1),
    q_50 = quantile(flipper_length_mm, prob = .5),
    q_90 = quantile(flipper_length_mm, prob = .9))

library(exams2forms)

quiz_lineare_modelle_files <- list(
  "exr/praediktor-zentrieren-schoice/praediktor-zentrieren-schoice.Rmd",
  "exr/regressionsmodell-struktur-schoice/regressionsmodell-struktur-schoice.Rmd",
  "exr/beta1-interpretation-schoice/beta1-interpretation-schoice.Rmd",
  "exr/mu-bedingt-berechnen-schoice/mu-bedingt-berechnen-schoice.Rmd",
  "exr/probability-of-direction-schoice/probability-of-direction-schoice.Rmd",
  "exr/linearer-zshg-nicht-kausal-schoice/linearer-zshg-nicht-kausal-schoice.Rmd",
  "exr/post-wskt-achsenabschnitt-schoice/post-wskt-achsenabschnitt-schoice.Rmd",
  "exr/prior-wahl-beta1-vergleich-schoice/prior-wahl-beta1-vergleich-schoice.Rmd",
  "exr/regressionsgeraden-ungewissheit-schoice/regressionsgeraden-ungewissheit-schoice.Rmd",
  "exr/estimate-expectation-schoice/estimate-expectation-schoice.Rmd"
)

exams2forms(quiz_lineare_modelle_files, n = 1)
