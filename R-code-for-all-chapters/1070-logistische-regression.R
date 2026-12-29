library(tidyverse)
library(easystats)
library(rstanarm)  # Bayes-Golem
library(palmerpenguins)  # Pinguin-Daten

library(gt)
library(patchwork)

# Zahl mit n Nachkommastellen (Dezimalpunkt, wie im R-Code) für den Fließtext;
# im Fließtext typografisches Minus, in Formeln (mathe = TRUE) das ASCII-Minus,
# das LaTeX selbst als Minuszeichen setzt
dez <- function(x, n = 1, mathe = FALSE) {
  x <- sprintf(paste0("%.", n, "f"), x)
  sub("-", if (mathe) "-" else "−", x, fixed = TRUE)
}

adelie <- penguins |>
  filter(species == "Adelie") |>
  drop_na(sex, body_mass_g) |>   # <1>
  mutate(
    maennlich = ifelse(sex == "male", 1, 0),   # <2>
    body_mass_kg = body_mass_g / 1000,
    body_mass_kg_c = body_mass_kg - mean(body_mass_kg))   # <3>

mw_adelie <- mean(adelie$body_mass_kg)

adelie |>
  group_by(Geschlecht = ifelse(maennlich == 1, "Männchen", "Weibchen")) |>
  summarise(
    n = n(),
    `MW (kg)` = mean(body_mass_kg),
    `SD (kg)` = sd(body_mass_kg)) |>
  gt() |>
  fmt_number(columns = 3:4, decimals = 2)

m_sex_gerade <-
  stan_glm(maennlich ~ body_mass_kg_c,
           data = adelie,
           seed = 42,
           refresh = 0)

adelie |>
  ggplot(aes(x = body_mass_kg, y = maennlich)) +
  referenzlinie(yintercept = c(0, 1)) +
  geom_jitter(height = 0.03, width = 0, alpha = .4) +
  geom_abline(intercept = coef(m_sex_gerade)[1] - coef(m_sex_gerade)[2] * mw_adelie,
              slope = coef(m_sex_gerade)[2],
              color = trendfarbe, linewidth = trend_linienbreite) +
  scale_y_continuous(breaks = c(0, .5, 1), limits = c(-.3, 1.45)) +
  labs(x = "Körpergewicht [kg]", y = "Männchen (1 = ja, 0 = nein)") +
  tufte_aus()

pred_gerade <- range(predict(m_sex_gerade))

# Die HTML-Fassung ist animiert: children/p-odds-logit-animation.qmd (gleiches Layout)
# Odds und Logit nutzen dieselbe Einheit; die Odds beginnen unter p = 0
x_p <- function(p) -3 + 6 * p
x_odds <- function(odds) -3 + 1.25 * odds
x_logit <- function(logit) 1.25 * logit

punkte <- tibble(p = c(.2, .5, .8),
                 farbe = c(orange, dunkelgrau, blue),
                 form = c(17, 15, 16)) |>
  mutate(odds = p / (1 - p), logit = qlogis(p))

punkte_lang <- bind_rows(
  transmute(punkte, farbe, form, x = x_p(p), y = 3, wert = p),
  transmute(punkte, farbe, form, x = x_odds(odds), y = 2, wert = odds),
  transmute(punkte, farbe, form, x = x_logit(logit), y = 1, wert = logit))

skalen <- bind_rows(
  tibble(wert = c(0, .5, 1), x = x_p(wert), y = 3),
  tibble(wert = 0:6, x = x_odds(wert), y = 2),
  tibble(wert = -4:4, x = x_logit(wert), y = 1)) |>
  mutate(label = sub("-", "−", wert))

spitze <- arrow(length = unit(2.2, "mm"), type = "closed")
spitzen <- arrow(length = unit(2.2, "mm"), type = "closed", ends = "both")
gross <- 10.5 / .pt
klein <- 9 / .pt

ggplot() +
  # Verbindungen zwischen den Zahlenstrahlen
  geom_path(data = punkte_lang,
            aes(x = x, y = y, group = farbe, color = farbe), linetype = "dashed") +
  # Zahlenstrahlen: Querstrich = Grenze, Pfeilspitze = unbegrenzt
  annotate("segment", x = -3, xend = 3, y = 3, yend = 3, color = dunkelgrau, linewidth = .7) +
  annotate("segment", x = -3, xend = 6.2, y = 2, yend = 2, color = dunkelgrau, linewidth = .7,
           arrow = spitze, arrow.fill = dunkelgrau) +
  annotate("segment", x = -6.2, xend = 6.2, y = 1, yend = 1, color = dunkelgrau, linewidth = .7,
           arrow = spitzen, arrow.fill = dunkelgrau) +
  annotate("segment", x = c(-3, 3, -3), y = c(3, 3, 2) - .07, yend = c(3, 3, 2) + .07,
           color = dunkelgrau, linewidth = .7) +
  geom_segment(data = skalen, aes(x = x, y = y, yend = y - .05), color = dunkelgrau, linewidth = .3) +
  geom_label(data = skalen, aes(x = x, y = y - .15, label = label), color = dunkelgrau, size = klein,
             fill = "white", linewidth = 0, label.padding = unit(.8, "mm")) +
  annotate("text", x = c(6.2, 6.2, -6.2), y = c(2, 1, 1) - .15, label = c("+∞", "+∞", "−∞"),
           hjust = c(1, 1, 0), color = dunkelgrau, fontface = "bold", size = gross) +
  # Umwandlungspfeile
  annotate("segment", x = -5.8, y = c(2.75, 1.75), yend = c(2.3, 1.3), color = dunkelgrau,
           linewidth = .9, arrow = spitze, arrow.fill = dunkelgrau) +
  annotate("text", x = -5.5, y = c(2.52, 1.52), label = c("p / (1 − p)", "log(Odds)"),
           hjust = 0, color = dunkelgrau, size = gross) +
  annotate("text", x = -6.3, y = 3:1 + .17, label = c("Wahrscheinlichkeit p", "Odds", "Logit"),
           hjust = 0, color = dunkelgrau, fontface = "bold", size = gross) +
  # Beispielwerte
  geom_point(data = punkte_lang, aes(x = x, y = y, color = farbe, shape = form), size = 2.8) +
  geom_label(data = punkte_lang,
             aes(x = x, y = y + .16, label = sub("-", "−", sprintf("%.2f", wert)),
                 color = I(textfarbe(farbe))),
             fontface = "bold", size = gross,
             fill = "white", linewidth = 0, label.padding = unit(.5, "mm")) +
  scale_color_identity() +
  scale_shape_identity() +
  coord_cartesian(xlim = c(-6.3, 6.3), ylim = c(.8, 3.2), clip = "off") +
  theme_leer()

qlogis(0.8)  # p -> Logit
plogis(1.39)  # Logit -> p

tibble(p = c(.01, .1, .25, .5, .75, .9, .99)) |>
  mutate(Odds = p / (1 - p), Logit = qlogis(p)) |>
  gt() |>
  fmt_number(columns = c(p, Odds, Logit), decimals = 2)

tibble(L = seq(-6, 6, by = .05), p = plogis(L)) |>
  ggplot(aes(x = L, y = p)) +
  referenzlinie(xintercept = 0) +
  referenzlinie(yintercept = .5) +
  geom_line(color = trendfarbe, linewidth = trend_linienbreite) +
  scale_x_continuous(breaks = seq(-6, 6, by = 2)) +
  scale_y_continuous(breaks = seq(0, 1, by = .25)) +
  labs(x = "Logit", y = "Wahrscheinlichkeit p") +
  tufte_aus()

set.seed(42)
prior_b0 <-
  tibble(
    breit = plogis(rnorm(1e5, mean = 0, sd = 10)),
    moderat = plogis(rnorm(1e5, mean = 0, sd = 1.5)))

prior_b0 |>
  pivot_longer(everything(), names_to = "priori", values_to = "p") |>
  mutate(priori = factor(priori, levels = c("breit", "moderat"),
                         labels = c("Normal(0, 10)", "Normal(0, 1.5)"))) |>
  ggplot(aes(x = p)) +
  geom_histogram(aes(y = after_stat(count / sum(count) * 2)),
                 breaks = seq(0, 1, by = .05)) +
  facet_wrap(~ priori) +
  scale_x_continuous(breaks = c(0, .5, 1)) +
  labs(x = "Wahrscheinlichkeit p", y = "Anteil der Stichproben")

extrem <- function(p) mean(p < .02 | p > .98) * 100
extrem_breit <- extrem(prior_b0$breit)
extrem_moderat <- extrem(prior_b0$moderat)

set.seed(42)
kurven <- function(sd_b0, sd_b1, name, n = 50) {
  tibble(nr = 1:n, b0 = rnorm(n, 0, sd_b0), b1 = rnorm(n, 0, sd_b1), priori = name) |>
    expand_grid(body_mass_kg = seq(min(adelie$body_mass_kg), max(adelie$body_mass_kg),
                                   length.out = 200)) |>
    mutate(p = plogis(b0 + b1 * (body_mass_kg - mw_adelie)))
}
bind_rows(
  kurven(10, 50, "Normal(0, 10), Normal(0, 50)"),
  kurven(1.5, 5, "Normal(0, 1.5), Normal(0, 5)")) |>
  mutate(priori = fct_inorder(priori)) |>
  ggplot(aes(x = body_mass_kg, y = p, group = nr)) +
  geom_line(alpha = .35) +
  facet_wrap(~ priori) +
  scale_y_continuous(breaks = c(0, .5, 1)) +
  labs(x = "Körpergewicht [kg]", y = "Pr(Männchen)") +
  tufte_aus()

m_sex_masse <-
  stan_glm(
    maennlich ~ body_mass_kg_c,  # Regressionsformel
    family = binomial(),  # binäre AV, Logit als Linkfunktion
    prior = normal(0, 5),  # Regressionsgewicht (beta 1)
    prior_intercept = normal(0, 1.5),  # beta 0
    seed = 42,
    refresh = 0,
    data = adelie)

parameters(m_sex_masse)

parameters(m_sex_masse) |>
  select(1, 2, 4, 5) |>
  print_md()

post_sex <- as_tibble(m_sex_masse)
b0 <- coef(m_sex_masse)[["(Intercept)"]]
b1 <- coef(m_sex_masse)[["body_mass_kg_c"]]
b1_eti <- quantile(post_sex$body_mass_kg_c, c(.025, .975))
grenze_kg <- mw_adelie - b0 / b1

L <- coef(m_sex_masse)[1] +
  coef(m_sex_masse)[2] * (4.0 - mean(adelie$body_mass_kg))
plogis(L) |> unname()

neue_pinguine <-
  tibble(body_mass_kg = c(3.0, 3.5, 4.0, 4.5)) |>
  mutate(body_mass_kg_c = body_mass_kg - mean(adelie$body_mass_kg))

p_post <- posterior_epred(m_sex_masse, newdata = neue_pinguine)
dim(p_post)  # Zeilen: Stichproben; Spalten: neue Pinguine

pred_sex <-
  neue_pinguine |>
  mutate(
    p = apply(p_post, 2, median),
    p_low = apply(p_post, 2, quantile, probs = .025),
    p_high = apply(p_post, 2, quantile, probs = .975))

pred_sex |>
  select(`Gewicht (kg)` = body_mass_kg, `Pr(Männchen)` = p,
         `untere Grenze` = p_low, `obere Grenze` = p_high) |>
  gt() |>
  fmt_number(columns = 1, decimals = 1) |>
  fmt_number(columns = 2:4, decimals = 2)

gitter <-
  tibble(body_mass_kg = seq(min(adelie$body_mass_kg), max(adelie$body_mass_kg),
                            length.out = 200)) |>
  mutate(body_mass_kg_c = body_mass_kg - mw_adelie)
p_gitter <- posterior_epred(m_sex_masse, newdata = gitter)
gitter <- gitter |>
  mutate(p = apply(p_gitter, 2, median),
         lo = apply(p_gitter, 2, quantile, probs = .025),
         hi = apply(p_gitter, 2, quantile, probs = .975))

anteile <-
  adelie |>
  mutate(klasse = cut_width(body_mass_kg, width = .25, boundary = 0)) |>
  group_by(klasse) |>
  summarise(anteil = mean(maennlich), body_mass_kg = mean(body_mass_kg))

gitter |>
  ggplot(aes(x = body_mass_kg)) +
  referenzlinie(yintercept = .5) +
  geom_jitter(data = adelie, aes(y = maennlich), height = .03, width = 0, alpha = .3) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = trendfarbe, alpha = .2) +
  geom_line(aes(y = p), color = trendfarbe, linewidth = trend_linienbreite) +
  geom_point(data = anteile, aes(y = anteil), color = orange, shape = 18, size = 4, alpha = 1) +
  scale_y_continuous(breaks = seq(0, 1, by = .25)) +
  labs(x = "Körpergewicht [kg]", y = "Pr(Männchen)") +
  tufte_aus()

m_sex_masse_post <- as_tibble(m_sex_masse)

m_sex_masse_post |>
  mutate(grenze_kg = mean(adelie$body_mass_kg) - `(Intercept)` / body_mass_kg_c) |>
  summarise(
    grenze = median(grenze_kg),
    lo = quantile(grenze_kg, .025),
    hi = quantile(grenze_kg, .975)) |>
  display()

or_100g <- exp(b1 / 10)
or_kg <- exp(b1)

m_sex_masse_post |>
  mutate(or_100g = exp(body_mass_kg_c/10)) |>
  summarise(
    or = median(or_100g),
    lo = quantile(or_100g, .025),
    hi = quantile(or_100g, .975)) |>
  display()

tab_absolut <-
  tibble(von = c(3.0, 3.6, 4.4), bis = von + .1) |>
  mutate(p_von = plogis(b0 + b1 * (von - mw_adelie)),
         p_bis = plogis(b0 + b1 * (bis - mw_adelie)),
         diff = p_bis - p_von,
         or = (p_bis / (1 - p_bis)) / (p_von / (1 - p_von)))
tab_absolut |>
  gt() |>
  cols_label(von = "von (kg)", bis = "bis (kg)", p_von = "Pr vorher", p_bis = "Pr nachher",
             diff = "Unterschied", or = "Odds Ratio") |>
  fmt_number(columns = c(von, bis, or), decimals = 1) |>
  fmt_number(columns = c(p_von, p_bis, diff), decimals = 3)

penguins_sex <-
  penguins |>
  drop_na(sex, body_mass_g) |>
  mutate(
    maennlich = ifelse(sex == "male", 1, 0),
    body_mass_kg = body_mass_g / 1000,
    body_mass_kg_c = body_mass_kg - mean(adelie$body_mass_kg))  # <1>

m_sex_alle <-
  stan_glm(
    maennlich ~ body_mass_kg_c,
    family = binomial(),
    prior = normal(0, 5),
    prior_intercept = normal(0, 1.5),
    seed = 42,
    refresh = 0,
    data = penguins_sex)

coef(m_sex_alle)

m_sex_art <-
  stan_glm(
    maennlich ~ body_mass_kg_c + species,
    family = binomial(),
    prior = normal(0, 5),
    prior_intercept = normal(0, 1.5),
    seed = 42,
    refresh = 0,
    data = penguins_sex)

parameters(m_sex_art)
parameters(m_sex_art) |>
  select(1, 2, 4, 5) |>
  print_md()

b_art <- coef(m_sex_art)
p_art <- function(kg, art = "Adelie") {
  unname(plogis(b_art[["(Intercept)"]] + b_art[["body_mass_kg_c"]] * (kg - mw_adelie) +
    if (art == "Adelie") 0 else b_art[[paste0("species", art)]]))
}
grenze_gentoo <- mw_adelie - (b_art[["(Intercept)"]] + b_art[["speciesGentoo"]]) /
  b_art[["body_mass_kg_c"]]

gitter_art <-
  penguins_sex |>
  group_by(species) |>
  reframe(body_mass_kg = seq(min(body_mass_kg), max(body_mass_kg), length.out = 150)) |>
  mutate(body_mass_kg_c = body_mass_kg - mw_adelie)
p_gitter_art <- posterior_epred(m_sex_art, newdata = gitter_art)
gitter_art <- gitter_art |>
  mutate(p = apply(p_gitter_art, 2, median),
         lo = apply(p_gitter_art, 2, quantile, probs = .025),
         hi = apply(p_gitter_art, 2, quantile, probs = .975))

farben_art <- c(Adelie = orange, Chinstrap = blue, Gentoo = green)
formen_art <- c(Adelie = 16, Chinstrap = 17, Gentoo = 15)
label_art <- tibble(
  species = c("Adelie", "Chinstrap", "Gentoo"),
  body_mass_kg = c(3.42, 3.85, 5.15),
  p = c(.62, .38, .38),
  hjust = c(1, 0, 0))

gitter_art |>
  ggplot(aes(x = body_mass_kg, color = species)) +
  referenzlinie(xintercept = 4.5) +
  geom_jitter(data = penguins_sex, aes(y = maennlich, shape = species),
              height = .03, width = 0, alpha = .3) +
  geom_ribbon(aes(ymin = lo, ymax = hi, fill = species), alpha = .2, color = NA) +
  geom_line(aes(y = p), linewidth = trend_linienbreite) +
  geom_text(data = label_art,
            aes(y = p, label = species, hjust = hjust, color = I(textfarbe(farben_art[species]))),
            fontface = "bold") +
  scale_color_manual(values = farben_art, guide = "none") +
  scale_fill_manual(values = farben_art, guide = "none") +
  scale_shape_manual(values = formen_art, guide = "none") +
  scale_y_continuous(breaks = seq(0, 1, by = .25)) +
  labs(x = "Körpergewicht [kg]",
       y = paste0("Pr(Männchen) für ",
                  gruppen_schluessel(names(farben_art), unname(farben_art), unname(formen_art)))) +
  tufte_aus()

b <- coef(m_sex_art)
mean(adelie$body_mass_kg) -
  unname((b["(Intercept)"] + b["speciesGentoo"]) / b["body_mass_kg_c"])

adelie_agg <-
  adelie |>
  group_by(body_mass_kg_c) |>
  summarise(
    n_m = sum(maennlich),  # Anzahl Männchen
    n_w = n() - n_m)  # Anzahl Weibchen

nrow(adelie)
nrow(adelie_agg)

m_sex_agg <-
  stan_glm(
    cbind(n_m, n_w) ~ body_mass_kg_c,  # Treffer, Nieten
    family = binomial(),
    prior = normal(0, 5),
    prior_intercept = normal(0, 1.5),
    seed = 42,
    refresh = 0,
    data = adelie_agg)

coef(m_sex_agg)  # aggregierte Daten
coef(m_sex_masse)  # ein Pinguin pro Zeile

adelie |>
  mutate(
    p = fitted(m_sex_masse),
    vorhersage = ifelse(p > 0.5, 1, 0)) |>
  summarise(trefferquote = mean(vorhersage == maennlich)) |>
  display()

treffer <- mean((fitted(m_sex_masse) > .5) == (adelie$maennlich == 1))

r2(m_sex_masse)

rope(m_sex_masse) |> display()

library(exams2forms)

quiz_logist_files <- list(
  "exr/glm-linkfunktion-aufgabe-schoice/glm-linkfunktion-aufgabe-schoice.Rmd",
  "exr/allgemeines-vs-verallgemeinertes-lm-schoice/allgemeines-vs-verallgemeinertes-lm-schoice.Rmd",
  "exr/odds-logit-umrechnen-schoice/odds-logit-umrechnen-schoice.Rmd",
  "exr/logit-in-wahrscheinlichkeit-schoice/logit-in-wahrscheinlichkeit-schoice.Rmd",
  "exr/logist-regr-anzahl-parameter-schoice/logist-regr-anzahl-parameter-schoice.Rmd",
  "exr/breite-priori-logit-skala-schoice/breite-priori-logit-skala-schoice.Rmd",
  "exr/logit-grenzwert-berechnen-schoice/logit-grenzwert-berechnen-schoice.Rmd",
  "exr/odds-ratio-interpretation-schoice/odds-ratio-interpretation-schoice.Rmd",
  "exr/odds-verdoppeln-wahrscheinlichkeit-schoice/odds-verdoppeln-wahrscheinlichkeit-schoice.Rmd",
  "exr/trefferquote-nullmodell-schoice/trefferquote-nullmodell-schoice.Rmd"
)

exams2forms(quiz_logist_files, n = 1)

quiz_logist_num_files <- list(
  "exr/odds-aus-wskt-num/odds-aus-wskt-num.Rmd",
  "exr/logit-aus-wskt-num/logit-aus-wskt-num.Rmd",
  "exr/wskt-aus-logit-num/wskt-aus-logit-num.Rmd",
  "exr/logist-regr-logit-vorhersage-num/logist-regr-logit-vorhersage-num.Rmd",
  "exr/logist-regr-wskt-vorhersage-num/logist-regr-wskt-vorhersage-num.Rmd",
  "exr/logist-regr-grenzgewicht-num/logist-regr-grenzgewicht-num.Rmd",
  "exr/odds-ratio-gramm-num/odds-ratio-gramm-num.Rmd",
  "exr/odds-ratio-wskt-aenderung-num/odds-ratio-wskt-aenderung-num.Rmd",
  "exr/logist-regr-art-wskt-num/logist-regr-art-wskt-num.Rmd",
  "exr/trefferquote-vs-nullmodell-num/trefferquote-vs-nullmodell-num.Rmd"
)

exams2forms(quiz_logist_num_files, n = 1)

chinstrap <-
  penguins |>
  filter(species == "Chinstrap") |>
  drop_na(sex, bill_length_mm) |>
  mutate(
    maennlich = ifelse(sex == "male", 1, 0),
    bill_length_c = bill_length_mm - mean(bill_length_mm))

m_chinstrap <-
  stan_glm(
    maennlich ~ bill_length_c,
    family = binomial(),
    prior = normal(0, 1),  # pro mm
    prior_intercept = normal(0, 1.5),
    seed = 42,
    refresh = 0,
    data = chinstrap)

# b) Odds Ratio pro mm:
exp(coef(m_chinstrap)["bill_length_c"])

# c) Wahrscheinlichkeit bei 50 mm:
posterior_epred(
  m_chinstrap,
  newdata = tibble(bill_length_c = 50 - mean(chinstrap$bill_length_mm))) |>
  median()

# d) Trefferquote; das Nullmodell erreicht 0.5:
mean((fitted(m_chinstrap) > 0.5) == (chinstrap$maennlich == 1))

m_eng <- update(m_sex_masse, prior = normal(0, 1), refresh = 0)
m_weit <- update(m_sex_masse, prior = normal(0, 50), refresh = 0)

coef(m_eng)["body_mass_kg_c"]
coef(m_weit)["body_mass_kg_c"]
