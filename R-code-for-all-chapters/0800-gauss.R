library(gt)
library(patchwork)
library(figpatch)
library(ggExtra)
library(tidyverse)
library(easystats)
#library(plotly)

library(tidyverse)  # Datenjudo
library(rstanarm)  # Bayes-Modelle berechnen
library(easystats)  # Statistik-Komfort
library(ggpubr)  # Daten verbildlichen
library(hexbin)  # stat_bin_hex ggplot2
library(palmerpenguins)  # Pinguin-Daten

library(palmerpenguins)  # Datensatz `penguins`

data("penguins", package = "palmerpenguins")
head(penguins, n = 5)

# penguins_url <- paste0(
#   "https://vincentarelbundock.github.io/Rdatasets/",
#   "csv/palmerpenguins/penguins.csv")
# 
# penguins <- read.csv(penguins_url)

adelie <- penguins |> 
  filter(species == "Adelie") |> 
  drop_na(flipper_length_mm, body_mass_g) |> 
  mutate(body_mass_kg = body_mass_g / 1000)

nrow(adelie)

adelie |> 
  select(bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_kg) |> 
  describe_distribution(
  centrality = "mean",   # "mean", "median", "MAP", "all"
  dispersion = TRUE,     # SD / MAD
  iqr = FALSE,            # Interquartilsabstand
  range = FALSE,          # Min/Max
  quartiles = FALSE,     # 25./75. Perzentil
  ci = NULL              # z.B. 0.95 für Konfidenzintervall
) |> 
  gt() |> 
  fmt_number(columns = c(Mean, SD, Skewness, Kurtosis)) |> 
  fmt_integer(columns = c(n, n_Missing))

adelie |> 
  select(bill_length_mm, flipper_length_mm, body_mass_kg) |> 
  pivot_longer(everything(), names_to = "Variable", values_to = "Wert") |> 
  ggplot(aes(x = Wert)) +
  # Dichtekurve + Rohdaten als Rug
  geom_density(fill = mittelgrau, alpha = 0.25) +
  tufte_rug() +
  facet_wrap(~ Variable, scales = "free") +
  labs(x = NULL, y = "Wahrscheinlichkeitsdichte")

p_nv_adelie_prior <-
  tibble(x = seq(from = 140, to = 260, by = .1)) |> 
  ggplot(aes(x = x, y = dnorm(x, mean = 200, sd = 20))) +
  geom_line() +
  tufte_aus() +
  scale_x_continuous(breaks = seq(from = 140, to = 260, by = 60)) +
  labs(title = expression(mu ~ "~ dnorm(200, 20)"),
       y = "",
       x = expression("Mittelwert der Flossenlänge [mm] (" * mu * ")")) +
  scale_y_continuous(breaks = NULL)

p_exp_adelie_prior <-
  tibble(x = seq(0, 50, by = .01)) |>
  ggplot(aes(x = x, y = dexp(x, rate = 1/8))) +
  geom_line() +
  tufte_aus() +
  scale_x_continuous() +
  scale_y_continuous(NULL, breaks = NULL) +
  labs(title = expression(sigma ~ "~ dexp(1/8)"),
       x = expression("Streuung der Flossenlänge [mm] (" * sigma * ")"))

p_nv_adelie_prior
p_exp_adelie_prior

# source("R-Code/Kruschke-plot3.R")

knitr::include_graphics("img/kruschke_plot3.png")

# library(rstanarm)  # nicht vergessen, das Paket zu starten
m_adelie <- 
  stan_glm(flipper_length_mm ~ 1, # <1>
  prior_intercept = normal(200, 20), # <2>
  prior_aux = exponential(1/8),  # <3>
  refresh = 0,  # <4>
  data = adelie)  

m_adelie_post <- as_tibble(m_adelie)    # <5>
names(m_adelie_post) <- c("mu", "sigma")  # <6>  

m_adelie_post |> 
  pivot_longer(mu:sigma) |> 
  ggplot(aes(x = value)) + 
  geom_density(fill = mittelgrau) +
  scale_y_continuous(NULL, breaks = NULL) +
  xlab(NULL) +
  facet_wrap(~ name, scales = "free", 
             labeller = label_parsed,
             ncol = 2)

m_adelie_post |> 
  ggplot() +
  aes(x = mu, y = sigma) |> 
  geom_hex() +
  labs(x = expression("Mittelwert der Flossenlänge [mm] (" * mu * ")"),
       y = expression("Streuung der Flossenlänge [mm] (" * sigma * ")"))


p_m_adelie_post <- 
  m_adelie_post |> 
  ggplot() +
  aes(x = mu, y = sigma) +
  geom_point(alpha = .1) +
  labs(x = expression("Mittelwert der Flossenlänge [mm] (" * mu * ")"),
       y = expression("Streuung [mm] (" * sigma * ")"))

# y-Titel hier ausnahmsweise an der Achse: über dem Panel steht die Randverteilung
op <- options(y_label_oben = FALSE)
p10 <- ggExtra::ggMarginal(p_m_adelie_post, type = "density")
options(op)

p20 <- 
  m_adelie_post |> 
  ggplot(aes(x = mu)) + 
  geom_histogram() +
  labs(x = expression("Mittelwert der Flossenlänge [mm] (" * mu * ")"), y = "Häufigkeit")

p10

p20

cat('<video src="img/bivariate-normal-3d.mp4" poster="img/bivariate-normal-3d-poster.png" ',
    'aria-label="Animation ohne Ton: Eine glockenförmige Dichtefläche über μ und σ dreht sich einmal um ihre senkrechte Achse; am Boden sind kreisähnliche Höhenlinien eingezeichnet." ',
    'autoplay loop muted playsinline controls style="width:75%;height:auto;display:block;margin:auto;"></video>\n', sep = "")

parameters(m_adelie)  # aus Paket `easystats`

parameters(m_adelie) |> 
  display()

ci_low <- parameters(m_adelie)$CI_low |> round(2)
ci_high <- parameters(m_adelie)$CI_high |> round(2)
y_pointestimate <- round(as.numeric(parameters(m_adelie)$Median), 0)

head(m_adelie_post)


names(m_adelie_post) <- 
  c("mu", "sigma")  # den Namen "(Intercept)" durch "mu" ersetzen, ist prägnanter

m_adelie_post |> 
  count(mu_ueber_190 = mu > 190) |> 
  mutate(prop = n/sum(n))

names(m_adelie_post) <- 
  c("mu", "sigma")  # den Namen "(Intercept)" durch "mu" ersetzen, ist prägnanter

m_adelie_post |> 
  count(mu_ueber_195 = mu > 195) |> 
  mutate(prop = n/sum(n))

m_adelie_post |> 
  summarise(q95 = quantile(mu, .95))

m_adelie_post |> 
  eti()

# m_adelie |>
#   parameters()

m_adelie |>
  parameters() |>
  select(1,2,4,5) |>
  print_md()

m_adelie |> 
  parameters() |> 
  plot(show_intercept = TRUE)

prior_summary(m_adelie)

m_adelie_1kette <- stan_glm(flipper_length_mm ~ 1, 
                 data = adelie, 
                 chains = 1,  # nur 1 Kette, anstelle von 4, spart Zeit
                 refresh = 0) 

parameters(m_adelie_1kette)  

# m_adelie_neue_prioris <-
#   stan_glm(flipper_length_mm ~ 1,
#            refresh = FALSE,  # bitte nicht so viel Ausgabe drucken
#            data = adelie)
# parameters(m_adelie_neue_prioris)

m_adelie_neue_prioris <- 
  stan_glm(flipper_length_mm ~ 1, 
           refresh = FALSE,  # bitte nicht so viel Ausgabe drucken
           seed = 42,  # Zufallszahlen fixieren
           data = adelie)
parameters(m_adelie_neue_prioris) |> display()

# #write_rds(m_adelie_neue_prioris, "objects/m_adelie_neue_prioris.rds")

m_adelie_neue_prioris_tibble <-
  as_tibble(m_adelie_neue_prioris)

head(m_adelie_neue_prioris_tibble)

m_adelie_neue_prioris_tibble |> 
  gghistogram(x = "`(Intercept)`", fill = mittelgrau, color = "white") +  # Aus dem Paket "ggpubr"
  labs(x = expression("Mittelwert der Flossenlänge [mm] (" * mu * ")"), y = "Häufigkeit")

m_adelie_neue_prioris_tibble |>
  ggplot(aes(x = `(Intercept)`)) +  # Aus dem Paket `ggplot2`
  geom_histogram() +
  labs(x = expression("Mittelwert der Flossenlänge [mm] (" * mu * ")"), y = "Häufigkeit")

# m_adelie_neue_prioris_tibble |>
#   gghistogram(x = "`(Intercept)`", fill = mittelgrau, color = "white") +
#   labs(x = expression("Mittelwert der Flossenlänge [mm] (" * mu * ")"),
#        y = "Häufigkeit")

m_adelie_neue_prioris_tibble |>
  ggplot(aes(x = `(Intercept)`)) +
  geom_histogram() +
  labs(x = expression("Mittelwert der Flossenlänge [mm] (" * mu * ")"), 
       y = "Häufigkeit")

m_adelie |> as_tibble() |> head()

# pp_check(m_adelie)
# pp_check(m_adelie, "stat")

pp_check(m_adelie)
pp_check(m_adelie, "stat")

n <- 1e4

sim <- tibble(sample_mu  = 
      rnorm(n, 
            mean = 200, 
            sd   = 20),
    sample_sigma = 
      rexp(n, 
            rate = 1/8)) |> 
  mutate(flipper  = 
      rnorm(n, 
            mean = sample_mu, 
            sd   = sample_sigma))

flipper_sim_sd <- 
  sd(sim$flipper) |> round()
flipper_sim_mean <- 
  mean(sim$flipper) |> round()


p3 <- 
  sim |> 
  ggplot(aes(x = flipper)) +
  geom_density(fill = mittelgrau) +
  scale_x_continuous(
    breaks = c(0, 200-3*flipper_sim_sd, 200, 200+3*flipper_sim_sd)) +
  scale_y_continuous(NULL, breaks = NULL) +
  labs(title = expression("flipper ~ dnorm(" * mu * ", " * sigma * ")"),
       caption = "X-Achse zeigt MW±3SD",
       x = "Flossenlänge [mm] (flipper)")

p3

anteil_langer_flossen <- 
sim |> 
  count(ueber_230 = flipper > 230) |> 
  mutate(prop = n/sum(n))
anteil_langer_flossen

sw_path <- paste0(here::here(),"/img/south_west_black_24dp2.png")
se_path <- paste0(here::here(),"/img/south_east_black_24dp2.png")


sw <- fig(sw_path)
se <- fig(se_path)



(p_nv_adelie_prior + p_exp_adelie_prior) / (se + sw) / (plot_spacer() + p3 + plot_spacer()) 


set.seed(4)


# simulate
sim2 <-
  tibble(sample_mu    = rnorm(n, mean = 200, sd = 100),
         sample_sigma = rexp(n, rate = .01)) |> 
  mutate(flipper = rnorm(n, mean = sample_mu, sd = sample_sigma))

# compute the values we'll use to break on our x axis
breaks <-
  c(mean(sim2$flipper) - 3 * sd(sim2$flipper), 0, mean(sim2$flipper), mean(sim2$flipper) + 3 * sd(sim2$flipper)) |> 
    round(digits = 0)

# this is just for aesthetics
text <-
  tibble(flipper = 330 - 25,
         y      = .0013,
         label  = "größter Mann",
         angle  = 90)

# plot
p4 <-
  sim2 |> 
  ggplot(aes(x = flipper)) +
  geom_density(fill = mittelgrau) +
  geom_vline(xintercept = 0, color = "white") +
  geom_vline(xintercept = 330, color = "white", linetype = 3) +
  geom_text(data = text,
            aes(y = y, label = label, angle = angle),
            color = hellgrau) +
  scale_x_continuous(breaks = breaks, 
                     limits = c(-400, 700)) +
  scale_y_continuous(NULL, breaks = NULL) +
  labs(title = expression(atop(atop("flipper ~ dnorm(" * mu * ", " * sigma * ")",
                                  mu ~ "~ dnorm(200, 100)"),
                             sigma ~ "~ E(0.01)")),
       x = "Flossenlänge [mm] (flipper)",
       caption = "X-Achse zeigt MW±3SD")

p4

d <- 
  tibble(x = seq(0,75, by =.01),
         y = dexp(x, rate = .01))

d |> 
  ggplot(aes(x,y)) +
  geom_line() +
  tufte_aus()

# sim2 |>
#   count(negativ = flipper < 0) |>
#   mutate(prop = n/sum(n))

m_adelie_hnv <-
  stan_glm(flipper_length_mm ~ 1,
           prior_intercept = normal(200, 20),
           prior_aux = normal(0, 8),  # wird zur halben Normalverteilung
           refresh = 0,
           data = adelie)

prior_summary(m_adelie_hnv)

bind_rows(
  Exponential = as_tibble(m_adelie),
  `Halbe Normal` = as_tibble(m_adelie_hnv),
  .id = "Priori_sigma") |>
  group_by(Priori_sigma) |>
  summarise(Median = median(sigma),
            PI_unten = quantile(sigma, 0.025),
            PI_oben = quantile(sigma, 0.975)) |>
  mutate(across(where(is.numeric), \(x) round(x, 1)))

set.seed(42)
adelie_10 <- adelie |> slice_sample(n = 10)

bayesbox_adelie <-
  expand_grid(
    # Gitter: 10 Werte für mu, 10 Werte für sigma, alle Kombinationen
    mu    = seq(175, 205, length.out = 10),
    sigma = seq(3, 16, length.out = 10)) |>
  rowwise() |>
  mutate(
    Priori = dnorm(mu, mean = 200, sd = 20) * dexp(sigma, rate = 1/8),
    # Likelihood: Produkt der Dichten aller 10 Flossenlängen
    Likelihood = prod(dnorm(adelie_10$flipper_length_mm, mean = mu, sd = sigma))) |>
  ungroup() |>
  mutate(
    unstd_Post = Likelihood * Priori,
    Post = unstd_Post / sum(unstd_Post))

bayesbox_adelie |>
  slice_max(Post, n = 6) |>
  mutate(
    mu = round(mu, 1),
    sigma = round(sigma, 1),
    across(c(Priori, Likelihood, unstd_Post),
           \(x) format(x, digits = 2, scientific = TRUE)),
    Post = round(Post, 3)) |>
  knitr::kable()

bayesbox_adelie |>
  ggplot() +
  aes(x = mu, y = sigma, fill = Post) +
  geom_tile() +
  labs(x = expression("Mittelwert der Flossenlänge [mm] (" * mu * ")"),
       y = expression("Streuung der Flossenlänge [mm] (" * sigma * ")"),
       fill = "Post") +
  guides(fill = "none")

m_adelie_10 <-
  stan_glm(flipper_length_mm ~ 1,
           prior_intercept = normal(200, 20),
           prior_aux = exponential(1/8),
           refresh = 0,
           data = adelie_10)

post_stan <- as_tibble(m_adelie_10)

tibble(
  Methode = c("Bayesbox (Gitter)", "Stan"),
  mu = c(sum(bayesbox_adelie$mu * bayesbox_adelie$Post),
         mean(post_stan$`(Intercept)`)),
  sigma = c(sum(bayesbox_adelie$sigma * bayesbox_adelie$Post),
            mean(post_stan$sigma))) |>
  knitr::kable(digits = 2)

library(exams2forms)

quiz_gauss_files <- list(
  "exr/gauss-modell-struktur-schoice/gauss-modell-struktur-schoice.Rmd",
  "exr/warum-exponential-fuer-sigma-schoice/warum-exponential-fuer-sigma-schoice.Rmd",
  "exr/stan-glm-intercept-schoice/stan-glm-intercept-schoice.Rmd",
  "exr/priori-washed-out-schoice/priori-washed-out-schoice.Rmd",
  "exr/rstanarm-standard-prior-rechnung-schoice/rstanarm-standard-prior-rechnung-schoice.Rmd",
  "exr/vage-priori-gefahr-schoice/vage-priori-gefahr-schoice.Rmd",
  #"exr/exp-prior-95quantil-schoice/exp-prior-95quantil-schoice.Rmd",
  "exr/stan-glm-chains-schoice/stan-glm-chains-schoice.Rmd",
  "exr/gemeinsame-post-verteilung-schoice/gemeinsame-post-verteilung-schoice.Rmd"
)

exams2forms(quiz_gauss_files, n = 1)
