library(tidyverse)
library(easystats)
library(gt)
library(ggpubr)
library(plotly)

# library(tidyverse)
# library(easystats)
# library(ggpubr)  # optional, Visualisierung
# library(prada)    # optional, bayesbox automatisiert

n_success <- 6          
n_trials  <- 9
p_grid <- seq(from = 0, to = 1, by = .1)                # <1>
L <- dbinom(n_success, size = n_trials, prob = p_grid)  # <2>

bayesbox_6w_9v <-                                                    # <3>
  tibble(p_grid = p_grid,prior  = 1) |> 
  mutate(likelihood = L) |> 
  mutate(unstand_post = (likelihood * prior),
         post = unstand_post / sum(unstand_post))

# library(ggpubr)
# ggline(bayesbox_6w_9v , x = "p_grid", y = "post")

p_d <-
bayesbox_6w_9v  |>
  ggplot() +
  aes(x = p_grid, y = post) +
  geom_point(alpha = .5, size = 3) +
  geom_line() +
  scale_y_continuous("Posterior-Wahrscheinlichkeit",
                     breaks = NULL) +
  see::geom_point2(data = \(d) dplyr::slice_max(d, post, n = 1),
             size = 9, color = orange)
  
p_d

#

p_d <-
bayesbox_6w_9v  |> 
  ggplot() +
  aes(x = p_grid, y = post) +
  geom_point(alpha = .5, size = 3) +
  geom_line() +
  scale_y_continuous("Posteriori-Wahrscheinlichkeit (Post)",
                     breaks = NULL) +
  see::geom_point2(data = \(d) dplyr::slice_max(d, post, n = 1),
             size = 9, color = orange) +
  labs(x = expression("Wasseranteil (" * pi * ")"))

p_d

bayesbox_6w_9v  |> 
  mutate_all(round, 2) |> 
  gt::gt()

# url <- paste0(
#   "https://raw.githubusercontent.com/sebastiansauer/prada/",
#   "master/R/NAME_bayesbox.R")
# bayesbox(hyps = p_grid, priors = 1, liks = L)

library(prada)
bayesbox(hyps = p_grid, priors = 1, liks = L) |>
  round(2) |> 
  gt::gt()

# library(prada)  # <1>
# bayesbox(hyps = p_grid, priors = 1, liks = L)  # <2>

samples_6w_9v <-
  bayesbox_6w_9v  |>  # nimm die Tabelle mit Posteriori-Daten,
  slice_sample(  # Ziehe daraus eine Stichprobe,
    n = 1e4,  # mit insgesamt n=10000 Zeilen,
    weight_by = post,  # Gewichte nach Post-Wskt.,
    replace = T)  |>  # Ziehe mit Zurücklegen
  select(p_grid)

samples_6w_9v$p_grid[1:100] |> round(2)

# samples_6w_9v |>
#   count(p_grid) |>
#   ggbarplot(x = "p_grid", y = "n",
#             xlab = "Wasseranteil (pi)", ylab = "Häufigkeit")  # aus ggpubr

samples_6w_9v |> 
  count(p_grid) |> 
  ggbarplot(x = "p_grid", y = "n",
            xlab = "Wasseranteil (pi)", ylab = "Häufigkeit") 

g <- 100   # <1>
n_success <- 6  # <2>
n_trials  <- 9  # <3>

bayesbox_g100 <-
  tibble(p_grid = seq(from = 0, 
                      to = 1, 
                      length.out = g+1),  # <4>
         prior  = 1) |>   # <5>
  mutate(likelihood = dbinom(n_success,   # <6>
                             size = n_trials, 
                             prob = p_grid)) |> 
  mutate(unstand_post = (likelihood * prior),  # <7>
         post = unstand_post / sum(unstand_post))

bayesbox_g100 |> 
  round(2) |> 
  head() |> 
  gt::gt()

samples_g100 <-
  bayesbox_g100 |>  # nimmt die Tabelle mit Posteriori-Daten,
  slice_sample(  # Ziehe daraus eine Stichprobe,
    n = 1e3,  # mit insgesamt n=1000 Elementen,
    weight_by = post,  # Gewichte nach Spalte mit Post-Wskt.,
    replace = T)  # Ziehe mit Zurücklegen


p0 <- 
  bayesbox_g100 |> 
  ggplot(aes(x = p_grid, y = post)) +
  geom_line() +
  geom_point() +
  labs(title = "Post-Verteilung \nexakt",
  y = "Posteriori-Wahrscheinlichkeit (Post)",
  x = expression("Wasseranteil (" * pi * ")"))

p1 <-
  samples_g100 |> 
  mutate(sample_number = 1:n()) |> 
  ggplot(aes(y = sample_number, x = p_grid)) +
  geom_point2(alpha = 1/8) +
  scale_x_continuous(name = expression("Wasseranteil (" * pi * ")"), 
                     limits = c(0, 1)) +
  labs(y = "Nummer der Stichprobe (sample_number)",
       title = "Stichproben \naus der Post")

p2 <-
samples_g100 |> 
  ggplot(aes(x = p_grid)) +
  geom_histogram(bins = 11) +
  scale_x_continuous(name = expression("Wasseranteil (" * pi * ")"), 
                     limits = c(0, 1)) +
  labs(y = "Wahrscheinlichkeitsdichte (d)",
       title = "Stichproben \naus der Post")

p_samples_exact <-
  samples_g100 |> 
  ggplot(aes(x = p_grid)) +
  geom_histogram(bins = 11) +
  geom_line(data = bayesbox_g100, 
            aes(x = p_grid, y = post * 10000), 
            color = ycol, size = .5) +
  geom_point(data = bayesbox_g100, 
             aes(x = p_grid, y = post * 10000), 
             color = ycol, size = 1) +
  # Linie vom Label zum Gipfel der exakten Post-Verteilung
  geom_segment(
    data = bayesbox_g100 |> dplyr::slice_max(post, n = 1),
    aes(x = 0.5, xend = p_grid, y = 285, yend = post * 10000),
    color = ycol, linewidth = 0.5
  ) +
  geom_label(
    data = tibble(x = 0.5, y = 285, label = "exakte Post-Verteilung"),
    aes(x = x, y = y, label = label),
    color = textfarbe(ycol), fill = "white", border.colour = ycol, linewidth = 0.25,
    fontface = "bold", size = 3
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  # Beschriftung des Histogramms: innerhalb der Balken, daher weiss auf grau
  geom_text(
    data = tibble(x = 0.65, y = 100,
                  label = "Stichproben aus \nder Post-Verteilung"),
    aes(x = x, y = y, label = label),
    vjust = 0.5, hjust = 0.5, color = "white", fontface = "bold", size = 3
  ) +
  labs(x = expression("Anteil Wasser (" * pi * ")"),
      y = "Wahrscheinlichkeit/Häufigkeit") 



p_samples_exact

set.seed(42)
bayesbox_g100_samples <- 
  bayesbox_g100 |> 
  slice_sample(n = 1e6, weight_by = post, replace = T) 


mode_df <- bayestestR::map_estimate(bayesbox_g100_samples$p_grid) 
mode_rounded <- mode_df$MAP_Estimate |> round(2)
mavg <- mean(bayesbox_g100_samples$p_grid) |> round(2)
md <- median(bayesbox_g100_samples$p_grid) |> round(2)


p_100_samples <-
  bayesbox_g100_samples |>   
ggplot(aes(x = p_grid)) +
  geom_histogram(bins = 101) +
  scale_x_continuous("Anteil Wasser (p)", limits = c(0, 1)) +
  labs(y = "Häufigkeit",
       caption = paste0("Modus: ", sprintf("%.2f", mode_rounded), "; MW: ", sprintf("%.2f", mavg), "; Md: ", sprintf("%.2f", md))) +
  geom_vline(xintercept = c(mode_rounded), color = orange)  +
  geom_vline(xintercept = c(mavg), color = blue)  +
  geom_vline(xintercept = c(md), color = green)  +
  annotate("label", x = mode_rounded, y = 0,
    label = glue::glue("Modus: {sprintf('%.2f', mode_rounded)}"),
    fill = orange, color = balken_textfarbe(orange)) +
  annotate("label", x = mavg, y = 10000, label = glue::glue("MW: {sprintf('%.2f', mavg)}"),
    fill = blue, color = balken_textfarbe(blue)) +
  annotate("label", x = md, y = 20000, label = glue::glue("Median: {sprintf('%.2f', md)}"),
    fill = green, color = balken_textfarbe(green))

p_100_samples

source("R-Code/plot_ask_for_quantile.R") 
source("R-Code/plot_ask_for_probability.R") 


plot_ask_for_quantile()
plot_ask_for_probability()

# samples_6w_9v |>
#   count(p_grid < .5)

samples_6w_9v |>
  count(p_grid < .5) |>
  gt::gt()  # nur für die Tabellendarstellung

bayesbox_6w_9v |>
  filter(p_grid < .5) |>
  summarise(Anzahl = n())  # n() zählt die Anzahl der Zeilen

samples_6w_9v |> 
  filter(p_grid > .5 & p_grid < .75) |> 
  summarise(Anzahl = n())  # n() zählt die Anzahl der Zeilen

samples_6w_9v |>
  summarise(
    Anteil  = mean(p_grid > .5 & p_grid < .75),
    Prozent = mean(p_grid > .5 & p_grid < .75) * 100
  )

samples_6w_9v |> 
  filter(p_grid > .5 & p_grid < .75) |> 
  summarise(Anteil     =       n() / 1e4,
            Prozent    = 100 * n() / 1e4)  # In Prozent

# samples_6w_9v |>
#   filter(p_grid >= .9 & p_grid <= 1) |>
#   summarise(Anteil  = mean(p_grid > .5 & p_grid < .75))

samples_6w_9v |>
  count(im_Bereich = p_grid >= .9 & p_grid <= 1) |>
  mutate(prop = n / 1e4,  # prop wie "proportion", Anteil
         prozent = prop * 100)

samples_6w_9v |> count(kleiner_gleich_50 = p_grid <= .5)

map_estimate(samples_6w_9v$p_grid)  

samples_6w_9v |> 
  summarise(mean(p_grid),
            median(p_grid))

samples_6w_9v |> 
  summarise(quantil90 = quantile(p_grid, p = .9))

samples_6w_9v |> 
  summarise(
    quant_05 = quantile(p_grid, 0.05),
    quant_95 = quantile(p_grid, 0.95))


samples_6w_9v |> 
  summarise(quant99 = quantile(p_grid, p = .99))

samples_6w_9v |> 
  summarise(wahrscheinlich_kleinste = 
              quantile(p_grid, p = .01))

samples_6w_9v |> 
  summarise(wahrscheinlich_kleinste = 
              quantile(p_grid, p = .1))

eti_80 <- eti(bayesbox_g100_samples$p_grid, ci = .8)
plot(eti_80) +
  scale_fill_intervall()  +
  labs(caption = paste0("80%-ETI: Die mittleren 80% der Wahrscheinlichkeit \nliegen zwischen ", 
                     sprintf("%.2f", eti_80$CI_low), " und ", 
                     sprintf("%.2f", eti_80$CI_high)),
  x = "Wasseranteil",
  y = "Wahrscheinlichkeitsdichte",
  fill = "") +
    theme(legend.position = "none")

# d_anim <-
#   samples_6w_9v |>
#   select(p_grid, post) |>
#   mutate(decile = cut(post,
#                       breaks = quantile(samples_k100$p_grid, probs = seq(0, 1, 0.1)),
#                       include.lowest = TRUE),
#          decile2 = cut(p_grid,
#                       breaks = quantile(samples_k100$p_grid, probs = seq(0, 1, 0.1)),
#                       include.lowest = TRUE, labels = 1:10)) |>
#   group_by(decile2) |>
#   mutate(post_max = max(p_grid))
# 
# d_anim2 <-
#   d_anim |>
#   ungroup() |>
#   select(p_grid)
# 
# p_quantiles  <-
# d_anim |>
#   ggplot(aes(x = p_grid)) +
#   geom_density(data = d_anim2) +
#   geom_vline(aes(xintercept = post_max)) +
#   geom_label(aes(label = decile2, x = post_max), y = 0) +
#   labs(y = "Wahrscheinlichkeitsdichte")
# 

# library(gganimate)
# p_quantiles_anim <-
#   p_quantiles +
#   transition_states(decile2, transition_length = 2, state_length = 1) +
#   ggtitle("Dezil: {closest_state}") +
#   enter_fade() +
#   exit_fade()
# 
# anim_save("img/p_quantiles_anim.gif", p_quantiles_anim, renderer = gifski_renderer())

ojs_define(post_grid = bayesbox_g100 |> dplyr::select(p = p_grid, post))

d_dezile <-
  tibble(prozent = seq(10, 100, by = 10),
         q = quantile(bayesbox_g100_samples$p_grid, probs = prozent / 100),
         dezil = factor(paste0(prozent, "%"), levels = paste0(prozent, "%")))

d_dezile |>
  cross_join(select(bayesbox_g100, p_grid, post)) |>
  ggplot(aes(x = p_grid, y = post)) +
  geom_area(data = \(d) filter(d, p_grid <= q), fill = blue) +
  geom_line() +
  facet_wrap(~ dezil, ncol = 5) +
  scale_x_continuous(breaks = c(0, .5, 1), labels = c("0", "0.5", "1")) +
  labs(x = "Wasseranteil", y = NULL) +
  ohne_gitter() +
  ohne_y_achse()

bayesbox_3w_3v <-  # Bayesbox basteln
  tibble(p_grid = seq(0,1, by = .01),
         prior = 1) |> 
  mutate(likelihood = dbinom(3, size = 3, prob = p_grid)) |> 
  mutate(unstand_post = likelihood * prior) |> 
  mutate(post_33  = unstand_post / sum(unstand_post)) 

samples_3w_3v <-  # Stipro-Postvert. erstellen
  bayesbox_3w_3v |> 
    slice_sample(n = 1e6, 
                 weight_by = post_33, 
                 replace = T)

samples_3w_3v |> 
  select(-post_33) |> 
  head() |> 
  gt() |> 
  fmt_number(columns = c(1,3,4), decimals = 2)


# Tufte-Stil fuer Dichte-/Flaechendiagramme: Range-Frame, kein Gitter
tufte_dichte <- function(p, d) {
  p +
    tufte_rahmen(d, aes(x = p_grid, y = post_33)) +
    scale_y_continuous(breaks = c(0, max(d$post_33)))
}

qi_50_low <- eti(samples_3w_3v$p_grid, ci = .5)$CI_low
qi_50_up <- eti(samples_3w_3v$p_grid, ci = .5)$CI_high


p1 <-
  bayesbox_3w_3v |> 
  ggplot(aes(x = p_grid, y = post_33)) +
  # check out our sweet `qi()` indexing
  geom_area(data = bayesbox_3w_3v |>
              filter(p_grid > qi_50_low &
                    p_grid < qi_50_up)) +
  geom_line() +
  scale_x_continuous(breaks = seq(from = 0, to = 1, by = .1)) +
  labs(y = "Wahrscheinlichkeit",
    x = "Wasseranteil") +
  annotate("point", x = 1, y = max(bayesbox_3w_3v$post_33),
           shape = 16, color = orange, size = 6) +
  annotate("text", x = 0.96, y = max(bayesbox_3w_3v$post_33),
           label = "MAP", color = textfarbe(orange), fontface = "bold",
           hjust = 1, size = 5)




hdi_50_low <- bayestestR::hdi(samples_3w_3v$p_grid, 
                                  ci = .5)$CI_low
hdi_50_up <- 1

# hdi_50_up <- bayestestR::hdi(samples_3w_3v$p_grid, 
#                                   ci = .5)$CI_high

p2 <-
  bayesbox_3w_3v |> 
  ggplot(aes(x = p_grid, y = post_33)) +
  geom_area(data = bayesbox_3w_3v |>
              filter(p_grid > hdi_50_low &
                     p_grid <= hdi_50_up)) +
  geom_line()  +
  labs(y = "Wahrscheinlichkeit",
    x = "Wasseranteil") +
  annotate("point", x = 1, y = max(bayesbox_3w_3v$post_33),
           shape = 16, color = orange, size = 6) +
  annotate("text", x = 0.96, y = max(bayesbox_3w_3v$post_33),
           label = "MAP", color = textfarbe(orange), fontface = "bold",
           hjust = 1, size = 5)


tufte_dichte(p1, bayesbox_3w_3v)
tufte_dichte(p2, bayesbox_3w_3v)

# samples_3w_3v |>
#   select(p_grid) |>
#   eti(ci = .5)  # Paket `easystats`

samples_3w_3v |> 
  select(p_grid) |> 
  eti(ci = .5)  # Paket `easystats`

point_estimates <-
  bind_rows(samples_3w_3v |> tidybayes::mean_qi(p_grid),
            samples_3w_3v |> tidybayes::median_qi(p_grid),
            samples_3w_3v |> tidybayes::mode_qi(p_grid)) |> 
  select(p_grid, .point) |> 
  # these last two columns will help us annotate  
  mutate(x = p_grid + c(-.03, .03, -.03),
         y = c(.005, .012, .02))

bayesbox_3w_3v |> 
  ggplot(aes(x = p_grid)) +
  geom_area(aes(y = post_33)) +
  annotate("point", x = 1, y = max(bayesbox_3w_3v$post_33),
           color = orange, size = 3) +
  geom_vline(xintercept = point_estimates$p_grid) +
  geom_text(data = point_estimates,
            aes(x = x, y = y, label = paste0(.point, " = ", sprintf("%.2f", x))),
            angle = 90,
            hjust = 0) +
  labs(x = expression("Anteil Wasser (" * pi * ")"),
       y = "Wahrscheinlichkeitsdichte") +
  ohne_gitter() +
  theme(plot.margin = margin(t = 14, r = 8, b = 5.5, l = 5.5))


# samples_6w_9v |>
#   select(p_grid) |>
#   hdi(ci = .5)  # aus dem Paket `{easystats}`

samples_6w_9v |> 
  select(p_grid) |> 
  bayestestR::hdi(ci = .5) |>  # aus dem Paket `{easystats}`
  gt::gt()

samples_6w_9v |> 
  summarise(
    mean   = mean(p_grid),
    median = median(p_grid))  

samples_6w_9v |> 
  summarise(
    p_sd   = sd(p_grid),
    p_iqr = IQR(p_grid),
    p_mad = mad(p_grid))  # Mean Absolute Deviation, Mittlerer Absolutfehler

library(exams2forms)

quiz_post_files <- list(
  "exr/bayesbox-zeilenzahl-schoice/bayesbox-zeilenzahl-schoice.Rmd",
  "exr/post-frage-p-vs-q-schoice/post-frage-p-vs-q-schoice.Rmd",
  "exr/post-wskt-kleiner-schoice/post-wskt-kleiner-schoice.Rmd",
  "exr/post-wskt-intervall-schoice/post-wskt-intervall-schoice.Rmd",
  "exr/pi-vs-hdi-schiefe-schoice/pi-vs-hdi-schiefe-schoice.Rmd",
  "exr/quantil-90-interpretation-schoice/quantil-90-interpretation-schoice.Rmd",
  "exr/sampling-weight-by-schoice/sampling-weight-by-schoice.Rmd",
  "exr/lageparameter-schiefe-post-schoice/lageparameter-schiefe-post-schoice.Rmd",
  "exr/hdi-definition-schoice/hdi-definition-schoice.Rmd",
  "exr/streuung-vs-intervall-schoice/streuung-vs-intervall-schoice.Rmd"
)

exams2forms(quiz_post_files, n = 1)
