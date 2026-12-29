library(tidyverse)
library(ggpubr)  # komfortable Visualisierung

library(patchwork)
library(easystats)
library(ggraph)
library(tidygraph)

source("funs/binomial_plot.R")
source("funs/plot_binom_likelihood.R")

source("_common.R")

dbinom(x = 6, size = 9, prob = .1)
dbinom(x = 6, size = 9, prob = .2)
dbinom(x = 6, size = 9, prob = .3)
dbinom(x = 6, size = 9, prob = .4)
dbinom(x = 6, size = 9, prob = .5)
dbinom(x = 6, size = 9, prob = .6)
dbinom(x = 6, size = 9, prob = .7)
dbinom(x = 6, size = 9, prob = .8)
dbinom(x = 6, size = 9, prob = .9)

plot_binom_likelihood(x = 6, n = 9)

anz_pfade <- choose(9, 6)
wskt_pro_pfad <- (1/2)^6 * (1/2)^3
gesamt_wskt <- anz_pfade * wskt_pro_pfad
gesamt_wskt

my_tree <- tidygraph::create_tree(1023, 2, mode = "out")

my_tree |>
  mutate(lab = 1:1023) |> 
  ggraph(circular = TRUE) +
  geom_edge_link() +
  geom_node_label(mapping = aes(label = lab), size = 1) +
  coord_flip() +
  scale_y_reverse() +
  theme_leer()

dbinom(x = 6, size = 9, prob = .7)

choose(9, 6) * (.7)^6 * (.3)^3

factorial(9)/(factorial(6)*factorial(3)) * (.7)^6 * (.3)^3

dbinom(x = 6, size = 9, prob = 1/3)

dbinom(x = 6, size = 9, prob = 0)

factorial(9)/(factorial(6)*factorial(3)) * (.7)^6 * (.3)^3

source("funs/uniform_plot.R")

uniform_plot(0, 1)

source("R-Code/img241.R")

source("R-Code/img221.R")

wasseranteile <- seq(from = 0, to = 1, by = 0.1)  # Parameterwerte
wasseranteile

Likelihood <- dbinom(6, size = 9, prob = wasseranteile)
Likelihood

bayesbox_globusversuch <-
  tibble(
    # definiere die Hypothesen (die Parameterwerte, p): 
    p = wasseranteile,
    # Lege den Priori-Wert für alle Parameterwerte auf 1/11 fest:
    Priori  = 1/11) |> 
    mutate(
      # berechne Likelihood für jeden Wasseranteil (Parameterwert):
      Likelihood = Likelihood,
      # berechne unstand. Aposteriori-Werte:
      unstd_Post = Likelihood * Priori,
      # berechne Evidenz, d.i. die Summe aller unstand. Post-Werte:
      Evidenz = sum(unstd_Post),
      # berechne stand. Aposteriori-Werte (summiert zu 1):
      Post = unstd_Post / Evidenz)  

bayesbox_globusversuch |> 
  mutate(id = 1:11) |> 
  relocate(id, .before = 1) |> 
  knitr::kable(digits = 3)

library(ggpubr)

ggline(bayesbox_globusversuch,
       x = "p",
       y = "Post") +
  geom_point(data = dplyr::slice_max(bayesbox_globusversuch, Post, n = 1),
             aes(x = factor(p), y = Post),
             color = blue, size = 5)

source("R-Code/img242.R")

print(plot242)

library(exams2forms)

quiz_globusversuch_files <- list(
  "exr/kleine-grosse-welt-schoice/kleine-grosse-welt-schoice.Rmd",
  "exr/bayes-begriffe-apriori-likelihood-post-schoice/bayes-begriffe-apriori-likelihood-post-schoice.Rmd",
  "exr/likelihood-globusversuch-berechnung-schoice/likelihood-globusversuch-berechnung-schoice.Rmd",
  "exr/bayesbox-standardisierung-schoice/bayesbox-standardisierung-schoice.Rmd",
  "exr/evidenz-maschinen-schoice/evidenz-maschinen-schoice.Rmd",
  "exr/bayes-theorem-maschinen-schoice/bayes-theorem-maschinen-schoice.Rmd",
  "exr/evidenz-funktion-schoice/evidenz-funktion-schoice.Rmd",
  "exr/bayes-post-aussagen-schoice/bayes-post-aussagen-schoice.Rmd",
  "exr/post-bei-uniformer-priori-schoice/post-bei-uniformer-priori-schoice.Rmd",
  "exr/bayesbox-post-berechnung-schoice/bayesbox-post-berechnung-schoice.Rmd"
)

exams2forms(quiz_globusversuch_files, n = 1)
