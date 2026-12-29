library(tidyverse)
library(easystats)
library(gmp)  # function "isprime"
library(titanic)
library(knitr)
library(DT)
library(kableExtra)
library(gt)

source("children/plots_wskt.R")

d <- tribble(
  ~ ., ~ S1_B, ~ S1_NB, ~ Summe,
  "S2_B", 85, 9, 94,
  "S2_NB", 5, 1, 6,
  "Summe", 90, 10, 100
)

gt(d)

plot_pr_a

plot_pr_b

plot_pr_b_geg_a

plot_pr_ab

plot_pr_b
plot_pr_a
plot_pr_b_geg_a

d <- 
  tibble::tribble(
      ~id, ~kalt, ~Regen,
      "1", 0L, 0L,
      "2", 0L, 1L,
      "3", 1L, 0L,
      "4", 1L, 1L,
  "SUMME", 2L, 2L
  )

d_kalt_regen <-
   tibble::tribble(
      ~id, ~kalt, ~Regen,
      "1", "nein", "nein",
      "2", "nein", "ja",
      "3", "ja", "nein",
      "4", "ja", "ja")

d_kalt_regen |>
  datatable(filter = "top", options = list(pageLength = 4))

knitr::kable(d)

plot_pr_b_geg_a

d <- tribble(
  ~ ., ~ L, ~ NL, ~ Summe,
  "B", 80, 1, 81,
  "NB", 5, 14, 19,
  "Summe", 85, 15, 100
)

kable(d) |>
  kable_styling() |>
  column_spec(1, bold = TRUE)  # Makes the first column bold


source("R-Code/titanic_plots.R")

titanic2 |> 
  count(Survived, Age_prime) |> 
  group_by(Survived) |> 
  mutate(prop = n/sum(n)) |> 
  gt::gt() |>
  gt::fmt_number(columns = prop, decimals = 2) |>
  gt::tab_options(table.width = gt::pct(50))

plottitanic1
plottitanic3

source("R-Code/covid01.R")

plot_covid1
plot_covid2

plot_pr_ab

tibble::tribble(
  ~Ereignis,               ~Wahrscheinlichkeit, ~`Anzahl günstiger Pfade`, 
       "0T", "$\\frac{1}{2} \\cdot \\frac{1}{2} = \\frac{1}{4}$","1",
       "1T", "$\\frac{1}{4} + \\frac{1}{4} = \\frac{1}{2}$","2",
       "2T", "$\\frac{1}{2} \\cdot \\frac{1}{2} = \\frac{1}{4}$","1"
  ) |> knitr::kable(format = "markdown")

Pr_K1K2 <- 1/2 * 1/2
Pr_K1K2

tibble::tribble(
  ~Ereignis,                     ~Pr, ~`Anzahl günstiger Pfade`, 
       "0T", "1/2 * 1/2 * 1/2 = 1/8", 1,
       "1T", "1/8 + 1/8 + 1/8 = 3/8",3,
       "2T",          "3 * 1/8 = 3/8",3,
       "3T", "1/2 * 1/2 * 1/2 = 1/8",1 
  ) |> 
  gt()

Pfad1 <- 2/20 * 18/19  # scheußliche Bohne im 1. Zug
Pfad2 <- 18/20 * 2/19  # scheußliche Bohne im 2. Zug


Gesamt_Pr <- Pfad1 + Pfad2 
Gesamt_Pr

source("R-Code/plot_maschine_schrott.R")
plot_maschine_schrott

W_Ast1 <- 0.6 * 0.05  # Wahrscheinlichkeit für Ast 1
W_Ast2 <- 0.1 * 0.02  # ... Ast 2
W_Ast3 <- 0.3 * 0.04  # ... Ast 3
W_total <- W_Ast1 + W_Ast2 + W_Ast3  # totale W.
W_total

Pr_keine_Bohne <- 17/20 * 16/19 * 15/18
Pr_nicht_keine_Bohne <- round(1 - Pr_keine_Bohne, 2)

ojs_define(farbe_positiv = trendfarbe, farbe_negativ = mittelgrau)

n <- 1000; prev <- 0.01; sens <- 0.90; spez <- 0.91
n_krank <- round(n * prev)
tp <- round(n_krank * sens); fn <- n_krank - tp
tn <- round((n - n_krank) * spez); fp <- (n - n_krank) - tn
d_ppv <- data.frame(
  krank   = rep(c(TRUE, TRUE, FALSE, FALSE), c(tp, fn, fp, tn)),
  positiv = rep(c(TRUE, FALSE, TRUE, FALSE), c(tp, fn, fp, tn))
)
d_ppv$x <- (seq_len(n) - 1) %% 40 + 1
d_ppv$y <- 25 - (seq_len(n) - 1) %/% 40

# Raster ist kein Streudiagramm: Rug/Messbereich und Overplotting-Transparenz aus
op <- options(tufte_streu = FALSE, tufte_linie = FALSE, tufte_alpha = FALSE)
p_ppv_raster <- ggplot(d_ppv, aes(x = x, y = y, color = positiv, shape = krank)) +
  geom_point(size = 2) +
  scale_color_manual(values = c(`TRUE` = trendfarbe, `FALSE` = mittelgrau)) +
  scale_shape_manual(values = c(`TRUE` = 19, `FALSE` = 1)) +
  theme_leer() +
  theme(legend.position = "none") +
  tufte_aus()
print(p_ppv_raster)
options(op)

library(exams2forms)

quiz_wskt2_files <- list(
  "exr/additionssatz-allgemein-schoice/additionssatz-allgemein-schoice.Rmd",
  "exr/additionssatz-disjunkt-bedingung-schoice/additionssatz-disjunkt-bedingung-schoice.Rmd",
  "exr/bedingte-wskt-tabelle-schoice/bedingte-wskt-tabelle-schoice.Rmd",
  "exr/disjunkt-impliziert-nicht-unabhaengig-schoice/disjunkt-impliziert-nicht-unabhaengig-schoice.Rmd",
  "exr/multiplikationssatz-ohne-zuruecklegen-schoice/multiplikationssatz-ohne-zuruecklegen-schoice.Rmd",
  "exr/kettenregel-papst-fehlschluss-schoice/kettenregel-papst-fehlschluss-schoice.Rmd",
  "exr/totale-wahrscheinlichkeit-maschinen-schoice/totale-wahrscheinlichkeit-maschinen-schoice.Rmd",
  "exr/baumdiagramm-genau-zwei-treffer-schoice/baumdiagramm-genau-zwei-treffer-schoice.Rmd",
  "exr/stochastisch-vs-kausal-unabhaengig-schoice/stochastisch-vs-kausal-unabhaengig-schoice.Rmd",
  "exr/additionssatz-mindestens-eine-klausur-schoice/additionssatz-mindestens-eine-klausur-schoice.Rmd"
)

exams2forms(quiz_wskt2_files, n = 1)
