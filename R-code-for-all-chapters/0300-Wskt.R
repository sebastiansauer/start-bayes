library(tidyverse)
library(easystats)
library(gmp)  # function "isprime"
library(titanic)
library(knitr)
library(DT)
library(kableExtra)
library(ggraph)
library(DiagrammeR)
library(gt)


source("funs/uniformplot.R")
source("funs/binomial_plot.R")

plot16a <-
  ggplot(data.frame(A = c(0, 1),
                    B = c(0, 1))) +
  aes(x = A, y = B) +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = .5,
           color = green, alpha = .7, fill = NA) +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0.5, ymax = 1,
           color = NA, alpha = .5, fill = green) +
  annotate("rect", xmin = 0, xmax =0.5, ymin = 0, ymax = 1,
           color = himmelblau, alpha = .7, fill = NA) +
  annotate("rect", xmin = 0.5, xmax = 1, ymin = 0, ymax = 1,
           color = himmelblau, alpha = .5, fill = himmelblau) +
  scale_x_continuous(breaks = c(0.25, 0.75), labels = c("¬A", "A")) +
  scale_y_continuous(breaks = c(0.25, 0.75), labels = c("¬B", "B")) +
  achsentext_gross() +
  labs(x = "", y = "")


plot_pr_b <-
  ggplot(data.frame(A = c(0, 1),
                    B = c(0, 1))) +
  aes(x = A, y = B) +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = .5,
           color = dunkelgrau, alpha = .7, fill = NA) +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0.5, ymax = 1,
           color = NA, alpha = .5, fill = green) +
  scale_x_continuous(breaks = c(0.25, 0.75), labels = c("¬A", "A")) +
  scale_y_continuous(breaks = c(0.25, 0.75), labels = c("¬B", "B")) +
  annotate("label", x = .5, y = .75, label = "Pr(B) = 50%") +
  achsentext_gross() +
  labs(x = "", y = "")

plot_pr_a <-
  ggplot(data.frame(A = c(0, 1),
                    B = c(0, 1))) +
  aes(x = A, y = B) +
  annotate("rect", xmin = 0, xmax =0.5, ymin = 0, ymax = 1,
           color = dunkelgrau, alpha = .7, fill = NA) +
  annotate("rect", xmin = 0.5, xmax = 1, ymin = 0, ymax = 1,
           color = himmelblau, alpha = .5, fill = himmelblau) +
  scale_x_continuous(breaks = c(0.25, 0.75), labels = c("¬A", "A")) +
  scale_y_continuous(breaks = c(0.25, 0.75), labels = c("¬B", "B")) +
  annotate("label", x = .75, y = .5, label = "Pr(A) = 50%") +
  achsentext_gross() +
  labs(x = "", y = "")


plot_pr_ab <-
ggplot(data.frame(A = c(0, 1),
                  B = c(0, 1))) +
  aes(x = A, y = B) +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = .5,
           color = green, alpha = .7, fill = NA) +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0.5, ymax = 1,
           color = NA, alpha = .5, fill = green) +
  annotate("rect", xmin = 0, xmax =0.5, ymin = 0, ymax = 1,
           color = himmelblau, alpha = .7, fill = NA) +
  annotate("rect", xmin = 0.5, xmax = 1, ymin = 0, ymax = 1,
           color = himmelblau, alpha = .5, fill = himmelblau) +
  annotate("rect", xmin = 0.5, xmax = 1, ymin = 0.5, ymax = 1,
           color = orange, alpha = .7, fill = NA, linewidth = 2) +
  scale_x_continuous(breaks = c(0.25, 0.75), labels = c("¬A", "A")) +
  scale_y_continuous(breaks = c(0.25, 0.75), labels = c("¬B", "B")) +
  annotate(geom = "label", x = .75, y = 0.75, label = "A,B", color = textfarbe(orange)) +
  achsentext_gross() +
  labs(x = "", y = "")






plot_pr_b_geg_a <-
  ggplot(data.frame(A = c(0, 1),
                    B = c(0, 1))) +
  aes(x = A, y = B) +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0.5, ymax = 1,
           color = green, alpha = .3, fill = NA, linewidth = 2) +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0.5, ymax = 1,
           color = NA, alpha = .5, fill = NA) +
  # annotate("rect", xmin = 0, xmax =0.5, ymin = 0, ymax = 1,
  #          color = himmelblau, alpha = .7, fill = NA) +
  annotate("rect", xmin = 0.5, xmax = 1, ymin = 0, ymax = 1,
           color = himmelblau, alpha = .7, fill = himmelblau, linewidth = 2) +
  annotate("rect", xmin = 0.5, xmax = 1, ymin = 0.5, ymax = 1,
           color = orange, alpha = .3, fill = orange, linewidth = 2) +
  scale_x_continuous(breaks = c(0.25, 0.75), labels = c("¬A", "A")) +
  scale_y_continuous(breaks = c(0.25, 0.75), labels = c("¬B", "B")) +
  annotate(geom = "label", x = .75, y = 0.75, label = "B|A", color = textfarbe(orange))  +
  achsentext_gross() +
  labs(x = "", y = "")



n <- 1e3

set.seed(42)
wuerfel_oft <- 
  sample(x = 1:6, size = n, replace = TRUE) 


wuerfel_tab <-
  tibble(
    id = 1:n,
    x = wuerfel_oft,
    ist_6 = ifelse(x == 6, 1, 0),
    ist_6_cumsum = cumsum(ist_6) / id
  )


wuerfel_tab |> 
  slice_head(n = 1e3) |> 
  ggplot() +
  aes(x = id, y = ist_6_cumsum) +
  referenzlinie(yintercept = 1/6) +
  geom_line() +
  referenz_text(x = 1000, y = 1/6, label = sprintf("1/6 = %.2f", 1/6),
                hjust = 1, vjust = -0.6, fontface = "bold") +
  labs(x = "Nummer des Würfelwurfs",
       y = "Kumulierte Häufigkeit einer Sechs")

A <- c(1, 2)
B <- c(2, 3)

union(A, B)

A <- c(2, 4, 6)
B <- c(5, 6)
intersect(A, B)

A <- c(4, 5, 6)
B <- c(2, 4, 6)

setdiff(A, B)

setdiff(B, A)

d <- tibble::tribble(
   ~i, ~Elementarereignis, ~`Pr(EE)`, ~Trefferzahl,
  "1",             "NNNN",    "1/16",          "0",        
  "2",             "NNNT",    "1/16",          "1",             
  "3",             "NNTN",    "1/16",          "1",            
  "4",             "NTNN",    "1/16",          "1",        
  "…",                "…",       "…",          "…"         
  )


gt(d)

ggplot(data.frame(x=c(0:4), y = 0), aes(x,y)) +
  geom_point(size = 5, alpha = .7) +
  scale_y_continuous(limits = c(-1,1), breaks = NULL) +
  scale_x_continuous(breaks = 0:4, labels = 0:4) +
  labs(y = "", x = "")


d <- tibble::tribble(
         ~Wahrscheinlichkeitstheorie,                      ~`Deskriptive Statistik`,
                   "Zufallsvariable",                                   "Merkmal",
                "Wahrscheinlichkeit",               "relative Häufigkeit, Anteil",
       "Wahrscheinlichkeitsverteilung",   "einfache relative Häufigkeitsverteilung",
               "Verteilungsfunktion", "kumulierte relative Häufigkeitsverteilung",
                    "Erwartungswert",                                "Mittelwert",
                           "Varianz",                                   "Varianz"
       )
knitr::kable(d) |>
  kableExtra::kable_styling(full_width = FALSE) |>
  kableExtra::column_spec(1, width = "5cm") |>
  kableExtra::column_spec(2, width = "6cm")

k <- 0:5
p_k <- dbinom(k, size = 5, prob = 0.5)

fivecoins <- tibble(
  Anzahl_Kopf = k,
  p = p_k) |> 
  mutate(p_cum = cumsum(p))

p_fivecoins <-
  tufte_bars(fivecoins, "Anzahl_Kopf", "p", sprintf("%.2f", fivecoins$p),
             x_lab = "Anzahl Kopf (k)")

num_trials <- 1000  # Anzahl Wiederholungen des fünffachen Münzwurfs

set.seed(42)
results <- tibble(Anzahl_Kopf = rbinom(num_trials, size = 5, prob = 0.5))

results_count <-
  results |> 
  count(Anzahl_Kopf) |> 
  complete(Anzahl_Kopf = 0:5, fill = list(n = 0)) |> 
  mutate(prop = n/num_trials) |> 
  mutate(n_cum = cumsum(n),
         prop_cum = cumsum(prop))

p_sim5coins <-
  tufte_bars(results_count, "Anzahl_Kopf", "n", sprintf("%.2f", results_count$prop),
             x_lab = "Anzahl Kopf (k)")

p_fivecoins

p_sim5coins

p_F <- 
  tufte_bars(fivecoins, "Anzahl_Kopf", "p_cum", sprintf("%.2f", fivecoins$p_cum),
             x_lab = "Anzahl Kopf (k)")


y_lab <- "empirische Verteilungsfunktion F emp."

p_F_emp <-
  tufte_bars(results_count, "Anzahl_Kopf", "prop_cum", sprintf("%.2f", results_count$prop_cum),
             x_lab = "Anzahl Kopf (k)")

p_F

p_F_emp 

ggplot(data.frame(x=0, y = 0), aes(x,y)) +
  #geom_point(size = 5, alpha = .7) +
  scale_y_continuous(limits = c(-1,1), breaks = NULL) +
  scale_x_continuous(breaks = c(0, 50, 100, 150, 200)) +
  annotate("segment", x = 0, xend = 200, y = 0, yend = 0, color = orange, linewidth = trend_linienbreite)  +
  annotate("label", x = 200, y = 0, label = "...") +
  labs(y = "", x = "")

df_bus <- data.frame(x = seq(0, 10, length.out = 500))
df_bus$y <- dunif(df_bus$x, min = 0, max = 10)

df_bus_links <- subset(df_bus, x <= 5)
df_bus_rechts <- subset(df_bus, x >= 5)

ggplot(df_bus, aes(x, y)) +
  geom_area(data = df_bus_links, fill = orange, alpha = .75) +
  geom_area(data = df_bus_rechts, fill = blue, alpha = .75) +
  stat_function(fun = dunif, args = list(min = 0, max = 10)) +
  annotate("label", x = 2.5, y = .05, label = "Pr(0≤X≤5)=50%") +
  annotate("label", x = 7.5, y = 0.1, label = "f(x) = 1/10", color = dunkelgrau, size = 10) +
  ylim(0, 0.13) +
  labs(x = "Wartezeit [min] (x)", y = "Wahrscheinlichkeitsdichte (d)")

p_bus1 <-
  uniform_Plot(0, 10) +
  geom_vline(xintercept = .42, color = himmelblau, linewidth = 1) +
  annotate("label", x = .42, y = .05, hjust = 0, label = "Pr(X=0.42)=?", color = textfarbe(himmelblau), fontface = "bold") +
  annotate("point", x = .42, y = 0, size = 5, color = himmelblau, alpha = .7) +
  annotate("label", x= 5, y = 0.1, label = "f(x) = 1/10", color = dunkelgrau, size = 10) +
  ylim(0, 0.13)

p_bus1

d <- 
  tibble(x=1:10,
         y= 1:10/10) 

ggplot(d, aes(x,y)) +
  geom_point(alpha = .5) +
  geom_line() +
  scale_x_continuous(breaks = 1:10)

library(exams2forms)

quiz_wskt_files <- list(
  "exr/maechtigkeit-anzahl-kopf-schoice/maechtigkeit-anzahl-kopf-schoice.Rmd",
  "exr/vollstaendiges-ereignissystem-schoice/vollstaendiges-ereignissystem-schoice.Rmd",
  "exr/disjunkte-ereignisse-schoice/disjunkte-ereignisse-schoice.Rmd",
  "exr/kolmogorov-axiome-schoice/kolmogorov-axiome-schoice.Rmd",
  "exr/laplace-vs-frequentistisch-schoice/laplace-vs-frequentistisch-schoice.Rmd",
  "exr/bedingte-wahrscheinlichkeit-hintergrundwissen-schoice/bedingte-wahrscheinlichkeit-hintergrundwissen-schoice.Rmd",
  "exr/stetige-zv-dichte-schoice/stetige-zv-dichte-schoice.Rmd",
  "exr/logische-differenz-asymmetrie-schoice/logische-differenz-asymmetrie-schoice.Rmd",
  "exr/elementarereignis-muenzwurf-schoice/elementarereignis-muenzwurf-schoice.Rmd",
  "exr/verteilungsfunktion-wuerfel-schoice/verteilungsfunktion-wuerfel-schoice.Rmd"
)

exams2forms(quiz_wskt_files, n = 1)
