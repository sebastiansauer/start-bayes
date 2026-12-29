library(tidyverse)
library(ggpubr)  # für Plots

library(gt)
library(patchwork)
#library(faux)
library(openintro)
library(easystats)
library(ggraph)
library(ggrepel)
library(knitr)

source("funs/uniform_plot.R")  # oder "uniformplot.R"????
source("funs/binomial_plot.R")

#
#source: https://dk81.github.io/dkmathstats_site/rmath-uniform-plots.html

uniform_plot(-1, 1)
uniform_plot(0, 3)



d <- tibble(id = 1:5,
         event = c("T", "T", "N", "N", "N"))

p_urn <- 
  ggplot(d) +
  aes(x = id, label = id) +
  annotate("rect", xmin = 0, xmax = 6, ymin = 0, ymax = 2, fill = gitterfarbe) +
  geom_point(size = 10, y = 1, aes(color = event) )+
  geom_text(aes(label = id), y = 1) +
  theme(axis.text = element_blank()) +
  labs(x = "", color = "") +
  scale_colour_gruppen(c(2, 1))

d2 <-
  tibble(id = 1:1e3,
         Treffer = sample(0:1, 1e3, replace = TRUE, prob = c(3/5, 2/5)))  |> 
  mutate(Treffer = ifelse(Treffer == 1, "Treffer", "Niete"))

p_urn2 <-
  ggplot(d2) +
  aes(color = Treffer) +
  geom_jitter(aes(x = 1, y = 1)) +
  scale_colour_gruppen(c(2, 1)) +
  theme_leer()

p_urn2

# dbinom(x = <Anzahl der Treffer>,
#        size = <Anzahl der Würfe>,
#        prob = <Wahrscheinlichkeit eines Treffers>)

p_a = (2/5)^2 * (3/5)^1
p_a

p_a_strich = 3 * p_a
p_a_strich

# Wskt für genau 15 Treffer bei 20 Versuchen mit einer fairen Münze:
dbinom(x = 15, size = 20, prob = .5)

pbinom(q = 15, size = 20, prob = .5)

dbinom(x = 3, size = 3, prob = 1/2)

options(digits = 3)

loesung <- (1/2)^3
loesung

options(digits = 2)

binomial_plot(3, 1/2)

binomial_plot(9, .7)

anzahl_pfade_2_aus_4 <- 
  factorial(4) / (factorial(2) * factorial(4-2))
anzahl_pfade_2_aus_4

choose(4, 2)

choose(5, 2)

anzahl_pfade_2_aus_5 <- 
  factorial(5) / (factorial(2) * factorial(5-2))
anzahl_pfade_2_aus_5

# Define the values of n and k
n <- 5  # Total number of items
k <- 2  # Number of items to choose

# Generate all combinations
combinations <- combn(n, k) |> t() |> as_tibble()

choose(n = 25, k = 11)

dbinom(x = 5, size = 7, prob = .95)

p_5 <- dbinom(x = 5, size = 7, prob = .95)
p_6 <- dbinom(x = 6, size = 7, prob = .95)
p_7 <- dbinom(x = 7, size = 7, prob = .95)

p_5
p_6
p_7

p_mind_5 <- p_5 + p_6 + p_7

p_mind_5

p_weniger_als_4 <- 1 - p_mind_5
p_weniger_als_4

font_size <- 6

ps <- dbinom(x = 0:7, size = 7, prob = .95)

ps_df <-
  tibble(Lüfterzahl = 0:7,
         Pr = ps,
         Pr_log = log(ps, base = 2))

ps_df |> 
  tufte_bars("Lüfterzahl", "Pr", sprintf("%.3f", ps_df$Pr), x_lab = "Lüfterzahl (k)")


pbinom(q = 4, size = 7, prob = .95)  # höchstens 4 Lüfter laufen, Ausfall der Kühlung

df <- data.frame(x = seq(-4, 4, length.out = 500))
df$y <- dnorm(df$x)

# Separate shading regions
df_left  <- subset(df, x <= 0) 
df_right <- subset(df, x >= 0)

ggplot(df, aes(x, y)) +
  geom_area(data = df_left, aes(x, y), fill = hellgrau) +
  geom_area(data = df_right, aes(x, y), fill = gitterfarbe) +
  #geom_line(size = 1) +
  ohne_y_achse() +
  scale_x_continuous(limits = c(0, 4))


df <- data.frame(x = seq(0, 4, length.out = 500))
df$y_halfnorm <- dnorm(df$x) * 2       # Half-normal density
df$y_exp <- dexp(df$x, rate = 1)       # Exponential density (λ = 1)

ggplot(df, aes(x)) +
  # Filled areas
  geom_area(aes(y = y_halfnorm), fill = orange, alpha = 0.4) +
  geom_area(aes(y = y_exp), fill = blue, alpha = 0.4) +
  # Curves
  geom_line(aes(y = y_halfnorm), color = orange, linewidth = trend_linienbreite) +
  geom_line(aes(y = y_exp), color = blue, linewidth = trend_linienbreite) +
  # Labels
  annotate("label", x = 3.2, y = dnorm(3.2) * 2 + 0.02,
           label = "Halbe Normal", color = textfarbe(orange), fontface = "bold", hjust = 0) +
  annotate("label", x = 2.5, y = dexp(2.5, rate = 1) + 0.02,
           label = "Exponenzial", color = textfarbe(blue), fontface = "bold", hjust = 0) +
  # Theme adjustments
  ohne_y_achse() +
  scale_x_continuous(limits = c(0, 4))


# # Set the rate parameter for the exponential distribution
# rate <- 1
# 
# # Create a data frame for the exponential distribution
# x_vals <- seq(0, 5, by = 0.01) # X-axis range
# y_vals <- dexp(x_vals, rate = rate) # Density values
# data <- data.frame(x = x_vals, y = y_vals)
# 
# ggplot(data, aes(x = x, y = y)) +
#   geom_line(color = orange, linewidth = trend_linienbreite) +
#   tufte_aus() +
#   # Add emojis as text annotations
#   annotate("text", x = 0, y = 0, label = "🌳", size = 12, vjust = 0) +
#   annotate("text", x = 1, y = 0, label = "🍎", size = 6, vjust = 0) +
#   annotate("text", x = 2, y = 0, label = "🍎", size = 6, vjust = 0) +
#   annotate("text", x = 3, y = 0, label = "🍎", size = 6, vjust = 0)
# 
# 

gg_exp <- function(r, max_x = NULL, probs = c(0.05, .25, .50, .75, .95)) {

  # X-Achse an das jeweilige lambda anpassen (statt einer für alle
  # Panels fixen Obergrenze), damit die Perzentil-Labels nicht bei
  # kleinem lambda (= große Streuung) links zusammengequetscht werden:
  # 50% Puffer über dem größten angeforderten Quantil.
  if (is.null(max_x)) {
    max_x <- qexp(max(probs), rate = r) * 1.5
  }

  d_qs <-
    tibble(
      prob = probs,
      q = qexp(prob, rate = r)
    )

  med_exp <- sprintf("%.2f", log(2) / r)

  p <-
    ggplot(NULL, aes(c(0, max_x))) +
    geom_area(stat = "function",
              fun = dexp,
              args = list(rate = r))  +
    labs(title = paste0("Exp(", r, ")"),
         x = expression("Streuungsparameter (" * sigma * ")"),
         y = "Wahrscheinlichkeitsdichte (d)",
         caption = paste0("Median (Md): ", med_exp)) +
    geom_vline(data = d_qs,
             aes(xintercept = q)) +
    geom_label_repel(data = d_qs,
             aes(x = q,
                 label = sprintf("%.2f", prob),
                 y = prob),
             size = 5,
             direction = "x",
             seed = 42) +
    ohne_y_achse() +
    theme(plot.margin = margin(2, 4, 2, 4))

}

ojs_define(farbe_flaeche = mittelgrau)

gg_exp(r = 2) + labs(subtitle = "lambda = 2")
gg_exp(r = 1) + labs(subtitle = "lambda = 1")
gg_exp(r = 1/2) + labs(subtitle = "lambda = 1/2")
gg_exp(r = 1/4) + labs(subtitle = "lambda = 1/4")
gg_exp(r = 1/8) + labs(subtitle = "lambda = 1/8")

qexp(p = c(0.025, .975), rate = 1/8)

d_exp <- 
  tibble(
    lambda = c(100, 50, 25, 10, 8, 4, 2, 1, 1/2, 1/4, 1/8, 1/10, 1/25, 1/50, 1/100),
    p50 = qexp(p = .5, rate = lambda),
    p95 = qexp(p = .95, rate = lambda))

d_exp |> knitr::kable(col.names = c("lambda ($\\lambda$)", "p50", "p95"))

library(exams2forms)

quiz_verteilungen_files <- list(
  "exr/gleichverteilung-dichte-schoice/gleichverteilung-dichte-schoice.Rmd",
  "exr/gleichverteilung-eigenschaften-schoice/gleichverteilung-eigenschaften-schoice.Rmd",
  "exr/binomialkoeffizient-ausschuss-schoice/binomialkoeffizient-ausschuss-schoice.Rmd",
  "exr/binomialverteilung-callcenter-schoice/binomialverteilung-callcenter-schoice.Rmd",
  "exr/binomialverteilung-serverfarm-schoice/binomialverteilung-serverfarm-schoice.Rmd",
  "exr/halbe-normalverteilung-eigenschaften-schoice/halbe-normalverteilung-eigenschaften-schoice.Rmd",
  "exr/exponentialverteilung-eigenschaften-schoice/exponentialverteilung-eigenschaften-schoice.Rmd",
  "exr/exponentialverteilung-mittelwert-schoice/exponentialverteilung-mittelwert-schoice.Rmd",
  "exr/binomialverteilung-symmetrie-schoice/binomialverteilung-symmetrie-schoice.Rmd",
  "exr/binomialverteilung-marketing-schoice/binomialverteilung-marketing-schoice.Rmd"
)

exams2forms(quiz_verteilungen_files, n = 1)
