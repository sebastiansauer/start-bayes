library(tidyverse)
library(easystats)
library(nycflights13)

# Population: 10 Zeilen x 12 Spalten mit den Buchstaben A und B (gemeinsam für Animation und PDF-Abbildung)
buchstaben <- c(
  "AAAABAAAAAAA",
  "ABAABABABBAB",
  "AABBAABAAAAA",
  "BAABAAABABAA",
  "BABBBAAAAABA",
  "ABABAAAAAAAB",
  "BBBBABBABAAA",
  "AAAABBAAABAA",
  "ABABBABAAAAA",
  "BBAAAABBAAAA"
)

d_raster <- do.call(rbind, lapply(seq_along(buchstaben), function(i) {
  data.frame(zeile = i, spalte = 1:12, buchstabe = strsplit(buchstaben[i], "")[[1]])
}))

ojs_define(
  raster_df = d_raster,
  grau_dunkel = dunkelgrau,
  grau_mittel = mittelgrau,
  grau_kachel = gitterfarbe,
  grau_hell = hellgrau
)

library(ggplot2)

# gewählte Spalten je Zeile (Stichprobe)
gewaehlt <- list(1:11, c(4, 6, 8), c(2, 4, 8, 9, 11, 12), c(5, 6, 7, 12),
                 c(2, 5, 8, 10), c(1, 4, 6, 11, 12), c(3, 4, 5, 9, 10, 11),
                 c(6, 8, 10, 11, 12), c(7, 8, 11, 12), c(1:5, 8, 10, 11))

d_pop <- do.call(rbind, lapply(seq_along(buchstaben), function(i) {
  data.frame(
    zeile = i, spalte = 1:12,
    buchstabe = strsplit(buchstaben[i], "")[[1]],
    gewaehlt = 1:12 %in% gewaehlt[[i]]
  )
}))

# Grautöne: gewählt = dunkel auf hellgrauer Kachel, nicht gewählt = mittelgrau auf fast weiß
grau <- c(`TRUE` = dunkelgrau, `FALSE` = mittelgrau)
kachel <- c(`TRUE` = gitterfarbe, `FALSE` = scales::alpha(hellgrau, 0.5))

plot_raster <- function(d, nur_gewaehlt_hervorheben) {
  d$status <- if (nur_gewaehlt_hervorheben) as.character(d$gewaehlt) else "TRUE"
  ggplot(d, aes(spalte, -zeile)) +
    geom_tile(aes(fill = status), width = 0.94, height = 0.94) +
    geom_text(aes(label = buchstabe, color = status), size = 7) +
    scale_fill_manual(values = kachel, guide = "none") +
    scale_color_manual(values = grau, guide = "none") +
    coord_equal() +
    theme_leer() +
    labs(
      title = "",
      subtitle = "")
}

plot_raster(d_pop, FALSE)
plot_raster(d_pop, TRUE)

x <- tribble(
    ~Kennwert, ~Stichprobe, ~`Grundgesamtheit (Aussprache)`, ~Schätzwert,
   "Mittelwert", "$\\bar{X}$", "$\\mu$ (mü)" ,      "$\\hat{\\mu}$",
  "Streuung",     "$sd$",      "$\\sigma$ (sigma)", "$\\hat{\\sigma}$",
  "Anteil", "$p$", "$\\pi$ (pi)", "$\\hat{\\pi}$",
  "Korrelation", "$r$", "$\\rho$ (rho)", "$\\hat{\\rho}$" ,
  "Regression", "$b$", "$\\beta$ (beta)", "$\\hat{\\beta}$"

)

knitr::kable(x, escape = FALSE, booktabs = TRUE, format = "simple") 

noten2 <- read.csv("data/noten2.csv")
lm_ali <- lm(y ~ x, data = noten2)

p_toni_regr_b0 <- 
  noten2 |> 
  ggplot(aes(x, y)) +
  geom_point() +
 geom_abline(slope = coef(lm_ali)[2], 
             intercept = coef(lm_ali)[1], color = modelcol, linewidth = trend_linienbreite) +
   scale_x_continuous(breaks = c(20, 40, 60, 80, 100)) +
   labs(x = "Lernzeit [h] (x)",
        y = "Klausurpunkte (y)") +
   referenzlinie(slope = coef(lm_ali)[2], intercept = coef(lm_ali)[1] + c(-5, 5))

p_toni_regr_b0



p_toni_regr_b1 <- 
  noten2 |> 
  ggplot(aes(x, y)) +
  geom_point() +
 geom_abline(slope = coef(lm_ali)[2], intercept = coef(lm_ali)[1], color = dunkelgrau, linewidth = trend_linienbreite) +
   scale_x_continuous(breaks = c(20, 40, 60, 80, 100)) +
   labs(x = "Lernzeit [h] (x)",
        y = "Klausurpunkte (y)") +
   referenzlinie(slope = coef(lm_ali)[2] + c(-0.1, 0.1), intercept = coef(lm_ali)[1])

p_toni_regr_b1


set.seed(42)
stipro1 <- sample_n(flights, size = 100)

set.seed(3141)
stipro2 <- sample_n(flights, size = 100)

set.seed(2718)
stipro3 <- sample_n(flights, size = 100)

# library(nycflights13)
# data(flights)
# 
# stipro1 <- sample_n(flights, size = 100)
# stipro2 <- sample_n(flights, size = 100)
# stipro3 <- sample_n(flights, size = 100)

# Daten fuer die Animation: viele Stichproben (n = 100) aus allen Fluegen,
# je Stichprobe Punkte, Regressionsgerade und 95%-Konfidenzband.
library(tidyverse)
library(nycflights13)
flights_pop <- flights |>
  select(air_time, arr_delay) |>
  drop_na()
lm_pop <- lm(arr_delay ~ air_time, data = flights_pop)

anim_k <- 40
anim_x <- seq(20, 400, length.out = 40)
set.seed(42)
anim_stipros <- map(1:anim_k, \(i) slice_sample(flights_pop, n = 100))

anim_punkte <- map2_dfr(anim_stipros, 1:anim_k, \(d, i) mutate(d, stipro = i))
anim_koef <- map2_dfr(anim_stipros, 1:anim_k, \(d, i) {
  b <- coef(lm(arr_delay ~ air_time, data = d))
  tibble(stipro = i, b0 = b[[1]], b1 = b[[2]])
})
anim_band <- map2_dfr(anim_stipros, 1:anim_k, \(d, i) {
  m <- lm(arr_delay ~ air_time, data = d)
  vh <- predict(m, newdata = tibble(air_time = anim_x), interval = "confidence")
  tibble(stipro = i, x = anim_x, lwr = vh[, "lwr"], upr = vh[, "upr"])
})

ojs_define(
  anim_punkte = anim_punkte,
  anim_koef = anim_koef,
  anim_band = anim_band,
  pop_b0 = coef(lm_pop)[[1]],
  pop_b1 = coef(lm_pop)[[2]],
  farbe_trend = trendfarbe,
  farbe_punkte = dunkelgrau
)

ggplot(stipro1, aes(x = air_time, y = arr_delay)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Flugdauer [min] (air_time)", y = "Verspätung [min] (arr_delay)")

ggplot(stipro2, aes(x = air_time, y = arr_delay)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Flugdauer [min] (air_time)", y = "Verspätung [min] (arr_delay)")

ggplot(stipro3, aes(x = air_time, y = arr_delay)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Flugdauer [min] (air_time)", y = "Verspätung [min] (arr_delay)")

set.seed(42)
d1 <- tibble(
  x = rnorm(50),
  y1 = x + rnorm(50, mean = 0, sd = .5),
)

lm1 <-  lm(y1 ~ x, data = d1)

d1 <-
  d1 |> 
  mutate(pred = predict(lm1)) |> 
  mutate(above_pred = ifelse(y1 > pred, "above", "below"),
         e = resid(lm1),
         e2 = e * 3,
         e3 = ifelse(e > 0, + 2, -2),
         y2 = pred + e2,
         y3 = pred + e3)

ggplot(d1, aes(x, y1)) +
  geom_point() +
  geom_abline(intercept = coef(lm1)[1], slope = coef(lm1)[2], color = dunkelgrau, linewidth = 1) +
  #scale_y_continuous(limits = c(-4, 4)) +
  geom_segment(aes(x = x, xend = x,
                   y = pred, yend = y1),
               color = blue)


ggplot(d1, aes(x, y2)) +
  geom_point() +
  geom_abline(intercept = coef(lm1)[1], slope = coef(lm1)[2], color = dunkelgrau, linewidth = 1) +
 # scale_y_continuous(limits = c(-4, 4)) +
  geom_segment(aes(x = x, xend = x,
                   y = pred, yend = y2),
               color = blue)


# lm3 <- lm(y3 ~ x, data = d1)

ggplot(d1, aes(x, y1)) +
  geom_point(aes(y = y3)) +
  geom_abline(intercept = coef(lm1)[1], slope = coef(lm1)[2], color = dunkelgrau, linewidth = 1) +
 # scale_y_continuous(limits = c(-4, 4)) +
  geom_segment(aes(x = x, xend = x,
                   y = pred, yend = y3),
               color = blue)



model_parameters(lm_ali) |>
  select(1,2,5,6) |>
  print_md()

library(exams2forms)

quiz_populationsinferenz_files <- list(
  "exr/populationsinferenz-definition-schoice/populationsinferenz-definition-schoice.Rmd",
  "exr/inferenz-ungewissheit-notwendig-schoice/inferenz-ungewissheit-notwendig-schoice.Rmd",
  "exr/ungewissheit-beta-sigma-schoice/ungewissheit-beta-sigma-schoice.Rmd",
  "exr/ki-interpretation-bayes-freq-schoice/ki-interpretation-bayes-freq-schoice.Rmd",
  "exr/pwert-interpretation-schoice/pwert-interpretation-schoice.Rmd",
  "exr/signifikanz-stichprobengroesse-schoice/signifikanz-stichprobengroesse-schoice.Rmd",
  "exr/signifikanz-gelman-definition-schoice/signifikanz-gelman-definition-schoice.Rmd",
  "exr/frequentismus-bayes-unterschied-schoice/frequentismus-bayes-unterschied-schoice.Rmd",
  "exr/nullhyp-korrelation-schoice/nullhyp-korrelation-schoice.Rmd",
  "exr/alternativhypothese-definition-schoice/alternativhypothese-definition-schoice.Rmd"
)

exams2forms(quiz_populationsinferenz_files, n = 1)
