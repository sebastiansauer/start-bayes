library(gt)
library(tidyverse)

# source("specifics/modulverlauf-2025-wise.R")
# 
# 
# gt::gt(modulverlauf)
# #
# # |>
# #   gt::cols_width(
# #     1 ~ gt::pct(5),
# #     2 ~ gt::pct(20),
# #     3 ~ gt::pct(20),
# #     4 ~ gt::pct(45)
# #   )

# timetable_file <- "specifics/modulverlauf-2025-wise."
# stopifnot(file.exists(timetable_file))
# source(timetable_file)
# 
# gt::gt(modulverlauf) |>
#   gt::cols_width(
#     1 ~ gt::pct(5),
#     2 ~ gt::pct(20),
#     3 ~ gt::pct(20),
#     4 ~ gt::pct(45)
#   )

# Reihenfolge und Buchteile aus _quarto.yml, Themen aus dem Untertitel der Decks.
# Das Einführungsdeck (slides/index.qmd) gehört zum Orga-Kapitel.
folien_zeile <- function(kapitel, teil) {
  deck <- if (kapitel == "0100-orga.qmd") "index" else tools::file_path_sans_ext(kapitel)
  quelle <- file.path("slides", paste0(deck, ".qmd"))
  if (kapitel == "index.qmd" || !file.exists(quelle)) return(NULL)
  thema <- rmarkdown::yaml_front_matter(quelle)$subtitle
  link <- function(format, endung) {
    sprintf('[%s](slides/%s.%s){target="_blank" aria-label="%s: Folien als %s"}',
            format, deck, endung, thema, format)
  }
  data.frame(Buchteil = teil, Thema = thema,
             HTML = link("HTML", "html"), PDF = link("PDF", "pdf"))
}

folien <- lapply(yaml::read_yaml("_quarto.yml")$book$chapters, function(eintrag) {
  if (is.character(eintrag)) return(folien_zeile(eintrag, "Einstieg"))
  do.call(rbind, lapply(eintrag$chapters, folien_zeile, teil = eintrag$part))
})
folien <- do.call(rbind, folien)
# Buchteil nur in der ersten Zeile des jeweiligen Teils nennen
folien$Buchteil[duplicated(folien$Buchteil)] <- ""

knitr::kable(folien, format = "pipe", row.names = FALSE)

qr <- qrcode::qr_code("https://www.youtube.com/playlist?list=PLRR4REmBgpIEaIyeNBgNGPgmhQJ_T1y8_")

#par(mar = c(0, 0, 0, 0))
plot(qr)
