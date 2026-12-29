# Zieht den R-Code aller Kapitel (NNNN-*.qmd) heraus und schreibt ihn nach
# R-code-for-all-chapters/, eine R-Datei je Kapitel. Per {{< include ... >}}
# eingebundene Dateien werden dabei aufgelöst. R-Dateien ohne zugehöriges
# Kapitel (umbenannt oder gelöscht) werden entfernt. Chunks mit eval = FALSE
# stehen auskommentiert (##) in der Ausgabe.
#
# Aufruf im Projektordner:
#   Rscript -e 'source("funs/write_r_code_to_files.R"); write_r_code_to_files()'

# Ersetzt include-Zeilen durch den Inhalt der eingebundenen Datei
# (Pfade relativ zum Projektordner).
resolve_includes <- function(lines) {
  include_pattern <- "^\\s*\\{\\{<\\s*include\\s+(\\S+)\\s*>\\}\\}\\s*$"
  resolved <- lapply(lines, function(line) {
    if (!grepl(include_pattern, line)) return(line)
    resolve_includes(readLines(sub(include_pattern, "\\1", line), warn = FALSE))
  })
  unlist(resolved)
}

# Entfernt Chunks anderer Sprachen (ojs, mermaid, ...); purl() würde sie sonst
# als auskommentierten Text übernehmen.
drop_non_r_chunks <- function(lines) {
  keep <- rep(TRUE, length(lines))
  closing_fence <- NULL
  for (i in seq_along(lines)) {
    if (!is.null(closing_fence)) {
      keep[i] <- FALSE
      if (grepl(closing_fence, lines[i])) closing_fence <- NULL
    } else if (grepl("^\\s*```+\\s*\\{[a-zA-Z]", lines[i]) &&
               !grepl("^\\s*```+\\s*\\{[rR][ ,}]", lines[i])) {
      keep[i] <- FALSE
      fence <- sub("^\\s*(```+).*$", "\\1", lines[i])
      closing_fence <- paste0("^\\s*", fence, "\\s*$")
    }
  }
  lines[keep]
}

write_r_code_to_files <- function(path_to_qmd_files = ".",
                                  pattern = "^\\d{4}-.*\\.qmd$",
                                  output_path = "R-code-for-all-chapters") {

  qmd_files <- list.files(path = path_to_qmd_files, pattern = pattern)
  if (length(qmd_files) == 0) stop("Keine Kapiteldateien gefunden.")
  r_files <- sub("\\.qmd$", ".R", qmd_files)

  for (i in seq_along(qmd_files)) {
    lines <- readLines(file.path(path_to_qmd_files, qmd_files[i]), warn = FALSE)
    code <- knitr::purl(text = drop_non_r_chunks(resolve_includes(lines)),
                        documentation = 0, quiet = TRUE)
    writeLines(code, file.path(output_path, r_files[i]))
  }

  outdated <- setdiff(list.files(output_path, pattern = "\\.R$"), r_files)
  file.remove(file.path(output_path, outdated))

  message(length(r_files), " Dateien geschrieben, ",
          length(outdated), " veraltete entfernt.")
  invisible(file.path(output_path, r_files))
}
