# Estrae il codice R dei capitoli della Parte II in un file .R per capitolo,
# scaricabile dalla versione HTML del libro. Il file .qmd resta l'unica fonte:
# questo script viene eseguito automaticamente prima di ogni render
# (project: pre-render in _quarto.yml) e può essere lanciato anche a mano
# dalla cartella principale del progetto con: Rscript R/estrai-codice.R
#
# Regole:
# - tutti i blocchi {r} vengono inclusi, nell'ordine del testo, tranne quelli
#   con "#| purl: false" (ad esempio le opzioni di knitr usate solo dal libro);
# - le righe di opzioni "#|" vengono tolte;
# - i titoli (## / ### / ####) del .qmd diventano sezioni di RStudio
#   ("# Titolo ----"), visibili nel pannello Outline; i titoli "In R" e
#   quelli senza codice vengono saltati;
# - i blocchi dentro commenti HTML (<!-- ... -->) vengono ignorati.

input_dir  <- file.path("chapters", "Parte-II")
output_dir <- file.path(input_dir, "codice")

extract_code <- function(qmd_file) {
  lines <- readLines(qmd_file, encoding = "UTF-8", warn = FALSE)

  out <- character()
  pending <- list()          # titoli ancora senza codice (livello, testo)
  in_chunk <- FALSE
  in_comment <- FALSE
  div_depth <- 0
  chunk <- character()
  chunk_purl <- TRUE

  for (line in lines) {
    if (!in_chunk) {
      # commenti HTML (anche su più righe)
      if (in_comment) {
        if (grepl("-->", line, fixed = TRUE)) in_comment <- FALSE
        next
      }
      if (grepl("^\\s*<!--", line) && !grepl("-->", line, fixed = TRUE)) {
        in_comment <- TRUE
        next
      }
      # blocchi ::: (callout, content-visible...): i titoli al loro interno
      # (ad esempio "Capitolo in bozza") non sono paragrafi del testo
      if (grepl("^:::+\\s*\\S", line)) { div_depth <- div_depth + 1; next }
      if (grepl("^:::+\\s*$", line))   { div_depth <- max(0, div_depth - 1); next }
      # titoli
      if (div_depth == 0 && grepl("^#{1,4} ", line)) {
        level <- nchar(sub("^(#+).*", "\\1", line))
        title <- sub("^#+\\s+", "", line)
        title <- trimws(sub("\\s*\\{[^}]*\\}\\s*$", "", title))   # toglie {#id}
        if (title == "In R") next
        if (level == 1) next                                    # titolo del capitolo (già nell'intestazione)
        # i titoli in attesa di livello uguale o inferiore non hanno codice
        pending <- Filter(function(h) h$level < level, pending)
        pending[[length(pending) + 1]] <- list(level = level, title = title)
        next
      }
      # inizio di un blocco di codice R
      if (grepl("^```\\{r", line)) {
        in_chunk <- TRUE
        chunk <- character()
        chunk_purl <- TRUE
      }
      next
    }

    # dentro un blocco di codice
    if (grepl("^```\\s*$", line)) {
      in_chunk <- FALSE
      if (chunk_purl && length(chunk) > 0) {
        # scrive i titoli in attesa come sezioni di RStudio
        for (h in pending) {
          hashes <- strrep("#", max(1, h$level - 1))
          out <- c(out, "", "", paste0(hashes, " ", h$title, " ----"))
        }
        pending <- list()
        # toglie le righe vuote iniziali e finali del blocco
        keep <- which(nzchar(trimws(chunk)))
        chunk <- chunk[min(keep):max(keep)]
        out <- c(out, "", chunk)
      }
      next
    }
    if (grepl("^#\\|", line)) {
      if (grepl("^#\\|\\s*purl:\\s*false", line)) chunk_purl <- FALSE
      next
    }
    chunk <- c(chunk, line)
  }

  header <- c(
    paste0("# Codice R del capitolo \"", sub("^# ", "", sub("\\s*\\{.*$", "", lines[grepl("^# ", lines)][1])), "\""),
    "# Oltre i punteggi - Parte II, Approfondimenti tecnici",
    "# https://giorgioarcara.github.io/oip-book",
    "#",
    paste0("# File generato automaticamente da ", qmd_file, ": non modificarlo"),
    "# a mano. Le sezioni (\"# Titolo ----\") seguono i paragrafi del testo e",
    "# sono navigabili in RStudio dal pannello Outline."
  )
  c(header, out, "")
}

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
qmd_files <- list.files(input_dir, pattern = "\\.qmd$", full.names = TRUE)
for (qmd_file in qmd_files) {
  out_file <- file.path(output_dir, sub("\\.qmd$", ".R", basename(qmd_file)))
  writeLines(extract_code(qmd_file), out_file, useBytes = TRUE)
}
