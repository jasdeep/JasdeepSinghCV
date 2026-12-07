# Print the entries of a .bib file whose `keywords` field contains any of the
# given keywords. Called from a cell carrying `vitae: bibliography`: the
# printed BibTeX is read by the quarto-vitae curriculum filter and rendered by
# citeproc, so each CV subsection can be one filtered slice of a single file.
print_bib_section <- function(keywords, file = "publications.bib") {
  lines <- readLines(file, encoding = "UTF-8", warn = FALSE)
  lines <- lines[!grepl("^\\s*%", lines)]               # drop % comments
  chunks <- strsplit(paste(lines, collapse = "\n"), "\n(?=@)", perl = TRUE)[[1]]
  chunks <- trimws(chunks[grepl("^\\s*@", chunks)])

  entry_keywords <- function(entry) {
    m <- regmatches(entry, regexpr("keywords\\s*=\\s*\\{[^}]*\\}", entry))
    if (length(m) == 0) return(character())
    trimws(strsplit(sub("^keywords\\s*=\\s*\\{([^}]*)\\}$", "\\1", m), ",")[[1]])
  }

  keep <- vapply(chunks, function(e) any(entry_keywords(e) %in% keywords), logical(1))
  cat(chunks[keep], sep = "\n\n")
}
