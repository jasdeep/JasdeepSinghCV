# CV with Quarto, Awesome CV LaTeX template and Google Sheets

This is a data driven Curriculum Vitae. An R script (`utils/cv_printing_functions.R`) downloads and processes data entries from a Google Sheet (h/t [`{datadrivencv}`](http://nickstrayer.me/datadrivencv/) by Nick Strayer). It is built with [Quarto](https://quarto.org) using the [`quarto-vitae/awesome-cv`](https://github.com/quarto-vitae/awesome-cv) extension (migrated from the original [`{vitae}`](https://pkg.mitchelloharawild.com/vitae)`::`[`{awesomecv}`](https://pkg.mitchelloharawild.com/vitae/reference/awesomecv.html) R Markdown template).
Some design elements have been taken from [`Yet Another Awesome CV`](https://github.com/darwiin/yaac-another-awesome-cv) by Christope Roger. The data download functions are courtesy [Darwin Cubi](https://github.com/DarwinCV/automated-CV)

## Documents

- `JasdeepSinghCV.qmd` — the CV (`format: awesomecv-pdf`)
- `JasdeepSinghCL.qmd` — cover letter for job applications (`format: awesomecv-pdf+letter`)

Publications are listed in `publications.bib` and rendered with citeproc. Each CV subsection picks its entries by the `keywords` field (via `utils/bib_functions.R`), formatted with `apa-cv.csl` (APA CV style, newest first, full names given-name first) and laid out like the CV's brief entries by `entries/bibliography.tex`.

Render any of them with:

```sh
quarto render JasdeepSinghCV.qmd
```

The `_extensions/quarto-vitae/awesomecv` directory is committed so rendering is consistent across machines; it supplies its own `awesome-cv.cls` and fonts.
