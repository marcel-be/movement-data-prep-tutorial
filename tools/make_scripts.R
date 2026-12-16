# =============================================================================
# make_scripts.R – create the plain R scripts in scripts/ from the chapters
# =============================================================================
# Run this after changing a chapter (from the project folder):
# Rscript tools/make_scripts.R
#
# For every chapter (0X-*.qmd) with R code, a script scripts/0X-*.R is written:
# - headings of the chapter become RStudio sections ("# Title ----"), so they
# appear in the document outline and can be folded;
# - the R code is copied without the Quarto chunk options ("#| ...");
# - code that is not run in the tutorial ("eval: false", e.g. downloads that
# need a login) is commented out and marked with "NOT RUN".
# The explanations stay in the tutorial; the scripts only contain the code.

tutorial_url <- "https://marcel-be.github.io/movement-data-prep-tutorial/"

qmd_to_script <- function(qmd) {
  lines <- readLines(qmd, warn = FALSE, encoding = "UTF-8")
  out <- character(0)
  in_r <- FALSE; in_other <- FALSE; eval_false <- FALSE; chunk <- character(0)

  for (ln in lines) {
    if (!in_r && !in_other && grepl("^```\\{r", ln)) {           # start of R chunk
      in_r <- TRUE; eval_false <- FALSE; chunk <- character(0); next
    }
    if (!in_r && !in_other && grepl("^```", ln)) {               # other code block
      in_other <- TRUE; next
    }
    if (in_other) { if (grepl("^```\\s*$", ln)) in_other <- FALSE; next }

    if (in_r) {
      if (grepl("^```\\s*$", ln)) {                               # end of R chunk
        in_r <- FALSE
        while (length(chunk) && !nzchar(trimws(chunk[1]))) chunk <- chunk[-1]
        if (eval_false) {
          out <- c(out,
                   "# NOT RUN in the tutorial (example only, or needs a login or a long download).",
                   "# To run it, remove the '# ' at the start of the following lines.",
                   ifelse(nzchar(chunk), paste0("# ", chunk), "#"))
        } else {
          out <- c(out, chunk)
        }
        out <- c(out, "")
        next
      }
      if (grepl("^#\\|", ln)) {                                   # chunk option
        if (grepl("^#\\|\\s*eval:\\s*false", ln)) eval_false <- TRUE
        next
      }
      chunk <- c(chunk, ln)
      next
    }

    # Markdown text: keep only headings
    h <- regmatches(ln, regexec("^(#{1,3})\\s+(.*)$", ln))[[1]]
    if (length(h)) {
      level <- nchar(h[2])
      title <- sub("\\s*\\{[^}]*\\}\\s*$", "", h[3])   # drop Quarto anchors {#sec-...}
      title <- gsub("[`*]", "", title)
      out <- c(out, "",
               switch(level,
                      c(strrep("#", 79), paste("#", title, "===="), strrep("#", 79)),
                      paste0("# ", title, " ", strrep("-", max(4, 75 - nchar(title)))),
                      paste0("## ", title, " ----")),
               "")
    }
  }
  out <- gsub("\\n{3,}", "\n\n", paste(out, collapse = "\n"))
  strsplit(out, "\n", fixed = TRUE)[[1]]
}

chapters <- list.files(".", pattern = "^0[0-9]-.*\\.qmd$")
if (!dir.exists("scripts")) dir.create("scripts")

for (ch in chapters) {
  if (!any(grepl("^```\\{r", readLines(ch, warn = FALSE)))) next   # no R code
  out_file <- file.path("scripts", sub("\\.qmd$", ".R", ch))
  header <- c(
    paste0("# Script version of the chapter '", ch, "'"),
    paste0("# Explanations for every step: ", tutorial_url),
    "#",
    "# How to use: open the project (.Rproj) in RStudio, then run this script",
    "# line by line (Ctrl+Enter) or completely (Ctrl+Shift+S).",
    "# The outline button (top right of the editor) shows all sections.",
    "#",
    "# Run this script inside the downloaded project: it needs config.R, the",
    "# functions in R/ and the results of the previous chapters.",
    "# Package versions: see renv.lock; install them with renv::restore()",
    "# (chapter 1, 'R packages').",
    "#",
    "# Note: this file is created from the chapter by tools/make_scripts.R.",
    "# You can change it freely for your own tests, but your changes are",
    "# overwritten when the scripts are created again. Keep a copy under",
    "# another name if you want to keep your changes.")
  body <- qmd_to_script(ch)
  # remove repeated empty lines
  body <- body[!(body == "" & c(FALSE, head(body, -1) == ""))]
  writeLines(c(header, body), out_file, useBytes = TRUE)
  message("Written: ", out_file)
}
