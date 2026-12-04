# Build assets/flora_references.csv: the reference lists printed in the local
# FPM / TFSS PDFs, one row per cited work, so secondary sources are copied from
# the flora rather than recalled. Family treatments cite inline and print no
# list; the lists are in the volume-level chapters (Conspectus, History,
# Conservation, TFSS Background, Biogeography). The Conspectus list is the one
# behind the "Reference: Holttum (1963b)" lines of FPM fern genera.
#
# Use: source(".github/skills/extract-traits-from-floras-my/scripts/flora_references.R")
#      flora_build_references()
# Run from the repository root after downloading PDFs (flora_fetch()).

suppressPackageStartupMessages(library(tidyverse))

.flora_ref_heading_re <- regex(
  "^\\s*(references|literature( cited)?|bibliography)\\s*$",
  ignore_case = TRUE
)
# An entry opens with "Surname, I.", a corporate author in capitals ("IUCN"),
# or "Name. 1958." ("Ding Hou.", "Anon."), and gives its year on that line
# ("Gobbett, D.J. & C.S. Hutchinson (eds.). 1973.") or, after a long author
# list, on the next. Editor lines inside an entry ("Kiew, R.C.K. Chung, ...
# (eds.). Flora of") carry no year.
.flora_ref_author_re <- paste0(
  "^(\\p{Lu}[\\p{L}'’-]+( (van|de|der|den|von|du|da))*",
  "( \\p{Lu}[\\p{L}'’-]+)?, \\p{Lu}|\\p{Lu}{2,}\\b|",
  "\\p{Lu}\\p{L}+ \\p{Lu}\\.(\\p{Lu}\\.)*,|",
  "\\p{Lu}\\p{L}+( (and|of|\\p{Lu}\\p{L}+)){0,6}\\. (\\(|(1[6-9]|20)\\d\\d))"
)
.flora_ref_year_re <- "\\b(1[6-9]|20)\\d\\d[a-z]?([.,)]| \\p{Lu})|\\(undated\\)"

# Split reference-list lines (heading and earlier lines already removed) into
# entries. Page numbers, single letters and running heads in capitals (two or
# more words, so "XLIII-LI." page ranges stay) are dropped; an appendix after
# the list ends it.
.flora_ref_split <- function(lines, pages) {
  lines <- str_squish(lines)
  keep <- lines != "" &
    !str_detect(lines, "^([0-9ivxlc]+|\\p{L})$") &
    !(str_detect(lines, " ") & !str_detect(lines, "\\p{Ll}"))
  lines <- lines[keep]
  pages <- pages[keep]
  end <- which(str_detect(lines, "^Appendix\\b"))
  if (length(end) > 0) {
    lines <- lines[seq_len(end[1] - 1)]
    pages <- pages[seq_len(end[1] - 1)]
  }
  author <- str_detect(lines, .flora_ref_author_re)
  nxt <- lead(lines, default = "")
  start <- author &
    (str_detect(lines, .flora_ref_year_re) |
      (!str_detect(lines, "\\(eds?\\.") &
        str_count(lines, "\\p{Lu}[\\p{L}'’-]+, \\p{Lu}\\.") >= 2 &
        str_detect(str_sub(nxt, 1, 40), .flora_ref_year_re)))
  # A line ending in "&" or "," continues an author list.
  start <- start & !str_detect(dplyr::lag(lines, default = ""), "[&,]$")
  start[1] <- TRUE
  id <- cumsum(start)
  tibble(id = id, line = lines, pdf_page = pages) |>
    summarise(
      citation = str_squish(str_replace_all(
        paste(line, collapse = " "),
        "(\\p{Ll})- (\\p{Ll})",
        "\\1\\2"
      )),
      pdf_page = first(pdf_page),
      .by = id
    ) |>
    mutate(
      author = str_extract(citation, "^[^,.(]+?(?=[,.(]| (1[6-9]|20)\\d\\d)"),
      year = str_extract(citation, "\\b(1[6-9]|20)\\d\\d[a-z]?\\b"),
      year = if_else(
        str_detect(citation, "^[^,]*\\(undated\\)"),
        "undated",
        year
      ),
      key = paste0(
        str_remove_all(
          stringi::stri_trans_general(author, "Latin-ASCII"),
          "[^A-Za-z]"
        ),
        "_",
        year
      )
    ) |>
    select(key, author, year, citation, pdf_page)
}

flora_build_references <- function(
  pdf_dir = "inst/extdata/myflora/pdf",
  out = ".github/skills/extract-traits-from-floras-my/assets/flora_references.csv"
) {
  meta <- read_csv(
    ".github/skills/extract-traits-from-floras-my/assets/myflora_metadata.csv",
    show_col_types = FALSE
  )
  files <- list.files(pdf_dir, "\\.pdf$", recursive = TRUE, full.names = TRUE)
  # A partial PDF set would drop the other PDFs' references from `out`
  if (file.exists(out)) {
    have <- paste0(
      "pdf/",
      str_extract(normalizePath(files, "/"), "(FPM|TFSS)/[^/]+$")
    )
    lost <- setdiff(read_csv(out, show_col_types = FALSE)$filename, have)
    if (length(lost)) {
      stop(
        "PDFs listed in ",
        out,
        " are missing from ",
        pdf_dir,
        " (run flora_fetch()): ",
        paste(lost, collapse = ", ")
      )
    }
  }
  refs <- map(files, function(f) {
    txt <- pdftools::pdf_text(f)
    pg <- map(txt, \(p) str_split_1(p, "\n"))
    at <- map(pg, \(l) which(str_detect(l, .flora_ref_heading_re)))
    p0 <- which(lengths(at) > 0)
    if (length(p0) == 0) {
      return(NULL)
    }
    # Use the last heading: a "References" line early in a chapter is prose.
    p0 <- max(p0)
    l0 <- max(at[[p0]])
    lines <- c(pg[[p0]][-seq_len(l0)], unlist(pg[-seq_len(p0)]))
    pages <- c(
      rep(p0, length(pg[[p0]]) - l0),
      rep(seq_along(pg)[-seq_len(p0)], lengths(pg[-seq_len(p0)]))
    )
    rel <- paste0(
      "pdf/",
      str_extract(normalizePath(f, "/"), "(FPM|TFSS)/[^/]+$")
    )
    m <- meta[match(rel, meta$filename), ]
    .flora_ref_split(lines, pages) |>
      mutate(
        filename = rel,
        chapter = m$family,
        flora = m$flora,
        volume = m$volume,
        chapter_authors = m$authors,
        chapter_year = m$year
      )
  }) |>
    list_rbind()
  write_csv(refs, out, na = "")
  message(nrow(refs), " references from ", n_distinct(refs$filename), " PDFs")
  invisible(refs)
}
