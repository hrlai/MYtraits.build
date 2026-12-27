# Source-text helpers for FPM / TFSS treatments: decide whether a PDF text layer
# can be trusted, render pages for hand transcription, read a transcription, and
# check a transcription against the PDF's text layer.
#
# Use: source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
# Run from the repository root. Sources live in inst/extdata/myflora/pdf/FPM and
# inst/extdata/myflora/pdf/TFSS.

suppressPackageStartupMessages(library(tidyverse))
# The project .Rprofile attaches traits.build (and so dplyr) before stats, so
# stats::filter and stats::lag would otherwise mask the dplyr verbs.
filter <- dplyr::filter
lag <- dplyr::lag
source(".github/skills/extract-traits-from-floras-my/scripts/flora_fetch.R")

# `text_layer` comes from assets/myflora_metadata.csv (built from page images
# and text by a script not in the repository; add rows by hand): scanned_ocr
# means page scans carrying an OCR layer; NA means the PDF is not listed, so
# inspect a few page images. Producer metadata does not tell the two apart:
# Acrobat Pro DC wrote both. Most TFSS authors typed "x" for the multiplication
# sign, so n_x_times is not an OCR sign. bad_glyphs counts characters the layer
# could not map (U+FFFD, private use), common with unembedded fonts, plus the
# dot operator U+22C5 that a Symbol font gave for the multiplication sign
# (Adema_1996), and the Greek question mark U+037E printed for every ";" in
# four TFSS PDFs (Ashton_2004; flora_read_pdf_lines() converts it), and C0
# control characters other than tab and line breaks: TFSS vol. 7
# (Sterculiaceae, Myrtaceae, Lamiaceae) prints every multiplication sign as
# U+0001, or U+0003 in italic sizes (Wilkie_2011, Ashton_2011;
# flora_read_pdf_lines() converts them inside sizes).
.flora_bad_glyph_re <- "[\ufffd\ue000-\uf8ff\u22c5\u037e\u0001-\u0008\u000b\u000c\u000e-\u001f]"

flora_pdf_check <- function(file) {
  info <- pdftools::pdf_info(file)
  txt <- pdftools::pdf_text(file)
  all <- paste(txt, collapse = "\n")
  meta <- read_csv(
    ".github/skills/extract-traits-from-floras-my/assets/myflora_metadata.csv",
    show_col_types = FALSE
  )
  key <- str_extract(normalizePath(file, "/"), "(FPM|TFSS)/[^/]+$")
  tibble(
    file = basename(file),
    text_layer = meta$text_layer[match(paste0("pdf/", key), meta$filename)],
    pages = info$pages,
    creator = info$keys$Creator %||% NA_character_,
    producer = info$keys$Producer %||% NA_character_,
    chars_per_page = round(mean(nchar(txt))),
    n_endash = str_count(all, "\u2013"),
    n_times = str_count(all, "\u00d7"),
    n_x_times = str_count(all, "\\d\\s?x\\s?\\d"),
    n_bad_glyphs = str_count(all, .flora_bad_glyph_re),
    # "(0.5}-1", "(--6)", "fig.I", "lJy"
    n_ocr_suspects = str_count(
      all,
      "\\d[}\\]]|\\(--\\d|\\bfig\\.[Il]|\\b[lI]J[a-z]\\b"
    )
  )
}

# Born-digital PDFs: the pages in `pages` worth an image look. Flags pages with
# little text (a plate, or text set as a picture), no stand-alone printed page
# number or an offset unlike the treatment's usual one, or unmapped glyphs.
# Returns flagged pages only; none means no image check is needed for these
# reasons.
flora_layer_flags <- function(file, pages = NULL, min_chars = 500) {
  txt <- pdftools::pdf_text(file)
  pages <- pages %||% seq_along(txt)
  d <- tibble(pdf_page = pages, text = txt[pages]) |>
    mutate(
      chars = nchar(str_remove_all(text, "\\s")),
      printed_page = map_int(text, \(t) {
        l <- str_squish(str_split_1(t, "\n"))
        n <- l[str_detect(l, "^\\d{1,3}$")]
        if (length(n)) as.integer(last(n)) else NA_integer_
      }),
      offset = printed_page - pdf_page,
      bad_glyphs = str_count(text, .flora_bad_glyph_re)
    )
  usual <- if (all(is.na(d$offset))) {
    NA_integer_
  } else {
    as.integer(names(which.max(table(d$offset))))
  }
  d |>
    mutate(
      low_text = chars < min_chars,
      odd_page_number = coalesce(offset != usual, TRUE)
    ) |>
    filter(low_text | odd_page_number | bad_glyphs > 0) |>
    select(pdf_page, printed_page, chars, bad_glyphs, low_text, odd_page_number)
}

# Render pdf pages to PNG: the full page (read this by default) plus top and
# bottom halves (read these only where the type is too small on the full page). `outdir` must be outside the tracked tree
# (for example a scratch folder); nothing is deleted.
flora_render_pages <- function(file, pages, outdir, dpi = 220) {
  dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
  full <- file.path(outdir, sprintf("p%02d_full.png", pages))
  # pdftools expands this template once for each requested PDF page.
  full_template <- file.path(outdir, "p%02d_full.%s")
  pdftools::pdf_convert(
    file,
    pages = pages,
    dpi = dpi,
    filenames = full_template,
    verbose = FALSE
  )
  for (f in full) {
    img <- magick::image_read(f)
    h <- magick::image_info(img)$height
    w <- magick::image_info(img)$width
    magick::image_write(
      magick::image_crop(
        img,
        magick::geometry_area(w, ceiling(h / 2) + 40, 0, 0)
      ),
      sub("_full", "_top", f)
    )
    magick::image_write(
      magick::image_crop(
        img,
        magick::geometry_area(w, ceiling(h / 2) + 40, 0, floor(h / 2) - 40)
      ),
      sub("_full", "_bottom", f)
    )
  }
  invisible(sub("_full", "_top", full))
}

# Transcription format (raw/<Family>_transcription.txt): "#" comment lines, one
# paragraph per line, blank lines kept, "@page <pdf page> <printed page>" at
# every page turn. Verbatim text with true en dashes and x signs. Correct
# image-checked headings and page markers here before segmentation; record
# source repairs in raw/source_fixes.csv and apply them to parsed text.
flora_read_transcription <- function(file) {
  tx <- read_lines(file)
  tx <- tx[!str_detect(tx, "^#")]
  is_page <- str_detect(tx, "^@page ")
  if (!isTRUE(is_page[1])) {
    stop(file, ": the first non-comment line must be an @page marker")
  }
  pg_id <- cumsum(is_page)
  pg_tab <- str_match(tx[is_page], "^@page (\\d+) (\\d+)$")
  bad <- is.na(pg_tab[, 1])
  if (any(bad)) {
    stop(
      file,
      ": @page needs a PDF page and a printed page: ",
      paste(tx[is_page][bad], collapse = "; ")
    )
  }
  tibble(
    pdf_page = as.integer(pg_tab[pg_id, 2]),
    printed_page = as.integer(pg_tab[pg_id, 3]),
    t = str_squish(tx)
  )[!is_page, ] |>
    mutate(line = row_number(), indent = 0L, drop = FALSE)
}

# pdftools::pdf_text(file), cached in `cache_dir` (git-ignored) under the
# PDF's MD5 checksum, so a changed PDF is read again, never served stale text.
# The cache is written by rename, so parallel builds never read a half file.
flora_pdf_text <- function(file, cache_dir = "inst/extdata/myflora/text") {
  stopifnot(file.exists(file))
  cache <- file.path(cache_dir, paste0(unname(tools::md5sum(file)), ".rds"))
  if (file.exists(cache)) {
    return(readRDS(cache))
  }
  txt <- pdftools::pdf_text(file)
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  tmp <- tempfile(tmpdir = cache_dir)
  saveRDS(txt, tmp)
  file.rename(tmp, cache)
  txt
}

# Born-digital PDFs only. Returns one row per text line with pdf page, printed
# page (last stand-alone number on the page) and a `drop` flag for running
# heads, bare page numbers, map / figure captions (to the next blank line) and
# caption fragments printed beside maps. `drop_pages` are PDF page numbers to
# drop whole: figure plates whose only text is a running head (sometimes
# garbled) and stray characters. Four TFSS PDFs (Cunoniaceae,
# Dipterocarpaceae, Hernandiaceae, Thymelaeaceae) print every ";" as U+037E
# (Greek question mark), read here as ";" so pieces split (Ashton_2004).
# The private-use U+F020 that Anacardiaceae (TFSS) prints after many "x"
# signs carries no text and is read as a space (Kochummen_1996).
# They also print every hyphen as U+00AD: pass `soft_hyphen = "-"`. Elsewhere
# U+00AD is an invisible break point ("out-side", Coode_2018), so it is kept
# by default and later removed by flora_norm().
# TFSS vol. 7 prints every multiplication sign as U+0001 (Wilkie_2011). It is
# read as one only between the numbers of a size: Lamiaceae also uses U+0001
# for the superscript 1 of its author lines, and the front matter for an em
# dash (page images, Myrtaceae pdf 3 and 15, Lamiaceae pdf 8). Italic sizes
# print it as U+0003 ("1.5–9 U+0003 0.5–5 cm", Myrtaceae pdf 18), which is
# also the "1/2" of "2 1/2x as long" in the keys; it is read as "×" only when
# spaced between numbers (Ashton_2011).
flora_read_pdf_lines <- function(
  file,
  first_line_re,
  last_pdf_page = Inf,
  running_head_re = NULL,
  caption_re = "^(Map \\d+|Figure \\d+( \\(continued\\))?)\\.",
  side_caption_re = "^(subsp|var)\\. [a-z]+.*\\.$|\\(\\)",
  side_indent = 30,
  drop_pages = NULL,
  soft_hyphen = NULL
) {
  # warns if the PDF is not the one pinned in myflora_metadata.csv
  flora_md5_check(file)
  pg <- flora_pdf_text(file) |>
    str_replace_all("\\x{037E}", ";") |>
    str_replace_all("([\\d)]\\s*)\\x{0001}(?=\\s*[\\d(])", "\\1\u00d7") |>
    str_replace_all("([\\d)]\\s+)\\x{0003}(?=\\s+[\\d(])", "\\1\u00d7") |>
    str_replace_all("\\x{F020}", " ")
  if (!is.null(soft_hyphen)) {
    pg <- str_replace_all(pg, "\\x{00AD}", soft_hyphen)
  }
  lines <- map2_dfr(pg, seq_along(pg), \(t, i) {
    tibble(pdf_page = i, text = str_split_1(t, "\n"))
  }) |>
    mutate(
      line = row_number(),
      indent = nchar(str_extract(text, "^\\s*")),
      t = str_squish(text)
    ) |>
    group_by(pdf_page) |>
    mutate(
      printed_page = suppressWarnings(as.integer(last(t[str_detect(
        t,
        "^\\d{1,3}$"
      )])))
    ) |>
    ungroup()
  first <- which(str_detect(lines$t, first_line_re))[1]
  if (is.na(first)) {
    stop(file, ": first_line_re matched no line: ", first_line_re)
  }
  lines <- lines |> filter(line >= first, pdf_page <= last_pdf_page)
  caption <- str_detect(lines$t, caption_re)
  for (i in which(caption)) {
    j <- i + 1
    while (j <= nrow(lines) && lines$t[j] != "") {
      caption[j] <- TRUE
      j <- j + 1
    }
  }
  lines |>
    mutate(
      drop = caption |
        (!is.null(running_head_re) &
          str_detect(t, running_head_re %||% "(?!x)x")) |
        str_detect(t, "^\\d{1,3}$") |
        pdf_page %in% drop_pages |
        (indent > side_indent & str_detect(t, side_caption_re))
    ) |>
    select(-text)
}

# Compare measurements (default) or all numbers per PDF page in a transcription
# with the PDF text layer. `measurements_only = TRUE` ignores citations, page
# numbers and running heads, so it is appropriate for partial transcriptions.
# Use `FALSE` only when the transcription includes the complete page text.
# Read every difference from the page image; this is a review aid, not a pass/fail
# test. Returns only differing values or measurement strings.
flora_compare_numbers <- function(
  transcription_file,
  pdf_file,
  measurements_only = TRUE
) {
  tr <- flora_read_transcription(transcription_file) |>
    group_by(pdf_page) |>
    summarise(text = paste(t, collapse = " "), .groups = "drop")
  text <- flora_pdf_text(pdf_file)
  layer <- tibble(pdf_page = seq_along(text), text = text)
  # OCR layers give "-" or "--" for the en dash, "x" for the multiplication
  # sign and line breaks inside a value; normalise both sides so only real
  # differences remain (Kiew_2010: 178 differences before, 24 after).
  norm <- \(x) {
    x |>
      str_replace_all("[–—]", "-") |>
      str_replace_all("-{2,}", "-") |>
      str_replace_all("×", "x") |>
      str_squish() |>
      str_replace_all("\\s*-\\s*(?=\\d)", "-") |>
      str_replace_all("(?<=\\d)\\s*x\\s*(?=\\d)", " x ")
  }
  values <- \(d, nm) {
    d |>
      filter(pdf_page %in% tr$pdf_page) |>
      mutate(text = norm(text)) |>
      mutate(
        value = if (measurements_only) {
          str_extract_all(
            text,
            "\\d+(?:\\.\\d+)?(?:\\s?[–-]\\s?\\d+(?:\\.\\d+)?)?(?:\\s?[×x]\\s?\\d+(?:\\.\\d+)?(?:\\s?[–-]\\s?\\d+(?:\\.\\d+)?)?)?\\s?(?:mm|cm|m)\\b"
          )
        } else {
          str_extract_all(text, "\\d+(?:\\.\\d+)?")
        }
      ) |>
      select(pdf_page, value) |>
      unnest(value) |>
      count(pdf_page, value, name = nm)
  }
  full_join(
    values(tr, "n_transcription"),
    values(layer, "n_layer"),
    by = c("pdf_page", "value")
  ) |>
    mutate(across(starts_with("n_"), \(x) coalesce(x, 0L))) |>
    filter(n_transcription != n_layer) |>
    arrange(pdf_page, value)
}
