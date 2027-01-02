# Run from the repository root: uvr run .github/skills/extract-traits-from-floras-my/scripts/test-flora-source.R
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")

dir <- tempfile("flora-source-")
dir.create(dir)
make_pdf <- function(file, word) {
  grDevices::pdf(file)
  graphics::plot.new()
  graphics::text(0.5, 0.5, word)
  grDevices::dev.off()
}
tryCatch(
  {
    pdf <- file.path(dir, "Testaceae.pdf")
    cache <- file.path(dir, "text")
    make_pdf(pdf, "alpha")
    stopifnot(
      str_detect(flora_pdf_text(pdf, cache), "alpha"),
      length(list.files(cache)) == 1
    )
    # a cache hit returns the cached text, not the PDF's
    saveRDS("cached", list.files(cache, full.names = TRUE))
    stopifnot(flora_pdf_text(pdf, cache) == "cached")
    # a changed PDF has a new checksum, so it is read again
    make_pdf(pdf, "beta")
    stopifnot(
      str_detect(flora_pdf_text(pdf, cache), "beta"),
      length(list.files(cache)) == 2
    )
    # transcription markers: text before the first @page, or an @page
    # without a printed page, is an error, not a silent NA
    tx <- file.path(dir, "tx.txt")
    fails <- \(lines) {
      writeLines(lines, tx)
      inherits(try(flora_read_transcription(tx), silent = TRUE), "try-error")
    }
    stopifnot(
      fails(c("Leaves simple.", "@page 6 5", "Fruit red.")),
      fails(c("@page 6", "Fruit red.")),
      !fails(c("# note", "@page 6 5", "Fruit red.")),
      identical(flora_read_transcription(tx)$printed_page, 5L)
    )
    # a first_line_re that matches nothing is an error, not an empty dataset
    stopifnot(inherits(
      try(flora_read_pdf_lines(pdf, "^NO SUCH LINE$"), silent = TRUE),
      "try-error"
    ))
    # private-use U+F020 after "x" is read as a space (Kochummen_1996)
    flora_pdf_text <- \(...) "Leaves 7.5\u201313 x\uf020 2\u20134 cm"
    l <- flora_read_pdf_lines(pdf, "^Leaves")
    stopifnot(l$t == "Leaves 7.5\u201313 x 2\u20134 cm")
    # U+0001 is the multiplication sign in TFSS vol. 7 (Wilkie_2011)
    # inside a size only, across a line break too; Lamiaceae prints the
    # superscript 1 of its author lines as U+0001
    flora_pdf_text <- \(...) "Leaves 5\u201312 \u0001\n(2\u2013)3 cm; Kok\u0001"
    l <- flora_read_pdf_lines(pdf, "^Leaves")
    stopifnot(
      l$t[1] == "Leaves 5\u201312 \u00d7",
      l$t[2] == "(2\u2013)3 cm; Kok\u0001"
    )
    # U+0003 is the multiplication sign of italic sizes in TFSS vol. 7 and
    # also its "1/2" ("2\u00bdx as long", keys); only a spaced sign between
    # numbers is the multiplication sign (Ashton_2011)
    flora_pdf_text <- \(...) "Leaves 1.5\u20139 \u0003 0.5\u20135 cm, 2\u0003x"
    l <- flora_read_pdf_lines(pdf, "^Leaves")
    stopifnot(l$t == "Leaves 1.5\u20139 \u00d7 0.5\u20135 cm, 2\u0003x")
    # the default caption rule drops continued figures (Prance_2012_2)
    flora_pdf_text <- \(...) "Leaves\nFigure 1 (continued). A.\nFigure 1. A."
    l <- flora_read_pdf_lines(pdf, "^Leaves")
    stopifnot(sum(!l$drop & l$t != "") == 1)
    # "c." before a page turn is not a sentence end (Prance_2012_2)
    source(
      ".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R"
    )
    flora_pdf_text <- \(...) {
      c("1. Aus bus\nTrees. Bracts c.\n", "\n5 mm long.\n\nFruits red.")
    }
    p <- flora_segment(
      flora_read_pdf_lines(pdf, "^1\\. Aus"),
      list(list(
        name = "species",
        re = "^1\\. Aus",
        rank = "species",
        block = \(x, sp) "Aus bus"
      ))
    )
    stopifnot(identical(
      p$text,
      c("Trees. Bracts c. 5 mm long.", "Fruits red.")
    ))
    # each clause gets the page it starts on; one not found, the page before it
    cl <- tibble(text = c("Trees", "Bracts c. 5", "5 mm long", "not there"))
    cl <- flora_chunk_pages(cl, p$text[1], p[1, ])
    stopifnot(identical(cl$pdf_page, c(1L, 1L, 2L, 2L)))
    # prep() lengthened the text: the first words of page 2 stay on page 2
    cl <- tibble(text = c("Trees", NA, "5 mm long"))
    cl <- flora_chunk_pages(cl, "Trees. Bracts c. 5 mm long and wide.", p[1, ])
    stopifnot(identical(cl$pdf_page, c(1L, 1L, 2L)))
    # an annotation in a key is cut into paragraphs; the page is its row's
    key <- tibble(
      taxon_name = c("Aus bus", "Aus bus", "Aus cus"),
      taxon_rank = "species",
      trait = c("plant_growth_form", NA, NA),
      trait_value_raw = c(
        "Tree",
        "A. bus L. (1753) 1. Tree. Leaves 2--3 x 1 cm. In Sabah.",
        "Shrub. In Sabah."
      ),
      pdf_page = "2",
      printed_page = "12"
    )
    k <- flora_key_paras(key, "Aus bus", until = "In Sabah", from = "Tree")
    stopifnot(
      identical(k$section, c("Nomenclature", "Description", "Annotation")),
      k$text[2] == "Tree. Leaves 2\u20133 \u00d7 1 cm.",
      k$text[3] == "In Sabah.",
      identical(k$printed_page, rep(12L, 3)),
      flora_key_paras(key, "Aus cus")$text == "Shrub. In Sabah."
    )
    # the key line is kept apart, in the columns of the parser
    key <- mutate(
      key,
      source_section = c("Key to Aus", "Key to Aus", "Key to Aus (lead)"),
      commonness_qualifier = NA,
      entity_measured = NA,
      trait_value = NA,
      trait_value_clean = NA,
      value_type = "mode",
      unit = NA,
      notes = NA
    )
    lead <- flora_key_leads(key)
    stopifnot(
      lead$block == "Aus cus",
      identical(lead$printed_page, 12L),
      "scoring_certainty" %notin% names(lead),
      # a hedge in the key line is kept
      flora_key_leads(mutate(
        key,
        scoring_certainty = "probably"
      ))$scoring_certainty ==
        "probably"
    )
    # a missing taxon, or a cut that matches nothing, is an error
    fails <- \(...) inherits(try(flora_key_paras(...), TRUE), "try-error")
    stopifnot(
      fails(key, c("Aus bus", "Aus dus")),
      fails(key, "Aus bus", until = "In Sarawak"),
      fails(key[c(2, 2), ], "Aus bus")
    )
    cat("flora_source tests passed\n")
  },
  finally = unlink(dir, recursive = TRUE)
)
