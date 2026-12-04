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
    # private-use U+F020 after "x" is read as a space (Kochummen_1996)
    flora_pdf_text <- \(...) "Leaves 7.5\u201313 x\uf020 2\u20134 cm"
    l <- flora_read_pdf_lines(pdf, "^Leaves")
    stopifnot(l$t == "Leaves 7.5\u201313 x 2\u20134 cm")
    cat("flora_source tests passed\n")
  },
  finally = unlink(dir, recursive = TRUE)
)
