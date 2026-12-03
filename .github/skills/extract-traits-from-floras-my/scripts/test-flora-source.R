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
    cat("flora_source tests passed\n")
  },
  finally = unlink(dir, recursive = TRUE)
)
