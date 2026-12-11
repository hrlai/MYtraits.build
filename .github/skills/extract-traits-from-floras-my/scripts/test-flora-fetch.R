source(".github/skills/extract-traits-from-floras-my/scripts/flora_fetch.R")

# No network: every case below must stop or return before download.file().
fails <- function(expr, pattern) {
  msg <- tryCatch(
    {
      expr
      ""
    },
    error = conditionMessage
  )
  grepl(pattern, msg)
}
dest <- tempfile("flora-fetch-")
dir.create(file.path(dest, "FPM"), recursive = TRUE)
tryCatch(
  {
    stopifnot(
      fails(flora_fetch("Anisophylleaceae", dest = dest), "FPM, TFSS"),
      fails(flora_fetch("Cycadacea", dest = dest), "Close names: Cycadaceae"),
      .flora_fetch_url("pdf/FPM/Cycadaceae.pdf") ==
        "https://myflora.frim.gov.my/PDF/FPM/Cycadaceae.pdf",
      .flora_fetch_url("pdf/TFSS/Anisophylleaceae.pdf") ==
        "https://myflora.frim.gov.my/PDF/TFSS/Anisophylleaceae.pdf"
    )

    meta <- utils::read.csv(
      ".github/skills/extract-traits-from-floras-my/assets/myflora_metadata.csv"
    )
    pdf <- file.path(dest, "FPM", "Cycadaceae.pdf")
    grDevices::pdf(pdf)
    for (i in seq_len(meta$pages[meta$filename == "pdf/FPM/Cycadaceae.pdf"])) {
      graphics::plot.new()
    }
    grDevices::dev.off()
    # the made-up PDF is not the pinned one: warn, still return the path
    reported <- function(expr) {
      tryCatch(expr, message = conditionMessage, warning = conditionMessage)
    }
    stopifnot(
      grepl(
        "myflora_metadata.csv says [0-9a-f]{32}",
        reported(flora_fetch("Cycadaceae", "FPM", dest = dest))
      ),
      suppressWarnings(flora_fetch("Cycadaceae", "FPM", dest = dest)) == pdf,
      !file.exists(file.path(dest, ".last_fetch"))
    )

    # md5 check alone: match is silent, blank is reported, unlisted is skipped
    hash <- unname(tools::md5sum(pdf))
    one <- data.frame(filename = "pdf/FPM/Cycadaceae.pdf", md5 = hash)
    blank <- transform(one, md5 = "")
    other <- file.path(dest, "other.pdf")
    file.copy(pdf, other)
    stopifnot(
      reported(flora_md5_check(pdf, one)) == hash,
      grepl("no md5", reported(flora_md5_check(pdf, blank))),
      reported(flora_md5_check(other, blank)) == hash
    )

    writeLines("earlier attempt", file.path(dest, ".last_fetch"))
    stopifnot(fails(
      flora_fetch("Anisophylleaceae", "TFSS", dest = dest),
      "min ago \\(earlier attempt\\)"
    ))
    cat("flora_fetch tests passed\n")
  },
  finally = unlink(dest, recursive = TRUE)
)
