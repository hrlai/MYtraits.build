# Run from the repository root: uvr run .github/skills/extract-traits-from-floras-my/scripts/test-flora-rerun.R
source(".github/skills/extract-traits-from-floras-my/scripts/flora_rerun.R")
ids <- flora_ids()
stopifnot(length(ids) > 20, "Jones_1995" %in% ids)
# Jones_1995 keeps the family Uses sentence naming Toddalia as unmapped text
hit <- flora_unmapped_find("including Toddalia", "Jones_1995")
stopifnot(nrow(hit) == 1, hit$taxon_name == "Rutaceae")
stopifnot(nrow(flora_unmapped_find("zzzz-no-match", "Jones_1995")) == 0)
# a build that cannot run is reported, not fatal
bad <- suppressMessages(flora_rebuild("No_such_dataset"))
stopifnot(nrow(bad) == 1, bad$result != "ok")
# with the script's error message
stopifnot(str_detect(bad$result, "No_such_dataset"))
# copied-down rows: own rows are ignored, repeated rows are counted
old <- tibble(
  taxon_name = c("A a", "A b", "A c"),
  trait = c("leaf_margin", "leaf_margin", "plant_height"),
  rank_scored_from = c("genus", "genus", NA)
)
new <- bind_rows(
  old[1, ],
  old[1, ],
  tibble(
    taxon_name = c("A c", "A d"),
    trait = c("bark_texture", "plant_height"),
    rank_scored_from = c("family", NA)
  )
)
stopifnot(
  identical(
    flora_copied_diff(old, new),
    tibble(
      trait = c("bark_texture", "leaf_margin"),
      added = c(1L, 1L),
      removed = c(0L, 1L)
    )
  ),
  nrow(flora_copied_diff(old, old)) == 0,
  identical(
    names(flora_copied_report("Jones_1995")),
    c("trait", "added", "removed")
  )
)
# the shell entry exits non-zero when a build fails, and refuses odd IDs
rscript <- file.path(R.home("bin"), "Rscript")
entry <- file.path(
  ".github/skills/extract-traits-from-floras-my/scripts",
  "flora_rerun.R"
)
run <- \(...) {
  suppressWarnings(system2(
    rscript,
    c(entry, ...),
    stdout = FALSE,
    stderr = FALSE
  ))
}
stopifnot(run("No_such_dataset") != 0, run("a;b") != 0)
