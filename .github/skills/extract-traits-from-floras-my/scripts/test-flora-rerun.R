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
