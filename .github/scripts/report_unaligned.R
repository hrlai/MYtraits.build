# Report the taxa with no family, per dataset, in a built database: names not
# aligned yet (see inst/notes/taxonomy/README.md). Writes a Markdown summary
# and prints one GitHub Actions warning when there are any. Used by
# .github/workflows/check-pr.yml. Run from the project root:
#   uvr run .github/scripts/report_unaligned.R -- database.rds out.md

source("R/build_align_taxon_names.R")

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2)
counts <- unaligned_datasets(readRDS(args[1]))

out <- if (nrow(counts) == 0) {
  "Every taxon has a family: all names are aligned."
} else {
  # Workflow commands are read from stdout
  cat(
    "::warning::",
    sum(counts$n),
    " taxa in ",
    nrow(counts),
    " dataset(s) have no family (names not aligned yet). ",
    "align-taxonomy.yml aligns them after merge.\n",
    sep = ""
  )
  c(
    "Taxa with no `family` (names not aligned yet). `align-taxonomy.yml`",
    "aligns them after merge; see `inst/notes/taxonomy/README.md`.",
    "",
    "| dataset_id | taxa |",
    "|---|---|",
    sprintf("| %s | %d |", counts$dataset_id, counts$n)
  )
}
writeLines(out, args[2])
