# Compare two builds of the database and write a Markdown summary.
# Used by .github/workflows/bump-deps.yml and check-pr.yml. Run from the
# project root:
#   uvr run .github/scripts/compare_databases.R -- old.rds new.rds out.md

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3)
old <- readRDS(args[1])
new <- readRDS(args[2])

# build_info holds the session and package versions, which always differ.
old$build_info <- NULL
new$build_info <- NULL

options(cli.num_colors = 1)
diffs <- waldo::compare(old, new, x_arg = "old", y_arg = "new", max_diffs = 30)

out <- if (length(diffs) == 0) {
  "No change in the compiled database (`build_info` excluded)."
} else {
  # A PR body holds at most 65,536 characters.
  text <- substr(paste(diffs, collapse = "\n\n"), 1, 50000)
  c(
    "The compiled database changed (`build_info` excluded). Review before",
    "merging. `waldo::compare(old, new)`, first 30 differences:",
    "",
    "```",
    text,
    "```"
  )
}
writeLines(out, args[3])
