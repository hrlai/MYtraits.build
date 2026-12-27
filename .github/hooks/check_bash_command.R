# Claude Code PreToolUse hook for the Bash tool. The tool call arrives as JSON
# on stdin. Exit 2 blocks the command and sends stderr to the agent.
#
# Blocks:
#   - `git add -A`, `git add --all` and `git add .`: stage files by path.
#   - `git push` to main: work on a branch.
#   - install.packages(), pak:: and renv:: in `R -e`/`Rscript -e`: packages
#     come from uvr.
#   - Opening a PR (`gh pr create`, or a POST to `.../pulls` with `gh api`)
#     while HEAD is behind origin/main. A failed fetch only warns: network
#     errors never block.

block <- function(msg) {
  cat(msg, "\n", sep = "", file = stderr())
  quit(status = 2)
}

payload <- tryCatch(
  jsonlite::fromJSON(file("stdin"), simplifyVector = FALSE),
  error = function(e) NULL
)
cmd <- payload$tool_input$command
if (!is.character(cmd) || !nzchar(cmd)) {
  quit(status = 0)
}

if (
  grepl(
    "git\\s+add\\s+([^;&|]*\\s)?(-A|--all|\\.)(\\s|$|[;&|])",
    cmd,
    perl = TRUE
  )
) {
  block("Stage files by path. Never `git add -A` or `git add .`.")
}

if (grepl("git\\s+push\\b[^;&|]*[\\s:]main(\\s|$|[;&|])", cmd, perl = TRUE)) {
  block("Do not push to main. Push your branch and open a PR to main.")
}

# Only R one-liners: an R script run with uvr is not visible here, and a
# commit message may name these functions.
if (
  grepl("\\b(Rscript|R)\\s[^;&|]*-e\\b", cmd, perl = TRUE) &&
    grepl("install\\.packages\\(|\\bpak::|\\brenv::", cmd, perl = TRUE)
) {
  block(paste0(
    "Packages are managed with uvr. Add the package to uvr.toml, run ",
    "`uvr lock` and `uvr sync`, and commit uvr.toml and uvr.lock together."
  ))
}

opens_pr <- grepl("gh\\s+pr\\s+create", cmd) ||
  (grepl("gh\\s+api\\b", cmd) &&
    grepl("/pulls(\\s|['\"]|$)", cmd) &&
    grepl(
      "(-X|--method)\\s*POST|\\s(-f|-F|--field|--raw-field|--input)\\s",
      cmd
    ))
if (!opens_pr) {
  quit(status = 0)
}

# The hook starts in the main clone (.claude/settings.json). The PR comes from
# the branch of the session's folder (`cwd` in the payload), which may be a
# worktree. Outside a repository, check the main clone as before.
in_dir <- character()
if (is.character(payload$cwd) && dir.exists(payload$cwd)) {
  at_cwd <- c("-C", shQuote(payload$cwd))
  is_repo <- suppressWarnings(system2(
    "git",
    c(at_cwd, "rev-parse"),
    stdout = FALSE,
    stderr = FALSE
  ))
  if (is_repo == 0) {
    in_dir <- at_cwd
  }
}

fetch <- suppressWarnings(system2(
  "git",
  c(in_dir, "fetch", "origin", "--quiet"),
  stdout = FALSE,
  stderr = FALSE
))
if (fetch != 0) {
  cat(
    "check_bash_command: git fetch origin failed; not checking origin/main.\n",
    file = stderr()
  )
  quit(status = 0)
}
behind <- suppressWarnings(system2(
  "git",
  c(in_dir, "rev-list", "--count", "HEAD..origin/main"),
  stdout = TRUE,
  stderr = FALSE
))
behind <- suppressWarnings(as.integer(behind[1]))
if (!is.na(behind) && behind > 0) {
  block(sprintf(
    paste0(
      "This branch is %d commit(s) behind origin/main. Run ",
      "`git merge origin/main`, rerun the checks, and say in the PR that ",
      "main was merged. Then open the PR."
    ),
    behind
  ))
}
quit(status = 0)
