# Change to the extract-traits-from-floras-my skill per flora family, from
# git history. Sourced by skill_summary.qmd; run from the project root.
#
# A family is the first-parent merge that added a flora dataset's
# raw/build_trait_data.R (one merge may add several datasets). Family k's
# window is every first-parent commit after family k-1's merge, up to and
# including family k's: "in_pr" is family k's own merge, "between" the rest.
# The bootstrap merge (#94), which added the skill with 8 datasets at once,
# is the baseline and is not a family.

skill_dir <- ".github/skills/extract-traits-from-floras-my"
bootstrap_pr <- 94
empty_tree <- "4b825dc642cb6eb9a060e54bf8d69288fbee4904"

git <- function(...) {
  out <- suppressWarnings(system2("git", c(...), stdout = TRUE))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0) {
    stop("git ", paste(c(...), collapse = " "), " failed", call. = FALSE)
  }
  out
}

# Words added and removed in SKILL.md, and `provisional` markers among them.
# Word churn, because rumdl rewraps lines.
skill_word_churn <- function(from, to) {
  d <- git(
    "diff",
    "--word-diff=porcelain",
    from,
    to,
    "--",
    file.path(skill_dir, "SKILL.md")
  )
  d <- d[!startsWith(d, "+++") & !startsWith(d, "---")]
  words <- function(x) lengths(regmatches(x, gregexpr("\\S+", x)))
  prov <- function(x) lengths(regmatches(x, gregexpr("provisional", x)))
  added <- substring(d[startsWith(d, "+")], 2)
  removed <- substring(d[startsWith(d, "-")], 2)
  c(
    skill_words = sum(words(added)) + sum(words(removed)),
    provisional_added = sum(prov(added)),
    provisional_removed = sum(prov(removed))
  )
}

# Lines added and removed per file under `path`, from git diff --numstat.
numstat <- function(from, to, path, filter = NULL) {
  x <- git("diff", "--numstat", "--no-renames", filter, from, to, "--", path)
  x <- strsplit(x, "\t")
  if (length(x) == 0) {
    return(data.frame(
      path = character(),
      added = numeric(),
      removed = numeric()
    ))
  }
  data.frame(
    path = vapply(x, `[`, "", 3),
    # Binary files show "-"; count them as 0 lines.
    added = suppressWarnings(as.numeric(vapply(x, `[`, "", 1))),
    removed = suppressWarnings(as.numeric(vapply(x, `[`, "", 2)))
  ) |>
    transform(added = ifelse(is.na(added), 0, added)) |>
    transform(removed = ifelse(is.na(removed), 0, removed))
}

commit_churn <- function(sha, own_ids) {
  parent <- paste0(sha, "^1")
  s <- numstat(parent, sha, skill_dir)
  lines <- function(re) sum((s$added + s$removed)[grepl(re, s$path)])
  dict <- s[endsWith(s$path, "assets/flora_dictionary.csv"), ]
  # Edits to data.csv files that already existed: other datasets rebuilt.
  d <- numstat(parent, sha, "data/*/data.csv", "--diff-filter=M")
  d <- d[basename(dirname(d$path)) %notin% own_ids, ]
  c(
    skill_word_churn(parent, sha),
    script_lines = lines("/scripts/flora_[^/]+\\.R$"),
    test_lines = lines("/scripts/test-flora-[^/]+\\.R$"),
    dict_added = sum(dict$added),
    dict_removed = sum(dict$removed),
    other_asset_lines = lines("/assets/") - sum(dict$added + dict$removed),
    regression_lines = sum(d$added + d$removed)
  )
}

# Size of the skill at a commit.
skill_size <- function(sha) {
  text <- git("show", paste0(sha, ":", skill_dir, "/SKILL.md"))
  s <- numstat(empty_tree, sha, file.path(skill_dir, "scripts"))
  c(
    skill_words_total = sum(lengths(regmatches(text, gregexpr("\\S+", text)))),
    script_lines_total = sum(s$added[grepl("/flora_[^/]+\\.R$", s$path)])
  )
}

# One row per family window, plus a last row (dataset NA) for commits after
# the latest family. Columns: churn per window part, family datasets.
skill_churn <- function() {
  if (identical(git("rev-parse", "--is-shallow-repository"), "true")) {
    stop(
      "Shallow clone: skill history is incomplete. Run ",
      "`git fetch --unshallow` first.",
      call. = FALSE
    )
  }

  commits <- git("log", "--first-parent", "--format=%H%x09%cs%x09%s", "HEAD")
  commits <- do.call(rbind, strsplit(commits, "\t", fixed = TRUE))
  commits <- data.frame(
    sha = commits[, 1],
    date = commits[, 2],
    pr = as.integer(ifelse(
      grepl("#[0-9]+", commits[, 3]),
      sub(".*#([0-9]+).*", "\\1", commits[, 3]),
      NA
    )),
    subject = commits[, 3]
  )
  commits <- commits[rev(seq_len(nrow(commits))), ] # oldest first

  ids <- basename(dirname(dirname(Sys.glob("data/*/raw/build_trait_data.R"))))
  added_in <- vapply(
    ids,
    \(id) {
      sha <- git(
        "log",
        "--first-parent",
        "--diff-filter=A",
        "--follow",
        "--format=%H",
        "--",
        file.path("data", id, "raw/build_trait_data.R")
      )
      sha[length(sha)]
    },
    ""
  )

  start <- match(bootstrap_pr, commits$pr)
  if (is.na(start)) {
    stop("Bootstrap merge #", bootstrap_pr, " not found.")
  }
  baseline_sha <- commits$sha[start]
  baseline_ids <- ids[added_in == baseline_sha]
  commits <- commits[-seq_len(start), ]

  family_ids <- split(ids, added_in)
  commits$family <- commits$sha %in% names(family_ids)
  fam_pos <- which(commits$family)
  commits$window <- findInterval(
    seq_len(nrow(commits)),
    fam_pos,
    left.open = TRUE
  ) +
    1

  churn <- t(vapply(
    seq_len(nrow(commits)),
    \(i) {
      own <- if (commits$family[i]) family_ids[[commits$sha[i]]] else ""
      commit_churn(commits$sha[i], own)
    },
    commit_churn(commits$sha[1], "")
  ))
  metrics <- colnames(churn)

  windows <- lapply(split(seq_len(nrow(commits)), commits$window), \(i) {
    in_pr <- i[commits$family[i]]
    between <- i[!commits$family[i]]
    sum_rows <- \(j) colSums(churn[j, , drop = FALSE])
    fam <- if (length(in_pr)) commits[in_pr, ] else NULL
    data.frame(
      window = commits$window[i[1]],
      date = if (length(in_pr)) fam$date else NA,
      pr = if (length(in_pr)) fam$pr else NA,
      datasets = if (length(in_pr)) {
        paste(family_ids[[fam$sha]], collapse = ", ")
      } else {
        NA
      },
      sha = if (length(in_pr)) fam$sha else NA,
      between_prs = paste(
        stats::na.omit(commits$pr[between]),
        collapse = ", "
      ),
      as.list(setNames(sum_rows(in_pr), paste0(metrics, "_in_pr"))),
      as.list(setNames(sum_rows(between), paste0(metrics, "_between"))),
      as.list(setNames(sum_rows(i), metrics))
    )
  })
  out <- do.call(rbind, windows)
  rownames(out) <- NULL

  sizes <- vapply(
    out$sha,
    \(sha) if (is.na(sha)) c(NA_real_, NA_real_) else skill_size(sha),
    c(0, 0),
    USE.NAMES = FALSE
  )
  out$skill_words_total <- sizes[1, ]
  out$script_lines_total <- sizes[2, ]
  attr(out, "baseline_ids") <- baseline_ids
  attr(out, "baseline_size") <- skill_size(baseline_sha)
  out
}
