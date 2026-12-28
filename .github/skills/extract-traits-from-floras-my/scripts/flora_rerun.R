# Rerun and search flora datasets already processed with this skill.
# Run from the repository root. A flora dataset is any data/<id>/ with
# raw/build_trait_data.R.

suppressPackageStartupMessages(library(tidyverse))
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

flora_ids <- function() {
  basename(dirname(dirname(Sys.glob("data/*/raw/build_trait_data.R"))))
}

# Search the unmapped rows of every flora dataset: the committed text index
# of what each treatment says but did not score. Start here before adding a
# trait, to size the evidence without reopening any PDF.
flora_unmapped_find <- function(pattern, ids = flora_ids()) {
  map(ids, \(id) {
    read_csv(
      file.path("data", id, "raw", "trait_data.csv"),
      col_types = cols(.default = "c"),
      na = ""
    ) |>
      filter(is.na(trait) | trait == "") |>
      filter(str_detect(trait_value_raw, regex(pattern, ignore_case = TRUE))) |>
      transmute(
        dataset_id = id,
        taxon_name,
        taxon_rank,
        source_section,
        printed_page,
        trait_value_raw,
        notes
      )
  }) |>
    list_rbind()
}

# Rebuild raw/trait_data.csv and data.csv for each dataset, `workers` builds
# at a time (default: half the cores, so the computer stays usable). A failure
# (most often a missing local PDF) is reported, not fatal. A build that read a
# PDF whose MD5 differs from assets/myflora_metadata.csv reports
# "ok; <warning>". Check `git diff --stat data/` afterwards: only intended
# changes may remain.
flora_rebuild <- function(
  ids = flora_ids(),
  workers = max(1L, parallel::detectCores() %/% 2L, na.rm = TRUE)
) {
  # A fresh R process per build: scripts may edit helper globals
  # (flora_qual_words, flora_qual_re), which a local environment
  # hides from the helpers and a shared session leaks to the next script.
  # The project .Rprofile links the uvr library in the child process.
  # The pool workers only start those processes, so they skip .Rprofile.
  cl <- parallel::makePSOCKcluster(
    min(workers, length(ids)),
    rscript_args = "--no-init-file"
  )
  on.exit(parallel::stopCluster(cl))
  rscript <- file.path(R.home("bin"), "Rscript")
  scripts <- file.path("data", ids, "raw", "build_trait_data.R")
  logs <- set_names(tempfile(fileext = rep(".log", length(ids))), ids)
  status <- parallel::clusterMap(
    cl,
    \(script, log) {
      # Rscript on Windows exits 5 with no output for a missing script
      if (!file.exists(script)) {
        return(NA_integer_)
      }
      system2(
        rscript,
        script,
        # Rscript prints some fatal errors on stdout
        stdout = log,
        stderr = log
      )
    },
    scripts,
    logs,
    .scheduling = "dynamic"
  )
  traits <- yaml::read_yaml("config/traits.yml")$traits$elements
  pmap(list(ids, status, scripts), \(id, status, script) {
    msg <- if (is.na(status)) {
      paste(script, "does not exist")
    } else if (status != 0) {
      err <- if (file.exists(logs[[id]])) read_lines(logs[[id]]) else ""
      paste(
        c(
          paste("build_trait_data.R exited with status", status),
          tail(err, 5)
        ),
        collapse = "\n"
      )
    } else {
      tryCatch(
        {
          flora_make_data(id, traits)
          # a changed source PDF (flora_md5_check()) builds but is flagged
          changed <- grepv(
            "myflora_metadata.csv says",
            read_lines(logs[[id]])
          ) |>
            str_squish()
          paste(c("ok", changed), collapse = "; ")
        },
        error = \(e) conditionMessage(e)
      )
    }
    message(id, ": ", msg)
    tibble(dataset_id = id, result = msg)
  }) |>
    list_rbind()
}

# Added and removed rows, by trait, among rows with `rank_scored_from` set
# (copied down from a family, genus or group, or inherited from a species). A
# changed row counts once as added and once as removed. make.unique() keeps
# repeated rows apart, so setdiff() counts each of them.
flora_copied_diff <- function(old, new) {
  lines <- map(list(removed = old, added = new), \(d) {
    d <- filter(d, !is.na(rank_scored_from), rank_scored_from != "own")
    set_names(
      coalesce(d$trait, "(unmapped)"),
      make.unique(do.call(paste, c(d, sep = "\t")))
    )
  })
  added <- lines$added[setdiff(names(lines$added), names(lines$removed))]
  removed <- lines$removed[setdiff(names(lines$removed), names(lines$added))]
  tibble(trait = sort(unique(c(added, removed)))) |>
    mutate(
      added = map_int(trait, \(t) sum(added == t)),
      removed = map_int(trait, \(t) sum(removed == t))
    )
}

# flora_copied_diff() of one dataset: raw/trait_data.csv against HEAD. All rows
# of a dataset that is not in HEAD yet count as added.
flora_copied_report <- function(id) {
  file <- file.path("data", id, "raw", "trait_data.csv")
  read <- \(f) read_csv(f, col_types = cols(.default = "c"), na = "")
  new <- read(file)
  head_file <- tempfile(fileext = ".csv")
  on.exit(unlink(head_file))
  status <- system2("git", c("show", paste0("HEAD:", file)), stdout = head_file)
  flora_copied_diff(if (status == 0) read(head_file) else new[0, ], new)
}

# From the shell (repository root), with no IDs for every flora dataset:
# uvr run .github/skills/extract-traits-from-floras-my/scripts/flora_rerun.R -- <id> [<id> ...]
# Prints git diff --stat and the changed copied-down rows (flora_copied_diff())
# for each dataset; exits 1 if a build fails.
if (sys.nframe() == 0L) {
  ids <- commandArgs(trailingOnly = TRUE)
  if (length(ids) == 0L) {
    ids <- flora_ids()
  }
  # IDs reach git as arguments: allow only dataset-ID characters
  stopifnot(str_detect(ids, "^[A-Za-z0-9_]+$"))
  res <- flora_rebuild(ids)
  for (id in ids) {
    cat("\n##", id, "\n")
    system2("git", c("diff", "--stat", "--", file.path("data", id)))
    if (file.exists(file.path("data", id, "raw", "trait_data.csv"))) {
      copied <- flora_copied_report(id)
      cat("Copied-down rows changed:", if (!nrow(copied)) "none", "\n")
      if (nrow(copied)) {
        print(as.data.frame(copied), row.names = FALSE)
      }
    }
  }
  if (!all(startsWith(res$result, "ok"))) {
    quit(status = 1L)
  }
}
