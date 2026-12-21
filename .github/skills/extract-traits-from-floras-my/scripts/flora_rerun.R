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
# at a time. A failure (most often a missing local PDF) is reported, not
# fatal. A build that read a PDF whose MD5 differs from
# assets/myflora_metadata.csv reports "ok; <warning>". Check
# `git diff --stat data/` afterwards: only intended changes may remain.
flora_rebuild <- function(
  ids = flora_ids(),
  workers = max(1L, parallel::detectCores() - 1L, na.rm = TRUE)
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

# From the shell (repository root), with no IDs for every flora dataset:
# uvr run .github/skills/extract-traits-from-floras-my/scripts/flora_rerun.R -- <id> [<id> ...]
# Prints git diff --stat for each dataset; exits 1 if a build fails.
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
  }
  if (any(res$result != "ok")) {
    quit(status = 1L)
  }
}
