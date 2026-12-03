# Check data/<id>/metadata.yml files for mistakes that build without error but
# give wrong data. Adapted from the austraits.build Claude Code hook.
#
# Two ways to run, from the project root:
#   - pre-commit (and by hand): file paths as arguments. Prints problems and
#     exits 1 if any are found.
#       uvr run .github/hooks/check_metadata_yml.R -- data/<id>/metadata.yml
#   - Claude Code PostToolUse hook: no arguments, the tool call arrives as
#     JSON on stdin. Problems go back to the agent as additional context.
#
# Checks:
#   A. A value read as a logical instead of a string. R's yaml package, which
#      traits.build uses, reads bare y/n/yes/no/on/off (any case) as logicals.
#   B. `custom_R_code:` not directly followed by `collection_date:`.
#      traits.build's read_metadata() reads custom_R_code from the raw lines
#      up to the next `  collection_date:` line, so any field between them is
#      swallowed into the R code.
#   C. Reminder only: every trait is entity_type: species while locations:
#      holds real sites. dataset_process() sets location_id to NA for species
#      rows, so the sites end up linked to no trait value.

# Hooks skip .Rprofile, which sets this; under the C locale R reads a file
# only up to its first non-ASCII character.
if (.Platform$OS.type == "unix" && !isTRUE(l10n_info()$`UTF-8`)) {
  invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
}

bool_whitelist <- "dataset.data_is_long_format"
metadata_path <- "(^|/)data/[^/]+/metadata\\.yml$"

find_booleans <- function(node, path = character()) {
  if (is.list(node)) {
    keys <- names(node)
    if (is.null(keys)) {
      keys <- as.character(seq_along(node) - 1L)
    }
    out <- character()
    for (i in seq_along(node)) {
      out <- c(out, find_booleans(node[[i]], c(path, keys[i])))
    }
    return(out)
  }
  if (is.logical(node) && length(node) == 1 && !is.na(node)) {
    p <- paste(path, collapse = ".")
    if (p %notin% bool_whitelist) {
      return(sprintf(
        paste0(
          "`%s` read as the logical `%s`, not a string. Bare y/n/yes/no ",
          "read as logicals. Quote it (`'n'`) if the text was meant."
        ),
        p,
        node
      ))
    }
  }
  character()
}

check_custom_r_code_adjacency <- function(lines) {
  i <- grep("^  custom_R_code:", lines)[1]
  if (is.na(i)) {
    return(character())
  }
  later <- seq_along(lines) > i & grepl("^  [A-Za-z0-9_]+:", lines)
  j <- which(later)[1]
  if (is.na(j)) {
    return(character())
  }
  key <- sub("^  ([A-Za-z0-9_]+):.*", "\\1", lines[j])
  if (key == "collection_date") {
    return(character())
  }
  sprintf(
    paste0(
      "`custom_R_code:` (line %d) is followed by `%s:` (line %d), not ",
      "`collection_date:`. read_metadata() swallows every line up to ",
      "`collection_date:` into the R code. Move `collection_date:` directly ",
      "after `custom_R_code:`."
    ),
    i,
    key,
    j
  )
}

# Returns list(notes, reminders) for one metadata.yml.
check_file <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  notes <- character()
  reminders <- character()

  data <- tryCatch(
    yaml::yaml.load(paste(lines, collapse = "\n")),
    error = function(e) {
      # jarl-ignore undesirable_operator: record the parse error in check_file().
      notes <<- c(
        notes,
        paste("File does not parse as YAML:", conditionMessage(e))
      )
      NULL
    }
  )
  if (!is.null(data)) {
    notes <- c(notes, find_booleans(data))
  }
  notes <- c(notes, check_custom_r_code_adjacency(lines))

  locs <- data$locations
  traits <- data$traits
  if (
    is.list(locs) && length(locs) > 0 && is.list(traits) && length(traits) > 0
  ) {
    types <- unique(unlist(lapply(traits, function(t) t$entity_type)))
    if (identical(types, "species")) {
      reminders <- paste0(
        "Every trait is `entity_type: species` while `locations:` holds ",
        "sites. dataset_process() sets location_id to NA for species rows, ",
        "so no trait value links to these sites. Fine if the sites are kept ",
        "for provenance only."
      )
    }
  }
  list(notes = notes, reminders = reminders)
}

report <- function(path, res) {
  parts <- character()
  if (length(res$notes)) {
    parts <- c(
      parts,
      paste0(
        "metadata.yml check, likely problems in ",
        path,
        ":\n",
        paste0("- ", res$notes, collapse = "\n")
      )
    )
  }
  if (length(res$reminders)) {
    parts <- c(
      parts,
      paste0(
        "metadata.yml check, for your awareness in ",
        path,
        ":\n",
        paste0("- ", res$reminders, collapse = "\n")
      )
    )
  }
  paste(parts, collapse = "\n\n")
}

main_files <- function(paths) {
  paths <- paths[grepl(metadata_path, gsub("\\\\", "/", paths))]
  failed <- FALSE
  for (path in paths) {
    res <- check_file(path)
    msg <- report(path, res)
    if (nzchar(msg)) {
      cat(msg, "\n", sep = "")
    }
    failed <- failed || length(res$notes) > 0
  }
  if (failed) 1L else 0L
}

main_hook <- function() {
  payload <- tryCatch(
    jsonlite::fromJSON(file("stdin"), simplifyVector = FALSE),
    error = function(e) NULL
  )
  path <- payload$tool_input$file_path
  if (is.null(path) || !grepl(metadata_path, gsub("\\\\", "/", path))) {
    return(0L)
  }
  if (!file.exists(path)) {
    return(0L)
  }
  msg <- report(path, check_file(path))
  if (nzchar(msg)) {
    cat(jsonlite::toJSON(
      list(
        hookSpecificOutput = list(
          hookEventName = "PostToolUse",
          additionalContext = msg
        )
      ),
      auto_unbox = TRUE
    ))
  }
  0L
}

args <- commandArgs(trailingOnly = TRUE)
quit(status = if (length(args)) main_files(args) else main_hook())
