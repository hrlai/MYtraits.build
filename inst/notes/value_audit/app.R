# Value audit: review flora-extracted trait values against the source PDF.
#
# Prototype for one reviewer with a local clone and the flora PDFs (#151).
# Left: one data.csv row at a time. Right: the PDF in the browser's own viewer,
# moved to the row's page. Marks are appended to marks.csv in this folder.
#
# Run from the repository root: uvr run inst/notes/value_audit/run.R
# See README.md in this folder.

library(shiny)
library(bslib)
library(dplyr)
library(readr)
library(purrr)
# The project .Rprofile attaches traits.build (and so dplyr) before stats, so
# stats::filter would otherwise mask the dplyr verb.
filter <- dplyr::filter

# runApp() sets the working directory to this folder.
app_dir <- getwd()
root <- normalizePath(file.path(app_dir, "..", "..", ".."))
marks_path <- file.path(app_dir, "marks.csv")
# Served to the browser as is: no upload, no copy (flora_fetch() writes here).
pdf_root <- file.path(root, "inst", "extdata", "myflora", "pdf")

verdicts <- c(
  correct = "Correct",
  wrong_value = "Wrong value",
  wrong_trait = "Wrong trait",
  wrong_taxon = "Wrong taxon",
  not_scorable = "Should not be scored",
  copy_down_fails = "Doesn't hold for this taxon"
)

# Order of ranks, to tell copy-down rows (value scored at a higher rank).
rank_order <- c(
  subvariety = 1,
  forma = 1,
  variety = 2,
  subspecies = 2,
  species = 3,
  species_group = 3.5,
  genus = 4,
  subfamily = 5,
  family = 6
)

# Fields that identify a row across rebuilds (flora_rebuild() renumbers rows).
fingerprint_cols <- c(
  "taxon_name",
  "taxon_rank",
  "trait",
  "value",
  "value_type",
  "unit",
  "trait_value_raw",
  "pdf_page"
)

# Datasets whose data.csv carries pdf_page, i.e. flora datasets.
list_datasets <- function() {
  files <- Sys.glob(file.path(root, "data", "*", "data.csv"))
  keep <- map_lgl(files, \(f) {
    "pdf_page" %in% names(read_csv(f, n_max = 0, show_col_types = FALSE))
  })
  sort(basename(dirname(files[keep])))
}

# PDFs under pdf_root, as paths relative to it (e.g. "TFSS/Dipterocarpaceae.pdf").
list_pdfs <- function() {
  sort(list.files(pdf_root, "\\.pdf$", recursive = TRUE, ignore.case = TRUE))
}

# Guess a dataset's PDF: the path its metadata.yml cites, else
# <FPM|TFSS>/<title>.pdf. "" when no such file is on disk.
guess_pdf <- function(id, pdfs) {
  yml <- readLines(file.path(root, "data", id, "metadata.yml"), warn = FALSE)
  cited <- regmatches(
    yml,
    regexpr("(?<=myflora/pdf/)[^ ,)]+\\.pdf", yml, perl = TRUE)
  )
  title <- sub("^\\s*title:\\s*", "", grepv("^\\s*title:", yml))
  flora <- if (any(grepl("Sabah and Sarawak", yml))) "TFSS" else "FPM"
  hits <- intersect(c(cited, paste0(flora, "/", title, ".pdf")), pdfs)
  if (length(hits) > 0) hits[1] else ""
}

read_dataset <- function(id) {
  dir <- file.path(root, "data", id)
  d <- read_csv(
    file.path(dir, "data.csv"),
    col_types = cols(.default = col_character())
  )
  meta <- yaml::read_yaml(file.path(dir, "metadata.yml"))
  subs <- bind_rows(map(meta$substitutions, as_tibble))
  # shortcut: whole-value match only; switch to traits.build's own
  # substitution code if multi-word values need splitting.
  if (nrow(subs) > 0) {
    subs <- distinct(subs, trait = trait_name, value = find, .keep_all = TRUE)
    d <- d |>
      left_join(
        select(subs, trait, value, substituted = replace),
        by = c("trait", "value")
      )
  } else {
    d$substituted <- NA_character_
  }
  num <- suppressWarnings(!is.na(as.numeric(d$value)))
  d <- d |>
    mutate(
      row_number = row_number(),
      copy_down = !is.na(rank_scored_from) &
        coalesce(rank_order[rank_scored_from] > rank_order[taxon_rank], FALSE),
      stratum = case_when(
        copy_down ~ "copy-down",
        num ~ "numeric",
        .default = "categorical"
      ),
      pdf_page = as.integer(pdf_page)
    )
  d$fingerprint <- map_chr(
    seq_len(nrow(d)),
    \(i) rlang::hash(unname(as.list(d[i, fingerprint_cols])))
  )
  list(
    data = d,
    questions = meta$questions,
    md5 = unname(tools::md5sum(file.path(dir, "data.csv")))
  )
}

read_marks <- function() {
  if (!file.exists(marks_path)) {
    return(tibble(
      dataset = character(),
      fingerprint = character(),
      verdict = character(),
      comment = character()
    ))
  }
  read_csv(marks_path, col_types = cols(.default = col_character())) |>
    # Latest mark per row wins; earlier lines stay in the file as history.
    slice_tail(n = 1, by = c(dataset, fingerprint))
}

# Random sample of n rows; with k > 0, at least k rows (or all) per stratum.
sample_rows <- function(d, n, seed, k) {
  set.seed(seed)
  picked <- integer()
  if (k > 0) {
    picked <- d |>
      group_by(stratum) |>
      slice_sample(n = k) |>
      pull(row_number)
  }
  rest <- setdiff(d$row_number, picked)
  extra <- max(0, n - length(picked))
  c(picked, rest[sample.int(length(rest), min(extra, length(rest)))])
}

trait_info <- local({
  traits <- yaml::read_yaml(file.path(root, "config", "traits.yml"))
  traits$traits$elements
})

# Per PDF page: its letters and digits in lower case, and the line of each.
# Matching on these alone ignores hyphens, line breaks and spacing.
index_pdf <- function(pdf) {
  map(pdftools::pdf_text(pdf), \(pg) {
    chars <- strsplit(pg, "")[[1]]
    keep <- grepl("[[:alnum:]]", chars)
    list(
      text = paste(tolower(chars[keep]), collapse = ""),
      line = cumsum(chars == "\n")[keep] + 1L
    )
  })
}

# Line on pdf_page where each row's clause starts; NA when not found (no text
# layer, or a transcription that differs from it).
# shortcut: pdf_text() keeps the page layout, so two-column pages interleave
# lines; switch to flora_read_pdf_lines() if such a flora is audited.
clause_lines <- function(d, pages) {
  key <- gsub("[^[:alnum:]]", "", tolower(d$trait_value_raw))
  map2_int(key, d$pdf_page, \(k, p) {
    if (is.na(k) || k == "" || is.na(p) || p > length(pages)) {
      return(NA_integer_)
    }
    # A shorter key as fallback: source fixes reword clauses after a few words.
    at <- regexpr(substr(k, 1, 30), pages[[p]]$text, fixed = TRUE)
    if (at < 0) {
      at <- regexpr(substr(k, 1, 15), pages[[p]]$text, fixed = TRUE)
    }
    if (at < 0) NA_integer_ else pages[[p]]$line[at]
  })
}

# Reading order: page, line, then within one clause min, max, extreme min,
# extreme max.
value_type_order <- c("minimum", "maximum", "mean", "mode")
order_rows <- function(d) {
  arrange(
    d,
    pdf_page,
    pdf_line,
    taxon_name,
    trait,
    coalesce(commonness_qualifier == "extreme_range", FALSE),
    match(value_type, value_type_order),
    row_number
  )
}

# The value (after substitution) against traits.yml; NULL when it passes.
value_problem <- function(r, info) {
  if (is.null(info)) {
    return(NULL)
  }
  v <- strsplit(coalesce(r$substituted, r$value), " ")[[1]]
  if (identical(info$type, "categorical")) {
    bad <- setdiff(v, names(info$allowed_values_levels))
    if (length(bad) > 0) {
      return(paste("Not a traits.yml level:", paste(bad, collapse = ", ")))
    }
    return(NULL)
  }
  # Other types (e.g. flowering_time's month string) are not checked.
  if (!identical(info$type, "numeric")) {
    return(NULL)
  }
  x <- suppressWarnings(as.numeric(v))
  if (anyNA(x)) {
    return("Not a number")
  }
  # Different units go through unit_conversions.csv; check only same units.
  if (
    identical(r$unit, info$units) &&
      any(x < info$allowed_values_min | x > info$allowed_values_max)
  ) {
    return(sprintf(
      "Outside traits.yml range %s to %s %s",
      info$allowed_values_min,
      info$allowed_values_max,
      info$units
    ))
  }
  NULL
}

# Definition and allowed values, in a popover opened from the trait name.
trait_popover <- function(r, info) {
  v <- strsplit(coalesce(r$substituted, r$value), " ")[[1]]
  allowed <- if (identical(info$type, "categorical")) {
    lv <- info$allowed_values_levels
    tags$dl(
      class = "levels",
      !!!imap(lv, \(desc, nm) {
        tagList(
          tags$dt(class = if (nm %in% v) "hit", nm),
          tags$dd(desc)
        )
      })
    )
  } else {
    tags$p(sprintf(
      "%s to %s %s",
      info$allowed_values_min,
      info$allowed_values_max,
      info$units
    ))
  }
  popover(
    tags$a(href = "#", class = "trait-link", r$trait),
    tags$p(tags$strong(info$label), tags$br(), info$description),
    if (!is.null(info$comments)) tags$p(class = "text-muted", info$comments),
    allowed,
    title = paste(r$trait, "·", info$type)
  )
}

# First words of the verbatim clause, for the viewer's phrase search.
search_phrase <- function(raw, n_words) {
  if (is.na(raw) || n_words == 0) {
    return("")
  }
  words <- strsplit(trimws(raw), "\\s+")[[1]]
  paste(head(words, n_words), collapse = " ")
}

field <- function(label, value) {
  if (is.null(value) || (is.character(value) && value %in% c(NA, ""))) {
    return(NULL)
  }
  tags$tr(tags$th(label), tags$td(value))
}

key_js <- "
document.addEventListener('keydown', function(e) {
  var t = e.target.tagName;
  if (t === 'INPUT' || t === 'TEXTAREA' || t === 'SELECT') return;
  if (e.key === 'j' || e.key === 'k') {
    Shiny.setInputValue('nav_key', e.key, {priority: 'event'});
  } else if (/^[1-6]$/.test(e.key)) {
    Shiny.setInputValue('verdict_key', Number(e.key), {priority: 'event'});
  }
});
Shiny.addCustomMessageHandler('set_pdf', function(src) {
  document.getElementById('pdf_frame').src = src;
});
Shiny.addCustomMessageHandler('copy_text', function(txt) {
  navigator.clipboard.writeText(txt);
});
"

ui <- page_sidebar(
  title = "MYtraits value audit",
  # The browser fetches the font; offline it falls back to the system font.
  theme = bs_theme(
    version = 5,
    base_font = font_collection(
      font_google("Fira Sans", local = FALSE),
      "system-ui",
      "sans-serif"
    )
  ),
  fillable = TRUE,
  tags$head(
    tags$script(HTML(key_js)),
    tags$style(HTML(
      ".row-pane { font-size: .85rem; }
       .clause { font-size: 1rem; background: #fff8d6; padding: .5rem; }
       .trait-link { text-decoration: underline dotted; color: inherit; }
       .value-problem { color: #b02a37; font-weight: 500; }
       .popover { --bs-popover-max-width: 28rem; }
       .popover-body { max-height: 60vh; overflow-y: auto; font-size: .8rem; }
       .levels dt { font-weight: 500; }
       .levels dt.hit { background: #fff8d6; }
       .levels dd { margin-bottom: .3rem; }
       .row-table th { padding-right: .75rem; font-weight: 500;
                       white-space: nowrap; vertical-align: top; }
       .queue { font-size: .85rem; max-height: 12rem; overflow-y: auto; }
       .queue a { display: block; text-decoration: none; }
       .queue a.current { font-weight: 700; }"
    ))
  ),
  sidebar = sidebar(
    width = 300,
    selectInput("dataset", "Dataset", choices = c("", list_datasets())),
    selectInput("pdf", "Source PDF", choices = c("", list_pdfs())),
    textInput("reviewer", "Reviewer"),
    radioButtons(
      "mode",
      "Rows",
      c("Random N" = "random", "All rows" = "all"),
      inline = TRUE
    ),
    conditionalPanel(
      "input.mode == 'random'",
      numericInput("n", "N", value = 20, min = 1),
      numericInput("seed", "Seed", value = sample.int(99999, 1), min = 1),
      numericInput(
        "k",
        "At least k per stratum (0 = off)",
        value = 3,
        min = 0
      )
    ),
    input_switch("skip_reviewed", "Skip rows already reviewed", TRUE),
    actionButton("build", "Build queue", class = "btn-primary"),
    accordion(
      open = FALSE,
      accordion_panel(
        "PDF viewer",
        numericInput(
          "search_words",
          "Search first n words of clause (0 = page only)",
          value = 6,
          min = 0
        ),
        input_switch("reload", "Reload PDF on each row", FALSE)
      )
    )
  ),
  layout_columns(
    col_widths = c(5, 7),
    card(
      class = "row-pane",
      card_header(textOutput("progress")),
      # The row scrolls; verdicts and comment stay in view in the footer.
      card_body(
        fillable = FALSE,
        uiOutput("row_card"),
        accordion(
          open = FALSE,
          accordion_panel("Queue", uiOutput("queue")),
          accordion_panel("Dataset questions", uiOutput("questions"))
        )
      ),
      card_footer(
        div(
          class = "d-flex flex-wrap gap-1 mb-2",
          !!!imap(unname(verdicts), \(v, i) {
            actionButton(
              paste0("v", i),
              paste0(i, " ", v),
              class = "btn-outline-secondary btn-sm"
            )
          })
        ),
        textAreaInput(
          "comment",
          NULL,
          placeholder = "Comment (type it before the verdict)",
          rows = 2,
          width = "100%"
        ),
        div(
          actionButton("prev", "Back (k)", class = "btn-sm"),
          actionButton("nxt", "Next (j)", class = "btn-sm"),
          actionButton("copy", "Copy clause", class = "btn-sm")
        )
      )
    ),
    card(
      full_screen = TRUE,
      tags$iframe(
        id = "pdf_frame",
        style = "width: 100%; height: 100%; border: 0;"
      )
    )
  )
)

server <- function(input, output, session) {
  if (dir.exists(pdf_root)) {
    addResourcePath("auditpdf", pdf_root)
  } else {
    showNotification(
      paste("No PDFs: download them into", pdf_root, "with flora_fetch()."),
      type = "error",
      duration = NULL
    )
  }

  ds <- reactive({
    req(input$dataset)
    read_dataset(input$dataset)
  })
  marks <- reactiveVal(read_marks())
  queue <- reactiveVal(integer())
  pos <- reactiveVal(1L)
  queue_seed <- reactiveVal(NA_integer_)
  reload_n <- reactiveVal(0L)

  observeEvent(input$dataset, {
    req(input$dataset)
    pdfs <- list_pdfs()
    updateSelectInput(
      session,
      "pdf",
      choices = c("", pdfs),
      selected = guess_pdf(input$dataset, pdfs)
    )
  })

  pdf_file <- reactive({
    req(input$pdf)
    md5 <- unname(tools::md5sum(file.path(pdf_root, input$pdf)))
    list(name = input$pdf, md5 = md5)
  })

  # The dataset's rows, with the line of each clause in the open PDF.
  rows <- reactive({
    d <- ds()$data
    d$pdf_line <- NA_integer_
    if (isTruthy(input$pdf)) {
      d$pdf_line <- clause_lines(d, index_pdf(file.path(pdf_root, input$pdf)))
    }
    d
  })

  reviewed <- reactive({
    m <- marks()
    m$fingerprint[m$dataset == input$dataset]
  })

  queue_done <- function() {
    sum(rows()$fingerprint[queue()] %in% reviewed())
  }

  observeEvent(input$dataset, queue(integer()))

  observeEvent(input$build, {
    d <- rows()
    if (input$skip_reviewed) {
      d <- filter(d, fingerprint %notin% reviewed())
    }
    if (input$mode == "random") {
      picked <- sample_rows(d, input$n, input$seed, input$k)
      queue_seed(as.integer(input$seed))
    } else {
      picked <- d$row_number
      queue_seed(NA_integer_)
    }
    # Reading order, so a passage is read once for several rows.
    d <- order_rows(filter(d, row_number %in% picked))
    queue(d$row_number)
    pos(1L)
    if (length(picked) == 0) {
      showNotification("No rows to review.", type = "warning")
    } else if (!isTruthy(input$pdf)) {
      showNotification(
        "No PDF open: rows are in page order only, not line order.",
        type = "warning"
      )
    }
  })

  current <- reactive({
    req(length(queue()) > 0)
    rows()[queue()[pos()], ]
  })

  # Move the viewer to the row's page and search the clause.
  observe({
    r <- current()
    f <- pdf_file()
    phrase <- search_phrase(r$trait_value_raw, input$search_words)
    frag <- paste0("#page=", r$pdf_page)
    if (phrase != "") {
      frag <- paste0(
        frag,
        "&search=",
        URLencode(phrase, reserved = TRUE),
        "&phrase=true"
      )
    }
    query <- ""
    if (input$reload) {
      reload_n(isolate(reload_n()) + 1L)
      query <- paste0("?v=", isolate(reload_n()))
    }
    session$sendCustomMessage(
      "set_pdf",
      paste0("auditpdf/", URLencode(f$name), query, frag)
    )
  })

  # Fill the comment box with the row's existing comment, if any.
  observeEvent(current(), {
    m <- marks()
    old <- m$comment[
      m$dataset == input$dataset & m$fingerprint == current()$fingerprint
    ]
    updateTextAreaInput(session, "comment", value = coalesce(old[1], ""))
  })

  move <- function(step) {
    n <- length(queue())
    if (step > 0 && pos() == n) {
      showNotification(
        sprintf("End of queue: %d of %d rows marked.", queue_done(), n),
        type = "warning"
      )
    }
    pos(min(max(1L, pos() + step), n))
  }
  observeEvent(input$nxt, move(1L))
  observeEvent(input$prev, move(-1L))
  observeEvent(input$nav_key, move(if (input$nav_key == "j") 1L else -1L))
  observeEvent(input$jump, pos(as.integer(input$jump)))
  observeEvent(input$copy, {
    session$sendCustomMessage("copy_text", current()$trait_value_raw)
  })

  save_verdict <- function(i) {
    r <- current()
    if (i == 6 && !r$copy_down) {
      showNotification(
        "Verdict 6 is for copy-down rows only.",
        type = "warning"
      )
      return()
    }
    if (!isTruthy(input$pdf)) {
      showNotification("Open the source PDF first.", type = "warning")
      return()
    }
    mark <- tibble(
      dataset = input$dataset,
      row_number = as.character(r$row_number),
      fingerprint = r$fingerprint,
      verdict = names(verdicts)[i],
      comment = input$comment,
      reviewer = input$reviewer,
      reviewed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      seed = as.character(queue_seed()),
      data_csv_md5 = ds()$md5,
      pdf_name = pdf_file()$name,
      pdf_md5 = pdf_file()$md5
    ) |>
      bind_cols(select(
        r,
        all_of(setdiff(
          names(r),
          c("row_number", "fingerprint", "copy_down", "stratum")
        ))
      ))
    mark <- mutate(mark, across(everything(), as.character))
    # Rewrite the whole file: datasets differ in their data.csv columns.
    if (file.exists(marks_path)) {
      mark <- bind_rows(
        read_csv(marks_path, col_types = cols(.default = col_character())),
        mark
      )
    }
    was_done <- queue_done()
    write_csv(mark, marks_path, na = "")
    marks(read_marks())
    n <- length(queue())
    if (queue_done() == n && was_done < n) {
      showModal(modalDialog(
        title = "Queue complete",
        sprintf("All %d rows in this queue are marked.", n),
        easyClose = TRUE
      ))
    } else {
      move(1L)
    }
  }
  walk(seq_along(verdicts), \(i) {
    observeEvent(input[[paste0("v", i)]], save_verdict(i))
  })
  observeEvent(input$verdict_key, save_verdict(input$verdict_key))

  output$progress <- renderText({
    if (length(queue()) == 0) {
      return("Pick a dataset, open its PDF, then build a queue.")
    }
    done <- queue_done()
    sprintf(
      "Row %d of %d · %d marked%s · %s",
      pos(),
      length(queue()),
      done,
      if (done == length(queue())) " · complete" else "",
      input$dataset
    )
  })

  output$row_card <- renderUI({
    r <- current()
    m <- marks()
    old <- m$verdict[
      m$dataset == input$dataset & m$fingerprint == r$fingerprint
    ]
    info <- trait_info[[r$trait]]
    trait_label <- if (is.null(info)) {
      tags$span(class = "value-problem", r$trait, " (not in traits.yml)")
    } else {
      trait_popover(r, info)
    }
    problem <- value_problem(r, info)
    rank <- r$taxon_rank
    if (r$copy_down) {
      rank <- paste0(rank, " (scored from ", r$rank_scored_from, ")")
    }
    tagList(
      if (length(old) > 0) {
        tags$p(tags$strong("Marked: "), verdicts[[old[1]]])
      },
      tags$p(class = "clause", r$trait_value_raw),
      tags$table(
        class = "row-table",
        field("Taxon", tags$em(r$taxon_name)),
        field("Rank", rank),
        field("Trait", trait_label),
        field("Value", paste(r$value, coalesce(r$unit, ""))),
        field(
          "traits.yml",
          if (!is.null(problem)) tags$span(class = "value-problem", problem)
        ),
        field("After substitution", r$substituted),
        field("Value type", r$value_type),
        field("Qualifier", r$commonness_qualifier),
        field("Entity measured", r$entity_measured),
        field("Section", r$source_section),
        field(
          "Page",
          sprintf(
            "PDF %s%s · printed %s",
            r$pdf_page,
            if (is.na(r$pdf_line)) "" else paste(" line", r$pdf_line),
            r$printed_page
          )
        ),
        field("Notes", r$notes)
      )
    )
  })

  output$queue <- renderUI({
    req(length(queue()) > 0)
    d <- rows()[queue(), ]
    done <- d$fingerprint %in% reviewed()
    div(
      class = "queue",
      imap(seq_len(nrow(d)), \(i, j) {
        tags$a(
          href = "#",
          class = if (i == pos()) "current",
          onclick = sprintf(
            "Shiny.setInputValue('jump', %d, {priority: 'event'}); return false;",
            i
          ),
          sprintf(
            "%s p.%s  %s · %s",
            if (done[i]) "✓" else "·",
            d$pdf_page[i],
            d$taxon_name[i],
            d$trait[i]
          )
        )
      })
    )
  })

  output$questions <- renderUI({
    q <- ds()$questions
    if (length(q) == 0) {
      return(tags$p("None."))
    }
    tagList(imap(q, \(txt, nm) tags$p(tags$strong(nm), ": ", txt)))
  })
}

shinyApp(ui, server)
