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
  cited <- regmatches(yml, regexpr("(?<=myflora/pdf/)[^ ,)]+\\.pdf", yml, perl = TRUE))
  title <- sub("^\\s*title:\\s*", "", grep("^\\s*title:", yml, value = TRUE))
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
  theme = bs_theme(version = 5),
  fillable = TRUE,
  tags$head(
    tags$script(HTML(key_js)),
    tags$style(HTML(
      ".clause { font-size: 1.15rem; background: #fff8d6; padding: .5rem; }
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

  reviewed <- reactive({
    m <- marks()
    m$fingerprint[m$dataset == input$dataset]
  })

  observeEvent(input$dataset, queue(integer()))

  observeEvent(input$build, {
    d <- ds()$data
    if (input$skip_reviewed) {
      d <- filter(d, fingerprint %notin% reviewed())
    }
    if (input$mode == "random") {
      rows <- sample_rows(d, input$n, input$seed, input$k)
      queue_seed(as.integer(input$seed))
    } else {
      rows <- d$row_number
      queue_seed(NA_integer_)
    }
    # Order by page so a passage is read once for several rows.
    d <- filter(ds()$data, row_number %in% rows) |>
      arrange(pdf_page, row_number)
    queue(d$row_number)
    pos(1L)
    if (length(rows) == 0) {
      showNotification("No rows to review.", type = "warning")
    }
  })

  current <- reactive({
    req(length(queue()) > 0)
    filter(ds()$data, row_number == queue()[pos()])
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
    pos(min(max(1L, pos() + step), length(queue())))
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
    write_csv(mark, marks_path, na = "")
    marks(read_marks())
    move(1L)
  }
  walk(seq_along(verdicts), \(i) {
    observeEvent(input[[paste0("v", i)]], save_verdict(i))
  })
  observeEvent(input$verdict_key, save_verdict(input$verdict_key))

  output$progress <- renderText({
    if (length(queue()) == 0) {
      return("Pick a dataset, open its PDF, then build a queue.")
    }
    q <- filter(ds()$data, row_number %in% queue())
    done <- sum(q$fingerprint %in% reviewed())
    sprintf(
      "Row %d of %d · %d marked · %s",
      pos(),
      length(queue()),
      done,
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
      tags$span(r$trait, " (not in traits.yml)")
    } else {
      tooltip(tags$span(r$trait), info$label)
    }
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
        field("After substitution", r$substituted),
        field("Value type", r$value_type),
        field("Qualifier", r$commonness_qualifier),
        field("Entity measured", r$entity_measured),
        field("Section", r$source_section),
        field(
          "Page",
          sprintf("PDF %s · printed %s", r$pdf_page, r$printed_page)
        ),
        field("Notes", r$notes)
      )
    )
  })

  output$queue <- renderUI({
    req(length(queue()) > 0)
    d <- ds()$data[queue(), ]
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
