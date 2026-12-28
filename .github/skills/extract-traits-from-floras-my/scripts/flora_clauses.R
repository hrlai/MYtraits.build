# Clause-by-clause scripts for small families (Tipot_1995, Phoon_2012,
# SyahidaEmiza_2013). A taxon is a list of elements in text order: P() sets the
# printed page, S() the section, C() is one verbatim clause with its scorers. A
# scorer is a function of the clause that returns rows; a string "organ |
# character | detail" keeps the clause unmapped. `src` is the cited work of a
# value the flora takes from it. In clauses "--" stands for the printed range
# dash and " x " for the multiplication sign. Source flora_assemble.R too, and
# load the dictionary as `dict`.
#
#   galearia <- taxon("Galearia", "genus", P(340),
#     C("petals 5, free", n("flower_perianth_merism", "5"),
#       petal_fusion("free", "free")),
#     C("leaves 6--13 x 3--7 cm", lw("leaf", "6--13 x 3--7 cm")),
#     C("disc absent", "disc | presence"))

# Stops a scorer that read nothing: "7" without a unit gave no row (Picrasma,
# Kulip_1995 p. 435).
scored <- function(r, trait, x) {
  if (is.null(r) || !nrow(r)) {
    stop("Not scored: ", trait, " in '", x, "'")
  }
  r
}
to_print <- function(x) {
  str_replace_all(
    x,
    c("(?<=\\d|\\))--|--(?=\\d|\\))" = "\u2013", " x " = " \u00d7 ")
  )
}
P <- function(page) structure(list(page), class = "page")
S <- function(section) structure(list(section), class = "section")
C <- function(raw, ..., src = NA_character_) {
  structure(list(raw, list(...), src), class = "clause")
}
set_q <- function(r, q) if (is.null(q)) r else mutate(r, cq = q)
add_note <- function(r, note) if (is.na(note)) r else mutate(r, notes = note)

# Categorical: from the dictionary (scored on `x`, by default the clause), or
# an explicit source term and level.
k <- function(trait, x = NULL, clean = NULL, em = NA, q = NULL, note = NA) {
  function(raw) {
    r <- if (is.null(clean)) {
      flora_cat_rows(trait, coalesce(x, raw), dict, em = as.character(em))
    } else {
      flora_row(trait, x, clean, em = as.character(em), raw = raw)
    }
    scored(r, trait, raw) |> set_q(q) |> add_note(note)
  }
}
# Numeric value with its unit, "to 30 m", "495--610 kg/m3".
v <- function(trait, x, em = NA, q = NULL, note = NA) {
  function(raw) {
    flora_value_rows(trait, to_print(x), em = as.character(em)) |>
      scored(trait, x) |>
      set_q(q) |>
      add_note(note)
  }
}
# Length x width: "6--13 x 3--7 cm".
lw <- function(organ, x, em = NA) {
  function(raw) {
    flora_dim_rows(
      paste0(organ, c("_length", "_width")),
      to_print(x),
      flora_grab_dims,
      em = as.character(em)
    ) |>
      scored(organ, x)
  }
}
# Count: "4--5", "to 7"; "12 to many" and "5--many" give the minimum only.
n <- function(trait, x, em = NA, q = NULL, note = NA) {
  function(raw) {
    x <- str_replace(x, "(\\d)(--|-? (to|or) )many", "\\1 or more")
    flora_count_rows(
      trait,
      to_print(x),
      to_print(x),
      em = as.character(em)
    ) |>
      scored(trait, x) |>
      set_q(q) |>
      add_note(note)
  }
}

as_scorers <- function(f) if (is.function(f)) list(f) else as.list(f)
taxon <- function(name, rank, ..., region = NA_character_) {
  page <- NA_integer_
  section <- "Description"
  out <- list()
  for (e in list(...)) {
    if (inherits(e, "page")) {
      page <- as.integer(e[[1]])
    } else if (inherits(e, "section")) {
      section <- e[[1]]
    } else {
      raw <- to_print(e[[1]])
      rows <- map_dfr(list_flatten(map(e[[2]], as_scorers)), \(f) {
        if (is.function(f)) {
          return(f(raw))
        }
        w <- str_split_1(f, "\\s*\\|\\s*")
        flora_row(NA, NA, raw = raw) |>
          mutate(notes = flora_unmapped_note(w[1], w[2], w[3]))
      })
      stopifnot(nrow(rows) > 0)
      out[[length(out) + 1]] <- rows |>
        mutate(
          trait_value_raw = raw,
          piece_text = raw,
          source_section = section,
          printed_page = page,
          source_id = e[[3]]
        )
    }
  }
  bind_rows(out) |>
    mutate(block = name, rank = rank, population_region = region, .before = 1)
}
# Flower traits added to traits.yml in December 2026 (issue #290).
petal_shape <- function(term, clean = term, em = NA) {
  k("flower_petal_shape", term, clean, em = em)
}
petal_fusion <- function(term, clean) k("flower_petal_fusion", term, clean)
style_shape <- function(term) k("flower_style_shape", term, term)
filament_fusion <- function(term, clean, em = NA) {
  k("flower_filament_fusion_categorical", term, clean, em = em)
}
