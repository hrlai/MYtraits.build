# Build raw/trait_data.csv for Parris (2010), Grammitidaceae, Flora of
# Peninsular Malaysia Series I vol. 1: 131--206. Run from the repository root.
#
# Born-digital PDF: rows come from the PDF text layer (segment_source.R). The 52
# species descriptions follow one template, "Stipes <size>; <hairs>. Laminae
# <size, shape, apex, base, division>, pinnae <pairs>, longest pinnae <size,
# shape, apex, margin>; <hairs>; ...", so the first clauses of the stipe and
# lamina sentences are read by script, one organ segment at a time, with the
# shared dictionary. Hairs, substrate, height on the host and all genus and
# family statements are scored by hand in the tables below, each checked
# against the text. Every clause that is not scored stays verbatim as an
# unmapped row. Fern mappings follow SKILL.md step 4 "Ferns". Writes
# trait_data.csv, unmapped_terms.csv and taxon_flags.csv.
source("data/Parris_2010/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

traits <- yaml::read_yaml("config/traits.yml")$traits$elements
PM <- "Peninsular Malaysia"
FAM <- "Grammitidaceae"

fixes <- read_csv(
  "data/Parris_2010/raw/source_fixes.csv",
  col_types = cols(.default = "c"),
  na = ""
)
paras <- paras |>
  filter(rank %in% c("family", "genus", "species")) |>
  mutate(
    text_n = flora_norm(flora_apply_fixes(
      text,
      fixes,
      as.character(printed_page)
    ))
  )
ranks <- paras |> distinct(block, rank)
species <- ranks$block[ranks$rank == "species"]
genera <- ranks$block[ranks$rank == "genus"]
stopifnot(length(species) == 52, length(genera) == 12)

# ---- dictionary ---------------------------------------------------------------

dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
# Terms of this treatment. "Linear-lanceolate" and the like have no level of
# their own; traits.yml gives "linear_oblanceolate" as a synonym of
# narrowly_oblanceolate, and the lanceolate pair follows it.
local_terms <- list(
  leaf_shape = c(
    "\\b(semicircular|square)\\b" = "",
    "\\bnarrow(ly)? triangular-oblong\\b" = "narrowly_triangular narrowly_oblong",
    "\\bnarrow(ly)? triangular\\b" = "narrowly_triangular",
    "\\b(linear-|narrowly )oblanceolate\\b" = "narrowly_oblanceolate",
    "\\b(linear-|narrowly )lanceolate\\b" = "narrowly_lanceolate",
    "\\blinear-elliptic\\b" = "linear_elliptical",
    "\\bspathulate-oblong\\b" = "spathulate oblong"
  )
)
for (t in names(local_terms)) {
  dict[[t]] <- c(local_terms[[t]], dict[[t]])
}

# ---- helpers ------------------------------------------------------------------

page_of <- function(p, fragment) {
  pos <- str_locate(p$text_n, fixed(str_sub(fragment, 1, 40)))[1, 1]
  stopifnot(!is.na(pos))
  flora_page_at(p, pos)
}
unmapped <- function(
  raw,
  organ,
  character = if (str_detect(raw, "\\bhairs?\\b")) {
    "indumentum"
  } else {
    flora_character_of(raw)
  }
) {
  flora_row(
    NA_character_,
    NA_character_,
    notes = flora_unmapped_note(organ, character),
    raw = raw
  ) |>
    mutate(value_type = NA_character_)
}
add_note <- function(r, n) {
  if (!is.null(r) && !is.na(n)) {
    r$notes <- if_else(is.na(r$notes), n, paste(r$notes, n))
  }
  r
}

n_stipe <- "Stipe scored as petiole (SKILL.md step 4, Ferns)."
n_wing <- "Lamina wing reaching the base of the stipe; 'winged' is a synonym of decurrent (Parris_2010 question 11). The alternative, a stipe without a wing, has no level here."
n_lam <- "Lamina length scored as leaf length; excludes the stipe (SKILL.md step 4, Ferns)."
n_longest <- "Size of the longest pinnae or lobes (Parris_2010 question 7)."
n_plus <- "Printed with '+' after the largest value: the largest lamina seen was incomplete, so the maximum is a lower bound (Parris_2010 question 9)."
n_lobe <- "Lamina lobes cut more than half-way to the rachis scored as leaflets (Parris_2010 question 4)."
n_deep <- "'Deeply' pinnately divided or lobed: the key defines it as half-way or more to the midvein (Parris_2010 question 2)."

# "a x b mm": two traits. "+" marks an incomplete maximum.
dims <- function(x, traits_k, em, notes = NA_character_) {
  plus <- str_detect(x, "\\d\\+")
  # "up to a x b" gives two maxima
  txt <- x |>
    str_remove_all("(?<=\\d)\\+") |>
    str_replace("\\bup to\\b", "to")
  flora_dim_rows(traits_k, txt, flora_grab_dims, em) |>
    mutate(trait_value_raw = x) |>
    add_note(notes) |>
    mutate(
      notes = if_else(
        plus & str_detect(trait, "length") & value_type == "maximum",
        paste(notes, n_plus),
        notes
      )
    )
}
pairs <- function(x, em, notes = NA_character_) {
  num <- str_match(x, "((?:c\\. )?\\d[\\d–]*)\\+? pairs")[, 2]
  r <- flora_count_rows(
    "leaflet_count",
    x,
    num,
    em,
    notes,
    unit = "pairs",
    cq_text = num
  )
  if (str_detect(x, "\\d\\+")) {
    r <- r |>
      mutate(
        notes = if_else(
          value_type == "maximum",
          str_squish(paste(coalesce(notes, ""), n_plus)),
          notes
        )
      )
  }
  r
}

# ---- species: size, shape and division ----------------------------------------

# Organ segments of the first lamina clause. `leaflet` segments give leaflet
# traits; the others are kept unmapped.
seg_re <- paste0(
  ", (?=(uppermost sterile pinnae|longest (fertile |sterile )?pinnae|",
  "longest (fertile |sterile )?(primary |secondary )?lobes|",
  "(fertile|sterile) (pinnae|lobes)|(primary |secondary )?lobes|",
  "pinnae)\\b)"
)
head_re <- paste0(
  "^(uppermost sterile pinnae|longest (fertile |sterile )?pinnae|",
  "longest (fertile |sterile )?(primary |secondary )?lobes|",
  "(fertile|sterile) (pinnae|lobes)|(primary |secondary )?lobes|pinnae)\\b"
)
# Lamina cut into lobes, not pinnae: lobes more than half-way scored as leaflets
lobed_laminae <- c("Oreogrammitis setulifera", "Radiogrammitis subpinnatifida")

# Join the comma chunks of one statement: a list of shapes, or a list of apex
# terms closed by "at apex".
apex_term <- paste0(
  "^((usually|sometimes|rarely) )?(bluntly )?",
  "(acute|obtuse|acuminate|emarginate)( (to|or) (bluntly )?",
  "(acute|obtuse|acuminate|emarginate))*$"
)
kind_of <- function(x) {
  case_when(
    str_detect(x, "×") & str_detect(x, "\\d+ pairs|wing") ~ "other",
    str_detect(x, "× .*(folded)$") & !str_detect(x, "unfolded") ~ "other",
    str_detect(x, "×") ~ "dims",
    str_detect(x, "\\d\\+? pairs") ~ "pairs",
    str_detect(x, "teeth |2 teeth|single tooth.*upper margin$") &
      !str_detect(x, "^entire") ~ "other",
    str_detect(x, "shape of apex unknown|crisped|thickened|decurrent|sessile") ~
      "other",
    str_detect(x, "at apex$|^apex ") | str_detect(x, apex_term) ~ "apex",
    str_detect(x, "at base$") ~ "base",
    str_detect(x, "^undulate|^sometimes undulate") ~ "posture",
    str_detect(x, "^(entire|(sometimes )?(slightly )?crenulate)") ~ "margin",
    str_detect(x, "\\bwing\\b|^pinnate|bipinnat|lobed|divided|^with ") ~
      "division",
    str_detect(x, "when folded$") ~ "shape_folded",
    str_detect(
      x,
      paste0(
        "linear|lanceolate|elliptic|oblong|triangular|ovate|spathulate|",
        "falcate|square"
      )
    ) ~ "shape",
    .default = "other"
  )
}

division_rows <- function(b, x) {
  pinnate <- str_detect(x, "^pinnate\\b")
  deep <- str_detect(x, "deeply")
  if (str_detect(x, "bipinnat")) {
    return(flora_row(
      "leaf_lamina_division",
      "bipinnatifid bipinnate",
      em = "lamina",
      raw = x
    ))
  }
  if (str_detect(x, "very shallowly lobed")) {
    return(flora_row(
      "leaf_lobation",
      "very shallowly lobed",
      "lobed_shallow",
      em = "lamina",
      raw = x
    ))
  }
  term <- if (deep) str_extract(x, "deeply pinnately (divided|lobed)")
  if (!pinnate && !deep) {
    stopifnot(b == "Xiphopterella sparsipilosa")
    return(flora_row(
      "leaf_lamina_division",
      "pinnately divided",
      "pinnately_lobed",
      em = "lamina",
      notes = "Not 'deeply': lobes cut about 60% of the way to the rachis (wing 1.0-1.9 mm wide, lobes 2 mm long).",
      raw = x
    ))
  }
  value <- c(if (pinnate) "pinnate", term)
  level <- c(if (pinnate) "pinnately_compound", if (deep) "pinnatipartite")
  bind_rows(
    flora_row(
      "leaf_lamina_division",
      paste(str_replace_all(value, " ", "_"), collapse = " "),
      paste(level, collapse = " "),
      em = "lamina",
      notes = if (deep) n_deep else NA_character_,
      raw = x
    ),
    if (pinnate && !deep) {
      flora_row(
        "leaf_compoundness",
        "pinnate",
        "compound",
        em = "lamina",
        raw = x
      )
    },
    if (deep && !pinnate) {
      flora_row(
        "leaf_lobation",
        term,
        "lobed_deep",
        em = "lamina",
        notes = n_deep,
        raw = x
      )
    }
  )
}

margin_rows <- function(x, em) {
  crenate <- str_detect(x, "crenulate|crenate")
  part <- str_detect(x, "crenate towards base")
  value <- c(
    if (str_detect(x, "^entire")) "entire",
    if (crenate && !part) str_extract(x, "crenulate|crenate")
  )
  level <- c(
    if (str_detect(x, "^entire")) "entire",
    if (crenate && !part) "toothed_crenate"
  )
  bind_rows(
    flora_row(
      "leaf_margin",
      paste(value, collapse = " "),
      paste(level, collapse = " "),
      cq = case_when(
        str_detect(x, "rarely lobed|crenate towards base") ~ "usually",
        str_detect(x, "^sometimes") ~ "sometimes",
        .default = NA_character_
      ),
      em = em,
      notes = case_when(
        part ~ "'Often slightly crenate towards base' not scored: part of the margin only.",
        str_detect(
          x,
          "lobed"
        ) ~ "'Entire or lobed': the lobed alternative is not scored.",
        str_detect(
          x,
          "single tooth"
        ) ~ "The alternative, a single tooth on the upper margin, is not scored.",
        .default = NA_character_
      ),
      raw = x
    ),
    if (part) unmapped(x, em, "margin")
  )
}

segment_rows <- function(b, s) {
  head <- str_extract(s, head_re)
  body <- str_squish(str_remove(s, head_re))
  em <- coalesce(head, "lamina")
  lobes <- str_detect(em, "lobes")
  scored <- !lobes |
    b %in% lobed_laminae |
    (b == "Themelium tenuisectum" & str_detect(em, "lobes"))
  if (str_detect(em, "^uppermost") || !scored) {
    return(unmapped(s, if (lobes) "lobes" else "pinnae"))
  }
  note_em <- if (lobes) n_lobe else NA_character_
  ch <- flora_split_pieces(body, ",")
  kind <- kind_of(ch)
  # "acute to obtuse, rarely emarginate, at apex": one apex statement
  # "broadly triangular, falcate or ... when folded": one shape statement
  if (any(kind == "shape_folded")) {
    last <- max(which(kind == "shape_folded"))
    k <- last
    while (k > 1 && kind[k - 1] == "shape" && !str_detect(ch[k - 1], "when")) {
      k <- k - 1
      kind[k] <- "shape_folded"
    }
  }
  run <- cumsum(c(TRUE, kind[-1] != kind[-length(kind)] | kind[-1] == "other"))
  if (!length(ch)) {
    return(NULL)
  }
  map(split(seq_along(ch), run), \(i) {
    x <- paste(ch[i], collapse = ", ")
    kd <- kind[i[1]]
    size_t <- if (em == "lamina") {
      c("leaf_length", "leaf_width")
    } else {
      c("leaflet_length", "leaflet_width")
    }
    r <- switch(
      kd,
      dims = dims(
        x,
        size_t,
        em,
        if (em == "lamina") {
          n_lam
        } else {
          str_squish(paste(
            if (str_detect(em, "longest")) n_longest,
            coalesce(note_em, "")
          ))
        }
      ),
      pairs = pairs(x, em, note_em),
      apex = flora_cat_rows("leaf_apex_shape", x, dict, em) |>
        add_note(note_em),
      base = flora_cat_rows("leaf_base_shape", x, dict, em),
      shape = flora_cat_rows("leaf_shape", x, dict, em) |> add_note(note_em),
      margin = margin_rows(x, em),
      posture = flora_row(
        "leaf_margin_posture",
        "undulate",
        cq = "sometimes",
        em = em,
        raw = x
      ),
      division = if (em == "lamina") division_rows(b, x)
    )
    # terms with no level stay visible as unmapped rows
    left <- if (is.null(r)) {
      unmapped(
        x,
        em,
        switch(
          kd,
          division = "lobing",
          shape_folded = "shape",
          shape = "shape",
          apex = "apex shape",
          flora_character_of(x)
        )
      )
    } else if (kd == "apex" && str_detect(x, "emarginate")) {
      unmapped(x, em, "apex shape")
    } else if (kd == "shape" && str_detect(x, "semicircular|square")) {
      unmapped(x, em, "shape")
    }
    bind_rows(r, left)
  }) |>
    bind_rows()
}

organ_of <- function(x, sentence) {
  hit <- str_match(
    x,
    paste0(
      "(?i)^(phyllopodia|rhizome scales|rhizomes?|vascular system|stipes|",
      "rachis|midvein|pinna midvein|lateral veins|veins|vein|branch endings|",
      "soral pouches|sori|sporangia|spores|gametophytes|hydathodes|texture|",
      "fertile pinnae|pinnae|laminae|fronds|hairs)\\b"
    )
  )[, 2]
  organ <- coalesce(
    str_to_lower(hit),
    str_to_lower(str_extract(
      sentence,
      "^(Phyllopodia|Rhizome|Stipes|Laminae|Sori|Soral|Sporangia|Hairs)"
    ))
  )
  case_when(
    # not `lamina`: flora_vein_hairs() would score the clause again
    str_detect(organ, "lamina|frond") & str_detect(x, "\\bhairs\\b|glabrous") ~
      "frond",
    str_detect(organ, "^(lateral )?veins?$|branch endings|midvein") &
      str_detect(x, "\\bhairs\\b") ~ "frond",
    str_detect(organ, "lamina|frond|texture") ~ "lamina",
    str_detect(organ, "vein|branch endings|hydathod") ~ "veins",
    str_detect(organ, "^sor") ~ "sori",
    str_detect(organ, "^rhizome$") ~ "rhizome scales",
    organ == "stipes" ~ "stipe",
    is.na(organ) ~ "plant",
    .default = organ
  )
}

desc <- paras |> filter(section == "Description")
sentences <- map(seq_len(nrow(desc)), \(r) {
  p <- desc[r, ]
  map(flora_split_sentences(p$text_n), \(s) {
    pg <- page_of(p, s)
    cl <- flora_split_pieces(str_remove(s, "\\.$"), ";")
    tibble(
      block = p$block,
      rank = p$rank,
      sentence = s,
      clause = cl,
      j = seq_along(cl),
      pdf_page = map_int(cl, \(x) as.integer(page_of(p, x)[["pdf"]])),
      printed_page = map_int(cl, \(x) as.integer(page_of(p, x)[["printed"]]))
    )
  })
}) |>
  bind_rows()

parse_clause <- function(b, rank, sentence, clause, j) {
  if (rank == "species" && j == 1 && str_detect(clause, "^Laminae")) {
    segs <- str_split_1(str_remove(clause, "^Laminae "), seg_re)
    return(map(segs, \(s) segment_rows(b, s)) |> bind_rows())
  }
  if (rank == "species" && j == 1 && str_detect(clause, "^Stipes.*×")) {
    size <- str_extract(clause, "((up to|c\\.) )?[\\d.–]+ × .*? mm")
    return(bind_rows(
      dims(size, c("petiole_length", "petiole_width"), "stipe", n_stipe),
      if (str_detect(clause, "^Stipes winged to base")) {
        flora_row(
          "petiole_shape",
          "winged",
          "decurrent",
          em = "stipe",
          notes = n_wing,
          raw = clause
        )
      },
      if (str_detect(clause, "winged|absent|hairs|glabrous")) {
        unmapped(
          clause,
          "stipe",
          if (str_detect(clause, "hairs|glabrous")) "indumentum" else "wings"
        )
      }
    ))
  }
  unmapped(clause, organ_of(clause, sentence))
}
own_desc <- pmap(
  sentences |> select(b = block, rank, sentence, clause, j),
  parse_clause
) |>
  map2(seq_len(nrow(sentences)), \(r, i) {
    r |>
      mutate(
        block = sentences$block[i],
        rank = sentences$rank[i],
        pdf_page = sentences$pdf_page[i],
        printed_page = sentences$printed_page[i],
        source_section = "Description"
      )
  }) |>
  bind_rows()

# ---- hand-scored statements ---------------------------------------------------

# One row for a statement of `block`; `fragment` must occur in the section.
k <- function(
  block,
  fragment,
  trait,
  value,
  clean = value,
  q = NA_character_,
  em = NA_character_,
  notes = NA_character_,
  section = "Description",
  vt = "mode",
  unit = NA_character_
) {
  p <- paras |> filter(.data$block == .env$block, .data$section == .env$section)
  p <- p[str_detect(p$text_n, fixed(fragment)), ]
  if (nrow(p) != 1) {
    stop(block, ": '", fragment, "' found in ", nrow(p), " paragraphs")
  }
  pg <- page_of(p, fragment)
  flora_row(trait, value, clean, vt, unit, q, em, notes, fragment) |>
    mutate(
      block = p$block,
      rank = p$rank,
      pdf_page = as.integer(pg[["pdf"]]),
      printed_page = as.integer(pg[["printed"]]),
      source_section = section
    )
}

# Genus and family descriptions.
la <- "lamina"
n_div <- "Range of lamina division in the genus; not copied to species."
n_whorl <- "Stipes borne in whorls on a radial rhizome (Parris_2010 question 5)."
n_rows <- "Stipes borne in two rows on a dorsiventral rhizome (Parris_2010 question 5)."
whorls <- c(
  "Acrosorus",
  "Calymmodon",
  "Dasygrammitis",
  "Radiogrammitis",
  "Scleroglossum",
  "Tomophyllum",
  "Xiphopterella"
)
two_rows <- setdiff(genera, whorls)
texture <- tribble(
  ~block            , ~fragment                                   , ~level                  ,
  "Acrosorus"       , "texture thinly coriaceous to coriaceous"   , "coriaceous"            ,
  "Calymmodon"      , "texture membranous to thinly coriaceous"   , "membranous coriaceous" ,
  "Chrysogrammitis" , "texture membranous to thinly coriaceous"   , "membranous coriaceous" ,
  "Ctenopterella"   , "texture thinly to thickly coriaceous"      , "coriaceous"            ,
  "Dasygrammitis"   , "texture membranous to coriaceous"          , "membranous coriaceous" ,
  "Oreogrammitis"   , "texture membranous to thinly coriaceous"   , "membranous coriaceous" ,
  "Prosaptia"       , "texture thinly coriaceous to coriaceous"   , "coriaceous"            ,
  "Radiogrammitis"  , "texture membranous to thinly coriaceous"   , "membranous coriaceous" ,
  "Scleroglossum"   , "texture thinly to very thickly coriaceous" , "coriaceous"            ,
  "Themelium"       , "texture thinly coriaceous to coriaceous"   , "coriaceous"            ,
  "Tomophyllum"     , "texture membranous to thinly coriaceous"   , "membranous coriaceous" ,
  "Xiphopterella"   , "texture thinly coriaceous to coriaceous"   , "coriaceous"
)
division <- tribble(
  ~block            , ~fragment                                                         , ~level                               ,
  "Acrosorus"       , "deeply pinnately divided to pinnate"                             , "pinnatipartite pinnately_compound"  ,
  "Calymmodon"      , "deeply pinnately divided to narrow wing along rachis or pinnate" , "pinnatipartite pinnately_compound"  ,
  "Chrysogrammitis" , "deeply pinnately divided or pinnate"                             , "pinnatipartite pinnately_compound"  ,
  "Ctenopterella"   , "Laminae long-attenuate at base, pinnate"                         , "pinnately_compound"                 ,
  "Dasygrammitis"   , "Laminae deeply pinnately lobed to pinnate"                       , "pinnatipartite pinnately_compound"  ,
  "Prosaptia"       , "Laminae deeply pinnately divided to pinnate"                     , "pinnatipartite pinnately_compound"  ,
  "Themelium"       , "Laminae pinnate, pinnae deeply pinnately lobed"                  , "pinnately_compound"                 ,
  "Tomophyllum"     , "Fronds pinnately lobed to pinnate"                               , "pinnately_lobed pinnately_compound" ,
  "Xiphopterella"   , "Laminae deeply pinnately lobed or pinnate"                       , "pinnatipartite pinnately_compound"
)
genus_rows <- bind_rows(
  map(whorls, \(g) {
    k(
      g,
      "stipes in whorls",
      "leaf_phyllotaxis",
      "in_whorls",
      "whorled",
      em = "stipe",
      notes = n_whorl
    )
  }),
  map(two_rows, \(g) {
    k(
      g,
      "stipes in two rows",
      "leaf_arrangement",
      "in_two_rows",
      "distichous",
      em = "stipe",
      notes = n_rows
    )
  }),
  pmap(texture, \(block, fragment, level) {
    k(
      block,
      fragment,
      "leaf_constitution",
      str_replace_all(str_remove(fragment, "texture "), " ", "_"),
      level,
      em = la
    )
  }),
  pmap(division, \(block, fragment, level) {
    k(
      block,
      fragment,
      "leaf_lamina_division",
      str_replace(level, "pinnatipartite", "deeply_divided"),
      level,
      em = la,
      notes = if (str_detect(level, " ")) {
        str_squish(paste(n_div, if (str_detect(fragment, "deeply")) n_deep))
      } else if (block == "Themelium") {
        "Pinnate with deeply lobed pinnae; the species is scored bipinnatifid to bipinnate."
      } else {
        NA_character_
      }
    )
  }),
  map(c("Ctenopterella", "Themelium"), \(g) {
    k(
      g,
      division$fragment[division$block == g],
      "leaf_compoundness",
      "pinnate",
      "compound",
      em = la
    )
  }),
  map(c("Acrosorus", "Calymmodon", "Dasygrammitis"), \(g) {
    k(g, "pinnae entire", "leaf_margin", "entire", em = "pinnae")
  }),
  k("Acrosorus", "Laminae linear in outline", "leaf_shape", "linear", em = la),
  k(
    "Scleroglossum",
    # not "winged to base": "to" reads as an alternative in the copy-down
    "Stipes winged",
    "petiole_shape",
    "winged",
    "decurrent",
    em = "stipe",
    notes = "'Winged' is a synonym of decurrent (Parris_2010 question 11)."
  ),
  k(
    "Scleroglossum",
    "Laminae narrowly oblanceolate to linear-oblanceolate",
    "leaf_shape",
    "narrowly_oblanceolate linear-oblanceolate",
    "narrowly_oblanceolate",
    em = la
  ),
  k(
    "Scleroglossum",
    "long-attenuate at base, entire",
    "leaf_margin",
    "entire",
    em = la
  ),
  map(c("Calymmodon", "Chrysogrammitis"), \(g) {
    k(
      g,
      "obtuse to acute at apex",
      "leaf_apex_shape",
      "obtuse acute",
      em = la
    )
  }),
  k(
    "Scleroglossum",
    "acute to obtuse at apex",
    "leaf_apex_shape",
    "acute obtuse",
    em = la
  ),
  map(
    c("Calymmodon", "Chrysogrammitis", "Ctenopterella", "Scleroglossum"),
    \(g) {
      k(
        g,
        "long-attenuate at base",
        "leaf_base_shape",
        "long-attenuate",
        "attenuate",
        em = la
      )
    }
  ),
  k(
    FAM,
    "Laminae simple to tripinnatifid",
    "leaf_compoundness",
    "simple tripinnatifid",
    "simple compound",
    em = la,
    notes = "Range of the whole family; not copied."
  ),
  k(
    FAM,
    "glabrous or with hairs of various types",
    "leaf_hairs_adult_leaves",
    "glabrous hairs",
    "glabrous hairy",
    em = la
  )
)

# ---- species: hairs -----------------------------------------------------------

# Read from the hair clause of the lamina sentence. The density words are
# defined on p. 132 per mm2 ("occasional" is less than 1), so they are not
# commonness words. Only hairs on the lamina surface or its midvein (pinna
# midvein in divided laminae) are scored; species with hairs on the rachis or
# margin alone, or "glabrous or with" such hairs, are not
# (Parris_2010 question 3).
hair_blade <- c(
  "Dasygrammitis brevivenosa",
  "Dasygrammitis fuscata",
  "Dasygrammitis malaccana",
  "Dasygrammitis mollicoma",
  "Oreogrammitis crispatula",
  "Oreogrammitis jeraiensis",
  "Oreogrammitis knutsfordiana",
  "Oreogrammitis kunstleri",
  "Oreogrammitis malayensis",
  "Oreogrammitis reinwardtii",
  "Oreogrammitis setulifera",
  "Oreogrammitis vittariifolia",
  "Prosaptia alata",
  "Prosaptia barathrophylla",
  "Prosaptia obliquata",
  "Prosaptia pectinata",
  "Radiogrammitis holttumii",
  "Radiogrammitis multifolia",
  "Radiogrammitis peninsularis",
  "Radiogrammitis pseudoxiphopteris",
  "Tomophyllum callophyllum",
  "Tomophyllum subminutum"
)
hair_midrib <- c(
  "Calymmodon conduplicatus",
  "Oreogrammitis adspersa",
  "Oreogrammitis congener",
  "Oreogrammitis rivularis",
  "Oreogrammitis universa",
  "Prosaptia celebica",
  "Prosaptia contigua",
  "Prosaptia nutans"
)
hair_usually <- "Acrosorus friderici-et-pauli"
hair_sometimes <- c(
  "Acrosorus streptophyllus",
  "Calymmodon asiaticus",
  "Calymmodon gracilis",
  "Ctenopterella blechnoides",
  "Themelium tenuisectum"
)
hair_gland <- c("Chrysogrammitis glandulosa", "Chrysogrammitis musgraviana")
hair_none <- c("Calymmodon cucullatus", "Oreogrammitis caespitosa")
hair_varies <- c("Scleroglossum pusillum", "Scleroglossum sulcatum")

# Where the first hair type is qualified or on the rachis only, the hair type
# that decides the row.
hair_start <- c(
  "Ctenopterella blechnoides" = "1–5-forked",
  "Prosaptia celebica" = "simple non-septate hairs elsewhere",
  "Prosaptia contigua" = "1–3-forked",
  "Prosaptia obliquata" = "1–5-forked",
  "Prosaptia pectinata" = "1–3-forked"
)

hair_clause <- sentences |>
  filter(rank == "species", str_detect(sentence, "^Laminae"), j == 2)
hair_row <- function(b, level, q = NA_character_, midrib = FALSE) {
  x <- hair_clause$clause[hair_clause$block == b]
  stopifnot(length(x) == 1)
  at <- if (midrib) "midvein" else "surface of lamina"
  from <- if (b %in% names(hair_start)) {
    hair_start[[b]]
  } else {
    "(simple|\\d(–\\d)?-forked)"
  }
  frag <- if (level == "glabrous") {
    x
  } else if (level == "glabrous hairy") {
    str_extract(x, paste0("^glabrous or with .*?", at))
  } else {
    str_extract(
      x,
      paste0(from, "[^;]*? ", at)
    )
  }
  stopifnot(!is.na(frag))
  k(
    b,
    frag,
    "leaf_hairs_adult_leaves",
    str_replace(level, "hairy", "hairs"),
    level,
    q = q,
    em = la,
    notes = if (midrib) "Hairs stated on the midrib." else NA_character_
  )
}
hair_rows <- bind_rows(
  map(hair_blade, hair_row, "hairy"),
  map(hair_midrib, hair_row, "hairy", midrib = TRUE),
  map(hair_usually, hair_row, "hairy", q = "usually"),
  map(hair_sometimes, hair_row, "hairy", q = "sometimes"),
  map(hair_gland, hair_row, "glandular_pubescent"),
  map(hair_none, hair_row, "glabrous"),
  map(hair_varies, hair_row, "glabrous hairy")
)

# ---- Ecology: substrate, height on the host, growth form ----------------------

ep <- "epiphyte"
li <- "lithophyte"
te <- "terrestrial"
sub <- tribble(
  ~block                             , ~level        , ~q              ,
  FAM                                , ep            , "usually"       ,
  FAM                                , li            , "sometimes"     ,
  FAM                                , te            , "less commonly" ,
  "Acrosorus"                        , ep            , "usually"       ,
  "Acrosorus"                        , li            , "less commonly" ,
  "Calymmodon"                       , paste(ep, li) , NA              ,
  "Chrysogrammitis"                  , ep            , NA              ,
  "Ctenopterella"                    , ep            , "usually"       ,
  "Ctenopterella"                    , li            , "less commonly" ,
  "Dasygrammitis"                    , ep            , NA              ,
  "Oreogrammitis"                    , ep            , "usually"       ,
  "Oreogrammitis"                    , li            , "less commonly" ,
  "Prosaptia"                        , ep            , "usually"       ,
  "Prosaptia"                        , li            , "rarely"        ,
  "Radiogrammitis"                   , ep            , NA              ,
  "Scleroglossum"                    , ep            , NA              ,
  "Themelium"                        , paste(ep, te) , NA              ,
  "Tomophyllum"                      , ep            , "usually"       ,
  "Tomophyllum"                      , li            , "less commonly" ,
  "Xiphopterella"                    , paste(ep, li) , NA              ,
  "Acrosorus friderici-et-pauli"     , paste(ep, li) , NA              ,
  "Acrosorus streptophyllus"         , paste(ep, li) , NA              ,
  "Calymmodon asiaticus"             , li            , NA              ,
  "Calymmodon curtus"                , ep            , NA              ,
  "Calymmodon gracilis"              , ep            , NA              ,
  "Chrysogrammitis musgraviana"      , ep            , NA              ,
  "Ctenopterella blechnoides"        , paste(ep, li) , NA              ,
  "Ctenopterella khaoluangensis"     , ep            , NA              ,
  "Dasygrammitis brevivenosa"        , paste(ep, li) , "usually"       ,
  "Dasygrammitis brevivenosa"        , te            , "sometimes"     ,
  "Dasygrammitis fuscata"            , ep            , "usually"       ,
  "Dasygrammitis fuscata"            , paste(li, te) , "sometimes"     ,
  "Dasygrammitis malaccana"          , ep            , NA              ,
  "Dasygrammitis mollicoma"          , ep            , NA              ,
  "Oreogrammitis adspersa"           , paste(ep, te) , NA              ,
  "Oreogrammitis caespitosa"         , ep            , NA              ,
  "Oreogrammitis congener"           , ep            , NA              ,
  "Oreogrammitis crispatula"         , ep            , NA              ,
  "Oreogrammitis jeraiensis"         , paste(ep, li) , NA              ,
  "Oreogrammitis knutsfordiana"      , li            , NA              ,
  "Oreogrammitis malayensis"         , ep            , NA              ,
  "Oreogrammitis reinwardtii"        , ep            , NA              ,
  "Oreogrammitis rivularis"          , li            , NA              ,
  "Oreogrammitis setulifera"         , ep            , NA              ,
  "Oreogrammitis universa"           , li            , "usually"       ,
  "Oreogrammitis universa"           , ep            , "rarely"        ,
  "Prosaptia alata"                  , paste(ep, li) , NA              ,
  "Prosaptia barathrophylla"         , paste(ep, li) , NA              ,
  "Prosaptia celebica"               , ep            , NA              ,
  "Prosaptia contigua"               , paste(ep, li) , NA              ,
  "Prosaptia nutans"                 , ep            , NA              ,
  "Prosaptia obliquata"              , paste(ep, li) , NA              ,
  "Prosaptia pectinata"              , paste(ep, li) , "usually"       ,
  "Prosaptia pectinata"              , te            , "rarely"        ,
  "Radiogrammitis holttumii"         , ep            , NA              ,
  "Radiogrammitis multifolia"        , paste(ep, li) , NA              ,
  "Radiogrammitis peninsularis"      , ep            , NA              ,
  "Radiogrammitis pseudoxiphopteris" , ep            , NA              ,
  "Scleroglossum debile"             , paste(ep, li) , NA              ,
  "Scleroglossum pusillum"           , ep            , NA              ,
  "Scleroglossum sulcatum"           , ep            , NA              ,
  "Themelium tenuisectum"            , paste(ep, te) , NA              ,
  "Tomophyllum callophyllum"         , paste(ep, li) , NA              ,
  "Tomophyllum inconspicuum"         , ep            , NA              ,
  "Tomophyllum subminutum"           , ep            , NA              ,
  "Xiphopterella govidjoaense"       , ep            , NA              ,
  "Xiphopterella gracilis"           , li            , NA              ,
  "Xiphopterella hieronymusii"       , ep            , NA              ,
  "Xiphopterella sparsipilosa"       , ep            , NA
)
eco <- paras |> filter(section == "Ecology")
stopifnot(nrow(eco) == 65, all(sub$block %in% eco$block))
# every Ecology text naming a substrate is in the table, and each scored level
# is named in the text
eco_re <- c(
  epiphyte = "epiphyt",
  lithophyte = "lithophyt",
  terrestrial = "terrestrial"
)
eco |>
  select(block, text_n) |>
  pwalk(\(block, text_n) {
    named <- names(eco_re)[str_detect(
      text_n,
      regex(eco_re, ignore_case = TRUE)
    )]
    scored <- unlist(str_split(sub$level[sub$block == block], " "))
    if (!setequal(named, scored)) {
      stop(block, ": substrate table and Ecology text differ")
    }
  })
sub_rows <- pmap(sub, \(block, level, q) {
  tx <- eco$text_n[eco$block == block]
  # the phrase from the first to the last substrate word
  frag <- str_extract(
    tx,
    regex(
      "(epiphyt|lithophyt)[a-z]*(.*(epiphyt|lithophyt|terrestrial)[a-z]*)?",
      ignore_case = TRUE
    )
  )
  k(
    block,
    frag,
    "plant_growth_substrate",
    level,
    q = q,
    section = "Ecology"
  )
})

# "epiphyte 1-2 m up on ...": height above ground where plants were seen.
n_up <- "Height above the ground at which plants were seen ('m up'); zero minimum not scored (Parris_2010 question 8)."
up_rows <- map(which(str_detect(eco$text_n, "\\d\\+? m up")), \(i) {
  frag <- str_extract(eco$text_n[i], "(c\\. )?[\\d.–]+\\+? m up")
  flora_value_rows(
    "plant_height_epiphyte",
    str_remove(str_remove(frag, " up$"), "\\+"),
    notes = n_up
  ) |>
    pmap(\(trait, trait_value, value_type, unit, ...) {
      k(
        eco$block[i],
        frag,
        trait,
        trait_value,
        notes = if (str_detect(frag, "\\+") && value_type == "maximum") {
          paste(n_up, "Printed '4+': a lower bound.")
        } else {
          n_up
        },
        section = "Ecology",
        vt = value_type,
        unit = unit
      )
    }) |>
    bind_rows()
}) |>
  bind_rows()

other_eco <- bind_rows(
  k(
    FAM,
    "other small epiphytic ferns",
    "plant_growth_form",
    "ferns",
    "fern",
    section = "Ecology",
    notes = "All members are ferns (Parris_2010 question 6)."
  ),
  k(
    "Oreogrammitis universa",
    "mat-forming",
    "stem_growth_habit",
    "mat-forming",
    section = "Ecology"
  )
)

# ---- other sections -----------------------------------------------------------

# One unmapped row per sentence of Distribution, Conservation status, Ecology,
# Taxonomy and Chromosome number.
sec_paras <- paras |> filter(section %notin% c("Nomenclature", "Description"))
sec_unmapped <- map(seq_len(nrow(sec_paras)), \(r) {
  p <- sec_paras[r, ]
  map(flora_split_sentences(p$text_n), \(x) {
    pg <- page_of(p, x)
    flora_row(
      NA_character_,
      NA_character_,
      notes = flora_unmapped_note("section", "text", str_to_lower(p$section)),
      raw = x
    ) |>
      mutate(
        value_type = NA_character_,
        block = p$block,
        rank = p$rank,
        pdf_page = as.integer(pg[["pdf"]]),
        printed_page = as.integer(pg[["printed"]]),
        source_section = p$section
      )
  })
}) |>
  bind_rows()

# ---- copy-down and assembly ---------------------------------------------------

scored <- bind_rows(
  own_desc |> filter(!is.na(trait)),
  genus_rows,
  hair_rows,
  sub_rows,
  up_rows,
  other_eco
)
higher <- scored |> filter(rank != "species")
own <- scored |> filter(rank == "species")
members <- tibble(
  block = species,
  genus = word(species, 1),
  group = NA_character_,
  species = species,
  rank = "species"
)
# Substrate is stated for every species whose habitat is known; "Ecology.
# Unknown" is not filled from the genus.
copied <- flora_copy_down(
  higher |> filter(trait != "plant_growth_substrate"),
  own,
  members
)
rejected <- attr(copied, "rejected")
if (nrow(rejected)) {
  print(rejected, n = 50)
}

# A genus clause whose every comma piece is scored needs no unmapped row.
desc_unmapped <- own_desc |>
  filter(is.na(trait)) |>
  filter(
    rank == "species" |
      !map2_lgl(block, trait_value_raw, \(b, x) {
        frag <- higher$trait_value_raw[higher$block == b]
        pc <- str_remove(flora_split_pieces(x, ","), "^(Laminae|Fronds) ")
        all(map_lgl(pc, \(p) any(str_detect(frag, fixed(p)))))
      })
  )

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  higher |> mutate(rank_scored_from = NA_character_),
  copied,
  desc_unmapped,
  sec_unmapped
) |>
  transmute(
    taxon_name = block,
    taxon_rank = ranks$rank[match(block, ranks$block)],
    rank_scored_from,
    commonness_qualifier = cq,
    # FPM species descriptions describe the species in Peninsular Malaysia;
    # family and genus values and copied rows have no region.
    population_region = if_else(
      taxon_rank == "species" & is.na(rank_scored_from),
      PM,
      NA_character_
    ),
    form = NA_character_,
    entity_measured,
    trait,
    trait_value_raw,
    trait_value,
    trait_value_clean,
    value_type,
    unit,
    source_section,
    pdf_page = as.character(pdf_page),
    printed_page = as.character(printed_page),
    notes,
    source_id = NA_character_
  ) |>
  # "narrowly triangular-oblong" gives two levels beside "narrowly oblong"
  mutate(
    trait_value_clean = map_chr(
      str_split(trait_value_clean, " "),
      \(l) if (anyNA(l)) NA_character_ else paste(unique(l), collapse = " ")
    )
  ) |>
  flora_merge_duplicate_keys() |>
  flora_finalise(traits) |>
  arrange(taxon_name, is.na(trait), trait)

stopifnot(all(out$trait[!is.na(out$trait)] %in% names(traits)))
write_csv(out, "data/Parris_2010/raw/trait_data.csv", na = "")
write_csv(
  flora_unmapped_summary(out),
  "data/Parris_2010/raw/unmapped_terms.csv",
  na = ""
)

n_mapped <- out |>
  filter(!is.na(trait)) |>
  count(taxon_name, name = "n_mapped_rows")
unknown <- eco$block[eco$text_n == "Unknown."]
ranks |>
  transmute(taxon_name = block, taxon_rank = rank, status = "accepted") |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag = case_when(
      taxon_name == FAM ~
        "Printed as a family; WCVP places it in Polypodiaceae (subfam. Grammitidoideae).",
      taxon_name == "Themelium" ~
        "Only species of the genus here; heading printed without a number.",
      taxon_name %in% unknown ~
        "Ecology 'Unknown': no substrate scored or copied.",
      .default = ""
    )
  ) |>
  write_csv("data/Parris_2010/raw/taxon_flags.csv", na = "")
