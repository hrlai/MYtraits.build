# Build raw/trait_data.csv for Nooteboom (2013), Davalliaceae, Flora of
# Peninsular Malaysia Series I vol. 2: 73--96. Run from the repository root.
#
# Born-digital PDF: rows come from the PDF text layer (segment_source.R). One
# genus (Davallia), 13 species and 4 varieties. The descriptions follow one
# template, so the pieces are scored by hand, keyed to the comma pieces of each
# description (Jaman_2020 pattern): a piece named in the tables below is
# scored, and every other piece is kept verbatim as an unmapped row. Substrate
# and height above ground come from the Ecology paragraphs. Fern mappings
# follow references/scoring_rules.md "Ferns". Writes trait_data.csv,
# unmapped_terms.csv and taxon_flags.csv.
source("data/Nooteboom_2013/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

traits <- yaml::read_yaml("config/traits.yml")$traits$elements
PM <- "Peninsular Malaysia"
fam <- "Davalliaceae"
gen <- "Davallia"

paras <- paras |> mutate(text_n = flora_norm(text))

# Taxa that carry a description. D. denticulata and D. solida have one variety
# each in the region, which holds the description of the species.
taxa <- paras |>
  filter(rank %in% c("species", "variety"), section == "Description") |>
  distinct(block, rank, printed_page) |>
  arrange(printed_page) |>
  mutate(species = word(block, 1, 2))
stopifnot(
  nrow(taxa) == 15,
  n_distinct(taxa$species) == 13,
  sum(taxa$rank == "variety") == 4
)

# ---- pieces -----------------------------------------------------------------

# One row per comma piece outside parentheses. A piece starting with "or" that
# is not scored on its own is joined to the piece before it further down.
desc_paras <- paras |>
  filter(section == "Description", rank %in% c("genus", "species", "variety"))
pieces <- map_dfr(seq_len(nrow(desc_paras)), \(r) {
  p <- desc_paras[r, ]
  cl <- map_dfr(flora_split_sentences(p$text_n), \(s) {
    tibble(clause_text = flora_split_pieces(s, ";"))
  }) |>
    mutate(clause = row_number()) |>
    mutate(text = map(clause_text, \(x) flora_split_pieces(x, ","))) |>
    unnest(text) |>
    mutate(text = str_remove(text, "\\.$"))
  flora_chunk_pages(cl, p$text_n, p) |>
    mutate(block = p$block, rank = p$rank)
}) |>
  rename(piece = text) |>
  mutate(pid = row_number())

# ---- scored pieces ------------------------------------------------------------

# k(): categorical row. num(): numeric rows parsed from `txt` (default the
# piece). lw(): length and width of "a x b". `piece` can name several pieces of
# one comma list; "text@2" is the second piece with this text.
k <- function(piece, trait, value, clean = value, q = NA, em = NA, notes = NA) {
  tibble(
    piece = list(piece),
    trait,
    trait_value = value,
    trait_value_clean = clean,
    value_type = "mode",
    unit = NA_character_,
    cq = q,
    entity_measured = em,
    notes
  )
}
num <- function(piece, trait, txt = piece, em = NA, notes = NA) {
  r <- flora_num_rows(flora_parse_range(txt))
  stopifnot(!is.null(r), nrow(r) > 0, !anyNA(r$unit))
  tibble(
    piece = list(piece),
    trait,
    trait_value = as.character(r$value),
    trait_value_clean = as.character(r$value),
    value_type = r$value_type,
    unit = r$unit,
    cq = r$cq,
    entity_measured = em,
    notes
  )
}
lw <- function(piece, traits, em, notes = NA) {
  d <- str_match(piece, "([\\d.(][^×]*?)\\s?×\\s?([^×]*?)\\s?(mm|cm)")
  stopifnot(!is.na(d[1]))
  bind_rows(
    num(piece, traits[1], paste(d[2], d[4]), em, notes),
    num(piece, traits[2], paste(d[3], d[4]), em, notes)
  )
}
leaflet <- c("leaflet_length", "leaflet_width")

n_la <- "Lamina size scored as leaf size; excludes the stipe (scoring rules, Ferns)."
n_4 <- "'quadripinnate' has no level; the other printed levels are scored (Nooteboom_2013 question 5)."
n_unit <- "Length unit unclear, kept unmapped (Nooteboom_2013 question 3)."
n_dim <- "Sterile and fertile fronds differ (Nooteboom_2013 question 2)."

sti <- function(piece) {
  num(
    piece,
    "petiole_length",
    em = "stipe",
    notes = "Stipe length scored as petiole length (scoring rules, Ferns)."
  )
}
lam <- function(piece, em = "lamina") {
  lw(piece, c("leaf_length", "leaf_width"), em, n_la)
}
shape <- function(piece, value, clean = value, em = "lamina", ...) {
  n <- if (str_detect(value, "deltoid")) {
    "Deltoid scored as deltate (Nooteboom_2013 question 12)."
  } else {
    NA
  }
  k(piece, "leaf_shape", value, clean, em = em, notes = n, ...)
}
# "lamina ... deltoid and broadest towards base" (8 taxa)
deltoid <- function(piece = "deltoid and broadest towards base") {
  shape(piece, "deltoid", "deltate")
}
glabrous <- function(piece = "glabrous", notes = NA) {
  k(piece, "leaf_hairs_adult_leaves", "glabrous", em = "lamina", notes = notes)
}
# Division of a compound lamina: compoundness and one level per printed term.
compound <- function(piece, value, clean = value, term = "compound", ...) {
  bind_rows(
    k(term, "leaf_compoundness", "compound", ...),
    k(piece, "leaf_lamina_division", value, clean, ...)
  )
}
seg_apex <- function(piece, value) {
  k(piece, "leaf_apex_shape", value, em = "ultimate segments")
}
strongly_dimorphic <- function(piece) {
  k(piece, "leaf_heterophylly", "dimorphic", "anisophyllous", notes = n_dim)
}
pin <- "pinnae"
lpin <- "longest pinnae"
pnl <- "pinnules or pinna lobes"
lpnl <- "longest pinnules"
upin <- "ultimate pinnae"
useg <- "ultimate segments"

scored <- list(
  "Davallia" = bind_rows(
    k(
      c("Epiphytic", "lithophytic"),
      "plant_growth_substrate",
      "epiphytic lithophytic",
      "epiphyte lithophyte",
      q = "usually"
    ),
    k(
      "or rarely terrestrial",
      "plant_growth_substrate",
      "terrestrial",
      q = "rarely"
    ),
    k(
      "Fronds alternately in two ranks on the dorsal side of the rhizome and articulated at the base to phyllopodia",
      "plant_growth_form",
      "fronds",
      "fern",
      notes = "The word fern is not in the description; the treatment is in the ferns volume (Nooteboom_2013 question 1)."
    ),
    k(
      "Fronds alternately in two ranks on the dorsal side of the rhizome and articulated at the base to phyllopodia",
      "leaf_arrangement",
      "in_two_ranks",
      "distichous"
    ),
    k(
      "creeping",
      "stem_growth_habit",
      "creeping",
      notes = "Stated for the rhizome (Nooteboom_2013 question 1)."
    ),
    k(
      c("creeping", "long and densely covered with scales"),
      "rhizome_form",
      "creeping_long",
      "long_creeping",
      notes = "Printed 'creeping, long' (Nooteboom_2013 question 1)."
    ),
    shape("usually triangular in outline", "triangular", q = "usually")
  ),
  "Davallia angustata" = bind_rows(
    sti("1–7 cm long"),
    k("lamina simple", "leaf_compoundness", "simple"),
    k(
      "one entire to pinnatilobed",
      "leaf_lamina_division",
      "pinnatilobed",
      "pinnately_lobed",
      notes = "Printed 'entire to pinnatilobed': the lobed end of the range."
    ),
    shape("linear", "linear"),
    glabrous(),
    lam("5–24 × 0.6–2 cm")
  ),
  "Davallia corniculata" = bind_rows(
    sti("9–30 cm long"),
    compound(
      "bipinnate or tripinnate towards base and in the middle part",
      "bipinnate tripinnate",
      term = "lamina compound"
    ),
    deltoid(),
    glabrous(),
    lam("16–50 × 9–25 cm"),
    shape(
      "pinnae linear-triangular or narrowly ovate",
      "linear triangular narrowly_ovate",
      em = pin
    ),
    lw("longest pinnae 5–19 × 2–4.5 cm", leaflet, lpin),
    shape(
      "pinnules or pinna lobes linear oblong or narrowly ovate",
      "linear oblong narrowly_ovate",
      em = pnl
    ),
    lw("longest pinnules 12–25 × 3–10 mm", leaflet, lpnl),
    shape("linear oblong", "linear oblong", em = upin),
    lw("ultimate segments 0.5–7 × 1–2 mm", leaflet, useg),
    seg_apex(
      "obtuse or acute without a tooth or acute and usually ending in a tooth",
      "obtuse acute"
    )
  ),
  "Davallia denticulata var. denticulata" = bind_rows(
    sti("4–50 cm long"),
    compound(
      "bipinnate or tripinnate or quadripinnate towards base and in the middle part",
      "bipinnate tripinnate",
      term = "lamina compound",
      notes = n_4
    ),
    deltoid(),
    glabrous(),
    lam("16–90 × 13–50 cm"),
    shape("pinnae deltoid", "deltoid", "deltate", em = pin),
    lw("longest pinnae 8–45 × 5–30 cm", leaflet, lpin),
    shape(
      "pinnules or pinnalobes deltoid or narrowly ovate or ovate",
      "deltoid narrowly_ovate ovate",
      "deltate narrowly_ovate ovate",
      em = pnl
    ),
    lw("longest pinnules 3.4–20 × 1.3–11 cm", leaflet, lpnl),
    shape(
      "linear oblong or narrowly ovate",
      "linear oblong narrowly_ovate",
      em = upin
    ),
    lw("ultimate segments 5–27 × 2–6 mm", leaflet, useg),
    seg_apex("acute and usually ending in a tooth", "acute")
  ),
  "Davallia dimorpha" = bind_rows(
    strongly_dimorphic("Fronds strongly dimorphic"),
    sti("stipes to 40 cm long"),
    compound(
      "lamina bipinnate or tripinnate towards the base and in the middle part",
      "bipinnate tripinnate",
      term = "lamina bipinnate or tripinnate towards the base and in the middle part"
    ),
    deltoid("deltoid and broadest towards the base"),
    lam("40–60 × 25–50 cm"),
    lw("longest pinnae 8–45 × 5–30 cm", leaflet, lpin),
    shape(
      "pinnules deltoid 7–20 × 4–11 cm",
      "deltoid",
      "deltate",
      em = "pinnules"
    ),
    lw("pinnules deltoid 7–20 × 4–11 cm", leaflet, "pinnules")
  ),
  "Davallia divaricata" = bind_rows(
    sti("15–60 cm long"),
    compound(
      "tripinnate towards base and in the middle part",
      "tripinnate",
      term = "lamina compound"
    ),
    deltoid(),
    glabrous(),
    lam("60–100 × 40–70 cm"),
    shape("pinnae deltoid", "deltoid", "deltate", em = pin),
    lw("longest pinnae 8–45 × 5–30 cm", leaflet, lpin),
    shape(
      "pinnules or pinna lobes deltoid or ovate",
      "deltoid ovate",
      "deltate ovate",
      em = pnl
    ),
    lw("longest pinnules 7–20 × 4–11 cm", leaflet, lpnl),
    shape(
      "linear oblong or narrowly ovate",
      "linear oblong narrowly_ovate",
      em = upin
    ),
    lw("ultimate segments 5–27 × 2–6 mm", leaflet, useg),
    seg_apex("obtuse or acute without a tooth", "obtuse acute")
  ),
  "Davallia heterophylla" = bind_rows(
    sti("0.5–7 cm long"),
    strongly_dimorphic("lamina strongly dimorphic"),
    k(
      "bearing multicellular hairs or glabrous",
      "leaf_hairs_adult_leaves",
      "hairs glabrous",
      "hairy glabrous",
      em = "lamina"
    ),
    k(
      "sterile fronds simple",
      "leaf_compoundness",
      "simple",
      em = "sterile fronds"
    ),
    k(
      "entire to pinnatilobed",
      "leaf_lamina_division",
      "pinnatilobed",
      "pinnately_lobed",
      em = "sterile fronds",
      notes = "Printed 'entire to pinnatilobed': the lobed end of the range."
    ),
    shape(
      "narrowly ovate (or ovate)",
      "narrowly_ovate ovate",
      em = "sterile fronds"
    ),
    lam("5–20 × 2–4.5 cm", "sterile fronds"),
    k(
      "margin flat or nearly so",
      "leaf_margin_posture",
      "flat",
      em = "sterile fronds"
    ),
    k(
      "lamina of fertile frond deeply pinnatifid",
      "leaf_lamina_division",
      "pinnatifid",
      em = "fertile fronds",
      notes = "Printed 'deeply pinnatifid'."
    ),
    shape(
      "narrowly ovate or linear",
      "narrowly_ovate linear",
      em = "fertile fronds"
    ),
    num(
      "4–16 × 5–25 mm",
      "leaf_width",
      "5–25 mm",
      em = "fertile fronds",
      notes = n_unit
    )
  ),
  "Davallia hymenophylloides" = bind_rows(
    sti("9–45(–65) cm long"),
    compound("tripinnate", "tripinnate", term = "lamina compound"),
    glabrous("glabrous (or nearly so)"),
    lam("20–80(–90) × 6–50 cm"),
    shape("pinnae linear-triangular", "linear triangular", em = pin),
    lw("longest pinnae 4–30(–44) × 1.5–15(–18) cm", leaflet, lpin),
    shape("pinnules or pinna lobes narrowly ovate", "narrowly_ovate", em = pnl),
    lw("longest pinnules 10–80 × 5–20 mm", leaflet, lpnl),
    shape("linear oblong", "linear oblong", em = upin)
  ),
  "Davallia parvula" = bind_rows(
    sti("0.1–5 cm long"),
    k("lamina compound", "leaf_compoundness", "compound"),
    deltoid(),
    glabrous(),
    lam("0.6–4 × 0.5–3.5 cm"),
    lw("ultimate segments 0.5–4 × 0.2–0.4 mm", leaflet, useg),
    seg_apex("obtuse or acute without a tooth", "obtuse acute")
  ),
  "Davallia pectinata" = bind_rows(
    sti("5–18 cm long"),
    k("lamina simple", "leaf_compoundness", "simple"),
    k(
      "pectinate or pinnatifid",
      "leaf_lamina_division",
      "pinnatifid",
      notes = "'pectinate' has no level; 'pinnatifid' is scored (Nooteboom_2013 question 5)."
    ),
    shape("narrowly ovate", "narrowly_ovate"),
    k(
      "bearing multicellular hairs or glabrous",
      "leaf_hairs_adult_leaves",
      "hairs glabrous",
      "hairy glabrous",
      em = "lamina"
    ),
    lam("4–21 × 2.5–8 cm"),
    lw(
      "longest pinnae 1.5–3.2 × 0.3–0.5 cm",
      leaflet,
      lpin,
      "The lamina is simple: the 'pinnae' are its lobes (Nooteboom_2013 question 6)."
    )
  ),
  "Davallia repens" = bind_rows(
    sti("0.1–18 cm long"),
    k(
      c(
        "lamina compound (pinnate with pinnatilobed to pinnatifid pinnae, bipinnate, or tripinnate towards base and in the middle part) or simple",
        "(pectinate or pinnatifid frond) or 3-foliate",
        "(the pinnae more-or-less divided) or pinnate towards base"
      ),
      "leaf_compoundness",
      "compound simple"
    ),
    k(
      c(
        "lamina compound (pinnate with pinnatilobed to pinnatifid pinnae, bipinnate, or tripinnate towards base and in the middle part) or simple",
        "(pectinate or pinnatifid frond) or 3-foliate",
        "(the pinnae more-or-less divided) or pinnate towards base"
      ),
      "leaf_lamina_division",
      "pinnate bipinnate tripinnate pinnatifid 3-foliate",
      "pinnately_compound bipinnate tripinnate pinnatifid trifoliate",
      notes = "The brackets hold the alternatives, so they are scored. 'pectinate' has no level (Nooteboom_2013 question 5)."
    ),
    shape("ovate", "ovate"),
    glabrous(),
    lam("0.6–24 × 0.5–14 cm"),
    shape(
      "pinnae deltoid (or linear-triangular or narrowly ovate or linear or ovate)",
      "deltoid linear triangular narrowly_ovate ovate",
      "deltate linear triangular narrowly_ovate ovate",
      em = pin
    ),
    lw("longest pinnae 1–10 × 0.6–7 cm", leaflet, lpin),
    shape(
      "pinnules or pinna lobes linear oblong or narrowly ovate",
      "linear oblong narrowly_ovate",
      em = pnl
    ),
    lw("longest pinnules 5–55 × 4–20 mm", leaflet, lpnl),
    compound(
      "in dimorphic plants lamina of fertile fronds pinnate with strongly dissected pinnae",
      "pinnate",
      "pinnately_compound",
      term = "in dimorphic plants lamina of fertile fronds pinnate with strongly dissected pinnae",
      em = "fertile fronds",
      notes = "Stated for dimorphic plants."
    ),
    shape(
      c("pinnae deltoid", "linear-triangular", "or narrowly ovate"),
      "deltoid linear triangular narrowly_ovate",
      "deltate linear triangular narrowly_ovate",
      em = "fertile pinnae"
    ),
    num(
      "longest pinnae 1–8 cm long",
      "leaflet_length",
      em = "fertile longest pinnae"
    ),
    num(
      "broadest pinnae 0.3–2.5 cm broad",
      "leaflet_width",
      em = "fertile broadest pinnae"
    ),
    shape(
      c("pinnules or pinna lobes deltoid", "or linear-oblong"),
      "deltoid linear oblong",
      "deltate linear oblong",
      em = "fertile pinnules or pinna lobes"
    ),
    lw("2–35 × 1.5–15 mm", leaflet, "fertile pinnules or pinna lobes"),
    shape(
      "ultimate pinnae linear oblong",
      "linear oblong",
      em = "fertile ultimate pinnae"
    ),
    lw("1–15 × 0.5–2 mm", leaflet, "fertile ultimate pinnae")
  ),
  "Davallia solida var. solida" = bind_rows(
    sti("9–35 cm long"),
    compound(
      "bipinnate or tripinnate towards base and in the middle part",
      "bipinnate tripinnate",
      term = "lamina compound"
    ),
    deltoid(),
    glabrous(
      "glabrous (sometimes with hairs on junction of rachis and petiolule)",
      "Hairs sometimes where rachis and petiolule join; not on the lamina."
    ),
    lam("15–90 × 15–40 cm"),
    shape(
      c(
        "pinnae deltoid",
        "rhomboid",
        "linear-triangular",
        "narrowly ovate or ovate"
      ),
      "deltoid rhomboid linear triangular narrowly_ovate ovate",
      "deltate rhomboidal linear triangular narrowly_ovate ovate",
      em = pin
    ),
    lw("longest pinnae 11–28 × 6–15 cm", leaflet, lpin),
    shape(
      "pinnules or pinnalobes deltoid or linear oblong or ovate",
      "deltoid linear oblong ovate",
      "deltate linear oblong ovate",
      em = pnl
    ),
    lw("longest pinnules 40–100 × 15–80 mm", leaflet, lpnl),
    shape(
      "linear oblong or rhomboid",
      "linear oblong rhomboid",
      "linear oblong rhomboidal",
      em = upin
    ),
    lw("ultimate segments 10–40 × 3–17 mm", leaflet, useg)
  ),
  "Davallia trichomanoides" = bind_rows(
    sti("4.5–20 cm long"),
    compound(
      "tripinnate or quadripinnate towards base and in the middle part",
      "tripinnate",
      term = "lamina compound",
      notes = n_4
    ),
    deltoid(),
    glabrous(),
    lam("10–35 × 9–25 cm"),
    shape(
      "pinnae deltoid or ovate",
      "deltoid ovate",
      "deltate ovate",
      em = pin
    ),
    lw("longest pinnae 5–19 × 3–12 cm", leaflet, lpin),
    shape("pinnules or pinna lobes narrowly ovate", "narrowly_ovate", em = pnl),
    lw("longest pinnules 20–70 × 10–30 mm", leaflet, lpnl),
    shape(
      "linear oblong or narrowly ovate",
      "linear oblong narrowly_ovate",
      em = upin
    ),
    lw("ultimate segments 5–27 × 2–6 mm", leaflet, useg)
  ),
  "Davallia triphylla" = bind_rows(
    sti("2–8 cm long"),
    k(
      c("lamina imparipinnate", "or simple"),
      "leaf_compoundness",
      "imparipinnate simple",
      "compound simple"
    ),
    k(
      c("lamina imparipinnate", "entire to pinnatilobed"),
      "leaf_lamina_division",
      "imparipinnate pinnatilobed",
      "pinnately_compound pinnately_lobed"
    ),
    glabrous(),
    k(
      "lamina of sterile fronds simple entire or nearly so or trifoliate",
      "leaf_compoundness",
      "simple trifoliate",
      "simple compound",
      em = "sterile fronds"
    ),
    k(
      "lamina of sterile fronds simple entire or nearly so or trifoliate",
      "leaf_lamina_division",
      "trifoliate",
      em = "sterile fronds"
    ),
    num(
      "sterile terminal pinnae or simple frond 9–35 × 10–40 mm",
      "leaflet_width",
      "10–40 mm",
      em = "sterile terminal pinna or simple frond",
      notes = n_unit
    ),
    shape(
      "narrowly ovate 6–9 × 6–25 mm",
      "narrowly_ovate",
      em = "sterile lateral pinnae"
    ),
    num(
      "narrowly ovate 6–9 × 6–25 mm",
      "leaflet_width",
      "6–25 mm",
      em = "sterile lateral pinnae",
      notes = n_unit
    ),
    k(
      "margin recurved or revolute",
      "leaf_margin_posture",
      "recurved revolute",
      "revolute",
      em = "sterile lateral pinnae"
    ),
    lw(
      "terminal pinna or simple frond 8–28 × 1–4.5 cm",
      leaflet,
      "fertile terminal pinna or simple frond",
      "Follows 'pinnae of fertile fronds'."
    ),
    shape(
      "narrowly ovate or linear",
      "narrowly_ovate linear",
      em = "fertile lateral pinnae"
    ),
    lw(
      "4–8 × 0.7–2 cm",
      leaflet,
      "fertile lateral pinnae",
      "Follows 'pinnae of fertile fronds'."
    )
  )
)
stopifnot(names(scored) %in% desc_paras$block)

# Attach each scored row to its piece(s); a name must match exactly one piece
# of that taxon's description.
scored_rows <- imap(scored, \(rows, b) {
  pb <- pieces |> filter(block == b)
  rows |>
    mutate(
      pid = map(piece, \(ps) {
        map_int(ps, \(x) {
          occ <- as.integer(str_match(x, "@(\\d)$")[, 2])
          x <- str_remove(x, "@\\d$")
          hit <- pb$pid[pb$piece == x]
          if (!is.na(occ)) {
            hit <- hit[occ]
          }
          if (length(hit) != 1) {
            stop(b, ": piece '", x, "' matched ", length(hit), " pieces")
          }
          hit
        })
      }),
      block = b
    )
}) |>
  bind_rows()
own_desc <- scored_rows |>
  mutate(
    p1 = map_int(pid, 1),
    trait_value_raw = map_chr(piece, \(x) {
      paste(str_remove(x, "@\\d$"), collapse = ", ")
    })
  ) |>
  left_join(
    pieces |> select(p1 = pid, rank, pdf_page, printed_page),
    by = "p1"
  ) |>
  mutate(source_section = "Description") |>
  select(-piece, -pid, -p1)

# ---- unmapped description pieces --------------------------------------------------

# A piece names its organ or takes that of the piece before it in the clause.
organ_re <- c(
  "^(Rhizomes?|white waxy|not white waxy|usually white waxy)\\b" = "rhizome",
  "^(rhizome scales|scales|Scales|in a number of species|flat and)\\b" = "rhizome scales",
  "^(Fronds: stipes|Fronds slightly to strongly dimorphic: stipes|stipes)\\b" = "stipe",
  "^(Extra-axillary buds|each bud)" = "rhizome buds",
  "^roots\\b" = "roots",
  "^(Fronds|fertile fronds|incision of the fronds)\\b" = "fronds",
  "petiolules\\b.*\\d" = "petiolules",
  "^ultimate pinnae\\b" = "ultimate pinnae",
  "^(pinnules)\\b" = "pinnules",
  "^(pinnae|lower pinnae|occasionally lobed at the base|lateral pinnae)\\b" = "pinnae",
  "^axes\\b" = "axes",
  "^(lamina|margins|edges of laminar|when mature|not or slightly dimorphic|entirely divided|often narrowing|elongate)\\b" = "lamina",
  "^(Sori|sori)\\b|forking point|bending point" = "sori",
  "veins\\b" = "veins",
  "^(indusi|Indusi)" = "indusia",
  "^receptacle\\b" = "receptacle",
  "^Gametophytes\\b" = "gametophyte"
)
organ_of <- function(x) {
  hit <- which(str_detect(x, names(organ_re)))
  if (length(hit)) organ_re[[hit[1]]] else NA_character_
}
character_of <- function(x) {
  case_when(
    # several characters in one piece
    str_detect(x, "contrasting white|^margins of the lamina of each") ~
      "description",
    str_detect(x, "\\bhairs at least when young") ~ "indumentum",
    str_detect(x, "\\d.*\\b(mm|cm)\\b") ~ "size",
    str_detect(
      x,
      "\\bborder\\b|^Fronds .*young$|^[Ss]cales (red-|nearly |brown)|stipes (pale|dark)"
    ) ~ "colour",
    str_detect(x, "firm in texture") ~ "texture",
    str_detect(
      x,
      "\\bwaxy\\b|^smooth\\b|grooved|raised centre|^shining$"
    ) ~ "surface",
    str_detect(x, "\\b(setae|hairs|glabrous|ciliate|appendages)\\b") ~
      "indumentum",
    str_detect(x, "\\bdimorphic\\b") ~ "shape",
    str_detect(x, "\\bfalse veins\\b|“false veins”") ~ "presence",
    str_detect(
      x,
      "^veins|^free$|^ending behind|^reaching the margin|^not reaching|^once or twice"
    ) ~
      "venation",
    str_detect(
      x,
      "\\b(lobed|divided|toothed|tooth|pinnatifid|dissected|entire|basal lobes)\\b"
    ) ~ "division",
    str_detect(
      x,
      "\\b(attached|peltate|basifixed|curling|crisped|appressed|point of|separated from|extending|sessile)\\b"
    ) ~ "arrangement",
    str_detect(x, "\\b(several|single|solitary)\\b") ~ "count",
    str_detect(
      x,
      "acicular|narrow|oblong|circular|rhomboid|kidney|wide|long|truncate|pouch|elongate|crenulate"
    ) ~ "shape",
    .default = flora_character_of(x)
  )
}

used <- unlist(scored_rows$pid)
desc_unmapped <- pieces |>
  mutate(organ = map_chr(piece, organ_of)) |>
  group_by(block, clause) |>
  fill(organ, .direction = "down") |>
  group_by(block) |>
  # a later clause of the same sentence goes on about the organ before it
  fill(organ, .direction = "down") |>
  ungroup() |>
  filter(pid %notin% used) |>
  mutate(
    # The genus scales clause splits inside its phrases, so it stays whole.
    # Elsewhere "or ..." and "cordate base only" belong to the piece before.
    joined = lag(pid, default = 0L) == pid - 1L &
      lag(clause, default = 0L) == clause &
      ((rank == "genus" & organ == "rhizome scales") |
        str_detect(piece, "^(or |cordate base only|evenly narrowed)")),
    row = cumsum(!joined)
  ) |>
  summarise(
    across(c(block, rank, organ, pdf_page, printed_page), first),
    trait_value_raw = paste(piece, collapse = ", "),
    .by = row
  ) |>
  mutate(
    ch = character_of(trait_value_raw),
    detail = case_when(
      organ == "petiolules" ~ "candidate petiolule length",
      organ == "rhizome" & ch == "size" ~ "candidate rhizome diameter",
      str_detect(trait_value_raw, "dimorphic") ~
        "sterile and fertile fronds",
      str_detect(
        trait_value_raw,
        "^Fronds .*young$"
      ) ~ "colour of young fronds",
      str_detect(trait_value_raw, "^margins distinctly crenulate") ~
        "margin stated for part of the lamina (Nooteboom_2013 question 4)",
      .default = NA_character_
    ),
    notes = flora_unmapped_note(organ, ch, detail),
    source_section = "Description"
  ) |>
  select(-row, -organ, -ch, -detail)

# Three frond or pinna sizes give a length smaller than the width for a narrow
# shape ("narrowly ovate 6–9 × 6–25 mm"): the length is probably in cm. The
# width is scored and the size stays here for its length.
odd_size <- own_desc |>
  filter(
    str_detect(coalesce(notes, ""), "Length unit unclear"),
    value_type == "minimum"
  ) |>
  transmute(
    block,
    rank,
    trait_value_raw,
    pdf_page,
    printed_page,
    source_section,
    notes = flora_unmapped_note(
      if_else(block == "Davallia heterophylla", "fertile fronds", "pinnae"),
      "size",
      "length: printed mm, probably cm (Nooteboom_2013 question 3)"
    )
  )
stopifnot(nrow(odd_size) == 3)

# ---- other sections ---------------------------------------------------------------

# One unmapped row per sentence of every labelled section. Nomenclature and
# vernacular names are not trait text; types are in Nooteboom_2013_vouchers.csv.
sec_paras <- paras |>
  filter(
    section %notin%
      c("Nomenclature", "Description", "Vernacular names", "English name")
  )
sentences <- map_dfr(seq_len(nrow(sec_paras)), \(r) {
  p <- sec_paras[r, ]
  tibble(text = flora_split_sentences(p$text_n)) |>
    flora_chunk_pages(p$text_n, p) |>
    mutate(block = p$block, rank = p$rank, section = p$section)
})
sec_unmapped <- sentences |>
  mutate(
    detail = case_when(
      str_detect(text, "fronds curl up") ~ "candidate desiccation tolerance",
      str_detect(text, "2n=") ~
        "ploidy, chromosome number and apogamy of plants in Taiwan, outside the region",
      .default = NA_character_
    ),
    notes = flora_unmapped_note(
      "section",
      "text",
      if_else(
        is.na(detail),
        str_to_lower(section),
        paste(str_to_lower(section), detail, sep = "; ")
      )
    )
  ) |>
  select(
    block,
    rank,
    trait_value_raw = text,
    pdf_page,
    printed_page,
    notes,
    source_section = section
  )

# Scored statements from these sections. The sentence stays an unmapped row
# too, since its other clauses are not scored.
sec <- function(
  taxon,
  fragment,
  trait,
  value,
  clean = value,
  q = NA,
  notes = NA,
  form = NA,
  source_id = NA,
  region = PM,
  from = taxon,
  num = NULL
) {
  s <- sentences |>
    filter(block == from, str_detect(text, fixed(fragment)))
  stopifnot(nrow(s) == 1)
  tibble(
    block = taxon,
    rank = if_else(str_detect(taxon, " var\\. "), "variety", "species"),
    trait,
    trait_value = value,
    trait_value_clean = clean,
    value_type = num %||% "mode",
    unit = if (is.null(num)) NA_character_ else "m",
    cq = q,
    entity_measured = NA_character_,
    notes,
    trait_value_raw = fragment,
    pdf_page = s$pdf_page,
    printed_page = s$printed_page,
    source_section = s$section,
    form,
    source_id,
    region
  )
}
sub <- function(taxon, fragment, value, clean, q = NA, ...) {
  sec(taxon, fragment, "plant_growth_substrate", value, clean, q = q, ...)
}
n_height <- "Height above ground at which the plant grows on trees."
n_holttum <- "Cited from Holttum (1968)."
n_form <- "From the Note paragraph; an informal form (Nooteboom_2013 question 10)."
vestita <- "form formerly named D. vestita"

sec_scored <- bind_rows(
  sub(
    "Davallia angustata",
    "Epiphytic, often low on tree boles to 2 m above ground or on fallen logs or lithophytic on sandstone",
    "epiphytic lithophytic",
    "epiphyte lithophyte"
  ),
  sec(
    "Davallia angustata",
    "often low on tree boles to 2 m above ground",
    "plant_height_epiphyte",
    "2",
    q = "often",
    notes = n_height,
    num = "maximum"
  ),
  sub(
    "Davallia corniculata",
    "Epiphytic in mountains or lithophytic on granite rocks in sun",
    "epiphytic lithophytic",
    "epiphyte lithophyte"
  ),
  sub(
    "Davallia denticulata var. denticulata",
    "Very common epiphyte",
    "epiphyte",
    "epiphyte"
  ),
  sub(
    "Davallia denticulata var. denticulata",
    "also lithophytic on various substrates, especially on limestone and quartz or terrestrial",
    "lithophytic terrestrial",
    "lithophyte terrestrial"
  ),
  sub(
    "Davallia denticulata var. denticulata",
    "D. denticulata is one of the commonest local epiphytes",
    "epiphytes",
    "epiphyte",
    notes = paste("From the genus Ecology.", n_holttum),
    source_id = "Holttum_1968",
    region = NA,
    from = gen
  ),
  sub(
    "Davallia dimorpha",
    "Epiphyte on a tree trunk, to 6 m above ground",
    "epiphyte",
    "epiphyte"
  ),
  sec(
    "Davallia dimorpha",
    "Epiphyte on a tree trunk, to 6 m above ground",
    "plant_height_epiphyte",
    "6",
    notes = n_height,
    num = "maximum"
  ),
  sub(
    "Davallia divaricata",
    "generally epiphytic on tree trunks in lower montane forest",
    "epiphytic",
    "epiphyte",
    q = "generally"
  ),
  sub(
    "Davallia divaricata",
    "sometimes lithophytic on walls or on limestone or other rock types",
    "lithophytic",
    "lithophyte",
    q = "sometimes"
  ),
  sub(
    "Davallia divaricata",
    "rarely terrestrial",
    "terrestrial",
    "terrestrial",
    q = "rarely"
  ),
  sub(
    "Davallia heterophylla",
    "Sometimes epiphytic on tree trunks",
    "epiphytic",
    "epiphyte",
    q = "sometimes"
  ),
  sub(
    "Davallia heterophylla",
    "usually lithophytic on quartzite, limestone or granite",
    "lithophytic",
    "lithophyte",
    q = "usually"
  ),
  sub(
    "Davallia hymenophylloides",
    "Epiphytic or lithophytic on granite rocks",
    "epiphytic lithophytic",
    "epiphyte lithophyte",
    q = "usually"
  ),
  sub(
    "Davallia hymenophylloides",
    "rarely terrestrial",
    "terrestrial",
    "terrestrial",
    q = "rarely"
  ),
  sub(
    "Davallia parvula",
    "Elsewhere epiphytic or lithophytic",
    "epiphytic lithophytic",
    "epiphyte lithophyte",
    notes = "Printed 'Elsewhere': stated for plants outside Peninsular Malaysia."
  ),
  sub(
    "Davallia pectinata",
    "Inland usually lithophytic on limestone",
    "lithophytic",
    "lithophyte",
    q = "usually",
    notes = "Printed 'Inland usually'."
  ),
  sub(
    "Davallia pectinata",
    "on rocks or epiphytic on trees near the sea",
    "on_rocks epiphytic",
    "lithophyte epiphyte",
    notes = "Stated for plants near the sea."
  ),
  sub(
    "Davallia repens",
    "A low or high epiphyte on tree trunks and branches, including on old mangrove trees, or lithophytic on various kinds of rocks including granite",
    "epiphyte lithophytic",
    "epiphyte lithophyte",
    q = "usually"
  ),
  sub(
    "Davallia repens",
    "sometimes terrestrial",
    "terrestrial",
    "terrestrial",
    q = "sometimes"
  ),
  sec(
    "Davallia repens",
    "the common form has fronds lobed almost to the midrib",
    "leaf_lamina_division",
    "lobed_almost_to_the_midrib",
    "pinnatisect",
    form = "common form",
    notes = n_form
  ),
  sec(
    "Davallia repens",
    "this latter form is distinctive in its pinnate dimorphous fronds",
    "leaf_lamina_division",
    "pinnate",
    "pinnately_compound",
    form = vestita,
    notes = n_form
  ),
  sec(
    "Davallia repens",
    "this latter form is distinctive in its pinnate dimorphous fronds",
    "leaf_compoundness",
    "pinnate",
    "compound",
    form = vestita,
    notes = n_form
  ),
  sec(
    "Davallia repens",
    "this latter form is distinctive in its pinnate dimorphous fronds where the fertile fronds are much narrower than the sterile ones",
    "leaf_heterophylly",
    "dimorphous",
    "anisophyllous",
    form = vestita,
    notes = paste(n_form, n_dim)
  ),
  sub(
    "Davallia solida var. solida",
    "Epiphytic in logged lowland dipterocarp forest and heath forest or lithophytic often in open rocky places near the sea or sometimes common on the summit of limestone hills, also on quartzite or terrestrial",
    "epiphytic lithophytic terrestrial",
    "epiphyte lithophyte terrestrial"
  ),
  sec(
    "Davallia solida var. solida",
    "at intervals it drops all its leaves which are replaced almost at once by new growth",
    "leaf_phenology",
    "drops_all_its_leaves",
    "brevi_deciduous",
    notes = paste(n_holttum, "Mapping: Nooteboom_2013 question 7."),
    source_id = "Holttum_1968",
    region = NA
  ),
  sub(
    "Davallia trichomanoides var. trichomanoides",
    "Fairly common epiphyte usually in the mountains or lithophytic on various rock types",
    "epiphyte lithophytic",
    "epiphyte lithophyte"
  ),
  sub("Davallia triphylla", "Epiphyte", "epiphyte", "epiphyte")
)

# ---- copy-down and assembly -----------------------------------------------------------

own_all <- bind_rows(own_desc |> mutate(region = PM), sec_scored)
higher <- own_all |> filter(rank == "genus")
own <- own_all |> filter(rank != "genus")

members <- taxa |>
  transmute(block, genus = gen, group = NA_character_, species, rank)
copied <- flora_copy_down(higher, own, members)
if (nrow(attr(copied, "rejected"))) {
  print(attr(copied, "rejected"))
}
# Only the two varieties of D. trichomanoides have a species description to
# inherit from; the other two are the species in this region.
inherited <- flora_inherit_infraspecific(
  own,
  members |> filter(species == "Davallia trichomanoides")
)

n_sing <- "Known in the region only from Singapore; not collected in Peninsular Malaysia, so no population region (Nooteboom_2013 question 8)."
out <- bind_rows(
  own,
  higher |> mutate(region = NA),
  copied,
  inherited,
  desc_unmapped,
  odd_size,
  sec_unmapped
) |>
  mutate(
    # flora_copy_down() drops the rank of the member
    taxon_rank = case_when(
      block == fam ~ "family",
      block == gen ~ "genus",
      str_detect(block, " var\\. ") ~ "variety",
      .default = "species"
    ),
    parvula = block == "Davallia parvula",
    notes = if_else(
      parvula & !is.na(trait),
      str_squish(paste(coalesce(notes, ""), n_sing)),
      notes
    )
  ) |>
  transmute(
    taxon_name = block,
    taxon_rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # FPM species descriptions describe the species in Peninsular Malaysia;
    # genus values, copied rows and cited works have no region.
    population_region = case_when(
      parvula ~ NA_character_,
      !is.na(trait) ~ region,
      taxon_rank %in% c("species", "variety") ~ PM,
      .default = NA_character_
    ),
    form,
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
    source_id
  ) |>
  flora_merge_duplicate_keys() |>
  flora_finalise(traits) |>
  arrange(taxon_name, is.na(trait), trait)

stopifnot(all(out$trait[!is.na(out$trait)] %in% names(traits)))
write_csv(out, "data/Nooteboom_2013/raw/trait_data.csv", na = "")
write_csv(
  flora_unmapped_summary(out),
  "data/Nooteboom_2013/raw/unmapped_terms.csv",
  na = ""
)

# ---- taxon flags ------------------------------------------------------------------------

n_mapped <- out |>
  filter(!is.na(trait)) |>
  count(taxon_name, name = "n_mapped_rows")
paras |>
  distinct(taxon_name = block, taxon_rank = rank, status) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag = case_when(
      taxon_name == fam ~ "One genus; no description of its own.",
      taxon_name == "Davallia denticulata" ~
        "One variety in the region; the description is scored at var. denticulata.",
      taxon_name == "Davallia solida" ~
        "One variety in the region; the description is scored at var. solida.",
      taxon_name == "Davallia parvula" ~
        "Known in the region only from Singapore; not collected in Peninsular Malaysia.",
      taxon_name == "Davallia trichomanoides var. trichomanoides" ~
        "Own description covers rhizome scales and indusia only; other values inherited from the species.",
      taxon_name == "Davallia trichomanoides var. lorrainii" ~
        "Own description covers rhizome scales and indusia only; other values inherited from the species. Substrate not scored ('similar habitats to var. trichomanoides').",
      .default = ""
    )
  ) |>
  write_csv("data/Nooteboom_2013/raw/taxon_flags.csv", na = "")
