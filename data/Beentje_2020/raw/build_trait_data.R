# Build raw/trait_data.csv for Beentje (2020), Aspleniaceae, Flora of
# Peninsular Malaysia Series I vol. 3: 171--209. Run from the repository root.
#
# Born-digital PDF: rows come from the PDF text layer (segment_source.R). One
# genus (Asplenium), 24 species, 2 varieties and 1 subspecies. The pieces are
# scored by hand, keyed to the comma pieces of each description
# (Nooteboom_2013 pattern): a piece named in the tables below is scored, and
# every other piece is kept verbatim as an unmapped row. Substrate and height
# above ground also come from the Ecology paragraphs. Fern mappings follow
# references/scoring_rules.md "Ferns". Writes trait_data.csv,
# unmapped_terms.csv and taxon_flags.csv.
source("data/Beentje_2020/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

traits <- yaml::read_yaml("config/traits.yml")$traits$elements
PM <- "Peninsular Malaysia"
fam <- "Aspleniaceae"
gen <- "Asplenium"

# flora_norm() leaves a figure dash (U+2012) before a bracket: "(20‒)30".
paras <- paras |>
  mutate(text_n = flora_norm(str_replace_all(text, "\u2012", "\u2013")))

infra_re <- " (var|subsp)\\. "
taxa <- paras |>
  filter(rank %in% c("species", "variety", "subspecies")) |>
  distinct(block, rank) |>
  mutate(species = word(block, 1, 2))
stopifnot(
  n_distinct(taxa$species) == 24,
  sum(taxa$rank == "variety") == 2,
  sum(taxa$rank == "subspecies") == 1
)

# ---- pieces -----------------------------------------------------------------

# One row per comma piece outside parentheses.
desc_paras <- paras |> filter(section == "Description")
pieces <- map_dfr(seq_len(nrow(desc_paras)), \(r) {
  p <- desc_paras[r, ]
  cl <- map_dfr(flora_split_sentences(p$text_n), \(s) {
    tibble(clause_text = flora_split_pieces(s, ";"))
  }) |>
    mutate(clause = r * 1000L + row_number()) |>
    mutate(text = map(clause_text, \(x) flora_split_pieces(x, ","))) |>
    unnest(text) |>
    mutate(text = str_remove(text, "\\.$"))
  flora_chunk_pages(cl, p$text_n, p) |>
    mutate(block = p$block, rank = p$rank)
}) |>
  rename(piece = text) |>
  mutate(pid = row_number())

# ---- scored pieces ----------------------------------------------------------

# `piece` names one piece, or several pieces of one comma list, exactly as
# printed. "text@2" is the second piece with this text; "text..." is the piece
# that starts with this text.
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
numeric_rows <- function(piece, trait, r, em, notes) {
  stopifnot(!is.null(r), nrow(r) > 0, !anyNA(r$unit), !anyNA(r$value))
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
num <- function(piece, trait, txt = piece, em = NA, notes = NA, unit = NULL) {
  txt <- str_replace(txt, "[Uu]p to", "to")
  # Without a unit after it, flora_parse_range() drops a closing "(–32)".
  r <- flora_parse_range(if (is.null(unit)) txt else paste(txt, "m"))
  r <- if (is.null(unit)) flora_num_rows(r) else flora_num_rows(r, unit)
  numeric_rows(piece, trait, r, em, notes)
}
# length and width of "a x b"
lw <- function(piece, traits, em, notes = NA, txt = piece) {
  d <- flora_parse_dims(txt)
  stopifnot(!is.null(d))
  bind_rows(
    numeric_rows(piece, traits[1], d$len, em, notes),
    numeric_rows(piece, traits[2], d$wid, em, notes)
  )
}

q_ref <- function(n) paste0("(Beentje_2020 question ", n, ")")
n_la <- "Lamina size scored as leaf size; excludes the stipe (scoring rules, Ferns)."
n_sti <- "Stipe length scored as petiole length (scoring rules, Ferns)."
n_3sect <- paste(
  "'3-pinnatisect' has no level: 2-pinnate with pinnatisect pinnules, scored as bipinnate",
  paste0(q_ref(3), ".")
)
n_count <- paste(
  "Fronds in one tuft or group counted as the leaves of a plant",
  paste0(q_ref(4), ".")
)
n_bud <- paste("Plantlets on the frond", paste0(q_ref(5), "."))
n_side <- paste("The two sides of the pinna base differ", paste0(q_ref(6), "."))
n_vein <- paste("Printed 'marginal vein'", paste0(q_ref(7), "."))
n_scale <- "Scales are not hairs (Hovenkamp_2013 question 6)."
n_blunt <- "'truncate' has no level."
n_att <- "'attenuate' has no apex level."
n_cau <- "'caudate' has no level."
n_sin <- "'sinuous' or 'sinuate' has no level."

pn <- "pinnae"
lpn <- "lateral pinnae"
tpn <- "terminal pinna"
up <- "upper surface"
low <- "lower surface"

sti <- function(piece, txt = piece, em = "stipe", notes = n_sti) {
  num(piece, "petiole_length", txt, em, notes)
}
lam <- function(piece, em = "lamina", notes = n_la, ...) {
  lw(piece, c("leaf_length", "leaf_width"), em, notes, ...)
}
pin <- function(piece, em = pn, ...) {
  lw(piece, c("leaflet_length", "leaflet_width"), em, ...)
}
pairs <- function(piece, txt, em = pn, notes = NA) {
  num(piece, "leaflet_count", txt, em, notes, unit = "pairs")
}
fronds <- function(piece, txt, notes = n_count) {
  num(piece, "leaf_count", txt, notes = notes, unit = "{count}")
}
angle <- function(piece, txt, em = "lamina", notes = NA) {
  num(piece, "leaf_secondary_vein_angle", txt, em, notes, unit = "deg")
}
shape <- function(piece, value, clean = value, em = "lamina", ...) {
  k(piece, "leaf_shape", value, clean, em = em, ...)
}
base <- function(piece, value, clean = value, em = "lamina", ...) {
  k(piece, "leaf_base_shape", value, clean, em = em, ...)
}
basis <- function(piece, value, em = pn, side = "basiscopic", ...) {
  base(piece, value, em = paste(em, side, "side"), notes = n_side, ...)
}
acros <- function(piece, value, em = pn, ...) {
  basis(piece, value, em, "acroscopic", ...)
}
apex <- function(piece, value, clean = value, em = "lamina", ...) {
  k(piece, "leaf_apex_shape", value, clean, em = em, ...)
}
margin <- function(piece, value, clean = value, em = "lamina", ...) {
  k(piece, "leaf_margin", value, clean, em = em, ...)
}
serrate <- function(piece, em = "lamina", ...) {
  margin(piece, "serrate", "toothed_serrate", em, ...)
}
texture <- function(piece, value, clean = value, em = "lamina") {
  k(piece, "leaf_constitution", value, clean, em = em)
}
colour <- function(piece, value, clean = value, em = up, ...) {
  k(piece, "leaf_surface_colour", value, clean, em = em, ...)
}
shiny <- function(piece, em = up, ...) {
  k(piece, "leaf_surface_reflectivity", "shiny", em = em, ...)
}
matt <- function(piece) {
  k(piece, "leaf_surface_reflectivity", "matt", "dull", em = low)
}
glabrous <- function(piece = "glabrous on both surfaces", em = pn, notes = NA) {
  k(piece, "leaf_hairs_adult_leaves", "glabrous", em = em, notes = notes)
}
simple <- function(piece = "Laminae simple") {
  k(piece, "leaf_compoundness", "simple")
}
compound <- function(piece, value, clean = value, notes = NA) {
  bind_rows(
    k(piece, "leaf_compoundness", value, "compound"),
    k(piece, "leaf_lamina_division", value, clean, notes = notes)
  )
}
pinnate <- function(piece = "Laminae 1-pinnate", ...) {
  compound(piece, "1-pinnate", "pinnately_compound", ...)
}
bipinnate <- function(piece = "Laminae 2-pinnate to 3-pinnatisect") {
  compound(piece, "2-pinnate 3-pinnatisect", "bipinnate", n_3sect)
}
tufted <- function(piece = "Fronds tufted") {
  k(piece, "leaf_arrangement", "tufted", "fasciculate")
}
two_rows <- function(piece) {
  k(piece, "leaf_arrangement", "in_two_rows", "distichous")
}
short <- function(piece = "Rhizomes short creeping", clean = "short_creeping") {
  k(piece, "rhizome_form", str_replace_all(clean, "_", "-"), clean)
}
habit <- function(piece, value, clean = value, q = NA) {
  n <- "Stated for the rhizome."
  if (str_detect(value, "ascending|suberect")) {
    n <- paste(n, "'ascending' and 'suberect' scored as decumbent.")
  }
  k(piece, "stem_growth_habit", value, clean, q = q, notes = n)
}
on <- function(piece, value, clean = value, q = NA, notes = NA) {
  k(piece, "plant_growth_substrate", value, clean, q = q, notes = notes)
}
winged <- function(piece, value = "winged", notes = NA) {
  k(piece, "petiole_shape", value, "decurrent", em = "stipe", notes = notes)
}
bud <- function(
  piece,
  q = NA,
  notes = n_bud,
  value = "proliferous",
  clean = "viviparous"
) {
  bind_rows(
    k(
      piece,
      "vegetative_reproduction_ability",
      "proliferous",
      "vegetative",
      q = q,
      notes = notes
    ),
    k(
      piece,
      "clonal_spread_mechanism",
      value,
      clean,
      q = q,
      notes = notes
    )
  )
}
marginal_vein <- function() {
  k(
    "united just before margin with a marginal vein",
    "leaf_intramarginal_vein",
    "marginal_vein",
    "intramarginal_vein_present",
    notes = n_vein
  )
}
all3 <- function(piece) {
  on(
    piece,
    "epiphyte terrestrial lithophyte",
    "epiphyte terrestrial lithophyte"
  )
}
ep_li <- function(piece = "Epiphyte or lithophyte") {
  on(piece, "epiphyte lithophyte")
}

scored <- list(
  "Aspleniaceae" = bind_rows(
    on(
      c("Epiphytic", "lithophytic or terrestrial ferns"),
      "epiphytic lithophytic terrestrial",
      "epiphyte lithophyte terrestrial"
    ),
    k("lithophytic or terrestrial ferns", "plant_growth_form", "ferns", "fern"),
    k(
      "Rhizomes short- or long-creeping",
      "rhizome_form",
      "short-creeping long-creeping",
      "short_creeping long_creeping"
    ),
    habit(
      c("Rhizomes short- or long-creeping", "erect or decumbent"),
      "creeping erect decumbent"
    ),
    k(
      "spirally arranged or in two rows",
      "leaf_arrangement",
      "spirally_arranged in_two_rows",
      "spiral distichous"
    ),
    k(
      "monomorphic",
      "leaf_heterophylly",
      "monomorphic",
      "isophyllous",
      notes = "Sterile and fertile fronds alike."
    ),
    k(
      "lamina simple or variously pinnately dissected",
      "leaf_compoundness",
      "simple pinnately_dissected",
      "simple compound"
    ),
    base("often with unequal base", "unequal", "oblique", em = pn, q = "often"),
    margin(
      "margin entire to dentate or serrate or lobed",
      "entire dentate serrate",
      "entire toothed_dentate toothed_serrate",
      em = pn
    ),
    bud("sometimes proliferous near apex", q = "sometimes")
  ),
  "Asplenium affine" = bind_rows(
    on("Epiphyte", "epiphyte"),
    short(),
    habit("ascending", "ascending", "decumbent"),
    sti("Stipes 14–49 cm long"),
    compound(
      "Laminae 2-pinnate to 3-pinnatisect or sub-3-pinnate at base",
      "2-pinnate 3-pinnatisect",
      "bipinnate",
      paste(n_3sect, "'sub-3-pinnate at base' not scored.")
    ),
    shape(
      "oblong-subtriangular@1",
      "oblong subtriangular",
      "oblong triangular"
    ),
    lam("30–50 × 8–28 cm"),
    shiny(
      "slightly shiny (yellowish) green on upper surface",
      notes = "Printed 'slightly shiny'."
    ),
    colour(
      "slightly shiny (yellowish) green on upper surface",
      "yellowish_green green",
      "green_yellow green"
    ),
    colour(
      "very pale green on lower surface",
      "very_pale_green",
      "pale_green",
      low
    ),
    texture("chartaceous", "chartaceous"),
    pairs("pinnae in 13–20 pairs", "13–20"),
    shape(
      "oblong-subtriangular@2",
      "oblong subtriangular",
      "oblong triangular",
      em = pn
    ),
    pin("5–15 × 2–8 cm"),
    base("base broadly cuneate", "cuneate", em = pn),
    apex("apex acuminate", "acuminate", em = pn),
    shape(
      "pinnules of lower pinnae oblong-subquadrangular",
      "oblong",
      em = "pinnules",
      notes = "Pinnules of the lower pinnae; 'subquadrangular' has no level."
    ),
    pin(
      "1.2–4.8 × 0.5–2.6 cm",
      "pinnules",
      notes = "Pinnules of the lower pinnae."
    ),
    base("narrowly cuneate at base", "cuneate", em = "pinnules"),
    apex("rounded to acute at apex", "rounded acute", em = "pinnules"),
    k(
      c("lobed to 1/4–1/3", "or deeply lobed to have an acroscopic lobe"),
      "leaf_lobation",
      "lobed_to_1/4-1/3 deeply_lobed",
      "lobed_shallow lobed_deep",
      em = "pinnules"
    ),
    serrate("lobes serrate with one-veined teeth", "pinnule lobes"),
    glabrous("glabrous or with a few scales", "lamina", n_scale)
  ),
  "Asplenium batuense" = bind_rows(
    on("Epiphyte", "epiphyte"),
    habit("Rhizomes creeping and 10–20+ cm long", "creeping"),
    habit("sometimes climbing on trees", "climbing", q = "sometimes"),
    fronds("9–20 per plant", "9–20", NA),
    sti("Stipes 2–3 cm long before the long-attenuate lamina base"),
    simple(),
    lam("45–120 × (4–)5–12 cm"),
    base(
      "gradually narrowing downwards and abruptly truncate at base...",
      "truncate"
    ),
    margin("margins entire or sinuous", "entire", notes = n_sin),
    bud("usually proliferous near apex", q = "usually"),
    texture("chartaceous", "chartaceous"),
    shiny("glossy bright green to metallic dark green when fresh"),
    colour(
      "glossy bright green to metallic dark green when fresh",
      "bright_green dark_green",
      "green dark_green"
    )
  ),
  "Asplenium borneense" = bind_rows(
    on("Lithophyte or epiphyte", "lithophyte epiphyte"),
    habit("Rhizomes creeping", "creeping"),
    sti("Stipes absent or up to 4 cm long", "to 4 cm"),
    pinnate(),
    lam("20–80 × 3–5 cm"),
    shiny("silky-shiny dark green on upper surface"),
    colour("silky-shiny dark green on upper surface", "dark_green"),
    pairs("pinnae in 34–94 pairs", "34–94"),
    pin("16–26 × 6–9 mm"),
    shape(
      "middle pinnae oblong with narrowly cuneate basiscopic and truncate acroscopic base",
      "oblong",
      em = "middle pinnae"
    ),
    basis(
      "middle pinnae oblong with narrowly cuneate basiscopic and truncate acroscopic base",
      "cuneate",
      "middle pinnae"
    ),
    acros(
      "middle pinnae oblong with narrowly cuneate basiscopic and truncate acroscopic base",
      "truncate",
      "middle pinnae"
    ),
    margin("basiscopic margin entire", "entire", em = "pinnae basiscopic side"),
    margin(
      "acroscopic margin irregularly toothed and often lobed near base",
      "toothed",
      em = "pinnae acroscopic side"
    ),
    apex(
      "apex truncate or rounded and toothed",
      "rounded",
      em = pn,
      notes = n_blunt
    ),
    bud("often proliferous near the apex", q = "often")
  ),
  "Asplenium longissimum" = bind_rows(
    on(
      c("Terrestrial", "lithophyte or epiphyte"),
      "terrestrial lithophyte epiphyte"
    ),
    habit("suberect or creeping", "suberect creeping", "decumbent creeping"),
    sti("Stipes 15–35 cm"),
    pinnate(),
    lam("50–200 × 12–20 cm with indefinite growth"),
    bud(
      "a proliferous bulbil usually present on rachis near frond apex but not terminal",
      q = "usually",
      value = "bulbil",
      clean = "aboveground_clonal"
    ),
    numeric_rows(
      "lateral pinnae usually more than 50 pairs",
      "leaflet_count",
      tibble(
        value = 50,
        value_type = "minimum",
        unit = "pairs",
        cq = "usually"
      ),
      lpn,
      "Printed 'more than 50'."
    ),
    pin("the middle 58–85 × 11–22 mm", "middle pinnae"),
    basis("basiscopic base broadly cuneate to almost truncate", "cuneate", lpn),
    acros("acroscopic base truncate", "truncate", lpn),
    base(
      "slightly rounded and auricled at both sides",
      "rounded auricled",
      "rounded auriculate",
      em = lpn
    ),
    serrate("slightly serrate at margin", lpn),
    apex(
      "gradually narrowing towards long-acuminate apex",
      "acuminate",
      em = lpn
    )
  ),
  "Asplenium macrophyllum" = bind_rows(
    on("Lithophyte", "lithophyte"),
    short("Rhizomes shortly creeping"),
    habit("ascending", "ascending", "decumbent"),
    sti(
      "Stipes 25–40 cm long in pinnate forms",
      em = "stipe of pinnate fronds"
    ),
    sti("(3–)8–17 cm in entire forms", em = "stipe of entire fronds"),
    k(
      "Laminae entire or 1-pinnate",
      "leaf_compoundness",
      "entire 1-pinnate",
      "simple compound"
    ),
    k(
      "Laminae entire or 1-pinnate",
      "leaf_lamina_division",
      "1-pinnate",
      "pinnately_compound"
    ),
    k("sometimes entire", "leaf_compoundness", "entire", "simple", "sometimes"),
    k(
      "more often 1-pinnate",
      "leaf_compoundness",
      "1-pinnate",
      "compound",
      "more often"
    ),
    lam("to 60 × 15–24 cm"),
    shiny(
      "light to dark green and slightly glossy above",
      notes = "Printed 'slightly glossy'."
    ),
    colour(
      "light to dark green and slightly glossy above",
      "light_green dark_green",
      "pale_green dark_green"
    ),
    texture(
      "chartaceous to papyraceous",
      "chartaceous papyraceous",
      "chartaceous"
    ),
    shape(
      "rarely fertile at this stage and then ovate with a short basal lobe on each side",
      "ovate",
      em = "entire fronds",
      notes = "Stated for entire fronds that are fertile."
    ),
    lam("8–15 × 3–9 cm", "entire fronds"),
    margin(
      "margin irregularly serrate-dentate to almost entire",
      "serrate dentate",
      "toothed_serrate toothed_dentate",
      em = "entire fronds"
    ),
    apex("apex acute to acuminate", "acute acuminate", em = "entire fronds"),
    shape(
      "in outline oblong to narrowly oblong-subdeltoid",
      "oblong narrowly_oblong subdeltoid",
      "oblong narrowly_oblong deltate",
      em = "pinnate fronds"
    ),
    bud("very rarely proliferous near apex", q = "very rarely"),
    pairs("lateral pinnae 1–11 pairs", "1–11", lpn),
    pin(
      "110–180 × (25–) 30–52 mm",
      lpn,
      txt = "110–180 × (25–)30–52 mm"
    ),
    basis("basiscopic base cuneate", "cuneate", lpn),
    acros(
      "acroscopic base cuneate to round and auricled",
      "cuneate round auricled",
      lpn,
      clean = "cuneate rounded auriculate"
    ),
    serrate("margin serrate to subentire", lpn),
    pin("110–150 × 32–85 mm", tpn),
    base(
      "cuneate to broadly rounded to hastate at base",
      "cuneate rounded hastate",
      em = tpn
    ),
    angle(
      "at angles of 15–45 with costa (sometimes more in acroscopic lobe)",
      "15–45",
      pn,
      "Printed without a degree sign."
    )
  ),
  "Asplenium merapohense" = bind_rows(
    on("Lithophyte", "lithophyte"),
    short(
      c("Rhizomes shortly creeping", "slender (to 3 mm diameter)"),
      "short_creeping slender"
    ),
    sti("Stipes 2.8–6.5 cm long"),
    pinnate("Laminae 1-pinnate with the lower pinnae opposite"),
    texture("leathery", "leathery", "coriaceous"),
    pairs("pinnae in 1–2 pairs", "1–2"),
    shape(
      "narrowly lanceolate to almost linear",
      "narrowly_lanceolate",
      em = pn,
      notes = "'almost linear' not scored."
    ),
    pin("34–71 × 2–3(–4.5) mm"),
    base("base and apex gradually attenuate", "attenuate", em = pn),
    margin(
      "minutely lobed or toothed giving the pinna a scalloped-edge look",
      "toothed",
      em = pn
    )
  ),
  "Asplenium nidus" = bind_rows(
    on("Epiphyte or rarely a lithophyte", "epiphyte"),
    on("Epiphyte or rarely a lithophyte", "lithophyte", q = "rarely"),
    habit("Rhizomes erect", "erect"),
    k(
      "short and thick (at least to 2.5 cm but probably more)",
      "rhizome_form",
      "thick",
      "stout"
    ),
    tufted("Fronds tufted in groups of more than 20"),
    numeric_rows(
      "Fronds tufted in groups of more than 20",
      "leaf_count",
      tibble(value = 20, value_type = "minimum", unit = "{count}", cq = NA),
      NA,
      paste("Printed 'more than 20'.", n_count)
    ),
    sti("Stipes almost absent or to 5 cm long", "to 5 cm"),
    simple(),
    shape("narrowly elliptic", "narrowly_elliptic", "narrowly_elliptical"),
    lam("(45–)70–200 × (6–)10–30 cm"),
    base("base cuneate", "cuneate"),
    apex(
      "apex acuminate to rounded or shortly caudate from a rounded apex",
      "acuminate rounded",
      notes = n_cau
    ),
    texture("coriaceous", "coriaceous"),
    shiny(
      "shiny green with black to purple midrib raised above",
      em = "lamina"
    ),
    colour(
      "shiny green with black to purple midrib raised above",
      "green",
      em = "lamina"
    ),
    angle(
      "dense and at 30–45 to midrib",
      "30–45",
      notes = "Printed without a degree sign."
    ),
    marginal_vein()
  ),
  "Asplenium nidus var. musifolium" = bind_rows(
    num(
      "Fronds 25–30(–40) cm wide",
      "leaf_width",
      em = "lamina",
      notes = n_la
    ),
    apex("broadly rounded at apex", "rounded")
  ),
  "Asplenium nitidum" = bind_rows(
    ep_li(),
    short(),
    fronds("Fronds up to 20 in a close group", "to 20"),
    sti("Stipes 23–40 cm long"),
    bipinnate(),
    shape(
      "elliptic or narrower",
      "elliptic",
      "elliptical",
      notes = "'or narrower' not scored."
    ),
    lam("(30–)60–105 × (14–)25–40 cm"),
    pairs("lateral pinnae in 10–20 pairs", "10–20", lpn),
    shape("narrowly lanceolate", "narrowly_lanceolate", em = lpn),
    pin("9–30 × 4.5–15 cm", lpn),
    base("truncate at base", "truncate", em = lpn),
    apex("narrowing towards an acuminate apex", "acuminate", em = lpn),
    pairs(
      "pinnules in 8–12 pairs below indistinctly lobed apical portion",
      "8–12",
      "pinnules"
    ),
    pin("2–5(–7) × 0.9–2 cm", "pinnules"),
    basis("dimidiate-cuneate at basiscopic base", "cuneate", "pinnules"),
    acros("truncate at acroscopic base", "truncate", "pinnules"),
    margin("shallowly toothed at the margin", "toothed", em = "pinnules"),
    apex(
      "round to acute at apex",
      "round acute",
      "rounded acute",
      em = "pinnules"
    ),
    texture("papyraceous", "papyraceous", "chartaceous", "pinnules"),
    glabrous("glabrous@3", "pinnules")
  ),
  "Asplenium normale" = bind_rows(
    on(
      c("Terrestrial", "epiphyte or lithophyte"),
      "terrestrial epiphyte lithophyte"
    ),
    short(),
    habit("erect to ascending", "erect ascending", "erect decumbent"),
    tufted("Fronds tufted in groups of 8–20"),
    fronds("Fronds tufted in groups of 8–20", "8–20"),
    sti("Stipes (2–)6–20 cm long"),
    pinnate(),
    shape("narrowly oblong to linear", "narrowly_oblong linear"),
    lam("14–40 × 2–3.5 cm"),
    texture("firmly membranous", "membranous"),
    colour("dark green on upper surface", "dark_green"),
    apex(
      "caudate-acuminate at apex",
      "acuminate",
      notes = n_cau
    ),
    bud("often proliferous at or just below apex of frond", q = "often"),
    pairs("pinnae in (17–)26–39(–53) pairs", "(17–)26–39(–53)"),
    shape("mostly oblong", "oblong", em = pn, q = "mostly"),
    pin("12–21 × 5–8 mm"),
    base(
      "base rounded and shallowly auriculate",
      "rounded auriculate",
      em = pn
    ),
    margin(
      "shallowly crenate to crenate on the acroscopic and outer margins",
      "crenate",
      "toothed_crenate",
      em = "pinnae acroscopic side"
    ),
    glabrous()
  ),
  "Asplenium obscurum" = bind_rows(
    on("Lithophyte", "lithophyte"),
    habit("rhizome creeping", "creeping"),
    two_rows("with two rows of fronds on dorsal surface..."),
    sti("10–35 cm long"),
    pinnate(),
    shape(
      "oblong to narrowly oblong-acuminate",
      "oblong narrowly_oblong"
    ),
    lam("20–24 × 8–10 cm"),
    pairs("pinnae in 15–30 pairs", "15–30"),
    texture("membranous@1", "membranous", em = pn),
    shape(
      c("rhombic", "falcate"),
      "rhombic falcate",
      "rhomboidal falcate",
      em = pn
    ),
    pin("60 × 12–13 mm"),
    base(
      "very unequally cuneate at the base",
      "unequally_cuneate",
      "oblique cuneate",
      em = pn
    ),
    acros(
      "acroscopic base truncate and slightly auricled",
      "truncate auricled",
      clean = "truncate auriculate"
    ),
    serrate(
      "serrate to mostly doubly serrate (or sub-lobed)...",
      "pinnae acroscopic side",
      notes = "Acroscopic margin and upper part of the basiscopic margin."
    ),
    apex("broadly acute to narrowly acute", "acute", em = pn),
    glabrous()
  ),
  "Asplenium oxyphyllum" = bind_rows(
    on("Lithophyte or rarely terrestrial", "lithophyte"),
    on("Lithophyte or rarely terrestrial", "terrestrial", q = "rarely"),
    short(),
    sti("Stipes 9–31 cm long"),
    pinnate(),
    colour(
      "medium to dark green",
      "medium_green dark_green",
      "green dark_green",
      em = "lamina"
    ),
    lam("20–63 × 5–26 cm"),
    pairs("pinnae (2–)5–12(–18) pairs", "(2–)5–12(–18)"),
    shape("ovate to falcate", "ovate falcate", em = pn),
    pin(
      "37–130 × 8–25 mm (rarely...",
      txt = "37–130 × 8–25(–40) mm",
      notes = "Width of 40 mm only in Ridley 14752, whose pinnae have long thin lobes."
    ),
    basis("basiscopic base narrowly cuneate", "cuneate"),
    acros(
      "acroscopic base broadly cuneate and sometimes almost auriculate",
      "cuneate"
    ),
    margin(
      "margin hardly serrate to dentate-serrate to sub-lobed with shallow 2–3-toothed lobes",
      "serrate dentate",
      "toothed_serrate toothed_dentate",
      em = pn
    ),
    pin("4.5–12 × 1–3.6 cm", "apical pinna")
  ),
  "Asplenium pellucidum" = bind_rows(
    ep_li(),
    habit("erect to occasionally creeping", "erect"),
    habit("erect to occasionally creeping", "creeping", q = "occasionally"),
    tufted("Fronds tufted to rarely spaced in groups of 8–15"),
    fronds("Fronds tufted to rarely spaced in groups of 8–15", "8–15"),
    texture("thinly coriaceous", "coriaceous"),
    sti("Stipes 1–4(–7) cm"),
    pinnate(),
    shape("lanceolate", "lanceolate"),
    lam("20–90 × 4–19 cm"),
    shiny("shiny mid to dark green on upper surface"),
    colour(
      "shiny mid to dark green on upper surface",
      "mid_green dark_green",
      "green dark_green"
    ),
    matt("paler and matt below"),
    pairs("(32–)45–84 pairs", "(32–)45–84", lpn),
    pin("18–110 × 6–14 mm", lpn),
    basis("basiscopic base narrowly cuneate", "cuneate", lpn),
    acros(
      "acroscopic base broadly cuneate to truncate and roundly auricled",
      "cuneate truncate auricled",
      lpn,
      clean = "cuneate truncate auriculate"
    ),
    margin(
      "margin subentire to toothed",
      "toothed",
      em = lpn,
      notes = "'subentire' not scored."
    ),
    apex(
      "gradually narrowing towards rounded to acute or attenuate apex",
      "rounded acute",
      em = lpn,
      notes = n_att
    ),
    texture(
      "papyraceous to thinly chartaceous",
      "papyraceous chartaceous",
      "chartaceous",
      lpn
    ),
    bud(
      "not (or rarely...",
      q = "rarely",
      notes = paste("Printed 'not (or rarely) proliferous'.", n_bud)
    )
  ),
  "Asplenium perakense" = bind_rows(
    on(
      "Epiphyte (elsewhere also on rocks)",
      "epiphyte",
      notes = "'elsewhere also on rocks' is outside the region and not scored."
    ),
    short("Rhizomes short creeping to suberect"),
    habit("Rhizomes short creeping to suberect", "suberect", "decumbent"),
    tufted("Fronds in a dense tuft"),
    sti("Stipes 9–25 cm long"),
    pinnate("Laminae 1-pinnate but deeply lobed"),
    shape("narrowly oblong", "narrowly_oblong"),
    lam("25–40 × 6–8 cm"),
    apex("upper reduced and merging into the lobed acute apex", "acute"),
    colour("green", "green", em = "lamina"),
    texture("softly chartaceous to chartaceous", "chartaceous"),
    pairs("pinnae in 22–27 pairs", "22–27"),
    pin("30–42 × 8–12 mm"),
    basis("basiscopic base cuneate", "cuneate"),
    acros("acroscopic base auricled", "auricled", clean = "auriculate"),
    k(
      "lobed nearly to costa with the acroscopic basal lobe further lobed into 2–3",
      "leaf_lobation",
      "lobed_nearly_to_costa",
      "lobed_deep",
      em = pn
    ),
    apex("apex acute", "acute", em = pn),
    shape(
      "lobes oblong or quadrangular",
      "oblong",
      em = "pinna lobes",
      notes = "'quadrangular' has no level."
    ),
    margin("dentate at apex", "dentate", "toothed_dentate", em = "pinna lobes"),
    num("3–7 mm wide", "leaflet_width", em = "pinna lobes")
  ),
  "Asplenium phyllitidis" = bind_rows(
    ep_li(),
    short(),
    habit("erect", "erect"),
    tufted(),
    fronds("up to 9", "to 9"),
    sti("Stipes almost absent or to 5 cm long", "to 5 cm"),
    simple(),
    shape("narrowly elliptic", "narrowly_elliptic", "narrowly_elliptical"),
    lam("38–140 × 4–9 cm"),
    base("base attenuate", "attenuate"),
    apex("apex obtuse to shortly acuminate", "obtuse acuminate"),
    shiny("very shiny yellowish green to dark green on upper surface"),
    colour(
      "very shiny yellowish green to dark green on upper surface",
      "yellowish_green dark_green",
      "green_yellow dark_green"
    ),
    matt("paler and matt beneath"),
    texture(
      "thickly coriaceous or chartaceous",
      "coriaceous chartaceous"
    ),
    angle("dense and at 30–45° to midrib", "30–45"),
    marginal_vein()
  ),
  "Asplenium robustum" = bind_rows(
    on("Epiphyte", "epiphyte"),
    short(c("Rhizomes stout", "(short-)creeping"), "stout short_creeping"),
    habit("(short-)creeping", "creeping"),
    fronds("Fronds 12–27 in a tight group", "12–27"),
    k("pendulous", "leaf_pendulousness", "pendulous"),
    sti("Stipes 32–100 cm long"),
    compound(
      "Laminae amply 3-pinnate to 4-pinnatisect",
      "3-pinnate 4-pinnatisect",
      "tripinnate",
      paste0(
        "'4-pinnatisect' has no level: scored as tripinnate ",
        q_ref(3),
        "."
      )
    ),
    lam("40–200 × 30–65 cm"),
    texture(
      "chartaceous to sub-coriaceous",
      "chartaceous sub-coriaceous",
      "chartaceous coriaceous"
    ),
    colour("dark green on upper surface when fresh", "dark_green"),
    pairs("pinnae in 19–27 pairs", "19–27"),
    pin(
      "largest pinnae to 40 × 15 cm and stalked for 5 cm",
      "largest pinnae"
    ),
    pin(
      "largest pinnules 2.5–10 × 1–4 cm with 3–8 free leaflets on each side",
      "largest pinnules"
    ),
    pairs(
      "largest pinnules 2.5–10 × 1–4 cm with 3–8 free leaflets on each side",
      "3–8",
      "leaflets per pinnule",
      "Printed 'on each side' of the largest pinnules."
    ),
    margin(
      "the lobes and apex bluntly toothed",
      "toothed",
      em = "leaflet lobes"
    )
  ),
  "Asplenium salignum" = bind_rows(
    on("Lithophyte or sometimes epiphyte", "lithophyte"),
    on("Lithophyte or sometimes epiphyte", "epiphyte", q = "sometimes"),
    short(),
    habit("ascending", "ascending", "decumbent"),
    tufted("Fronds tufted in groups of 7–22"),
    fronds("Fronds tufted in groups of 7–22", "7–22"),
    sti("Stipes 3–38 cm long"),
    k("wingless", "petiole_shape", "wingless", "not_decurrent", em = "stipe"),
    k(
      "Laminae simple to pinnate",
      "leaf_compoundness",
      "simple pinnate",
      "simple compound"
    ),
    k(
      "Laminae simple to pinnate",
      "leaf_lamina_division",
      "pinnate",
      "pinnately_compound"
    ),
    texture(
      "thinly coriaceous or chartaceous",
      "coriaceous chartaceous"
    ),
    shiny("shiny green on upper surface"),
    colour("shiny green on upper surface", "green"),
    glabrous("glabrous or minutely scaly@2", "lamina", n_scale),
    shape(
      "simple frond narrowly elliptic",
      "narrowly_elliptic",
      "narrowly_elliptical",
      em = "simple fronds"
    ),
    lam(
      "9–28 × 0.8–3.7 cm (once...",
      "simple fronds",
      txt = "(4.5–)9–28 × 0.8–3.7 cm",
      notes = paste(n_la, "Length of 4.5 cm seen once, on limestone.")
    ),
    base(
      "base cuneate to attenuate",
      "cuneate attenuate",
      em = "simple fronds"
    ),
    serrate(
      "margin slightly serrate and apex attenuate",
      "simple fronds"
    ),
    lam("pinnate form 11–42 × 8–25 cm", "pinnate fronds"),
    pairs("pinnae in 1–6(–9) pairs", "1–6(–9)"),
    shape("often falcate", "falcate", em = pn, q = "often"),
    shape(
      "linear or narrowly elliptic",
      "linear narrowly_elliptic",
      "linear narrowly_elliptical",
      em = pn
    ),
    pin("6–17 × 1–3.5 cm"),
    base("cuneate at base", "cuneate", em = pn),
    margin("entire or serrate", "entire serrate", "entire toothed_serrate", pn),
    apex("long-acuminate at apex@2", "acuminate", em = pn),
    base(
      "terminal pinna attenuate to cuneate at base",
      "attenuate cuneate",
      em = tpn
    ),
    apex(
      "gradually narrowing towards long-acuminate apex",
      "acuminate",
      em = tpn
    ),
    pin("to 30 × 3.5 cm", tpn)
  ),
  "Asplenium scalare" = bind_rows(
    on("Lithophyte or epiphyte", "lithophyte epiphyte"),
    short("Rhizomes short-creeping and to 5 cm long"),
    tufted(),
    fronds("7–12 per plant", "7–12", NA),
    sti(
      "Stipes to 2–4 cm long but really merging into the attenuate lamina base"
    ),
    simple(),
    lam("17–64 × 2.5–5.5 cm"),
    base(
      "base attenuate and decurrent",
      "attenuate",
      notes = "'decurrent' scored as petiole shape."
    ),
    winged("base attenuate and decurrent", "decurrent"),
    margin("margin entire", "entire"),
    k("undulate", "leaf_margin_posture", "undulate", em = "lamina"),
    texture("chartaceous", "chartaceous"),
    bud(c(
      "proliferous",
      "with a bud on the midrib at the base of the cauda"
    ))
  ),
  "Asplenium scolopendrioides" = bind_rows(
    ep_li(),
    habit("Rhizomes creeping and to 6 cm long", "creeping"),
    fronds(
      "7–10(-more?) in number",
      "7–10",
      paste("Printed '7-10(-more?)'; 'more?' not scored.", n_count)
    ),
    sti("Stipes to 4 cm"),
    simple("Laminae simple (Holttum says dissected in young plants)"),
    lam("35–55 × 3.8–6.5 cm"),
    base("base attenuate", "attenuate"),
    margin("margins entire or sinuate", "entire", notes = n_sin),
    colour("green", "green", em = "lamina"),
    texture(
      "chartaceous to leathery",
      "chartaceous leathery",
      "chartaceous coriaceous"
    ),
    glabrous(
      "glabrous or with a few small scales on midrib beneath",
      "lamina",
      n_scale
    )
  ),
  "Asplenium scortechinii" = bind_rows(
    on("Epiphyte (rarely on rocks)", "epiphyte"),
    on("Epiphyte (rarely on rocks)", "on_rocks", "lithophyte", q = "rarely"),
    short("Rhizomes short creeping or suberect and to 10 cm long"),
    habit(
      "Rhizomes short creeping or suberect and to 10 cm long",
      "suberect",
      "decumbent"
    ),
    tufted(),
    fronds("12–27 per plant", "12–27", NA),
    sti(
      "Stipes not distinct from lamina or up to 6 cm long",
      "to 6 cm"
    ),
    winged("winged"),
    simple(),
    shape("linear", "linear"),
    lam("(13–)22–86 × 1.4–4 cm"),
    base("attenuate towards base", "attenuate"),
    margin(
      "margin entire to shallowly and minutely serrate (sometimes only in upper part)",
      "entire serrate",
      "entire toothed_serrate"
    ),
    bud(
      "apex attenuate (apex rarely repeatedly bifurcating and then proliferous there)",
      q = "rarely"
    ),
    colour("green@2", "green", em = "lamina"),
    texture("chartaceous", "chartaceous"),
    angle("lateral veins forming angles of 70–80° to midrib", "70–80")
  ),
  "Asplenium tenerum" = bind_rows(
    all3(c("Epiphyte", "terrestrial or lithophyte")),
    short(
      "Rhizomes erect/ascending and short-creeping with stipes in two rows"
    ),
    habit(
      "Rhizomes erect/ascending and short-creeping with stipes in two rows",
      "erect ascending",
      "erect decumbent"
    ),
    two_rows(
      "Rhizomes erect/ascending and short-creeping with stipes in two rows"
    ),
    tufted("Fronds fairly close together in a tuft of 6–15"),
    fronds("Fronds fairly close together in a tuft of 6–15", "6–15"),
    sti("Stipes 5–23 cm long"),
    pinnate(),
    lam("11–52 × (3–)4–11 cm"),
    apex(
      "acuminate and often proliferous at higher altitudes",
      "acuminate"
    ),
    bud(
      "acuminate and often proliferous at higher altitudes",
      q = "often",
      notes = paste("Stated for plants at higher altitudes.", n_bud)
    ),
    shiny(
      "shiny mid-to dark green or yellowish green on the upper surface"
    ),
    colour(
      "shiny mid-to dark green or yellowish green on the upper surface",
      "mid_green dark_green yellowish_green",
      "green dark_green green_yellow"
    ),
    pairs("pinnae in (10–)17–33 pairs", "(10–)17–33"),
    shape("falcate", "falcate", em = pn),
    pin("(14–)18–65 × 6–20 mm"),
    basis(
      "basiscopic base subdimidiate to narrowly cuneate",
      "cuneate"
    ),
    acros(
      "acroscopic base auricled and subtruncate",
      "auricled subtruncate",
      clean = "auriculate truncate"
    ),
    serrate("margin regularly serrate with a single veinlet in each tooth", pn),
    apex("apex acuminate", "acuminate", em = pn),
    texture("chartaceous", "chartaceous")
  ),
  "Asplenium thunbergii" = bind_rows(
    all3(c("Epiphyte", "terrestrial or lithophyte")),
    short(),
    habit("suberect", "suberect", "decumbent"),
    tufted("tufted"),
    fronds("Fronds 8–21", "8–21"),
    sti("Stipes 10–22 cm long"),
    bipinnate(),
    shape("elliptic in outline", "elliptic", "elliptical"),
    lam(
      "17–40 (to 50 cm in Java) × 5–11 cm",
      txt = "17–40 × 5–11 cm",
      notes = paste(n_la, "'to 50 cm in Java' is outside the region.")
    ),
    colour("green", "green", em = "lamina"),
    texture("chartaceous", "chartaceous"),
    glabrous("glabrous", "lamina"),
    bud("often bearing proliferous buds in upper part", q = "often"),
    pairs(
      "pinnae in 16–30 (to 45 in Java) pairs",
      "16–30",
      notes = "'to 45 in Java' is outside the region."
    ),
    shape("elliptic", "elliptic", "elliptical", em = pn),
    pin("3–5 × 0.8–1.8 cm"),
    acros("acroscopic base auriculate", "auriculate"),
    apex(
      "apex round to obtuse",
      "round obtuse",
      "rounded obtuse",
      em = pn
    ),
    shape(
      "ultimate segments narrowly lanceolate",
      "narrowly_lanceolate",
      em = "ultimate segments"
    ),
    pin("to 10 × 1.5 mm", "ultimate segments"),
    apex("rounded at apex", "rounded", em = "ultimate segments"),
    margin("entire", "entire", em = "ultimate segments")
  ),
  "Asplenium truncatum" = bind_rows(
    on("Epiphyte or sometimes lithophyte", "epiphyte"),
    on("Epiphyte or sometimes lithophyte", "lithophyte", q = "sometimes"),
    short("Rhizomes short creeping to erect"),
    habit("Rhizomes short creeping to erect", "erect"),
    sti("Stipes 9–52 cm long"),
    num(
      "to 6 mm thick at base",
      "petiole_width",
      em = "stipe",
      notes = "Stipe thickness at the base."
    ),
    lam("Laminae (20–)30–160 × 11–22 cm"),
    k(
      "with the lower pinnae only slightly reduced",
      "leaf_compoundness",
      "pinnae",
      "compound",
      notes = "The description names pinnae but prints no '1-pinnate'."
    ),
    colour("bright green on upper surface", "bright_green", "green"),
    texture("chartaceous", "chartaceous"),
    pairs("pinnae (17–)21–68 pairs", "(17–)21–68"),
    pin("(40–)70–140 × 9–23 mm"),
    basis("basiscopic base narrowly cuneate", "cuneate"),
    acros(
      "acroscopic base broadly cuneate to truncate",
      "cuneate truncate"
    ),
    k(
      "both edges lobed for a third to three quarters with oblique rounded and bluntly toothed lobes",
      "leaf_lobation",
      "lobed_for_a_third_to_three_quarters",
      "lobed_shallow lobed_deep",
      em = pn
    ),
    margin(
      "rarely almost unlobed and merely deeply dentate",
      "dentate",
      "toothed_dentate",
      em = pn,
      q = "rarely"
    ),
    apex("apex long-acuminate", "acuminate", em = pn)
  ),
  "Asplenium unilaterale" = bind_rows(
    on(
      c("Lithophyte", "terrestrial or low epiphyte"),
      "lithophyte terrestrial epiphyte"
    ),
    short("rhizome long-creeping", "long_creeping"),
    sti("Stipe (4–)6–26 cm long"),
    winged("deeply grooved above with a narrow wing on each side"),
    pinnate(),
    lam("(8–)26–30 × (2.3–)3.5–8 cm"),
    shape("narrowly oblong in outline with...", "narrowly_oblong"),
    apex(
      "upper pinnae suddenly reduced to the lobed acuminate apex",
      "acuminate"
    ),
    shiny("shiny pale to dark green on upper surface"),
    colour(
      "shiny pale to dark green on upper surface",
      "pale_green dark_green"
    ),
    texture("chartaceous", "chartaceous"),
    pairs(
      "pinnae in (5–7–)12–25(–32) pairs",
      "(5–)12–25(–32)",
      notes = "Printed '(5-7-)12-25(-32)': 5 scored as the lowest number."
    ),
    shape(
      "like a curved parallelogram or narrowly triangular",
      "narrowly_triangular",
      em = pn,
      notes = "'like a curved parallelogram' has no level."
    ),
    pin("20–40(–60) × 7–21 mm"),
    margin(
      "serrate to double-serrate to dentate on the acroscopic margin",
      "serrate dentate",
      "toothed_serrate toothed_dentate",
      em = "pinnae acroscopic side"
    ),
    apex(
      c(
        "apex acute in lower",
        "rounded in upper pinnae",
        "or rounded to bluntly pointed in all pinnae"
      ),
      "acute rounded",
      em = pn,
      notes = "Acute in the lower and rounded in the upper pinnae, or rounded to bluntly pointed in all."
    ),
    glabrous(),
    angle("veins at 30–45° with costa", "30–45", pn)
  ),
  "Asplenium vittaeforme" = bind_rows(
    ep_li(),
    habit("creeping to suberect", "creeping suberect", "creeping decumbent"),
    sti(
      "Stipes up to 5 cm long and merging with the decurrent base of frond",
      "to 5 cm"
    ),
    winged(
      "Stipes up to 5 cm long and merging with the decurrent base of frond",
      "decurrent"
    ),
    simple(),
    shape("narrowly elliptic", "narrowly_elliptic", "narrowly_elliptical"),
    lam(
      "28–80+ × 4.3–9.5 cm",
      txt = "28–80 × 4.3–9.5 cm",
      notes = paste(n_la, "Length printed '80+': a lower bound of the maximum.")
    ),
    base("base gradually attenuate", "attenuate"),
    apex(
      "apex acuminate to attenuate and sometimes notched",
      "acuminate",
      notes = n_att
    ),
    texture("leathery", "leathery", "coriaceous"),
    colour(
      "green to dark green",
      "green dark_green",
      em = "lamina"
    ),
    angle(
      "veins forming angles of c. 45–70° or more with midribs",
      "45–70",
      notes = "Printed 'c. 45-70 degrees or more'."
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
          hit <- if (str_ends(x, fixed("..."))) {
            pb$pid[str_starts(pb$piece, fixed(str_sub(x, end = -4)))]
          } else {
            pb$pid[pb$piece == x]
          }
          if (!is.na(occ)) {
            hit <- hit[occ]
          }
          if (length(hit) != 1 || is.na(hit)) {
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
    trait_value_raw = map_chr(pid, \(i) paste(pieces$piece[i], collapse = ", "))
  ) |>
  left_join(
    pieces |> select(p1 = pid, rank, pdf_page, printed_page),
    by = "p1"
  ) |>
  mutate(source_section = "Description") |>
  select(-piece, -pid, -p1)

# ---- unmapped description pieces --------------------------------------------

# A piece names its organ or takes that of the piece before it.
organ_re <- c(
  "(?<!the )rhizome scales\\b|^Rhizome scales\\b|^(scales|apex with (narrowly|dense)|with (many small dark|lanceolate) .*scales|with scales (?!as)|with two rows of fronds|(the )?apex .*scal)" = "rhizome scales",
  "^[Rr]hizomes?\\b" = "rhizome",
  "^Fronds\\b" = "fronds",
  "^[Ss]tipes?\\b" = "stipe",
  "^[Rr]achis\\b|on rachis\\b" = "rachis",
  "^(pinnules|largest pinnules|leaflets)\\b" = "pinnules",
  "^terminal pinna\\b" = "terminal pinna",
  "^apical pinna\\b" = "apical pinna",
  "^((lateral|lower|upper|basal|lowest|middle|lowermost|largest|the (lower|upper|middle|lowest|basal|apical|lowermost)( pinnae| ones)?|basal acroscopic) )?pinnae\\b|^the (lower|upper|lowest|lowermost|middle|basal pair|apical pinnae)\\b|^(basiscopic|acroscopic) (base|margin)" = "pinnae",
  "^(ultimate segments|lobes|the lobes)\\b" = "lobes",
  "^([Ll]aminae?|frond apex|simple frond|pinnate form)\\b" = "lamina",
  "^(midrib|costa)\\b" = "midrib",
  "^(lateral )?veins?\\b|^the main ones\\b|^marginal teeth\\b|^the free unbranched veins\\b" = "veins",
  "^(Sori|sori|the total number of sori)\\b" = "sori",
  "^[Ii]ndusia\\b|\\bindusium\\b" = "indusia",
  "^sporangia\\b" = "sporangia",
  "^(Spores|exospore|perispore)\\b" = "spores",
  "^Gametophytes\\b" = "gametophyte"
)
organ_of <- function(x) {
  # sori are placed "on veins", "near the costa"; they stay sori
  if (str_detect(x, "^Sori\\b")) {
    return("sori")
  }
  hit <- which(str_detect(x, names(organ_re)))
  if (length(hit)) organ_re[[hit[1]]] else NA_character_
}
character_of <- function(x) {
  case_when(
    str_detect(x, "\\d.*\\b(mm|cm)\\b") ~
      "size",
    str_detect(
      x,
      "\\bscal(y|es)\\b|\\bglabr|\\bhairs?\\b|hair-|protuberances|projections|root-hairs|rootlets|spongy"
    ) ~
      "indumentum",
    str_detect(x, "proliferous") ~ "description",
    str_detect(x, "^(Sori )?\\d") ~ "count",
    str_detect(
      x,
      "\\b(green|brown|black|blackish|purple|purplish|paler?|dark|concolorous|straw-coloured|bright|lighter|white dots|colour)\\b"
    ) ~ "colour",
    str_detect(
      x,
      "\\b(grooved?|sulcate|shiny|ridges|raised|flat|prominent|wings?|winged|wingless|ridge|distinct on both|profile)\\b"
    ) ~
      "surface",
    str_detect(
      x,
      "\\bcrisped|narrowing|narrowly|triangular|attenuate|acuminate|caudate|cuneate|linear|oblong|elliptic|lanceolate|ovate|dimidiate|trapezoid|crescent|straight|curved|hastate|sinuous|notched|falcate|slender|broadest|widest|acute"
    ) ~
      "shape",
    str_detect(
      x,
      "\\b(lobed|lobes?|toothed|entire|subentire|dissected|dentate|serrate)\\b"
    ) ~
      "division",
    str_detect(
      x,
      "\\b(clathrate|chartaceous|thin|thinly|thin-walled|firm|membranous|herbaceous|stiff|leathery|fleshy|spongy|soft)\\b"
    ) ~
      "texture",
    str_detect(x, "\\b(persistent|caducous)\\b") ~ "persistence",
    str_detect(x, "\\b(forked|veins?|free|costa|midrib)\\b") ~ "venation",
    str_detect(x, "\\d") ~ "count",
    str_detect(
      x,
      "\\b(spreading|erect|arching|porrect|patent|close|closely|spaced|apart|tuft|tufted|group|opposite|alternate|ascending|reflex|sessile|stalked|overlapping|appressed|deflexed|opening|pairs|reduced|reducing|largest)"
    ) ~ "arrangement",
    .default = flora_character_of(x)
  )
}

used <- unlist(scored_rows$pid)
desc_unmapped <- pieces |>
  mutate(organ = map_chr(piece, organ_of)) |>
  group_by(block) |>
  fill(organ, .direction = "down") |>
  ungroup() |>
  filter(pid %notin% used) |>
  mutate(
    organ = coalesce(organ, "plant"),
    # "or reflexed ..." belongs to the piece before
    joined = lag(pid, default = 0L) == pid - 1L &
      lag(clause, default = 0L) == clause &
      str_detect(piece, "^or "),
    row = cumsum(!joined)
  ) |>
  summarise(
    across(c(block, rank, organ, pdf_page, printed_page), first),
    trait_value_raw = paste(piece, collapse = ", "),
    .by = row
  ) |>
  mutate(
    ch = character_of(str_remove(trait_value_raw, "^([Rr]hizome )?scales ")),
    detail = case_when(
      str_detect(trait_value_raw, "both forms on the same plant") ~
        "candidate leaf heterophylly",
      organ == "rhizome" & ch == "size" ~ "candidate rhizome size",
      organ == "rhizome scales" & ch == "size" ~ "candidate scale size",
      organ == "sori" & ch == "size" ~ "candidate sorus size",
      organ == "indusia" & ch == "size" ~ "candidate indusium width",
      .default = NA_character_
    ),
    notes = flora_unmapped_note(organ, ch, detail),
    source_section = "Description"
  ) |>
  select(-row, -organ, -ch, -detail)

# ---- other sections ---------------------------------------------------------

# One unmapped row per sentence of every labelled section. Nomenclature and
# vernacular names are not trait text; types are in Beentje_2020_vouchers.csv.
sec_paras <- paras |>
  filter(
    section %notin%
      c("Nomenclature", "Description", "Vernacular names", "English name")
  )
sentences <- map_dfr(seq_len(nrow(sec_paras)), \(r) {
  p <- sec_paras[r, ]
  # "... descriptions: forma retusum –Pinnae ... altitude. forma tenerum –..."
  tibble(
    text = flora_split_sentences(p$text_n) |>
      str_split("(?<=[.:]) (?=forma \\w+ \u2013)") |>
      unlist()
  ) |>
    flora_chunk_pages(p$text_n, p) |>
    mutate(block = p$block, rank = p$rank, section = p$section)
})
sec_unmapped <- sentences |>
  mutate(
    # A. tenerum: two forms described only in a "key" in the Notes (p. 202).
    form_name = str_match(text, "^(forma \\w+) \u2013")[, 2],
    detail = case_when(
      !is.na(form_name) ~ "infraspecific annotation",
      str_detect(text, "catches leaf litter|does not trap litter") ~
        "candidate litter trapping",
      str_detect(text, "survive dry periods") ~
        "candidate desiccation tolerance",
      str_detect(text, "co-exist on a single rhizome") ~
        "candidate leaf heterophylly",
      str_detect(text, "\\(up to 1 m high\\?\\)") ~
        "height on the host tree printed with '?', not scored",
      .default = NA_character_
    ),
    notes = flora_unmapped_note(
      "section",
      "text",
      case_when(
        is.na(detail) ~ str_to_lower(section),
        !is.na(form_name) ~ detail,
        .default = paste(str_to_lower(section), detail, sep = "; ")
      )
    ),
    section = if_else(is.na(form_name), section, "Infraspecific annotation"),
    block = if_else(is.na(form_name), block, paste(block, form_name)),
    rank = if_else(is.na(form_name), rank, "forma")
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
stopifnot(sum(sec_unmapped$rank == "forma") == 2)

# Scored statements from these sections. The sentence stays an unmapped row
# too, since its other clauses are not scored.
sec <- function(taxon, fragment, r) {
  s <- sentences |> filter(block == taxon, str_detect(text, fixed(fragment)))
  if (nrow(s) != 1) {
    stop(taxon, ": '", fragment, "' matched ", nrow(s), " sentences")
  }
  r |>
    mutate(
      block = taxon,
      rank = taxa$rank[taxa$block == taxon],
      trait_value_raw = fragment,
      pdf_page = s$pdf_page,
      printed_page = s$printed_page,
      source_section = s$section
    ) |>
    select(-piece)
}
sub <- function(taxon, fragment, value, clean, q = NA, notes = NA) {
  sec(taxon, fragment, on(fragment, value, clean, q, notes))
}
high <- function(taxon, fragment, txt, q = NULL, notes = NA) {
  r <- num(
    fragment,
    "plant_height_epiphyte",
    txt,
    notes = str_squish(paste(
      "Height above ground at which the plant grows on trees.",
      coalesce(notes, "")
    )),
    unit = "m"
  )
  if (!is.null(q)) {
    r$cq <- q
  }
  sec(taxon, fragment, r)
}
a <- function(x) paste(gen, x)
sec_scored <- bind_rows(
  sub(
    a("affine"),
    "Low trunk epiphyte (less than 4 m high) in shade, associated with A. nidus, or on rocks in forest",
    "epiphyte on_rocks",
    "epiphyte lithophyte"
  ),
  high(
    a("affine"),
    "Low trunk epiphyte (less than 4 m high)",
    "to 4",
    notes = "Printed 'less than 4 m'."
  ),
  sub(
    a("batuense"),
    "Low epiphyte on tree trunks or roots",
    "epiphyte",
    "epiphyte"
  ),
  sub(
    a("batuense"),
    "less often on rocks (twice) or terrestrial (recorded once)",
    "on_rocks terrestrial",
    "lithophyte terrestrial",
    q = "less often"
  ),
  sub(a("borneense"), "On rocks in shade", "on_rocks", "lithophyte"),
  sub(
    a("borneense"),
    "less often a tree trunk epiphyte",
    "epiphyte",
    "epiphyte",
    q = "less often"
  ),
  sub(
    a("longissimum"),
    "Epiphyte on oil palm, terrestrial in peat swamp or heath/kerangas, on rock faces in forest",
    "epiphyte terrestrial on_rock_faces",
    "epiphyte terrestrial lithophyte"
  ),
  sub(
    a("macrophyllum"),
    "On mossy boulders in shade, less often on limestone cliffs",
    "on_boulders on_limestone_cliffs",
    "lithophyte"
  ),
  sub(
    a("merapohense"),
    "on vertical limestone rock surface",
    "on_rock_surface",
    "lithophyte"
  ),
  sub(
    a("nidus var. nidus"),
    "On tree trunks or in branch crotch or on large horizontal branches",
    "on_trees",
    "epiphyte"
  ),
  high(
    a("nidus var. nidus"),
    "in semi-shade at (0.1–)2–20 m high in primary or secondary forest",
    "(0.1–)2–20"
  ),
  sub(
    a("nidus var. nidus"),
    "rarely on walls or rock faces",
    "on_walls on_rock_faces",
    "lithophyte",
    q = "rarely"
  ),
  sub(
    a("nidus var. nidus"),
    "even more rarely terrestrial",
    "terrestrial",
    "terrestrial",
    q = "very rarely",
    notes = "Printed 'even more rarely'."
  ),
  sub(
    a("nidus var. musifolium"),
    "low to medium epiphyte, on dead and living trees",
    "epiphyte",
    "epiphyte"
  ),
  sub(
    a("nitidum"),
    "Epiphyte on tree trunks (also sometimes on oil palms), on rocks in shade",
    "epiphyte on_rocks",
    "epiphyte lithophyte"
  ),
  sub(
    a("normale"),
    "Terrestrial on forest floor, on dead wood or as a low epiphyte on base of tree trunks or roots, on moist rocks",
    "terrestrial epiphyte on_rocks",
    "terrestrial epiphyte lithophyte"
  ),
  sub(a("obscurum"), "On rocks along streams", "on_rocks", "lithophyte"),
  sub(a("oxyphyllum"), "On limestone rocks", "on_rocks", "lithophyte"),
  sub(
    a("oxyphyllum"),
    "rarely found in soil on limestone",
    "in_soil",
    "terrestrial",
    q = "rarely"
  ),
  sub(
    a("pellucidum"),
    "Low epiphyte on base of tree trunks (to 3 m above ground) in shade, also epiphytic on oil palms",
    "epiphyte",
    "epiphyte"
  ),
  high(
    a("pellucidum"),
    "Low epiphyte on base of tree trunks (to 3 m above ground)",
    "to 3"
  ),
  sub(
    a("pellucidum"),
    "less often on rocks including limestone or terrestrial",
    "on_rocks terrestrial",
    "lithophyte terrestrial",
    q = "less often"
  ),
  sub(
    a("perakense"),
    "On mossy tree trunks to 1 m above ground",
    "on_tree_trunks",
    "epiphyte"
  ),
  high(a("perakense"), "On mossy tree trunks to 1 m above ground", "to 1"),
  sub(
    a("phyllitidis subsp. malesicum"),
    "on tree trunks at 0–9(–15) m high or on rocks near streams",
    "on_tree_trunks on_rocks",
    "epiphyte lithophyte"
  ),
  sub(
    a("phyllitidis subsp. malesicum"),
    "once ‘common on ground in swamp forest’",
    "on_ground",
    "terrestrial",
    q = "rarely",
    notes = "Printed 'once'."
  ),
  high(
    a("phyllitidis subsp. malesicum"),
    "on tree trunks at 0–9(–15) m high",
    "0–9(–15)",
    notes = "The zero minimum is not scored."
  ) |>
    filter(trait_value != "0"),
  sub(
    a("robustum"),
    "A common epiphyte at 0.6–6 m high on tree trunks",
    "epiphyte",
    "epiphyte"
  ),
  high(
    a("robustum"),
    "A common epiphyte at 0.6–6 m high on tree trunks",
    "0.6–6"
  ),
  sub(a("salignum"), "On moist mossy rocks", "on_rocks", "lithophyte"),
  sub(
    a("salignum"),
    "rarely an epiphyte low on tree trunks",
    "epiphyte",
    "epiphyte",
    q = "rarely"
  ),
  sub(a("scalare"), "On rocks by streams", "on_rocks", "lithophyte"),
  sub(
    a("scalare"),
    "less often a low epiphyte on tree roots or trunks to 1.5 m above ground",
    "epiphyte",
    "epiphyte",
    q = "less often"
  ),
  high(
    a("scalare"),
    "less often a low epiphyte on tree roots or trunks to 1.5 m above ground",
    "to 1.5"
  ),
  sub(
    a("scolopendrioides"),
    "Low-level epiphyte on base of trees or on dead wood in shady forest, also on rocks beside streams",
    "epiphyte on_rocks",
    "epiphyte lithophyte"
  ),
  sub(
    a("scortechinii"),
    "An occasional epiphyte in montane forests, never very common, 0.5–9 m high on tree trunks in forest",
    "epiphyte",
    "epiphyte",
    notes = "'occasional' is how common the plant is, not how often it is epiphytic."
  ),
  high(
    a("scortechinii"),
    "0.5–9 m high on tree trunks in forest",
    "0.5–9"
  ),
  sub(
    a("scortechinii"),
    "less often on mossy rocks",
    "on_rocks",
    "lithophyte",
    q = "less often"
  ),
  sub(
    a("tenerum"),
    "Low epiphyte on base of tree trunk (up to 2, rarely to 5 m high) and roots in shade",
    "epiphyte",
    "epiphyte"
  ),
  high(a("tenerum"), "(up to 2, rarely to 5 m high)", "to 2", q = "usually"),
  high(a("tenerum"), "(up to 2, rarely to 5 m high)", "to 5", q = "rarely"),
  sub(
    a("tenerum"),
    "less often terrestrial or on rocks (granite)",
    "terrestrial on_rocks",
    "terrestrial lithophyte",
    q = "less often"
  ),
  sub(
    a("thunbergii"),
    "Low epiphyte on base of tree trunks (to 3.5 m above ground), lower branches of lianas or on roots, terrestrial or on rocks",
    "epiphyte terrestrial on_rocks",
    "epiphyte terrestrial lithophyte"
  ),
  high(
    a("thunbergii"),
    "Low epiphyte on base of tree trunks (to 3.5 m above ground)",
    "to 3.5"
  ),
  sub(
    a("truncatum"),
    "Low epiphyte on base of tree trunks (to a maximum of 5 m high, usually lower)",
    "epiphyte",
    "epiphyte"
  ),
  high(
    a("truncatum"),
    "(to a maximum of 5 m high, usually lower)",
    "to 5",
    notes = "Printed 'usually lower'."
  ),
  sub(
    a("truncatum"),
    "rarely on boulders in shade",
    "on_boulders",
    "lithophyte",
    q = "rarely"
  ),
  sub(
    a("unilaterale"),
    "On or near rocks by streams or on limestone in moist sheltered sites",
    "on_rocks",
    "lithophyte"
  ),
  sub(
    a("unilaterale"),
    "less often a low epiphyte on base of tree trunks or terrestrial",
    "epiphyte terrestrial",
    "epiphyte terrestrial",
    q = "less often"
  ),
  sub(
    a("vittaeforme"),
    "Usually a low epiphyte or on dead wood",
    "epiphyte",
    "epiphyte",
    q = "usually"
  ),
  sub(
    a("vittaeforme"),
    "sometimes on mossy rock or limestone",
    "on_rock",
    "lithophyte",
    q = "sometimes"
  )
)

# ---- copy-down and assembly -------------------------------------------------

own_all <- bind_rows(own_desc, sec_scored) |> mutate(region = PM)
higher <- own_all |> filter(rank == "family")
own <- own_all |> filter(rank != "family")
members <- taxa |>
  transmute(block, genus = gen, group = NA_character_, species, rank)

# "Description as for the family" (p. 172): the family values are also those
# of the genus.
genus_rows <- higher |>
  mutate(
    block = gen,
    rank = "genus",
    rank_scored_from = "family",
    source_section = "Family description",
    notes = str_squish(paste(
      coalesce(notes, ""),
      "The genus is 'as for the family' (p. 172)."
    ))
  )

copied <- flora_copy_down(higher, own, members)
if (nrow(attr(copied, "rejected"))) {
  print(attr(copied, "rejected"))
}
# One plant of A. salignum can bear simple and pinnate fronds, so "monomorphic"
# (sterile and fertile fronds alike) is not copied to it.
copied <- copied |>
  filter(!(block == a("salignum") & trait == "leaf_heterophylly"))

# The varieties of A. nidus differ in frond width, apex and base (key, p. 183):
# var. nidus does not inherit these from the species, nor var. musifolium the
# base.
inherited <- flora_inherit_infraspecific(own, members) |>
  filter(
    !(block == a("nidus var. nidus") &
      trait %in% c("leaf_width", "leaf_apex_shape", "leaf_base_shape")),
    !(block == a("nidus var. musifolium") & trait == "leaf_base_shape")
  )

out <- bind_rows(
  own,
  higher |> mutate(region = NA),
  genus_rows |> mutate(region = NA),
  copied,
  inherited,
  desc_unmapped,
  sec_unmapped
) |>
  mutate(
    # flora_copy_down() drops the rank of the member
    taxon_rank = case_when(
      block == fam ~ "family",
      block == gen ~ "genus",
      str_detect(block, " forma ") ~ "forma",
      str_detect(block, " var\\. ") ~ "variety",
      str_detect(block, " subsp\\. ") ~ "subspecies",
      .default = "species"
    )
  ) |>
  transmute(
    taxon_name = block,
    taxon_rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # FPM species descriptions describe the species in Peninsular Malaysia;
    # family values and copied rows have no region.
    population_region = case_when(
      !is.na(trait) ~ region,
      taxon_rank %notin% c("family", "genus") ~ PM,
      .default = NA_character_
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
  flora_merge_duplicate_keys() |>
  flora_finalise(traits) |>
  arrange(taxon_name, is.na(trait), trait)

stopifnot(all(out$trait[!is.na(out$trait)] %in% names(traits)))
write_csv(out, "data/Beentje_2020/raw/trait_data.csv", na = "")
write_csv(
  flora_unmapped_summary(out),
  "data/Beentje_2020/raw/unmapped_terms.csv",
  na = ""
)

# ---- taxon flags ------------------------------------------------------------

n_mapped <- out |>
  filter(!is.na(trait)) |>
  count(taxon_name, name = "n_mapped_rows")
# Named in the treatment but not in Peninsular Malaysia (pp. 190, 209).
not_here <- c(
  "aethiopicum",
  "crinicaule",
  "excisum",
  "finlaysonianum",
  "prolongatum",
  "pseudolaserpitiifolium",
  "tenuifolium"
)
bind_rows(
  paras |>
    filter(status != "excluded") |>
    distinct(taxon_name = block, taxon_rank = rank, status) |>
    mutate(
      flag = case_when(
        taxon_name == gen ~
          "'Description as for the family' (p. 172); values from the family.",
        taxon_name == a("nidus") ~
          "Two varieties in the region; the description is scored at species rank.",
        taxon_name == a("nidus var. nidus") ~
          "No description of its own; inherits from the species, except frond width, apex and base.",
        taxon_name == a("nidus var. musifolium") ~
          "Own frond width and apex; other values inherited from the species, except the base.",
        taxon_name == a("phyllitidis") ~
          "One subspecies in the region, but the species has its own description, scored at species rank.",
        taxon_name == a("phyllitidis subsp. malesicum") ~
          "Own description covers rhizome scales and sori only; other values inherited from the species.",
        .default = ""
      )
    ),
  tibble(
    taxon_name = a(c("tenerum forma retusum", "tenerum forma tenerum")),
    taxon_rank = "forma",
    status = "key annotation",
    flag = "Described only in a 'key' in the Notes (p. 202); not scored."
  ),
  tibble(
    taxon_name = a(not_here),
    taxon_rank = "species",
    status = "excluded",
    flag = "Not in Peninsular Malaysia according to the author; not scored."
  )
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L)) |>
  relocate(n_mapped_rows, .before = flag) |>
  write_csv("data/Beentje_2020/raw/taxon_flags.csv", na = "")
