# Yii_1995: Araucariaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 27-32.
#
# Input:   the clauses typed below from the text layer of Araucariaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Yii_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Yii_1995"
page_offset <- 20L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
cone <- "seed cone"
strobilus <- k("fruit_type", "female cones", "strobilus", em = cone)
inner_bark <- function(raw) {
  C(raw, "inner bark | texture", "inner bark | colour")
}
exudate <- function(raw) C(raw, "exudate | colour")
# size NULL: no size printed
juvenile <- function(raw, size = NULL) {
  if (is.null(size)) {
    return(C(raw, "juvenile leaves | shape"))
  }
  d <- str_split_1(size, " x ")
  C(
    raw,
    v(
      "leaf_length_juvenile_leaves",
      paste("to", d[1], "cm"),
      em = "juvenile leaf",
      note = "Whether the petiole is included is not stated."
    ),
    v("leaf_width_juvenile_leaves", paste("to", d[2]), em = "juvenile leaf"),
    "juvenile leaves | shape"
  )
}
male_cones <- function(raw) {
  C(raw, "pollen cones | shape", "pollen cones | size")
}
sporophylls <- function(raw) {
  C(raw, "microsporophylls | shape", "microsporophylls | size")
}
seed_scales <- function(raw) {
  C(raw, "cone scales | shape", "cone scales | size")
}
wing <- k("dispersal_appendage", "wing", "wings")
flat_ovoid <- k("seed_shape", "flattened ovoid", "ovoid_flattened")
cuneate_rounded <- k("leaf_base_shape", "cuneate rounded", "cuneate rounded")

araucariaceae <- taxon(
  "Araucariaceae",
  "family",
  P(27),
  C(
    "Monoecious trees or rarely shrubs",
    k("sex_type"),
    k("plant_growth_form", "trees", "tree", q = "usually"),
    k("plant_growth_form", "shrubs", "shrub", q = "rarely")
  ),
  exudate("Exudate resinous, colourless or slightly whitish"),
  C("Leaves simple", k("leaf_compoundness")),
  C(
    "spiral, opposite, sub-opposite or in whorls",
    k("leaf_arrangement", "spiral", "spiral"),
    k("leaf_phyllotaxis", "opposite whorls", "opposite whorled")
  ),
  C(
    "scale- or needle-like or broad leathery blades with many faint closed longitudinal veins",
    k("leaf_type", "scale needle broad", "scale needle broadleaf"),
    "leaf | texture | broad blades only",
    "leaf | venation"
  ),
  C("Male and female cones on separate branches", "cones | arrangement"),
  C(
    "Male cones solitary, lateral or rarely terminal, cylindrical, consisting of numerous spirally arranged microsporophylls, each bearing a few to numerous microsporangia at the abaxial or lower side of an enlarged shield-like apex",
    "pollen cones | arrangement",
    "pollen cones | shape",
    "microsporophylls | description"
  ),
  C(
    "Female cones solitary, terminal on robust shoots or pedunculate with bracts at the base, ovoid or round, consisting of an axis with numerous spirally arranged seed-scales (megasporophylls), each bearing a solitary seed (ovule) on the adaxial (upper) surface",
    k("fruit_shape", "ovoid round", "ovoid globoid", em = cone),
    "seed cones | arrangement",
    "cone scales | arrangement"
  ),
  C(
    "mature female cones large, woody",
    strobilus,
    k("fruit_constitution", "woody", "woody", em = cone)
  ),
  C("cone-scales wedge-shaped", "cone scales | shape"),
  C("Seed winged or not", "seed | presence | wing present or absent"),
  C(
    "cotyledons either in 2 fused pairs or of 4 independent units",
    "cotyledons | count"
  )
)

agathis <- taxon(
  "Agathis",
  "genus",
  P(27),
  C("Usually large trees", k("plant_growth_form", "trees", "tree")),
  C(
    "Bole straight and cylindrical, often swollen at the base or with large superficial roots",
    k("root_system_type", "superficial", "shallow_rooted", q = "often"),
    "bole | shape"
  ),
  C(
    "Bark light-grey to greyish brown, usually smooth and lenticellate when young",
    k("bark_colour", "light_grey greyish_brown", "grey brown"),
    k(
      "bark_texture",
      "smooth",
      "smooth",
      em = "young bark",
      q = "usually"
    ),
    "bark | surface | lenticels"
  ),
  C(
    "gradually peeling off into thin irregular flakes, leaving behind irregular pock-marks on larger trees",
    k("bark_texture", "flakes", "flaky", em = "mature bark"),
    "bark | surface | pock-marks"
  ),
  inner_bark("inner bark granular, reddish brown"),
  C(
    "Twigs glabrous, greenish",
    k("stem_hairs", "glabrous", "glabrous"),
    "twigs | colour"
  ),
  C(
    "Terminal buds globular, usually covered with several pairs of overlapping scales",
    "buds | shape",
    "buds | description | scales"
  ),
  C(
    "Petioles usually very short, hardly distinguishable from the blades, slightly channelled above",
    "petiole | size",
    "petiole | shape"
  ),
  C("Leaves entire", k("leaf_margin")),
  P(28),
  C(
    "spirally arranged on the older branches and decussate on the young twigs",
    k("leaf_arrangement", "spiral decussate", "spiral decussate")
  ),
  C(
    "size and shape extremely variable, lanceolate, ovate, to elliptic, without distinct midrib",
    k("leaf_shape"),
    "leaf | venation"
  ),
  C(
    "juvenile leaves distinctly larger than the adult leaves and often have more acuminate apices",
    "juvenile leaves | size",
    "juvenile leaves | shape"
  ),
  C(
    "Male cones subtended by several pairs of bracts, sessile or shortly pedunculate",
    "pollen cones | description"
  ),
  C(
    "Female cones with numerous closely appressed more or less triangular seed-scales",
    strobilus,
    "cone scales | shape"
  ),
  C(
    "Seed flattened ovoid, with 2 unequal lateral wings",
    flat_ovoid,
    k("dispersal_appendage", "wings", "wings")
  ),
  C(
    "cotyledon 2, opposite and leaf-like",
    k("cotyledon_function", "leaf-like", "foliaceous"),
    "cotyledons | count"
  )
)

borneensis <- taxon(
  "Agathis borneensis",
  "species",
  region = region,
  P(29),
  C(
    "Emergent tree to 55 m tall and 100 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 55 m"),
    v("stem_diameter", "to 100 cm"),
    "plant | description | emergent"
  ),
  # "maurish" as printed.
  C(
    "Bark warty lenticellate, papery scaly or flaky, maurish grey",
    k("bark_texture", "papery flaky", "papery flaky"),
    k("bark_colour", "grey", "grey"),
    "bark | surface | lenticels"
  ),
  inner_bark("inner bark granular, pale brown"),
  juvenile(
    "Leaves when juvenile ovate to lanceolate, up to 14 x 4 cm",
    "14 x 4 cm"
  ),
  C(
    "when adult elliptic to ovate, 6--12 x 2--3.5 cm, leathery, glabrous",
    k("leaf_shape"),
    lw("leaf", "6--12 x 2--3.5 cm"),
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C(
    "base cuneate rounded, apex acute",
    cuneate_rounded,
    k("leaf_apex_shape", "acute", "acute")
  ),
  male_cones(
    "Male cones oblong, 4--7 cm long, 20--25 mm across, on short peduncles, 2--10 mm long"
  ),
  sporophylls("microsporophylls 6--7 x 4.5--5 mm, with broad, rounded apex"),
  C(
    "Female cones ovoid, 6--8.5 x 5.5--6.5 cm",
    k("fruit_shape", "ovoid", "ovoid", em = cone),
    lw("fruit", "6--8.5 x 5.5--6.5 cm", em = cone)
  ),
  seed_scales(
    "seed-scales 30--40 x 25--28 mm, roughly triangular in shape with well rounded apical margin"
  ),
  C(
    "Seeds flattened ovoid, c. 12 x 9 mm, with one well-developed wing, c. 20 x 16 mm",
    flat_ovoid,
    lw("seed", "c. 12 x 9 mm"),
    wing,
    "seed wing | size"
  )
)

endertii <- taxon(
  "Agathis endertii",
  "species",
  region = region,
  P(29),
  C(
    "Emergent tree to 60 m and 100 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 60 m"),
    v("stem_diameter", "to 100 cm"),
    "plant | description | emergent"
  ),
  C(
    "Bark smooth with shallow pock-marks and scales, grey-purplish brown",
    k("bark_texture", "smooth", "smooth"),
    k("bark_colour", "grey purplish brown", "grey brown"),
    "bark | surface | pock-marks and scales"
  ),
  inner_bark("inner bark granular, straw-brown"),
  exudate("Exudate whitish, opaque"),
  juvenile("Leaves when juvenile lanceolate, with blunt or acute apex"),
  C(
    "when adult elliptic, 5--9 x 1.8--3.5 cm, leathery and slightly glaucous on undersurface",
    k("leaf_shape"),
    lw("leaf", "5--9 x 1.8--3.5 cm"),
    k("leaf_constitution"),
    k("leaf_glaucousness", em = "lower surface")
  ),
  C(
    "base cuneate rounded, apex broadly acute or rarely blunt",
    cuneate_rounded,
    k("leaf_apex_shape", "acute", "acute", q = "usually"),
    k("leaf_apex_shape", "blunt", "obtuse", q = "rarely")
  ),
  male_cones(
    "Male cones cylindrical, 2.6--3.8 cm long, 7--10 mm across, sessile"
  ),
  # 25 x 20 mm is larger than the cone is wide; probably 2.5 x 2 mm.
  sporophylls(
    "microsporophylls spoon-shaped, c. 25 x 20 mm, with spreading and slightly angled apical margin"
  ),
  C(
    "Female cones shortly ovoid, c. 4.5 x 7 cm",
    k("fruit_shape", "ovoid", "ovoid", em = cone),
    lw("fruit", "c. 4.5 x 7 cm", em = cone)
  ),
  seed_scales(
    "seed-scales c. 32 x 42 mm, more or less triangular with well rounded apical margin, and a distinct protruding lip (c. 8 x 3 mm) at the apical margin"
  ),
  C(
    "Seed flattened ovoid, c. 11 x 8 mm; wing one, c. 18 x 14 mm",
    flat_ovoid,
    lw("seed", "c. 11 x 8 mm"),
    wing,
    "seed wing | size"
  )
)

kinabaluensis <- taxon(
  "Agathis kinabaluensis",
  "species",
  region = region,
  P(30),
  C(
    "Tree up to 36 m tall, becoming relatively stunted on exposed ridges and summits",
    k("plant_growth_form"),
    v("plant_height", "to 36 m"),
    "plant | description | stunted on ridges"
  ),
  C(
    "Bark dark brown, with numerous lenticels, peeling off into irregular flakes",
    k("bark_colour", "dark_brown", "brown_dark"),
    k("bark_texture", "flakes", "flaky"),
    "bark | surface | lenticels"
  ),
  inner_bark("inner bark granular, reddish brown"),
  exudate("Exudate white"),
  juvenile(
    "Leaves when juvenile ovate, up to 9 x 4.4 cm, apex strongly acuminate",
    "9 x 4.4 cm"
  ),
  C(
    "when adult ovate, 3.5--7 x 1.8--3.2 cm",
    k("leaf_shape"),
    lw("leaf", "3.5--7 x 1.8--3.2 cm")
  ),
  C(
    "base cuneate rounded, apex slightly acuminate or more or less round and blunt with distinct tips on smaller leaves",
    cuneate_rounded,
    k(
      "leaf_apex_shape",
      "acuminate round blunt",
      "acuminate rounded obtuse"
    )
  ),
  male_cones(
    "Male cones cylindrical, 1.8--3 cm long, 8--10 mm across, nearly sessile or on very short peduncles"
  ),
  sporophylls(
    "microsporophylls spoon-shaped, c. 1.7 x 1.4 mm, with very slightly angled apical margin"
  ),
  C(
    "Female cones ovoid, c. 8 x 11 cm",
    k("fruit_shape", "ovoid", "ovoid", em = cone),
    lw("fruit", "c. 8 x 11 cm", em = cone)
  ),
  seed_scales(
    "seed-scales 28--32 x 40--45 mm, with distinct narrow ridges along apical margin and broadly rounded at the upper end"
  ),
  C(
    "Seed c. 11 x 7 mm, distinctly acute at one end and with a broad wing c. 20 x 12 mm at the other",
    lw("seed", "c. 11 x 7 mm"),
    wing,
    "seed | shape | acute at one end",
    "seed wing | size"
  )
)

lenticula <- taxon(
  "Agathis lenticula",
  "species",
  region = region,
  P(30),
  C("Tree to 45 m tall", k("plant_growth_form"), v("plant_height", "to 45 m")),
  C(
    "Bark greyish brown, with numerous small lenticels",
    k("bark_colour", "greyish_brown", "grey brown"),
    "bark | surface | lenticels"
  ),
  C(
    "young bark distinctly covered with thin exfoliating flakes, gradually breaking into irregular plates",
    k("bark_texture", "flakes", "flaky", em = "young bark"),
    "bark | surface | plates"
  ),
  inner_bark("inner bark granular, reddish brown"),
  exudate("Exudate whitish, gradually turning yellow"),
  juvenile(
    "Leaves when juvenile lenticular, up to 11 x 4.7 cm, tapering toward both ends",
    "11 x 4.7 cm"
  ),
  # "lenti-cular" as printed; the trait has no such level.
  C(
    "when adult lenti-cular, 5--7 x 1.7--2.4 cm, leathery, glaucous on the undersurface, apex and base more or less acute",
    lw("leaf", "5--7 x 1.7--2.4 cm"),
    k("leaf_constitution"),
    k("leaf_glaucousness", em = "lower surface"),
    k("leaf_apex_shape", "acute", "acute"),
    k("leaf_base_shape", "acute", "acute"),
    "leaf | shape | lenticular has no level"
  ),
  male_cones(
    "Male cones cylindrical, 3--4 cm long, 9--10 mm in diameter, on short peduncles"
  ),
  P(32),
  C("2--6 mm long", "pollen cones | size | peduncle"),
  sporophylls(
    "microsporophylls spoon-shaped, 2--2.5 x 1.5--2 mm, with blunt spreading apical margin"
  ),
  C(
    "Female cones spherical, c. 7 x 6 cm",
    k("fruit_shape", "spherical", "globoid", em = cone),
    lw("fruit", "c. 7 x 6 cm", em = cone)
  ),
  C("seed-scales c. 40 x 27 mm", "cone scales | size"),
  C(
    "Seeds c. 11 x 7 mm, with a broadly rounded wing, c. 8 x 14 mm at one end",
    lw("seed", "c. 11 x 7 mm"),
    wing,
    "seed wing | size"
  )
)

orbicula <- taxon(
  "Agathis orbicula",
  "species",
  region = region,
  P(32),
  C("Tree to 40 m tall", k("plant_growth_form"), v("plant_height", "to 40 m")),
  C(
    "Bark dark brown, peeling off into irregular flakes, exposing scattered lenticels",
    k("bark_colour", "dark_brown", "brown_dark"),
    k("bark_texture", "flakes", "flaky"),
    "bark | surface | lenticels"
  ),
  inner_bark("inner bark granular, reddish brown"),
  exudate("Exudate resinous, light yellow and produced in abundance"),
  juvenile(
    "Leaves when juvenile ovate, up to 6.5 x 2.8 cm; apex bluntly acute",
    "6.5 x 2.8 cm"
  ),
  C(
    "when adult ovate to orbicular, 2.4--4 x 1.2--2.4 cm",
    k("leaf_shape"),
    lw("leaf", "2.4--4 x 1.2--2.4 cm")
  ),
  C(
    "broadly rounded to slightly angled at the apex, tapering toward the base",
    k("leaf_apex_shape", "rounded", "rounded"),
    "leaf | base | tapering has no level"
  ),
  male_cones(
    "Male cones minute, cylindrical, 0.8--1.4 cm long, 4--6 mm through"
  ),
  sporophylls(
    "microsporophylls helmet-shaped, 1.2--1.5 x 1--1.2 mm, with blunt apex"
  ),
  C(
    "Female cones ovoid, c. 7 x 4.5 cm",
    k("fruit_shape", "ovoid", "ovoid", em = cone),
    lw("fruit", "c. 7 x 4.5 cm", em = cone)
  ),
  seed_scales("seed-scales ovate, c. 20 x 33 mm"),
  C(
    "Seeds similar to that of A. lenticula",
    "seed | description | compared with A. lenticula"
  )
)

own <- bind_rows(
  araucariaceae,
  agathis,
  borneensis,
  endertii,
  kinabaluensis,
  lenticula,
  orbicula
)
flags <- distinct(own, block, rank) |>
  mutate(status = "accepted", flag = NA_character_)

# ---- section paragraphs, copy-down, output -----------------------------------
sections <- read_csv(
  file.path(raw_dir, "section_text.csv"),
  col_types = "ccic"
) |>
  transmute(
    block = taxon_name,
    population_region = if_else(
      flags$rank[match(block, flags$block)] %in% c("family", "genus"),
      NA_character_,
      region
    ),
    trait = NA_character_,
    trait_value_raw = text,
    value_type = "mode",
    source_section,
    printed_page,
    notes = flora_unmapped_note(
      "section",
      "text",
      str_to_lower(source_section)
    )
  )
stopifnot(all(sections$block %in% flags$block))

members <- own |>
  distinct(block, rank) |>
  filter(rank %notin% c("family", "genus")) |>
  mutate(
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2)
  )
with_pages <- mutate(own, pdf_page = printed_page - page_offset)
copied <- flora_copy_down(
  filter(with_pages, rank %in% c("family", "genus")),
  filter(with_pages, rank %notin% c("family", "genus")),
  members
)
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)
out <- bind_rows(own, sections, copied) |>
  transmute(
    taxon_name = block,
    taxon_rank = flags$rank[match(block, flags$block)],
    entity_type = "species",
    rank_scored_from,
    commonness_qualifier = cq,
    population_region,
    form = NA_character_,
    entity_measured,
    trait,
    trait_value_raw,
    trait_value,
    trait_value_clean,
    value_type,
    unit,
    source_section,
    pdf_page = printed_page - page_offset,
    printed_page,
    notes,
    source_id
  ) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  mutate(taxon_name = factor(taxon_name, levels = flags$block)) |>
  arrange(taxon_name, printed_page) |>
  mutate(taxon_name = as.character(taxon_name)) |>
  flora_finalise(traits)
stopifnot(all(na.omit(out$trait) %in% names(traits)))
write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
write_csv(
  flora_unmapped_summary(out),
  file.path(raw_dir, "unmapped_terms.csv"),
  na = ""
)

flags |>
  left_join(
    out |>
      filter(!is.na(trait)) |>
      count(taxon_name, name = "n_mapped_rows"),
    by = join_by(block == taxon_name)
  ) |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status,
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag
  ) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")
