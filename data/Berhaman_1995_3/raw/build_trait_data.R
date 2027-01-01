# Berhaman_1995_3: Clethraceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 181-185.
#
# Input:   the clauses typed below from the text layer of Clethraceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Berhaman_1995_3/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Berhaman_1995_3"
page_offset <- 174L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
calyx <- function(raw) C(raw, "calyx | description")
side_veins <- function(raw) {
  C(raw, "lateral veins | count", "lateral veins | venation")
}
on_veins <- "Hairs stated on the midrib and veins only."
tomentose <- function(raw) {
  C(raw, k("leaf_hairs_adult_leaves", "hairs", "hairy", em = "lower surface"))
}
shiny_above <- function(raw) {
  C(raw, k("leaf_surface_reflectivity", "shiny", "shiny", em = "upper surface"))
}
scented_white <- C(
  "Flowers white, scented",
  k("flower_colour"),
  k("flower_scent_production", "scented", "scent_produced")
)
lobe_length <- function(x, note = NA) {
  v("flower_sepal_length", x, em = "calyx lobe", note = note)
}

clethra <- taxon(
  "Clethra",
  "genus",
  P(181),
  C("Trees or shrubs", k("plant_growth_form")),
  C("Leaves simple, spiral", k("leaf_compoundness"), k("leaf_arrangement")),
  C("crowded towards the end of the shoots", k("leaf_arrangement")),
  C(
    "margin serrate with glandular teeth, more rarely entire",
    k("leaf_margin", "serrate", "toothed_serrate", q = "usually"),
    k("leaf_margin", "entire", "entire", q = "more rarely"),
    "leaf | glands | on the margin"
  ),
  C(
    "lateral veins and midrib sunken on upper side, prominent on the lower side",
    "leaf | venation"
  ),
  C(
    "stipules none",
    k("leaf_stipule_presence", "stipules_none", "stipule_absent")
  ),
  # "Solitary" is the number of racemes, not solitary flowers.
  C(
    "Inflorescence a solitary terminal raceme, or (usually) a terminal raceme and several lower approximate racemes, from the axils of reduced or caducous leaves",
    k("inflorescence_type", "terminal raceme", "terminal raceme"),
    "inflorescence | count | racemes together"
  ),
  C(
    "bracts mostly caducous during anthesis, rarely subpersistent",
    "bracts | persistence"
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C(
    "calyx-lobes 5(--6), persistent, alternate with the petals",
    "calyx | count | lobes",
    "calyx | persistence"
  ),
  C(
    "petals 5(--6), generally free",
    n("flower_perianth_merism", "5(--6)"),
    k("flower_petal_fusion", "free", "free", q = "generally")
  ),
  C(
    "stamens 10(--12) in 2 whorls of 5(--6)",
    n("flower_fertile_stamens_count", "10(--12)"),
    n("flower_androecium_structural_whorls_count", "2"),
    n("flower_androecium_structural_merism", "5(--6)")
  ),
  # Split after "adnate": flora_copy_down() takes "adnate to the corolla" for
  # a choice of two terms.
  C("filaments adnate", filament_fusion("adnate", "adnate")),
  C("to the corolla at base", "filaments | fusion | to the corolla base"),
  C(
    "anthers dorsifixed, opening by apical valves",
    k("flower_anther_attachment"),
    "anthers | description | opening by apical valves (question 1)"
  ),
  C(
    "ovary superior, 3-celled, with axile placentation",
    k("flower_ovary_position", "superior", "superior"),
    n("flower_structural_carpels_count", "3"),
    k("flower_gynoecium_placentation")
  ),
  C("ovules many, small, anatropous", "ovules | count"),
  C(
    "style simple, projecting out of the flower, sometimes divided into three apical lobes, each lobe stigmatic at the top",
    "style | description"
  ),
  C(
    "Fruit a capsule, 3-loculed, enclosed by the persistent calyx",
    k("fruit_type"),
    "fruit | count | locules",
    "calyx | persistence"
  ),
  C("Seeds many, small", "seed | count"),
  C(
    "endosperm fleshy; embryo cylindrical",
    "seed | description | endosperm and embryo"
  )
)

clementis <- taxon(
  "Clethra canescens var. clementis",
  "variety",
  region = region,
  P(183),
  C("Small tree to 10 m", k("plant_growth_form"), v("plant_height", "to 10 m")),
  C(
    "Bark smooth, pale brown",
    k("bark_texture"),
    k("bark_colour", "pale_brown", "brown_light")
  ),
  C("inner bark pale yellow", "inner bark | colour"),
  C("Sapwood yellowish", "sapwood | colour"),
  C("Leaves chartaceous to thinly coriaceous", k("leaf_constitution")),
  shiny_above("upper surface smooth and shiny"),
  C(
    "lower surface with stellate hairs only on the midrib and veins, glabrous on the intervenium",
    k(
      "leaf_hairs_adult_leaves",
      "hairs",
      "hairy",
      em = "lower surface",
      note = on_veins
    )
  ),
  C(
    "oblong to elliptic-obovate, 3--13(--15) x 1--3(--5.5) cm",
    k("leaf_shape"),
    lw("leaf", "3--13(--15) x 1--3(--5.5) cm")
  ),
  C(
    "base cuneate, apex acute to acuminate pointed",
    k("leaf_base_shape", "cuneate", "cuneate"),
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  side_veins("lateral veins 10--14 pairs, looping towards the margin"),
  C(
    "midrib sunken on upper side, glabrous to sparsely covered with stellate hairs and rusty tomentum on lower side",
    "midrib | indumentum"
  ),
  C(
    "stalk 1--1.5(--2.2) cm long, glabrous to sparsely stellate-hairy",
    v("petiole_length", "1--1.5(--2.2) cm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescence axis slender, 1--2 mm thick, covered with a fine rusty tomentum of both smaller and larger stellate or fascicled hairs, flowers densely arranged along the rachis",
    "inflorescence axis | size | thickness",
    "inflorescence axis | indumentum",
    "flowers | arrangement"
  ),
  C(
    "bracts subulate, hairy, c. 5 mm long",
    v("flower_bract_length", "c. 5 mm"),
    "bracts | shape"
  ),
  scented_white,
  C(
    "calyx-lobes 1.5--2 mm, covered with stellate and fascicled hairs",
    lobe_length("1.5--2 mm"),
    "calyx | indumentum"
  ),
  C(
    "petals white, spathulate, glabrous, fimbriate, 4--5 mm long",
    k("flower_colour", em = "petal"),
    petal_shape("spathulate"),
    v("flower_petal_length", "4--5 mm"),
    "petals | margin"
  ),
  C(
    "filaments glabrous, 3--3.5 mm long",
    v("flower_filament_length", "3--3.5 mm"),
    "filaments | indumentum"
  ),
  C(
    "anthers obovate, 0.5--0.8 mm long",
    v("flower_anther_length", "0.5--0.8 mm"),
    "anthers | shape"
  ),
  C("ovary densely covered with straight hairs", "ovary | indumentum"),
  C(
    "style glabrous, 2.5--3.7 mm long",
    v("flower_style_length", "2.5--3.7 mm"),
    "style | indumentum"
  ),
  C(
    "Fruit subglobose, 2--3 mm diameter",
    k("fruit_shape"),
    v("fruit_width", "2--3 mm")
  ),
  C(
    "Seed irregularly ovoid-angular, 0.6--1 mm across",
    k("seed_shape", "ovoid", "ovoid"),
    v("seed_width", "0.6--1 mm")
  )
)

longispicata <- taxon(
  "Clethra longispicata",
  "species",
  region = region,
  P(184),
  C(
    "Small tree to 10 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 10 m")
  ),
  # "shallowy" as printed.
  C(
    "Bark brown, shallowy fissured",
    k("bark_colour"),
    k("bark_texture", "fissured", "furrowed")
  ),
  C("inner bark yellow", "inner bark | colour"),
  C("Sapwood white", "sapwood | colour"),
  C("Leaves chartaceous", k("leaf_constitution")),
  shiny_above("upper surface smooth and shiny"),
  tomentose(
    "lower surface with stellate hairs on the midrib and veins, and a fine pale tomentum covering the entire surface of the intervenium"
  ),
  C(
    "oblong-lanceolate to elliptic-oblong, 7--13.5(--15.5) x 2--4.5(--6) cm",
    k("leaf_shape"),
    lw("leaf", "7--13.5(--15.5) x 2--4.5(--6) cm")
  ),
  C(
    "base cuneate, rarely almost rounded, apex shortly acuminate",
    k("leaf_base_shape", "cuneate", "cuneate"),
    k("leaf_apex_shape", "acuminate", "acuminate"),
    "leaf | base | almost rounded (rarely)"
  ),
  C(
    "midrib sunken on upper side, covered with stellate hairs on lower side",
    "midrib | indumentum"
  ),
  side_veins("lateral veins 12--14 pairs, looping towards the margin"),
  C(
    "stalk 1.5--3 cm long, sparsely to densely covered with long simple and stellate hairs",
    v("petiole_length", "1.5--3 cm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescence axis slender, 1--1.5 mm thick, laxly many-flowered, axis covered by a mixture of large and tiny stellate hairs",
    "inflorescence axis | size | thickness",
    "inflorescence axis | indumentum",
    "flowers | arrangement"
  ),
  C(
    "bract subulate, caducous, 4--6 mm long",
    v("flower_bract_length", "4--6 mm"),
    "bracts | shape",
    "bracts | persistence"
  ),
  scented_white,
  C(
    "calyx-lobes narrowly ovate-subdeltoid, 2--3 mm long",
    lobe_length("2--3 mm"),
    "calyx | shape | lobes"
  ),
  C(
    "petals white, broadly spathulate, glabrous, 2--3.5 x 1--1.5 mm",
    k("flower_colour", em = "petal"),
    petal_shape("spathulate"),
    lw("flower_petal", "2--3.5 x 1--1.5 mm")
  ),
  C(
    "filaments white, glabrous, 1--1.5 mm long",
    v("flower_filament_length", "1--1.5 mm"),
    "filaments | colour",
    "filaments | indumentum"
  ),
  C(
    "anthers obcordate, c. 0.5 mm long",
    v("flower_anther_length", "c. 0.5 mm"),
    "anthers | shape"
  ),
  C("ovary appressed hairy", "ovary | indumentum"),
  C(
    "style glabrous, 1.5--1.7 mm long",
    v("flower_style_length", "1.5--1.7 mm"),
    "style | indumentum"
  ),
  C(
    "Fruit subglobose, 2--2.5 mm diameter",
    k("fruit_shape"),
    v("fruit_width", "2--2.5 mm")
  ),
  C(
    "Seed subglobose, c. 0.7 mm across",
    k("seed_shape"),
    v("seed_width", "c. 0.7 mm")
  )
)

pachyphylla <- taxon(
  "Clethra pachyphylla",
  "species",
  region = region,
  P(184),
  C("Small tree to 10 m", k("plant_growth_form"), v("plant_height", "to 10 m")),
  C(
    "Bark shallowly fissured, pale grey",
    k("bark_texture", "fissured", "furrowed"),
    k("bark_colour")
  ),
  C("inner bark yellowish", "inner bark | colour"),
  C("Sapwood yellowish", "sapwood | colour"),
  C("Leaves coriaceous", k("leaf_constitution")),
  shiny_above("upper surface smooth and shiny"),
  tomentose(
    "lower surface with stellate hairs on the midrib and veins, and a fine pale tomentum covering the entire surface of the intervenium"
  ),
  C(
    "oblong or obovate-oblong, 4--12(--19) x (2--) 3--5 cm",
    k("leaf_shape"),
    lw("leaf", "4--12(--19) x (2--) 3--5 cm")
  ),
  C(
    "base cuneate, apex acute",
    k("leaf_base_shape", "cuneate", "cuneate"),
    k("leaf_apex_shape", "acute", "acute")
  ),
  C(
    "midrib sunken on upper side, densely covered with stellate and fascicled hairs on lower side",
    "midrib | indumentum"
  ),
  side_veins(
    "lateral veins 9--12(--14) pairs, looping towards the margin, covered with fascicled hairs"
  ),
  C(
    "stalk 1.5--2.5 cm long, densely covered with long simple- and stellate-hairs",
    v("petiole_length", "1.5--2.5 cm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescence axis robust, 1.5--2 mm thick, densely flowered, covered by a mixture of tufts of long hairs and tiny stellate hairs",
    "inflorescence axis | size | thickness",
    "inflorescence axis | indumentum",
    "flowers | arrangement"
  ),
  C(
    "bracts subulate, caducous, 4--5(--8)mm long",
    v("flower_bract_length", "4--5(--8)mm"),
    "bracts | shape",
    "bracts | persistence"
  ),
  scented_white,
  C(
    "calyx oblong-obovate, 3--4(--5) mm long",
    lobe_length(
      "3--4(--5) mm",
      "Printed for the calyx; read as the lobes (question 2)."
    ),
    "calyx | shape"
  ),
  C(
    "petals white to cream, glabrous, spathulate to oblong, 3.5--5 mm long",
    k("flower_colour", em = "petal"),
    petal_shape("spathulate oblong"),
    v("flower_petal_length", "3.5--5 mm")
  ),
  C(
    "filaments glabrous, 2--2.5 mm long",
    v("flower_filament_length", "2--2.5 mm"),
    "filaments | indumentum"
  ),
  C(
    "anthers subobovate, 0.8--1 mm long",
    v("flower_anther_length", "0.8--1 mm"),
    "anthers | shape"
  ),
  C("ovary densely covered with short straight hairs", "ovary | indumentum"),
  C(
    "style glabrous, 2.5--3 mm long",
    v("flower_style_length", "2.5--3 mm"),
    "style | indumentum"
  ),
  C(
    "Fruit depressed-globose, 2.5--3 mm diameter",
    v("fruit_width", "2.5--3 mm"),
    "fruit | shape | depressed-globose has no level"
  ),
  C(
    "Seed subtrigonous, 1--1.2 mm across",
    v("seed_width", "1--1.2 mm"),
    "seed | shape | subtrigonous has no level"
  )
)

own <- bind_rows(clethra, clementis, longispicata, pachyphylla)
flags <- tribble(
  ~block                                                                     ,
  ~rank                                                                      ,
  ~flag                                                                      ,
  "Clethraceae"                                                              ,
  "family"                                                                   ,
  "Monogeneric family: no family description"                                ,
  "Clethra"                                                                  ,
  "genus"                                                                    ,
  NA                                                                         ,
  "Clethra canescens"                                                        ,
  "species"                                                                  ,
  "Single variety in the region carries the description; species not scored" ,
  "Clethra canescens var. clementis"                                         ,
  "variety"                                                                  ,
  NA                                                                         ,
  "Clethra longispicata"                                                     ,
  "species"                                                                  ,
  NA                                                                         ,
  "Clethra pachyphylla"                                                      ,
  "species"                                                                  ,
  NA
) |>
  mutate(status = "accepted")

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
