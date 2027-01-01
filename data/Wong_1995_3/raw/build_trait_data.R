# Wong_1995_3: Trigoniaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 467-469.
#
# Input:   the clauses typed below from the text layer of Trigoniaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Wong_1995_3/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Wong_1995_3"
page_offset <- 460L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
inner_bark <- function(raw) C(raw, "inner bark | colour", "bark | sap")
calyx <- function(raw) C(raw, "calyx | description")
posterior <- "posterior petal"
lateral <- "lateral petals"
anterior <- "anterior petals"
# Every month of the year, from a cited work (Steenis_1949).
every_month <- function(trait) {
  function(raw) {
    flora_row(
      trait,
      "every month",
      strrep("y", 12),
      notes = "Months of collected specimens, not limited to Borneo.",
      raw = raw
    )
  }
}

family <- taxon(
  "Trigoniaceae",
  "family",
  P(467),
  C("Trees or shrubs", k("plant_growth_form")),
  C("Leaves simple, entire", k("leaf_compoundness"), k("leaf_margin")),
  C(
    "stipules small, caducous",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    "stipules | size",
    "stipules | persistence"
  ),
  C(
    "Inflorescences racemose or paniculate, axillary and terminal",
    k("inflorescence_type")
  ),
  C(
    "Flowers bisexual, bilaterally symmetrical",
    k("flower_structural_sex_type"),
    k("flower_perianth_symmetry")
  ),
  C(
    "sepals 5, free or joined at the base, imbricate, unequal",
    n("flower_perianth_merism", "5"),
    k("flower_sepal_fusion", "free joined", "free connate"),
    "sepals | description"
  ),
  C(
    "petals 3--5, free, imbricate, unequal",
    petal_fusion("free", "free"),
    "petals | count",
    "petals | description"
  ),
  C("stamens 3--12", n("flower_fertile_stamens_count", "3--12")),
  C(
    "grouped to one side opposite the anterior petals",
    "stamens | arrangement"
  ),
  C("filaments fused at the base", filament_fusion("fused", "connate")),
  C(
    "anthers 2-celled and dehiscing lengthwise",
    k("flower_anther_dehiscence", "lengthwise", "longitudinal_slit"),
    "anthers | description"
  ),
  C(
    "ovary superior, 3-locular, woolly",
    k("flower_ovary_position", "superior", "superior"),
    n("flower_structural_carpels_count", "3"),
    "ovary | indumentum"
  ),
  C("style simple", "style | shape"),
  C(
    "ovules 1--several per locule, placentation axile",
    k("flower_gynoecium_placentation", "axile", "axile"),
    "ovules | count"
  ),
  C(
    "Fruit a 3-lobed structure splitting into 3 flat, winged fruit portions (samaras)",
    k("fruit_type", "samaras", "samara"),
    k("dispersal_appendage", "winged", "wings", note = "Wings of the fruit."),
    "fruit | shape | 3-lobed, splitting into 3"
  ),
  C(
    "Seeds compressed, hairy, endosperm none",
    k("seed_surface_hairs", "hairy", "hairs"),
    "seed | shape | compressed has no level",
    "seed | description | endosperm"
  )
)

trigoniastrum <- taxon(
  "Trigoniastrum",
  "genus",
  P(467),
  C("Trees", k("plant_growth_form")),
  C(
    "Leaves alternate and distichous on branches",
    k("leaf_phyllotaxis"),
    k("leaf_arrangement")
  ),
  C("Flowers with 5 petals", n("flower_perianth_merism", "5")),
  C(
    "the posterior one largest and saccate and with a concave gland at the mouth of the sac",
    petal_shape("saccate", em = posterior),
    "petals | description | gland"
  ),
  C(
    "the lateral ones spathulate and spreading",
    petal_shape("spathulate", em = lateral),
    "petals | arrangement | posture"
  ),
  C(
    "the anterior two closer together and obliquely held",
    "petals | arrangement | posture"
  ),
  C("stamens 6", n("flower_fertile_stamens_count", "6")),
  C(
    "ovules solitary in each locule",
    n(
      "flower_ovules_per_functional_carpel_count",
      "1",
      note = "Ovules solitary in each locule."
    )
  )
)

hypoleucum <- taxon(
  "Trigoniastrum hypoleucum",
  "species",
  region = region,
  P(469),
  C(
    "Small to medium-sized tree, to 30 m tall and 50 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 30 m"),
    v("stem_diameter", "to 50 cm")
  ),
  C(
    "sometimes with buttresses up to 1 m high",
    k("stem_base_form"),
    "buttresses | size"
  ),
  C(
    "Bark pale greenish grey to brown, smooth to lenticellate",
    k("bark_colour"),
    k("bark_texture"),
    "bark | surface | lenticellate"
  ),
  inner_bark(
    "inner bark pale greenish yellow to yellowish brown, exuding a yellowish sticky sap which turns reddish on exposure"
  ),
  C("Sapwood yellowish ochre, hard", "sapwood | colour"),
  C(
    "Leaves elliptic, 5--20 x 1.5--8 cm, chartaceous to thickly coriaceous",
    k("leaf_shape"),
    lw("leaf", "5--20 x 1.5--8 cm"),
    k("leaf_constitution")
  ),
  C("glaucous beneath", k("leaf_glaucousness", em = "lower surface")),
  C(
    "glabrous or yellow-hairy on the veins below and midrib on upper surface",
    "leaf | indumentum | glabrous or hairy on the veins"
  ),
  C("base cuneate to rounded", k("leaf_base_shape")),
  C(
    "apex acute to cuspidate",
    k("leaf_apex_shape"),
    "leaf | apex | cuspidate has no level"
  ),
  C(
    "midrib sunken to flat on upper side, prominent on lower surface, drying pale brown to dark purplish",
    "midrib | surface | relief",
    "midrib | colour | when dry"
  ),
  C(
    "lateral veins 5--8 pairs, distinct, looping coarsely towards the margin",
    "lateral veins | description"
  ),
  C(
    "intercostal veins reticulate, prominent on the lower leaf-surface and sometimes the upper surface",
    "intercostal veins | description"
  ),
  C("stalks 5--9 mm long", v("petiole_length", "5--9 mm")),
  C(
    "Inflorescences 7--15 cm long, paniculate",
    v("inflorescence_length", "7--15 cm"),
    k("inflorescence_type")
  ),
  C(
    "the axes scantily to densely yellow short-hairy all over",
    "inflorescence | indumentum"
  ),
  C("Flowers fragrant", k("flower_scent_production")),
  C(
    "sepals ovate-acute, c. 2.5 x 1.5 mm",
    lw("flower_sepal", "c. 2.5 x 1.5 mm"),
    "sepals | shape"
  ),
  C(
    "pale green, yellow short-hairy",
    "sepals | colour",
    "sepals | indumentum"
  ),
  C(
    "posterior petal white with a yellowish basal sac-like part c. 2 mm across and a reflexed distal part c. 2.5 mm long and 2 mm wide",
    k("flower_colour", em = posterior),
    "petals | size | parts of the posterior petal"
  ),
  C(
    "the concave gland at the mouth of the sac to 0.8 mm across",
    "petals | description | gland"
  ),
  C(
    "lateral petals spathulate, 3.5--4 x 1.5 mm, creamy yellow",
    petal_shape("spathulate", em = lateral),
    lw("flower_petal", "3.5--4 x 1.5 mm", em = lateral),
    k("flower_colour", em = lateral)
  ),
  C(
    "anterior petals oblong, oblique, 4--5 mm long, white",
    petal_shape("oblong", em = anterior),
    v("flower_petal_length", "4--5 mm", em = anterior),
    k("flower_colour", em = anterior),
    "petals | shape | oblique"
  ),
  C("staminal tube c. 1 mm long", "stamens | size | staminal tube"),
  C("anthers c. 0.5 mm long", v("flower_anther_length", "c. 0.5 mm")),
  C(
    "ovary pale yellow woolly, to 0.5 mm across",
    v("flower_ovary_width", "to 0.5 mm"),
    "ovary | indumentum"
  ),
  C(
    "style c. 1.5 mm long and subglabrous",
    v("flower_style_length", "c. 1.5 mm"),
    "style | indumentum"
  ),
  C(
    "Fruit a 3-lobed structure",
    "fruit | shape | 3-lobed"
  ),
  C(
    "each lobe a samara, ovate, flattened and wing-like",
    k("fruit_type", "samara", "samara"),
    "fruit | shape | samara"
  ),
  C(
    "the inner basal portion straight and fused with the other 2 lobes",
    "fruit | shape | samara"
  ),
  C(
    "the whole lobe to 6 cm long and 2.5 cm wide",
    v("fruit_length", "to 6 cm", em = "samara"),
    v("fruit_width", "to 2.5 cm", em = "samara")
  ),
  C(
    "yellowish green ripening pale brown",
    k(
      "fruit_colour",
      "pale brown",
      "brown",
      em = "samara",
      note = "Ripe colour."
    ),
    "fruit | colour | unripe"
  ),
  S("Ecology"),
  C(
    "flowering and fruiting specimens collected in every month of the year",
    every_month("flowering_time"),
    every_month("fruiting_time"),
    src = "Steenis_1949"
  ),
  C(
    "The winged fruits are wind-dispersed",
    k("dispersal_appendage", "winged", "wings", note = "Wings of the fruit."),
    k("dispersal_syndrome", "wind-dispersed", "anemochory"),
    k("dispersers", "wind", "wind")
  )
)

own <- bind_rows(family, trigoniastrum, hypoleucum) |>
  # A cited observation with no place stated has no region.
  mutate(
    population_region = if_else(
      source_id %in% "Steenis_1949",
      NA_character_,
      population_region
    )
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
  flora_copy_genus_facts(members$block) |>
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
