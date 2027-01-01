# Pungga_1996_2: Ctenolophonaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 151-153.
#
# Input:   the clauses typed below from the text layer of Ctenolophonaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Pungga_1996_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Pungga_1996_2"
page_offset <- 144L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
genus <- taxon(
  "Ctenolophon",
  "genus",
  P(151),
  C("Trees", k("plant_growth_form")),
  C(
    "Indumentum of stellately tufted and simple hairs",
    "indumentum | description"
  ),
  C(
    "Stipules interpetiolar, boat-shaped, cadacous",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    "stipules | description"
  ),
  C(
    "Leaves simple, opposite, entire, coriaceous",
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_phyllotaxis", "opposite", "opposite"),
    k("leaf_margin", "entire", "entire"),
    k("leaf_constitution", "coriaceous", "coriaceous")
  ),
  C(
    "Inflorescences terminal panicles or lateral racemes",
    k(
      "inflorescence_type",
      "terminal panicles lateral_racemes",
      "terminal panicle raceme"
    ),
    "inflorescence | arrangement | lateral has no level"
  ),
  C(
    "Flowers bisexual, hypogynous",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    k("flower_ovary_position", "hypogynous", "superior")
  ),
  C(
    "sepals 5, thick, persistent",
    "sepals | count",
    "sepals | persistence"
  ),
  C(
    "petals 5, thick, linear, twisted in bud, caducous",
    n("flower_perianth_merism", "5"),
    petal_shape("linear"),
    "petals | description"
  ),
  C("disc extrastaminal", "disc | description"),
  C(
    "stamens 10, filaments free, short and long, inserted halfway on the inner side of the disc",
    n("flower_fertile_stamens_count", "10"),
    filament_fusion("free", "free"),
    "filaments | description"
  ),
  C(
    "ovary 2-locular, with 2 ovules in each locule",
    n("flower_structural_carpels_count", "2"),
    n("flower_ovules_per_functional_carpel_count", "2")
  ),
  C(
    "style apically 2-forked, each fork topped by a capitate stigma",
    "style | branching",
    "stigma | shape"
  ),
  C(
    "Fruit a woody capsule, splitting irregularly down one side",
    k("fruit_type", "capsule", "capsule"),
    k("fruit_constitution", "woody", "woody"),
    k("fruit_dehiscence", "splitting", "dehiscent")
  ),
  C(
    "Seeds solitary, pendulous, with soft-hairy arillode",
    n(
      "seeds_per_fruit",
      "1",
      note = "One ('solitary') seed in a fruit."
    ),
    k("dispersal_appendage", "arillode", "aril"),
    "seed | arrangement | pendulous"
  )
)
species <- taxon(
  "Ctenolophon parvifolius",
  "species",
  region = region,
  P(153),
  C(
    "Tree to 35 m tall, 40 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 35 m"),
    v("stem_diameter", "to 40 cm")
  ),
  C(
    "buttresses steep and sharp",
    k("stem_base_form", "buttresses", "buttressed")
  ),
  C(
    "Bark grey to grey-brown",
    k("bark_colour", "grey grey-brown", "grey brown")
  ),
  C(
    "finely cracked or scaly, hard and lenticellate",
    "bark | texture | cracked, scaly and lenticellate have no level"
  ),
  C(
    "Leaves thick-coriaceous",
    k("leaf_constitution", "coriaceous", "coriaceous")
  ),
  C("drying grey-brown", "leaf | colour | of dried leaves"),
  C(
    "elliptic to elliptic-ovate, 5--9 x 2--6 cm",
    k("leaf_shape", "elliptic elliptic-ovate", "elliptical ovate"),
    lw("leaf", "5--9 x 2--6 cm")
  ),
  C(
    "base rounded to broadly cuneate",
    k("leaf_base_shape", "rounded cuneate", "rounded cuneate")
  ),
  C(
    "apex broadly acute to obtusely acuminate",
    k("leaf_apex_shape", "acute obtusely_acuminate", "acute acuminate")
  ),
  C(
    "midrib slightly sunken on the upper leaf surface, raised on the lower leaf surface",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins looping and joining at the margin without forming a distinct marginal vein",
    k(
      "leaf_intramarginal_vein",
      "without_marginal_vein",
      "intramarginal_vein_absent"
    ),
    "lateral veins | description"
  ),
  C(
    "intercostal veins reticulate and slightly raised on the lower leaf surface",
    "intercostal veins | description"
  ),
  C(
    "Inflorescences dense panicles, terminal or in the axils of upper leaves",
    k(
      "inflorescence_type",
      "panicles terminal in_the_axils",
      "panicle terminal axillary"
    )
  ),
  C(
    "sepals ovate, whitish hairy",
    "sepals | shape",
    "sepals | indumentum"
  ),
  C(
    "petals linear-oblong, 5--9 mm long",
    petal_shape("linear oblong"),
    v("flower_petal_length", "5--9 mm")
  ),
  C("filaments 3.5--6 mm long", v("flower_filament_length", "3.5--6 mm")),
  C("ovary ovoid, hairy", "ovary | shape", "ovary | indumentum"),
  C("style 5.5--6.5 mm long", v("flower_style_length", "5.5--6.5 mm")),
  C(
    "Fruits ellipsoid, 15--25 x 5--10 mm, hairy",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    lw("fruit", "15--25 x 5--10 mm"),
    k("fruit_surface_hairs", "hairy", "hairy")
  ),
  C(
    "apex whitish hairy, sharply acute",
    "fruit | shape | tip"
  ),
  C(
    "with persistent clavate swollen stalk and sepals",
    "fruit | description | stalk and sepals"
  ),
  C(
    "Seeds ellipsoid, to 1.8 cm long, brown, shiny",
    k("seed_shape", "ellipsoid", "ellipsoid"),
    v("seed_length", "to 1.8 cm"),
    k("seed_colour", "brown", "red_brown"),
    k("seed_surface_reflectivity", "shiny", "shiny")
  ),
  C(
    "surrounded by crest-like arillode",
    k("dispersal_appendage", "arillode", "aril"),
    "arillode | shape"
  )
)

own <- bind_rows(genus, species)
# The family paragraph only compares the family with its relatives: nothing is
# scored from it. Its text is in raw/section_text.csv.
flags <- tribble(
  ~block                    , ~rank     , ~flag                                                                                 ,
  "Ctenolophonaceae"        , "family"  , "Monogeneric family: no family description, only a comparison with related families." ,
  "Ctenolophon"             , "genus"   , NA                                                                                    ,
  "Ctenolophon parvifolius" , "species" , NA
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
