# Perumal_1996: Daphniphyllaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 155-158.
#
# Input:   the clauses typed below from the text layer of Daphniphyllaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Perumal_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Perumal_1996"
page_offset <- 148L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
male <- "male flower"
female <- "female flower"
# Petals are absent: the lobes of the calyx are counted.
lobes <- function(x, em = NA) {
  n(
    "flower_perianth_merism",
    x,
    em = em,
    note = "Calyx lobes counted: the flower has no petals."
  )
}
veins <- function(raw) C(raw, "lateral veins | description")
netveins <- function(raw) C(raw, "intercostal veins | description")

genus <- taxon(
  "Daphniphyllum",
  "genus",
  P(155),
  C(
    "Dioecious trees or shrubs",
    k("sex_type", "dioecious", "dioecious"),
    k("plant_growth_form", "trees shrubs", "tree shrub")
  ),
  C(
    "Leaves spirally arranged, simple, entire, pinnately veined",
    k("leaf_arrangement", "spirally", "spiral"),
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_margin", "entire", "entire"),
    "leaf | venation"
  ),
  C(
    "without stipules",
    k("leaf_stipule_presence", "without_stipules", "stipule_absent")
  ),
  C(
    "Inflorescences axillary racemes",
    k("inflorescence_type", "axillary racemes", "axillary raceme")
  ),
  C("bracts basal, caducous", "bracts | description"),
  C(
    "Flowers unisexual",
    k("flower_structural_sex_type", "unisexual", "unisexual")
  ),
  C(
    "calyx 2--6-lobed, lobes imbricate in bud, basally united",
    lobes("2--6"),
    k("flower_sepal_fusion", "united", "connate"),
    "calyx lobes | arrangement"
  ),
  C("petals absent", "petals | presence | absent"),
  C(
    "males with 5--12 stamens, radially arranged",
    n("flower_fertile_stamens_count", "5--12", em = male),
    "stamens | arrangement"
  ),
  C(
    "anthers introrse or extrorse, dehiscing through longitudinal slits",
    k(
      "flower_anther_orientation",
      "introrse extrorse",
      "introrse extrorse",
      em = male
    ),
    k(
      "flower_anther_dehiscence",
      "longitudinal_slits",
      "longitudinal_slit",
      em = male
    )
  ),
  C(
    "female: ovary superior, incompletely 2(--3--4) locular",
    k("flower_ovary_position", "superior", "superior", em = female),
    n(
      "flower_structural_carpels_count",
      "2(--4)",
      em = female,
      note = "Each of the incomplete chambers of the ovary counted as a carpel (Perumal_1996 question 1)."
    )
  ),
  C(
    "styles short, united basally, stigmas thick, recurved",
    "style | description",
    "stigma | description"
  ),
  C(
    "ovules 2 per locule, subapical, pendulous, anatropous",
    n("flower_ovules_per_functional_carpel_count", "2", em = female),
    k("flower_gynoecium_placentation", "subapical", "apical", em = female),
    "ovules | description"
  ),
  C("staminodes sometimes present", "staminodes | presence"),
  C("Fruit a drupe", k("fruit_type", "drupe", "drupe")),
  C("Seed 1", n("seeds_per_fruit", "1")),
  C(
    "endosperm thick, oily; embryo tiny, apical",
    "seed | description | endosperm and embryo"
  )
)

# Described only in the key to species. The lead is about this species alone
# and the only place that gives its habit (question 2).
laurinum <- taxon(
  "Daphniphyllum laurinum",
  "species",
  region = region,
  P(156),
  S("Key to Daphniphyllum species (lead)"),
  C(
    "Shrub or treelet to 3 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 3 m")
  ),
  C("restricted to lowland forest", "plant | description | habitat"),
  C(
    "Leaves usually chartaceous, margin slightly undulating",
    k("leaf_constitution", "chartaceous", "chartaceous", q = "usually"),
    k("leaf_margin_posture", "undulating", "undulate")
  ),
  C("Calyx in female flower persistent", "calyx | persistence"),
  C(
    "Anthers crescent-shaped, introrse, filaments short",
    k("flower_anther_orientation", "introrse", "introrse", em = male),
    "anthers | shape",
    "filaments | size"
  ),
  C("Fruit with minute styles", "style | persistence | in fruit"),
  S("Key to Daphniphyllum species (annotation)"),
  C(
    "Leaves alternate or often spirally clustered towards the ends of twigs",
    k("leaf_phyllotaxis", "alternate", "alternate"),
    k(
      "leaf_arrangement",
      "spirally clustered",
      "spiral clustered",
      q = "often"
    )
  ),
  C("blades 11--28 x 3.5--12 cm", lw("leaf", "11--28 x 3.5--12 cm")),
  netveins("intercostal veins faintly scalariform"),
  C(
    "males with the calyx 3--4-lobed, pistillodes rarely present",
    lobes("3--4", em = male),
    "pistillodes | presence"
  ),
  C(
    "females with a bell-shaped, 4-lobed calyx",
    lobes("4", em = female),
    "calyx | shape"
  ),
  C(
    "style very short, spreading, staminodes rarely present",
    "style | description",
    "staminodes | presence"
  ),
  C("Fruits 7--12 x 5--7 mm", lw("fruit", "7--12 x 5--7 mm")),
  C(
    "surface finely warty",
    k("fruit_surface_texture", "warty", "bumpy")
  )
)

glaucescens <- taxon(
  "Daphniphyllum glaucescens",
  "species",
  region = region,
  P(156),
  C(
    "Tree to 15 m tall, 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 15 m"),
    v("stem_diameter", "to 30 cm")
  ),
  C(
    "Twigs terete, brown, marked with many triangular leaf scars",
    k("stem_shape", "terete", "terete", em = "twigs"),
    "twigs | description"
  ),
  C(
    "Leaves occasionally clustered towards the ends of twigs",
    k("leaf_arrangement", "clustered", "clustered", q = "occasionally")
  ),
  C(
    "blades usually coriaceous, rarely chartaceous",
    k("leaf_constitution", "coriaceous", "coriaceous", q = "usually"),
    k("leaf_constitution", "chartaceous", "chartaceous", q = "rarely")
  ),
  C(
    "dark green above",
    k("leaf_surface_colour", "dark green", "dark_green", em = "upper surface")
  ),
  C(
    "greyish brown, glaucous and papillose below",
    k("leaf_glaucousness", "glaucous", "glaucous", em = "lower surface"),
    "leaf | colour | lower surface, probably of dried leaves",
    "leaf | surface | papillose"
  ),
  C(
    "narrowly elliptic, elliptic, elliptic-oblong, or rarely lanceolate, 8--16 x 3--5 cm",
    k(
      "leaf_shape",
      "narrowly_elliptic elliptic elliptic-oblong",
      "narrowly_elliptical elliptical oblong",
      q = "usually"
    ),
    k("leaf_shape", "lanceolate", "lanceolate", q = "rarely"),
    lw("leaf", "8--16 x 3--5 cm")
  ),
  C(
    "base acute, cuneate or rounded, margin recurved",
    k("leaf_base_shape", "acute cuneate rounded", "acute cuneate rounded"),
    k("leaf_margin_posture", "recurved", "revolute")
  ),
  C(
    "midrib prominent below, somewhat impressed above",
    "midrib | surface | relief"
  ),
  veins("lateral veins 7--12 pairs"),
  netveins("intercostal veins reticulate"),
  C(
    "petioles narrowly triangular in cross-section, 1--4.5 cm long, c. 0.7 mm thick",
    v("petiole_length", "1--4.5 cm"),
    "petiole | shape",
    "petiole | size | thickness of a triangular petiole"
  ),
  C(
    "males slender racemes, 3--8 cm long",
    k("inflorescence_type", "racemes", "raceme", em = "male inflorescence"),
    v("inflorescence_length", "3--8 cm", em = "male inflorescence")
  ),
  C(
    "females racemose, 3--6 cm long",
    k("inflorescence_type", "racemose", "raceme", em = "female inflorescence"),
    v("inflorescence_length", "3--6 cm", em = "female inflorescence")
  ),
  C(
    "pedicels terete, 6--16 mm long, c. 0.2 mm thick",
    v("pedicel_length", "6--16 mm", em = female),
    "pedicel | shape",
    "pedicel | size | thickness"
  ),
  C(
    "males purple, calyx bell-shaped, 4--5-lobed",
    k("flower_colour", "purple", "blue_purple", em = male),
    lobes("4--5", em = male),
    "calyx | shape"
  ),
  C(
    "filaments 0.2--0.6 mm long",
    v("flower_filament_length", "0.2--0.6 mm", em = male)
  ),
  C(
    "anthers usually oblong or ellipsoid, 0.6--1.5 x 0.2--0.5 mm, extrorse",
    v("flower_anther_length", "0.6--1.5 mm", em = male),
    k("flower_anther_orientation", "extrorse", "extrorse", em = male),
    "anthers | shape",
    "anthers | size | width"
  ),
  C("calyx not persistent", "calyx | persistence"),
  C(
    "styles spread out upwards or coiled, as long as the ovary",
    "style | description"
  ),
  C("staminodes present", "staminodes | presence"),
  C(
    "Fruits ellipsoid, obovoid or ovoid, 6--14 x 5--10 mm",
    k("fruit_shape", "ellipsoid obovoid ovoid", "ellipsoid obovoid ovoid"),
    lw("fruit", "6--14 x 5--10 mm")
  ),
  C(
    "ripening blackish purple",
    k("fruit_colour", "blackish purple", "black purple")
  ),
  C(
    "surface uneven with a few tiny knobs",
    k("fruit_surface_texture", "knobs", "bumpy")
  ),
  C(
    "persistent styles prominent and recurved",
    "style | persistence | in fruit"
  ),
  P(158),
  S("Ecology"),
  C(
    "Flowering from February to July",
    k(
      "flowering_time",
      "nyyyyyynnnnn",
      "nyyyyyynnnnn",
      note = "Months as printed."
    )
  )
)

own <- bind_rows(genus, laurinum, glaucescens)
in_key <- "Annotated only in the key to subspecies (p. 158); the full description is that of the species. Annotation kept unmapped, no trait scored."
flags <- tribble(
  ~block                                        , ~rank        , ~status                    , ~flag                                                                                                                                              ,
  "Daphniphyllaceae"                            , "family"     , "accepted"                 , "Monogeneric family: no family description."                                                                                                       ,
  "Daphniphyllum"                               , "genus"      , "accepted"                 , NA                                                                                                                                                 ,
  "Daphniphyllum laurinum"                      , "species"    , "described in key"         , "Described only in the key to Daphniphyllum species (p. 156); its key lead, the only text with its habit, and the text after the name are scored." ,
  "Daphniphyllum glaucescens"                   , "species"    , "accepted"                 , NA                                                                                                                                                 ,
  "Daphniphyllum glaucescens subsp. dichotomum" , "subspecies" , "infraspecific annotation" , in_key                                                                                                                                             ,
  "Daphniphyllum glaucescens subsp. borneense"  , "subspecies" , "infraspecific annotation" , in_key
)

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
