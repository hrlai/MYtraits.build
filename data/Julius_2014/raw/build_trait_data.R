# Julius_2014: Buxaceae, Tree Flora of Sabah and Sarawak vol. 8,
# pp. 201--205.
#
# Input:   the clauses typed below from the text layer of Buxaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Julius_2014/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Julius_2014"
page_offset <- 189L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------

male <- "male flower"
female <- "female flower"
stamens <- "flower_fertile_stamens_count"
tepals <- "flower_perianth_parts_count"
ovules <- "flower_ovules_per_functional_carpel_count"
carpels <- "flower_structural_carpels_count"
per_inflorescence <- "flowers_per_inflorescence"
opposite <- k("leaf_phyllotaxis", "opposite", "opposite")
decussate <- k("leaf_arrangement", "decussate", "decussate")
capsule <- k("fruit_type", "capsule", "capsule")
venation <- "leaf | venation"
position <- "inflorescence | description | position of male and female flowers"
filaments <- "filaments | description"
pistillode <- "pistillode | description"
styles <- "styles | description"
stigma <- "stigma | description"
tepal_shape <- "tepals | shape and posture"
twigs_young <- "twigs | shape and hairs | young twigs"

family <- taxon(
  "Buxaceae",
  "family",
  P(201),
  C(
    "Monoecious (or dioecious in Styloceras Kunth. ex A.Juss.)",
    k("sex_type", "Monoecious dioecious", "monoecious dioecious")
  ),
  C(
    "evergreen shrubs to medium-sized trees (or rarely herbs, in Pachysandra Michx.)",
    k("leaf_phenology", "evergreen", "evergreen"),
    k("plant_growth_form", "shrubs trees", "shrub tree", q = NA_character_),
    k("plant_growth_form", "herbs", "herb", q = "rarely")
  ),
  C(
    "Leaves simple, without stipules",
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_stipule_presence", "without stipules", "stipule_absent")
  ),
  C(
    "alternate (in Pachysandra, Sarcococca Lindl. and Styloceras) or opposite-decussate (in Buxus and Notobuxus Oliv.)",
    k("leaf_phyllotaxis", "alternate opposite", "alternate opposite"),
    "leaf | arrangement | decussate in two genera only"
  ),
  C(
    "blades sessile or petiolate",
    k(
      "leaf_petiole_presence",
      "sessile petiolate",
      "petiole_absent petiole_present"
    )
  ),
  C("pinnately veined, sometimes tripliveined at base", venation),
  C(
    "margin entire and revolute or rarely dentate",
    k("leaf_margin", "entire", "entire", q = NA_character_),
    k("leaf_margin", "dentate", "toothed_dentate", q = "rarely"),
    k("leaf_margin_posture", "revolute", "revolute", q = NA_character_)
  ),
  C("with or without intramarginal veins", venation),
  C(
    "Inflorescences axillary and terminal, condensed or lax racemes with a terminal female flower surrounded by lateral male flowers (in Buxus and Notobuxus) or spicate with male flowers in the upper and female flowers in the lower part of the inflorescence (in Pachysandra, Sarcococca and Styloceras)",
    k(
      "inflorescence_type",
      "axillary terminal racemes spicate",
      "axillary terminal raceme spike"
    ),
    position
  ),
  C(
    "Flowers unisexual, actinomorphic",
    k("flower_structural_sex_type", "unisexual", "unisexual"),
    k("flower_perianth_symmetry", "actinomorphic", "actinomorphic_general")
  ),
  C(
    "sessile or pedicellate, hypogynous",
    "pedicel | description",
    "flower | description | hypogynous, repeats the superior ovary"
  ),
  C(
    "Male flowers: tepals usually 4, decussate, or absent (in Styloceras)",
    n(tepals, "4", em = male, q = "usually"),
    "tepals | presence and arrangement"
  ),
  C(
    "stamens usually 4, sometimes 6--8(up to 45 in Styloceras)",
    n(stamens, "4", em = male, q = "usually"),
    n(stamens, "6--8", em = male, q = "sometimes"),
    "stamens | count | the 45 of Styloceras, a genus outside the region"
  ),
  C(
    "when 4 then opposite the tepals, when 6 then two pairs opposite the inner tepals, the other 2 opposite the outer tepals, often inserted around nectariferous pistillode",
    "stamens | arrangement"
  ),
  C("anthers sessile or with fairly long filaments", filaments),
  C(
    "dithecal, tetrasporangiate, dorsifixed, dehiscing longitudinally",
    k("flower_anther_attachment", "dorsifixed", "dorsifixed", em = male),
    k(
      "flower_anther_dehiscence",
      "dehiscing longitudinally",
      "longitudinal_slit",
      em = male
    ),
    "anthers | count | thecae and pollen sacs"
  ),
  C(
    "pistillode truncate or obtuse, 3-lobed, urceolate or absent (in Notobuxus and Styloceras)",
    pistillode
  ),
  C(
    "Female flowers solitary or few on upper portion of inflorescence, or as the central flower in a mixed inflorescence with 2 (or more) male flowers on the lower portion of the inflorescence, often larger than male flowers",
    position
  ),
  C(
    "tepals 4--6(--20), imbricate",
    n(tepals, "4--6(--20)", em = female),
    "tepals | presence and arrangement"
  ),
  C(
    "rarely absent (in Styloceras)",
    "tepals | presence and arrangement"
  ),
  C(
    "staminodes none; disc absent",
    "staminodes | presence",
    "disc | presence"
  ),
  C(
    "ovary superior",
    k("flower_ovary_position", "superior", "superior")
  ),
  C("(2--)3-locular", n(carpels, "(2--)3")),
  C(
    "ovules 1--2 per locule, pendent, placentation axile",
    n(ovules, "1--2"),
    k("flower_gynoecium_placentation", "axile", "axile"),
    "ovules | posture"
  ),
  C(
    "styles 3 or sometimes 2, thick or flat, free and spreading or contiguous at base, persistent in fruit, stigma decurrent along the ventral fold of styles",
    styles,
    stigma
  ),
  C(
    "Fruits capsular, dehiscing loculicidally into three 2-horned valves (in Buxus and Notobuxus), or drupaceous (in Pachysandra, Sarcococca and Styloceras)",
    k("fruit_type", "capsular drupaceous", "capsule drupe"),
    "fruit | dehiscence | the capsules only"
  ),
  C("Seeds 2--6 per fruit", n("seeds_per_fruit", "2--6")),
  C(
    "black or blue, shining, often carunculate, mostly with rather fleshy endosperm",
    k("seed_colour", "black blue", "black blue_purple", q = NA_character_),
    "seed | description"
  )
)

buxus <- taxon(
  "Buxus",
  "genus",
  P(202),
  C(
    "Monoecious, much-branched shrubs to small trees",
    k("sex_type", "Monoecious", "monoecious"),
    k("plant_growth_form", "shrubs trees", "shrub tree"),
    "habit | branching"
  ),
  C("Twigs tetragonous and pubescent when young", twigs_young),
  C(
    "becoming glabrous and subterete when older",
    "twigs | hairs | glabrescent"
  ),
  C("Leaves opposite-decussate", opposite, decussate),
  C("pinnately veined or sometimes tripliveined at base", venation),
  C(
    "margin revolute or flat, entire or occasionally denticulate",
    k("leaf_margin_posture", "revolute flat", "revolute flat"),
    k("leaf_margin", "entire", "entire", q = NA_character_),
    k("leaf_margin", "denticulate", "toothed_dentate", q = "occasionally")
  ),
  C(
    "subsessile or short-petiolate",
    k("leaf_petiole_presence", "short-petiolate", "petiole_present"),
    "petiole | description | subsessile leaves"
  ),
  C(
    "glabrous or initially pubescent on the midrib and veins beneath",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous"),
    "leaf | hairs | young leaves"
  ),
  C(
    "Inflorescences axillary and terminal, lax or condensed racemes comprising a terminal female flower surrounded by two or more lateral male flowers, glabrous or short-hairy",
    k(
      "inflorescence_type",
      "axillary terminal racemes",
      "axillary terminal raceme"
    ),
    position,
    "inflorescence | hairs"
  ),
  C("bracts often numerous", "bracts | count"),
  C(
    "Male flowers 2--10(--14), each subtended by a bract",
    n(per_inflorescence, "2--10(--14)", em = male)
  ),
  C("tepals 4", n(tepals, "4", em = male)),
  C(
    "stamens 4(--6), exerted at anthesis",
    n(stamens, "4(--6)", em = male),
    "stamens | posture"
  ),
  C("anthers with fairly long filaments", filaments),
  C("pistillode present", pistillode),
  C("Female flowers: tepals 4--6", n(tepals, "4--6", em = female)),
  C("ovary 3-locular", n(carpels, "3")),
  C("ovules 2 per locule", n(ovules, "2")),
  C("styles 3", styles),
  C(
    "Fruit a 3-horned capsule, globose, subglobose or ovoid",
    capsule,
    k("fruit_shape", "globose subglobose ovoid", "globoid ovoid"),
    "fruit | description | horns"
  ),
  C(
    "loculicidally dehiscing into three 2-horned valves at maturity",
    k("fruit_dehiscence", "dehiscing", "dehiscent"),
    "fruit | description | horns"
  ),
  C(
    "inner layer of fruit wall separating from the outer layer and ejecting the seeds",
    "fruit | dispersal"
  ),
  C(
    "Seeds ovoid-trigonous, black",
    k("seed_shape", "ovoid-trigonous", "ovoid"),
    k("seed_colour", "black", "black")
  )
)

buxus_rolfei <- taxon(
  "Buxus rolfei",
  "species",
  region = region,
  P(203),
  C(
    "Shrub or small tree, to 9 m tall, to 20 cm diameter",
    k("plant_growth_form", "Shrub tree", "shrub tree"),
    v("plant_height", "to 9 m"),
    v("stem_diameter", "to 20 cm")
  ),
  C(
    "Bark thin, scaly, fissured, pale ochre",
    k("bark_texture", "fissured", "furrowed"),
    "bark | description | thin and scaly",
    "bark | colour | ochre has no level"
  ),
  C(
    "inner bark pale yellow. Sapwood yellow",
    "inner bark | colour",
    "sapwood | colour"
  ),
  C(
    "Twigs glabrous",
    k("stem_hairs", "glabrous", "glabrous", em = "twigs")
  ),
  C(
    "Leaves glabrous",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C(
    "blades narrowly to broadly elliptic-ovate, (5.6--)6.5--15(--18.5) x 2.5--8 cm",
    k("leaf_shape", "elliptic-ovate", "elliptical ovate"),
    lw("leaf", "(5.6--)6.5--15(--18.5) x 2.5--8 cm")
  ),
  C(
    "upper surface of young leaves flat, that of older leaves often bullate",
    "leaf | surface | bullate"
  ),
  C(
    "chartaceous to coriaceous",
    k(
      "leaf_constitution",
      "chartaceous coriaceous",
      "chartaceous coriaceous"
    )
  ),
  C(
    "base cuneate and decurrent along petiole",
    k("leaf_base_shape", "cuneate", "cuneate"),
    "leaf | base | decurrent"
  ),
  C(
    "margin entire and revolute",
    k("leaf_margin", "entire", "entire"),
    k("leaf_margin_posture", "revolute", "revolute")
  ),
  C(
    "apex acute, acuminate, to subcaudate, acumen 1--2.5 cm long",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate"),
    "leaf | apex | subcaudate",
    "leaf acumen | size"
  ),
  C(
    "midrib sunken above, raised beneath; lateral veins 10--16 pairs, curving and joining to form looping intramarginal veins near the margin, distinct on both surfaces; intercostal venation comprising 2--5 finer and shorter veins that are parallel to the lateral veins and finely branching and forming plumose reticulation (resembling that of Buxus rivularis Merr.)",
    "leaf | surface | vein relief",
    "lateral veins | count",
    venation
  ),
  C(
    "petioles 0.2--1.2 cm long, 0.1--0.2 cm thick",
    v("petiole_length", "0.2--1.2 cm"),
    v("petiole_width", "0.1--0.2 cm")
  ),
  C(
    "Inflorescences condensed, 2--3 per axil",
    "inflorescence | count | per leaf axil"
  ),
  C(
    "rachis glabrous, 0.4--1 cm long",
    v("inflorescence_length", "0.4--1 cm", em = "inflorescence rachis"),
    "inflorescence | hairs"
  ),
  C(
    "bracts ovate, 2--3 x 1--1.3 mm, concave, greyish fine-hairy outside, glabrous inside, persistent in fruit",
    lw("flower_bract", "2--3 x 1--1.3 mm"),
    "bracts | description"
  ),
  C(
    "Male flowers: 8--10(--12) in each inflorescence",
    n(per_inflorescence, "8--10(--12)", em = male)
  ),
  C(
    "pedicels 2--3.5 mm long",
    v("pedicel_length", "2--3.5 mm", em = male)
  ),
  C(
    "tepals green, oblong, 1.5--2 x 1 mm, keeled, apex rounded or acuminate",
    k("flower_colour", "green", "green", em = male),
    lw("flower_tepal", "1.5--2 x 1 mm", em = male),
    tepal_shape
  ),
  C(
    "stamen with slender filament 1.5--2 mm long, widely spreading",
    v("flower_filament_length", "1.5--2 mm", em = male),
    filaments
  ),
  C(
    "anthers c. 1 mm long, greenish yellow",
    v("flower_anther_length", "c. 1 mm", em = male),
    k("flower_anther_colour", "greenish yellow", "green yellow", em = male)
  ),
  C(
    "Female flowers: tepals 6, ovate, 2--2.5 x 1--1.5 mm, apex acute or acuminate, margin transparent and ciliate",
    n(tepals, "6", em = female),
    lw("flower_tepal", "2--2.5 x 1--1.5 mm", em = female),
    tepal_shape
  ),
  C(
    "ovary obovoid, c. 2 mm long",
    v("flower_ovary_length", "c. 2 mm"),
    "ovary | shape"
  ),
  C(
    "styles c. 1 mm long, apex recurved, contiguous",
    v("flower_style_length", "c. 1 mm"),
    styles
  ),
  C(
    "Fruits green turning to black on ripening, 4--10 mm long, 3--7 mm diameter",
    k("fruit_colour", "black", "black", note = "Ripe colour."),
    v("fruit_length", "4--10 mm"),
    v("fruit_width", "3--7 mm")
  ),
  C(
    "Seeds c. 8 mm long, c. 5 mm diameter (based on Philippine material, Loher 6849, K)",
    v("seed_length", "c. 8 mm", note = "Plants from the Philippines."),
    v("seed_width", "c. 5 mm", note = "Plants from the Philippines.")
  )
)

own <- bind_rows(family, buxus, buxus_rolfei) |>
  # the seeds were measured on a specimen from the Philippines
  mutate(
    population_region = if_else(
      trait %in% c("seed_length", "seed_width"),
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
  filter(
    with_pages,
    rank %in% c("family", "genus"),
    source_section == "Description"
  ),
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
