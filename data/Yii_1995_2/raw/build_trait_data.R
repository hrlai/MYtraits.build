# Yii_1995_2: Nyssaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 253-256.
#
# Input:   the clauses typed below from the text layer of Nyssaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Yii_1995_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Yii_1995_2"
page_offset <- 246L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
male <- "male flower"
bisexual <- "bisexual flower"
male_heads <- "male inflorescence"
bisexual_heads <- "bisexual inflorescence"
calyx <- function(raw) C(raw, "calyx | description")
both_sexes <- k(
  "flower_structural_sex_type",
  "male hermaphrodite",
  "unisexual bisexual"
)
heads <- function(em = NA) k("inflorescence_type", "heads", "head", em = em)
one_chamber <- "From a one-chambered ovary (question 2)."

family <- taxon(
  "Nyssaceae",
  "family",
  P(253),
  C("Trees or shrubs", k("plant_growth_form")),
  C(
    "Leaves simple, spirally arranged, without stipules",
    k("leaf_compoundness"),
    k("leaf_arrangement"),
    k("leaf_stipule_presence", "without_stipules", "stipule_absent")
  ),
  C(
    "Flowers more or less regular, male or hermaphrodite, solitary or more often in axillary heads or condensed racemes",
    k("flower_perianth_symmetry"),
    both_sexes,
    k("inflorescence_type", "solitary", "solitary"),
    k(
      "inflorescence_type",
      "axillary heads racemes",
      "axillary head raceme",
      q = "more often"
    )
  ),
  calyx("calyx 5-toothed or absent"),
  C(
    "corolla composed of 5(--10) imbricate petals",
    n("flower_perianth_merism", "5(--10)"),
    "petals | arrangement | aestivation"
  ),
  C(
    "nectary disc present",
    k("flower_nectar_production", "nectary present", "nectar_produced")
  ),
  C(
    "stamens (8--)10(--15), usually in 2 whorls",
    n("flower_fertile_stamens_count", "(8--)10(--15)"),
    n("flower_androecium_structural_whorls_count", "2", q = "usually")
  ),
  C(
    "the outer whorl opposite the petals in male flowers or as many as and alternate with the petals in hermaphrodite flowers",
    "stamens | arrangement"
  ),
  C(
    "anthers dorsifixed, dehiscing lengthwise",
    k("flower_anther_attachment"),
    k("flower_anther_dehiscence", "lengthwise", "longitudinal_slit")
  ),
  C(
    "ovary inferior, 1--2-loculed, with 1--2 basally united styles",
    k("flower_ovary_position", "inferior", "inferior"),
    n("flower_structural_carpels_count", "1--2"),
    "style | description"
  ),
  C("ovule 1, pendulous, anatropous", "ovules | count"),
  C("Fruit a drupe", k("fruit_type")),
  C(
    "Seeds with scanty, oily endosperm; embryo straight",
    "seed | description | endosperm and embryo"
  )
)

nyssa <- taxon(
  "Nyssa",
  "genus",
  P(255),
  C(
    "Dioecious trees or shrubs",
    k("sex_type"),
    k("plant_growth_form")
  ),
  C(
    "Leaves simple, spirally arranged, without stipules",
    k("leaf_compoundness"),
    k("leaf_arrangement"),
    k("leaf_stipule_presence", "without_stipules", "stipule_absent")
  ),
  C(
    "Flowers male or hermaphrodite, often in heads, in the axils of a bract and with 2 bracteoles",
    both_sexes,
    k("inflorescence_type", "heads", "head", q = "often"),
    "flower | arrangement | bract and bracteoles"
  ),
  C(
    "Male flowers in axillary heads or short racemes",
    k(
      "inflorescence_type",
      "axillary heads racemes",
      "axillary head raceme",
      em = male_heads
    )
  ),
  calyx("calyx campanulate, rim smooth or 5-toothed"),
  C(
    "petals 5, imbricate in bud, alternate with the calyx-lobes",
    n("flower_perianth_merism", "5", em = male),
    "petals | arrangement | aestivation"
  ),
  C(
    "stamens 8--16, in 2 alternating whorls",
    n("flower_fertile_stamens_count", "8--16", em = male),
    n("flower_androecium_structural_whorls_count", "2", em = male)
  ),
  C(
    "anthers dorsifixed, opening lengthwise",
    k("flower_anther_attachment"),
    k("flower_anther_dehiscence", "lengthwise", "longitudinal_slit")
  ),
  C("disc pulvinate", "disc | shape"),
  C("ovary and style rudimentary", "pistillode | description"),
  C(
    "Hermaphrodite flowers in 2--10-flowered, axillary, stalked heads",
    k(
      "inflorescence_type",
      "axillary heads",
      "axillary head",
      em = bisexual_heads
    ),
    n("flowers_per_inflorescence", "2--10", em = bisexual_heads)
  ),
  calyx("calyx entire or 5-toothed"),
  C("petals 5--8", n("flower_perianth_merism", "5--8", em = bisexual)),
  C(
    "stamens of the inner whorl partly sterile",
    "stamens | description | partly sterile"
  ),
  C(
    "ovary 1-locular, connate with the calyx",
    n("flower_structural_carpels_count", "1", note = one_chamber),
    "ovary | fusion | with the calyx"
  ),
  C(
    "style with 2 appressed, curving, often torulose branches, stigmatose inside",
    "style | branching"
  ),
  C(
    "Fruits drupaceous, ovoid to ellipsoid-oblong",
    k("fruit_type"),
    k("fruit_shape")
  )
)

javanica <- taxon(
  "Nyssa javanica",
  "species",
  region = region,
  P(255),
  C(
    "Tree to 50 m tall, 90 cm in diameter, sometimes with very low buttresses",
    k("plant_growth_form"),
    v("plant_height", "to 50 m"),
    v("stem_diameter", "to 90 cm"),
    k("stem_base_form", "buttresses", "buttressed", q = "sometimes")
  ),
  C(
    "Bark grey, smooth to slightly flaky, with prominent corky lenticels",
    k("bark_colour"),
    k("bark_texture", "smooth flaky", "smooth flaky"),
    "bark | surface | lenticels"
  ),
  C(
    "inner bark dull yellow or pale brown, fibrous or laminated, staining dark blue after slash",
    "inner bark | colour",
    "inner bark | texture"
  ),
  C("Sapwood heavy, yellowish white", "sapwood | colour"),
  C(
    "Twigs green, with large scattered lenticels and leaf-scars",
    "twigs | colour",
    "twigs | surface | lenticels and leaf-scars"
  ),
  C(
    "often covered with brown tomentum when young, gradually turning glabrous",
    "twigs | indumentum | young only"
  ),
  C(
    "Leaves typically crowded toward the end of the twigs",
    k("leaf_arrangement")
  ),
  C(
    "stalk 1.5--4 cm long, hairy",
    v("petiole_length", "1.5--4 cm"),
    "petiole | indumentum"
  ),
  C(
    "blades slightly glaucous below, thinly leathery",
    k("leaf_glaucousness", em = "lower surface"),
    k("leaf_constitution")
  ),
  C(
    "oblong-lanceolate to obovate, 5--19 x 2--7 cm",
    k("leaf_shape"),
    lw("leaf", "5--19 x 2--7 cm")
  ),
  C(
    "base gradually narrowed toward stalk",
    "leaf | base | narrowed has no level"
  ),
  C(
    "margin entire to slightly wavy",
    k("leaf_margin"),
    k("leaf_margin_posture", "wavy", "undulate")
  ),
  C("apex abruptly pointed", "leaf | apex | pointed has no level"),
  C(
    "midrib flushed reddish, slightly hairy",
    k(
      "leaf_hairs_adult_leaves",
      "hairy",
      "hairy",
      note = "Hairs stated on the midrib and veins."
    ),
    "midrib | colour"
  ),
  C(
    "lateral veins 8--11 pairs, hairy",
    "lateral veins | count",
    "lateral veins | indumentum"
  ),
  C(
    "Flowers in stalked, roundish, axillary heads 12--18 mm across",
    k("inflorescence_type", "axillary heads", "axillary head"),
    k("inflorescence_shape", "roundish", "spherical"),
    v("inflorescence_diameter", "12--18 mm")
  ),
  C(
    "stalk slightly angular, 10--50 mm long, glabrous or slightly hairy, bracteate",
    v("inflorescence_peduncle_length", "10--50 mm"),
    "peduncle | description"
  ),
  C(
    "bracts persistent in hermaphrodite flowers",
    "bracts | persistence"
  ),
  C(
    "Male flowers in 20--40-flowered heads",
    k("flower_structural_sex_type", "male", "unisexual"),
    heads(male_heads),
    n("flowers_per_inflorescence", "20--40", em = male_heads)
  ),
  calyx("calyx bell-shaped, 4--5-toothed"),
  C(
    "petals 4--5, free, overlapping, recurved, shortly hairy",
    n("flower_perianth_merism", "4--5", em = male),
    k("flower_petal_fusion", "free", "free", em = male),
    "petals | arrangement | aestivation and posture",
    "petals | indumentum"
  ),
  C(
    "stamens 8--10 in 2 whorls",
    n("flower_fertile_stamens_count", "8--10", em = male),
    n("flower_androecium_structural_whorls_count", "2", em = male)
  ),
  C(
    "Hermaphrodite flowers in 3--9(--18)-flowered heads",
    k("flower_structural_sex_type", "hermaphrodite", "bisexual"),
    heads(bisexual_heads),
    n("flowers_per_inflorescence", "3--9(--18)", em = bisexual_heads)
  ),
  calyx(
    "calyx campanulate, densely appressed-sericeous, lobes 4--5, irregular, rounded or almost absent"
  ),
  C("petals 4--5", n("flower_perianth_merism", "4--5", em = bisexual)),
  # Only the outer whorl is fertile, so 8-10 is not the number of fertile
  # stamens.
  C(
    "stamens 8--10, inner whorl sterile",
    "stamens | count | fertile and sterile together"
  ),
  C(
    "ovary 1-chambered, style with 2 curving branches",
    n("flower_structural_carpels_count", "1", note = one_chamber),
    "style | branching"
  ),
  C(
    "Fruits ellipsoid drupes, slightly flattened, to 22 x 15 mm, crowned by small persistent calyx",
    k("fruit_type"),
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    lw("fruit", "to 22 x 15 mm"),
    "fruit | shape | slightly flattened",
    "calyx | persistence"
  ),
  C(
    "Seed one, stone-like, grooved on one side and knobby on the other",
    n("seeds_per_fruit", "1"),
    k(
      "seed_surface_texture",
      "grooved knobby",
      "grooved bumpy",
      note = "Grooved on one side, knobby on the other."
    ),
    "seed | texture | stone-like"
  ),
  S("Uses"),
  P(256),
  C(
    "The juicy mesocarp is edible",
    k("fruit_fleshiness", "juicy", "fleshy")
  )
)

own <- bind_rows(family, nyssa, javanica)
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
