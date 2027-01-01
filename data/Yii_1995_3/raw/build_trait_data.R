# Yii_1995_3: Monimiaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 245-251.
#
# Input:   the clauses typed below from the text layer of Monimiaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Yii_1995_3/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Yii_1995_3"
page_offset <- 238L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
male <- "male flower"
female <- "female flower"
sexes <- function(sex) k("flower_structural_sex_type", sex, "unisexual")
tree <- function(raw, height, dbh) {
  C(
    raw,
    k("plant_growth_form"),
    v("plant_height", height),
    v("stem_diameter", dbh)
  )
}
inner_bark <- function(raw) C(raw, "inner bark | colour")
veins <- function(raw) C(raw, "lateral veins | description")
petiole <- function(raw, x) {
  C(raw, v("petiole_length", x), "petiole | indumentum")
}
tepals <- function(raw, x, em, note = "Tepals counted as perianth parts.") {
  C(
    raw,
    n("flower_perianth_parts_count", x, em = em, note = note),
    "tepals | description"
  )
}
receptacle <- function(raw) C(raw, "receptacle | description")
seed_coat <- function(raw) C(raw, "seed coat | description")

family <- taxon(
  "Monimiaceae",
  "family",
  P(245),
  C(
    "Trees or shrubs, rarely woody climbers",
    k("plant_growth_form", "trees shrubs", "tree shrub", q = "usually"),
    k("plant_growth_form", "woody_climbers", "climber_woody", q = "rarely")
  ),
  C(
    "Leaves simple, decussate or rarely alternate or in whorls of three",
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_arrangement", "decussate", "decussate", q = "usually"),
    k("leaf_phyllotaxis", "alternate whorls", "alternate whorled", q = "rarely")
  ),
  C(
    "usually with round oil-cells in the lamina",
    "leaf | glands | oil cells"
  ),
  C(
    "bearing simple or stellate hairs or glabrous",
    k("leaf_hairs_adult_leaves", "hairs glabrous", "hairy glabrous")
  ),
  C(
    "Stipules absent",
    k("leaf_stipule_presence", "stipules_absent", "stipule_absent")
  ),
  C(
    "Inflorescences cymes, solitary or fascicled, terminal or axillary, rarely on the trunk",
    k(
      "inflorescence_type",
      "cymes terminal axillary",
      "cyme terminal axillary"
    ),
    "inflorescence | arrangement | fascicled, or on the trunk"
  ),
  C(
    "Flowers unisexual or bisexual, regular",
    k(
      "flower_structural_sex_type",
      "unisexual bisexual",
      "unisexual bisexual"
    ),
    k("flower_perianth_symmetry")
  ),
  receptacle(
    "receptacles usually well-developed or rarely reduced, round, urceolate or bell-shaped"
  ),
  C(
    "tepals inconspicuous, rarely developing as distinct sepals and petals, decussate, in whorls or spirals",
    "tepals | description"
  ),
  C(
    "Male flowers with few to many stamens arranged in whorls, spirally or irregularly, filaments strap-shaped",
    k(
      "flower_androecium_structural_phyllotaxis",
      "whorls spirally irregularly",
      "whorled spiral irregular",
      em = male
    ),
    "stamens | count",
    "filaments | shape"
  ),
  C(
    "anthers 2--4-loculed, opening through slits or valves",
    "anthers | description | locules, slits or valves"
  ),
  C(
    "Female flowers with or without staminodes",
    "staminodes | presence"
  ),
  C(
    "carpels few to many, sessile or stalked (stipitate), free or immersed in the receptacles",
    "carpels | description"
  ),
  C(
    "ovule solitary, anatropous, erect or pendulous, with a thick nucellus (crassinucellar), bitegmic or unitegmic",
    n("flower_ovules_per_functional_carpel_count", "1", em = female),
    "ovules | description"
  ),
  C(
    "Fruits achenes or drupes, rarely plumose",
    k("fruit_type"),
    "fruit | description | plumose"
  ),
  C(
    "usually enclosed by the persistent receptacle, stalked or sessile, set free by splitting of the receptacles",
    "fruit | description | receptacle"
  ),
  C(
    "Seed one; endosperm copious, oily; embryo straight; cotyledons appressed or divergent",
    n("seeds_per_fruit", "1"),
    "seed | description | endosperm and embryo"
  )
)

kibara <- taxon(
  "Kibara",
  "genus",
  P(246),
  C(
    "Trees or shrubs with aromatic smell",
    k("plant_growth_form"),
    "plant | description | aromatic"
  ),
  C(
    "Terminal vegetative buds conical or pyramidal, surrounded by scale leaves",
    "terminal bud | shape"
  ),
  C(
    "Leaves simple, decussate",
    k("leaf_compoundness"),
    k("leaf_arrangement")
  ),
  C(
    "blades entire or toothed, usually with short, tufted, soft, brown hairs, gradually becoming glabrous",
    k("leaf_margin"),
    "leaf | indumentum | glabrescent"
  ),
  veins("lateral veins arched and diminishing toward the margins"),
  C(
    "Inflorescences terminal or axillary cymes (racemose in the non-Bornean K. streimannii), paniculate or fasciculate",
    k(
      "inflorescence_type",
      "terminal axillary cymes paniculate",
      "terminal axillary cyme panicle"
    ),
    "inflorescence | arrangement | fasciculate; racemose in a species not in Borneo"
  ),
  receptacle(
    "pedicels thickening distally into flat or cup-shaped receptacles"
  ),
  C(
    "Male flowers usually smaller than the females",
    sexes("male"),
    "male flower | size"
  ),
  tepals(
    "with a minute opening surrounded by 2--4 decussate pairs of tepals",
    "4--8",
    em = male,
    note = "2 to 4 pairs of tepals, counted as 4 to 8 perianth parts."
  ),
  C(
    "stamens 6--9, arranged in 2 series",
    n("flower_androecium_structural_whorls_count", "2", em = male),
    "stamens | count | infertile ones included"
  ),
  C(
    "with an outer series of 4(--5) larger stamens, and an inner series of 4 smaller, often infertile stamens",
    "stamens | count | per series"
  ),
  C(
    "anthers opening by a single slit, with a filament or subsessile",
    "anthers | description | single slit, direction not stated (Yii_1995_3 question 2)"
  ),
  tepals(
    "Female flowers with a minute opening surrounded by 5 decussate pairs of tepals, the inner pairs thickened and grandular",
    "10",
    em = female,
    note = "5 pairs of tepals, counted as 10 perianth parts."
  ),
  C(
    "carpels many, free on the inside of the receptacles; style very short; ovule 1",
    n("flower_ovules_per_functional_carpel_count", "1", em = female),
    "carpels | count",
    "style | size"
  ),
  C(
    "Fruit a sessile or short-stalked drupe enclosed by enlarged receptacle",
    k("fruit_type"),
    "fruit | description | receptacle"
  ),
  C(
    "Seeds coniform; seed-coat membranous; embryo small",
    k("seed_shape", "coniform", "conical"),
    "seed coat | texture",
    "seed | description | embryo"
  )
)

coriacea <- taxon(
  "Kibara coriacea",
  "species",
  region = region,
  P(247),
  tree("Shrub or tree, to 15 m tall, 15 cm diameter", "to 15 m", "to 15 cm"),
  C("Bark smooth, pale grey", k("bark_texture"), k("bark_colour")),
  inner_bark("inner bark pale yellow"),
  C(
    "Twigs slightly pubescent, gradually become glabrous",
    "twigs | indumentum | glabrescent"
  ),
  C(
    "Leaves broadly ovate to elliptic-oblong, 6--26.6 x 4--18.5 cm",
    k("leaf_shape"),
    lw("leaf", "6--26.6 x 4--18.5 cm")
  ),
  C("leathery or papery", k("leaf_constitution")),
  C(
    "glabrous or sparsely to rather densely hairy beneath",
    k("leaf_hairs_adult_leaves", "glabrous hairy", em = "lower surface")
  ),
  C("base cuneate, rounded or subcordate", k("leaf_base_shape")),
  C(
    "margin entire or toothed toward the apex",
    k("leaf_margin", "entire toothed", "entire toothed")
  ),
  C("apex distinctly acuminate", k("leaf_apex_shape")),
  veins("midrib and lateral veins prominent beneath"),
  veins("lateral veins arched, ascending and joining near the margins"),
  petiole(
    "stalk 5--25 mm long, slightly channelled above, pubescent or glabrous",
    "5--25 mm"
  ),
  C(
    "Inflorescence a terminal or axillary, simple 3-flowered or compound cyme",
    k("inflorescence_type"),
    "inflorescence | count | flowers of a simple cyme"
  ),
  C(
    "with the male flowers at the proximal and the female flowers at the distal parts",
    sexes("male"),
    k(
      "sex_type",
      "male and female flowers in one cyme",
      "monoecious",
      note = "Both sexes in one inflorescence (Yii_1995_3 question 1)."
    )
  ),
  C(
    "Male flowers rounded, 1.5--2 mm across, hairy",
    v("flower_diameter", "1.5--2 mm", em = male),
    "male flower | shape",
    "male flower | indumentum"
  ),
  tepals("tepals 6--8 with rounded apex", "6--8", em = male),
  C(
    "stamens 4 in outer series and 4 smaller ones in the inner series, filaments strap-shaped",
    n("flower_androecium_structural_whorls_count", "2", em = male),
    "stamens | count | infertile ones not told apart",
    "filaments | shape"
  ),
  C(
    "Female flowers larger than male flowers, rounded, about 3--5 mm across",
    v("flower_diameter", "3--5 mm", em = female),
    "female flower | shape"
  ),
  tepals(
    "tepals about 6 with swollen pendulous glands within the minute opening",
    "6",
    em = female,
    note = "Tepals counted as perianth parts; the genus has 5 pairs (p. 246)."
  ),
  C(
    "Fruit an ovoid drupe, c. 2 x 1.5 cm",
    k("fruit_type"),
    k("fruit_shape"),
    lw("fruit", "c. 2 x 1.5 cm")
  ),
  C("ripening deep blue, purple or black", k("fruit_colour")),
  C(
    "on short swollen orange stalk; in clusters of 3--13",
    "fruit stalk | description",
    "fruit | count | in a cluster"
  ),
  seed_coat("Seed coat membranous, orange when dried")
)

obtusa <- taxon(
  "Kibara obtusa",
  "species",
  region = region,
  P(247),
  tree("Tree to 20 m tall, 20 cm diameter", "to 20 m", "to 20 cm"),
  C(
    "Bark scaly to shallowly fissured, pale yellow",
    k("bark_texture"),
    k("bark_colour"),
    "bark | texture | scaly has no level"
  ),
  inner_bark("inner bark dull orange"),
  C(
    "Young twigs with short stiff-hairs",
    k("stem_hairs", "stiff-hairs", "hairy", em = "young twigs")
  ),
  C(
    "Leaves narrowly to broadly elliptic, 7--16.5 x 3.3--10 cm",
    k("leaf_shape", "narrowly elliptic to broadly elliptic"),
    lw("leaf", "7--16.5 x 3.3--10 cm")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C("apex obtuse or rounded", k("leaf_apex_shape")),
  C(
    "midrib and lateral veins prominent beneath, glabrous or with sparse stiff-hairs",
    "lateral veins | description",
    "midrib and lateral veins | indumentum"
  ),
  petiole("stalk 10--18 mm long, pubescent or glabrous", "10--18 mm"),
  # The page break splits the size of the inflorescence.
  C(
    "Inflorescence a terminal or axillary, simple or compound cyme, to about 70 mm",
    k("inflorescence_type"),
    v("inflorescence_length", "to 70 mm")
  ),
  P(248),
  C("long, with a pair of small bracteoles", "bracteoles | description"),
  C(
    "Male flowers obovoid, c. 2 mm across",
    sexes("male"),
    v("flower_diameter", "c. 2 mm", em = male),
    "male flower | shape"
  ),
  tepals("tepals 4, minute", "4", em = male),
  C(
    "stamens usually 4 in the outer series and 2 smaller, infertile ones in the inner series",
    n("flower_fertile_stamens_count", "4", em = male, q = "usually"),
    n("flower_androecium_structural_whorls_count", "2", em = male),
    "stamens | count | infertile ones"
  ),
  C(
    "Female flowers larger than male flowers, globose, about 2.5--3 mm across",
    v("flower_diameter", "2.5--3 mm", em = female),
    "female flower | shape"
  ),
  tepals(
    "tepals 4, apex obtuse, with 4 swollen glands projecting among the carpels",
    "4",
    em = female
  ),
  C(
    "carpels about 13, hairy, with blunt stigmas",
    n("flower_structural_carpels_count", "13", em = female),
    "carpels | indumentum",
    "stigma | shape"
  ),
  C(
    "Fruit an ovoid drupe, 17--24 x 10--12 mm",
    k("fruit_type"),
    k("fruit_shape"),
    lw("fruit", "17--24 x 10--12 mm")
  ),
  C("ripening black", k("fruit_colour")),
  C("seated on a short orange stalk", "fruit stalk | description"),
  seed_coat("Seed coat membranous, orange in colour when dried")
)

matthaea <- taxon(
  "Matthaea",
  "genus",
  P(248),
  C("Trees or shrubs", k("plant_growth_form")),
  C(
    "Leaves simple, opposite, entire or sub-serrate, leathery",
    k("leaf_compoundness"),
    k("leaf_phyllotaxis"),
    k("leaf_margin", "entire sub-serrate", "entire toothed_serrate"),
    k("leaf_constitution")
  ),
  C(
    "Inflorescences axillary, rarely terminal cymes, much shorter than leaves",
    k(
      "inflorescence_type",
      "axillary cymes",
      "axillary cyme",
      q = "usually"
    ),
    k("inflorescence_type", "terminal cymes", "terminal cyme", q = "rarely"),
    "inflorescence | size"
  ),
  C(
    "Male receptacle subglobose",
    sexes("male"),
    "male receptacle | shape"
  ),
  tepals("tepals 4", "4", em = male),
  C(
    "stamens 4, free, filaments short",
    n("flower_fertile_stamens_count", "4", em = male),
    filament_fusion("free", "free", em = male),
    "filaments | size"
  ),
  C(
    "anthers opening by 2 longitudinal slits",
    k(
      "flower_anther_dehiscence",
      "2 longitudinal slits",
      "longitudinal_slit",
      em = male
    )
  ),
  receptacle("Female receptacle depressed globose"),
  tepals(
    "tepals 4, without apical pore or gap but upper half abscissing as a calyptra at anthesis to reveal numerous carpels",
    "4",
    em = female
  ),
  C(
    "Fruits long-stalked drupes, fleshy; one or more on the enlarged receptacle",
    k("fruit_type"),
    k("fruit_fleshiness", "fleshy", "fleshy"),
    "fruit stalk | size",
    "fruit | count | on a receptacle"
  )
)

sancta <- taxon(
  "Matthaea sancta",
  "species",
  region = region,
  P(248),
  tree(
    "Shrub or small tree, to 10 m tall, 10 cm diameter",
    "to 10 m",
    "to 10 cm"
  ),
  C(
    "Twigs green, glabrous",
    k("stem_hairs", "glabrous", "glabrous", em = "twigs"),
    "twigs | colour"
  ),
  C(
    "Leaves papery, glabrous",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C(
    "lanceolate-oblong to oblong, 15.5--29 x 5.5--9.5 cm",
    k("leaf_shape", "lanceolate oblong", "lanceolate oblong"),
    lw("leaf", "15.5--29 x 5.5--9.5 cm")
  ),
  C("base broadly cuneate, truncate or rounded", k("leaf_base_shape")),
  C(
    "margins entire or slightly toothed at the upper part",
    k("leaf_margin", "entire toothed", "entire toothed")
  ),
  C("apex acuminate", k("leaf_apex_shape")),
  veins(
    "lateral veins arched, ascending and looping far from the margins, impressed on the upper surface, prominently raised beneath"
  ),
  petiole("stalk 1.5--3 cm long, glabrous", "1.5--3 cm"),
  C("Inflorescences axillary cymes", k("inflorescence_type")),
  C(
    "Male flowers depressed globose, 23 mm across",
    sexes("male"),
    "male flower | shape",
    "male flower | size | 23 mm is probably a slip for 2--3 mm (Yii_1995_3 question 3)"
  ),
  C(
    "opening by a small gap between a pair of",
    "male flower | description | opening"
  ),
  P(251),
  C("lip-like perianth-lobes", "perianth lobes | shape"),
  C("stamens 4", n("flower_fertile_stamens_count", "4", em = male)),
  C(
    "Female flowers similar to males but much larger, c. 10 mm across",
    v("flower_diameter", "c. 10 mm", em = female)
  ),
  C(
    "on 1--4 pedicels arising in clusters of 3--5 from short peduncles",
    "inflorescence | arrangement"
  ),
  C(
    "without any apical pore or gap but the upper half abscissing as a calyptra at anthesis to reveal numerous sessile carpels which are closely packed on a dish-like receptacle",
    "female flower | description | calyptra",
    "carpels | count"
  ),
  C(
    "Fruit a drupe, ellipsoid, c. 2.5 x 1.5 cm",
    k("fruit_type"),
    k("fruit_shape"),
    lw("fruit", "c. 2.5 x 1.5 cm")
  ),
  C("with thin bony endocarp", "endocarp | texture"),
  C("ripening blue or purple", k("fruit_colour")),
  C(
    "attached in clusters of up to 18 to an enlarged orange receptacle",
    "fruit | count | on a receptacle"
  ),
  seed_coat("Seed coat light brown when dried")
)

own <- bind_rows(family, kibara, coriacea, obtusa, matthaea, sancta)
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = if_else(
      block == "Kibara obtusa",
      "Not yet reported in Sarawak (p. 248).",
      NA_character_
    )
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
