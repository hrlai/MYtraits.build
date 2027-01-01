# Chua_1996: Santalaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 257-262.
#
# Input:   the clauses typed below from the text layer of Santalaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Chua_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Chua_1996"
page_offset <- 250L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
bole <- "trunk"
upper_lower <- "intercostal veins | description"
veins <- "lateral veins | description"
midrib <- "midrib | surface"
lobes_as_merism <- "Number of perianth lobes scored as perianth merism."
shrubs_only <- "Stated of the shrubs of the family, not of its trees."
ovules <- "ovules | count | per ovary"

family <- taxon(
  "Santalaceae",
  "family",
  P(257),
  C(
    "Small to medium-sized trees or hemiparasitic, climbing or epiphytic shrubs",
    k("plant_growth_form", "trees climbing shrubs", "tree climber shrub"),
    k("parasitic", "hemiparasitic", "hemiparasitic", note = shrubs_only),
    k("plant_growth_substrate", "epiphytic", "epiphyte", note = shrubs_only)
  ),
  C(
    "Leaves simple, alternate or spirally arranged, rarely opposite",
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_phyllotaxis", "alternate", "alternate", q = "usually"),
    k("leaf_phyllotaxis", "opposite", "opposite", q = "rarely"),
    k("leaf_arrangement", "spirally", "spiral")
  ),
  C(
    "often reduced to minute scales",
    k("leaf_type", "reduced_to_minute_scales", "scale", q = "often")
  ),
  C("persistent or caducous", "leaf | persistence"),
  C(
    "stipules absent",
    k("leaf_stipule_presence", "stipules_absent", "stipule_absent")
  ),
  C(
    "Inflorescence a raceme, spike, panicle or corymb, rarely a solitary flower, axillary or terminal",
    k(
      "inflorescence_type",
      "raceme spike panicle corymb axillary terminal",
      "raceme spike panicle corymb axillary terminal"
    ),
    k("inflorescence_type", "solitary", "solitary", q = "rarely")
  ),
  C("usually bracteate", "bract | presence"),
  C(
    "Flowers small, radially symmetrical, unisexual or bisexual",
    k(
      "flower_perianth_symmetry",
      "radially_symmetrical",
      "actinomorphic_general"
    ),
    k(
      "flower_structural_sex_type",
      "unisexual bisexual",
      "unisexual bisexual"
    ),
    "flower | size | small"
  ),
  C(
    "perianth in one series, 3--5-lobed",
    n("flower_perianth_whorls_count", "1", note = "'In one series'."),
    n("flower_perianth_merism", "3--5", note = lobes_as_merism)
  ),
  C("lobes valvate in bud", "perianth lobes | arrangement"),
  C(
    "inserted on a shallow, cup-like receptacle, perigynous or epigynous",
    "receptacle | shape"
  ),
  C(
    "disc present, often thickened and lobed at margin, rarely absent",
    "disc | presence"
  ),
  C(
    "stamens 3--5, opposite perianth lobes",
    n("flower_fertile_stamens_count", "3--5"),
    "stamens | arrangement"
  ),
  C(
    "anthers basifixed or almost so, 2-locular, dehiscing longitudinally",
    k("flower_anther_attachment", "basifixed", "basifixed"),
    k("flower_anther_dehiscence", "longitudinally", "longitudinal_slit"),
    "anther | division | 2 chambers"
  ),
  C(
    "ovary superior or inferior, 1- or incompletely 5--12-locular, with 1--5 pendulous ovules, placentation free",
    k("flower_ovary_position", "superior inferior", "superior inferior"),
    "ovary | division | chambers not counted as carpels (incomplete walls)",
    ovules,
    "ovules | arrangement | free placentation, free-central not stated"
  ),
  C("style very short or none", "style | size"),
  C("stigma entire or 2--5-lobed", "stigma | division"),
  C(
    "Fruit a drupe or pyrene",
    k("fruit_type", "drupe pyrene", "drupe pyrene")
  ),
  C(
    "pericarp often fleshy",
    k("fruit_constitution", "fleshy", "fleshy", em = "pericarp", q = "often")
  ),
  C(
    "endocarp usually hard",
    k("fruit_constitution", "hard", "hard", em = "endocarp", q = "usually")
  ),
  C(
    "receptacle often enlarged, fleshy and coloured",
    k(
      "dispersal_appendage",
      "fleshy_receptacle",
      "receptacle",
      q = "often"
    ),
    "receptacle | colour"
  ),
  C(
    "Seeds 1 to several per fruit, entire or lobed, without testa",
    n("seeds_per_fruit", "1 or more"),
    "seed | shape",
    "seed | description | no testa"
  ),
  C("endosperm copious", "seed | description | endosperm")
)

# Three genera are described only in annotations to the key to genera. Only the
# habit is scored, from the key line about that genus alone.
annotated <- function(name, ...) {
  taxon(name, "genus", P(258), ...)
}
annotation <- "section | text | key annotation; only the habit is scored"
lead <- "section | text | key lead; only the habit is scored"

phacellaria <- annotated(
  "Phacellaria",
  S("Key to genera (lead)"),
  C("Leaves minute, scale-like, caducous. Flowers sessile", lead),
  S("Key to genera (annotation)"),
  C(
    "Seven species; SE China, Indo-China, Myanmar, Thailand, Peninsular Malaysia, Borneo. Branches without haustoria. Male flowers with 3--6, 3-angular perianth lobes; anthers cordate. Female flowers with 4--8 perianth lobes; stigma lobed; ovary inferior, obovoid to cylindrical. Fruit a drupe, crowned by persistent perianth lobes and disc. Seed 1, 5-grooved; endosperm copious; embryo small, basal. In Sabah, 1 species (P. malayana); uncommon, known from only a single collection (SAN 27605) from Obar Ridge, south of Sugut in Sandakan district.",
    annotation
  )
)

dendrotrophe <- annotated(
  "Dendrotrophe",
  S("Key to genera (lead)"),
  C(
    "Woody climbers; stems not twining",
    k("plant_growth_form", "woody_climbers", "climber_woody"),
    "stems | description | not twining"
  ),
  C("Seeds several per fruit, manylobed", lead),
  S("Key to genera (annotation)"),
  C(
    "About 30 species; Himalayas eastwards to Malesia. Dioecious or monoecious plants. Leaves spirally arranged. Inflorescences umbellate; flowers unisexual or bisexual, perianth lobes 5; ovary inferior with several to many incomplete septa, style short, stigmas 5. Fruit a pyrene with 8--12 longitudinal rows of warts. In Sabah and Sarawak, 2--5 species, widespread.",
    annotation
  )
)

dendromyza <- annotated(
  "Dendromyza",
  S("Key to genera (lead)"),
  C(
    "Hemiparasitic shrubs; stems twining",
    k("plant_growth_form", "shrubs", "shrub"),
    k("parasitic", "hemiparasitic", "hemiparasitic"),
    k("plant_climbing_mechanism", "twining", "twining")
  ),
  C("Seed one per fruit, entire", lead),
  S("Key to genera (annotation)"),
  C(
    "Five species; Sumatra, Java, Borneo, the Philippines, New Guinea, Australia and Solomon Islands. Dioecious plants. Branches either leafy or with haustoria and minute scales. Perianth lobes 4--5, triangular, persistent; ovary 1-locular, style short, stigmas 5. Fruit a pyrene, smooth, 1-locular, easily splitting into 4 or 5 parts. One species (D. reinwardtiana) in Sabah, known from Ranau, Kinabatangan and Sandakan districts (Chew, Corner & Stainton 830, SAN 37869, SAN 95107, SAN 38577).",
    annotation
  )
)

exocarpos <- taxon(
  "Exocarpos",
  "genus",
  P(260),
  C(
    "Small trees or erect shrubs",
    k("plant_growth_form", "trees shrubs", "tree shrub"),
    k("stem_growth_habit", "erect", "erect", note = "Stated of the shrubs.")
  ),
  C(
    "bole without spine",
    k("plant_physical_defence_structures", "without_spine", "absent", em = bole)
  ),
  C(
    "Leaves alternate, rarely opposite, sometimes reduced to minute scales",
    k("leaf_phyllotaxis", "alternate", "alternate", q = "usually"),
    k("leaf_phyllotaxis", "opposite", "opposite", q = "rarely"),
    k("leaf_type", "reduced_to_minute_scales", "scale", q = "sometimes")
  ),
  C(
    "Inflorescences an axillary spike or sometimes reduced to a sessile cluster of flowers",
    k("inflorescence_type", "axillary spike", "axillary spike", q = "usually"),
    "inflorescence | description | reduced to a sessile cluster"
  ),
  C(
    "Flowers unisexual or bisexual",
    k(
      "flower_structural_sex_type",
      "unisexual bisexual",
      "unisexual bisexual"
    )
  ),
  C(
    "perianth 4--5-lobed",
    n("flower_perianth_merism", "4--5", note = lobes_as_merism)
  ),
  C("disc glandular", "disc | glands"),
  C(
    "stamens 4--5, filament short, broad",
    n("flower_fertile_stamens_count", "4--5"),
    "filament | size"
  ),
  C(
    "ovary superior",
    k("flower_ovary_position", "superior", "superior")
  ),
  C("stigma blunt, sessile", "stigma | shape", "stigma | description"),
  C("ovule 1, anatropous", ovules, "ovules | description"),
  C("Fruit a drupe", k("fruit_type", "drupe", "drupe")),
  C(
    "receptacle swollen, fleshy",
    k(
      "dispersal_appendage",
      "fleshy_receptacle",
      "receptacle",
      note = "The source does not name a disperser (question 1)."
    )
  )
)

latifolius <- taxon(
  "Exocarpos latifolius",
  "species",
  region = region,
  P(260),
  C(
    "Tree to 10 m tall, 20 cm diameter",
    k("plant_growth_form", "tree", "tree"),
    v("plant_height", "to 10 m"),
    v(
      "stem_diameter",
      "to 20 cm",
      note = "Printed after 'to 10 m tall'; read as a maximum."
    )
  ),
  C(
    "Leaves thick-coriaceous, orbicular to ovate, 3--8.5 x 2--7 cm",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_shape", "orbicular ovate", "orbicular ovate"),
    lw("leaf", "3--8.5 x 2--7 cm")
  ),
  C(
    "base broadly attenuate to rounded, margin recurved, apex rounded to emarginate, 3-veined at the base",
    k("leaf_base_shape", "attenuate rounded", "attenuate rounded"),
    k("leaf_margin_posture", "recurved", "revolute"),
    k("leaf_apex_shape", "rounded", "rounded"),
    "leaf apex | shape | emarginate has no level",
    "leaf | venation | 3-veined at the base"
  ),
  C(
    "veins raised on both surfaces, intercostal veins indistinct",
    "veins | surface",
    upper_lower
  ),
  C("petioles 0.3--0.9 cm long", v("petiole_length", "0.3--0.9 cm")),
  C(
    "Inflorescences an axillary spike, 0.5--2.5 cm long, often branched, tomentose",
    k("inflorescence_type", "axillary spike", "axillary spike"),
    v("inflorescence_length", "0.5--2.5 cm"),
    "inflorescence | branching",
    "inflorescence | indumentum"
  ),
  C(
    "Flowers tiny; perianth lobes 5, broadly triangular-ovate, hairy",
    n("flower_perianth_merism", "5", note = lobes_as_merism),
    "flower | size | tiny",
    "perianth lobes | shape",
    "perianth lobes | indumentum"
  ),
  C(
    "Fruit globose, scurfy, c. 0.8 x 0.7 cm",
    k("fruit_shape", "globose", "globoid"),
    lw("fruit", "c. 0.8 x 0.7 cm"),
    "fruit | surface | scurfy"
  ),
  C(
    "receptacle obovoid, 0.4--0.7 cm long",
    "receptacle | shape | in fruit",
    "receptacle | size | in fruit"
  )
)

scleropyrum <- taxon(
  "Scleropyrum",
  "genus",
  P(260),
  C(
    "Small to medium-sized trees",
    k("plant_growth_form", "trees", "tree")
  ),
  C(
    "bole spiny",
    k("plant_physical_defence_structures", "spiny", "spine", em = bole)
  ),
  C("Leaves spiral", k("leaf_arrangement", "spiral", "spiral")),
  C(
    "Inflorescence an erect or hanging spike at leafless nodes on twigs or on the bole",
    k("inflorescence_type", "spike", "spike"),
    "inflorescence | description | erect or hanging",
    "inflorescence | arrangement | leafless nodes of twigs, or the bole"
  ),
  C(
    "Perianth 5-lobed",
    n("flower_perianth_merism", "5", note = lobes_as_merism)
  ),
  C("disc annular", "disc | shape"),
  C(
    "stamens 5, inserted at the base of perianth lobes, filaments short",
    n("flower_fertile_stamens_count", "5"),
    "stamens | arrangement",
    "filament | size"
  ),
  C(
    "ovary inferior, ovules 3",
    k("flower_ovary_position", "inferior", "inferior"),
    ovules
  ),
  C("style short and thick, stigma peltate", "style | size", "stigma | shape"),
  C(
    "Fruit a drupe, ovoid or pear-shaped, stony, without swollen receptacle",
    k("fruit_type", "drupe", "drupe"),
    k("fruit_shape", "ovoid pear-shaped", "ovoid obovoid"),
    "fruit | texture | stony",
    "receptacle | description | not swollen"
  )
)

wallichianum <- taxon(
  "Scleropyrum wallichianum",
  "species",
  region = region,
  P(262),
  C(
    "Small tree to 15 m tall, 10 cm diameter",
    k("plant_growth_form", "tree", "tree"),
    v("plant_height", "to 15 m"),
    v(
      "stem_diameter",
      "to 10 cm",
      note = "Printed after 'to 15 m tall'; read as a maximum."
    )
  ),
  C(
    "spines on bole to 8 cm long",
    k("plant_physical_defence_structures", "spines", "spine", em = bole),
    "spines | size"
  ),
  C(
    "Bark greyish brown, smooth to finely fissured",
    k("bark_colour", "greyish_brown", "grey brown"),
    k("bark_texture", "smooth fissured", "smooth furrowed")
  ),
  C(
    "inner bark brown. Sapwood yellow to white, hard",
    "inner bark | colour",
    "sapwood | colour",
    "sapwood | texture"
  ),
  C(
    "Leaves spirally arranged to alternate, often drying green, coriaceous",
    k("leaf_arrangement", "spirally", "spiral"),
    k("leaf_phyllotaxis", "alternate", "alternate"),
    k("leaf_constitution", "coriaceous", "coriaceous"),
    "leaf | colour | dried"
  ),
  C(
    "oblong-ovate to broadly elliptic, 9--26 x 4--13 cm",
    k(
      "leaf_shape",
      "oblong-ovate broadly_elliptic",
      "oblong ovate widely_elliptical"
    ),
    lw("leaf", "9--26 x 4--13 cm")
  ),
  C(
    "base broadly rounded or cuneate, margin recurved when dry, apex acute",
    k("leaf_base_shape", "rounded cuneate", "rounded cuneate"),
    k("leaf_apex_shape", "acute", "acute"),
    "leaf margin | description | recurved when dry"
  ),
  C("midrib sunken on the upper surface", midrib),
  C(
    "lateral veins 3--5 pairs, very distant, looping away from the margin",
    veins
  ),
  C(
    "intercostal veins forming an open network, raised on both surfaces, more prominent on the lower surface",
    upper_lower
  ),
  C("petioles to 1 cm long", v("petiole_length", "to 1 cm")),
  C(
    "Inflorescences 0.5--8 cm long, covered with appressed velvety hairs",
    v("inflorescence_length", "0.5--8 cm"),
    "inflorescence | indumentum"
  ),
  C("bracts triangular", "bract | shape"),
  C("perianth lobes hairy outside", "perianth lobes | indumentum"),
  C("disc 5-lobed", "disc | division"),
  C(
    "Infructescence axis 15--30 cm long, stout, on drying finely grooved, scarred by fallen flower stalks",
    "infructescence axis | size",
    "infructescence axis | surface"
  ),
  C(
    "Fruit a drupe, ovoid, 1.5--3 x 0.8--2 cm",
    k("fruit_type", "drupe", "drupe"),
    k("fruit_shape", "ovoid", "ovoid"),
    lw("fruit", "1.5--3 x 0.8--2 cm")
  ),
  C("stalk stout, c. 2.5 cm long", "fruit stalk | size"),
  C(
    "perianth lobes sometimes persistent",
    "perianth lobes | persistence | in fruit"
  )
)

own <- bind_rows(
  family,
  phacellaria,
  dendrotrophe,
  dendromyza,
  exocarpos,
  latifolius,
  scleropyrum,
  wallichianum
)
only_annotated <- paste(
  "Annotated only in the key to genera (p. 258), no detailed treatment; %s.",
  "Species named there: %s."
)
habit <- "only the habit is scored, at genus rank"
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(
      block %in% c("Phacellaria", "Dendrotrophe", "Dendromyza"),
      "key annotation",
      "accepted"
    ),
    flag = case_when(
      block == "Phacellaria" ~ sprintf(
        only_annotated,
        paste(
          "nothing is scored: the only habit ('Climbers or hemiparasitic",
          "shrubs, sometimes epiphytic', p. 257) is a key lead shared by",
          "three genera"
        ),
        "P. malayana"
      ),
      block == "Dendrotrophe" ~ sprintf(only_annotated, habit, "none"),
      block == "Dendromyza" ~ sprintf(
        only_annotated,
        habit,
        "D. reinwardtiana"
      )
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
