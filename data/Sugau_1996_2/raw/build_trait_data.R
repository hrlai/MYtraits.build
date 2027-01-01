# Sugau_1996_2: Chloranthaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 129-133.
#
# Input:   the clauses typed below from the text layer of Chloranthaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Sugau_1996_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Sugau_1996_2"
page_offset <- 122L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
male <- "male flower"
female <- "female flower"
glabrous_parts <- "all_parts_glabrous"
veins <- "lateral veins | description"
# Three genera are described only in annotations to the key to genera. Only
# the habit is scored, at genus rank.
annotated <- function(name, page, ...) {
  taxon(name, "genus", P(page), S("Key to genera (annotation)"), ...)
}
annotation <- "section | text | key annotation; only the habit is scored"

family <- taxon(
  "Chloranthaceae",
  "family",
  P(129),
  C(
    "Monoecious or dioecious herbs, shrubs or trees",
    k("sex_type", "monoecious dioecious", "monoecious dioecious"),
    k("plant_growth_form", "herbs shrubs trees", "herb shrub tree")
  ),
  C("tissues typically aromatic", "plant | description | aromatic"),
  C(
    "Nodes of stem and branch typically conspicuously swollen",
    "stem | shape | swollen nodes"
  ),
  C(
    "Leaves simple, decussate or sometimes clustered together in pseudowhorls",
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_arrangement", "decussate", "decussate", q = "usually"),
    k("leaf_arrangement", "clustered", "clustered", q = "sometimes")
  ),
  C(
    "blade pinnately veined, serrate or dentate, the teeth often thickened at the tips",
    "leaf | venation",
    k("leaf_margin", "serrate dentate", "toothed_serrate toothed_dentate")
  ),
  C(
    "petioles often connected by an interpetiolar ridge at the base or joined into a distinct sheath",
    "petiole | description | joined at the base"
  ),
  C(
    "Inflorescences spicate, paniculate, or capitate, axillary or terminal, unisexual or bisexual",
    k(
      "inflorescence_type",
      "spicate paniculate capitate axillary terminal",
      "spike panicle head axillary terminal"
    ),
    "inflorescence | sex"
  ),
  C(
    "Flowers without sepals and petals",
    "perianth | presence | sepals and petals absent"
  ),
  C(
    "male flowers with or without bract, stamens 1--3 or numerous (Hedyosmum) and organised in a cone-like structure",
    n(
      "flower_fertile_stamens_count",
      "1 or more",
      em = male,
      note = "1 to 3, or numerous in Hedyosmum."
    ),
    "bract | presence"
  ),
  C(
    "female flowers exposed or enclosed by a cup-shaped bract, with a perianth-like structure attached to the ovary",
    "female flower | description"
  ),
  C(
    "ovary usually inferior, 1-locular, ovules solitary, orthotropous, pendulous, with two-layered integuments and thick nucellus",
    k(
      "flower_ovary_position",
      "inferior",
      "inferior",
      em = female,
      q = "usually"
    ),
    n("flower_structural_carpels_count", "1", em = female),
    n("flower_ovules_per_functional_carpel_count", "1", em = female),
    "ovules | description"
  ),
  C(
    "style short or absent, stigmas truncate, 2-lipped, depressed subcapitate, or rarely linear or clavate",
    "style | size",
    "stigma | shape"
  ),
  C(
    "bisexual flowers with an anther-bearing structure attached to one side of the ovary",
    "flower | description | bisexual flowers"
  ),
  C(
    "Fruit a fleshy drupe, ovoid, obovoid or globose to ellipsoid, small, free or in a cluster enclosed by the bract",
    k("fruit_constitution", "fleshy", "fleshy"),
    k("fruit_type", "drupe", "drupe"),
    k(
      "fruit_shape",
      "ovoid obovoid globose ellipsoid",
      "ovoid obovoid globoid ellipsoid"
    ),
    "fruit | arrangement"
  ),
  C(
    "endocarp hardened and crustaceous",
    k("fruit_constitution", "hardened", "hard", em = "endocarp")
  ),
  C(
    "Seeds subglobose, without aril",
    k("seed_shape", "subglobose", "globoid"),
    "seed | description | no aril"
  ),
  C(
    "embryo minute, cotyledons variable or scarcely developed",
    "seed | description | embryo"
  ),
  C("endosperm copious, oily or not", "seed | description | endosperm"),
  S("Ecology"),
  C(
    "Flowers are pollinated by wind or insects",
    k("pollination_syndrome", "wind insects", "wind insect")
  ),
  C(
    "fruits and seeds are dispersed by birds",
    k("dispersers", "birds", "birds")
  )
)

hedyosmum <- annotated(
  "Hedyosmum",
  130,
  C(
    "Monoecious or dioecious herbs, shrubs or treelets",
    k("plant_growth_form", "herbs shrubs treelets", "herb shrub tree"),
    "plant | sex | key annotation"
  ),
  C(
    "stems smelling of ginger-root when crushed; stipules forming an interpetiolar sheath with comb-like margin. Leaves decussate, chartaceous. Inflorescences unisexual or bisexual, axillary or terminal, sometimes united with the stem near the base. Male flowers in cone-like, solitary or paniculate structures, filaments very short or absent, anthers numerous, 2-locular, locules parallel, opening lengthwise. Female flowers in capitate or paniculate clusters; perianth tube joined to the ovary, limb very short, 3-toothed; style very short or absent, stigmatic at apex, stigmas truncate, rarely linear or clavate, often caducous. Fruits free or in a cluster enclosed by the bracts, ellipsoid, globose or ovoid, often 3-angular, sometimes crowned with persistent perianth-like lobes; pericarp juicy, endocarp hard. Seeds 3-angular, pale yellow.",
    annotation
  )
)

chloranthus <- annotated(
  "Chloranthus",
  130,
  C(
    "Shrubs or treelets",
    k("plant_growth_form", "shrubs treelets", "shrub tree")
  ),
  C(
    "Leaves decussate or sometimes clustered together in pseudowhorls; stipules minute, subulate. Inflorescence a compound spike with opposite branches; bracts tiny, boat-shaped. Flowers: male parts basally attached to the ovary or enveloping it,",
    annotation
  ),
  P(131),
  C(
    "anthers introrse, without filaments, variously arranged; female parts exposed, stigma truncate. Fruits fleshy, usually white; endocarp thin, fibrous. Seeds subglobose, narrowed at base, minutely apiculate.",
    annotation
  )
)

sarcandra <- annotated(
  "Sarcandra",
  131,
  C(
    "Monoecious shrubs or treelets",
    k("plant_growth_form", "shrubs treelets", "shrub tree"),
    "plant | sex | key annotation"
  ),
  C(
    "stems and branches without vessels. Leaves decussate or sometimes clustered in pseudowhorls; stipules minute, subulate, attached to the inconspicuous interpetiolar sheath. Inflorescence a spike-like panicle, terminal or axillary; bracts boat-shaped, inconspicuous. Flowers: male parts attached to one side of the ovary at about a third from the top, anthers introrse, opening lenghtwise; ovary ovoid, style absent, stigma depressed subcapitate. Fruits with succulent pericarp. Seeds ellipsoid, testa membranous.",
    annotation
  )
)

ascarina <- taxon(
  "Ascarina",
  "genus",
  P(131),
  C(
    "Small to medium-sized trees, monoecious or dioecious",
    k("plant_growth_form", "trees", "tree"),
    k("sex_type", "monoecious dioecious", "monoecious dioecious")
  ),
  C(
    "all parts glabrous",
    k("stem_hairs", glabrous_parts, "glabrous"),
    k("leaf_hairs_adult_leaves", glabrous_parts, "glabrous")
  ),
  C(
    "Stipules very small",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    "stipule | size"
  ),
  C(
    "Leaves decussate, mostly elliptic to obovate",
    k("leaf_arrangement", "decussate", "decussate"),
    k(
      "leaf_shape",
      "elliptic obovate",
      "elliptical obovate",
      q = "mostly"
    )
  ),
  C(
    "margins frequently serrate or crenate, teeth often gland-tipped",
    k(
      "leaf_margin",
      "serrate crenate",
      "toothed_serrate toothed_crenate",
      q = "frequently"
    ),
    "leaf | glands"
  ),
  C(
    "lateral veins close together (not more than 10 mm apart) and subparallel for the most part",
    veins
  ),
  C(
    "Inflorescences compound spikes with several spreading branches, bracteate",
    k("inflorescence_type", "spikes", "spike"),
    "inflorescence | branching",
    "bract | presence"
  ),
  C(
    "Flowers: males bracteate, reduced to 1--5 subsessile or sessile anthers, each with 2 parallel linear locules, opening lengthwise",
    n(
      "flower_fertile_stamens_count",
      "1--5",
      em = male,
      note = "Printed as anthers; the species description calls them stamens."
    ),
    k(
      "flower_anther_dehiscence",
      "lengthwise",
      "longitudinal_slit",
      em = male
    ),
    "anthers | shape"
  ),
  C(
    "females consisting of an exposed sessile ovoid-globose ovary, without outer bracts or with 2 often caducous inner bracts (and if the flowers are paired then also with bracteoles)",
    "ovary | shape",
    "bract | count"
  ),
  C(
    "stigmas sessile, truncate or 2-lipped or horseshoe-shaped",
    "stigma | shape"
  ),
  C(
    "Infructescence branches coarse (1--1.5 cm thick)",
    "infructescence | size | printed cm, perhaps mm"
  ),
  C(
    "Fruits ovoid or obovoid, with thin succulent pericarp",
    k("fruit_shape", "ovoid obovoid", "ovoid obovoid"),
    k("fruit_constitution", "succulent", "fleshy")
  ),
  C("epidermis without stomata", "fruit | description | stomata"),
  C(
    "Seeds ovoid, flattened, with smooth testa",
    k("seed_shape", "ovoid_flattened", "ovoid_flattened"),
    k("seed_surface_texture", "smooth", "smooth")
  )
)

philippinensis <- taxon(
  "Ascarina philippinensis",
  "species",
  region = region,
  P(133),
  C(
    "Small to medium-sized tree, to 18 m tall, c. 35 cm diameter",
    k("plant_growth_form", "tree", "tree"),
    v("plant_height", "to 18 m"),
    v("stem_diameter", "c. 35 cm")
  ),
  C(
    "Bark rough, flaky to slightly to distinctly fissured, white to dark reddish brown",
    k("bark_texture", "rough flaky fissured", "rough flaky furrowed"),
    k("bark_colour", "white reddish_brown", "white red brown")
  ),
  C("Twigs easily broken", "stem | description | brittle twigs"),
  C(
    "Stipules linear to ovate-boat-shaped, 1--2.5 mm long, often caducous",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    v("leaf_stipule_length", "1--2.5 mm"),
    "stipule | shape",
    "stipule | persistence"
  ),
  C(
    "leafless internodes often present, with sheaths to 6.5 mm long",
    "stem | description | leafless internodes with sheaths"
  ),
  C(
    "Leaves coriaceous, glossy on the upper side, somewhat paler on the lower side",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_surface_reflectivity", "glossy", "shiny", em = "upper surface"),
    "leaf | colour | paler below"
  ),
  C("4--11 x 2--6 cm", lw("leaf", "4--11 x 2--6 cm")),
  C(
    "base cuneate, margin crenate with thickened teeth, apex acute to shortly cuspidate",
    k("leaf_base_shape", "cuneate", "cuneate"),
    k("leaf_margin", "crenate", "toothed_crenate"),
    k("leaf_apex_shape", "acute", "acute"),
    "leaf apex | shape | cuspidate has no level"
  ),
  C(
    "midrib prominent, finely longitudinally ridged, lateral veins 12--14 pairs, subparallel for the most part, fine and slightly raised on both sides",
    "midrib | surface",
    veins
  ),
  C("petioles 0.5--2 cm long", v("petiole_length", "0.5--2 cm")),
  C(
    "Inflorescences 1.5--2 cm long",
    v("inflorescence_length", "1.5--2 cm")
  ),
  C(
    "bracts ovate, inconspicuous, 1.5--3 x 1--2 mm",
    lw("flower_bract", "1.5--3 x 1--2 mm"),
    "bract | shape"
  ),
  C(
    "Flowers: males whitish or pale greenish yellow, with 2 collateral stamens, anthers 2.5--4 x 1--1.5 mm, the projecting connective subacuminate",
    k(
      "flower_colour",
      "whitish greenish_yellow",
      "white_cream green yellow_orange",
      em = male
    ),
    n("flower_fertile_stamens_count", "2", em = male),
    v("flower_anther_length", "2.5--4 mm", em = male),
    k(
      "flower_anther_connective_extension",
      "projecting_connective",
      "present_general",
      em = male
    ),
    "anthers | size | width"
  ),
  C(
    "females congested, usually separated by not more than 2 mm",
    "female flower | arrangement"
  ),
  C(
    "ovary green",
    k("flower_ovary_colour", "green", "green", em = female)
  ),
  C(
    "Fruits obovoid, 2--3 x 1.5--2 mm, with spicy aroma, turning purple-black when ripe",
    k("fruit_shape", "obovoid", "obovoid"),
    lw("fruit", "2--3 x 1.5--2 mm"),
    k(
      "fruit_colour",
      "purple-black",
      "purple black",
      note = "Colour when ripe."
    ),
    "fruit | description | spicy aroma"
  ),
  C("endocarp pale yellow", "endocarp | colour"),
  C("Seeds 1.5--2 mm long", v("seed_length", "1.5--2 mm")),
  S("Ecology"),
  C(
    "Flowering in June, July and September",
    k(
      "flowering_time",
      "nnnnnyynynnn",
      "nnnnnyynynnn",
      note = "Months as printed."
    )
  ),
  C(
    "fruits ripen in June--August",
    k(
      "fruiting_time",
      "nnnnnyyynnnn",
      "nnnnnyyynnnn",
      note = "Months as printed."
    )
  )
)

own <- bind_rows(
  family,
  hedyosmum,
  chloranthus,
  sarcandra,
  ascarina,
  philippinensis
)
only_annotated <- paste(
  "Annotated only in the key to genera (p. %s), no detailed treatment; only",
  "the habit is scored, at genus rank. Species named there: %s."
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(
      block %in% c("Hedyosmum", "Chloranthus", "Sarcandra"),
      "key annotation",
      "accepted"
    ),
    flag = case_when(
      block == "Hedyosmum" ~ sprintf(only_annotated, "130", "H. orientale"),
      block == "Chloranthus" ~ sprintf(
        only_annotated,
        "130--131",
        "C. erectus"
      ),
      block == "Sarcandra" ~ sprintf(
        only_annotated,
        "131",
        "S. glabra subsp. brachystachys var. brachystachys"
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
