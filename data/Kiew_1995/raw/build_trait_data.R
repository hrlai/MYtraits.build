# Kiew_1995: Styracaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 463-465.
#
# Input:   the clauses typed below from the text layer of Styracaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Kiew_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Kiew_1995"
page_offset <- 456L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
inner_bark <- function(raw) C(raw, "inner bark | colour", "bark | sap")
veins <- function(raw) C(raw, "lateral veins | count")
calyx <- function(raw) C(raw, "calyx | description")
carpels <- function(raw, x, note = NA) {
  C(raw, n("flower_structural_carpels_count", x, note = note))
}
months <- function(trait, x, q = NULL) {
  \(raw) flora_row(trait, x, flora_calendar(x), raw = raw) |> set_q(q)
}
green_only <- "Only colour printed; ripeness not stated."

family <- taxon(
  "Styracaceae",
  "family",
  P(463),
  C("Trees or shrubs", k("plant_growth_form")),
  C(
    "Leaves simple, spirally arranged or pseudo-alternate, margin entire or toothed",
    k("leaf_compoundness"),
    k("leaf_arrangement"),
    k("leaf_margin"),
    "leaf | arrangement | pseudo-alternate"
  ),
  C(
    "mostly with stellate or lepidote indumentum",
    "leaf | indumentum | stellate hairs or scales"
  ),
  C(
    "without stipules",
    k("leaf_stipule_presence", "without_stipules", "stipule_absent")
  ),
  C(
    "Inflorescences racemes or panicles, axillary or terminal",
    k("inflorescence_type")
  ),
  C("Flowers regular", k("flower_perianth_symmetry")),
  calyx(
    "calyx tubular more or less adnate to the ovary, lobes if present valvate"
  ),
  C(
    "corolla mostly joined into a basal tube (rarely of free petals)",
    k("flower_petal_fusion", "joined", "connate", q = "mostly"),
    k("flower_petal_fusion", "free", "free", q = "rarely")
  ),
  C(
    "lobes 4--7, valvate or imbricate",
    n("flower_perianth_merism", "4--7"),
    "petals | arrangement | aestivation"
  ),
  C(
    "stamens equal and alternate or double the number of petals",
    "stamens | count | relative to petals"
  ),
  C(
    "mostly adnate to the tube",
    k("flower_filament_fusion_categorical", "adnate", "adnate", q = "mostly")
  ),
  C(
    "ovary superior (rarely semi-inferior)",
    k("flower_ovary_position", "superior", "superior", q = "usually"),
    "ovary | position | semi-inferior"
  ),
  carpels("3--5-celled", "3--5"),
  C(
    "style 1, stigma punctiform to 3--5-lobed",
    "style | count",
    "stigma | shape"
  ),
  C(
    "Fruits capsules (rarely berries), dehiscent or not",
    k("fruit_type", "capsules", "capsule", q = "usually"),
    k("fruit_type", "berries", "berry", q = "rarely"),
    "fruit | dehiscence | dehiscent or not"
  ),
  C(
    "pericarp often thick and woody or corky, calyx persistent",
    "pericarp | texture",
    "calyx | persistence"
  ),
  C(
    "Seeds 1 to many per locule, with endosperm",
    "seed | count",
    "seed | description | endosperm"
  )
)

bruinsmia <- taxon(
  "Bruinsmia",
  "genus",
  P(463),
  C(
    "Glabrate trees with flattened-angular twigs",
    k("plant_growth_form"),
    k("stem_shape", em = "twigs"),
    "plant | indumentum | glabrate, organ not named"
  ),
  C("Leaf margin entire to coarsely crenate", k("leaf_margin")),
  C(
    "Inflorescences compound, dichotomous, terminal or axillary panicles",
    k("inflorescence_type"),
    "inflorescence | branching"
  ),
  # The page break splits the clause.
  C("pedicels articulated", "pedicel | description | articulation"),
  P(465),
  C("at apex", "pedicel | description | articulation"),
  C("Flowers dull green or white", k("flower_colour")),
  C(
    "corolla-lobes free without a staminal tube",
    petal_fusion("free", "free"),
    "stamens | description | no staminal tube"
  ),
  C("ovary glabrous", "ovary | indumentum"),
  carpels("3--5(--6)-loculed", "3--5(--6)"),
  C("Fruits fleshy, indehiscent", k("fruit_fleshiness"), k("fruit_dehiscence")),
  C("style base persistent", "style | persistence"),
  C("Seeds minute, 1--many per locule", "seed | size", "seed | count")
)

styracoides <- taxon(
  "Bruinsmia styracoides",
  "species",
  region = region,
  P(465),
  C(
    "Tree to 45 m tall and 30--200 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 45 m"),
    v("stem_diameter", "30--200 cm")
  ),
  C("clear bole 23 m", "bole | size | clear bole"),
  C("crown large and spreading", k("plant_canopy_form"), "crown | size"),
  C("flowering at 5 m", "plant | size | height at first flowering"),
  C(
    "trees over 25 m with buttresses c. 65--100 cm high, 5--7 cm thick and 65--80 cm out",
    k("stem_base_form", note = "Stated for trees over 25 m tall."),
    "buttresses | size"
  ),
  C("Bark smooth becoming slightly fissured with age", k("bark_texture")),
  C("grey to grey-brown", k("bark_colour")),
  inner_bark(
    "inner bark soft and stringy, pale brown becoming reddish brown on exposure with a jelly-like exudate that reddens on exposure"
  ),
  C("Sapwood white", "sapwood | colour"),
  C("Twigs flattened-angular at nodes", k("stem_shape", em = "twigs")),
  C(
    "Indumentum of young twigs, lower leaf surface and panicle dense, comprising stellate hairs, persisting only on inflorescences",
    "twigs | indumentum | young only",
    "leaf | indumentum | young only",
    "inflorescence | indumentum"
  ),
  C(
    "Leaves ovate to oblong, 7.5--19 x 3--10 cm, chartaceous",
    k("leaf_shape"),
    lw("leaf", "7.5--19 x 3--10 cm"),
    k("leaf_constitution")
  ),
  C("base usually rounded", k("leaf_base_shape")),
  C("margin serrate", k("leaf_margin")),
  C("apex acute to acuminate", k("leaf_apex_shape")),
  veins("lateral veins 6--10 pairs"),
  C(
    "stalk grooved, 0.5--1.5 cm long",
    v("petiole_length", "0.5--1.5 cm"),
    "petiole | shape"
  ),
  C(
    "Panicles terminal and 4.5--25 cm long or axillary and 2.5--7 cm long",
    k("inflorescence_type"),
    v("inflorescence_length", "4.5--25 cm", em = "terminal inflorescence"),
    v("inflorescence_length", "2.5--7 cm", em = "axillary inflorescence")
  ),
  C("with dense yellow-brown pubescence", "inflorescence | indumentum"),
  C(
    "pedicels c. 1 mm, lengthening to 2--3 mm in fruit, articulated",
    v("pedicel_length", "c. 1 mm"),
    "pedicel | size | in fruit",
    "pedicel | description | articulation"
  ),
  C(
    "bracteoles narrow, 1--2.5 mm long",
    v("flower_bracteole_length", "1--2.5 mm"),
    "bracteoles | shape"
  ),
  calyx(
    "Flowers: calyx broadly cup-shaped, entire or shortly 5-toothed, 1.2--3 mm long and 5 mm wide"
  ),
  C(
    "corolla lobes 5(--6), free",
    n("flower_perianth_merism", "5(--6)"),
    petal_fusion("free", "free")
  ),
  C(
    "ovate-oblong, 9--10 x 4--4.5 mm, imbricate",
    petal_shape("ovate oblong"),
    lw("flower_petal", "9--10 x 4--4.5 mm"),
    "petals | arrangement | aestivation"
  ),
  C("pale yellow", k("flower_colour")),
  C("silvery hairy on both sides", "petals | indumentum"),
  C(
    "stamens yellow-orange, 10(--12)",
    n("flower_fertile_stamens_count", "10(--12)"),
    "stamens | colour"
  ),
  C(
    "5 longer (6--6.5 mm) alternate",
    v("flower_stamen_length", "6--6.5 mm", em = "longer stamens"),
    "stamens | arrangement"
  ),
  C(
    "5 shorter (5--5.5 mm) epipetalous",
    v("flower_stamen_length", "5--5.5 mm", em = "shorter stamens"),
    "stamens | arrangement | epipetalous"
  ),
  C(
    "or 10 subequal (3.5--4 mm)",
    v("flower_stamen_length", "3.5--4 mm", em = "subequal stamens")
  ),
  C(
    "joined to the base of corolla",
    filament_fusion("joined", "adnate")
  ),
  C("ovary 2--3 x 2.5--3.5 mm", lw("flower_ovary", "2--3 x 2.5--3.5 mm")),
  carpels(
    "imperfectly 5(--6)-locular",
    "5(--6)",
    note = "From an imperfectly locular ovary (question 1)."
  ),
  C("style 3--7 mm long", v("flower_style_length", "3--7 mm")),
  C("stigma capitate", "stigma | shape"),
  C("ovules many", "ovules | count"),
  C("Fruits dark green", k("fruit_colour", note = green_only)),
  C("on dish-like calyx 7 mm wide", "fruit | description | calyx"),
  C(
    "globular to pear-shaped, 6--10 x 6--9 mm",
    k("fruit_shape"),
    lw("fruit", "6--10 x 6--9 mm")
  ),
  C(
    "attenuated to persistent style base 0.7--6 mm long",
    "fruit | description | style base"
  ),
  C(
    "fruit-wall indehiscent, thick and pulpy",
    k("fruit_dehiscence"),
    k("fruit_fleshiness")
  ),
  C(
    "Seeds many per locule, c. 1.5 mm long, black",
    v("seed_length", "c. 1.5 mm"),
    k("seed_colour"),
    "seed | count"
  ),
  C(
    "4-angular and very finely corrugated",
    "seed | shape | 4-angular has no level",
    "seed | surface | corrugated has no level"
  ),
  S("Ecology"),
  C(
    "Most flowering and fruiting occurs between May and November",
    months("flowering_time", "between May and November", q = "most"),
    months("fruiting_time", "between May and November", q = "most")
  ),
  C(
    "buds and mature fruits develop simultaneously",
    "flower | phenology | buds together with mature fruits"
  )
)

own <- bind_rows(family, bruinsmia, styracoides)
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
# "Spirally arranged or pseudo-alternate" (p. 463) is an alternative, so it is
# not copied.
copied <- filter(copied, trait != "leaf_arrangement")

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
