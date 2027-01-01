# Saunders_1995: Illiciaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 227-231.
#
# Input:   the clauses typed below from the text layer of Illiciaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Saunders_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Saunders_1995"
page_offset <- 220L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
outermost <- "outermost tepals"
largest <- "largest tepals"
innermost <- "innermost tepals"
petiole_groove <- "petiole | shape | grooved"
whole_plant <- "Whole plant stated as glabrous (question 3)."
midrib <- function(raw) {
  C(raw, "midrib | surface", "lateral veins | count")
}

illicium <- taxon(
  "Illicium",
  "genus",
  P(227),
  C("Shrubs or small to medium-sized trees", k("plant_growth_form")),
  C("evergreen", k("leaf_phenology")),
  C(
    "glabrous",
    k("stem_hairs", "glabrous", "glabrous", note = whole_plant),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", note = whole_plant)
  ),
  C(
    "aromatic with scattered ethereal oil cells",
    "plant | glands | oil cells, aromatic"
  ),
  C(
    "Leaves simple, entire, alternate",
    k("leaf_compoundness"),
    k("leaf_margin"),
    k("leaf_phyllotaxis")
  ),
  C(
    "often clustered to give appearance of whorls of 3--6 at distal nodes",
    k("leaf_arrangement", "clustered", "clustered", q = "often"),
    "leaf | arrangement | false whorls"
  ),
  C("exstipulate", k("leaf_stipule_presence")),
  C("petioles with groove on adaxial surface", petiole_groove),
  C("lamina papery to leathery", k("leaf_constitution")),
  C("venation pinnate", "leaf | venation"),
  C(
    "base generally attenuate, decurrent, apex generally acuminate",
    k("leaf_base_shape", "attenuate", "attenuate", q = "generally"),
    k("leaf_apex_shape", "acuminate", "acuminate", q = "generally"),
    "leaf | base | decurrent"
  ),
  C(
    "Flowers solitary or in clusters of 2--3, mostly axillary, sometimes borne on the stem",
    k("inflorescence_type", "solitary", "solitary"),
    k("inflorescence_type", "axillary", "axillary", q = "mostly"),
    "flowers | count | in a cluster",
    "flowers | arrangement | on the stem"
  ),
  C(
    "bisexual, regular",
    k("flower_structural_sex_type"),
    k("flower_perianth_symmetry")
  ),
  C(
    "perianth not differentiated into sepals and petals, parts numerous (7--33)",
    k(
      "flower_perianth_differentiation",
      "not differentiated",
      "undifferentiated"
    ),
    n("flower_perianth_parts_count", "7--33")
  ),
  C(
    "free",
    k("flower_perianth_fusion_categorical", "free", "perianth_parts_unfused")
  ),
  C("overlapping", "perianth | arrangement | aestivation"),
  C("spirally arranged", k("flower_perianth_phyllotaxis", "spiral", "spiral")),
  C("white, cream, pink, red or purplish", k("flower_colour")),
  C(
    "androecium of (4--) numerous (up to c. 50) stamens, spirally arranged in one to several series, filaments short, thick",
    n(
      "flower_fertile_stamens_count",
      "4--50",
      note = "Printed '(4--) numerous (up to c. 50)'."
    ),
    k("flower_androecium_structural_phyllotaxis", "spiral", "spiral"),
    "stamens | arrangement | series",
    "filaments | size"
  ),
  C(
    "anthers basifixed, introrse-lateral, dehiscing by longitudinal slits",
    k("flower_anther_attachment"),
    k("flower_anther_orientation", "introrse lateral", "introrse latrorse"),
    k("flower_anther_dehiscence")
  ),
  C(
    "gynoecium of (5--)7--15(--21), free, superior carpels, arranged in a single whorl, obliquely attached to receptacle",
    n("flower_structural_carpels_count", "(5--)7--15(--21)"),
    k("flower_ovary_position", "superior", "superior"),
    k("flower_gynoecium_phyllotaxis", "single_whorl", "one_whorl"),
    "carpels | fusion | free"
  ),
  C(
    "carpel unilocular, with single, near-basal, anatropous, bitegmic (with 2 layers of integument), crassinucellar (with a thick nucellus) ovule",
    n("flower_ovules_per_functional_carpel_count", "1"),
    "ovules | description | position, integuments and nucellus"
  ),
  C("stigma dry, nonpapillate, decurrent", "stigma | surface"),
  P(229),
  C(
    "Fruits of single-seeded follicles, star-shaped",
    k("fruit_type"),
    n("seeds_per_fruit", "1", em = "follicle"),
    "fruit | shape | star-shaped has no level"
  ),
  C(
    "green (ripening red)",
    k("fruit_colour", "red", "red", note = "Green before ripening.")
  ),
  C(
    "splitting along ventral edge of each segment when ripe",
    k("fruit_dehiscence", "splitting", "dehiscent")
  ),
  C(
    "Seeds solitary in each segment, glossy, brown, with copious oily endosperm",
    k("seed_surface_reflectivity", "glossy", "shiny"),
    k("seed_colour"),
    "seed | description | endosperm"
  ),
  S("Ecology"),
  # Genus rank only, never copied to the species: the same sentence says it
  # "has not been demonstrated in the Bornean species" (question 4).
  C(
    "A system of ballistic seed dispersal (autochory) is apparent in the genus (Roberts & Haynes, Pl. Syst. Evol. 143 (1983) 227), although its efficacy has not been demonstrated in the Bornean species",
    k("dispersal_syndrome", "ballistic", "ballistic"),
    src = "Roberts_1983"
  )
)

kinabaluense <- taxon(
  "Illicium kinabaluense",
  "species",
  region = region,
  P(230),
  C(
    "Small tree, to 15 m tall, 45 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 15 m"),
    v("stem_diameter", "to 45 cm")
  ),
  C(
    "Leaves clustered in \"pseudowhorls\" of up to 6 leaves",
    k("leaf_arrangement", "clustered", "clustered"),
    "leaf | count | in a false whorl"
  ),
  C(
    "lamina elliptic, c. (5--)6--7.5(--11) x (1.5--)2--3(--4) cm",
    k("leaf_shape"),
    lw("leaf", "(5--)6--7.5(--11) x (1.5--)2--3(--4) cm")
  ),
  C(
    "base attenuate, margins slightly revolute, apex (short-)acuminate",
    k("leaf_base_shape", "attenuate", "attenuate"),
    k("leaf_margin_posture", "revolute", "revolute"),
    k("leaf_apex_shape", "acuminate", "acuminate")
  ),
  midrib(
    "midrib slightly impressed above and prominent below; lateral veins 5--8 per side"
  ),
  C(
    "petioles 9--17 mm long, grooved on adaxial surface",
    v("petiole_length", "9--17 mm"),
    petiole_groove
  ),
  C(
    "Flowers axillary or subterminal, generally solitary",
    k("inflorescence_type", "axillary subterminal", "axillary terminal"),
    k("inflorescence_type", "solitary", "solitary", q = "generally")
  ),
  C("pedicels 10--20 mm long at anthesis", v("pedicel_length", "10--20 mm")),
  C(
    "perianth parts 8--10, pink, red or purplish",
    n("flower_perianth_parts_count", "8--10"),
    k("flower_colour")
  ),
  C(
    "outermost ones 4.5--6 x 3--3.5 mm",
    lw("flower_tepal", "4.5--6 x 3--3.5 mm", em = outermost)
  ),
  C(
    "largest 4--7 x 3--5 mm",
    lw("flower_tepal", "4--7 x 3--5 mm", em = largest)
  ),
  C(
    "innermost 3.5--5 x 2 mm",
    lw("flower_tepal", "3.5--5 x 2 mm", em = innermost)
  ),
  C(
    "androecium of 7--8 stamens, uniseriate, stamens 1.7--2.5 mm long",
    n("flower_fertile_stamens_count", "7--8"),
    n("flower_androecium_structural_whorls_count", "1"),
    v("flower_stamen_length", "1.7--2.5 mm")
  ),
  C(
    "gynoecium of 8 carpels, carpels 1.6--2 mm long",
    n("flower_structural_carpels_count", "8"),
    v("flower_carpel_length", "1.6--2 mm")
  )
)

stapfii <- taxon(
  "Illicium stapfii",
  "species",
  region = region,
  P(230),
  C(
    "Medium-sized tree, to 25 m tall, 80 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 25 m"),
    v("stem_diameter", "to 80 cm")
  ),
  C(
    "Leaves clustered in \"pseudowhorls\" of up to 6 leaves",
    k("leaf_arrangement", "clustered", "clustered"),
    "leaf | count | in a false whorl"
  ),
  C(
    "lamina elliptic, (6--)10--11.5(--16.5) x (2--)4--5(--8.5) cm",
    k("leaf_shape"),
    lw("leaf", "(6--)10--11.5(--16.5) x (2--)4--5(--8.5) cm")
  ),
  C(
    "base obtuse to attenuate, margins markedly revolute, apex (short-) acuminate, acute or obtuse",
    k("leaf_base_shape", "obtuse attenuate", "obtuse attenuate"),
    k("leaf_margin_posture", "revolute", "revolute"),
    k("leaf_apex_shape", "acuminate acute obtuse", "acuminate acute obtuse")
  ),
  midrib(
    "midrib markedly impressed above and prominent below; lateral veins 5--12 per side"
  ),
  C(
    "petioles 10--35 mm long, grooved on adaxial surface",
    v("petiole_length", "10--35 mm"),
    petiole_groove
  ),
  C(
    "Flowers axillary or subterminal, occasionally borne on the bare branches, solitary",
    k(
      "inflorescence_type",
      "axillary subterminal solitary",
      "axillary terminal solitary"
    ),
    "flowers | arrangement | on bare branches"
  ),
  C("pedicels up to 40 mm long at anthesis", v("pedicel_length", "to 40 mm")),
  C(
    "perianth parts 9--15, pink, red or purplish",
    n("flower_perianth_parts_count", "9--15"),
    k("flower_colour")
  ),
  C(
    "outermost ones 5--8.5 x 4--5 mm",
    lw("flower_tepal", "5--8.5 x 4--5 mm", em = outermost)
  ),
  C(
    "largest 5--9.5 x 3.5--6 mm",
    lw("flower_tepal", "5--9.5 x 3.5--6 mm", em = largest)
  ),
  C(
    "innermost (3.5--)7--7.5 x 2.5--4.5 mm",
    lw("flower_tepal", "(3.5--)7--7.5 x 2.5--4.5 mm", em = innermost)
  ),
  C(
    "androecium of 9--14(--20) stamens, uniseriate, stamens 2--3.5 mm long",
    n("flower_fertile_stamens_count", "9--14(--20)"),
    n("flower_androecium_structural_whorls_count", "1"),
    v("flower_stamen_length", "2--3.5 mm")
  ),
  C(
    "gynoecium of 8--13 carpels, carpels 2--5 mm long",
    n("flower_structural_carpels_count", "8--13"),
    v("flower_carpel_length", "2--5 mm")
  )
)

own <- bind_rows(illicium, kinabaluense, stapfii)
flags <- tribble(
  ~block                                      ,
  ~rank                                       ,
  ~flag                                       ,
  "Illiciaceae"                               ,
  "family"                                    ,
  "Monogeneric family: no family description" ,
  "Illicium"                                  ,
  "genus"                                     ,
  NA                                          ,
  "Illicium kinabaluense"                     ,
  "species"                                   ,
  NA                                          ,
  "Illicium stapfii"                          ,
  "species"                                   ,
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
# The ballistic dispersal is stated for the genus, but "has not been
# demonstrated in the Bornean species" (p. 229): it stays at genus rank.
copied <- filter(copied, trait != "dispersal_syndrome")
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
