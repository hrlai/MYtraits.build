# Latiff_1996_2: Leeaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 181-187.
#
# Input:   the clauses typed below from the text layer of Leeaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Latiff_1996_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Latiff_1996_2"
page_offset <- 174L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
leaflet <- "leaflet"
leaflet_upper <- "leaflet upper surface"
leaflet_lower <- "leaflet lower surface"
lobe <- "calyx lobe"
petal_lobe <- "corolla lobe"
main_stems <- "stems and main branches"
twigs <- "young twigs"
glands <- "leaflet | glands"
veins <- "lateral veins | description"
rachis <- "leaf rachis | size"
petiolule <- "petiolule | size"
scars <- "stipule scar | description"
infl_hairs <- "inflorescence | indumentum"
infl_branches <- "inflorescence | branching"
staminodial <- "staminodial tube | size"
tube <- "corolla tube | size | with the staminodial lobes"
calyx <- "calyx | size"
calyx_hairs <- "calyx | indumentum"
anther <- "anther | size | width"
# In Leea a false wall is thought to split each carpel, as in Lamiaceae, so
# locules are not counted as carpels (question 2).
locules <- "ovary | division | locules, not carpels"
# One scorer set per repeated clause type.
pinnate <- function(x, clean, note = NA) {
  list(
    k("leaf_compoundness", "pinnate", "compound"),
    k("leaf_lamina_division", x, clean, note = note)
  )
}
no_level_4 <- "4-pinnate has no level."
free_filaments <- function(x) {
  v("flower_filament_length", x, note = "Free part of the filament only.")
}
corolla_lobes <- function(length, width) {
  list(
    v("flower_corolla_lobe_length", length, em = petal_lobe),
    v("flower_petal_width", width, em = petal_lobe)
  )
}
five_white <- list(
  n("flower_perianth_merism", "5"),
  k("flower_colour", "greenish_white", "white_cream")
)
not_spiny <- k(
  "plant_physical_defence_structures",
  "not_spiny",
  "absent",
  em = main_stems
)
stipules <- k("leaf_stipule_presence", "stipules", "stipule_present")

# There is no family description: "A monogeneric family ..." is a statement on
# its relatives (raw/section_text.csv).
leea <- taxon(
  "Leea",
  "genus",
  P(181),
  C(
    "Trees, erect or creeping shrubs, scramblers, or herbaceous plants with woody base",
    k(
      "plant_growth_form",
      "trees shrubs scramblers herbaceous",
      "tree shrub climber herb"
    ),
    k(
      "stem_growth_habit",
      "erect creeping",
      "erect creeping",
      note = "Stated of the shrubs."
    )
  ),
  C(
    "stems with spines or unarmed",
    k(
      "plant_physical_defence_structures",
      "spines unarmed",
      "spine absent",
      em = "stems"
    )
  ),
  C(
    "Leaves compound, 1--3-foliolate or 1--4-pinnate, usually imperfectly pinnate with terminal leaflets",
    k("leaf_compoundness", "compound", "compound"),
    k(
      "leaf_lamina_division",
      "1--3-foliolate 1--4-pinnate",
      "trifoliate pinnately_compound bipinnate tripinnate",
      note = "1-foliolate and 4-pinnate have no level."
    )
  ),
  C(
    "petioles expanded to form a stipular structure surrounding the stem apex",
    "petiole | description | stipular structure"
  ),
  C(
    "stipules narrowly sheathing and subpersistent or large and caducous",
    stipules,
    "stipule | description",
    "stipule | persistence"
  ),
  C(
    "leaflets glabrous or pubescent, lower surface often with pearl-glands, margin serrate or crenate",
    k(
      "leaf_hairs_adult_leaves",
      "glabrous pubescent",
      "glabrous hairy",
      em = leaflet
    ),
    k(
      "leaf_margin",
      "serrate crenate",
      "toothed_serrate toothed_crenate",
      em = leaflet
    ),
    glands
  ),
  C(
    "Inflorescence a cyme, lax or condensed, axillary or seemingly terminal, distinctly stalked",
    k(
      "inflorescence_type",
      "cyme axillary",
      "cyme axillary",
      note = "'Seemingly terminal' not scored."
    ),
    "inflorescence | description | lax or condensed, stalked"
  ),
  C(
    "Flowers bisexual, radially symmetrical, 4--5-merous",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    k(
      "flower_perianth_symmetry",
      "radially_symmetrical",
      "actinomorphic_general"
    ),
    n("flower_perianth_merism", "4--5")
  ),
  C(
    "calyx bell-shaped, lobes triangular",
    "calyx | shape",
    "calyx lobes | shape"
  ),
  C(
    "corolla lobes valvate in bud, apical part of each lobe joined into a keel, reflexed at maturity, basal part joined to each other and to the androecium",
    k(
      "flower_petal_fusion",
      "joined_to_each_other joined_to_the_androecium",
      "connate adnate"
    ),
    "corolla lobes | arrangement",
    "corolla lobes | description"
  ),
  C(
    "staminodial tube consisting of thickened parts representing the filaments and thin parts or sinuses between the filaments, the tube joined to the corolla above the base, but free above and below this point",
    "staminodial tube | description"
  ),
  C(
    "anthers introrse",
    k("flower_anther_orientation", "introrse", "introrse")
  ),
  C(
    "ovary discoid, 4--10-locular, each locule with one ovule",
    locules,
    "ovary | description | one ovule per locule",
    "ovary | shape"
  ),
  C(
    "style short, entire, stigma slightly thickened",
    "style | size",
    "stigma | shape"
  ),
  C(
    "Fruit a berry, depressed subglobose",
    k("fruit_type", "berry", "berry"),
    k("fruit_shape", "subglobose", "globoid")
  ),
  C(
    "Seeds triangular-ovoid in cross-section; endosperm simply ruminate; embryo linear",
    "seed | shape | in cross-section",
    "seed | description | endosperm and embryo"
  ),
  P(182),
  S("Ecology"),
  C(
    "The flowers are pollinated by flies",
    k("pollination_vector_known", "flies", "fly")
  ),
  C(
    "the fruits are dispersed by birds",
    k("dispersers", "birds", "birds")
  )
)

# Two species are described only in the key to species: their one key line and
# the text after the name are scored.
key_lead <- S("Key to Leea species (lead)")
key_annotation <- S("Key to Leea species (annotation)")
range_note <- "section | text | key annotation: range"

amabilis <- taxon(
  "Leea amabilis",
  "species",
  region = region,
  P(182),
  key_lead,
  C("Leaves 1-pinnate", pinnate("1-pinnate", "pinnately_compound")),
  key_annotation,
  C(
    "Treelet to 2 m tall",
    k("plant_growth_form", "treelet", "tree"),
    v("plant_height", "to 2 m")
  ),
  C(
    "Flowers 5-merous, white",
    n("flower_perianth_merism", "5"),
    k("flower_colour", "white", "white_cream")
  ),
  C(
    "Fruits deeply grooved between segments, 18--20 mm in diameter",
    k("fruit_surface_texture", "grooved", "grooved"),
    v("fruit_width", "18--20 mm")
  ),
  C("Uncommon and endemic to Sarawak", range_note)
)

rubra <- taxon(
  "Leea rubra",
  "species",
  region = region,
  P(182),
  key_lead,
  C(
    "Stipules resembling narrow wings, subpersistent, scars long and thin",
    stipules,
    "stipule | shape",
    "stipule | persistence",
    scars
  ),
  C("Leaflets without pearl-glands", glands),
  C("Flowers red", "flower | colour | scored from the text after the name"),
  key_annotation,
  C(
    "Shrub to 3 m tall",
    k("plant_growth_form", "shrub", "shrub"),
    v("plant_height", "to 3 m")
  ),
  C(
    "Leaves 2--4-pinnate",
    pinnate("2--4-pinnate", "bipinnate tripinnate", no_level_4)
  ),
  C("Inflorescences rusty pubescent", infl_hairs),
  C(
    "Flowers 5-merous, bright red",
    n("flower_perianth_merism", "5"),
    k("flower_colour", "red", "red_brown")
  ),
  C(
    "Fruits dark red, c. 8 mm diameter",
    k("fruit_colour", "red", "red"),
    v("fruit_width", "c. 8 mm")
  ),
  C(
    "India, Bangladesh, Myanmar, Thailand, Cambodia, Laos, Vietnam, throughout Malesia and Australia. In Borneo, known only from Sabah.",
    range_note
  )
)

aculeata <- taxon(
  "Leea aculeata",
  "species",
  region = region,
  P(183),
  C(
    "Single-stemmed shrub or small tree to 10 m tall",
    k("plant_growth_form", "shrub tree", "shrub tree"),
    k("stem_branching_form", "single-stemmed", "single_basal_stem"),
    v("plant_height", "to 10 m")
  ),
  C(
    "trunk and main branches with spines",
    k(
      "plant_physical_defence_structures",
      "spines",
      "spine",
      em = "trunk and main branches"
    )
  ),
  C(
    "Stipules forming very narrow wings, c. 2 x 0.5 cm, scars of similar length",
    stipules,
    lw("leaf_stipule", "c. 2 x 0.5 cm"),
    "stipule | shape",
    scars
  ),
  C(
    "Leaves 1-pinnate; rachis 8--15 cm long; petioles 2--6 cm long",
    pinnate("1-pinnate", "pinnately_compound"),
    v("petiole_length", "2--6 cm"),
    rachis
  ),
  C(
    "Leaflets 5--9, glabrous, thin-coriaceous, pearl-glands globose, black",
    n("leaflet_count", "5--9"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = leaflet),
    k("leaf_constitution", "coriaceous", "coriaceous", em = leaflet),
    glands
  ),
  C(
    "elliptic to elliptic-oblong, occasionally ovate to ovate-oblong, 10--18 x 4--7 cm",
    k(
      "leaf_shape",
      "elliptic elliptic-oblong",
      "elliptical oblong",
      em = leaflet,
      q = "usually"
    ),
    k(
      "leaf_shape",
      "ovate ovate-oblong",
      "ovate oblong",
      em = leaflet,
      q = "occasionally"
    ),
    lw("leaflet", "10--18 x 4--7 cm", em = leaflet)
  ),
  C(
    "base rounded to cuneate, margin infrequently serrulate, apex long-acuminate",
    k("leaf_base_shape", "rounded cuneate", "rounded cuneate", em = leaflet),
    k(
      "leaf_margin",
      "serrulate",
      "toothed_serrate",
      em = leaflet,
      q = "infrequently"
    ),
    k("leaf_apex_shape", "acuminate", "acuminate", em = leaflet)
  ),
  C("lateral veins 6--12 pairs", veins),
  C("petiolules to 2 cm long", petiolule),
  C(
    "Inflorescences 8--16 cm long, broad and many-branched, glabrous",
    v("inflorescence_length", "8--16 cm"),
    infl_branches,
    infl_hairs
  ),
  C(
    "bracts triangular, to c. 3 x 2 mm",
    lw("flower_bract", "to 3 x 2 mm"),
    "bract | shape"
  ),
  C(
    "peduncles 2--8 cm long",
    v("inflorescence_peduncle_length", "2--8 cm")
  ),
  C("Flowers 5-merous, greenish white", five_white),
  C(
    "calyx enclosing the corolla, c. 3 x 3 mm, glabrous, lobes c. 2 x 1 mm",
    lw("flower_sepal", "c. 2 x 1 mm", em = lobe),
    calyx,
    calyx_hairs
  ),
  C("corolla tube and staminodial lobes c. 4 mm long", tube),
  C("corolla lobes c. 3 x 2 mm", corolla_lobes("c. 3 mm", "c. 2 mm")),
  C(
    "staminodial tube c. 3.5 mm long, upper free part c. 1.5 mm long, lobes slightly cleft, sinuses shallow, lower free part 1.5--2 mm long, extending downwards to the ovary",
    staminodial
  ),
  C(
    "free part of filaments c. 1 mm long, anthers c. 1 mm across",
    free_filaments("c. 1 mm"),
    anther
  ),
  C(
    "ovary 4--6-locular, style c. 2 mm long",
    locules,
    v("flower_style_length", "c. 2 mm")
  ),
  C(
    "Fruits 10--15 mm diameter, shallowly grooved, blue-black",
    v("fruit_width", "10--15 mm"),
    k("fruit_surface_texture", "grooved", "grooved"),
    k("fruit_colour", "blue-black", "blue black")
  ),
  C(
    "Seeds usually 6, c. 8 x 4 mm",
    n("seeds_per_fruit", "6", q = "usually"),
    lw("seed", "c. 8 x 4 mm")
  )
)

aequata <- taxon(
  "Leea aequata",
  "species",
  region = region,
  P(183),
  C(
    "Shrub, treelet or less frequently small tree to 8 m",
    k("plant_growth_form", "shrub treelet tree", "shrub tree"),
    v("plant_height", "to 8 m")
  ),
  C("stems and main branches not spiny", not_spiny),
  C(
    "young twigs usually densely pubescent",
    k("stem_hairs", "pubescent", "hairy", em = twigs, q = "usually")
  ),
  C(
    "Stipules obovate, c. 4 x 3 cm, sparsely to densely pubescent, caducous, scars broad-triangular, 2--3 cm long",
    stipules,
    lw("leaf_stipule", "c. 4 x 3 cm"),
    "stipule | shape",
    "stipule | indumentum",
    "stipule | persistence",
    scars
  ),
  C(
    "Leaves 2--3-pinnate; rachis 7--20 cm long, petioles 8--14 cm long, usually pubescent",
    pinnate("2--3-pinnate", "bipinnate tripinnate"),
    v("petiole_length", "8--14 cm"),
    rachis,
    "petiole | indumentum"
  ),
  C(
    "Leaflets 5 to numerous, chartaceous, glabrous to",
    n("leaflet_count", "5 or more", note = "'5 to numerous'."),
    k("leaf_constitution", "chartaceous", "chartaceous", em = leaflet),
    "leaflet | indumentum | veins of the upper surface"
  ),
  P(185),
  C(
    "pubescent on the veins above, sparsely to densely pubescent beneath, pearl-glands rounded to disc-shaped, light brown, large and conspicuous",
    k("leaf_hairs_adult_leaves", "pubescent", "hairy", em = leaflet_lower),
    "leaflet | indumentum | veins of the upper surface",
    glands
  ),
  C(
    "ovate to ovate-lanceolate or elliptic to elliptic-lanceolate, 10--20 x 4--6 cm",
    k(
      "leaf_shape",
      "ovate ovate-lanceolate elliptic elliptic-lanceolate",
      "ovate lanceolate elliptical",
      em = leaflet
    ),
    lw("leaflet", "10--20 x 4--6 cm", em = leaflet)
  ),
  C(
    "base cuneate to truncate, sometimes subcordate or asymmetric, margins serrate, apex acuminate to long-acuminate",
    k(
      "leaf_base_shape",
      "cuneate truncate",
      "cuneate truncate",
      em = leaflet,
      q = "usually"
    ),
    k(
      "leaf_base_shape",
      "subcordate asymmetric",
      "cordate oblique",
      em = leaflet,
      q = "sometimes"
    ),
    k("leaf_margin", "serrate", "toothed_serrate", em = leaflet),
    k("leaf_apex_shape", "acuminate", "acuminate", em = leaflet)
  ),
  C("lateral veins 8--12 pairs, usually densely pubescent", veins),
  C(
    "petiolules 5--15 mm long, hairy",
    petiolule,
    "petiolule | indumentum"
  ),
  C(
    "Inflorescences 6--15 cm long, rusty pubescent, covered with large, conspicuous, light brown pearl-glands",
    v("inflorescence_length", "6--15 cm"),
    infl_hairs,
    "inflorescence | glands"
  ),
  C(
    "bracts ovate, c. 6 x 5 mm, conspicuous",
    lw("flower_bract", "c. 6 x 5 mm"),
    "bract | shape"
  ),
  C(
    "peduncles 2--4 cm long, lateral and ultimate branches rather short, sometimes condensed",
    v("inflorescence_peduncle_length", "2--4 cm"),
    infl_branches
  ),
  C("Flowers 5-merous, greenish white", five_white),
  C(
    "calyx c. 4 x 4 mm, glabrous to densely pubescent, usually with pearl-glands, lobes c. 1 x 2 mm",
    lw("flower_sepal", "c. 1 x 2 mm", em = lobe),
    calyx,
    calyx_hairs,
    "calyx | glands"
  ),
  C("corolla tube and staminodial lobes c. 2 mm long", tube),
  C("corolla lobes c. 2 x 1 mm", corolla_lobes("c. 2 mm", "c. 1 mm")),
  C(
    "staminodial tube 1.5--2 mm long, upper free part c. 1.5 mm long, lobes deeply emarginate, sinuses shallow, to 0.5 mm deep, lower free part 0.2--0.4 mm long",
    staminodial
  ),
  C(
    "free part of filaments c. 1 mm long, anthers c. 1 mm across",
    free_filaments("c. 1 mm"),
    anther
  ),
  C(
    "ovary 4--7-locular, style 1, c. 0.5 mm long",
    locules,
    v("flower_style_length", "c. 0.5 mm"),
    "style | count"
  ),
  C(
    "Fruits 9--12 mm diameter, red",
    v("fruit_width", "9--12 mm"),
    k("fruit_colour", "red", "red")
  ),
  C(
    "Seeds 6, 4--6 mm across",
    n("seeds_per_fruit", "6"),
    v("seed_width", "4--6 mm")
  )
)

angulata <- taxon(
  "Leea angulata",
  "species",
  region = region,
  P(185),
  C(
    "Weak straggler, bushy shrub, or tree to 10 m tall, frequently many-stemmed and suckering",
    k("plant_growth_form", "shrub tree", "shrub tree"),
    k(
      "stem_growth_habit",
      "straggler bushy",
      "sprawling bushy",
      note = "Straggler scored as sprawling (question 3)."
    ),
    v("plant_height", "to 10 m"),
    k(
      "stem_branching_form",
      "many-stemmed",
      "many-stemmed",
      q = "frequently"
    ),
    k(
      "vegetative_reproduction_ability",
      "suckering",
      "vegetative",
      q = "frequently",
      note = "Root or stem suckers not stated."
    )
  ),
  C(
    "trunk, main and ultimate branches with whitish triangular spines",
    k(
      "plant_physical_defence_structures",
      "spines",
      "spine",
      em = "trunk and branches"
    ),
    "spines | shape"
  ),
  C(
    "Bark smooth, inner bark pale",
    k("bark_texture", "smooth", "smooth"),
    "inner bark | colour"
  ),
  C(
    "Stipules forming narrow wings, c. 2 x 2 cm, usually extending the whole length of the petioles, scars narrow",
    stipules,
    lw("leaf_stipule", "c. 2 x 2 cm"),
    "stipule | shape",
    scars
  ),
  C(
    "Leaves 2- or 3--4-pinnate; rachis 14--18 cm long; petioles c. 4--6 cm long",
    pinnate("2- or 3--4-pinnate", "bipinnate tripinnate", no_level_4),
    v("petiole_length", "4--6 cm"),
    rachis
  ),
  C(
    "Leaflets numerous, glabrous, pearl-glands rounded, caducous",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = leaflet),
    "leaflet | count",
    glands
  ),
  C(
    "elliptic to elliptic-lanceolate or ovate to ovate-lanceolate, c. 10 x 4 cm",
    k(
      "leaf_shape",
      "elliptic elliptic-lanceolate ovate ovate-lanceolate",
      "elliptical lanceolate ovate",
      em = leaflet
    ),
    lw("leaflet", "c. 10 x 4 cm", em = leaflet)
  ),
  C(
    "base rounded to cuneate, margin crenate, less frequently shallowly serrate, apex acuminate",
    k("leaf_base_shape", "rounded cuneate", "rounded cuneate", em = leaflet),
    k(
      "leaf_margin",
      "crenate",
      "toothed_crenate",
      em = leaflet,
      q = "usually"
    ),
    k(
      "leaf_margin",
      "serrate",
      "toothed_serrate",
      em = leaflet,
      q = "less frequently"
    ),
    k("leaf_apex_shape", "acuminate", "acuminate", em = leaflet)
  ),
  C(
    "lateral veins 4--8 pairs, often with pubescent domatia, rarely sparsely pubescent along the whole length",
    veins,
    "domatia | presence"
  ),
  C("petiolules to 8 mm long", petiolule),
  C(
    "Inflorescences to 20 cm long, broad, many-branched, pubescent",
    v("inflorescence_length", "to 20 cm"),
    infl_branches,
    infl_hairs
  ),
  C(
    "bracts triangular to narrowly triangular, to c. 3 x 2 mm",
    lw("flower_bract", "to 3 x 2 mm"),
    "bract | shape"
  ),
  C(
    "peduncles 4--7 cm long, main branches long, ultimate branches lax",
    v("inflorescence_peduncle_length", "4--7 cm"),
    infl_branches
  ),
  C("Flowers 5-merous, greenish white", five_white),
  C(
    "calyx c. 2 x 2 mm, pubescent, lobes c. 1 mm long",
    v("flower_sepal_length", "c. 1 mm", em = lobe),
    calyx,
    calyx_hairs
  ),
  C("corolla tube and staminodial lobes c. 4 mm long", tube),
  C("corolla lobes c. 2 x 1 mm", corolla_lobes("c. 2 mm", "c. 1 mm")),
  C(
    "staminodial tube c. 2 mm long, upper free part 1.2--1.5 mm long, lobes obtuse, sinuses shallow, lower free part c. 0.5 mm long",
    staminodial
  ),
  C(
    "free part of filaments c 1.5 mm long, anthers c. 1.5 mm across",
    free_filaments("c. 1.5 mm"),
    anther
  ),
  C(
    "ovary 6-locular, style c. 2 mm long",
    locules,
    v("flower_style_length", "c. 2 mm")
  ),
  C(
    "Fruits 7--10 mm diameter, greyish blue",
    v("fruit_width", "7--10 mm"),
    k("fruit_colour", "greyish_blue", "grey blue")
  ),
  C(
    "Seeds usually 6, c. 5 x 3 mm",
    n("seeds_per_fruit", "6", q = "usually"),
    lw("seed", "c. 5 x 3 mm")
  )
)

guineensis <- taxon(
  "Leea guineensis",
  "species",
  region = region,
  P(186),
  C(
    "Shrub with soft branches, to 5 m tall",
    k("plant_growth_form", "shrub", "shrub"),
    v("plant_height", "to 5 m"),
    "branches | texture"
  ),
  C("stems and main branches not spiny", not_spiny),
  C(
    "Young twigs glabrous, rarely sparsely pubescent",
    k("stem_hairs", "glabrous", "glabrous", em = twigs, q = "usually"),
    k("stem_hairs", "pubescent", "hairy", em = twigs, q = "rarely")
  ),
  C(
    "Stipules obovate, c. 12 mm broad, caducous, glabrous, scars broad-triangular",
    stipules,
    v("leaf_stipule_width", "c. 12 mm"),
    "stipule | shape",
    "stipule | indumentum",
    "stipule | persistence",
    scars
  ),
  C(
    "Leaves 2-pinnate; rachis to 50 cm long; petioles 10--14 cm long",
    pinnate("2-pinnate", "bipinnate"),
    v("petiole_length", "10--14 cm"),
    rachis
  ),
  C(
    "Leaflets numerous, glabrous above, scabrous beneath, pearl-glands small, inconspicuous",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = leaflet_upper),
    "leaflet | count",
    "leaflet | surface | scabrous below",
    glands
  ),
  C(
    "elliptic-lanceolate to broadly elliptic, 8.3--19 x 4.5--10.8 cm",
    k(
      "leaf_shape",
      "elliptic-lanceolate broadly_elliptic",
      "elliptical lanceolate widely_elliptical",
      em = leaflet
    ),
    lw("leaflet", "8.3--19 x 4.5--10.8 cm", em = leaflet)
  ),
  C(
    "base obtuse, margin wavy to finely serrate, apex caudate",
    k("leaf_base_shape", "obtuse", "obtuse", em = leaflet),
    k("leaf_margin_posture", "wavy", "undulate", em = leaflet),
    k("leaf_margin", "serrate", "toothed_serrate", em = leaflet),
    "leaflet apex | shape | caudate has no level"
  ),
  C("lateral veins 10--16 pairs", veins),
  C(
    "Inflorescences 3-forked cymes, c. 15 cm long, very dense, rusty pubescent, glabrescent, covered with small, inconspicuous, caducous pearl-glands",
    k("inflorescence_type", "cymes", "cyme"),
    v("inflorescence_length", "c. 15 cm"),
    infl_branches,
    infl_hairs,
    "inflorescence | glands"
  ),
  C(
    "peduncles c. 3.5 cm long",
    v("inflorescence_peduncle_length", "c. 3.5 cm")
  ),
  C(
    "Flowers 5-merous, reddish orange",
    n("flower_perianth_merism", "5"),
    k("flower_colour", "reddish_orange", "yellow_orange")
  ),
  C(
    "calyx c. 3 x 2 mm, glabrous, lobes c. 1 x 1 mm",
    lw("flower_sepal", "c. 1 x 1 mm", em = lobe),
    calyx,
    calyx_hairs
  ),
  C("corolla tube and staminodial lobes 3--5 mm long", tube),
  C("corolla lobes c. 3 x 2 mm", corolla_lobes("c. 3 mm", "c. 2 mm")),
  C(
    "staminodial tube 2--3 mm long, upper free part 1--2.5 mm long, lobes shallowly retuse, notched or cleft, sinuses shallow",
    staminodial
  ),
  C(
    "free part of filaments c. 1 mm long, anthers c. 1.5 mm across",
    free_filaments("c. 1 mm"),
    anther
  ),
  C(
    "ovary (4--)6(--8)-locular, style 1--2.5 mm long",
    locules,
    v("flower_style_length", "1--2.5 mm")
  ),
  C(
    "Fruits 6-seeded, c. 10 mm diameter",
    n("seeds_per_fruit", "6"),
    v("fruit_width", "c. 10 mm")
  ),
  C("Seeds c. 6 x 5 mm", lw("seed", "c. 6 x 5 mm"))
)

indica <- taxon(
  "Leea indica",
  "species",
  region = region,
  P(186),
  C(
    "Shrub or small tree, to 10 m tall, many- or single-stemmed, frequently stilt-rooted",
    k("plant_growth_form", "shrub tree", "shrub tree"),
    v("plant_height", "to 10 m"),
    k(
      "stem_branching_form",
      "many-stemmed single-stemmed",
      "many-stemmed single_basal_stem"
    ),
    k("root_system_type", "stilt-rooted", "stilt_roots", q = "frequently")
  ),
  C("stems and main branches not spiny", not_spiny),
  C(
    "young twigs glabrous, rarely woolly or rough-hairy or pustulate or papillose",
    k("stem_hairs", "glabrous", "glabrous", em = twigs, q = "usually"),
    k("stem_hairs", "woolly rough-hairy", "hairy", em = twigs, q = "rarely"),
    "twigs | surface | pustulate or papillose"
  ),
  C(
    "Stipules obovate, to 6 x 4 cm, caducous, usually glabrous or sparsely pubescent, rarely densely soft or bristly pubescent, scars broadly triangular, c. 4 cm long",
    stipules,
    lw("leaf_stipule", "to 6 x 4 cm"),
    "stipule | shape",
    "stipule | indumentum",
    "stipule | persistence",
    scars
  ),
  C(
    "Leaves 3-pinnate; rachis 15--30 cm long, glabrous to pubescent, rarely soft or bristly pubescent, or papillose; petioles 8--20 cm long",
    pinnate("3-pinnate", "tripinnate"),
    v("petiole_length", "8--20 cm"),
    rachis,
    "leaf rachis | indumentum"
  ),
  C(
    "Leaflets glabrous to pubescent, rarely densely so or woolly, chartaceous to thin-coriaceous, pearl-glands small, inconspicuous, caducous, angular to",
    k(
      "leaf_hairs_adult_leaves",
      "glabrous pubescent",
      "glabrous hairy",
      em = leaflet
    ),
    k(
      "leaf_constitution",
      "chartaceous coriaceous",
      "chartaceous coriaceous",
      em = leaflet
    ),
    "leaflet | indumentum | rarely woolly",
    glands
  ),
  P(187),
  C("subglobose", glands),
  C(
    "broadly ovate, ovate-oblong to ovate-lanceolate, 8--30 x 3--16 cm",
    k(
      "leaf_shape",
      "broadly_ovate ovate-oblong ovate-lanceolate",
      "widely_ovate ovate oblong lanceolate",
      em = leaflet
    ),
    v(
      "leaflet_length",
      "8--30 cm",
      em = leaflet,
      note = "Unit not printed; cm inferred (raw/source_fixes.csv)."
    ),
    v(
      "leaflet_width",
      "3--16 cm",
      em = leaflet,
      note = "Unit not printed; cm inferred (raw/source_fixes.csv)."
    )
  ),
  C(
    "base cuneate, rounded to subcordate, margin crenate, serrate to shallowly dentate, apex acute to acuminate",
    k(
      "leaf_base_shape",
      "cuneate rounded subcordate",
      "cuneate rounded cordate",
      em = leaflet
    ),
    k(
      "leaf_margin",
      "crenate serrate dentate",
      "toothed_crenate toothed_serrate toothed_dentate",
      em = leaflet
    ),
    k("leaf_apex_shape", "acute acuminate", "acute acuminate", em = leaflet)
  ),
  C("lateral veins 8--16 pairs", veins),
  C(
    "petiolules to 25 mm long, glabrous to pubescent",
    petiolule,
    "petiolule | indumentum"
  ),
  C(
    "Inflorescences 10--40 cm long, usually broad and lax, rarely condensed, glabrous to pubescent, rarely soft or bristly pubescent or papillose, pearl-glands small, inconspicuous, caducous",
    v("inflorescence_length", "10--40 cm"),
    "inflorescence | description | lax or condensed",
    infl_hairs,
    "inflorescence | glands"
  ),
  C(
    "bracts triangular to linear, to 8 mm long",
    v("flower_bract_length", "to 8 mm"),
    "bract | shape"
  ),
  C(
    "peduncles to 15 cm long, lateral and ultimate branches numerous and spreading, rarely condensed",
    v("inflorescence_peduncle_length", "to 15 cm"),
    infl_branches
  ),
  C("Flowers 5-merous, greenish white", five_white),
  C(
    "calyx c. 3 x 2 mm, glabrous to pubescent, lobes c. 2 x 1 mm",
    lw("flower_sepal", "c. 2 x 1 mm", em = lobe),
    calyx,
    calyx_hairs
  ),
  C("corolla tube and staminodial lobes c. 3 mm long", tube),
  C("corolla lobes c. 3 x 2 mm", corolla_lobes("c. 3 mm", "c. 2 mm")),
  C(
    "staminodial tube 1.5--2.5 mm long, upper free part 1--2 mm long, lobes shallowly retuse, notched or cleft, sinuses shallow to 0.4 mm deep, rarely to 1 mm deep, lower free part c. 0.5 mm long",
    staminodial
  ),
  C(
    "free part of filaments c 1.5 mm long, anthers c. 1 mm across",
    free_filaments("c. 1.5 mm"),
    anther
  ),
  C(
    "ovary 4--8-locular, style c. 2 mm long",
    locules,
    v("flower_style_length", "c. 2 mm")
  ),
  C(
    "Fruits 6--10 mm across, purple-black",
    v("fruit_width", "6--10 mm"),
    k("fruit_colour", "purple-black", "purple black")
  ),
  C(
    "Seeds 6, c. 5 x 4 mm",
    n("seeds_per_fruit", "6"),
    lw("seed", "c. 5 x 4 mm")
  )
)

own <- bind_rows(
  leea,
  amabilis,
  rubra,
  aculeata,
  aequata,
  angulata,
  guineensis,
  indica
)
flags <- bind_rows(
  tibble(block = "Leeaceae", rank = "family"),
  distinct(own, block, rank)
) |>
  mutate(
    status = if_else(
      block %in% c("Leea amabilis", "Leea rubra"),
      "described in key",
      "accepted"
    ),
    flag = case_when(
      block == "Leeaceae" ~ "Monogeneric family: no family description.",
      status == "described in key" ~ paste(
        "Described only in the key to Leea species (p. 182); its key lead and",
        "the text after the name are scored."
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
