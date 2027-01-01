# Lim_1996: Epacridaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 159-166.
#
# Input:   the clauses typed below from the text layer of Epacridaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Lim_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Lim_1996"
page_offset <- 152L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
male <- "male flower"
female <- "female flower"
upper <- "upper surface"
lower <- "lower surface"
tube <- "corolla tube"
lobe <- "corolla lobe"
veins <- "leaf veins | description"
bracteole <- "bracteole | description"
bracteole_hairs <- "bracteole | indumentum"
locules <- "Ovary locules scored as carpels (one locule per carpel)."
all_year <- function(trait, q = NULL) {
  k(
    trait,
    strrep("y", 12),
    strrep("y", 12),
    q = q,
    note = "'Throughout the year' scored as every month."
  )
}
# "Throughout the year but mainly in July and August": the peak on a "mainly"
# row, the whole year on an "occasionally" row.
july_august <- function(trait) {
  k(trait, "nnnnnnyynnnn", "nnnnnnyynnnn", q = "mainly")
}
# Corolla lobes measured apart from the tube: "1.5--2 mm", "0.6--0.8 mm".
corolla_lobes <- function(length, width) {
  list(
    v("flower_corolla_lobe_length", length, em = lobe),
    v("flower_petal_width", width, em = lobe)
  )
}
sharp_point <- k(
  "plant_physical_defence_structures",
  "stiff_sharp_point",
  "pungent_leaf_apex",
  em = "leaf apex",
  note = "Lim_1996 question 2."
)
stalkless <- k("leaf_petiole_presence", "sessile", "petiole_absent")

family <- taxon(
  "Epacridaceae",
  "family",
  P(159),
  C(
    "Small trees or shrubs",
    k("plant_growth_form", "trees shrubs", "tree shrub")
  ),
  C(
    "Leaves spirally arranged, simple, stiff and coriaceous, with several longitudinal main veins",
    k("leaf_arrangement", "spirally", "spiral"),
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_constitution", "stiff coriaceous", "rigid coriaceous"),
    veins
  ),
  C(
    "stipules none",
    k("leaf_stipule_presence", "stipules_none", "stipule_absent")
  ),
  C(
    "Inflorescence an axillary and/or terminal raceme, with very short-stalked flowers, each flower subtended by small bracts",
    k(
      "inflorescence_type",
      "axillary terminal raceme",
      "axillary terminal raceme"
    ),
    "pedicel | size",
    "bract | size"
  ),
  C(
    "Flowers bisexual or unisexual (plants dioecious), radially symmetrical, 4--5-merous",
    k(
      "flower_structural_sex_type",
      "bisexual unisexual",
      "bisexual unisexual"
    ),
    k(
      "sex_type",
      "dioecious",
      "dioecious",
      q = "sometimes",
      note = "Stated of the plants with unisexual flowers."
    ),
    k(
      "flower_perianth_symmetry",
      "radially_symmetrical",
      "actinomorphic_general"
    ),
    n("flower_perianth_merism", "4--5")
  ),
  C(
    "often fragrant",
    k("flower_scent_production", "fragrant", "scent_produced", q = "often")
  ),
  C(
    "sepals free, coriaceous, imbricate and persistent",
    k("flower_sepal_fusion", "free", "free"),
    "sepal | texture",
    "sepal | arrangement",
    "sepal | persistence"
  ),
  C(
    "corolla tube present, lobes valvate or imbricate",
    k("flower_petal_fusion", "corolla_tube", "connate"),
    "corolla lobes | arrangement"
  ),
  C(
    "stamens 4--5, rarely 2, free",
    n("flower_fertile_stamens_count", "4--5", q = "usually"),
    n("flower_fertile_stamens_count", "2", q = "rarely"),
    filament_fusion("free", "free")
  ),
  C(
    "inserted in the corolla tube, alternate with the corolla lobes, included or exserted",
    "stamens | arrangement"
  ),
  C(
    "anthers 1-locular, dehiscing by a longitudinal slit, becoming inverted during development",
    k(
      "flower_anther_dehiscence",
      "longitudinal_slit",
      "longitudinal_slit"
    ),
    "anther | division | 1 chamber",
    "anther | description | inverted during development"
  ),
  C("disc entire or 5-lobed", "disc | division"),
  C(
    "ovary superior, 1--10-locular",
    k("flower_ovary_position", "superior", "superior"),
    n("flower_structural_carpels_count", "1--10", note = locules)
  ),
  C(
    "ovules one per locule, placentation axile",
    n("flower_ovules_per_functional_carpel_count", "1"),
    k("flower_gynoecium_placentation", "axile", "axile")
  ),
  C(
    "Fruit with a single hard stone (pyrene) containing several locules, or with several 1-locular stones",
    "fruit | description | stones; no fruit type named"
  ),
  C(
    "Seeds small; embryo straight; endosperm fleshy",
    "seed | size | small",
    "seed | description | embryo and endosperm"
  )
)

styphelia <- taxon(
  "Styphelia",
  "genus",
  P(160),
  C(
    "Shrubs or small trees, monoecious (with bisexual flowers) or dioecious",
    k("plant_growth_form", "shrubs trees", "shrub tree"),
    k(
      "sex_type",
      "monoecious_with_bisexual_flowers dioecious",
      "hermaphrodite dioecious",
      note = "Lim_1996 question 1."
    )
  ),
  C(
    "young branches minutely puberulent, becoming glabrous and fissured in older parts",
    "twigs | indumentum | with age",
    "twigs | surface"
  ),
  C(
    "Leaves without a distinct stalk or only a short stalk not more than 1 mm long",
    k(
      "leaf_petiole_presence",
      "without_stalk short_stalk",
      "petiole_absent petiole_present"
    ),
    v("petiole_length", "to 1 mm", note = "'Not more than 1 mm long'.")
  ),
  C(
    "venation inconspicuous on the lower side, the veins either very faint and numerous or 3 parallel veins running straight to the apex, the other veins branched and diverging toward the margins",
    veins
  ),
  C(
    "Inflorescence a short raceme or a solitary flower terminating a short peduncle",
    k("inflorescence_type", "raceme solitary", "raceme solitary"),
    "peduncle | size | short"
  ),
  C(
    "bracteoles 2, opposite, ovate, keeled dorsally, margin ciliate",
    "bracteole | count",
    bracteole
  ),
  C("Flowers 5-merous", n("flower_perianth_merism", "5")),
  C("sepals with ciliate margin", "sepal | indumentum"),
  C(
    "corolla lobes valvate, recurved in open flower, inner side hairy on the upper half, outside glabrous",
    "corolla lobes | arrangement",
    "corolla lobes | description | recurved",
    "corolla lobes | indumentum"
  ),
  C(
    "stamens 5, attached at or near the top of the corolla tube, filaments short, filiform",
    n("flower_fertile_stamens_count", "5"),
    "stamens | arrangement",
    "filament | shape"
  ),
  C(
    "ovary (2--)5(--10)-locular",
    n(
      "flower_structural_carpels_count",
      "(2--)5(--10)",
      note = locules
    )
  ),
  C(
    "style attenuate, stigma a slight swelling",
    "style | shape",
    "stigma | shape"
  ),
  C(
    "Fruit globose to ellipsoid with a hard stone, containing (2--)5(--10) locules, base covered with persistent sepals (in Bornean taxa)",
    k("fruit_shape", "globose ellipsoid", "globoid ellipsoid"),
    "fruit | division | locules of the stone",
    "sepal | persistence | in fruit"
  ),
  C("Seed one in each locule", "seed | count | per locule")
)

abnormis <- taxon(
  "Styphelia abnormis",
  "species",
  region = region,
  P(161),
  C(
    "Shrub or small tree",
    k("plant_growth_form", "shrub tree", "shrub tree")
  ),
  C(
    "Leaves sessile, upper surface waxy and glabrous, lower surface not or only very slightly glaucous, glabrous",
    stalkless,
    k(
      "leaf_glaucousness",
      "not_glaucous slightly_glaucous",
      "not_glaucous subglaucous",
      em = lower
    ),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous"),
    "leaf | surface | waxy above"
  ),
  C(
    "narrowly elliptic, lanceolate or oblanceolate, (6--)10--14(--16) x (1--)2--3(--4) mm",
    k(
      "leaf_shape",
      "narrowly_elliptic lanceolate oblanceolate",
      "narrowly_elliptical lanceolate oblanceolate"
    ),
    lw("leaf", "(6--)10--14(--16) x (1--)2--3(--4) mm")
  ),
  C(
    "base narrow and truncate, subglabrous, margin finely serrulate-ciliate",
    k("leaf_base_shape", "truncate", "truncate"),
    k("leaf_margin", "serrulate", "toothed_serrate"),
    "leaf base | indumentum",
    "leaf margin | indumentum"
  ),
  C(
    "apex acuminate with a conspicuous stiff sharp slender point",
    k("leaf_apex_shape", "acuminate", "acuminate"),
    sharp_point
  ),
  C(
    "1--3 unbranched veins running to the apex, the other (outer) veins on each side branched and diverging towards the margins",
    veins
  ),
  C(
    "Inflorescences axillary, minutely puberulent, 1--3(--4) mm long, with 1--2, rarely 3 flowers",
    k("inflorescence_type", "axillary", "axillary"),
    v("inflorescence_length", "1--3(--4) mm"),
    n("flowers_per_inflorescence", "1--2", q = "usually"),
    n("flowers_per_inflorescence", "3", q = "rarely"),
    "inflorescence | indumentum"
  ),
  C(
    "bracteoles 2, opposite, ovate, 1.3--2 x 1--1.5 mm, keeled dorsally ending in a short mucro, margin ciliate, glabrous on surface",
    lw("flower_bracteole", "1.3--2 x 1--1.5 mm"),
    "bracteole | count",
    bracteole,
    bracteole_hairs
  ),
  C(
    "Flowers bisexual",
    k("flower_structural_sex_type", "bisexual", "bisexual")
  ),
  C(
    "sepals ovate, 2--3 x 1.2--1.5 mm, glabrous on both surfaces",
    lw("flower_sepal", "2--3 x 1.2--1.5 mm"),
    "sepal | shape",
    "sepal | indumentum"
  ),
  C(
    "corolla tube c. 2 mm long, tube hidden by sepals",
    v("flower_tube_length", "c. 2 mm", em = tube),
    "corolla tube | description | hidden by sepals"
  ),
  C(
    "corolla lobes 1.5--2 x 0.6--0.8 mm, inner surface densely covered with pale long soft hairs",
    corolla_lobes("1.5--2 mm", "0.6--0.8 mm"),
    "corolla lobes | indumentum"
  ),
  C(
    "stamens with filament 0.5 mm long, anthers oblong, 0.6--0.7 mm long, slightly exserted",
    v("flower_filament_length", "0.5 mm"),
    v("flower_anther_length", "0.6--0.7 mm"),
    "anther | shape",
    "anther | description | exserted"
  ),
  C(
    "ovary globose, c. 1 mm across, glabrous, styles 1.2--1.5 mm long, glabrous",
    v("flower_ovary_width", "c. 1 mm"),
    v("flower_style_length", "1.2--1.5 mm"),
    "ovary | shape",
    "ovary | indumentum",
    "style | indumentum"
  ),
  C(
    "Fruits broadly ellipsoid with truncate apex, to 3 x 1.5--2 mm, tipped with a persistent style, glabrous",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    lw("fruit", "to 3 x 1.5--2 mm"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    "fruit | description | truncate tip",
    "style | persistence | in fruit"
  ),
  C("stone with 4--5 locules", "fruit | division | locules of the stone"),
  S("Ecology"),
  C(
    "Flowering and fruiting throughout the year",
    all_year("flowering_time"),
    all_year("fruiting_time")
  )
)

# The only variety in the treatment; the species itself has no description.
malayana <- taxon(
  "Styphelia malayana var. malayana",
  "variety",
  region = region,
  P(163),
  C(
    "Shrub or small tree",
    k("plant_growth_form", "shrub tree", "shrub tree")
  ),
  C(
    "Leaves sessile, upper surface waxy and glabrous or with minute appressed stiff hairs along the middle, lower surface glaucous, glabrous to puberulent",
    stalkless,
    k("leaf_glaucousness", "glaucous", "glaucous", em = lower),
    k(
      "leaf_hairs_adult_leaves",
      "glabrous hairs puberulent",
      "glabrous hairy"
    ),
    "leaf | surface | waxy above"
  ),
  C(
    "narrowly elliptic to lanceolate, (15--)25--55(--85) x (2--)5--10(--11) mm",
    k(
      "leaf_shape",
      "narrowly_elliptic lanceolate",
      "narrowly_elliptical lanceolate"
    ),
    lw("leaf", "(15--)25--55(--85) x (2--)5--10(--11) mm")
  ),
  C(
    "base narrow and truncate, covered in tiny hairs, margin glabrous to ciliate especially towards the base and apex",
    k("leaf_base_shape", "truncate", "truncate"),
    "leaf base | indumentum",
    "leaf margin | indumentum"
  ),
  C(
    "apex acute or acuminate with a conspicuous stiff sharp slender point, glabrous or minutely puberulent",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate"),
    sharp_point,
    "leaf apex | indumentum"
  ),
  C(
    "veins numerous, very fine and without distinct midrib, hardly visible",
    veins
  ),
  C(
    "Inflorescences axillary, densely long-hairy, up to 15 mm long with up to 10 flowers",
    k("inflorescence_type", "axillary", "axillary"),
    v("inflorescence_length", "up to 15 mm"),
    n("flowers_per_inflorescence", "up to 10"),
    "inflorescence | indumentum"
  ),
  C(
    "bracteoles 2, opposite, ovate, 1.5--2 x 2--2.5 mm, keeled dorsally, apex mucronulate, margin ciliate, glabrous or subglabrous on the surface",
    lw("flower_bracteole", "1.5--2 x 2--2.5 mm"),
    "bracteole | count",
    bracteole,
    bracteole_hairs
  ),
  C(
    "Flowers bisexual",
    k("flower_structural_sex_type", "bisexual", "bisexual")
  ),
  C(
    "sepals ovate to lanceolate, 3--4.5 x 1.5--2.5 mm, glabrous or with appressed fine hairs along the middle on the inner surface, glabrous or subglabrous on the outer surface",
    lw("flower_sepal", "3--4.5 x 1.5--2.5 mm"),
    "sepal | shape",
    "sepal | indumentum"
  ),
  C(
    "corolla tube c. 3 mm long, hidden by or slightly exserted from the sepals",
    v("flower_tube_length", "c. 3 mm", em = tube),
    "corolla tube | description | hidden by or exserted from sepals"
  ),
  C(
    "corolla lobes 2 x 1.5 mm, inner surface covered with rusty tomentose indumentum",
    corolla_lobes("2 mm", "1.5 mm"),
    "corolla lobes | indumentum"
  ),
  C(
    "stamens with filament 0.6--1 mm long, anthers oblong, 0.2--0.8 mm long, slightly exserted",
    v("flower_filament_length", "0.6--1 mm"),
    v("flower_anther_length", "0.2--0.8 mm"),
    "anther | shape",
    "anther | description | exserted"
  ),
  C(
    "ovary globose to ellipsoid, c. 1 mm across, glabrous, styles 1--2.5 mm long, glabrous or covered with dense flexuous hairs especially at the base",
    v("flower_ovary_width", "c. 1 mm"),
    v("flower_style_length", "1--2.5 mm"),
    "ovary | shape",
    "ovary | indumentum",
    "style | indumentum"
  ),
  C(
    "Fruits globose to ellipsoid, 3--5 x 2--4 mm, tipped with a persistent hairy or glabrous style, glabrous",
    k("fruit_shape", "globose ellipsoid", "globoid ellipsoid"),
    lw("fruit", "3--5 x 2--4 mm"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    "style | persistence | in fruit"
  ),
  C("stone with 5 locules", "fruit | division | locules of the stone"),
  S("Ecology"),
  C(
    "Flowering and fruiting throughout the year but mainly in July and August",
    july_august("flowering_time"),
    all_year("flowering_time", q = "occasionally"),
    july_august("fruiting_time"),
    all_year("fruiting_time", q = "occasionally")
  )
)

suaveolens <- taxon(
  "Styphelia suaveolens",
  "species",
  region = region,
  P(163),
  C(
    "Shrub or small tree",
    k("plant_growth_form", "shrub tree", "shrub tree")
  ),
  C(
    "Leaves glabrous and waxy on the upper surface, glaucous, glabrous to slightly hairy on the lower surface",
    k("leaf_glaucousness", "glaucous", "glaucous", em = lower),
    k("leaf_hairs_adult_leaves", "glabrous hairy", "glabrous hairy"),
    "leaf | surface | waxy above"
  ),
  C(
    "narrowly elliptic to oblanceolate, (4--)8--14(--16) x (1--)2--3 mm",
    k(
      "leaf_shape",
      "narrowly_elliptic oblanceolate",
      "narrowly_elliptical oblanceolate"
    ),
    lw("leaf", "(4--)8--14(--16) x (1--)2--3 mm")
  ),
  C(
    "base cuneate, margin glabrous and sometimes ciliate toward the apex, apex acute without a stiff sharp slender point",
    k("leaf_base_shape", "cuneate", "cuneate"),
    k("leaf_apex_shape", "acute", "acute"),
    "leaf margin | indumentum",
    "leaf apex | description | no sharp point"
  ),
  C(
    "1--3 unbranched veins parallel for the most part and running to the",
    veins
  ),
  P(164),
  C(
    "apex, and 1 or 2 outer veins on each side branched towards the margin, obscure on the upper leaf surface",
    veins
  ),
  C(
    "petioles shorter than 1 mm, subglabrous or minutely puberulent up to the leaf base",
    v("petiole_length", "to 1 mm", note = "'Shorter than 1 mm'."),
    "petiole | indumentum"
  ),
  C(
    "Inflorescences terminal, minutely puberulent, 1--3 in a leaf axil, 3--6(--9) mm long, each with 4--9(--13) flowers",
    k(
      "inflorescence_type",
      "terminal leaf_axil",
      "terminal axillary",
      note = "Printed as terminal and as '1--3 in a leaf axil'."
    ),
    v("inflorescence_length", "3--6(--9) mm"),
    n("flowers_per_inflorescence", "4--9(--13)"),
    "inflorescence | indumentum",
    "inflorescence | count | in a leaf axil"
  ),
  C(
    "bracteoles 2, opposite, ovate to triangular, 1--1.5 x 1.2--1.8 mm, keeled dorsally, margin ciliate, surface minutely puberulent or with tiny glistening hairs",
    lw("flower_bracteole", "1--1.5 x 1.2--1.8 mm"),
    "bracteole | count",
    bracteole,
    bracteole_hairs
  ),
  C(
    "Flowers unisexual (plant dioecious)",
    k("flower_structural_sex_type", "unisexual", "unisexual"),
    k("sex_type", "dioecious", "dioecious")
  ),
  C(
    "sepals triangular 2--2.5 x 2--1.5 mm, both surfaces glabrous or with tiny glistening hairs all over the outer surface",
    v("flower_sepal_length", "2--2.5 mm"),
    v(
      "flower_sepal_width",
      "1.5--2 mm",
      note = "Printed in descending order, '2--1.5 mm'."
    ),
    "sepal | shape",
    "sepal | indumentum"
  ),
  C(
    "corolla tube c. 2 mm long, hidden by sepals",
    v("flower_tube_length", "c. 2 mm", em = tube),
    "corolla tube | description | hidden by sepals"
  ),
  C(
    "corolla lobes 1.5--2 x 1 mm, inner surface densely covered with pale long curly hairs",
    corolla_lobes("1.5--2 mm", "1 mm"),
    "corolla lobes | indumentum"
  ),
  C(
    "in male flowers, filaments of stamens c. 1 mm long, anthers oblong, 1--1.5 mm, exserted, reduced pistil columnar, c. 2 mm long",
    v("flower_filament_length", "c. 1 mm", em = male),
    v(
      "flower_anther_length",
      "1--1.5 mm",
      em = male,
      note = "Dimension not printed; read as the length."
    ),
    "anther | shape",
    "pistillode | size"
  ),
  C(
    "in female flower, filaments of stamens c. 0.5 mm long, anthers reduced, c. 0.3 mm long, less exserted compared to those in the male flower",
    "staminode | size | reduced stamens of the female flower"
  ),
  C(
    "ovary globose, c. 0.8 mm across, glabrous, styles 0.5--1 mm long, glabrous",
    v("flower_ovary_width", "c. 0.8 mm", em = female),
    v("flower_style_length", "0.5--1 mm", em = female),
    "ovary | shape",
    "ovary | indumentum",
    "style | indumentum"
  ),
  C(
    "Fruits subglobose, 2.5 x 2 mm, tipped with a persistent style, glabrous",
    k("fruit_shape", "subglobose", "globoid"),
    lw("fruit", "2.5 x 2 mm"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    "style | persistence | in fruit"
  ),
  C("stone with 2--5 locules", "fruit | division | locules of the stone"),
  S("Ecology"),
  C("Flowering throughout the year", all_year("flowering_time"))
)

trochocarpa <- taxon(
  "Trochocarpa",
  "genus",
  P(164),
  C(
    "Shrubs or small trees",
    k("plant_growth_form", "shrubs trees", "shrub tree")
  ),
  C(
    "Leaves distinctly stalked",
    k("leaf_petiole_presence", "stalked", "petiole_present")
  ),
  C(
    "veins conspicuous on the lower surface, with 1--3 unbranched veins running to the apex, only the central one straight, the others curved and almost parallel to the leaf margins",
    veins
  ),
  C(
    "Inflorescence a raceme, terminal or axillary or both",
    k(
      "inflorescence_type",
      "raceme terminal axillary",
      "raceme terminal axillary"
    )
  ),
  C(
    "Flower bisexual, 5-merous",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    n("flower_perianth_merism", "5")
  ),
  C(
    "bracts below the flowers 2 (opposite) or 7--10, margin ciliate",
    "bract | count",
    "bract | indumentum"
  ),
  C(
    "corolla lobes valvate, plane to recurved, inner suface hairy, outer surface glabrous",
    "corolla lobes | arrangement",
    "corolla lobes | description | plane to recurved",
    "corolla lobes | indumentum"
  ),
  C(
    "stamens 5, attached at or near the top of the corolla tube, filaments short, filiform",
    n("flower_fertile_stamens_count", "5"),
    "stamens | arrangement",
    "filament | shape"
  ),
  C(
    "ovary (8--)10(--11)-locular",
    n(
      "flower_structural_carpels_count",
      "(8--)10(--11)",
      note = locules
    )
  ),
  C(
    "styles columnar, stigmas obtuse or capitate",
    "style | shape",
    "stigma | shape"
  ),
  C(
    "Fruits globose, with 8--10 separable stones, each developed from an ovary locule",
    k("fruit_shape", "globose", "globoid"),
    "fruit | division | stones"
  ),
  C("Seed one in each locule", "seed | count | per locule")
)

celebica <- taxon(
  "Trochocarpa celebica",
  "species",
  region = region,
  P(166),
  C(
    "Low shrub or tree",
    k("plant_growth_form", "shrub tree", "shrub tree"),
    "shrub | size | low"
  ),
  C(
    "young branches minutely puberulent, becoming glabrous and fissured in older parts",
    "twigs | indumentum | with age",
    "twigs | surface"
  ),
  C(
    "Leaves waxy and glabrous to slightly hairy on the upper surface, not glaucous, glabrous on the lower surface",
    k("leaf_glaucousness", "not_glaucous", "not_glaucous", em = lower),
    k(
      "leaf_hairs_adult_leaves",
      "glabrous hairy",
      "glabrous hairy",
      em = upper
    ),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = lower),
    "leaf | surface | waxy above"
  ),
  C(
    "elliptic to ovate, (3--)5--7(--9) x (1--)2--3(--4) mm",
    k("leaf_shape", "elliptic ovate", "elliptical ovate"),
    lw("leaf", "(3--)5--7(--9) x (1--)2--3(--4) mm")
  ),
  C(
    "base cuneate, glabrous or subglabrous on the upper surface, margin glabrous to ciliate at the acute leaf apex",
    k("leaf_base_shape", "cuneate", "cuneate"),
    k("leaf_apex_shape", "acute", "acute"),
    "leaf base | indumentum",
    "leaf margin | indumentum"
  ),
  C(
    "venation conspicuous, with 1--3 unbranched veins running to the apex, only the central one straight, the other (outer) veins on each side curved and almost parallel to the leaf margins, branched toward the margin",
    veins
  ),
  C(
    "petioles 1--2 mm long, glabrous or subglabrous",
    v("petiole_length", "1--2 mm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescences axillary and terminal, densely puberulent, up to 8 mm long, with up to 12 flowers",
    k("inflorescence_type", "axillary terminal", "axillary terminal"),
    v("inflorescence_length", "up to 8 mm"),
    n("flowers_per_inflorescence", "up to 12"),
    "inflorescence | indumentum"
  ),
  C(
    "bracteoles 2, opposite, c. 1.5 x 2 mm, ovate, dorsally keeled, ending in short mucro, imbricate, margin ciliate, surface glabrous",
    lw("flower_bracteole", "c. 1.5 x 2 mm"),
    "bracteole | count",
    bracteole,
    bracteole_hairs
  ),
  C(
    "sepals ovate to triangular, 2--2.5 x 1.3--1.8 mm, glabrous, margin ciliate",
    lw("flower_sepal", "2--2.5 x 1.3--1.8 mm"),
    "sepal | shape",
    "sepal | indumentum"
  ),
  C(
    "corolla tube c. 3 mm long, exserted from the sepals",
    v("flower_tube_length", "c. 3 mm", em = tube),
    "corolla tube | description | exserted from sepals"
  ),
  C(
    "corolla lobes 2 x 1--1.5 mm, inner surface with dense long coarse hairs at the base",
    corolla_lobes("2 mm", "1--1.5 mm"),
    "corolla lobes | indumentum"
  ),
  C(
    "stamens with filament c. 2 mm long, anthers linear, 0.8--1 mm long, very exserted",
    v("flower_filament_length", "c. 2 mm"),
    v("flower_anther_length", "0.8--1 mm"),
    "anther | shape",
    "anther | description | exserted"
  ),
  C("disc 5-lobed", "disc | division"),
  C(
    "ovary globose, c. 1 mm across, glabrous, styles 1.3--1.7 mm long, columnar, ridged, glabrous",
    v("flower_ovary_width", "c. 1 mm"),
    v("flower_style_length", "1.3--1.7 mm"),
    "ovary | shape",
    "ovary | indumentum",
    "style | shape",
    "style | indumentum"
  ),
  C(
    "Fruits globose to ovoid, 2--4 x 3--5 mm, tipped with persistent style, glabrous, containing 10 separable stones",
    k("fruit_shape", "globose ovoid", "globoid ovoid"),
    lw("fruit", "2--4 x 3--5 mm"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    "style | persistence | in fruit",
    "fruit | division | stones"
  ),
  C("base covered by persistent sepals", "sepal | persistence | in fruit"),
  S("Ecology"),
  C("Flowering throughout the year", all_year("flowering_time"))
)

own <- bind_rows(
  family,
  styphelia,
  abnormis,
  malayana,
  suaveolens,
  trochocarpa,
  celebica
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = if_else(
      block == "Styphelia malayana var. malayana",
      paste(
        "The only variety in the treatment (p. 161); the species has no",
        "description of its own."
      ),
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
