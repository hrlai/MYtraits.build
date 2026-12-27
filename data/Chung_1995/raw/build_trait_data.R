# Chung_1995: Cornaceae, Tree Flora of Sabah and Sarawak vol. 1, pp. 199-208.
#
# Input:   the clauses typed below from the text layer of Cornaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version, checked
#          against page renders); raw/section_text.csv (Distribution, Ecology,
#          ... paragraphs and the varieties annotated in the key, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Chung_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Chung_1995"
page_offset <- 192L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
lower <- "lower surface"
bud <- "flower bud"
months <- function(trait, m) {
  x <- str_flatten(if_else(1:12 %in% m, "y", "n"))
  k(trait, x, x, note = "Months as printed.")
}
ripe <- "Ripe colour."
green_only <- "Only colour printed; ripeness not stated."

family <- taxon(
  "Cornaceae",
  "family",
  P(199),
  C(
    "Trees, shrubs, or rarely herbs",
    k("plant_growth_form", "trees shrubs", "tree shrub", q = "usually"),
    k("plant_growth_form", "herbs", "herb", q = "rarely")
  ),
  C(
    "Leaves opposite, subopposite or alternate",
    k("leaf_phyllotaxis")
  ),
  C("simple", k("leaf_compoundness")),
  C(
    "entire or rarely serrate",
    k("leaf_margin", "entire", "entire", q = "usually"),
    k("leaf_margin", "serrate", "toothed_serrate", q = "rarely")
  ),
  C("pinnately veined", "leaf | venation"),
  C(
    "exstipulate",
    k("leaf_stipule_presence", "exstipulate", "stipule_absent")
  ),
  C(
    "usually petiolate",
    k(
      "leaf_petiole_presence",
      "petiolate",
      "petiole_present",
      q = "usually"
    )
  ),
  C("Flowers regular (actino- morphic)", k("flower_perianth_symmetry")),
  C("4--5-merous", n("flower_perianth_merism", "4--5")),
  C(
    "bisexual or sometimes unisexual",
    k("flower_structural_sex_type", "bisexual", "bisexual", q = "usually"),
    k(
      "flower_structural_sex_type",
      "unisexual",
      "unisexual",
      q = "sometimes"
    )
  ),
  C(
    "arranged in axillary or terminal cymes, panicles or heads",
    k(
      "inflorescence_type",
      "axillary terminal cyme panicle head",
      "axillary terminal cyme panicle head"
    )
  ),
  C(
    "calyx-tube adnate to the ovary, 4--5-lobed or subtruncate, persistent in fruit",
    "calyx | division",
    "calyx | persistence"
  ),
  C(
    "petals 4--5, free, valvate or imbricate in buds",
    petal_fusion("free", "free"),
    "petals | arrangement | aestivation"
  ),
  C(
    "stamens short and equal in number with the petals, 2-locular, dehiscing lengthwise",
    k(
      "flower_anther_dehiscence",
      "dehiscing lengthwise",
      "longitudinal_slit"
    ),
    "stamens | count | relative to petals"
  ),
  C(
    "disc large, cushion-shaped at the top of the ovary, generally persistent in fruit",
    "disc | description"
  ),
  C(
    "ovary inferior, 1--4-locular",
    k("flower_ovary_position", "inferior", "inferior"),
    n("flower_structural_carpels_count", "1--4")
  ),
  C(
    "ovule 1 in each locule, pendulous, with dorsal or ventral (in Curtisia and Mastixia) raphe",
    n("flower_ovules_per_functional_carpel_count", "1"),
    "ovules | arrangement"
  ),
  C("style simple or lobed", "style | division"),
  C(
    "Fruit usually a drupe, rarely a berry (in Aucuba and Griselinia)",
    k("fruit_type", "drupe", "drupe", q = "usually"),
    k("fruit_type", "berry", "berry", q = "rarely")
  ),
  C(
    "Seeds usually 1--2, rarely 4",
    n("seeds_per_fruit", "1--2", q = "usually"),
    n("seeds_per_fruit", "4", q = "rarely")
  ),
  C(
    "with small elongate embryo embedded in copious oily endosperm",
    "seed | description | embryo and endosperm"
  )
)

mastixia <- taxon(
  "Mastixia",
  "genus",
  P(200),
  C(
    "Trees, usually without buttresses",
    k("plant_growth_form"),
    "bole | presence | buttresses"
  ),
  C(
    "Bark grey to grey-brown, smooth with horizontal rings, rarely cracked to shallowly fissured",
    k("bark_colour", "grey brown", "grey brown"),
    k("bark_texture", "smooth", "smooth", q = "usually"),
    k("bark_texture", "fissured", "furrowed", q = "rarely"),
    "bark | surface | horizontal rings"
  ),
  C(
    "often exuding white resin when bruished",
    "bark | presence | resin"
  ),
  C(
    "inner bark orange-yellow, gritty, granular, with strong smell of sugarcane water",
    "inner bark | colour"
  ),
  C("Sapwood soft, yellowish white or white", "sapwood | colour"),
  C(
    "Leaves alternate, subopposite or opposite",
    k("leaf_phyllotaxis")
  ),
  C("margin entire", k("leaf_margin")),
  C(
    "midrib sunken on adaxial surface, prominent below",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins usually distinct on the abaxial surface",
    "lateral veins | surface | relief"
  ),
  C(
    "Inflorescences terminal or sometimes axillary cymose-panicles",
    k("inflorescence_type", "terminal", "terminal", q = "usually"),
    k("inflorescence_type", "axillary", "axillary", q = "sometimes"),
    k("inflorescence_type", "panicles", "panicle")
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C("in triads, sessile", "inflorescence | arrangement | flowers in triads"),
  C("subtended by tiny, persistent bracts", "bracts | size"),
  C(
    "calyx-tube obconical or barrel-shaped or cup-shaped, lobes spreading or not, broader than long or sometimes appear as minute sharp tips, persistent in fruit",
    "calyx | shape",
    "calyx | persistence"
  ),
  C(
    "petals thick, concave, valvate in bud, inflexed and strongly connate at the upper parts",
    petal_fusion("connate", "connate"),
    "petals | shape | thick, concave",
    "petals | arrangement | aestivation"
  ),
  C(
    "stamens attached below the disc, abutting on and alternating with disc-lobes, opposite the calyx-lobes",
    "stamens | arrangement"
  ),
  C(
    "filaments subulate, flattened and tapered toward its upper part",
    "filaments | shape"
  ),
  C(
    "anthers cordate, dorsifixed, introrse-latrorse",
    k("flower_anther_attachment", "dorsifixed", "dorsifixed"),
    k("flower_anther_orientation", "introrse latrorse", "introrse latrorse"),
    "anthers | shape"
  ),
  C(
    "ovary turbinate, one-locular",
    n("flower_structural_carpels_count", "1"),
    "ovary | shape"
  ),
  C(
    "surmounted by a fleshy, lobed and grooved disc which is sometimes persistent in fruit",
    "disc | description"
  ),
  C("style very short, stout, ribbed", "style | shape"),
  C(
    "stigma punctiform, sometimes bifid or 4--5-lobed, reflexed, some persistent in fruit",
    "stigma | shape",
    "stigma | division"
  ),
  C(
    "Fruit a drupe, ovoid, ellipsoid or oblong",
    k("fruit_type"),
    k("fruit_shape")
  ),
  C(
    "surmounted by calyx-tube and crowned by the persistent disc (the exposed part of the fruit)",
    "fruit | description | calyx-tube and disc on the fruit"
  ),
  C(
    "pericarp (exocarp and mesocarp) thin or thick, turning to dark purple or blue when ripe",
    k("fruit_colour", "purple blue", "purple blue", note = ripe),
    "fruit | size | pericarp thickness"
  ),
  C(
    "fruit-wall formed by calyx-tube and pericarp; endocarp stony",
    "fruit | texture | endocarp"
  ),
  C(
    "Seed 1, ovoid or ellipsoid, with membranous testa",
    n("seeds_per_fruit", "1"),
    k("seed_shape"),
    "seed | texture | testa"
  ),
  C(
    "endosperm large and U-shaped in transverse section; embryo small and straight, cotyledons thin and foliaceous",
    "seed | description | embryo and endosperm"
  ),
  C("germination epigeal", k("seedling_germination_location"))
)

cuspidata <- taxon(
  "Mastixia cuspidata",
  "species",
  region = region,
  P(201),
  C(
    "Tree to 40 m tall, and 40 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 40 m"),
    v("plant_diameter_breast_height", "to 40 cm")
  ),
  C(
    "Bark greyish to chocolate-brown, smooth to shallowly fissured",
    k("bark_colour"),
    k("bark_texture")
  ),
  C("inner bark yellowish to brownish, mottled", "inner bark | colour"),
  C("Sapwood yellowish to brownish", "sapwood | colour"),
  C(
    "Twigs subglabrous, grey-brown",
    k("stem_hairs"),
    "twigs | colour"
  ),
  C(
    "Leaves alternate, subopposite or opposite",
    k("leaf_phyllotaxis")
  ),
  C(
    "stalk slender, 0.5--1.5 cm long",
    v("petiole_length", "0.5--1.5 cm"),
    k("petiole_shape", "slender", "slender")
  ),
  C(
    "blades narrowly obovate, elliptic or oblong, 3.5--9 x 1.5--3.5 cm",
    k("leaf_shape"),
    lw("leaf", "3.5--9 x 1.5--3.5 cm")
  ),
  C(
    "thinly leathery, glabrous",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C(
    "apex cuspidate with a tip 0.5--1(--1.5) cm long, oblique",
    "leaf | shape | apex cuspidate has no level",
    "leaf | size | apical tip"
  ),
  C(
    "lateral veins (4--)5 pairs, curving near the margin and joining with next one to form looped intramarginal veins, sunken above",
    "lateral veins | count",
    "lateral veins | arrangement | looped",
    "lateral veins | surface | relief"
  ),
  C(
    "intercostal veins faint to inconspicuous below, inconspicuous above",
    "leaf | venation | intercostal veins"
  ),
  P(202),
  C(
    "Inflorescences to 4 cm long, subglabrous to puberulous",
    v("inflorescence_length", "to 4 cm"),
    "inflorescence | indumentum"
  ),
  C(
    "Flowers 5- merous, green to yellow, buds to 3 mm diameter",
    n("flower_perianth_merism", "5"),
    k("flower_colour"),
    v("bud_width", "to 3 mm", em = bud)
  ),
  C(
    "calyx-tube densely silky-hairy, with 5 lobes, broader than long, subglabrous",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals 1.5--2 x 0.5--1 mm, densely silky-hairy on abaxial surface",
    lw("flower_petal", "1.5--2 x 0.5--1 mm"),
    "petals | indumentum"
  ),
  C(
    "stamens 5, filament 1--3.2 mm long",
    n("flower_fertile_stamens_count", "5"),
    v("flower_filament_length", "1--3.2 mm")
  ),
  C("disc yellowish", "disc | colour"),
  C(
    "Fruits oblong, 1.5--3 x 0.5--1.3 cm",
    k("fruit_shape"),
    lw("fruit", "1.5--3 x 0.5--1.3 cm")
  ),
  C("fruit-wall thin", "fruit | size | fruit-wall"),
  C(
    "persistent disc well-exposed; persistent calyx-lobes inconspicuous",
    "fruit | description | disc and calyx in fruit"
  ),
  C(
    "Seeds ellipsoid, 1.5--2.5 x 0.4--1 cm",
    k("seed_shape"),
    lw("seed", "1.5--2.5 x 0.4--1 cm")
  ),
  S("Ecology"),
  C(
    "Flowering in February--March and July--October",
    months("flowering_time", c(2:3, 7:10))
  ),
  C(
    "and fruiting in January, March, July--August and October",
    months("fruiting_time", c(1, 3, 7:8, 10))
  )
)

eugenioides <- taxon(
  "Mastixia eugenioides",
  "species",
  region = region,
  P(202),
  C(
    "Tree to 30 m tall and 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 30 m"),
    v("plant_diameter_breast_height", "to 30 cm")
  ),
  C(
    "Bark greyish to yellowish brown, smooth",
    k("bark_colour"),
    k("bark_texture")
  ),
  C("inner bark yellowish brown", "inner bark | colour"),
  C("Twigs glabrous", k("stem_hairs")),
  C("Leaves opposite", k("leaf_phyllotaxis")),
  C(
    "stalk green to greenish yellow, stout, 1.5--3 cm long",
    v("petiole_length", "1.5--3 cm"),
    "petiole | colour",
    "petiole | shape | stout"
  ),
  C(
    "blades elliptic to oblong-elliptic, 4--15 x 2--5.5 cm",
    k("leaf_shape"),
    lw("leaf", "4--15 x 2--5.5 cm")
  ),
  C(
    "thickly leathery, glabrous",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C("margin wavy after drying", "leaf | margin | dried state"),
  C("apex acuminate to caudate", k("leaf_apex_shape")),
  C(
    "lateral veins 5--7 pairs, flattened above",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C(
    "intermediate lateral veins and intercostal veins prominent below",
    "leaf | venation | intercostal veins"
  ),
  C(
    "Inflorescences to 8 cm long, glabrous",
    v("inflorescence_length", "to 8 cm"),
    "inflorescence | indumentum"
  ),
  C(
    "Flowers 4-merous, buds about 1.5--2 mm diameter",
    n("flower_perianth_merism", "4"),
    v("bud_width", "1.5--2 mm", em = bud)
  ),
  C(
    "calyx-tube glabrous, with 4 lobes, broader than long, glabrous",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals 4, 1--1.5 x 0.5--0.8 mm, glabrous on abaxial surface",
    lw("flower_petal", "1--1.5 x 0.5--0.8 mm"),
    "petals | indumentum"
  ),
  C(
    "stamens 4, filament 0.6--1 mm",
    n("flower_fertile_stamens_count", "4"),
    v("flower_filament_length", "0.6--1 mm")
  ),
  C(
    "Fruits green turning to purple when ripe",
    k("fruit_colour", "purple", "purple", note = ripe)
  ),
  C(
    "ovoid (young stage) to oblong, 2--2.5 x 1--1.5 cm",
    k("fruit_shape", "oblong", "oblong", note = "Shape of the mature fruit."),
    lw("fruit", "2--2.5 x 1--1.5 cm")
  ),
  C("fruit-wall thin", "fruit | size | fruit-wall"),
  C(
    "persistent disc not well-exposed; persistent calyx-lobes inconspicuous",
    "fruit | description | disc and calyx in fruit"
  ),
  C(
    "Seed ellipsoid, 1.9-- 2.4 x 0.8--1.1 cm",
    k("seed_shape"),
    lw("seed", "1.9--2.4 x 0.8--1.1 cm")
  ),
  S("Ecology"),
  C("Flowering in July--August", months("flowering_time", 7:8)),
  C("fruiting in September--December", months("fruiting_time", 9:12))
)

glauca <- taxon(
  "Mastixia glauca",
  "species",
  region = region,
  P(203),
  C(
    "Tree to 15 m tall, 25 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 15 m"),
    v("plant_diameter_breast_height", "to 25 cm")
  ),
  C("Twigs yellowish, glabrous", k("stem_hairs"), "twigs | colour"),
  C("Leaves alternate", k("leaf_phyllotaxis")),
  C(
    "stalk stout, 2--3.5 cm long",
    v("petiole_length", "2--3.5 cm"),
    "petiole | shape | stout"
  ),
  C(
    "blades obovate, 7--16 x 4--8.5 cm",
    k("leaf_shape"),
    lw("leaf", "7--16 x 4--8.5 cm")
  ),
  C(
    "thickly leathery, glaucous and waxy below, glabrous",
    k("leaf_constitution"),
    k("leaf_glaucousness", em = lower),
    k("leaf_hairs_adult_leaves")
  ),
  C("base obtuse", k("leaf_base_shape")),
  C("margin wavy when dry", "leaf | margin | dried state"),
  C("apex apiculate", k("leaf_apex_shape")),
  C(
    "lateral veins 4--5 pairs with intermediate lateral veins faint to inconspicuous",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C(
    "intercostal veins incon-spicuous",
    "leaf | venation | intercostal veins"
  ),
  C(
    "Inflorescences subglabrous to puberulous",
    "inflorescence | indumentum"
  ),
  C(
    "Flowers 4(--5)-merous, greenish yellow",
    n("flower_perianth_merism", "4(--5)"),
    k("flower_colour")
  ),
  C("buds 2.8-- 3.2 mm diameter", v("bud_width", "2.8--3.2 mm", em = bud)),
  C(
    "calyx-tube puberulous, with 4(--5) lobes, as long as wide, puberulous",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals 4(--5), 1.6--2.1 x 0.6--1.2 mm, hairy on abaxial surface",
    lw("flower_petal", "1.6--2.1 x 0.6--1.2 mm"),
    "petals | indumentum"
  ),
  C(
    "stamens 4--5, filament 0.9--1.2 mm long",
    n("flower_fertile_stamens_count", "4--5"),
    v("flower_filament_length", "0.9--1.2 mm")
  ),
  C("Fruits & seeds unknown", "fruit | description | unknown"),
  S("Ecology"),
  C("Flowering in April--May", months("flowering_time", 4:5))
)

macrocarpa <- taxon(
  "Mastixia macrocarpa",
  "species",
  region = region,
  P(203),
  C(
    "Tree to 20 m tall, 20 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 20 m"),
    v("plant_diameter_breast_height", "to 20 cm")
  ),
  C(
    "Twigs covered with sticky resin when fresh, rusty brown, rough-hairy and distinctly grooved",
    k("stem_hairs"),
    "twigs | presence | resin",
    "twigs | shape | grooved"
  ),
  C("Leaves alternate", k("leaf_phyllotaxis")),
  C(
    "stalk stout, 4--6 cm long, grooved, hairy like the twigs",
    v("petiole_length", "4--6 cm"),
    "petiole | shape | stout, grooved",
    "petiole | indumentum"
  ),
  C(
    "blades elliptic-oblong to oblong, 13--26 x 5.5--13 cm",
    k("leaf_shape"),
    lw("leaf", "13--26 x 5.5--13 cm")
  ),
  C(
    "thinly leathery, villous below",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves")
  ),
  C("base cuneate to asymmetric", k("leaf_base_shape")),
  C(
    "apex acute to acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "lateral veins 7--10 pairs, flatten above, prominent below",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C(
    "intercostal veins prominent, scalariform or reticulate",
    "leaf | venation | intercostal veins"
  ),
  C(
    "Inflorescences to 9 cm long, densely hairy",
    v("inflorescence_length", "to 9 cm"),
    "inflorescence | indumentum"
  ),
  C(
    "Flowers 5-merous, densely hairy, buds c. 4 mm diameter",
    n("flower_perianth_merism", "5"),
    v("bud_width", "c. 4 mm", em = bud),
    "flower | indumentum"
  ),
  C(
    "calyx-tube densely hairy, with 5 lobes, broader than the length, villous",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals 5, 1.8--2.3 x 0.8--1.2 mm, velvety on abaxial surface",
    lw("flower_petal", "1.8--2.3 x 0.8--1.2 mm"),
    "petals | indumentum"
  ),
  C(
    "stamen 5, filament 1--1.5 mm long",
    n("flower_fertile_stamens_count", "5"),
    v("flower_filament_length", "1--1.5 mm")
  ),
  C(
    "Fruits pale green, oblong-ovoid, c. 4 x 2 cm",
    k("fruit_colour", "pale_green", "green", note = green_only),
    k("fruit_shape"),
    lw("fruit", "c. 4 x 2 cm")
  ),
  C("fruit-wall thin", "fruit | size | fruit-wall"),
  C(
    "persistent disc not well-exposed; persistent calyx-lobes prominent, 4--5 mm long",
    "fruit | description | disc and calyx in fruit"
  ),
  C(
    "Seeds ellipsoid, c. 3.8 x 1.8 cm",
    k("seed_shape"),
    lw("seed", "c. 3.8 x 1.8 cm")
  ),
  S("Ecology"),
  C("Flowering in October", months("flowering_time", 10)),
  C("fruiting in June", months("fruiting_time", 6))
)

scortechinii <- taxon(
  "Mastixia pentandra subsp. scortechinii",
  "subspecies",
  region = region,
  P(204),
  C(
    "Tree to 40 m tall, 80 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 40 m"),
    v("plant_diameter_breast_height", "to 80 cm")
  ),
  C("buttresses short", k("stem_base_form")),
  C(
    "Bark grey-brown, smooth to shallowly fissured with horizontal rings and lenticels in rows",
    k("bark_colour"),
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    "bark | surface | horizontal rings and lenticels"
  ),
  C(
    "inner bark yellowish brown to dark yellow, with strong smell of sugarcane",
    "inner bark | colour"
  ),
  C("Sapwood pale yellow to brownish", "sapwood | colour"),
  C(
    "Twigs glabrous, dark brown to black",
    k("stem_hairs"),
    "twigs | colour"
  ),
  C(
    "Leaves alternate, spiral or subopposite",
    k("leaf_phyllotaxis"),
    k("leaf_arrangement")
  ),
  C(
    "stalk stout, 1--2 cm long",
    v("petiole_length", "1--2 cm"),
    "petiole | shape | stout"
  ),
  C(
    "blades obovate to oblong or elliptic, 5--12 x 2.5--5 cm",
    k("leaf_shape"),
    lw("leaf", "5--12 x 2.5--5 cm")
  ),
  C(
    "thickly leathery, glabrous",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C("margin curled inwards", k("leaf_margin_posture")),
  C(
    "apex acute or acuminate but sometimes caudate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate"),
    "leaf | shape | apex caudate has no level"
  ),
  C(
    "lateral veins 4--6 pairs, flattened above",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C(
    "intercostal veins and reticulations faint to inconspicuous on both surfaces",
    "leaf | venation | intercostal veins"
  ),
  C(
    "Inflorescences to 8 cm long, puberulous to villous",
    v("inflorescence_length", "to 8 cm"),
    "inflorescence | indumentum"
  ),
  C(
    "Flowers (4--)5- merous, greenish or yellowish white, buds c. 2 mm diameter",
    n("flower_perianth_merism", "(4--)5"),
    k(
      "flower_colour",
      "greenish white yellowish white",
      "white_cream",
      note = "Read as greenish white or yellowish white."
    ),
    v("bud_width", "c. 2 mm", em = bud)
  ),
  C(
    "calyx-tube puberulous, with (4--)5 lobes, as long as wide",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals (4--)5, 1.2--1.5 x 0.8--1 mm, hairy on the abaxial surface",
    lw("flower_petal", "1.2--1.5 x 0.8--1 mm"),
    "petals | indumentum"
  ),
  C(
    "stamens (4--)5, filament 0.5--0.7 mm long",
    n("flower_fertile_stamens_count", "(4--)5"),
    v("flower_filament_length", "0.5--0.7 mm")
  ),
  C(
    "Fruits green, ripening purple to bluish black",
    k(
      "fruit_colour",
      "purple bluish black",
      "purple blue black",
      note = ripe
    )
  ),
  C(
    "ovoid to oblong, 1.6--3.5 x 0.8--1.2 cm",
    k("fruit_shape"),
    lw("fruit", "1.6--3.5 x 0.8--1.2 cm")
  ),
  C("fruit-wall thick", "fruit | size | fruit-wall"),
  C(
    "persistent disc well-exposed and sometimes bulging; persistent calyx-lobes inconspicuous",
    "fruit | description | disc and calyx in fruit"
  ),
  C(
    "Seeds ovoid, 0.9--1.2 x 0.5--0.8 cm",
    k("seed_shape"),
    lw("seed", "0.9--1.2 x 0.5--0.8 cm")
  ),
  S("Ecology"),
  C(
    "Flowering and fruiting in January--December",
    months("flowering_time", 1:12),
    months("fruiting_time", 1:12)
  )
)

caudatifolia <- taxon(
  "Mastixia rostrata subsp. caudatifolia",
  "subspecies",
  region = region,
  P(205),
  C(
    "Tree to 30 m tall and 50 cm in diameter",
    k("plant_growth_form"),
    v("plant_height", "to 30 m"),
    v("plant_diameter_breast_height", "to 50 cm")
  ),
  C(
    "Bark greyish to chocolate-brown, smooth to occasionally shallowly fissured",
    k("bark_colour"),
    k("bark_texture", "smooth", "smooth", q = "usually"),
    k("bark_texture", "fissured", "furrowed", q = "occasionally")
  ),
  C(
    "inner bark yellowish to pale orange-yellow, fibrous, soft",
    "inner bark | colour"
  ),
  C("Sapwood yellowish", "sapwood | colour"),
  C(
    "Twigs glabrous, grey or grey-brown",
    k("stem_hairs"),
    "twigs | colour"
  ),
  C(
    "Leaves alternate, subopposite or opposite",
    k("leaf_phyllotaxis")
  ),
  C(
    "stalk slender, to 1(--1.5) cm long",
    v("petiole_length", "to 1 cm", q = "usually"),
    v("petiole_length", "to 1.5 cm", q = "extreme_range"),
    k("petiole_shape", "slender", "slender")
  ),
  C(
    "blades elliptic-oblong to elliptic, 4--8(--10) x 2--5 cm",
    k("leaf_shape"),
    lw("leaf", "4--8(--10) x 2--5 cm")
  ),
  C(
    "papery to thinly leathery, glabrous",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C("margin not curled inward", "leaf | margin | posture"),
  C(
    "apex caudate with the tip to 1.5 cm long",
    "leaf | shape | apex caudate has no level",
    "leaf | size | apical tip"
  ),
  C(
    "lateral veins 4--6 pairs, prominent below, sunken above, not looping toward leaf margin",
    "lateral veins | count",
    "lateral veins | arrangement | looped",
    "lateral veins | surface | relief"
  ),
  C(
    "intercostal veins faint to inconspicuous below",
    "leaf | venation | intercostal veins"
  ),
  C(
    "Inflorescences to 6 cm long, subglabrous",
    v("inflorescence_length", "to 6 cm"),
    "inflorescence | indumentum"
  ),
  C(
    "Flowers 4-merous, green-yellow, buds to 1 mm diameter",
    n("flower_perianth_merism", "4"),
    k("flower_colour"),
    v("bud_width", "to 1 mm", em = bud)
  ),
  C(
    "calyx-tube glabrous, with 4 lobes, broader than long, glabrous",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals 4, 1.1--1.3 x 0.7--0.9 mm, glabrous on the abaxial surface",
    lw("flower_petal", "1.1--1.3 x 0.7--0.9 mm"),
    "petals | indumentum"
  ),
  C(
    "stamens 4, filament 1--1.3 mm long",
    n("flower_fertile_stamens_count", "4"),
    v("flower_filament_length", "1--1.3 mm")
  ),
  C("disc yellowish", "disc | colour"),
  C(
    "Fruits ovoid to oblong, 1.5--2.2 x 0.5--1 cm",
    k("fruit_shape"),
    lw("fruit", "1.5--2.2 x 0.5--1 cm")
  ),
  C("fruit-wall thick", "fruit | size | fruit-wall"),
  C(
    "persistent disc not well-exposed; persistent calyx-lobes inconspicuous",
    "fruit | description | disc and calyx in fruit"
  ),
  C(
    "Seeds ellipsoid, 1.3--2 x 0.6--0.8 cm",
    k("seed_shape"),
    lw("seed", "1.3--2 x 0.6--0.8 cm")
  ),
  S("Ecology"),
  C("Flowering in June to October", months("flowering_time", 6:10)),
  C("fruiting in August to March", months("fruiting_time", c(8:12, 1:3)))
)

trichotoma <- taxon(
  "Mastixia trichotoma",
  "species",
  region = region,
  P(205),
  C(
    "Tree to 40 m tall and 50 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 40 m"),
    v("plant_diameter_breast_height", "to 50 cm")
  ),
  C(
    "Bark yellowish grey to grey-brown, smooth to shallowly fissured",
    k("bark_colour", "yellowish grey brown", "yellow grey brown"),
    k("bark_texture")
  ),
  C(
    "inner bark yellowish brown to pale brown",
    "inner bark | colour"
  ),
  C("Sapwood pale white", "sapwood | colour"),
  C(
    "Twigs not distinctly grooved, yellowish brown to pale brown, puberulous to woolly",
    k("stem_hairs"),
    "twigs | colour",
    "twigs | shape | grooved"
  ),
  C("Leaves opposite", k("leaf_phyllotaxis")),
  C(
    "stalk stout or slender, 1--3.5 cm",
    v("petiole_length", "1--3.5 cm"),
    "petiole | shape | stout or slender"
  ),
  C(
    "blades ovate, elliptic, lanceolate to oblong, 5--24 x 2.5--12 cm",
    k("leaf_shape"),
    lw("leaf", "5--24 x 2.5--12 cm")
  ),
  C(
    "thinly to thickly leathery, subglabrous to velvety hairy below",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves")
  ),
  C(
    "base acute, cuneate, obtuse or attenuate",
    k("leaf_base_shape")
  ),
  C(
    "apex acute to acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "lateral veins 5--15 pairs, sunken above, prominent below",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C(
    "intercostal veins reticulate, faintly visible to prominent below",
    "leaf | venation | intercostal veins"
  ),
  C(
    "Inflorescences to 15 cm long, puberulous to woolly",
    v("inflorescence_length", "to 15 cm"),
    "inflorescence | indumentum"
  ),
  C(
    "Flowers 4--5-merous, green to yellowish green",
    n("flower_perianth_merism", "4--5"),
    k("flower_colour", "green yellowish", "green yellow_orange")
  ),
  C("buds 1--2.5 mm diameter", v("bud_width", "1--2.5 mm", em = bud)),
  C(
    "calyx-tube puberulous to villous, with 4 or 5 lobes, as long as wide, puberulous to villous",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals 4 or 5, puberulous to villous on the abaxial surface",
    "petals | indumentum"
  ),
  C("stamens 4 or 5", n("flower_fertile_stamens_count", "4--5")),
  C(
    "Fruits ovoid to ellipsoid, 1.5--3 x 0.6--1.5 cm",
    k("fruit_shape"),
    lw("fruit", "1.5--3 x 0.6--1.5 cm")
  ),
  C("fruit-wall thin", "fruit | size | fruit-wall"),
  P(206),
  C(
    "persistent disc well-exposed and bulging or not; persistent calyx-lobes inconspicuous to slightly prominent",
    "fruit | description | disc and calyx in fruit"
  ),
  C(
    "Seeds ovoid to ellipsoid, 1.3--2.9 x 0.4--1.4 cm",
    k("seed_shape"),
    lw("seed", "1.3--2.9 x 0.4--1.4 cm")
  )
)

own <- bind_rows(
  family,
  mastixia,
  cuspidata,
  eugenioides,
  glauca,
  macrocarpa,
  scortechinii,
  caudatifolia,
  trichotoma
)
one_subsp <- "The only subspecies in Sabah and Sarawak; it carries the description of the species."
key_only <- "Described only in the key to varieties; not scored and nothing inherited."
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = case_when(
      rank == "subspecies" ~ one_subsp,
      block == "Mastixia glauca" ~ "Fruits and seeds unknown.",
      .default = NA_character_
    )
  ) |>
  bind_rows(tibble(
    block = paste(
      "Mastixia trichotoma var.",
      c("maingayi", "korthalsiana", "rhynchocarpa", "clarkeana")
    ),
    rank = "variety",
    status = "key annotation",
    flag = key_only
  ))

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
# Fruits and seeds of Mastixia glauca are unknown (p. 203).
copied <- filter(
  copied,
  !(block == "Mastixia glauca" & str_detect(trait, "^(fruit|seed)"))
)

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
