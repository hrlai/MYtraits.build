# CampbellGasis_1995_2: Juglandaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 233-244.
#
# Input:   the clauses typed below from the text layer of Juglandaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/CampbellGasis_1995_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "CampbellGasis_1995_2"
page_offset <- 226L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
leaflet <- "leaflet"
male <- "male flower"
male_catkin <- "male catkin"
nut <- "nut"
# Paripinnate leaves: every pair is counted.
pairs <- function(x) {
  \(raw) mutate(n("leaflet_count", x)(raw), unit = "pairs")
}
tree <- k("plant_growth_form", "tree", "tree")
buttressed <- k("stem_base_form", "buttresses", "buttressed")
inner_bark <- function(raw) C(raw, "inner bark | colour")
sapwood <- function(raw) C(raw, "sapwood | colour")
# "Leaf rachis A, B to first leaflet": B is the leaf stalk.
rachis <- function(raw, stalk) {
  C(
    raw,
    "rachis | size",
    v(
      "petiole_length",
      stalk,
      note = "Printed as the length of the leaf rachis up to the first leaflet (CampbellGasis_1995_2 question 2)."
    )
  )
}
hairy <- list(
  k("stem_hairs", "hairs", "hairy", em = "twigs"),
  k("leaf_hairs_adult_leaves", "hairs", "hairy", em = leaflet)
)
hairless <- list(
  k("stem_hairs", "without hairs", "glabrous", em = "twigs"),
  k("leaf_hairs_adult_leaves", "without hairs", "glabrous", em = leaflet)
)
twigs_leaves <- function(raw, ...) C(raw, ..., "twigs | indumentum | scales")
size_change <- "leaflet | size | along the rachis"
dried <- "leaflet | colour | when dry"
surfaces <- function(raw) C(raw, "leaflet | indumentum")
base <- function(x, clean = NULL, q = NULL) {
  k("leaf_base_shape", x, clean, em = leaflet, q = q)
}
apex <- function(x, clean = NULL) k("leaf_apex_shape", x, clean, em = leaflet)
margin <- k("leaf_margin", "entire", "entire", em = leaflet)
wavy <- function(x) k("leaf_margin_posture", x, "undulate", em = leaflet)
marginal_vein <- "leaflet | venation | marginal vein"
acumen <- "leaflet | size | acumen"
domatia <- function(raw) C(raw, "leaflet | presence | domatia")
veins <- function(raw) C(raw, "lateral veins | description")
intercostal <- function(raw) C(raw, "intercostal veins | description")
petiolule <- function(raw) C(raw, "petiolule | size", "petiolule | indumentum")
axillary <- k("inflorescence_type", "axillary", "axillary")
flowers_unknown <- "flower | description | not known"
fruiting_catkin <- function(raw) {
  C(raw, "infructescence | size", "infructescence | description")
}
fruit_stalk <- "fruit stalk | size"
wings <- function(raw) C(raw, "fruit bract | size", "fruit bract | description")
nuts <- function(raw, shape, size, hairs, clean = "hairy") {
  C(
    raw,
    shape,
    size,
    k("fruit_surface_hairs", hairs, clean, em = nut)
  )
}
nut_shape <- function(x, clean) k("fruit_shape", x, clean, em = nut)
perianth_lobes <- function(raw) C(raw, "perianth | description")

family <- taxon(
  "Juglandaceae",
  "family",
  P(233),
  C("Trees with aromatic tissues", k("plant_growth_form"), "plant | glands"),
  C(
    "leaves, young twigs and reproductive parts mostly lepidote with golden yellow glandular scales",
    "twigs | indumentum | scales"
  ),
  C(
    "Stipules none",
    k("leaf_stipule_presence", "stipules none", "stipule_absent")
  ),
  C(
    "Leaves spirally arranged, paripinnate",
    k("leaf_arrangement", "spirally arranged", "spiral"),
    k("leaf_compoundness", "paripinnate", "compound"),
    k("leaf_lamina_division", "paripinnate", "pinnately_compound")
  ),
  C("leaflet blade often slightly asymmetric", "leaflet | shape"),
  C(
    "Inflorescence a panicle of catkins, axillary or occasionally terminal",
    k("inflorescence_type", "panicle", "panicle"),
    k("inflorescence_type", "axillary", "axillary", q = "usually"),
    k("inflorescence_type", "terminal", "terminal", q = "occasionally"),
    "inflorescence | description | catkins"
  ),
  C(
    "with flowers of one sex or both sexes in the same inflorescence",
    "inflorescence | sex"
  ),
  C(
    "male catkins usually pendulous; female catkins erect at least initially",
    "inflorescence | arrangement | posture of catkins"
  ),
  C(
    "Flowers unisexual, in axils of 3-lobed bracts; perianth 4-lobed",
    k("flower_structural_sex_type"),
    n("flower_perianth_merism", "4"),
    "bracts | shape"
  ),
  C(
    "male: perianth often reduced or irregular, stamens 4--13 (in Asiatic species) and sessile or on short filaments",
    n("flower_fertile_stamens_count", "4--13", em = male),
    "perianth | description",
    "filaments | size"
  ),
  C(
    "anthers longitudinally dehiscing",
    k("flower_anther_dehiscence", "longitudinally", "longitudinal_slit")
  ),
  C(
    "female: perianth lobes in 2 whorls, partly connate with the 2-carpellate ovary",
    n("flower_perianth_whorls_count", "2", em = "female flower"),
    n("flower_structural_carpels_count", "2"),
    "perianth | fusion | with the ovary"
  ),
  C(
    "carpels 1- locular with an incomplete transverse septum, ovule 1",
    "ovary | description",
    "ovule | count"
  ),
  C("style 1, short or absent", "style | count"),
  C(
    "stigmas 2(--4) in Engelhardia, persistent, papillose, or 4, sessile",
    "stigma | count"
  ),
  C(
    "Fruit a drupe or in Engelhardia a small nut, attached to an enlarged wing-like 3--4-lobed bract",
    k("fruit_type", "drupe nut", "drupe nut"),
    "fruit bract | description"
  ),
  C(
    "Seed 1, without endosperm; cotyledons often much contorted",
    n("seeds_per_fruit", "1"),
    "seed | description | endosperm",
    "cotyledons | shape"
  )
)

engelhardia <- taxon(
  "Engelhardia",
  "genus",
  P(234),
  C(
    "Small to medium-sized evergreen trees to 35 m (exceptionally to 50 m) tall, to 150 cm diameter",
    k("plant_growth_form"),
    k("leaf_phenology", "evergreen", "evergreen"),
    v("plant_height", "to 35 m", q = "usually"),
    v("plant_height", "to 50 m", q = "exceptionally"),
    v("stem_diameter", "to 150 cm")
  ),
  C(
    "bole columnar at first but later often of poor form with short flutes",
    k("stem_base_form", "flutes", "fluted", q = "often"),
    "bole | shape"
  ),
  C(
    "buttresses thin, small, but sometimes large, steep, thick and branching",
    buttressed,
    "buttress | size"
  ),
  C(
    "crown generally oblong to hemispherical, rather obtuse, with somewhat twisted branches",
    "crown | shape"
  ),
  C(
    "Bark from pale grey through brown-grey to red-brown, smooth to fissured, peeling off in small, rectangular, papery flakes, often purplish",
    k("bark_colour", "pale grey brown-grey red-brown", "grey brown red"),
    k("bark_texture", "smooth fissured flakes", "smooth furrowed flaky"),
    "bark | colour | often purplish"
  ),
  inner_bark("inner bark from yellow to pinkish to brown, fibrous"),
  sapwood("Sapwood white to yellow, soft to hard"),
  C(
    "Young twigs, leaves and inflorescences covered in golden or orange scurfy scales and pale yellow and orange hairs (visible with a X10 hand lens)",
    k("stem_hairs", "hairs", "hairy", em = "young twigs"),
    "twigs | indumentum | scales",
    "leaflet | indumentum"
  ),
  C(
    "Twigs often with conspicuous leaf-scars and cream to orange lenticels",
    "twigs | description"
  ),
  C(
    "Leaves often with a small protuberance at the apex of the rachis",
    "rachis | description"
  ),
  C(
    "leaflets 2--7 pairs, alternate to subopposite, sessile or stalked",
    pairs("2--7"),
    k(
      "leaf_phyllotaxis",
      "alternate to subopposite",
      "alternate opposite",
      em = leaflet
    ),
    "petiolule | presence"
  ),
  C("base often unequal", base("unequal", "oblique", q = "often")),
  C("veins often faintly looping near margin", "lateral veins | description"),
  surfaces("above glabrous to scaly, below variously scaly and hairy"),
  domatia(
    "vein axils often with tufted domatia (visible with a X10 hand lens)"
  ),
  C(
    "Inflorescences so far known with flowers of only one sex",
    "inflorescence | sex"
  ),
  C(
    "Flowers 4- merous, tiny, often yellow or green, perianth inconspicuous",
    n("flower_perianth_merism", "4"),
    k("flower_colour", "yellow or green", "yellow_orange green", q = "often"),
    "flower | size | tiny"
  ),
  C(
    "male: stamens 4--13, attached to the fused perianth-bract structure",
    n("flower_fertile_stamens_count", "4--13", em = male),
    "stamens | description"
  ),
  C(
    "female: perianth partly connate with the ovary and fused to a small one-sided 3-lobed bract, ovule erect and conical with a broad base",
    "perianth | fusion | with the ovary and bract",
    "ovule | description"
  ),
  C(
    "Fruits attached to a 3--4-lobed bract; bract membranous, dry",
    "fruit bract | description"
  ),
  C(
    "the abaxial and lateral wings with midribs and reticulate venation, the abaxial wing the largest, a smaller adaxial bract often present",
    k(
      "dispersal_appendage",
      "wings",
      "wing_or_plume",
      note = "Wings of the bract attached to the nut."
    ),
    "fruit bract | description"
  ),
  C(
    "nut small, attached to base of bract",
    k("fruit_type", "nut", "nut")
  ),
  C(
    "pericarp set with scales or hairs, or both",
    "nut | indumentum"
  ),
  S("Ecology"),
  C(
    "Often shortly deciduous and then flowering",
    k("leaf_phenology", "deciduous", "deciduous", q = "often")
  ),
  C(
    "The fruits are at least partially dispersed by wind",
    k(
      "dispersal_syndrome",
      "dispersed by wind",
      "anemochory",
      q = "at least partially"
    )
  )
)

apoensis <- taxon(
  "Engelhardia apoensis",
  "species",
  region = region,
  P(237),
  C(
    "Tree to 50 m tall and 150 cm diameter",
    tree,
    v("plant_height", "to 50 m"),
    v("stem_diameter", "to 150 cm")
  ),
  C("bole often straight", "bole | shape"),
  C("buttresses to 4 m tall and 1.5 m out", buttressed, "buttress | size"),
  C("crown spreading to dense", "crown | shape"),
  C("Bark grey-brown to reddish brown", k("bark_colour")),
  inner_bark(
    "inner bark pink with white wedges to purplish and reddish brown, soft"
  ),
  sapwood("Sapwood pale yellow to white"),
  twigs_leaves(
    "Twigs, leaves and inflorescences set with golden to orange scales and pale yellow hairs",
    hairy
  ),
  rachis(
    "Leaf rachis (8--)13--23(--32) cm long, 3.5--11 cm to first leaflet, thickened at base, densely to occasionally covered in scales and occasional hairs",
    "3.5--11 cm"
  ),
  C(
    "leaflets (3--)4--5(--7) pairs, alternate, ovate to lanceolate, (5--)9--13(--16) x (2.2--)3--4(--6) cm",
    pairs("(3--)4--5(--7)"),
    k("leaf_phyllotaxis", "alternate", "alternate", em = leaflet),
    k("leaf_shape", "ovate to lanceolate", em = leaflet),
    lw("leaflet", "(5--)9--13(--16) x (2.2--)3--4(--6) cm")
  ),
  C(
    "gradually decreasing a little in size towards base, drying orange-brown to dark chocolate-brown below",
    size_change,
    dried
  ),
  C("thinly leathery", k("leaf_constitution", em = leaflet)),
  surfaces(
    "upper side with occasional scales and hairs, lower side with occasional to dense scales, only midrib and lamina hairy"
  ),
  C(
    "base rounded to subcordate, unequal",
    base("rounded to subcordate unequal", "rounded cordate oblique")
  ),
  C(
    "margin toothed irregularly, at least in lower half, often inrolling",
    k("leaf_margin", "toothed", "toothed", em = leaflet),
    "leaflet | shape | margin inrolling"
  ),
  C("apex acute", apex("acute", "acute")),
  domatia("tufted domatia occasional to frequent in vein axils with midrib"),
  veins("lateral veins 9--16(--18) pairs, above and below visible"),
  intercostal(
    "intercostal veins net- to ladder-like, above visible, below sometimes invisible"
  ),
  petiolule(
    "petiolule (1--)2--3(--4) mm long, with dense to occasional scales and hairs"
  ),
  C(
    "Inflorescences axillary, scaly and hairy",
    axillary,
    "inflorescence | indumentum"
  ),
  C(
    "male catkins 9--20 cm long, peduncle densely scaly and hairy",
    v("inflorescence_length", "9--20 cm", em = male_catkin),
    "peduncle | indumentum"
  ),
  C(
    "stamens 9, anthers scaly and hairy",
    n("flower_fertile_stamens_count", "9", em = male),
    "anthers | indumentum"
  ),
  fruiting_catkin(
    "fruiting catkins (8--)12--19(--30) cm long, peduncle and rachis scaly and hairy"
  ),
  C("Fruits sessile to 3-mm-stalked", fruit_stalk),
  wings(
    "bracts with hairs and scales, abaxial wings 55--75 x 12--15 mm, lateral wings 28--35 x 8 mm, adaxial lobes entire to shallowly 4-lobed, hiding top of nut"
  ),
  nuts(
    "nuts ovoid, 6--14 x 5--6 mm, densely covered in long, soft hairs, without scales",
    nut_shape("ovoid", "ovoid"),
    lw("fruit", "6--14 x 5--6 mm", em = nut),
    "hairs"
  ),
  perianth_lobes(
    "perianth-lobes adnate to the style, tiny, inconspicuous, not hiding the stigmas"
  )
)

danumensis <- taxon(
  "Engelhardia danumensis",
  "species",
  region = region,
  P(238),
  C(
    "Tree to 35 m tall and 60 cm diameter",
    tree,
    v("plant_height", "to 35 m"),
    v("stem_diameter", "to 60 cm")
  ),
  C(
    "buttresses thin, plank-like, c. 1 m tall and 2 m out",
    buttressed,
    "buttress | size"
  ),
  C(
    "Bark dark chocolate-brown",
    k("bark_colour", "dark chocolate-brown", "brown_dark")
  ),
  inner_bark(
    "inner bark orange-brown, cut wood and bark smelling like coconut water"
  ),
  sapwood("Sapwood white, hard"),
  twigs_leaves(
    "Twigs and leaves covered with golden scales but without hairs",
    hairless
  ),
  rachis(
    "Leaf rachis 4--10 cm long, 2.8--4.2 cm to first leaflet, blackish, not thickened at base, scales occasional",
    "2.8--4.2 cm"
  ),
  C(
    "leaflets 2--3 pairs, alternate to subopposite, elliptic, 2.4--7 x 1.5--1.5 cm",
    pairs("2--3"),
    k(
      "leaf_phyllotaxis",
      "alternate to subopposite",
      "alternate opposite",
      em = leaflet
    ),
    k("leaf_shape", "elliptic", "elliptical", em = leaflet),
    v("leaflet_length", "2.4--7 cm"),
    "leaflet | size | width printed 1.5--1.5 cm (CampbellGasis_1995_2 question 1)"
  ),
  C(
    "decreasing to about half the size towards base, drying dark brown to blackish below",
    size_change,
    dried
  ),
  C(
    "thin, papery",
    k("leaf_constitution", "papery", "chartaceous", em = leaflet)
  ),
  surfaces(
    "upper side glabrous, lower side with occasional to scattered scales all over"
  ),
  C("base acute to wedge-shaped, subequal", base("acute to wedge-shaped")),
  C(
    "margin entire, undulate, marginal vein not thickened",
    margin,
    wavy("undulate"),
    marginal_vein
  ),
  C(
    "apex acute to shortly acuminate, acumen to 5 mm long",
    apex("acute to shortly acuminate", "acute acuminate"),
    acumen
  ),
  domatia("tufted domatia occasional in vein axils with the midrib"),
  veins("lateral veins 8--12 pairs, raised on both sides, conspicuous"),
  intercostal(
    "intercostal veins net-like, obscure on both sides, areoles obscure"
  ),
  petiolule(
    "petiolule absent to 1 mm long, glabrous or with occasional scales"
  ),
  C("Inflorescences axillary, flowers not known", axillary, flowers_unknown),
  fruiting_catkin(
    "fruiting catkins 14--18 cm long, peduncle and rachis slender, angular, with golden scales and hairs"
  ),
  C("Fruits sessile to 1-mm-stalked", fruit_stalk),
  wings(
    "bracts covered in scales and a few hairs, abaxial wings 19--30 x 6--9 mm, lateral wings 8--11 x 3--4mm, adaxial lobe shallowly cleft in the middle, often hiding the top of the nut"
  ),
  nuts(
    "nuts globose c. 3 mm across, covered in golden scales and short golden hairs",
    nut_shape("globose", "globoid"),
    v("fruit_width", "c. 3 mm", em = nut),
    "hairs"
  ),
  perianth_lobes(
    "perianth-lobes on the nut apex ovate, free from style; not hiding the stigmas"
  )
)

kinabaluensis <- taxon(
  "Engelhardia kinabaluensis",
  "species",
  region = region,
  P(238),
  C(
    "Tree to 24 m tall and 35 cm diameter",
    tree,
    v("plant_height", "to 24 m"),
    v("stem_diameter", "to 35 cm")
  ),
  C("Bark grey to blackish", k("bark_colour")),
  inner_bark("inner bark yellow to pale white, exudate yellowish"),
  sapwood("Sapwood cream"),
  twigs_leaves(
    "Twigs, leaves and inflorescences set with golden scales but without hairs",
    hairless
  ),
  rachis(
    "Leaf rachis 3.7--8 cm long, black, 1.5--3.5 cm to first leaflet, thickened at base, occasionally with scales",
    "1.5--3.5 cm"
  ),
  C(
    "leaflets 2--3 pairs, subopposite, elliptic to obovate or falcate, 1.5--6.2 x 0.7--2.8 cm",
    pairs("2--3"),
    k("leaf_phyllotaxis", "subopposite", "opposite", em = leaflet),
    k("leaf_shape", "elliptic to obovate or falcate", em = leaflet),
    lw("leaflet", "1.5--6.2 x 0.7--2.8 cm")
  ),
  P(239),
  C(
    "not decreasing in size towards base, drying grey-brown to orange-brown below",
    size_change,
    dried
  ),
  C(
    "leathery, upper side glabrous, lower side glabrous to sparsely scaly all over",
    k("leaf_constitution", "leathery", "coriaceous", em = leaflet),
    "leaflet | indumentum"
  ),
  C(
    "base acute to round, very unequal",
    base("acute to round, very unequal", "acute rounded oblique")
  ),
  C(
    "margin entire and wavy with thickened marginal vein",
    margin,
    wavy("wavy"),
    marginal_vein
  ),
  C(
    "apex acute to shortly acuminate, acumen to 2 mm long",
    apex("acute to shortly acuminate", "acute acuminate"),
    acumen
  ),
  domatia("tufted domatia absent to rare in vein axils with midrib"),
  veins(
    "lateral veins 5--7 pairs, flat to occasionally impressed above, often obscure"
  ),
  intercostal(
    "intercostal veins net-like, coarse, areoles visible and strongly prominent under X10 magnification"
  ),
  petiolule("petiolule 2--3 mm, glabrous or occasionally with scales"),
  C("Inflorescences axillary; flowers not known", axillary, flowers_unknown),
  fruiting_catkin(
    "fruiting catkins 7--10 cm long, the rachis scaly and hairy"
  ),
  C("Fruit stalk 1--2 mm long", fruit_stalk),
  wings(
    "bract occasionally scaly, hairs absent, abaxial wings 20--24 x 5--6 mm, lateral wings 8--12 x 2--3 mm, adaxial lobes deeply cleft in the middle, not hiding the top of the nut"
  ),
  nuts(
    "nuts transversely ellipsoid, 2--3 x 3--4 mm, with golden scales and short, golden hairs",
    nut_shape("transversely ellipsoid", "ellipsoid"),
    lw("fruit", "2--3 x 3--4 mm", em = nut),
    "hairs"
  ),
  perianth_lobes(
    "perianth-lobes on the nut apex linear, free from style, not hiding the stigmas"
  )
)

mendalomensis <- taxon(
  "Engelhardia mendalomensis",
  "species",
  region = region,
  P(239),
  C(
    "Tree to 35 m tall and 80 cm diameter",
    tree,
    v("plant_height", "to 35 m"),
    v("stem_diameter", "to 80 cm")
  ),
  C("buttresses to 3 m high and 4 m out", buttressed, "buttress | size"),
  C(
    "Bark pale brown-grey",
    k("bark_colour", "pale brown-grey", "brown grey")
  ),
  inner_bark("inner bark pale yellow to orange-brown"),
  sapwood("Sapwood cream-white to yellowish"),
  twigs_leaves(
    "Twigs and leaves covered in golden scales, without hairs",
    hairless
  ),
  rachis(
    "Leaf rachis 6--14 cm long, 2.2--6 cm to first leaflet, blackish, thickened at base, occasionally with scales and scant hairs",
    "2.2--6 cm"
  ),
  C(
    "leaflets (3--)4--5 pairs, subopposite, ovate to lanceolate or falcate, 4--11 x 2--4 cm",
    pairs("(3--)4--5"),
    k("leaf_phyllotaxis", "subopposite", "opposite", em = leaflet),
    k("leaf_shape", "ovate to lanceolate or falcate", em = leaflet),
    lw("leaflet", "4--11 x 2--4 cm")
  ),
  C(
    "often decreasing to about two-thirds to half the size towards base, drying dark brown to blackish below",
    size_change,
    dried
  ),
  C("thinly leathery", k("leaf_constitution", em = leaflet)),
  surfaces("occasionally with scales but no hairs all over on both sides"),
  C(
    "base acute or rarely round, very unequal",
    base("acute", "acute", q = "usually"),
    base("round", "rounded", q = "rarely"),
    base("very unequal", "oblique")
  ),
  C(
    "margin entire, slightly wavy, with thickened marginal vein",
    margin,
    "leaflet | shape | margin slightly wavy",
    marginal_vein
  ),
  C(
    "apex acute to long-acuminate, acumen to 10 mm long",
    apex("acute to long-acuminate", "acute acuminate"),
    acumen
  ),
  domatia("tufted domatia occasional to absent in vein axils with midrib"),
  veins(
    "lateral veins 7--11 pairs, above raised but rather obscure, below raised, conspicuous"
  ),
  intercostal("intercostal veins net-like, areoles on both sides obscure"),
  petiolule("petiolules 1--4 mm long with scattered scales"),
  C("Inflorescences axillary, flowers not known", axillary, flowers_unknown),
  fruiting_catkin(
    "fruiting catkins 13--30 cm, peduncle and rachis quite stout, angular, drying blackish, scaly and hairy"
  ),
  C("Fruits sessile to 1-mm-stalked", fruit_stalk),
  wings(
    "bracts with scales and hairs, abaxial wing 21--50 x 8--10 mm, lateral wings 11--18 x 4--6 mm, adaxial lobes subtruncate (the margin sometimes wavy), often hiding the top of the nut"
  ),
  nuts(
    "nuts transversely ellipsoid, 3--4 x 4--5 mm, set with golden scales and scattered, short golden hairs",
    nut_shape("transversely ellipsoid", "ellipsoid"),
    lw("fruit", "3--4 x 4--5 mm", em = nut),
    "hairs"
  ),
  perianth_lobes(
    "perianth-lobes on the nut apex ovate, free from style, not hiding the stigmas"
  )
)

mersingensis <- taxon(
  "Engelhardia mersingensis",
  "species",
  region = region,
  P(240),
  C(
    "Tree to 30 m tall and 70 cm diameter",
    tree,
    v("plant_height", "to 30 m"),
    v("stem_diameter", "to 70 cm")
  ),
  C(
    "buttresses tall, sinuate and branching",
    buttressed,
    "buttress | shape"
  ),
  C(
    "Bark pale orange-brown, thin, powdery",
    k("bark_colour", "pale orange-brown", "orange brown"),
    "bark | texture | thin, powdery"
  ),
  twigs_leaves(
    "Twigs, leaves and inflorescences set with golden and orange scales, but without hairs",
    hairless
  ),
  rachis(
    "Leaf rachis 4.5--14 cm long, 2.5--4.5 cm to first leaflet, black, thickened at base, occasionally with scales, without hairs",
    "2.5--4.5 cm"
  ),
  C(
    "leaflets 3--4 pairs, alternate to opposite, elliptic to obovate, 4.5--11 x 2.5--4.8 cm",
    pairs("3--4"),
    k(
      "leaf_phyllotaxis",
      "alternate to opposite",
      "alternate opposite",
      em = leaflet
    ),
    k("leaf_shape", "elliptic to obovate", em = leaflet),
    lw("leaflet", "4.5--11 x 2.5--4.8 cm")
  ),
  C("drying orange-brown to blackish below", dried),
  C(
    "chartaceous, upper side glabrous, lower side occasionally scaly all over",
    k("leaf_constitution", "chartaceous", "chartaceous", em = leaflet),
    "leaflet | indumentum"
  ),
  C(
    "base acute to round, subequal to very unequal",
    base("acute to round", "acute rounded"),
    "leaflet | shape | base subequal to very unequal"
  ),
  C(
    "margin entire, slightly wavy, with thickened marginal vein",
    margin,
    "leaflet | shape | margin slightly wavy",
    marginal_vein
  ),
  C(
    "apex acute to acuminate, acumen to 9 mm long",
    apex("acute to acuminate", "acute acuminate"),
    acumen
  ),
  domatia("tufted domatia occasionally in vein axils with midrib"),
  veins(
    "lateral veins 7--12 pairs, impressed or keeled above, below raised"
  ),
  intercostal(
    "intercostal veins net-like, areoles only slightly visible under X10 magnification"
  ),
  petiolule("petiolules 1--2 mm long, with scattered scales"),
  C(
    "Inflorescences terminal or axillary, flowers not known",
    k("inflorescence_type", "terminal axillary", "terminal axillary"),
    flowers_unknown
  ),
  fruiting_catkin(
    "fruiting catkins 9.5--20 cm long, peduncle and rachis quite stout, angular, drying dark brown or blackish, scaly and hairy"
  ),
  C("Fruits sessile to 0.5-mm-stalked", fruit_stalk),
  wings(
    "bracts glabrous to scaly, without hairs, abaxial wings 20--31 x 7--10 mm, lateral wings 9--16 x 4--6 mm, adaxial lobes not developed and not hiding the nut"
  ),
  nuts(
    "nuts transversely ellipsoid, 3 x 4--6 mm, with scales and a few short hairs present",
    nut_shape("transversely ellipsoid", "ellipsoid"),
    lw("fruit", "3 x 4--6 mm", em = nut),
    "hairs"
  ),
  perianth_lobes(
    "perianth-lobes on nut apex linear, free from style, not hiding the stigmas"
  )
)

rigida <- taxon(
  "Engelhardia rigida",
  "species",
  region = region,
  P(241),
  C(
    "Tree to 50 m tall, and 90 cm in diameter",
    tree,
    v("plant_height", "to 50 m"),
    v("stem_diameter", "to 90 cm")
  ),
  C("buttresses to 3 m high and 2 m out", buttressed, "buttress | size"),
  C(
    "Bark pale brown-grey to reddish brown, soft",
    k("bark_colour", "pale brown-grey to reddish brown", "brown grey red"),
    "bark | texture | soft"
  ),
  inner_bark("inner bark white, orange-yellow to brownish, soft"),
  sapwood("Sapwood white"),
  twigs_leaves(
    "Twigs, leaves and inflorescences set with golden to orange scales and pale yellow hairs",
    hairy
  ),
  rachis(
    "Leaf rachis (1--)2--6(--21) cm long, 1.5--2.5 cm to first leaflet, blackish, thickened at base, sometimes densely scaly and hairy",
    "1.5--2.5 cm"
  ),
  C(
    "leaflets typically 2--3 pairs, opposite, ovate to elliptic, 1.5--7.1(--16.5) x 1.4--4(--7.5) cm",
    \(raw) set_q(pairs("2--3")(raw), "typically"),
    k("leaf_phyllotaxis", "opposite", "opposite", em = leaflet),
    k("leaf_shape", "ovate to elliptic", em = leaflet),
    lw("leaflet", "1.5--7.1(--16.5) x 1.4--4(--7.5) cm")
  ),
  C("often drying orange-brown to brown below", dried),
  C(
    "thickly leathery, often somewhat bullate",
    k("leaf_constitution", "leathery", "coriaceous", em = leaflet),
    "leaflet | surface | bullate"
  ),
  C("base acute to wedge-shaped, subequal", base("acute to wedge-shaped")),
  C(
    "margin entire, with thickened marginal vein, sometimes inrolled",
    margin,
    marginal_vein,
    "leaflet | shape | margin inrolled"
  ),
  C(
    "apex shortly acuminate, acumen 1--2 mm long",
    apex("shortly acuminate", "acuminate"),
    acumen
  ),
  domatia("tufted domatia occasional to frequent in vein axils with midrib"),
  surfaces(
    "midrib on upper and lower sides glabrous to densely scaly and hairy"
  ),
  veins("lateral veins 6--9 pairs, distinct on both sides"),
  intercostal("intercostal veins ladder-like, indistinct on both sides"),
  petiolule(
    "petiolules rarely absent to 3(--5) mm long, with scant to dense scales and sometimes hairs"
  ),
  C(
    "Inflorescences axillary on leafy and older leafless twigs, scaly and hairy",
    axillary,
    "inflorescence | indumentum"
  ),
  C(
    "male catkins 1.5--6 cm long, perianth-lobes narrowly triangular to completely reduced",
    v("inflorescence_length", "1.5--6 cm", em = male_catkin),
    "perianth | description"
  ),
  C(
    "stamens (3--)4--6(--7) with anthers equal or unequal, 0.5--1 mm long, more or less white hairy",
    n("flower_fertile_stamens_count", "(3--)4--6(--7)", em = male),
    v("flower_anther_length", "0.5--1 mm"),
    "anthers | indumentum"
  ),
  fruiting_catkin(
    "fruiting catkins (6--)10--15(--22) cm long, peduncle and rachis slender, round, more or less densely scaly and hairy"
  ),
  C("Fruits 0.5--1-mm-stalked", fruit_stalk),
  wings(
    "bracts scaly and hairy, abaxial wings 20--60 x 3--8 mm, lateral wings 12--14 x 3--4 mm, adaxial lobes orbicular or absent so the top of the nut is sometimes exposed"
  ),
  nuts(
    "nuts globose, c. 3.5 x 4 mm, densely covered by long, soft hairs, but without scales",
    nut_shape("globose", "globoid"),
    lw("fruit", "c. 3.5 x 4 mm", em = nut),
    "hairs"
  ),
  perianth_lobes(
    "perianth-lobes on the nut apex ovate, free from style, not hiding the stigmas"
  )
)

roxburghiana <- taxon(
  "Engelhardia roxburghiana",
  "species",
  region = region,
  P(242),
  C(
    "Tree to 35 m tall and 70 cm diameter",
    tree,
    v("plant_height", "to 35 m"),
    v("stem_diameter", "to 70 cm")
  ),
  C(
    "buttresses to 2 m high, thin, branching",
    buttressed,
    "buttress | size"
  ),
  C("crown dense or spreading", "crown | shape"),
  C(
    "Bark fawn to dark chocolate-brown or black",
    k("bark_colour", "dark chocolate-brown or black", "brown_dark black"),
    "bark | colour | fawn"
  ),
  inner_bark("inner bark yellow to reddish brown, soft, moist"),
  C("exudate clear, white", "exudate | colour"),
  sapwood("Sapwood white to pale yellow"),
  twigs_leaves(
    "Twigs often with crusts of white exudate, together with leaves and inflorescences set with golden to orange scales and pale yellow to orange hairs",
    k("stem_hairs", "hairs", "hairy", em = "twigs"),
    "leaflet | indumentum | hairs of the leaves, but veins without hairs"
  ),
  rachis(
    "Leaf rachis (5.5--)6--14(--17) cm long, 3.4--9.5 cm to first leaflet, thickened at base, scantily to densely scaly and hairy",
    "3.4--9.5 cm"
  ),
  C(
    "leaflets 2--3(--4) pairs, alternate to subopposite, ovate to lanceolate, (5--)10--16(--23) x (1.4--)3.5--5(--8) cm",
    pairs("2--3(--4)"),
    k(
      "leaf_phyllotaxis",
      "alternate to subopposite",
      "alternate opposite",
      em = leaflet
    ),
    k("leaf_shape", "ovate to lanceolate", em = leaflet),
    lw("leaflet", "(5--)10--16(--23) x (1.4--)3.5--5(--8) cm")
  ),
  C(
    "gradually decreasing in size towards base, drying greenish to greyish brown or brown below",
    size_change,
    dried
  ),
  C("leathery", k("leaf_constitution", em = leaflet)),
  C(
    "base acute to wedge-shaped, very unequal, often somewhat decurrent",
    base("acute to wedge-shaped, very unequal", "acute cuneate oblique"),
    "leaflet | shape | base somewhat decurrent"
  ),
  C(
    "margin entire, slightly wavy, with thickened marginal veins, sometimes inrolled",
    margin,
    marginal_vein,
    "leaflet | shape | margin slightly wavy, inrolled"
  ),
  C(
    "apex long-acuminate, acumen 10--17 mm long",
    apex("long-acuminate", "acuminate"),
    acumen
  ),
  domatia("tufted domatia absent to rare in the vein axils with the midrib"),
  surfaces(
    "midrib and veins above with occasional to scattered scales, below with occasional to dense scales but without hairs"
  ),
  veins("lateral veins 8--12 pairs, above raised to flat, below raised"),
  intercostal(
    "intercostal veins ladder-like, distinct above, indistinct below, areoles distinct above and below"
  ),
  petiolule(
    "petiolules (1--)6--10(--12) mm long thickened at base, sparsely to densely scaly and hairy"
  ),
  C(
    "Inflorescences terminal on lateral twigs, paniculate",
    k("inflorescence_type", "terminal paniculate", "terminal panicle")
  ),
  C(
    "male catkins 8--10 per inflorescence, 9--10 cm long, peduncle slender, scaly but without hairs",
    v("inflorescence_length", "9--10 cm", em = male_catkin),
    "inflorescence | count | male catkins",
    "peduncle | indumentum"
  ),
  C("perianth-lobes 1--1.5 mm across", "perianth | size"),
  C(
    "stamens 8--12, inserted (2--)3 at the base of each perianth-lobe",
    n("flower_fertile_stamens_count", "8--12", em = male),
    "stamens | arrangement"
  ),
  C(
    "anthers equal, c. 0.5 mm long",
    v("flower_anther_length", "c. 0.5 mm")
  ),
  C(
    "filaments equal to unequal, 0.3--0.5 mm long, glabrous, faintly sweet scented",
    v("flower_filament_length", "0.3--0.5 mm"),
    k(
      "flower_scent_production",
      "sweet scented",
      "scent_produced",
      em = male
    ),
    "filaments | indumentum"
  ),
  fruiting_catkin(
    "fruiting catkins 10--17(--23) cm long, peduncle and rachis slender, scaly and densely hairy"
  ),
  C("Fruit stalk 4--5(--8) mm long", fruit_stalk),
  wings(
    "bracts scaly but without hairs, abaxial wings 28--45(--55) x 5--8 mm, lateral wings 21 x 5--6 mm, adaxial lobes not developed so nut is visible"
  ),
  nuts(
    "nuts globose, 4--5 x 4--5 mm, with scales but without hairs",
    nut_shape("globose", "globoid"),
    lw("fruit", "4--5 x 4--5 mm", em = nut),
    "without hairs",
    "glabrous"
  ),
  perianth_lobes(
    "perianth-lobes at the nut apex ovate, enclosing the 4 sessile stigmas"
  )
)

serrata <- taxon(
  "Engelhardia serrata",
  "species",
  region = region,
  P(243),
  C(
    "Tree to 30 (--45) m tall, 120 cm diameter",
    tree,
    v("plant_height", "to 30(--45) m"),
    v("stem_diameter", "to 120 cm")
  ),
  C("buttresses to 3--4 m high and 3 m out", buttressed, "buttress | size"),
  C("Bark light to dark grey to reddish brown", k("bark_colour")),
  inner_bark(
    "inner bark from pinkish brown to orange- and reddish brown, soft"
  ),
  sapwood("Sapwood yellowish to white"),
  twigs_leaves(
    "Twigs, leaves and inflorescences set with golden and orange scales and pale yellow hairs",
    hairy
  ),
  rachis(
    "Leaf rachis (2.6--)5--18(--24) cm long, 1.2--3.1 cm to first leaflet, slightly thickened at base, densely to scantily covered with scales and hairs",
    "1.2--3.1 cm"
  ),
  C(
    "leaflets (2--)3--6(--9) pairs, alternate to subopposite, oblong to lanceolate in young trees to obovate in older trees, (1--)2--15(--20.5) x (0.5--)1--4(--8) cm",
    pairs("(2--)3--6(--9)"),
    k(
      "leaf_phyllotaxis",
      "alternate to subopposite",
      "alternate opposite",
      em = leaflet
    ),
    k(
      "leaf_shape",
      "obovate",
      "obovate",
      em = leaflet,
      note = "Older trees."
    ),
    lw("leaflet", "(1--)2--15(--20.5) x (0.5--)1--4(--8) cm"),
    "leaflet | shape | young trees"
  ),
  C(
    "often decreasing to about half the size towards base, drying from ochre-brown to dark brown below",
    size_change,
    dried
  ),
  C(
    "chartaceous in young trees to leathery in older trees",
    k(
      "leaf_constitution",
      "leathery",
      "coriaceous",
      em = leaflet,
      note = "Older trees."
    ),
    "leaflet | texture | young trees"
  ),
  surfaces(
    "upper side with only the midrib and veins sparsely to densely scaly and hairy, lower side with scattered to dense scales and sparse hairs all over"
  ),
  C(
    "base acute to wedge-shaped, rarely rounded, subequal",
    base("acute to wedge-shaped", q = "usually"),
    base("rounded", "rounded", q = "rarely")
  ),
  C(
    "margin regularly to irregularly toothed at least in upper third",
    k("leaf_margin", "toothed", "toothed", em = leaflet)
  ),
  C(
    "apex short- to long-acuminate, acumen 1--5 mm long",
    apex("short- to long-acuminate", "acuminate"),
    acumen
  ),
  domatia("tufted domatia frequent in vein axils with midrib"),
  veins(
    "lateral veins 4--15 pairs, fewer in older trees, above distinct or not, raised to flat"
  ),
  intercostal("intercostal veins net-like, above and below distinct or not"),
  petiolule(
    "petiolules absent to 1(--3) mm long, occasionally with dense scales and hairs"
  ),
  C(
    "Inflorescences axillary on leafy or older leafless twigs, scaly and hairy",
    axillary,
    "inflorescence | indumentum"
  ),
  C(
    "male catkins 2--3 per inflorescence, 3--13 cm long, perianth-lobes more or less completely reduced",
    v("inflorescence_length", "3--13 cm", em = male_catkin),
    "inflorescence | count | male catkins",
    "perianth | description"
  ),
  C(
    "stamens (3--) 5--7, anthers sometimes unequal and 0.5--1 mm long",
    n("flower_fertile_stamens_count", "(3--)5--7", em = male),
    v("flower_anther_length", "0.5--1 mm")
  ),
  C(
    "filaments sessile to 0.3 mm long and sparsely hirsute",
    v("flower_filament_length", "to 0.3 mm"),
    "filaments | indumentum"
  ),
  fruiting_catkin(
    "fruiting catkins 9--14(--30) cm long, peduncle and rachis stout, angular, densely covered with scales and hairs"
  ),
  C("Fruits sessile to 1-mm-stalked", fruit_stalk),
  wings(
    "bracts glabrous or scaly and hairy; abaxial wings 16--40 x 6--11 mm, lateral wings 6--12 x 3--6 mm, adaxial lobe frilled to shallowly 2--3-lobed, often hiding the top of the nut"
  ),
  nuts(
    "nuts globose, c. 3 mm across, sometimes with a few scales, densely covered in stiff, long hairs",
    nut_shape("globose", "globoid"),
    v("fruit_width", "c. 3 mm", em = nut),
    "hairs"
  ),
  perianth_lobes(
    "perianth-lobes on nut apex ovate, free from style, not hiding the stigmas"
  )
)

aceriflora <- taxon(
  "Engelhardia spicata var. aceriflora",
  "variety",
  region = region,
  P(244),
  C(
    "Tree to 40 m tall, 280 cm diameter",
    tree,
    v("plant_height", "to 40 m"),
    v("stem_diameter", "to 280 cm")
  ),
  C(
    "buttresses sometimes present, to 3 m tall",
    k("stem_base_form", "buttresses", "buttressed", q = "sometimes"),
    "buttress | size"
  ),
  C("crown dense, rounded", "crown | shape"),
  C(
    "Bark light brown-grey",
    k("bark_colour", "light brown-grey", "brown grey")
  ),
  twigs_leaves(
    "Twigs with pale golden scales and hairs",
    k("stem_hairs", "hairs", "hairy", em = "twigs")
  ),
  rachis(
    "Leaf rachis (5.5--)10--30 cm long, to 5.5 cm to first leaflet, slightly thickened at base, brown or blackish, glabrous to scaly and hairy",
    "to 5.5 cm"
  ),
  C(
    "leaflets (2--)3--5(--7) pairs, subopposite to opposite, oblong to lanceolate, (6--)4--16(--30) x (3--)1.5--6(--8) cm",
    pairs("(2--)3--5(--7)"),
    k("leaf_phyllotaxis", "subopposite to opposite", "opposite", em = leaflet),
    k("leaf_shape", "oblong to lanceolate", em = leaflet),
    \(raw) {
      add_note(
        lw("leaflet", "4--16(--30) x 1.5--6(--8) cm")(raw),
        "The lower extremes in brackets, 6 and 3 cm, are larger than the ranges and not scored (CampbellGasis_1995_2 question 1)."
      )
    }
  ),
  C(
    "not decreasing in size towards base, leathery",
    k("leaf_constitution", "leathery", "coriaceous", em = leaflet),
    size_change
  ),
  C(
    "upper and lower sides glabrous to sparsely scaly to very hirsute, or both scaly and hairy, especially on the midrib and veins on the lower side",
    k(
      "leaf_hairs_adult_leaves",
      "glabrous hirsute",
      "glabrous hairy",
      em = leaflet
    )
  ),
  C(
    "base rounded to subcordate, very unequal",
    base("rounded to subcordate, very unequal", "rounded cordate oblique")
  ),
  C("margin entire, wavy", margin, wavy("wavy")),
  C(
    "apex shortly acuminate, tip obtuse to acute",
    apex("shortly acuminate", "acuminate"),
    "leaflet | shape | tip of the acumen"
  ),
  domatia(
    "tufted domatia frequent in the vein axils with the midrib and often also in the axils of veins which join near the margin, visible to the unaided eye"
  ),
  veins(
    "lateral veins 11--18 pairs, above distinct, raised, below often indistinct"
  ),
  intercostal("intercostal veins indistinct above and below"),
  C("petiolules absent to 3 mm long", "petiolule | size"),
  C(
    "Inflorescences paniculate, axillary on leafy or older leafless twigs",
    k("inflorescence_type", "paniculate axillary", "panicle axillary")
  ),
  C(
    "male (4--)9--17 cm long; perianth-lobes present or reduced, very irregular, lobes to 2 mm long",
    v("inflorescence_length", "(4--)9--17 cm", em = "male inflorescence"),
    "perianth | description"
  ),
  C(
    "stamens 6--14, anthers equal or unequal, (sub)sessile, hirsute",
    n("flower_fertile_stamens_count", "6--14", em = male),
    "anthers | indumentum"
  ),
  fruiting_catkin(
    "fruiting catkins (8--)19--30(--40) cm long, peduncle and rachis angular, glabrous or scaly"
  ),
  C("Fruits sessile to 1-mm-stalked", fruit_stalk),
  wings(
    "abaxial wings 20--60 x 7--15 mm, lateral wings 20--25 x 5--8 mm, wings often very irregular, adaxial lobes frilled to shallowly 4--5-lobed, often hiding the top of the nut"
  ),
  nuts(
    "nuts globose to transversely ellipsoid, 3--6 x 3--8 mm, with long, soft, dense hairs, without scales",
    nut_shape("globose to transversely ellipsoid", "globoid ellipsoid"),
    lw("fruit", "3--6 x 3--8 mm", em = nut),
    "hairs"
  ),
  perianth_lobes(
    "perianth-lobes tiny, inconspicuous, adnate to style, not hiding the stigmas"
  )
)

own <- bind_rows(
  family,
  engelhardia,
  apoensis,
  danumensis,
  kinabaluensis,
  mendalomensis,
  mersingensis,
  rigida,
  roxburghiana,
  serrata,
  aceriflora
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = case_when(
      block == "Engelhardia spicata var. aceriflora" ~
        "The only variety of E. spicata in the region; the description (p. 244) is scored at its rank."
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
# The flowers of four species are not known. "Evergreen" is not copied: the
# genus Ecology has the trees "often shortly deciduous". The genus hairs of
# twigs would contradict the species without hairs; each species states them.
no_flowers <- paste(
  "Engelhardia",
  c("danumensis", "kinabaluensis", "mendalomensis", "mersingensis")
)
copied <- filter(
  copied,
  !(block %in% no_flowers & str_starts(trait, "flower_")),
  trait %notin% c("leaf_phenology", "stem_hairs")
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
