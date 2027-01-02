# Kulip_1995: Simaroubaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 421-442.
#
# Input:   the clauses typed below from the text layer of Simaroubaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version, checked
#          against page renders); raw/section_text.csv (Distribution, Ecology,
#          ... paragraphs and the taxa annotated in the keys, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Kulip_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Kulip_1995"
page_offset <- 414L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
upper <- "upper surface"
lower <- "lower surface"
leaflet <- "leaflet"
male <- "male flower"
simple <- k("leaf_compoundness", "simple", "simple")
pinnate <- list(
  k("leaf_compoundness", "pinnate", "compound"),
  k("leaf_lamina_division", "pinnate", "pinnately_compound")
)
whole_leaf <- function(x) v("leaf_length", x, em = "compound leaf")
leaflet_pairs <- function(x) {
  function(raw) mutate(n("leaflet_count", x)(raw), unit = "pairs")
}
spiral <- k("leaf_arrangement", "spirally arranged", "spiral")
opposite <- k(
  "leaf_phyllotaxis",
  "opposite or subopposite",
  "opposite",
  em = leaflet
)
undulate <- k("leaf_margin_posture", "wavy", "undulate", em = leaflet)
stipules <- k("leaf_stipule_presence", "stipules", "stipule_present")
no_stipules <- function(term, q = NULL) {
  k("leaf_stipule_presence", term, "stipule_absent", q = q)
}
sepal_fusion <- function(term, clean = "connate", q = NULL) {
  k("flower_sepal_fusion", term, clean, q = q)
}
drupe <- function(term, q = NULL) k("fruit_type", term, "drupe", q = q)
samara <- k("fruit_type", "samaras", "samara")
one_ovule <- n("flower_ovules_per_functional_carpel_count", "1")
merism_repeat <- "petals | count | repeats the flower merism"
free_carpels <- "carpels | fusion | free"
pointed <- "leaf | shape | pointed apex has no level"
glands <- "leaf | glands"
veins <- "lateral veins | count"
endosperm <- "seed | description | endosperm and embryo"
testa <- "seed | texture | testa"
disc <- "disc | description"
inner_bark <- "inner bark | colour"
sapwood <- "sapwood | colour"
petiolules <- "petiolules | size"
fruit_number <- "fruit | count | fruits per flower"
calyx <- "calyx | description"
female_stamens <- "stamens | size | sterile stamens of female flowers"
no_ripeness <- "Colour as printed; ripeness not stated."

family <- taxon(
  "Simaroubaceae",
  "family",
  P(421),
  C(
    "Trees or shrubs (some sprawling)",
    k("plant_growth_form", "Trees or shrubs")
  ),
  C(
    "usually containing very bitter substances",
    "plant | description | bitter"
  ),
  C(
    "Hairs mostly simple and unicellular, sometimes with a glandular head",
    "hairs | description"
  ),
  C(
    "Leaves spirally arranged, simple or pinnate",
    spiral,
    k("leaf_compoundness", "simple pinnate", "simple compound")
  ),
  C(
    "sometimes (in Ailanthus, Brucea and Soulamea) with pitted, concave, or flattish glands on the lower surface",
    glands
  ),
  C(
    "stipules usually absent except in Allantospermum, Irvingia and Picrasma",
    no_stipules("absent", q = "usually")
  ),
  C(
    "Inflorescences usually compound, axillary, rarely terminal",
    k("inflorescence_type", "axillary", "axillary", q = "usually"),
    k("inflorescence_type", "terminal", "terminal", q = "rarely"),
    "inflorescence | branching"
  ),
  C("plants monoecious or dioecious", k("sex_type")),
  C(
    "Flowers usually small, regular, unisexual or bisexual",
    k("flower_perianth_symmetry", "regular", "actinomorphic_general"),
    k("flower_structural_sex_type", "unisexual or bisexual"),
    "flower | size"
  ),
  C(
    "sepals 3--5, almost always partly united",
    sepal_fusion("united", q = "almost always"),
    "sepals | count"
  ),
  C(
    "petals 3--5, free",
    n("flower_perianth_merism", "3--5"),
    petal_fusion("free", "free")
  ),
  C(
    "stamens inserted at the base of the disc, sometimes arranged in two whorls, with the inner whorl alternate with the petals and the outer whorl (if present) opposite the petals",
    n("flower_androecium_structural_whorls_count", "2", q = "sometimes"),
    "stamens | arrangement"
  ),
  C(
    "anthers 2-celled, opening lengthwise",
    k("flower_anther_dehiscence", "opening lengthwise", "longitudinal_slit"),
    "anthers | count | cells"
  ),
  C("disc intrastaminal, sometimes rather inconspicuous", disc),
  C(
    "ovary superior, 2--5-lobed, with 1--5 chambers, or with free carpels",
    k("flower_ovary_position"),
    n("flower_structural_carpels_count", "1--5"),
    "ovary | shape | lobed",
    free_carpels
  ),
  C(
    "ovule one in each carpel, anatropous, placentation axile",
    one_ovule,
    k("flower_gynoecium_placentation"),
    "ovules | arrangement | anatropous"
  ),
  C(
    "Fruits usually not splitting, often drupe-like, sometimes a samara or in Allantospermum septicidally splitting into 5 valves",
    k("fruit_dehiscence", "not splitting", "indehiscent", q = "usually"),
    drupe("drupe-like", q = "often"),
    k("fruit_type", "samara", "samara", q = "sometimes"),
    "fruit | description | septicidal in Allantospermum"
  ),
  C("Seeds with scant or no endosperm", endosperm)
)

ailanthus <- taxon(
  "Ailanthus",
  "genus",
  P(423),
  C(
    "Dioecious trees with straight bole but without buttresses",
    k("sex_type", "Dioecious", "dioecious"),
    k("plant_growth_form"),
    "bole | shape",
    "bole | presence | no buttresses"
  ),
  C(
    "Bark pale grey, smooth or lenticellate",
    k("bark_colour"),
    k("bark_texture"),
    "bark | surface | lenticellate"
  ),
  C("inner bark yellowish brown", inner_bark),
  C("Sapwood pale white", sapwood),
  C(
    "Twigs thick, with large leaf-scars",
    "twigs | size",
    "twigs | surface | leaf scars"
  ),
  C(
    "Leaves more or less tufted at the ends of twigs",
    "leaf | arrangement | more or less tufted"
  ),
  C("pinnate", pinnate),
  C(
    "to 60 cm long, without a terminal leaflet",
    whole_leaf("to 60 cm"),
    "leaflet | presence | terminal leaflet"
  ),
  C(
    "leaflets 10--13 pairs, 7.5--12.5 x 2.5--5 cm",
    leaflet_pairs("10--13"),
    lw("leaflet", "7.5--12.5 x 2.5--5 cm")
  ),
  C(
    "hairy below, with scattered glands in the forks of the veins on the underside",
    k("leaf_hairs_adult_leaves", "hairy", "hairy", em = leaflet),
    glands
  ),
  C(
    "base very unequal, margins entire, apex pointed",
    k("leaf_base_shape", "unequal", "oblique", em = leaflet),
    k("leaf_margin", "entire", "entire", em = leaflet),
    pointed
  ),
  C(
    "the leaves eventually drooping with bowed stalk",
    "leaf | arrangement | drooping"
  ),
  C("Flowers 5--6-merous", n("flower_perianth_merism", "5--6")),
  C(
    "calyx small, 5--6-lobed, closed in bud and later irregularly splitting (often 2-lobed) to the base, rarely cupular",
    calyx
  ),
  C(
    "petals 5--6, induplicate-valvate in bud, concave",
    merism_repeat,
    "petals | shape | concave",
    "petals | arrangement | in bud"
  ),
  C(
    "stamens 10, in male flowers inserted below the outer margin of the disc, in female flowers either of subnormal size (but without pollen), or vestigial, or absent",
    n("flower_fertile_stamens_count", "10", em = male),
    female_stamens
  ),
  C(
    "anthers opening laterally or externally, the 2 cells free in their lower half",
    k(
      "flower_anther_orientation",
      "opening_laterally opening_externally",
      "latrorse extrorse"
    ),
    "anthers | fusion | cells"
  ),
  C(
    "ovary 2--5-carpellate, carpels free, flat, in the male flower vestigial or absent",
    n("flower_structural_carpels_count", "2--5", em = "female flower"),
    free_carpels
  ),
  C("styles 2--5, free or united", "style | count", "style | fusion"),
  C("ovule 1 in each carpel", one_ovule),
  C(
    "Fruit a samara, elliptic or oblong-lanceolate",
    k("fruit_type"),
    "fruit | shape | flat outline has no level"
  ),
  C(
    "Seeds flat, orbicular or obovate or somewhat triangular, without endosperm",
    k("seed_shape", "orbicular", "orbicular"),
    "seed | shape | flat, obovate or triangular",
    endosperm
  )
)

ailanthus_integrifolia <- taxon(
  "Ailanthus integrifolia",
  "species",
  region = region,
  P(423),
  C(
    "Tree to 55 m tall, 65 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 55 m"),
    v("stem_diameter", "to 65 cm")
  ),
  C("Bark smooth, light brown or grey", k("bark_texture"), k("bark_colour")),
  C(
    "Sapwood white, yellow, pale brown or creamish, very soft; heartwood absent",
    sapwood
  ),
  C(
    "Leaves 30--200 cm long, stalks 5--20 cm long",
    whole_leaf("30--200 cm"),
    v("petiole_length", "5--20 cm")
  ),
  C(
    "leaflets 2--9 pairs, 3.5--14 x 3.3--6.2 cm, glabrous on both surfaces",
    leaflet_pairs("2--9"),
    lw("leaflet", "3.5--14 x 3.3--6.2 cm"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = leaflet)
  ),
  C(
    "base very oblique or sickle-shaped, apex blunt-acute",
    k("leaf_base_shape", "oblique", "oblique", em = leaflet),
    k("leaf_apex_shape", "blunt acute", "obtuse acute", em = leaflet),
    "leaflet | shape | sickle-shaped base"
  ),
  C("stalks 0.5--1.5 cm long", petiolules),
  P(424),
  C("lateral veins 6--13 pairs", veins),
  C(
    "glands on lower surface large, black, flat, oblong, 0.5--5.0 mm diameter, mostly paired near the base",
    glands
  ),
  C(
    "Inflorescences to c. 40 cm long, glabrous, pedicels to c. 15 mm long",
    v("inflorescence_length", "to c. 40 cm"),
    v("pedicel_length", "to c. 15 mm"),
    "inflorescence | indumentum"
  ),
  C(
    "Flowers with calyx more or less pubescent, closed in bud, rupturing and toothed irregularly, rarely cupular, 1--4 mm high, rarely caducous",
    calyx
  ),
  C(
    "petals puberulous, acute or bluntish, to c. 9 x 3 mm",
    v("flower_petal_length", "to 9 mm"),
    v("flower_petal_width", "to 3 mm"),
    "petals | indumentum",
    "petals | shape | apex"
  ),
  C(
    "filaments with many long spreading hairs to glabrous, usually thickened downwards, c. 0.5 mm in female flowers, to 4 mm long in male flowers",
    v("flower_filament_length", "to 4 mm", em = male),
    female_stamens,
    "filaments | indumentum",
    "filaments | shape"
  ),
  C(
    "anthers c. 1 mm in female flowers, to 2.5 mm long in male flowers",
    v("flower_anther_length", "to 2.5 mm", em = male),
    female_stamens
  ),
  C(
    "ovary 5, usually densely puberulous",
    n(
      "flower_structural_carpels_count",
      "5",
      note = "Printed 'ovary 5'; read as 5 free carpels (genus: '2--5-carpellate')."
    ),
    "ovary | indumentum"
  ),
  C(
    "styles 5, connate at the base, including the long, stellately spreading stigmas, to c. 6 mm long",
    v(
      "flower_style_length",
      "to 6 mm",
      note = "Length includes the stigmas."
    ),
    "style | fusion"
  ),
  C(
    "Fruits of (1--)3--5 samaras, each somewhat elliptic, 11--22 x 2.5--5 cm, the vein reticulations distinct on the outside, pale green",
    samara,
    v("fruit_length", "11--22 cm", em = "samara"),
    v("fruit_width", "2.5--5 cm", em = "samara"),
    k("fruit_colour", "pale_green", "green", em = "samara", note = no_ripeness),
    fruit_number,
    "fruit | shape | flat outline has no level",
    "fruit | surface | vein reticulations"
  ),
  C("stalk 2.5--5 cm long", "fruit | size | stalk"),
  C(
    "Seeds flat; testa thin; cotyledons 2",
    "seed | shape | flat",
    testa,
    endosperm
  )
)

ailanthus_triphysa <- taxon(
  "Ailanthus triphysa",
  "species",
  region = region,
  P(424),
  C(
    "Tree to 60 m tall and 50 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 60 m"),
    v("stem_diameter", "to 50 cm")
  ),
  C(
    "Bark pale brown, smooth to lenticellate",
    k("bark_colour"),
    k("bark_texture"),
    "bark | surface | lenticellate"
  ),
  C("inner bark yellowish brown, mottled", inner_bark),
  C("Sapwood white", sapwood),
  C(
    "Twigs thick, reddish brown hairy",
    k("stem_hairs", "hairy", "hairy", em = "twigs"),
    "twigs | size"
  ),
  C(
    "Leaves to 30 cm long, rachis slightly pubescent",
    whole_leaf("to 30 cm"),
    "rachis | indumentum"
  ),
  C(
    "leaflets almost sickle-shaped, c. 18 pairs, 7.5--11.7 x 3--4 cm, membranous",
    leaflet_pairs("18"),
    lw("leaflet", "7.5--11.7 x 3--4 cm"),
    k("leaf_constitution", "membranous", "membranous", em = leaflet),
    "leaflet | shape | almost sickle-shaped"
  ),
  C(
    "upper surface glabrous, lower surface densely hairy",
    k("leaf_hairs_adult_leaves", "hairy", "hairy", em = leaflet)
  ),
  C(
    "base distinctly unequal (one side sharply acute, the other side rounded), margin wavy, apex pointed",
    k("leaf_base_shape", "unequal", "oblique", em = leaflet),
    undulate,
    pointed
  ),
  C("lateral veins 8--20 pairs, more or less sunken above", veins),
  C(
    "glands small, scattered over the whole surface especially on the midrib and veins",
    glands
  ),
  C(
    "Inflorescences many-flowered, more or less pubescent, c. 20--60 cm long",
    v("inflorescence_length", "c. 20--60 cm"),
    "inflorescence | indumentum",
    "inflorescence | count | many-flowered"
  ),
  C("bracts small, ovate to triangular, falling early", "bracts | description"),
  C("pedicels to c. 4 mm", v("pedicel_length", "to 4 mm")),
  C(
    "Flowers with calyx pubescent, less than 1 mm high, the triangular acute lobes as long as the tube or a little longer",
    calyx
  ),
  C(
    "petals glabrous or nearly so, 3--5 x 1--1.5 mm",
    lw("flower_petal", "3--5 x 1--1.5 mm"),
    "petals | indumentum"
  ),
  C(
    "filaments twisted-folded in bud, filiform or sometimes attenuating from the base to the top",
    "filaments | shape"
  ),
  C(
    "anthers c. 1.2 mm long, 1 mm wide in male flowers, smaller in female flowers",
    v("flower_anther_length", "c. 1.2 mm", em = male),
    "anthers | size | width",
    female_stamens
  ),
  C(
    "Fruits of 1--3(--4) samaras, each somewhat obovate, 4.5--8 x 1.5--2.5 cm, ripening red",
    samara,
    v("fruit_length", "4.5--8 cm", em = "samara"),
    v("fruit_width", "1.5--2.5 cm", em = "samara"),
    k("fruit_colour", "red", "red", em = "samara"),
    fruit_number,
    "fruit | shape | flat outline has no level"
  ),
  C("stalk 0.8--2 cm long", "fruit | size | stalk")
)

allantospermum <- taxon(
  "Allantospermum",
  "genus",
  P(427),
  C("Trees", k("plant_growth_form")),
  C(
    "Twigs without annular stipular scars, swollen at points of leaf insertion",
    "twigs | shape | nodes",
    "stipule | description | no annular scars"
  ),
  C("Leaves simple, entire", simple, k("leaf_margin")),
  C("Inflorescence a panicle", k("inflorescence_type")),
  C(
    "Flower bisexual, 5-merous",
    k("flower_structural_sex_type"),
    n("flower_perianth_merism", "5")
  ),
  C("sepals 5", "sepals | count"),
  C("petals 5", merism_repeat),
  C(
    "stamens 10, free, anthers versatile",
    n("flower_fertile_stamens_count", "10"),
    filament_fusion("free", "free"),
    "anthers | arrangement | versatile"
  ),
  C("disc 10-lobed, intrastaminal", disc),
  C(
    "ovary superior, shallowly 5-lobed, stigma with a tiny papillose head",
    k("flower_ovary_position"),
    "ovary | shape | lobed",
    "stigma | shape"
  ),
  C(
    "Fruit a capsule, broadly ellipsoidal, twisted after splitting into 5 valves along the septa, leaving a central columella",
    k("fruit_type"),
    k("fruit_shape", "ellipsoidal", "ellipsoid"),
    k("fruit_dehiscence", "splitting", "dehiscent"),
    "fruit | count | valves"
  ),
  C(
    "Seeds cylindrical, ellipsoid, shiny and waxy",
    k("seed_shape", "cylindrical ellipsoid", "cylindrical ellipsoid"),
    k("seed_surface_reflectivity"),
    "seed | surface | waxy"
  )
)

allantospermum_borneense <- taxon(
  "Allantospermum borneense",
  "species",
  region = region,
  P(427),
  C(
    "Tree, to 90 m tall and 60 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 90 m", note = "Kulip_1995 question 1."),
    v("stem_diameter", "to 60 cm")
  ),
  C(
    "bole fluted and often crooked; buttresses sharp and spreading, to 3 m high",
    k("stem_base_form", "fluted buttresses", "fluted buttressed"),
    "bole | shape | crooked",
    "buttresses | size"
  ),
  C(
    "Bark pale brown with grey patches, smooth or with distant, adherent, large, thinnish scales, minutely lenticellate",
    k("bark_colour", "pale_brown", "brown_light"),
    k("bark_texture", "smooth", "smooth"),
    "bark | colour | grey patches",
    "bark | surface | scales, lenticels"
  ),
  C("inner bark pink, mottled white", inner_bark),
  C("Sapwood yellowish brown", sapwood),
  C(
    "Twigs brown, slender, more or less zig-zag",
    "twigs | colour",
    "twigs | shape"
  ),
  C(
    "Leaves elliptic to oblong, 6.5--15 x 1.7--3.3 cm",
    k("leaf_shape"),
    lw("leaf", "6.5--15 x 1.7--3.3 cm")
  ),
  C(
    "glossy above, dull beneath",
    k("leaf_surface_reflectivity", "glossy", "shiny", em = upper),
    k("leaf_surface_reflectivity", "dull", "dull", em = lower)
  ),
  C(
    "base cuneate to broadly rounded, apex blunt-acuminate",
    k("leaf_base_shape", "cuneate rounded", "cuneate rounded"),
    k("leaf_apex_shape", "blunt acuminate", "obtuse acuminate")
  ),
  C("midrib and veins prominent on both surfaces", "midrib | surface | relief"),
  C(
    "lateral veins 5--10 pairs, intermediate veins extending about half-way to the margin",
    veins
  ),
  P(429),
  C(
    "stalks blackish, channelled above, 0.5--4.4 cm long",
    v("petiole_length", "0.5--4.4 cm"),
    "petiole | colour",
    "petiole | shape | channelled"
  ),
  C(
    "Inflorescences (1--)3.3--5.9 cm long, bearing the scars of early caducous bracts",
    v("inflorescence_length", "(1--)3.3--5.9 cm"),
    "bracts | persistence"
  ),
  C(
    "Flowers with a stalk 7--9 cm long",
    "pedicels | size | longer than the inflorescence, probably mm (question 2)"
  ),
  C(
    "sepals white, boat-shaped, 3--4 x 2 mm, rounded at the apex, reflexed at anthesis",
    lw("flower_sepal", "3--4 x 2 mm"),
    "sepals | colour",
    "sepals | shape",
    "sepals | arrangement | reflexed"
  ),
  C(
    "petals white, elliptic to obovate, 4--5 x 2.5--3 mm, membranous, reflexed at anthesis, caducous",
    k("flower_colour", "white", "white_cream"),
    petal_shape("elliptic obovate", "elliptical obovate"),
    lw("flower_petal", "4--5 x 2.5--3 mm"),
    "petals | texture",
    "petals | arrangement | reflexed"
  ),
  C(
    "stamens to 6 mm long, anthers c. 1 mm long",
    v("flower_stamen_length", "to 6 mm"),
    v("flower_anther_length", "c. 1 mm")
  ),
  C("disc c. 1.5 mm diameter and 0.5 mm thick", disc),
  C(
    "ovary 5-lobed, c. 1.5 x 2 mm",
    lw("flower_ovary", "c. 1.5 x 2 mm"),
    "ovary | shape | lobed"
  ),
  C(
    "style filiform, 3--4 mm long, purple, stigma knob-like",
    style_shape("filiform"),
    v("flower_style_length", "3--4 mm"),
    k("flower_style_colour", "purple", "purple"),
    "stigma | shape"
  ),
  C(
    "Fruits broadly ellipsoid, 5-lobed, 2.8--4.2 x 1--3.5 cm, apical beak 2--10 mm long",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    lw("fruit", "2.8--4.2 x 1--3.5 cm"),
    "fruit | shape | 5-lobed",
    "fruit | size | beak"
  ),
  C(
    "Seeds cylindrical, often slightly curved, 2--2.5 x 4--6 mm",
    k("seed_shape", "cylindrical", "cylindrical"),
    "seed | size | wider than long, a unit may be lost (question 2)",
    "seed | shape | curved"
  )
)

brucea <- taxon(
  "Brucea",
  "genus",
  P(429),
  C("Shrubs or small trees", k("plant_growth_form")),
  C(
    "Leaves pinnate, with a terminal leaflet; leaflets with toothed margins",
    pinnate,
    k("leaf_margin", "toothed", "toothed", em = leaflet),
    "leaflet | presence | terminal leaflet"
  ),
  C("stipules none", no_stipules("stipules_none")),
  C(
    "Flowers unisexual, in axillary inflorescences",
    k("flower_structural_sex_type"),
    k("inflorescence_type")
  ),
  C(
    "sepals 4, united at base",
    sepal_fusion("united_at_base"),
    "sepals | count"
  ),
  C(
    "petals 4, free",
    n("flower_perianth_merism", "4"),
    petal_fusion("free", "free")
  ),
  C("disc thick with 4 lobes", disc),
  C(
    "stamens 4, with short filaments, vestigial or absent in female flowers",
    n("flower_fertile_stamens_count", "4", em = male),
    "filaments | size",
    female_stamens
  ),
  C(
    "ovary 4-carpellate, carpels free, styles free or united at base",
    n("flower_structural_carpels_count", "4"),
    free_carpels,
    "style | fusion"
  ),
  C(
    "ovules 1 in each carpel, attached above the middle",
    one_ovule,
    "ovules | arrangement"
  ),
  C(
    "Fruit a drupe, hardly fleshy, with a stone",
    k("fruit_type"),
    "fruit | texture | hardly fleshy"
  ),
  C("Seeds with very thin endosperm", endosperm)
)

brucea_javanica <- taxon(
  "Brucea javanica",
  "species",
  region = region,
  P(431),
  C(
    "Shrub or small tree to 5 m high",
    k("plant_growth_form"),
    v("plant_height", "to 5 m")
  ),
  C(
    "Leaves 20--40 cm long; leaflets ovate to oblong-lanceolate, 3--15, 4.5--11 x 1.5--4 cm",
    whole_leaf("20--40 cm"),
    k(
      "leaf_shape",
      "ovate oblong lanceolate",
      "ovate oblong lanceolate",
      em = leaflet
    ),
    n("leaflet_count", "3--15"),
    lw("leaflet", "4.5--11 x 1.5--4 cm")
  ),
  C(
    "sparsely hairy above, more or less pubescent below, sometimes glabrous",
    k("leaf_hairs_adult_leaves", "hairy", "hairy", em = leaflet, q = "usually"),
    k(
      "leaf_hairs_adult_leaves",
      "glabrous",
      "glabrous",
      em = leaflet,
      q = "sometimes"
    )
  ),
  C("stalks 2--5 mm, the terminal one much longer", petiolules),
  C("Flowers greenish white to greenish red or purple", k("flower_colour")),
  C(
    "Fruits 1--4 together, 4--5 mm long",
    v("fruit_length", "4--5 mm"),
    fruit_number
  ),
  S("Ecology"),
  C(
    "Flowering and fruiting throughout the year",
    k("flowering_time", strrep("y", 12), strrep("y", 12)),
    k("fruiting_time", strrep("y", 12), strrep("y", 12))
  )
)

eurycoma <- taxon(
  "Eurycoma",
  "genus",
  P(431),
  C("Trees, treelets or shrubs", k("plant_growth_form", "Trees or shrubs")),
  C(
    "Twigs stout with large leaf-scars",
    "twigs | size",
    "twigs | surface | leaf scars"
  ),
  C(
    "Leaves pinnate, with terminal leaflet, crowded at branch ends",
    pinnate,
    k("leaf_arrangement", "crowded", "crowded"),
    "leaflet | presence | terminal leaflet"
  ),
  C(
    "leaflets sessile, opposite or subopposite",
    opposite,
    "petiolules | presence | sessile leaflets"
  ),
  C(
    "base slightly oblique, attached to the rachis with a prominent joint",
    k("leaf_base_shape", "oblique", "oblique", em = leaflet),
    "leaflet | description | jointed to the rachis"
  ),
  C(
    "lateral veins inconspicuous above and below",
    "lateral veins | surface | relief"
  ),
  C(
    "Inflorescence a downturned axillary panicle",
    k("inflorescence_type"),
    "inflorescence | arrangement | downturned"
  ),
  C("plants monoecious or dioecious", k("sex_type")),
  C(
    "Flowers unisexual, female always with large sterile stamens, males always with a pistillode",
    k("flower_structural_sex_type"),
    female_stamens,
    "pistillode | presence"
  ),
  C("calyx small, 5--6-lobed", calyx),
  C("petals 5--6", n("flower_perianth_merism", "5--6")),
  C(
    "stamens 5--6, on the sepals alternating with 5--6 small staminodes, stamens and staminodes sometimes united with the base of petals",
    n("flower_fertile_stamens_count", "5--6"),
    k(
      "flower_filament_fusion_categorical",
      "united",
      "adnate",
      q = "sometimes"
    ),
    "staminodes | count"
  ),
  C("disc inconspicuous", disc),
  C(
    "carpels 5--6, each with 1 ovule, free, the styles slightly united, stigma peltate, 5--6-lobed",
    n("flower_structural_carpels_count", "5--6"),
    one_ovule,
    free_carpels,
    "style | fusion",
    "stigma | shape"
  ),
  C(
    "Fruit a nut, to 5 per flower, each on a short stalk c. 3 mm long",
    k("fruit_type"),
    fruit_number,
    "fruit | size | stalk"
  ),
  C("ellipsoid or ovoid", k("fruit_shape")),
  C("Seeds without endosperm", endosperm)
)

eurycoma_longifolia <- taxon(
  "Eurycoma longifolia",
  "species",
  region = region,
  P(433),
  C(
    "Spindly unbranched tree or shrub, to 8 m tall and 15 cm diameter, or with a few upright branches, each crowned by an umbrella-like rosette of leaves",
    k("plant_growth_form"),
    v("plant_height", "to 8 m"),
    v("stem_diameter", "to 15 cm"),
    "plant | branching",
    "leaf | arrangement | rosette at the branch tips, not at ground level"
  ),
  C("Bark greyish brown, smooth", k("bark_colour"), k("bark_texture")),
  C(
    "Leaves to 100 cm long; leaflets lanceolate to obovate-lanceolate, rarely oblong, 5--20 x 1.5--6 cm",
    whole_leaf("to 100 cm"),
    k(
      "leaf_shape",
      "lanceolate obovate",
      "lanceolate obovate",
      em = leaflet,
      q = "usually"
    ),
    k("leaf_shape", "oblong", "oblong", em = leaflet, q = "rarely"),
    lw("leaflet", "5--20 x 1.5--6 cm")
  ),
  C(
    "base oblique, apex blunt to slightly acuminate",
    k("leaf_base_shape", "oblique", "oblique", em = leaflet),
    k("leaf_apex_shape", "blunt acuminate", "obtuse acuminate", em = leaflet)
  ),
  C(
    "midrib raised on both surfaces; lateral veins inconspicuous above and sunken below",
    "midrib | surface | relief",
    "lateral veins | surface | relief"
  ),
  C("Flowers reddish", k("flower_colour")),
  C(
    "petals hairy on both sides, c. 4.5--5.5 x 1.5--2.5 mm",
    lw("flower_petal", "c. 4.5--5.5 x 1.5--2.5 mm"),
    "petals | indumentum"
  ),
  C(
    "styles rather long, stigma c. 1 mm above the ovaries",
    "style | size"
  ),
  C("Fruits 10--17(--20) x 5--12 mm", lw("fruit", "10--17(--20) x 5--12 mm"))
)

irvingia <- taxon(
  "Irvingia",
  "genus",
  P(433),
  C(
    "Large trees; buttresses steep, to 6 m high",
    k("plant_growth_form"),
    k("stem_base_form"),
    "buttresses | size"
  ),
  C(
    "Bark fawn, smooth with distant loose scales, minutely lenticellate",
    k("bark_texture", "smooth", "smooth"),
    "bark | colour | fawn has no level",
    "bark | surface | scales, lenticels"
  ),
  C("inner bark mottled, cream-yellow", inner_bark),
  C("Sapwood orange-brown", sapwood),
  C(
    "Twigs with stipules forming a narrow, conical cap surrounding the terminal buds, soon falling, leaving conspicuous annular scars",
    stipules,
    "stipule | shape",
    "stipule | persistence"
  ),
  C(
    "Leaves simple, glabrous, entire",
    simple,
    k("leaf_hairs_adult_leaves"),
    k("leaf_margin")
  ),
  P(434),
  C("Inflorescences axillary and terminal panicles", k("inflorescence_type")),
  C(
    "Flowers (4--)5-merous, bisexual",
    n("flower_perianth_merism", "(4--)5"),
    k("flower_structural_sex_type")
  ),
  C("sepals connate (united) at the base", sepal_fusion("connate")),
  C("petals overlapping in buds", "petals | arrangement | in bud"),
  C(
    "stamens twice as many as petals, inserted beneath the large, cushion-shaped, intrastaminal disc",
    "stamens | count | twice the petals",
    disc
  ),
  C(
    "ovary 2-chambered, conical or somewhat flattened, sessile",
    n("flower_structural_carpels_count", "2"),
    "ovary | shape"
  ),
  C("style 1, stigma inconspicuous", "style | count", "stigma | size"),
  C("ovules solitary", one_ovule),
  C(
    "Fruit a drupe, large, 1--2-seeded, resembling a mango",
    k("fruit_type"),
    n("seeds_per_fruit", "1--2"),
    "fruit | description"
  )
)

irvingia_malayana <- taxon(
  "Irvingia malayana",
  "species",
  region = region,
  P(434),
  C(
    "Medium-sized to large tree reaching 50 m tall and 50 cm diameter, with big limbs",
    k("plant_growth_form"),
    v("plant_height", "to 50 m"),
    v("stem_diameter", "to 50 cm"),
    "plant | branching"
  ),
  C(
    "buttresses steep, plank-like and spreading, to 3 m high",
    k("stem_base_form"),
    "buttresses | size"
  ),
  C(
    "Bark greyish to whitish, scaly to flaky, sometimes smooth, minutely lenticellate",
    k("bark_colour"),
    k("bark_texture", "flaky", "flaky", q = "usually"),
    k("bark_texture", "smooth", "smooth", q = "sometimes"),
    "bark | surface | scales, lenticels"
  ),
  C(
    "Leaves elliptic-oblong to lanceolate, 8--20 x 2.5--9 cm",
    k("leaf_shape"),
    lw("leaf", "8--20 x 2.5--9 cm")
  ),
  C(
    "upper surface shiny, lower surface slightly glaucous especially when fresh",
    k("leaf_surface_reflectivity", "shiny", "shiny", em = upper),
    k("leaf_glaucousness", "glaucous", "glaucous", em = lower)
  ),
  C(
    "base often rounded, apex usually pointed",
    k("leaf_base_shape", "rounded", "rounded", q = "often"),
    pointed
  ),
  C(
    "midrib raised above; lateral veins 10--16 pairs, looping and joining at margin, prominent on both surfaces",
    "midrib | surface | relief",
    veins,
    "lateral veins | arrangement | looping"
  ),
  C(
    "stipule-cap 3--4 cm long",
    v("leaf_stipule_length", "3--4 cm", em = "stipule cap"),
    stipules
  ),
  C(
    "Flowers greenish white or yellowish, small",
    k("flower_colour"),
    "flower | size"
  ),
  C(
    "Fruits ellipsoid, c. 6 x 4 cm, slightly glaucous",
    k("fruit_shape"),
    lw("fruit", "c. 6 x 4 cm"),
    k("fruit_surface_reflectivity", "glaucous", "glaucous")
  ),
  C(
    "Seedling with first two leaves opposite; germination epigeal",
    k("seedling_first_node_leaf_count", "opposite", "paired"),
    k("seedling_germination_location", "epigeal", "epigeal")
  )
)

picrasma <- taxon(
  "Picrasma",
  "genus",
  P(435),
  C("Trees or shrubs", k("plant_growth_form")),
  C(
    "Leaves pinnate, with terminal leaflet, stalk base and rachis nodes usually swollen",
    pinnate,
    "leaflet | presence | terminal leaflet",
    "petiole | shape | swollen base"
  ),
  C(
    "leaflets opposite or subopposite, entire, veins prominent on both upper and lower surfaces",
    opposite,
    k("leaf_margin", "entire", "entire", em = leaflet),
    "lateral veins | surface | relief"
  ),
  C(
    "stipules present, suborbicular and falling off early",
    stipules,
    "stipule | shape",
    "stipule | persistence"
  ),
  C(
    "Inflorescences axillary, long-peduncled, compound-cyme, unisexual (plants monoecious or dioecious)",
    k("inflorescence_type", "axillary cyme", "axillary cyme"),
    k("flower_structural_sex_type", "unisexual", "unisexual"),
    k("sex_type"),
    "peduncle | size"
  ),
  C(
    "Flowers 4--5-merous, female usually twice as large as male",
    n("flower_perianth_merism", "4--5"),
    "flower | size"
  ),
  C(
    "sepals small, free to united half way up",
    sepal_fusion("free united", "free connate"),
    "sepals | size"
  ),
  C(
    "petals persistent in female, much longer than the sepals",
    "petals | persistence"
  ),
  C("stamens 4--5", n("flower_fertile_stamens_count", "4--5", em = male)),
  C("disc thick", disc),
  C(
    "carpels up to 7, free, each with 1 ovule, vestigial or absent in male",
    n("flower_structural_carpels_count", "up to 7", em = "female flower"),
    one_ovule,
    free_carpels
  ),
  C(
    "styles united except at base, sometimes 1 or 2, free",
    "style | fusion"
  ),
  C("stalks jointed in the lower half", "pedicels | description | jointed"),
  C(
    "Fruit 1--4, drupe-like; exocarp thin, fleshy, wrinkled when dry; endocarp hard",
    drupe("drupe-like"),
    fruit_number,
    "fruit | texture | exocarp and endocarp"
  ),
  C("Seeds without endosperm", endosperm)
)

picrasma_javanica <- taxon(
  "Picrasma javanica",
  "species",
  region = region,
  P(435),
  C(
    "Tree to 24 m tall and 25 cm diameter; bole fluted",
    k("plant_growth_form"),
    v("plant_height", "to 24 m"),
    v("stem_diameter", "to 25 cm"),
    k("stem_base_form")
  ),
  C(
    "Bark dark, smooth, brittle",
    k("bark_texture"),
    "bark | colour | dark has no level",
    "bark | texture | brittle"
  ),
  C("inner bark dull yellow", inner_bark),
  C("Sapwood with clearly visible vessels", "sapwood | description"),
  C(
    "Leaves with 5--7 leaflets, stalk 2--6 cm long",
    n("leaflet_count", "5--7"),
    v("petiole_length", "2--6 cm")
  ),
  C(
    "leaflets entire, 4--20 x 1--10 cm",
    k("leaf_margin", "entire", "entire", em = leaflet),
    lw("leaflet", "4--20 x 1--10 cm")
  ),
  C(
    "base wedge-shaped, margin wavy or wrinkled, apex acuminate",
    k("leaf_base_shape", "wedge-shaped", "cuneate", em = leaflet),
    undulate,
    k("leaf_apex_shape", "acuminate", "acuminate", em = leaflet)
  ),
  C("lateral veins 3--8 pairs, petiolules to 7 mm long", veins, petiolules),
  C(
    "stipules leafy, nearly rounded, 7--25 x 5--20 mm, usually falling off early leaving a large scar",
    stipules,
    lw("leaf_stipule", "7--25 x 5--20 mm"),
    "stipule | shape",
    "stipule | persistence"
  ),
  C("Inflorescences to 20 cm long", v("inflorescence_length", "to 20 cm")),
  C(
    "Flowers 4-merous, white to yellow or green",
    n("flower_perianth_merism", "4"),
    k("flower_colour")
  ),
  C(
    "sepals glabrous to puberulous, triangular to ovate, c. 1 mm",
    v("flower_sepal_length", "c. 1 mm"),
    "sepals | shape",
    "sepals | indumentum"
  ),
  C(
    "petals ovate-oblong or oblong, often acute-acuminate to mucronate, glabrous, or sparsely hairy, with a conspicuous midrib",
    petal_shape("ovate oblong"),
    "petals | shape | apex",
    "petals | indumentum"
  ),
  C(
    "stamens usually longer than petals in male flowers, shorter than petals in female flowers",
    "stamens | size"
  ),
  C(
    "filaments gradually thinner towards the top, hairy at base, 0.5--2 mm long in female flowers and 1--5 mm in male flowers",
    v("flower_filament_length", "1--5 mm", em = male),
    female_stamens,
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anthers 1--2 mm long in male and to 1 mm and empty in female flowers",
    v("flower_anther_length", "1--2 mm", em = male),
    female_stamens
  ),
  C(
    "ovary 4-lobed, 4-carpellate, glabrous to hairy",
    n("flower_structural_carpels_count", "4", em = "female flower"),
    "ovary | shape | lobed",
    "ovary | indumentum"
  ),
  C(
    "styles 1--1.5 mm long, stigmas c. 2 mm",
    v("flower_style_length", "1--1.5 mm"),
    v("flower_stigma_length", "c. 2 mm")
  ),
  C(
    "Fruits green to red or blue, ovoid to depressed globlose, 9--10 x 7--12 mm",
    k(
      "fruit_colour",
      "red blue",
      "red blue",
      note = "'green to red or blue': green read as the unripe colour. Kulip_1995 question 5."
    ),
    k("fruit_shape", "ovoid globlose", "ovoid globoid"),
    lw("fruit", "9--10 x 7--12 mm"),
    "fruit | colour | green"
  ),
  C(
    "Seeds with a broad hilum; testa rather thick and hard",
    "seed | description | hilum",
    testa
  )
)

quassia <- taxon(
  "Quassia",
  "genus",
  P(436),
  C("Trees or shrubs", k("plant_growth_form")),
  C(
    "Leaves pinnate or simple, with pitted glands on the upper surface along the margin and especially at the apex",
    k("leaf_compoundness", "pinnate simple", "compound simple"),
    glands
  ),
  C("stipules and scars absent", no_stipules("absent")),
  C(
    "Inflorescence a simple or branched raceme, a panicle, or an umbel",
    k("inflorescence_type")
  ),
  C(
    "Flowers 4--6-merous, unisexual or bisexual, or polygamous",
    n("flower_perianth_merism", "4--6"),
    k("flower_structural_sex_type", "unisexual or bisexual"),
    k("sex_type", "polygamous", "polygamous")
  ),
  C(
    "petals imbricate or contorted in bud, longer than the calyx, sometimes very long",
    "petals | arrangement | in bud",
    "petals | size"
  ),
  C(
    "stamens hairy, adaxial scale with a shorter or longer free apex",
    "stamens | indumentum",
    "stamens | description | adaxial scale"
  ),
  C("disc cylindrical or subglobose", disc),
  C(
    "carpels free, more or less puberulous; style 1, with a terminal, inconspicuous stigma",
    free_carpels,
    "carpels | indumentum",
    "style | count"
  ),
  C(
    "Fruits 1--6 per flower, drupaceous or woody, often compressed laterally, with a narrow, unilateral, sharp-edged thinner part in the apical half",
    drupe("drupaceous"),
    k("fruit_constitution", "woody", "woody"),
    k("fruit_shape", "compressed", "flattened", q = "often"),
    fruit_number,
    "fruit | description | sharp-edged part"
  ),
  C("Seeds with a thin testa, without endosperm", testa, endosperm)
)

quassia_borneensis <- taxon(
  "Quassia borneensis",
  "species",
  region = region,
  P(439),
  C(
    "Tree to 25 m tall and 25 cm diameter; buttresses low",
    k("plant_growth_form"),
    v("plant_height", "to 25 m"),
    v("stem_diameter", "to 25 cm"),
    k("stem_base_form")
  ),
  C(
    "Bark pale yellow to greyish brown, densely fissured-corky",
    k("bark_colour", "yellow greyish brown", "yellow grey brown"),
    k("bark_texture", "fissured corky", "furrowed corky")
  ),
  C("Sapwood white", sapwood),
  C("Leaves pinnate, spirally arranged", pinnate, spiral),
  C(
    "leaflets 2--4 pairs, elliptic to obovate-oblong, 8--12 x 4--4.5 cm",
    leaflet_pairs("2--4"),
    k(
      "leaf_shape",
      "elliptic obovate oblong",
      "elliptical obovate oblong",
      em = leaflet
    ),
    lw("leaflet", "8--12 x 4--4.5 cm")
  ),
  C(
    "glabrous, upper surface shiny, lower surface dull",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = leaflet),
    k(
      "leaf_surface_reflectivity",
      "shiny",
      "shiny",
      em = "leaflet upper surface"
    ),
    k("leaf_surface_reflectivity", "dull", "dull", em = "leaflet lower surface")
  ),
  C(
    "with small pitted glands along the margins and in the acumen on the upper surface",
    glands
  ),
  C(
    "base cuneate, apex shortly rounded to acuminate",
    k("leaf_base_shape", "cuneate", "cuneate", em = leaflet),
    k(
      "leaf_apex_shape",
      "rounded acuminate",
      "rounded acuminate",
      em = leaflet
    )
  ),
  C(
    "lateral veins sunken on both surfaces, obscure, ending in a marginal vein",
    "lateral veins | surface | relief",
    "lateral veins | arrangement | marginal vein"
  ),
  C(
    "stalk c. 5 cm long, rachis terete, petiolules 1--1.5 cm long, articulated at the base",
    v("petiole_length", "c. 5 cm"),
    "rachis | shape",
    petiolules
  ),
  C(
    "Inflorescences puberulous all over, shorter than the leaves",
    "inflorescence | indumentum",
    "inflorescence | size"
  ),
  C(
    "Flowers (male) 4--5-merous, pedicels to 7 mm long",
    n("flower_perianth_merism", "4--5", em = male),
    v("pedicel_length", "to 7 mm", em = male)
  ),
  C("calyx c. 1 mm high", calyx),
  C(
    "petals contorted or imbricate in bud, glabrous, elliptic to ovate-oblong, 3--4 x 2 mm",
    petal_shape("elliptic ovate oblong", "elliptical ovate oblong", em = male),
    v("flower_petal_length", "3--4 mm", em = male),
    v("flower_petal_width", "2 mm", em = male),
    "petals | arrangement | in bud",
    "petals | indumentum"
  ),
  C(
    "stamens slightly shorter than the petals, anthers oblong",
    "stamens | size",
    "anthers | shape"
  ),
  C(
    "disc c. 0.5 mm high, at the base c. 2 mm wide and at the apex c. 1 mm wide, the upper half distinct from the lower half and folded around the barren ovaries",
    disc
  ),
  C(
    "Fruits 1--5 in each flower, drupaceous, prune-shaped, dark purple-red when ripe",
    drupe("drupaceous"),
    k("fruit_colour", "purple red", "purple red"),
    fruit_number,
    "fruit | shape | prune-shaped"
  ),
  C(
    "slightly flattened-ellipsoid, with a faint dorsal and ventral ridge, 2--3 x 1.5 cm",
    k("fruit_shape", "flattened ellipsoid", "flattened ellipsoid"),
    lw("fruit", "2--3 x 1.5 cm"),
    "fruit | surface | ridges"
  ),
  C(
    "pericarp thin but hard",
    k("fruit_constitution", "hard", "hard"),
    "fruit | size | thin pericarp"
  ),
  C(
    "Seeds with a thin testa; cotyledons large, green, plano-convex",
    testa,
    endosperm
  )
)

quassia_indica <- taxon(
  "Quassia indica",
  "species",
  region = region,
  P(439),
  C(
    "Tree or shrub, to 20 m and 8 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 20 m"),
    v(
      "stem_diameter",
      "to 8 cm",
      note = "Kulip_1995 question 4."
    )
  ),
  C("Bark brownish green, smooth", k("bark_colour"), k("bark_texture")),
  C("inner bark pinkish", inner_bark),
  C("Sapwood pale yellow; cambium yellow", sapwood),
  C(
    "Branchlets with small pith, with several stiff persistent scales at the base of each shoot",
    "twigs | description"
  ),
  C(
    "Leaves simple, elliptic-oblong to lanceolate, 12--13 x 4--12 cm",
    simple,
    k("leaf_shape", "elliptic-oblong to lanceolate"),
    v("leaf_length", "12--13 cm", note = "Kulip_1995 question 3."),
    v("leaf_width", "4--12 cm")
  ),
  C(
    "base acute or sometimes rounded, or subcordate, apex blunt or acuminate or sometimes rounded",
    k("leaf_base_shape", "acute", "acute", q = "usually"),
    k(
      "leaf_base_shape",
      "rounded subcordate",
      "rounded cordate",
      q = "sometimes"
    ),
    k(
      "leaf_apex_shape",
      "blunt acuminate",
      "obtuse acuminate",
      q = "usually"
    ),
    k("leaf_apex_shape", "rounded", "rounded", q = "sometimes")
  ),
  P(441),
  C(
    "midrib, lateral and intercostal veins prominent on both surfaces",
    "midrib | surface | relief"
  ),
  C("stalks 1--2.5 cm long", v("petiole_length", "1--2.5 cm")),
  C(
    "Inflorescences jointed at the lower half, 0.5--2.5 cm, growing during anthesis",
    v("inflorescence_length", "0.5--2.5 cm"),
    "inflorescence | description | jointed"
  ),
  C("bracts minute", "bracts | description"),
  C("Flowers to 20 or more", "flower | count | per inflorescence"),
  C(
    "calyx 4-lobed, 2--3 mm long, lobes about as long as or longer than the tube, puberulous outside",
    calyx
  ),
  C(
    "petals 4, free, dorsally puberulous, obtuse, usually narrowed to the base, creamy green to violet, to 3 x 1 cm",
    n("flower_perianth_merism", "4"),
    petal_fusion("free", "free"),
    k("flower_colour", "creamy green violet", "white_cream green blue_purple"),
    v("flower_petal_length", "to 3 cm"),
    v("flower_petal_width", "to 1 cm"),
    "petals | indumentum",
    "petals | shape | apex and base"
  ),
  C(
    "filaments puberulous, hairy except toward the apex, to 2.5 cm long, inserted at the base of the disc",
    v("flower_filament_length", "to 2.5 cm"),
    "filaments | indumentum"
  ),
  C(
    "anthers lanceolate to oblong, c. 4 x 2 mm",
    v("flower_anther_length", "c. 4 mm"),
    "anthers | size | width",
    "anthers | shape"
  ),
  C("styles to 2 mm long", v("flower_style_length", "to 2 mm")),
  C(
    "Fruits 1--4 together, flattened, with straight inner and semicircular outer margin, which is sharp and thinner in the upper half, the apex more or less overtopping the subapical stylar scar, 4--9 x 2.5 cm",
    k("fruit_shape", "flattened", "flattened"),
    lw("fruit", "4--9 x 2.5 cm"),
    fruit_number,
    "fruit | shape | outline"
  )
)

soulamea <- taxon(
  "Soulamea",
  "genus",
  P(441),
  C("Shrubs or small trees", k("plant_growth_form")),
  C(
    "Leaves simple, obovate, spirally arranged, densely clustered at shoot tips",
    simple,
    k("leaf_shape"),
    k("leaf_arrangement", "spirally_arranged clustered", "spiral clustered")
  ),
  C("sometimes with few glands underneath", glands),
  C(
    "Flowers in axillary racemes or narrow thyrses",
    k(
      "inflorescence_type",
      "axillary racemes thyrses",
      "axillary raceme panicle"
    )
  ),
  C(
    "3(--4--5)-merous, bisexual",
    n("flower_perianth_merism", "3", q = "usually"),
    n("flower_perianth_merism", "4--5", q = "extreme_range"),
    k("flower_structural_sex_type")
  ),
  C("floral parts persistent", "flower | persistence"),
  C(
    "sepals more or less connate at the base, slightly imbricate in bud",
    sepal_fusion("connate"),
    "sepals | arrangement | in bud"
  ),
  C("petals longer than sepals", "petals | size"),
  C(
    "stamens twice as many as petals, in 2 distinct rows, inserted under the lower outer margin of the disc",
    n("flower_androecium_structural_whorls_count", "2"),
    "stamens | count | twice the petals"
  ),
  C("anthers versatile", "anthers | arrangement | versatile"),
  C("disc 3(--4--5)-lobed, each lobe forked", disc),
  C(
    "ovary (1--)2--3-carpellate, styles horizontally adnate to their carpels, stigmas small",
    n("flower_structural_carpels_count", "(1--)2--3"),
    "style | arrangement",
    "stigma | size"
  ),
  C("ovules sessile", "ovules | arrangement"),
  C(
    "Fruits dry, (1--)2(--3)-celled, indehiscent, flattened, distinctly winged, more or less emarginate, rarely flattened, ovoid, acute",
    k("fruit_fleshiness", "dry", "dry"),
    k("fruit_dehiscence", "indehiscent", "indehiscent"),
    k("fruit_shape", "flattened", "flattened"),
    k("dispersal_appendage", "winged", "wings"),
    "fruit | count | cells",
    "fruit | shape | 'rarely flattened, ovoid, acute' contradicts 'flattened'"
  ),
  C(
    "Seeds attached adaxially nearly halfway down; testa thin; cotyledons plano-convex",
    "seed | arrangement",
    testa,
    endosperm
  )
)

soulamea_amara <- taxon(
  "Soulamea amara",
  "species",
  region = region,
  P(442),
  C(
    "Shrub or small tree to 5(--15) m tall",
    k("plant_growth_form"),
    v("plant_height", "to 5 m", q = "usually"),
    v("plant_height", "to 15 m", q = "extreme_range")
  ),
  C(
    "young shoots and buds rusty tomentose",
    "twigs | indumentum | young shoots and buds"
  ),
  C(
    "Leaves crowded at the apex of the branchlets, on dropping leaving large scars",
    k("leaf_arrangement", "crowded", "crowded"),
    "twigs | surface | leaf scars"
  ),
  C(
    "blade obovate-oblong, 10--35 x 4--12 cm",
    k("leaf_shape"),
    lw("leaf", "10--35 x 4--12 cm")
  ),
  C(
    "base cuneate, apex blunt but sometimes mucronate",
    k("leaf_base_shape", "cuneate", "cuneate"),
    k("leaf_apex_shape", "blunt", "obtuse"),
    "leaf | shape | mucronate apex"
  ),
  C(
    "midrib and veins hairy below",
    "midrib | indumentum | hairs on the veins only"
  ),
  C(
    "midrib slightly immersed or inconspicuous above, strongly prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins straight, parallel, ending in an intramarginal looped vein, sulcate, slightly prominent or inconspicuous above",
    "lateral veins | arrangement | intramarginal looped vein",
    "lateral veins | surface | relief"
  ),
  C(
    "intercostal veins finely dense-reticulate beneath",
    "leaf | venation | intercostal veins"
  ),
  C(
    "stalks pithy, shrunken at the base when dry, sometimes also at apex, hairy, 3--8 cm long",
    v("petiole_length", "3--8 cm"),
    "petiole | description",
    "petiole | indumentum"
  ),
  C(
    "Inflorescences erect, shorter than the leaves, 3--12 cm long",
    v("inflorescence_length", "3--12 cm"),
    "inflorescence | arrangement | erect"
  ),
  C(
    "Flowers c. 2 mm long; pedicels to 5 mm long",
    v("flower_length", "c. 2 mm"),
    v("pedicel_length", "to 5 mm")
  ),
  C(
    "sepals puberulous, erect, appressed, 0.5--1.0 mm long",
    v("flower_sepal_length", "0.5--1.0 mm"),
    "sepals | indumentum",
    "sepals | arrangement"
  ),
  C(
    "petals concave, spreading, finally reflexed, sparsely hairy to glabrous, accrescent, to 2.5 x 1 mm",
    v("flower_petal_length", "to 2.5 mm"),
    v("flower_petal_width", "to 1 mm"),
    "petals | shape | concave",
    "petals | arrangement | spreading",
    "petals | indumentum"
  ),
  C(
    "stamens with glabrous filaments to 1 mm long, anthers c. 0.75 mm long",
    v("flower_filament_length", "to 1 mm"),
    v("flower_anther_length", "c. 0.75 mm"),
    "filaments | indumentum"
  ),
  C(
    "ovary 2--3-carpellate, never with more than 2 carpels fertile, carpels connate except at the top",
    n("flower_structural_carpels_count", "2--3"),
    "carpels | fusion",
    "carpels | count | at most 2 fertile"
  ),
  C(
    "Fruits obcordate, to 2 x 2.5 cm, strongly emarginate",
    v("fruit_length", "to 2 cm"),
    v("fruit_width", "to 2.5 cm"),
    "fruit | shape | obcordate has no level"
  ),
  C(
    "pericarp hard and corky",
    k("fruit_constitution", "hard corky", "hard corky")
  ),
  C(
    "wings often nearly touching near the inward curved style-bases",
    "fruit | description | wings"
  ),
  C(
    "Seeds round, 0.5--1 cm across",
    k("seed_shape", "round", "globoid"),
    v("seed_width", "0.5--1 cm")
  )
)

# Described only in the key to genera: scored like the numbered species; the
# whole annotation is also kept unmapped (section_text.csv).
harrisonia_perforata <- taxon(
  "Harrisonia perforata",
  "species",
  region = region,
  P(422),
  S("Description in key"),
  C(
    "Scandent prickly shrub",
    k(
      "plant_growth_form",
      "scandent shrub",
      "climber shrub"
    ),
    k("plant_physical_defence_structures", "prickly", "prickle")
  ),
  C(
    "branches with thorns",
    k("plant_physical_defence_structures", "thorns", "thorn")
  ),
  C("leaf-stalk winged", "petiole | shape | winged"),
  # the key line adds what the note lacks (#408)
  S("Key to genera (lead)"),
  C(
    "Sprawling or scrambling spiny shrubs",
    k("stem_growth_habit", "sprawling", "sprawling")
  )
)

own <- bind_rows(
  family,
  ailanthus,
  ailanthus_integrifolia,
  ailanthus_triphysa,
  allantospermum,
  allantospermum_borneense,
  brucea,
  brucea_javanica,
  eurycoma,
  eurycoma_longifolia,
  irvingia,
  irvingia_malayana,
  picrasma,
  picrasma_javanica,
  quassia,
  quassia_borneensis,
  quassia_indica,
  soulamea,
  soulamea_amara,
  harrisonia_perforata
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = if_else(
      block == "Harrisonia perforata",
      "Described only in the key to genera: scored like the numbered species.",
      NA_character_
    )
  ) |>
  bind_rows(tibble(
    block = paste(
      "Allantospermum borneense subsp.",
      c("borneense", "rostratrum")
    ),
    rank = "subspecies",
    status = "key annotation",
    flag = "Described only in the key to subspecies; not scored and nothing inherited."
  ))

# ---- section paragraphs, copy-down, output -----------------------------------
sections <- read_csv(
  file.path(raw_dir, "section_text.csv"),
  col_types = "ccic"
) |>
  transmute(
    block = taxon_name,
    population_region = if_else(
      flags$rank[match(block, flags$block)] %in% c("species", "subspecies"),
      region,
      NA_character_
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

members <- flags |>
  filter(rank == "species", status == "accepted") |>
  mutate(genus = word(block, 1), group = NA_character_, species = block)
with_pages <- mutate(own, pdf_page = printed_page - page_offset)
copied <- flora_copy_down(
  # Quassia "unisexual or bisexual, or polygamous" is an alternative
  filter(
    with_pages,
    rank != "species",
    !(block == "Quassia" & trait %in% "sex_type")
  ),
  filter(with_pages, rank == "species"),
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
