# Schirarend_1995: Rhamnaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 305-319.
#
# Input:   the clauses typed below from the text layer of Rhamnaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version, checked
#          against page renders); raw/section_text.csv (Distribution, Ecology,
#          ... paragraphs and the genera annotated in the key, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Schirarend_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Schirarend_1995"
page_offset <- 298L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
upper <- "upper surface"
stipules <- function(q = NULL) {
  k("leaf_stipule_presence", "stipules", "stipule_present", q = q)
}
spine <- k("plant_physical_defence_structures", "spine", "spine")
oblique <- k("leaf_base_shape", "asymmetric", "oblique", q = "often")
hooded <- petal_shape("cucullate", "hooded")
half_inferior <- k("flower_ovary_position", "semi-inferior", "half_inferior")
dehiscent <- function(term) k("fruit_dehiscence", term, "dehiscent")
explosive <- "fruit | description | explosive opening; candidate dispersal_syndrome ballistic (question 1)"
veins3 <- "leaf | venation | 3-veined from the base"
veins <- "leaf | venation"
# The key line that leads to one species described only in the key adds what its
# description lacks; repeated values are not entered again (#408).
key_lead <- S("Key to Ziziphus species (lead)")
fascicles <- "inflorescence | arrangement | fascicle has no level"
organs <- "twigs | indumentum | several organs in one sentence"
in_disc <- "ovary | arrangement | immersed in the disc"
endocarp <- "fruit | texture | endocarp"
hypanthium <- "hypanthium | shape"
sepals <- "sepals | shape"
thin <- "leaf | texture | 'very thin' has no level"
asymmetric <- "leaf | shape | asymmetric leaf"
spine_detail <- "spines | description | number, shape and size"
straggling <- "plant | description | straggling habit"

family <- taxon(
  "Rhamnaceae",
  "family",
  P(305),
  C(
    "Deciduous or evergreen, often thorny trees, shrubs, woody climbers or very rarely herbs",
    k("leaf_phenology", "deciduous evergreen", "deciduous evergreen"),
    k("plant_physical_defence_structures", "thorny", "thorn", q = "often"),
    k(
      "plant_growth_form",
      "trees shrubs woody climbers",
      "tree shrub climber_woody",
      q = "usually"
    ),
    k("plant_growth_form", "herbs", "herb", q = "very rarely")
  ),
  C("Leaves simple", k("leaf_compoundness")),
  C("alternate or rarely opposite", k("leaf_phyllotaxis")),
  C("pinnately veined or 3-veined", veins),
  C(
    "Stipules generally present, small, deciduous or often transformed into straight to recurved spines",
    stipules("generally"),
    k("plant_physical_defence_structures", "spines", "spine", q = "often"),
    "stipule | persistence"
  ),
  C(
    "Inflorescences basically cymose, cymes mostly axillary, sessile or peduncled, or reduced to many- to few-flowered fascicles",
    k("inflorescence_type", "cymose", "cyme"),
    k("inflorescence_type", "axillary", "axillary", q = "mostly"),
    fascicles
  ),
  C("Flowers radially symmetrical", k("flower_perianth_symmetry")),
  C(
    "4- or 5-merous, rarely 3- or 6- or 7-merous",
    n("flower_perianth_merism", "4--5", q = "usually"),
    n("flower_perianth_merism", "3", q = "rarely"),
    n("flower_perianth_merism", "6--7", q = "rarely")
  ),
  C(
    "bisexual or unisexual (plants monoecious and/or dioecious)",
    k("flower_structural_sex_type"),
    k("sex_type", "monoecious dioecious", "monoecious dioecious")
  ),
  C(
    "hypanthium resembling a calyx-tube, patelliform or hemispherical to tubular",
    hypanthium
  ),
  C(
    "sepal 4 or 5, valvate in bud, triangular, erect to more or less recurved during anthesis, often medially keeled within",
    "sepals | count",
    sepals
  ),
  C(
    "petals 4 or 5, rarely absent, usually smaller than the alternate sepals",
    "petals | count"
  ),
  C(
    "concave or hooded (cucullate), rarely almost flat, often shortly clawed, enfolding the epipetalous stamens",
    petal_shape("hooded"),
    "petals | shape | concave, clawed"
  ),
  C(
    "stamens 4 or 5, in a single series opposite the petals",
    n("flower_fertile_stamens_count", "4--5"),
    n("flower_androecium_structural_whorls_count", "1"),
    "stamens | arrangement | opposite the petals"
  ),
  C(
    "filaments thin, adnate to the base of the petals",
    filament_fusion("adnate", "adnate"),
    "filaments | shape"
  ),
  C(
    "anthers minute, versatile, generally 2-thecate",
    "anthers | arrangement | versatile",
    "anthers | count | thecae"
  ),
  C("dehiscing by longitudinal slits", k("flower_anther_dehiscence")),
  C(
    "disc intrastaminal, nectariferous, thin to more or less fleshy, entire or lobed, glabrous or rarely pubescent, free from the ovary or adnate around the base",
    "disc | description"
  ),
  C(
    "ovary superior or half-inferior",
    k(
      "flower_ovary_position",
      "superior half-inferior",
      "superior half_inferior"
    )
  ),
  C(
    "2--3(--5)-loculate, with 1 ovule in each locule",
    n("flower_structural_carpels_count", "2--3(--5)"),
    n("flower_ovules_per_functional_carpel_count", "1")
  ),
  C(
    "ovules anatropous, basal and erect",
    k("flower_gynoecium_placentation"),
    "ovules | arrangement | anatropous, erect"
  ),
  C(
    "Fruit a capsule or a dry or fleshy drupe with 1--3 dehiscent or indehiscent stones (endocarpids), often winged",
    k("fruit_type"),
    k("fruit_fleshiness"),
    "fruit | count | stones",
    "fruit | description | often winged"
  ),
  C(
    "Seeds with scanty fleshy endosperm or rarely without endosperm; embryo large, oily, straight or rarely bent",
    "seed | description | endosperm and embryo"
  )
)

alphitonia <- taxon(
  "Alphitonia",
  "genus",
  P(307),
  C(
    "Evergreen trees or shrubs",
    k("leaf_phenology"),
    k("plant_growth_form")
  ),
  C(
    "buds and young stems often more or less densely brownish pubescent",
    "twigs | indumentum | young stems"
  ),
  C(
    "Bark and wood of several species with rather strong smell of sarsaparilla",
    "bark | description | smell"
  ),
  C("Leaves alternate", k("leaf_phyllotaxis")),
  C(
    "ovate to obovate or elliptic to lanceolate, rarely almost cordate",
    k(
      "leaf_shape",
      "ovate to obovate or elliptic to lanceolate",
      q = "usually"
    ),
    "leaf | shape | almost cordate"
  ),
  C("chartaceous to coriaceous", k("leaf_constitution")),
  C("venation pinnate", veins),
  C(
    "blade usually glabrous above, whitish or rusty pubescent underneath",
    k("leaf_hairs_adult_leaves", "pubescent", "hairy")
  ),
  C(
    "stipules small, deciduous",
    stipules(),
    "stipule | persistence"
  ),
  C(
    "Inflorescences many-flowered, di- or trichotomous, axillary or rarely terminal cymes",
    k("inflorescence_type", "axillary", "axillary", q = "usually"),
    k("inflorescence_type", "terminal", "terminal", q = "rarely"),
    k("inflorescence_type", "cymes", "cyme"),
    "inflorescence | branching"
  ),
  C("Flowers 5--7-merous", n("flower_perianth_merism", "5--7")),
  C("hypanthium patelliform to hemisperical", hypanthium),
  C("sepals 5, triangular, keeled within", "sepals | count", sepals),
  C(
    "petals 5, clawed, cucullate",
    hooded,
    "petals | count",
    "petals | shape | clawed"
  ),
  C("stamens 5", n("flower_fertile_stamens_count", "5")),
  C("disc mainly thick, nectariferous", "disc | description"),
  C(
    "ovary inferior, immersed in the stout disc",
    k("flower_ovary_position", "inferior", "inferior"),
    in_disc
  ),
  C("2--3-locular", n("flower_structural_carpels_count", "2--3")),
  C(
    "style short, 2--3-lobed, basally often densely whitish to yellowish pubescent or glabrous",
    "style | division",
    "style | indumentum"
  ),
  C(
    "Fruits drupaceous, globose or broadly ovoid",
    k("fruit_type"),
    k("fruit_shape")
  ),
  P(308),
  C("mesocarp thick, mealy", "fruit | texture | mesocarp"),
  C(
    "endocarp splitting longitudinally into 2 to 3, hard and coriaceous endocarpids, at the base surrounded by the persistent hypanthium",
    dehiscent("splitting"),
    endocarp
  ),
  C(
    "Seeds more or less completely enclosed by a loose, membranous, reddish brown aril",
    k("dispersal_appendage"),
    "aril | colour"
  ),
  C(
    "testa smooth, crustaceous",
    k("seed_surface_texture"),
    "seed | texture | testa"
  ),
  C(
    "embryo straight; endosperm cartilaginous",
    "seed | description | endosperm and embryo"
  )
)

alphitonia_excelsa <- taxon(
  "Alphitonia excelsa",
  "species",
  region = region,
  P(308),
  C(
    "Small to medium-sized tree rarely to 30 m high",
    k("plant_growth_form"),
    v("plant_height", "to 30 m", q = "rarely")
  ),
  C("bole straight to 20 m high", "bole | size"),
  C(
    "Bark and wood with a rather strong smell of wintergreen",
    "bark | description | smell"
  ),
  C("Bark smooth, grey to brownish", k("bark_texture"), k("bark_colour")),
  C(
    "inner bark thin, greenish, more or less straw, cambium yellow",
    "inner bark | colour"
  ),
  C("Sapwood whitish; heartwood reddish brown", "sapwood | colour"),
  C(
    "Young twigs, axillary buds, stipules, petioles and lower surface of the leaves more or less densely yellowish to whitish pubescent",
    organs
  ),
  C(
    "Stipules minute, acute triangular, early deciduous",
    stipules(),
    "stipule | shape",
    "stipule | persistence"
  ),
  C("Leaves alternate", k("leaf_phyllotaxis")),
  C("chartaceous to subcoriaceous", k("leaf_constitution")),
  C(
    "ovate-lanceolate or elliptic, 6--20(--30) x 3--6(--10) cm",
    k("leaf_shape"),
    lw("leaf", "6--20(--30) x 3--6(--10) cm")
  ),
  C("base acute or obtuse to rounded, rarely cordate", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C("apex acute to shortly acuminate", k("leaf_apex_shape")),
  C(
    "midrib prominent below, impressed above",
    "midrib | surface | relief"
  ),
  C("lateral veins 10--14 pairs", "lateral veins | count"),
  C("petioles 5--10 mm long", v("petiole_length", "5--10 mm")),
  C(
    "Inflorescences terminal or axillary cymes",
    k("inflorescence_type")
  ),
  C(
    "Flowers about 4--5 mm in diameter, light green to yellowish",
    v("flower_diameter", "4--5 mm"),
    k("flower_colour")
  ),
  C(
    "5-merous, rarely 6- or 7-merous",
    n("flower_perianth_merism", "5", q = "usually"),
    n("flower_perianth_merism", "6--7", q = "rarely")
  ),
  C("hypanthium shallow hemispherical", hypanthium),
  C("sepals about 1.5 mm long", v("flower_sepal_length", "c. 1.5 mm")),
  C("petals erect to slightly recurved", "petals | arrangement"),
  C("stamens about 1.5 mm long", v("flower_stamen_length", "c. 1.5 mm")),
  C(
    "disc shallow, lining the hypanthium, ring-shaped, glandulous",
    "disc | description"
  ),
  C(
    "ovary obconical, whitish tomentose",
    "ovary | shape",
    "ovary | indumentum"
  ),
  C("style conical", style_shape("conical")),
  C(
    "Fruits globose to broadly ovoid, to 15 mm in diameter",
    k("fruit_shape"),
    v("fruit_width", "to 15 mm")
  ),
  C(
    "greenish when young, black when ripe",
    k("fruit_colour", "black", "black", note = "Ripe colour."),
    "fruit | colour | young fruit"
  ),
  C(
    "Seeds often permanently attached to the receptacle after dehiscence of the fruit",
    dehiscent("dehiscence"),
    "seed | persistence"
  )
)

colubrina <- taxon(
  "Colubrina",
  "genus",
  P(311),
  C(
    "Deciduous or evergreen trees and shrubs, rarely scandent",
    k("leaf_phenology", "deciduous evergreen", "deciduous evergreen"),
    k("plant_growth_form", "trees shrubs", "tree shrub", q = "usually"),
    k("plant_growth_form", "scandent", "climber", q = "rarely")
  ),
  C(
    "Stipules minute, early deciduous",
    stipules(),
    "stipule | persistence"
  ),
  C("Leaves alternate to rarely opposite", k("leaf_phyllotaxis")),
  C("chartaceous to subcoriaceous", k("leaf_constitution")),
  C("margin entire, serrate or crenate", k("leaf_margin")),
  C("venation pinnate or acrodromous from the base", veins),
  C(
    "Inflorescence an axillary cyme or small thyrse, sessile or shortly peduncled, mainly few-flowered",
    k(
      "inflorescence_type",
      "axillary cyme thyrse",
      "axillary cyme panicle"
    )
  ),
  C(
    "Flowers usually 5-merous",
    n("flower_perianth_merism", "5", q = "usually")
  ),
  C("bisexual", k("flower_structural_sex_type")),
  C("perigynous", "flower | description | perigynous"),
  C("hypanthium hemispherical", hypanthium),
  C(
    "sepals 5, triangular, rather densely pubescent outside, conspicuously keeled within, deciduous",
    "sepals | count",
    sepals,
    "sepals | indumentum"
  ),
  C("petals 5, clawed", "petals | count", "petals | shape | clawed"),
  C(
    "stamens 5, about as long as petals, dehiscing introrsely",
    n("flower_fertile_stamens_count", "5"),
    k("flower_anther_orientation")
  ),
  C("disc massive, fleshy", "disc | description"),
  C(
    "ovary semi-inferior, 3(--4)-locular",
    half_inferior,
    n("flower_structural_carpels_count", "3(--4)")
  ),
  C(
    "styles 3-lobed to trifid, stigmas 3",
    "style | division",
    "stigma | count"
  ),
  C(
    "Fruit a subglobose, 3-lobed capsule",
    k("fruit_type"),
    k("fruit_shape"),
    "fruit | shape | 3-lobed"
  ),
  C(
    "mesocarp thin, dry or rather fleshy",
    k("fruit_fleshiness"),
    "fruit | texture | mesocarp"
  ),
  C(
    "endocarp cartilaginous to woody, splitting into 3 ventrally dehiscent endocarpids",
    k("fruit_dehiscence"),
    endocarp
  ),
  C(
    "Seeds broadly obovate, shiny",
    k("seed_surface_reflectivity"),
    "seed | shape | broadly obovate"
  ),
  C(
    "rarely with a minute basal aril",
    k("dispersal_appendage", "aril", "aril", q = "rarely")
  ),
  C(
    "surface smooth or pitted",
    k("seed_surface_texture", "smooth pitted", "smooth pitted")
  ),
  C(
    "testa coriaceous to bony; endosperm fleshy, thick",
    "seed | texture | testa"
  )
)

colubrina_asiatica <- taxon(
  "Colubrina asiatica",
  "species",
  region = region,
  P(311),
  S("Description in key"),
  C(
    "Sprawling shrub",
    k("plant_growth_form"),
    k("stem_growth_habit", "sprawling", "sprawling")
  ),
  C(
    "Leaves ovate to cordate",
    k("leaf_shape", "ovate cordate", "ovate cordate")
  ),
  C("very thin, pinnately veined", thin, veins),
  C("margin dentate", k("leaf_margin")),
  C(
    "Flowers in few-flowered thyrses",
    k("inflorescence_type", "thyrses", "panicle")
  ),
  C(
    "Fruit a globose capsule with explosive dehiscence",
    k("fruit_type"),
    k("fruit_shape"),
    dehiscent("dehiscence"),
    explosive
  ),
  S("Key to Colubrina species (lead)"),
  C(
    "Small coastal shrub",
    "plant | description | coastal"
  ),
  C("Leaves chartaceous", k("leaf_constitution"))
)

colubrina_beccariana <- taxon(
  "Colubrina beccariana",
  "species",
  region = region,
  P(312),
  C(
    "Small to medium-sized tree to 25 m high",
    k("plant_growth_form"),
    v("plant_height", "to 25 m")
  ),
  C(
    "bole up to 20 m, diameter to 50 cm",
    v("stem_diameter", "to 50 cm"),
    "bole | size | height"
  ),
  C("sometimes with weak buttresses", k("stem_base_form")),
  C(
    "Bark smooth or slightly dimpled, very brittle, reddish brown to dark brown",
    k("bark_texture"),
    k("bark_colour"),
    "bark | surface | dimpled",
    "bark | texture | brittle"
  ),
  C(
    "inner bark light red, pale yellow near cambium",
    "inner bark | colour"
  ),
  C("Wood very hard, sapwood pale yellow", "sapwood | colour"),
  C(
    "Young branches, axillary buds, petioles, major leaf venation, peduncles, pedicels and gynoecium densely rusty pubescent",
    organs
  ),
  C(
    "Stipules subulate, to 4 mm long, early deciduous",
    stipules(),
    v("leaf_stipule_length", "to 4 mm"),
    "stipule | shape",
    "stipule | persistence"
  ),
  C("Leaves alternate", k("leaf_phyllotaxis")),
  C("subcoriaceous", k("leaf_constitution")),
  C(
    "oblong-elliptic to oblong-obovate, 10--22 x 3.5--8.5 cm",
    k("leaf_shape"),
    lw("leaf", "10--22 x 3.5--8.5 cm")
  ),
  C("base acute", k("leaf_base_shape")),
  C(
    "margin slightly revolute, entire to finely serrulate",
    k("leaf_margin_posture"),
    k("leaf_margin")
  ),
  C(
    "individual teeth minute, appressed, bearing a black, glandular apex",
    "leaf | margin | glandular teeth"
  ),
  C("apex acuminate", k("leaf_apex_shape")),
  C(
    "acumen 1--2 cm long and 2--3 mm wide, apically rounded",
    "leaf | size | acumen"
  ),
  C(
    "venation pinnate, slightly impressed above, more or less prominent below",
    veins
  ),
  C(
    "lateral veins 4--6 pairs, basal ones extending into the upper half of the lamina",
    "lateral veins | count"
  ),
  C(
    "intercostal veins rectangular to the midrib, strongly percurrent between superadjacent lateral veins",
    "leaf | venation | intercostal veins"
  ),
  C("petioles 6--15 mm long", v("petiole_length", "6--15 mm")),
  C(
    "Inflorescences axillary fascicles or shortly peduncled cymes",
    k("inflorescence_type", "axillary cymes", "axillary cyme"),
    fascicles
  ),
  C("pedicels 1--3 mm long", v("pedicel_length", "1--3 mm")),
  C("Flowers 5(--6)-merous", n("flower_perianth_merism", "5(--6)")),
  C("hypanthium shallow patelliform", hypanthium),
  C("sepals triangular to acuminate, distinctly keeled within", sepals),
  C(
    "petals obovate, cucullate",
    petal_shape("obovate cucullate", "obovate hooded")
  ),
  C("disc fleshy, slightly grooved", "disc | description"),
  C(
    "ovary immersed in the fleshy disc, densely brownish pubescent, 2--3-locular",
    n("flower_structural_carpels_count", "2--3"),
    in_disc,
    "ovary | indumentum"
  ),
  C(
    "style more or less deeply bi- to tri-fid, stigmas 3, slightly capitate",
    "style | division",
    "stigma | shape"
  ),
  C(
    "Fruits globose, 10--16 mm in diameter, glabrous",
    k("fruit_shape"),
    v("fruit_width", "10--16 mm"),
    k("fruit_surface_hairs")
  ),
  C("exocarp flaky, black when dry", "fruit | colour | dried state"),
  C("mesocarp thin", "fruit | size | mesocarp"),
  C(
    "endocarp woody, splitting into 3 explosively dehiscing endocarpids when ripe",
    k("fruit_dehiscence"),
    endocarp,
    explosive
  ),
  C("pedicels to 2 cm long", "pedicel | size | in fruit"),
  C("Seeds 8--10 mm across", v("seed_width", "8--10 mm")),
  C(
    "testa glossy, reddish brown",
    k("seed_surface_reflectivity"),
    k("seed_colour")
  )
)

rhamnus <- taxon(
  "Rhamnus",
  "genus",
  P(312),
  C(
    "Deciduous or evergreen trees and shrubs, rarely climbing, often thorny",
    k("leaf_phenology", "deciduous evergreen", "deciduous evergreen"),
    k("plant_growth_form", "trees shrubs", "tree shrub", q = "usually"),
    k("plant_growth_form", "climbing", "climber", q = "rarely"),
    k("plant_physical_defence_structures", "thorny", "thorn", q = "often")
  ),
  C("Stipules small, caducous", stipules(), "stipule | persistence"),
  C("Leaves alternate or rarely opposite", k("leaf_phyllotaxis")),
  C(
    "glabrous to rather densely pubescent",
    k("leaf_hairs_adult_leaves")
  ),
  C("membranous to coriaceous", k("leaf_constitution")),
  C("venation pinnate", veins),
  C("margin entire to toothed", k("leaf_margin")),
  C(
    "Inflorescences axillary cymes, sessile or peduncled, rarely reduced to a solitary flower",
    k("inflorescence_type", "axillary cymes", "axillary cyme", q = "usually"),
    k("inflorescence_type", "solitary", "solitary", q = "rarely")
  ),
  C("Flowers perigynous", "flower | description | perigynous"),
  C(
    "bisexual or unisexual by abortion",
    k("flower_structural_sex_type")
  ),
  C("hypanthium campanulate to urceolate", hypanthium),
  C("sepals 4--5", n("flower_perianth_merism", "4--5")),
  P(313),
  C("deltoid, valvate in bud", sepals),
  C(
    "petals 4--5 or rarely wanting, minute, usually shortly clawed",
    "petals | count",
    "petals | shape | clawed"
  ),
  C(
    "concave to hooded",
    petal_shape("hooded"),
    "petals | shape | concave"
  ),
  C(
    "stamens 4--5, sterile and rudimentary or completely wanting in female flower",
    n("flower_fertile_stamens_count", "4--5"),
    "staminodes | presence"
  ),
  C("disc nectariferous, lining the floral tube", "disc | description"),
  C("ovary superior", k("flower_ovary_position")),
  C(
    "2--3(--4)-locular, each locule with one solitary, erect, anatropous ovule",
    n("flower_structural_carpels_count", "2--3(--4)"),
    n("flower_ovules_per_functional_carpel_count", "1")
  ),
  C("stigma 3-lobed or stigmata 2--3", "stigma | division"),
  C(
    "Fruit a globular to obovoidal drupe with 2--3(--4) endocarpids",
    k("fruit_type"),
    k("fruit_shape", "globular obovoidal", "globoid obovoid"),
    "fruit | count | stones"
  ),
  C(
    "mesocarp fleshy to coriaceous, often with tanniferous idioblasts or mucilage cavities",
    "fruit | texture | mesocarp"
  ),
  C(
    "endocarp cartilaginous to woody; endocarpids abaxially convex, adaxially slightly angular to almost flat, dehiscent or indehiscent",
    endocarp
  ),
  C(
    "Seeds narrow ellipsoidal to obovoidal, rarely suborbicular",
    k("seed_shape", "ellipsoidal", "ellipsoid", q = "usually"),
    k("seed_shape", "suborbicular", "orbicular", q = "rarely"),
    "seed | shape | obovoidal has no level"
  ),
  C(
    "testa membranous; endosperm fleshy, scanty; embryo large",
    "seed | description | testa, endosperm and embryo"
  )
)

rhamnus_borneensis <- taxon(
  "Rhamnus borneensis",
  "species",
  region = region,
  P(313),
  C(
    "Small tree to 15 m high",
    k("plant_growth_form"),
    v("plant_height", "to 15 m")
  ),
  C("crown small", "crown | size"),
  C(
    "bole straight, diameter to 20 cm",
    v("stem_diameter", "to 20 cm"),
    "bole | shape"
  ),
  C("Bark rugulose", "bark | surface | rugulose"),
  C("inner bark yellow, fibrous, without latex", "inner bark | colour"),
  C("Sapwood silky white, heartwood dark brown", "sapwood | colour"),
  C(
    "Young twigs, axillary buds, stipules, petioles, pedicels, flower buds and lower surface of the leaves densely yellowish pubescent, indument composed of stellate hairs",
    organs
  ),
  C(
    "branches soon glabrescent, with smooth, red to red-brown bark, without lenticels",
    "twigs | indumentum | glabrescent",
    "twigs | colour"
  ),
  C(
    "Leaves lanceolate-elliptic to obovate",
    k("leaf_shape")
  ),
  C("chartaceous to subcoriaceous", k("leaf_constitution")),
  C(
    "shiny and glabrous above, densely whitish to yellowish pubescent below",
    k("leaf_surface_reflectivity", "shiny", "shiny", em = upper),
    k("leaf_hairs_adult_leaves", "pubescent", "hairy")
  ),
  C("7.5--14 x 3--5.5 cm", lw("leaf", "7.5--14 x 3--5.5 cm")),
  C("base acute", k("leaf_base_shape")),
  C(
    "margin slightly revolute, entire to finely serrulate",
    k("leaf_margin_posture"),
    k("leaf_margin")
  ),
  C("apex rounded or acute to acuminate", k("leaf_apex_shape")),
  C("acumen blunt or broadly triangular", "leaf | shape | acumen"),
  C(
    "lateral veins 7--11 pairs, straight to slightly curved, parallel, ex-medially anastomosing with each forming well-developed marginal loopes",
    "lateral veins | count",
    "lateral veins | arrangement | looped"
  ),
  C(
    "Inflorescences axillary fascicles or shortly peduncled, few-flowered cymes",
    k("inflorescence_type", "axillary cymes", "axillary cyme"),
    fascicles
  ),
  C("Flowers 4--5 mm in diameter", v("flower_diameter", "4--5 mm")),
  C("pedicels 4--7 mm long", v("pedicel_length", "4--7 mm")),
  C("hypanthium hemispheric to campanulate", hypanthium),
  C(
    "sepals deltoid to acute triangular, 1.5--2 mm long and wide, distinctly keeled within",
    v("flower_sepal_length", "1.5--2 mm"),
    v("flower_sepal_width", "1.5--2 mm"),
    sepals
  ),
  C(
    "petals cucullate, clawed, distinctly 2-lobed, 1.5--2 mm long",
    petal_shape("cucullate 2-lobed", "hooded bilobed"),
    v("flower_petal_length", "1.5--2 mm"),
    "petals | shape | clawed"
  ),
  C("stamens 1--1.5 mm long", v("flower_stamen_length", "1--1.5 mm")),
  C("disc thin, lining the hypanthium, glabrous", "disc | description"),
  C(
    "ovary very small, conical to globose, 3-locular, glabrous",
    n("flower_structural_carpels_count", "3"),
    "ovary | shape",
    "ovary | indumentum"
  ),
  C(
    "style undivided, cylindric, stigma slightly 3-partite, inconspicously capitate",
    "style | shape",
    "stigma | division"
  ),
  C(
    "Fruits red, globose to obovoid, with 2--3 endocarpids",
    k(
      "fruit_colour",
      "red",
      "red",
      note = "Only colour printed; ripeness not stated."
    ),
    k("fruit_shape"),
    "fruit | count | stones"
  ),
  C("mesocarp coriaceous", "fruit | texture | mesocarp"),
  C("endocarp stony, endocarpids lenticular", endocarp),
  C(
    "Seeds elliptic to cylindric",
    k("seed_shape", "elliptic cylindric", "ellipsoid cylindrical")
  )
)

ziziphus <- taxon(
  "Ziziphus",
  "genus",
  P(314),
  C(
    "Deciduous or evergreen, small to medium-sized trees, erect or straggling shrubs or to 30 m high woody climbers",
    k("leaf_phenology", "deciduous evergreen", "deciduous evergreen"),
    k("plant_growth_form"),
    v("plant_height_climbing_plant", "to 30 m"),
    straggling
  ),
  C(
    "often armed",
    k(
      "plant_physical_defence_structures",
      "armed",
      "sharp_pointed_defence",
      q = "often"
    )
  ),
  C(
    "Stipules small, deciduous or often transformed into straight or recurved spines",
    stipules(),
    k("plant_physical_defence_structures", "spines", "spine", q = "often"),
    "stipule | persistence"
  ),
  C("Leaves alternate", k("leaf_phyllotaxis")),
  C(
    "usually distinctly 3-veined from the base, rarely pinnately veined, often slightly asymmetric",
    veins3,
    asymmetric
  ),
  C("margin entire or serrate to crenate", k("leaf_margin")),
  C(
    "Inflorescences axillary fascicles or sessile or peduncled, umbel-like cymes, rarely terminal or axillary thyrses",
    k("inflorescence_type", "axillary cymes", "axillary cyme", q = "usually"),
    k(
      "inflorescence_type",
      "terminal axillary thyrses",
      "terminal axillary panicle",
      q = "rarely"
    ),
    fascicles
  ),
  C("Flowers perigynous", "flower | description | perigynous"),
  C("bisexual", k("flower_structural_sex_type")),
  C("yellowish to greenish", k("flower_colour")),
  C("hypanthium shallow patelliform to hemispherical", hypanthium),
  C(
    "sepals 5, keeled inside, early deciduous",
    n("flower_perianth_merism", "5"),
    sepals,
    "sepals | persistence"
  ),
  C(
    "petals 5, cucullate, clawed, rarely absent",
    hooded,
    "petals | count",
    "petals | shape | clawed"
  ),
  C(
    "disc nectariferous, fleshy, mainly flat, 5- to 10-lobed, lining the hypanthium",
    "disc | description"
  ),
  C(
    "ovary 2--3(--4)-locular",
    n("flower_structural_carpels_count", "2--3(--4)")
  ),
  C(
    "styles 2--4, stigma 2--3(--4), very small, slightly capitate",
    "style | count",
    "stigma | shape"
  ),
  C(
    "Fruits drupaceous",
    k("fruit_type")
  ),
  C(
    "fleshy or almost dry, exclusively one-stoned",
    k("fruit_fleshiness", "fleshy", "fleshy"),
    "fruit | count | stones"
  ),
  C("mesocarp fleshy to leathery", "fruit | texture | mesocarp"),
  C("endocarp bony to woody, surface smooth to furrowed", endocarp),
  C(
    "Seeds ellipsoid, nearly plano-convex, raphe lateral",
    k("seed_shape"),
    "seed | shape | nearly plano-convex"
  ),
  C(
    "testa thin, membranous; endosperm scanty, fleshy; embryo straight",
    "seed | description | testa, endosperm and embryo"
  )
)

ziziphus_borneensis <- taxon(
  "Ziziphus borneensis",
  "species",
  region = region,
  P(317),
  S("Description in key"),
  C(
    "Straggling shrub or woody climber",
    k("plant_growth_form"),
    straggling
  ),
  C("with recurved stipulary spines", spine, spine_detail),
  C(
    "plant often densely ferruginous-tomentose",
    "plant | indumentum | whole plant"
  ),
  C("Leaves elliptic to oblong-elliptic", k("leaf_shape")),
  C("chartaceous to subcoriaceous", k("leaf_constitution")),
  C("base often distinctly asymmetric", oblique),
  C("margin entire to minutely dentate", k("leaf_margin")),
  C("apex acuminate", k("leaf_apex_shape")),
  C("Flowers in axillary fascicles", k("inflorescence_type"), fascicles),
  C(
    "Fruits a very large ellipsoid drupe",
    k("fruit_type"),
    k("fruit_shape")
  ),
  key_lead,
  C(
    "Fruits ellipsoid, with flattened base and acuminate apex, to 4 cm long",
    v("fruit_length", "to 4 cm"),
    "fruit | shape | base and apex"
  )
)

ziziphus_cumingiana <- taxon(
  "Ziziphus cumingiana",
  "species",
  region = region,
  P(317),
  S("Description in key"),
  C(
    "Erect or straggling shrub with one recurved stipulary spine per node",
    k("plant_growth_form"),
    spine,
    straggling,
    spine_detail
  ),
  C(
    "Leaves ovate, often distinctly asymmetric, very thin",
    k("leaf_shape"),
    asymmetric,
    thin
  ),
  C("margin finely dentate", k("leaf_margin")),
  C(
    "Flowers in few-flowered axillary cymes, very small",
    k("inflorescence_type"),
    "flower | size"
  ),
  C("Drupes glabrous", k("fruit_type"), k("fruit_surface_hairs")),
  key_lead,
  C(
    "venation pattern of the lower surface dark coloured and typically distinct",
    veins
  ),
  C("Style undivided and glabrous", "style | description")
)

ziziphus_horsfieldii <- taxon(
  "Ziziphus horsfieldii",
  "species",
  region = region,
  P(317),
  S("Description in key"),
  C(
    "Straggling shrub with one short stipulary spine per node",
    k("plant_growth_form"),
    spine,
    straggling,
    spine_detail
  ),
  C(
    "Leaves ovate to elliptic, very thin, often somewhat asymmetric",
    k("leaf_shape"),
    asymmetric,
    thin
  ),
  C("base obtuse", k("leaf_base_shape")),
  C("margin minutely dentate", k("leaf_margin")),
  C("apex shortly acuminate", k("leaf_apex_shape")),
  C(
    "Flowers in axillary, dichotomously branched cymes",
    k("inflorescence_type"),
    "inflorescence | branching"
  ),
  C(
    "Drupes globose, densely brownish pubescent",
    k("fruit_type"),
    k("fruit_shape"),
    k("fruit_surface_hairs")
  ),
  key_lead,
  C(
    "Leaves with distinct arcs of veins diverging from the lateral veins",
    veins
  )
)

ziziphus_havilandii <- taxon(
  "Ziziphus havilandii",
  "species",
  region = region,
  P(317),
  S("Description in key"),
  C(
    "Straggling shrub with one recurved stipulary spine per node",
    k("plant_growth_form"),
    spine,
    straggling,
    spine_detail
  ),
  C(
    "plant more or less densely yellowish pubescent, glabrescent",
    "plant | indumentum | whole plant"
  ),
  C(
    "Leaves ovate, often asymmetric, very thin",
    k("leaf_shape"),
    asymmetric,
    thin
  ),
  C("base obtuse", k("leaf_base_shape")),
  C("margin minutely dentate", k("leaf_margin")),
  C(
    "Flowers in dichotomously branched, axillary cymes",
    k("inflorescence_type"),
    "inflorescence | branching"
  ),
  C(
    "Drupes globose to obovoid, densely yellowish to brownish pubescent",
    k("fruit_type"),
    k("fruit_shape"),
    k("fruit_surface_hairs")
  ),
  key_lead,
  C(
    "Leaves bearing a distinct intra-marginal vein",
    k("leaf_intramarginal_vein")
  )
)

ziziphus_suluensis <- taxon(
  "Ziziphus suluensis",
  "species",
  region = region,
  P(318),
  S("Description in key"),
  C(
    "Straggling shrub with one recurved stipulary spine per node",
    k("plant_growth_form"),
    spine,
    straggling,
    spine_detail
  ),
  C("Leaves elliptic", k("leaf_shape")),
  C("subcoriaceous", k("leaf_constitution")),
  C(
    "base obtuse to rounded, often somewhat asymmetric",
    k("leaf_base_shape", "obtuse to rounded"),
    oblique
  ),
  C("margin minutely dentate", k("leaf_margin")),
  C("apex acuminate", k("leaf_apex_shape")),
  C(
    "Flowers in small, axillary, few-flowered cymes",
    k("inflorescence_type")
  ),
  C(
    "Drupes globose to obovoid, densely brownish pubescent",
    k("fruit_type"),
    k("fruit_shape"),
    k("fruit_surface_hairs")
  ),
  key_lead,
  C(
    "Leaves without any intramarginal vein",
    k(
      "leaf_intramarginal_vein",
      "without intramarginal vein",
      "intramarginal_vein_absent"
    )
  )
)

ziziphus_crebrivenosa <- taxon(
  "Ziziphus crebrivenosa",
  "species",
  region = region,
  P(318),
  S("Description in key"),
  C(
    "Woody climber with one recurved stipulary spine per node and densely lenticellate branches",
    k("plant_growth_form"),
    spine,
    spine_detail,
    "twigs | surface | lenticellate"
  ),
  C(
    "Leaves obovate to elliptic, often somewhat asymmetric",
    k("leaf_shape"),
    asymmetric
  ),
  C("chartaceous", k("leaf_constitution")),
  C("base obtuse to rounded", k("leaf_base_shape")),
  C("margin faintly denticulate", k("leaf_margin")),
  C(
    "apex acute to obtusely acuminate and mucronate",
    k("leaf_apex_shape"),
    "leaf | shape | mucronate apex"
  ),
  C("Flowers in axillary cymes", k("inflorescence_type")),
  C(
    "Drupes globose, to 3 cm diameter, densely lenticellate",
    k("fruit_type"),
    k("fruit_shape"),
    v("fruit_width", "to 3 cm"),
    k("fruit_surface_texture")
  ),
  key_lead,
  C(
    "Leaves chartaceous to subcoriaceous",
    "leaf | texture | the description has chartaceous and is scored"
  ),
  C(
    "venation pattern typically prominent on the lower surface",
    veins
  ),
  C("Bark of twigs cream-coloured", "twigs | colour")
)

ziziphus_calophylla <- taxon(
  "Ziziphus calophylla",
  "species",
  region = region,
  P(318),
  S("Description in key"),
  C(
    "Sturdy straggling shrub, with short, solitary or paired stipulary spines",
    k("plant_growth_form"),
    spine,
    straggling,
    spine_detail
  ),
  C("Leaves coriaceous", k("leaf_constitution")),
  C("elliptic to oblong-elliptic", k("leaf_shape")),
  C(
    "base usually narrowed",
    "leaf | shape | base narrowed has no level"
  ),
  C("margin minutely dentate", k("leaf_margin")),
  C("apex acuminate", k("leaf_apex_shape")),
  C("Flowers in axillary or terminal cymes", k("inflorescence_type")),
  C(
    "Drupes globose, densely brownish tomentose",
    k("fruit_type"),
    k("fruit_shape"),
    k("fruit_surface_hairs")
  ),
  key_lead,
  C("venation pattern very delicate, never prominent", veins),
  C(
    "Bark of twigs brownish, not lenticellate",
    "twigs | colour",
    "twigs | surface | not lenticellate"
  )
)

ziziphus_angustifolius <- taxon(
  "Ziziphus angustifolius",
  "species",
  region = region,
  P(318),
  C(
    "Small to medium-sized, unarmed tree to 30 m high and 40 cm diameter",
    k("plant_growth_form"),
    k("plant_physical_defence_structures"),
    v("plant_height", "to 30 m"),
    v("stem_diameter", "to 40 cm")
  ),
  C("crown narrow conical", "crown | shape"),
  C("bole straight, rarely crooked, up to 20 m high", "bole | shape"),
  C(
    "sometimes with buttresses of about 1 m high and 1--1.5 m out",
    k("stem_base_form"),
    "bole | size | buttresses"
  ),
  C(
    "Bark not fissured, not peeling, with densely spaced lenticels",
    "bark | surface | lenticels"
  ),
  C(
    "greyish to brownish, about 0.2 mm thick",
    k("bark_colour"),
    v("bark_thickness", "c. 0.2 mm")
  ),
  C(
    "inner bark yellow to brownish, blaze straw-coloured, cambium orange",
    "inner bark | colour"
  ),
  C(
    "Sapwood hard, light to greyish brown, to 15 cm thick; heartwood hard and heavy, dark brown",
    "sapwood | colour"
  ),
  C(
    "Young twigs, axillary buds, stipules, petioles, peduncles, pedicels and flower buds rather densely yellowish to brownish pubescent",
    organs
  ),
  C(
    "older branches glabrescent, greyish to brownish, lenticellate",
    "twigs | indumentum | glabrescent",
    "twigs | colour"
  ),
  C(
    "Stipules minute, narrow lanceolate",
    stipules(),
    "stipule | shape"
  ),
  P(319),
  C(
    "not transformed into spines, 1--2 mm long, early deciduous",
    v("leaf_stipule_length", "1--2 mm"),
    "stipule | persistence"
  ),
  C("Leaves alternate", k("leaf_phyllotaxis")),
  C("chartaceous to subcoriaceous", k("leaf_constitution")),
  C(
    "symmetric, oblong-elliptic to oblong-ovate, 12--20 x 3--7 cm",
    k("leaf_shape"),
    lw("leaf", "12--20 x 3--7 cm")
  ),
  C("base obtuse to acute", k("leaf_base_shape")),
  C(
    "margin slightly revolute, finely serrate",
    k("leaf_margin_posture"),
    k("leaf_margin")
  ),
  C("apex acute to acuminate", k("leaf_apex_shape")),
  C(
    "acumen about 1--2 cm long, 0.5 cm wide, apically distinctly mucronate",
    "leaf | size | acumen"
  ),
  C("venation 3-veined from the base", veins3),
  C(
    "intercostal veins rectangular to the midrib, strongly parallel between the midrib and the lateral veins, outer intercostal veins anastomosing to form a slightly looped marginal vein",
    "leaf | venation | intercostal veins, looped marginal vein"
  ),
  C(
    "Inflorescences axillary, peduncled, branched cymes, to 3 cm long",
    k("inflorescence_type"),
    v("inflorescence_length", "to 3 cm")
  ),
  C("Flowers 4--6 mm in diameter", v("flower_diameter", "4--6 mm")),
  C("5-merous", n("flower_perianth_merism", "5")),
  C("greenish to yellowish", k("flower_colour")),
  C("pedicels 2--4 mm long", v("pedicel_length", "2--4 mm")),
  C("hypanthium patelliform", hypanthium),
  C("sepals triangular, keeled within", sepals),
  C("petals clawed, cucullate", hooded, "petals | shape | clawed"),
  C("stamens about 1.5 mm long", v("flower_stamen_length", "c. 1.5 mm")),
  C(
    "filaments pale greenish, anthers green",
    k("flower_anther_colour", "green", "green"),
    "filaments | colour"
  ),
  C(
    "disc prominent, glandulous, glabrous, yellow to ochre",
    "disc | description"
  ),
  C(
    "ovary immersed in the disc, 2--3-locular",
    n("flower_structural_carpels_count", "2--3"),
    in_disc
  ),
  C(
    "style 2--3-lobed, increasingly diverging during anthesis, stigmas distinctly papillous",
    "style | division",
    "stigma | surface"
  ),
  C("Fruits globose to obovoid", k("fruit_shape")),
  C("often 1-seeded", n("seeds_per_fruit", "1", q = "often")),
  C("10--20 mm diameter", v("fruit_width", "10--20 mm")),
  C("mesocarp comparatively thin", "fruit | size | mesocarp"),
  C("endocarp woody", endocarp)
)

own <- bind_rows(
  family,
  alphitonia,
  alphitonia_excelsa,
  colubrina,
  colubrina_asiatica,
  colubrina_beccariana,
  rhamnus,
  rhamnus_borneensis,
  ziziphus,
  ziziphus_angustifolius,
  ziziphus_borneensis,
  ziziphus_calophylla,
  ziziphus_crebrivenosa,
  ziziphus_cumingiana,
  ziziphus_havilandii,
  ziziphus_horsfieldii,
  ziziphus_suluensis
)
# Native species described in full, but only in the keys to species, are scored
# like the numbered ones (user, 2026-12-27).
key_species <- unique(own$block[own$source_section == "Description in key"])
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = if_else(
      block %in% key_species,
      "Described only in the key to species, in full: scored like the other species.",
      NA_character_
    )
  ) |>
  bind_rows(tibble(
    block = c("Berchemia", "Gouania", "Ventilago", "Smythea"),
    rank = "genus",
    status = "key annotation",
    flag = "Described only in the key to genera, no species named; not scored (#318), annotation kept unmapped."
  ))

# ---- section paragraphs, copy-down, output -----------------------------------
sections <- read_csv(
  file.path(raw_dir, "section_text.csv"),
  col_types = "ccic"
) |>
  transmute(
    block = taxon_name,
    population_region = if_else(
      flags$rank[match(block, flags$block)] == "species",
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

members <- own |>
  distinct(block, rank) |>
  filter(rank == "species") |>
  mutate(genus = word(block, 1), group = NA_character_, species = block)
with_pages <- mutate(own, pdf_page = printed_page - page_offset)
copied <- flora_copy_down(
  filter(with_pages, rank != "species"),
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
