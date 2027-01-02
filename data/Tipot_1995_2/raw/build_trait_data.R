# Tipot_1995_2: Connaraceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 187-197.
#
# Input:   the clauses typed below from the text layer of Connaraceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Tipot_1995_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Tipot_1995_2"
page_offset <- 180L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
leaflet <- "leaflet"
# A value whose range dash is missing in the electronic version.
restored <- function(f, note = "Range dash restored (raw/source_fixes.csv).") {
  \(raw) add_note(f(raw), note)
}
climber <- k("plant_growth_form", "woody climber", "climber_woody")
climber_or_shrub <- k(
  "plant_growth_form",
  "woody climber scandent shrub",
  "climber_woody climber shrub"
)
# The terminal leaflet of the imparipinnate leaf is not counted.
pairs <- function(x, q = NULL, note = NA) {
  \(raw) {
    r <- n("leaflet_count", x, em = "lateral leaflets", q = q, note = note)(raw)
    mutate(r, unit = "pairs")
  }
}
inflorescence_hairs <- "inflorescence | indumentum"
stipe <- "fruit stalk | size"
stipitate <- "fruit stalk | presence"
dried <- "leaflet | colour | when dry"
aril <- function(term) k("dispersal_appendage", term, "aril")
black_seed <- list(
  k("seed_colour", "black", "black"),
  k("seed_surface_reflectivity", "shiny", "shiny")
)
veins <- function(raw) C(raw, "lateral veins | description")
# Key annotations of genera: only the habit is scored, at genus rank.
annotated <- function(name, page, ...) {
  taxon(name, "genus", P(page), S("Key to genera (annotation)"), ...)
}
annotation <- "section | text | key annotation; only the habit is scored"
# Species described only in the key to Connarus species: the text after the
# name is scored in full. The line of the key that leads to the species alone
# adds what the text lacks; repeated values are not entered again (#408).
lead <- "Key to Connarus species (lead)"
key_species <- function(name, page, ...) {
  taxon(
    paste("Connarus", name),
    "species",
    region = region,
    P(page),
    S("Key to Connarus species (annotation)"),
    ...
  )
}
habitat <- function(raw) C(raw, "section | text | distribution and habitat")

family <- taxon(
  "Connaraceae",
  "family",
  P(187),
  C(
    "Mostly woody climbers or shrubs, rarely small trees",
    k(
      "plant_growth_form",
      "woody climbers shrubs",
      "climber_woody shrub",
      q = "mostly"
    ),
    k("plant_growth_form", "trees", "tree", q = "rarely")
  ),
  C(
    "Leaves alternate or spirally arranged, without stipules",
    k("leaf_phyllotaxis"),
    k("leaf_arrangement", "spirally arranged", "spiral"),
    k("leaf_stipule_presence", "without stipules", "stipule_absent")
  ),
  C(
    "pinnate with terminal leaflet (imparipinnate), rarely unifoliolate",
    k("leaf_compoundness", "pinnate unifoliolate", "compound"),
    k(
      "leaf_lamina_division",
      "pinnate",
      "pinnately_compound",
      q = "usually"
    ),
    "leaf | division | rarely unifoliolate"
  ),
  C(
    "base of petioles and petiolules swollen",
    "petiole | shape",
    "petiolule | shape"
  ),
  C(
    "leaflets not always opposite, pinnately veined or 3-veined, base often slightly peltate",
    "leaflet | arrangement",
    "leaflet | venation",
    "leaflet | shape | base slightly peltate"
  ),
  C(
    "Inflorescences paniculate, axillary or terminal, rarely on branches",
    k(
      "inflorescence_type",
      "paniculate axillary terminal",
      "panicle axillary terminal"
    ),
    "inflorescence | arrangement | rarely on branches"
  ),
  C(
    "Flowers 4--5-merous, bisexual or unisexual",
    n("flower_perianth_merism", "4--5"),
    k(
      "flower_structural_sex_type",
      "bisexual unisexual",
      "bisexual unisexual"
    )
  ),
  C(
    "sepals free or joined at base; petals free",
    k("flower_sepal_fusion", "free joined", "free connate"),
    petal_fusion("free", "free")
  ),
  C(
    "stamens free or joined at base, in two whorls, inner (epipetalous) rudimentary",
    filament_fusion("free joined", "free connate"),
    n("flower_androecium_structural_whorls_count", "2"),
    "stamens | description | inner whorl rudimentary"
  ),
  C(
    "ovary superior, usually 5-carpellate (in Connarus and Ellipanthus only 1-carpellate)",
    k("flower_ovary_position", "superior", "superior"),
    n("flower_structural_carpels_count", "5", q = "usually"),
    "ovary | count | one carpel in Connarus and Ellipanthus, scored there"
  ),
  C(
    "ovules 2 in each carpel, orthotropous or anatropous",
    n("flower_ovules_per_functional_carpel_count", "2"),
    "ovule | description"
  ),
  C(
    "placentation basal or axillar",
    k("flower_gynoecium_placentation", "basal axillar", "basal axile")
  ),
  C(
    "Fruits follicular, smooth, finely striate, or warty, reddish, stalked, with persistent calyx",
    k("fruit_type", "follicular", "follicle"),
    k("fruit_surface_texture", "smooth warty", "smooth bumpy"),
    k("fruit_colour", "reddish", "red"),
    "fruit | surface | finely striate",
    stipitate,
    "calyx | persistence"
  ),
  C(
    "splitting ventrally or dorsally, rarely circumscise at the base or indehiscent",
    k("fruit_dehiscence", "splitting", "dehiscent", q = "usually"),
    k("fruit_dehiscence", "indehiscent", "indehiscent", q = "rarely"),
    "fruit | description | where it splits"
  ),
  C(
    "Seeds one per carpel, with an arillode or sarcotesta, with or without endosperm",
    k("dispersal_appendage", "arillode sarcotesta", "aril sarcotesta"),
    "seed | count | per carpel",
    "seed | description | endosperm"
  ),
  C("cotyledons thick, flat", "cotyledons | shape")
)

agelaea <- annotated(
  "Agelaea",
  188,
  C(
    "Woody climbers, rarely scrambling shrubs",
    k(
      "plant_growth_form",
      "woody climbers",
      "climber_woody",
      q = "usually"
    ),
    k(
      "plant_growth_form",
      "scrambling shrubs",
      "climber shrub",
      q = "rarely"
    ),
    k("plant_climbing_mechanism", "scrambling", "scrambling", q = "rarely")
  ),
  C(
    "Flowers bisexual, 5-merous; petals much longer than sepals; stamens usually 10. Fruit papillose or rugulose to warty. Seeds shiny black, partly covered with orange or yellow arillode. Mainly in lowland primary and secondary forests. A. borneensis is widely distributed in Sabah and Sarawak; A. insignis is very uncommon and in Sarawak is represented by a few collections from Baram and Kuching areas but in Sabah is recorded only from Tawau; A. macrophylla is endemic to Sarawak, whereas A. trinervis is endemic to Sabah.",
    annotation
  )
)

roureopsis <- annotated(
  "Roureopsis",
  188,
  C(
    "Woody climbers, sometimes scandent shrubs",
    k(
      "plant_growth_form",
      "woody climbers",
      "climber_woody",
      q = "usually"
    ),
    k(
      "plant_growth_form",
      "scandent shrubs",
      "climber shrub",
      q = "sometimes"
    )
  ),
  C(
    "Inflorescences axillary, racemose or paniculate; bracts lanceolate, densely appressed hairy. Flowers bisexual, long-stalked, usually 5-merous; petals linear; stamens usually 10. Fruits oblique-ellipsoid, opening by a ventral slit, red, with persistent calyx. Seeds ellipsoid, hilum partly or entirely covered by a yellow fleshy arilloid.",
    annotation
  )
)

cnestis <- annotated(
  "Cnestis",
  189,
  C(
    "Woody climbers or scandent shrubs",
    k(
      "plant_growth_form",
      "woody climbers scandent shrubs",
      "climber_woody climber shrub"
    )
  ),
  C(
    "Inflorescenses axillary or in fascicles from knobs on branches. Flowers 5-merous; stamens 10; carpels 5. Fruits velvety brown, pear-shaped, stipitate. Seeds flattened bean-shaped, partially covered by a sarcotesta at the base. Found mainly in a primary and secondary mixed dipterocarp forests to 500 m.",
    annotation
  )
)

rourea <- annotated(
  "Rourea",
  189,
  C(
    "Woody climbers, shrubs, very rarely small trees",
    k(
      "plant_growth_form",
      "woody climbers shrubs",
      "climber_woody shrub",
      q = "usually"
    ),
    k("plant_growth_form", "trees", "tree", q = "very rarely")
  ),
  C(
    "Leaves very variable in size and shape. Inflorescences axillary. Flowers 5-merous; sepals ovate, imbricate, margin ciliate; petals twice or more longer than sepals; stamens 10, joined at base. Fruits usually 1 per flower, ellipsoid to ovoid, splitting ventrally. Seeds with the testa partly or almost entirely fleshy or seeds enveloped by fleshy arillode. Mainly found in low altitude, in primary and secondary mixed dipterocarp rainforests, along forest edges, river banks, and roadsides.",
    annotation
  )
)

connarus <- taxon(
  "Connarus",
  "genus",
  P(189),
  C(
    "Usually woody climbers, rarely shrubs or small trees",
    k(
      "plant_growth_form",
      "woody climbers",
      "climber_woody",
      q = "usually"
    ),
    k("plant_growth_form", "shrubs trees", "shrub tree", q = "rarely")
  ),
  C(
    "Leaves imparipinnate, sometimes trifoliolate, rarely unifoliolate",
    k(
      "leaf_compoundness",
      "imparipinnate trifoliolate unifoliolate",
      "compound"
    ),
    k(
      "leaf_lamina_division",
      "imparipinnate",
      "pinnately_compound",
      q = "usually"
    ),
    k(
      "leaf_lamina_division",
      "trifoliolate",
      "trifoliate",
      q = "sometimes"
    ),
    "leaf | division | rarely unifoliolate"
  ),
  C(
    "leaflets almost always pellucid-glandular punctate",
    "leaflet | glands"
  ),
  C(
    "Inflorescences terminal or axillary rarely on the branches or stems",
    k("inflorescence_type", "terminal axillary", "terminal axillary"),
    "inflorescence | arrangement | rarely on branches or stems"
  ),
  C(
    "Flowers bisexual, fragrant, 5- merous",
    k("flower_structural_sex_type"),
    k("flower_scent_production", "fragrant", "scent_produced"),
    n("flower_perianth_merism", "5")
  ),
  C(
    "sepals, petals, stamens punctate, seen as dark gland-dots in herbarium materials",
    "flower | glands"
  ),
  C(
    "sepals thick and fleshy, not accrescent in fruit",
    "sepals | texture",
    "sepals | description | not accrescent"
  ),
  C("petals nearly always hairy", "petals | indumentum"),
  C(
    "stamens 10, joined at base",
    n("flower_fertile_stamens_count", "10"),
    filament_fusion("joined", "connate")
  ),
  C(
    "ovary 1-carpellate, stigma capitate",
    n("flower_structural_carpels_count", "1"),
    "stigma | shape"
  ),
  C(
    "Fruits pod-like, opening lengthwise",
    k("fruit_dehiscence", "opening lengthwise", "dehiscent"),
    "fruit | shape | pod-like has no level"
  ),
  C(
    "base narrowed into a stipe, with small persistent calyx, apex short-beaked or curved",
    stipitate,
    "calyx | persistence",
    "fruit | shape | apex"
  ),
  C(
    "Seed 1, shiny black",
    n("seeds_per_fruit", "1"),
    black_seed
  ),
  C(
    "basal part partially enveloped by a fleshy, yellow arillode",
    aril("arillode"),
    "arillode | colour"
  )
)

impressinervis <- key_species(
  "impressinervis",
  190,
  C(
    "Usually shrub, rarely small tree reaching 5 m tall and 5 cm diameter",
    k("plant_growth_form", "shrub", "shrub", q = "usually"),
    k("plant_growth_form", "tree", "tree", q = "rarely"),
    v("plant_height", "to 5 m", q = "rarely"),
    v("stem_diameter", "to 5 cm", q = "rarely")
  ),
  C(
    "Inflorescences on short condensed panicles, peduncles stout",
    k("inflorescence_type", "panicles", "panicle"),
    "inflorescence | description"
  ),
  C(
    "Fruits obliquely obovoid, glabrous, stipitate, sparsely tomentose, slightly compressed",
    k("fruit_shape", "obovoid", "obovoid"),
    "fruit | indumentum | glabrous and sparsely tomentose (Tipot_1995_2 question 3)",
    "fruit | shape | slightly compressed",
    stipitate
  ),
  C(
    "bright orange-red, drying brown, apex rounded",
    k("fruit_colour", "orange red", "orange red"),
    "fruit | colour | when dry",
    "fruit | shape | apex"
  ),
  habitat(
    "Primary mixed dipterocarp forest; collected several times from Bukit Raya, Kapit District, Sarawak."
  ),
  S(lead),
  C(
    "Leaflets oblong-elliptic, apex shortly acuminate",
    k("leaf_shape", "oblong elliptic", "oblong elliptical", em = leaflet),
    k("leaf_apex_shape", "acuminate", "acuminate", em = leaflet)
  ),
  C(
    "all veins distinctly raised below, inter-costal veins scalariform",
    "leaflet | venation"
  )
)

grandis <- key_species(
  "grandis",
  190,
  C(
    "Woody climber, rarely shrub",
    k(
      "plant_growth_form",
      "woody climber",
      "climber_woody",
      q = "usually"
    ),
    k("plant_growth_form", "shrub", "shrub", q = "rarely")
  ),
  C("Branches glabrous", k("stem_hairs", em = "branches")),
  C(
    "Leaflets 1--2 pairs, obovate to lanceolate",
    pairs("1--2"),
    k("leaf_shape", em = leaflet)
  ),
  C(
    "Inflorescences usually densely fulvous-tomentose",
    inflorescence_hairs
  ),
  P(191),
  habitat(
    "Primary and secondary mixed dipterocarp forests, also in open areas and along river banks. Distributed widely in Sabah and Sarawak, fairly common."
  ),
  P(190),
  S(lead),
  C("Leaflets drying reddish brown", dried),
  C("Fruits obovoid", k("fruit_shape", "obovoid", "obovoid")),
  C(
    "pericarp coarse, thick and woody, c. 2 mm thick",
    k("fruit_constitution", "woody", "woody"),
    v("fruit_wall_thickness", "c. 2 mm")
  )
)

lucens <- key_species(
  "lucens",
  191,
  C(
    "Glabrous climber",
    k("plant_growth_form", "climber", "climber"),
    "plant | indumentum"
  ),
  C(
    "Leaflets 3--4 pairs, obovate to oblong-lanceolate",
    pairs("3--4"),
    k("leaf_shape", em = leaflet)
  ),
  C(
    "lateral veins drying purplish brown",
    "lateral veins | colour | when dry"
  ),
  C("Inflorescences broadly branched", "inflorescence | branching"),
  C(
    "Fruits trapezoid to oblique-ellipsoid, slightly flattened, not stipitate, drying purplish brown",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    "fruit | shape | trapezoid has no level; slightly flattened",
    "fruit stalk | presence | not stipitate",
    "fruit | colour | when dry"
  ),
  habitat("Recorded from Saribas and Kapit, Sarawak."),
  S(lead),
  C("Leaflets drying pale green", dried)
)

monocarpus <- key_species(
  "monocarpus",
  191,
  C("Woody climber", climber),
  C("Leaflets 2--4 pairs", pairs("2--4")),
  C("Inflorescences many-flowered", "inflorescence | count | many flowers"),
  C(
    "Sepals usually distinctly keeled, pubescent outside, glabrous inside",
    "sepals | shape",
    "sepals | indumentum"
  ),
  habitat(
    "Uncommon; in Sabah once found along the seashore in Lahad Datu; in Sarawak, collected from forest edges and river banks, and once on limestone."
  ),
  S(lead),
  C(
    "Fruits obliquely spindle-shaped, shortly stipitate",
    k("fruit_shape", "spindle-shaped", "fusiform"),
    stipitate
  ),
  C(
    "Reticulation of intercostal veins conspicuous",
    "leaflet | venation"
  )
)

winkleri <- key_species(
  "winkleri",
  191,
  C(
    "Woody climber, to 20 m high",
    climber,
    v("plant_height_climbing_plant", "to 20 m")
  ),
  C("Leaflets 2--3 pairs", pairs("2--3")),
  C(
    "Inflorescences to 5 cm long, laxly branched",
    v("inflorescence_length", "to 5 cm"),
    "inflorescence | branching"
  ),
  C(
    "Sepals ovate; petals ovate-lanceolate, thinly tomentose on both surfaces",
    petal_shape("ovate lanceolate"),
    "sepals | shape",
    "petals | indumentum"
  ),
  habitat(
    "Generally lowland forests. Few collections from Sabah, and only one from Sarawak."
  ),
  S(lead),
  C(
    "Fruits ellipsoid, more or less bulging, stipe 0.5--1 cm long",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    "fruit | shape | bulging",
    stipe
  ),
  C(
    "Reticulation of intercostal veins not conspicuous",
    "leaflet | venation"
  )
)

euphlebius <- key_species(
  "euphlebius",
  191,
  C(
    "Woody climber to 25 m high, sometimes a scandent shrub",
    k(
      "plant_growth_form",
      "woody climber",
      "climber_woody",
      q = "usually"
    ),
    k(
      "plant_growth_form",
      "scandent shrub",
      "climber shrub",
      q = "sometimes"
    ),
    v("plant_height_climbing_plant", "to 25 m")
  ),
  C(
    "Branchlets, petioles, rachises and petiolules densely ferruginous hairy",
    k("stem_hairs", "hairy", "hairy", em = "twigs"),
    "petiole | indumentum",
    "rachis | indumentum",
    "petiolule | indumentum"
  ),
  C(
    "Leaflets 1--4 pairs, petiolules 2--5 mm long",
    pairs("1--4"),
    "petiolule | size"
  ),
  C(
    "Inflorescences densely ferruginous-tomentose",
    inflorescence_hairs
  ),
  C(
    "Fruits obovoid and rather flattened, shortly stipitate",
    k("fruit_shape", "obovoid", "obovoid"),
    "fruit | shape | rather flattened",
    stipitate
  ),
  C(
    "pericarp densely minutely ferruginous-tomentose",
    k("fruit_surface_hairs", "tomentose", "hairy")
  ),
  habitat(
    "Generally lowland forests. Uncommon in Sabah and Sarawak, represented by only three collections."
  ),
  S(lead),
  C(
    "Leaflet attachment usually subpeltate, lateral veins 10--18 pairs, straight to slightly curved at margin",
    "leaflet | shape | base subpeltate",
    "lateral veins | count",
    "lateral veins | description"
  )
)

odoratus <- key_species(
  "odoratus",
  192,
  C(
    "Climber or scandent shrub",
    k("plant_growth_form", "climber scandent shrub", "climber shrub")
  ),
  C(
    "Branches, leaves, petioles, rachis and petiolules densely tomentose when young, later glabrescent",
    k("stem_hairs", "tomentose", "hairy", em = "young branches"),
    k("leaf_hairs_immature_leaves", "tomentose", "hairy", em = leaflet),
    "petiole | indumentum",
    "rachis | indumentum",
    "petiolule | indumentum"
  ),
  C(
    "Inflorescences to 20 cm long, widely branched and densely tomentose",
    v("inflorescence_length", "to 20 cm"),
    "inflorescence | branching",
    inflorescence_hairs
  ),
  C(
    "Fruits oblique-ellipsoid, glabrous",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    k("fruit_surface_hairs")
  ),
  C(
    "pericarp thin, minutely wrinkled outside, densely pubescent inside",
    k("fruit_surface_texture", "wrinkled", "wrinkled"),
    "pericarp | size | thin",
    "pericarp | indumentum | inside"
  ),
  habitat(
    "Lowland forests and thickets. Widespread in Sabah and Sarawak."
  ),
  S(lead),
  C(
    "Leaflets progressively increasing in size from basal pair upwards",
    "leaflet | size | increasing upwards"
  )
)

villosus <- key_species(
  "villosus",
  192,
  C("Woody climber or scandent shrub", climber_or_shrub),
  C(
    "Branches, leaves and inflorescences densely pubescent",
    k("stem_hairs", "pubescent", "hairy", em = "branches"),
    k("leaf_hairs_adult_leaves", "pubescent", "hairy", em = leaflet),
    inflorescence_hairs
  ),
  C("Leaflets 1--4 pairs", pairs("1--4")),
  C(
    "Inflorescences 10--30 cm long, few-flowered",
    v("inflorescence_length", "10--30 cm"),
    "inflorescence | count | few flowers"
  ),
  C(
    "Fruits ellipsoid, not stipitate",
    k("fruit_shape"),
    "fruit stalk | presence | not stipitate"
  ),
  C(
    "pericarp rather thin, outside densely orange-brown pubescent, inside glabrous",
    k("fruit_surface_hairs", "pubescent", "hairy"),
    "pericarp | size | thin",
    "pericarp | indumentum | inside"
  ),
  habitat(
    "Primary mixed dipterocarp and kerangas forests at low altitudes. Found mainly in the Kuching and Samarahan Divisions in Sarawak but only one record from Sabah."
  ),
  S(lead),
  C("Fruits not compressed", "fruit | shape | not compressed")
)

cullionensis <- key_species(
  "cullionensis",
  192,
  C("Woody climber or scandent shrub", climber_or_shrub),
  C(
    "Branchlets densely ferruginous-tomentose, later glabrous",
    k("stem_hairs", "tomentose", "hairy", em = "young twigs"),
    k("stem_hairs", "glabrous", "glabrous", em = "old twigs")
  ),
  C(
    "Leaflets 2--5 pairs, tomentose",
    pairs("2--5"),
    k("leaf_hairs_adult_leaves", em = leaflet)
  ),
  habitat(
    "Usually occurs in open areas in the lowland mixed dipterocarp forests."
  ),
  S(lead),
  C(
    "Fruits oblique-ellipsoid, shortly stipitate",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    stipitate
  ),
  C("hairs branched, usually stellate", "fruit | indumentum | hair type")
)

semidecandrus <- key_species(
  "semidecandrus",
  192,
  C("Large woody climber or scandent shrub", climber_or_shrub),
  C(
    "Leaflets 1--3 pairs, sometimes 5 pairs",
    pairs("1--3", q = "usually"),
    pairs("5", q = "sometimes")
  ),
  C(
    "Inflorescences terminal, to 35 cm long, broadly branched, many-flowered, minutely tomentose",
    k("inflorescence_type", "terminal", "terminal"),
    v("inflorescence_length", "to 35 cm"),
    "inflorescence | branching",
    "inflorescence | count | many flowers",
    inflorescence_hairs
  ),
  C("Fruits compressed", "fruit | shape | compressed"),
  C(
    "pericarp thin, minutely ferruginous-pubescent, glabrescent outside, inside densely pubescent",
    "fruit | indumentum | glabrescent",
    "pericarp | size | thin"
  ),
  habitat(
    "Primary and secondary mixed dipterocarp forests especially in open areas along forest edges and river banks, also in clearings along beaches and sometimes in swampy habitats, on granite and limestone. Widely distributed in Sabah and Sarawak."
  ),
  S(lead),
  C(
    "Fruits oblique-pyriform, stipitate, stipe to 1.5 cm long",
    k("fruit_shape", "pyriform", "pyriform"),
    stipitate,
    stipe
  ),
  C("hairs simple, not stellate", "fruit | indumentum | hair type")
)

agamae <- taxon(
  "Connarus agamae",
  "species",
  region = region,
  P(195),
  C(
    "Small tree, rarely reaching 20 m high and 20 cm diameter; sometimes shrub, rarely climber",
    k("plant_growth_form", "tree", "tree", q = "usually"),
    k("plant_growth_form", "shrub", "shrub", q = "sometimes"),
    k("plant_growth_form", "climber", "climber", q = "rarely"),
    v("plant_height", "to 20 m", q = "rarely"),
    v("stem_diameter", "to 20 cm", q = "rarely")
  ),
  C(
    "Twigs thinly pubescent, glabrescent",
    "twigs | indumentum | glabrescent"
  ),
  C(
    "Leaves with 1--2 pairs of leaflets, sometimes unifoliolate especially below the inflorescence",
    k(
      "leaf_compoundness",
      "pairs of leaflets unifoliolate",
      "compound"
    ),
    pairs(
      "1--2",
      q = "usually",
      note = "Range dash restored (raw/source_fixes.csv)."
    ),
    "leaf | division | sometimes unifoliolate"
  ),
  C(
    "leaflets oblong, slightly oblique, 11--20 x 4--10 cm",
    k("leaf_shape", "oblong", "oblong", em = leaflet),
    lw("leaflet", "11--20 x 4--10 cm"),
    "leaflet | shape | slightly oblique"
  ),
  C(
    "terminal ones ovate, thinly papery",
    k("leaf_shape", "ovate", "ovate", em = "terminal leaflet"),
    k("leaf_constitution", em = leaflet)
  ),
  C("glabrous above, drying reddish brown", "leaflet | indumentum", dried),
  C(
    "densely ferruginous-pilose beneath especially on midrib",
    k("leaf_hairs_adult_leaves", "pilose", "hairy", em = leaflet)
  ),
  C(
    "base rounded to acute, apex blunt",
    k("leaf_base_shape", "rounded to acute", em = leaflet),
    k("leaf_apex_shape", "blunt", "obtuse", em = leaflet)
  ),
  veins(
    "lateral veins 8--15 pairs, straight, strongly looped and closed toward the margin but not joining"
  ),
  C(
    "intercostal veins reticulate, inconspicuous above",
    "intercostal veins | description"
  ),
  C(
    "Inflorescences densely ferruginous-pubescent",
    inflorescence_hairs
  ),
  C(
    "Flowers: sepals ovate, brown-pilose on both sides",
    "sepals | shape",
    "sepals | indumentum"
  ),
  C(
    "petals linear, punctate on both sides",
    petal_shape("linear"),
    "petals | glands"
  ),
  C(
    "stamens all fertile, connate at base",
    filament_fusion("connate", "connate"),
    "stamens | description | all fertile"
  ),
  C(
    "Fruits obovate, 5 x 2--3.5 cm, beak acute at 4/5 of the height",
    k("fruit_shape", "obovate", "obovoid"),
    lw("fruit", "5 x 2--3.5 cm"),
    "fruit | shape | beak"
  ),
  C(
    "pericarp glabrous, shiny and slightly wrinkled, woody",
    k("fruit_surface_hairs"),
    k("fruit_surface_reflectivity"),
    k("fruit_surface_texture", "wrinkled", "wrinkled"),
    k("fruit_constitution", "woody", "woody")
  ),
  C(
    "densely fulvous-tomentose inside; stipe 1--1.5 cm long",
    "pericarp | indumentum | inside",
    stipe
  )
)

ellipanthus <- taxon(
  "Ellipanthus",
  "genus",
  P(195),
  C(
    "Shrubs or small trees reaching 25 m tall and 25 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 25 m"),
    v("stem_diameter", "to 25 cm")
  ),
  C(
    "Twigs tomentose, at least when young",
    k("stem_hairs", "tomentose", "hairy", em = "young twigs")
  ),
  C(
    "Leaves alternate, unifoliolate, with a prominent joint at the base",
    k("leaf_phyllotaxis"),
    k("leaf_compoundness", "unifoliolate", "compound"),
    "petiole | description | joint"
  ),
  C(
    "Inflorescences axillary, paniculate or clustered",
    k("inflorescence_type", "axillary paniculate", "axillary panicle"),
    "inflorescence | arrangement | or clustered"
  ),
  C("bracts caducous, lanceolate, small", "bracts | description"),
  C(
    "Flowers 4--5-merous, protandrous, unisexual (and then plants dioecious) or bisexual",
    n("flower_perianth_merism", "4--5"),
    k("flower_dichogamy", "protandrous", "protandrous"),
    k(
      "flower_structural_sex_type",
      "unisexual bisexual",
      "unisexual bisexual"
    ),
    "plant | sex | dioecious where flowers are unisexual"
  ),
  C(
    "sepals densely hairy outside, valvate in bud",
    "sepals | indumentum",
    "sepals | arrangement | aestivation"
  ),
  C(
    "petals free, imbricate in bud",
    petal_fusion("free", "free"),
    "petals | arrangement | aestivation"
  ),
  C(
    "stamens twice as many as petals, connate at base",
    filament_fusion("connate", "connate"),
    "stamens | count | twice the petals"
  ),
  C(
    "episepalous ones well-developed, epipetalous ones rudimentary",
    "stamens | description"
  ),
  C(
    "ovary 1-carpellate, flattened ovoid, style slender, stigmas disk-shaped to bilobed",
    n("flower_structural_carpels_count", "1"),
    "ovary | shape",
    "style | shape",
    "stigma | shape"
  ),
  C(
    "Fruits densely tomentose, apex shortly pointed, base stipitate",
    k("fruit_surface_hairs"),
    "fruit | shape | apex",
    stipitate
  ),
  C(
    "pericarp woody; persistent calyx not accrescent",
    k("fruit_constitution", "woody", "woody"),
    "calyx | persistence"
  ),
  C(
    "Seed one, ellipsoid, shiny black, covered by a yellowish orange arillode at base",
    n("seeds_per_fruit", "1"),
    k("seed_shape", "ellipsoid", "ellipsoid"),
    black_seed,
    aril("arillode"),
    "arillode | colour"
  )
)

beccarii <- taxon(
  "Ellipanthus beccarii",
  "species",
  region = region,
  P(196),
  C(
    "Small dioecious tree or shrub, rarely reaching 10 m tall, 15 cm diameter",
    k("plant_growth_form"),
    k("sex_type"),
    v("plant_height", "to 10 m", q = "rarely"),
    v("stem_diameter", "to 15 cm", q = "rarely")
  ),
  C(
    "Leaves elliptic to ovate, sometimes lanceolate",
    k("leaf_shape", "elliptic to ovate", em = leaflet, q = "usually"),
    k("leaf_shape", "lanceolate", em = leaflet, q = "sometimes")
  ),
  C("glabrous above", "leaflet | indumentum"),
  C(
    "densely ferruginous-tomentose beneath, 7--15 x 3--5 cm",
    k("leaf_hairs_adult_leaves", "tomentose", "hairy", em = leaflet),
    lw("leaflet", "7--15 x 3--5 cm")
  ),
  C(
    "base rounded, peltate or not, apex acuminate",
    k("leaf_base_shape", "rounded", "rounded", em = leaflet),
    k("leaf_apex_shape", "acuminate", "acuminate", em = leaflet),
    "leaflet | shape | base peltate or not"
  ),
  veins("lateral veins 8--10 pairs, curved, looped and joined"),
  C(
    "petiole jointed at leaf-base, c. 1 cm long",
    v("petiole_length", "c. 1 cm"),
    "petiole | description | joint"
  ),
  C(
    "Flowers unisexual, 4-merous",
    k("flower_structural_sex_type"),
    n("flower_perianth_merism", "4")
  ),
  C("Fruits shortly stipitate, stipe to 1 cm long", stipe),
  C(
    "Seed with a small cupular arilloid",
    aril("arilloid"),
    "arillode | shape"
  )
)

luzoniensis_name <- "Ellipanthus tomentosus subsp. tomentosus var. luzoniensis"
luzoniensis <- taxon(
  luzoniensis_name,
  "variety",
  region = region,
  P(197),
  C(
    "Shrub or tree to 20 m tall, 25 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 20 m"),
    v("stem_diameter", "to 25 cm")
  ),
  C("Bark smooth, greyish brown", k("bark_texture"), k("bark_colour")),
  C("inner bark reddish brown", "inner bark | colour"),
  C("Sapwood pale yellow", "sapwood | colour"),
  C(
    "Leaflets elliptic to lanceolate, 7--20 x 4--9 cm, chartaceous",
    k("leaf_shape", "elliptic to lanceolate", em = leaflet),
    restored(
      lw("leaflet", "7--20 x 4--9 cm"),
      "Range dashes restored (raw/source_fixes.csv)."
    ),
    k("leaf_constitution", em = leaflet)
  ),
  C(
    "glabrous or thinly fulvous-tomentose below",
    k(
      "leaf_hairs_adult_leaves",
      "glabrous tomentose",
      "glabrous hairy",
      em = "leaflet lower surface"
    )
  ),
  C(
    "base cuneate, sometimes rounded or subcordate, apex acuminate",
    k("leaf_base_shape", "cuneate", em = leaflet, q = "usually"),
    k(
      "leaf_base_shape",
      "rounded or subcordate",
      em = leaflet,
      q = "sometimes"
    ),
    k("leaf_apex_shape", "acuminate", "acuminate", em = leaflet)
  ),
  C("midrib tomentose above", "leaflet midrib | indumentum"),
  veins("lateral veins 5--7 pairs, looping near margin"),
  C(
    "intercostal veins conspicuous below, very faint above",
    "intercostal veins | description"
  ),
  C(
    "petiole jointed at base, 0.5--3 cm long",
    restored(v("petiole_length", "0.5--3 cm")),
    "petiole | description | joint"
  ),
  C(
    "Flowers white, bisexual, 5-merous",
    k("flower_colour"),
    k("flower_structural_sex_type"),
    n("flower_perianth_merism", "5")
  ),
  C(
    "Fruits stipitate, stipe c. 3.5 cm long, apex pointed",
    stipe,
    "fruit | shape | apex"
  ),
  C(
    "Seeds c. 5 mm long, covered with faintly lobed arilloid",
    v("seed_length", "c. 5 mm"),
    aril("arilloid"),
    "arillode | shape"
  )
)

own <- bind_rows(
  family,
  agelaea,
  roureopsis,
  cnestis,
  rourea,
  connarus,
  impressinervis,
  grandis,
  lucens,
  monocarpus,
  winkleri,
  euphlebius,
  odoratus,
  villosus,
  cullionensis,
  semidecandrus,
  agamae,
  ellipanthus,
  beccarii,
  luzoniensis
)
# Not scored: two unnamed species of the key to Connarus species, and two
# varieties that stand only in a key under their species (maintainer's rule,
# 2026-12-07). Their text is in raw/section_text.csv.
not_scored <- tribble(
  ~block                               , ~rank     ,
  "Connarus sp. A"                     , "species" ,
  "Connarus sp. B"                     , "species" ,
  "Ellipanthus beccarii var. beccarii" , "variety" ,
  "Ellipanthus beccarii var. peltatus" , "variety"
)
annotated_only <- c("Agelaea", "Roureopsis", "Cnestis", "Rourea")
in_key <- unique(own$block[
  own$source_section == "Key to Connarus species (annotation)"
])
flags <- bind_rows(distinct(own, block, rank), not_scored) |>
  mutate(
    status = case_when(
      block %in% annotated_only ~ "key annotation",
      block %in% in_key ~ "described in key",
      str_detect(block, " sp\\. ") ~ "unnamed species",
      block %in% not_scored$block ~ "infraspecific annotation",
      TRUE ~ "accepted"
    ),
    flag = case_when(
      status == "key annotation" ~
        "Annotated only in the key to genera (pp. 188-189), no detailed treatment; only the habit is scored, at genus rank.",
      status == "described in key" ~
        "Described only in the key to Connarus species (pp. 190-192); the text after the name is scored in full, the key leads are not.",
      status == "unnamed species" ~
        "Unnamed species in the key to Connarus species (p. 190), known from one collection; text kept unmapped, no trait scored.",
      status == "infraspecific annotation" ~
        "Annotated only in the key to varieties (p. 196); the full description is that of the species. Annotation kept unmapped, no trait scored.",
      block == luzoniensis_name ~
        "The only infraspecific taxon of E. tomentosus in the region; the description (p. 197) is scored at its rank."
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
