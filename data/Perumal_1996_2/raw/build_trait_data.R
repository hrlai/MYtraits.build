# Perumal_1996_2: Malvaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 233-243.
#
# Input:   the clauses typed below from the text layer of Malvaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Perumal_1996_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Perumal_1996_2"
page_offset <- 226L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
upper <- "upper surface"
lower <- "lower surface"
lobe <- "calyx lobe"
epicalyx <- "epicalyx | description"
calyx_shape <- "calyx | shape"
calyx_size <- "calyx | size"
calyx_hairs <- "calyx | indumentum"
column <- "staminal tube | description"
ovary_shape <- "ovary | shape"
ovary_hairs <- "ovary | indumentum"
style_hairs <- "style | indumentum"
stigma_shape <- "stigma | shape"
stigma_size <- "stigma | size"
twig_scars <- "twigs | surface | stipule scars"
stipule_shape <- "stipule | shape"
stipule_hairs <- "stipule | indumentum"
petiole_hairs <- "petiole | indumentum"
petal_hairs <- "petal | indumentum"
base_veins <- "leaf veins | venation | palmate at the base"
seeds_locule <- "seed | count | seeds per ovary chamber"
annotation <- "section | text | key annotation; only the habit is scored"
locules <- "Ovary locules scored as carpels (one locule per carpel)."
main_veins <- "Number of palmate main veins at the leaf base."
across <- paste(
  "Diameter of an almost round blade ('across'), scored as leaf width."
)
lowest_scale <- "scales are not hairs"
hanging <- "Calyx lobe size scored as sepal size; the whole calyx is unmapped."
not_native <- "Not native: 'sometimes planted, also a weed' (p. 237)."

nectaries <- function(term, present = TRUE, q = NULL, em = NA) {
  k(
    "extrafloral_nectaries",
    term,
    paste0("extrafloral_nectaries_", if (present) "present" else "absent"),
    em = em,
    q = q
  )
}
carpels <- function(x, q = NULL) {
  n("flower_structural_carpels_count", x, q = q, note = locules)
}
veined <- function(x) n("leaf_primary_vein_count", x, note = main_veins)
colours <- function(term, clean) k("flower_colour", term, clean)
# only the main colour is scored (maintainer, 2027-01-01)
centre <- "corolla | colour | centre or base"
prickles <- function(em) {
  k("plant_physical_defence_structures", "prickles", "prickle", em = em)
}
hairy <- function(trait, term, em = NA) k(trait, term, "hairy", em = em)

family <- taxon(
  "Malvaceae",
  "family",
  P(233),
  C(
    "Annual or perennial herbs, shrubs or trees",
    k("life_history", "annual perennial", "annual perennial", em = "herbs"),
    k("plant_growth_form", "herbs shrubs trees", "herb shrub tree")
  ),
  C(
    "Bark usually very fibrous, with slime canals",
    "bark | texture | fibrous, with slime canals"
  ),
  C(
    "Indumentum nearly always of stellate hairs or scales and simple hairs, sometimes of simple or stalked glandular hairs",
    "plant | indumentum"
  ),
  C(
    "Leaves spirally arranged, simple, entire to deeply lobed, mostly palmately veined",
    k("leaf_arrangement", "spirally", "spiral"),
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_lobation", "entire deeply_lobed", "unlobed lobed_deep"),
    "leaf | venation"
  ),
  C(
    "nectaries commonly found on the veins below",
    nectaries("nectaries", q = "commonly", em = "leaf veins")
  ),
  C(
    "stipules present",
    k("leaf_stipule_presence", "stipules", "stipule_present")
  ),
  C(
    "Flowers radially symmetrical, bisexual, 5-merous, solitary and axillary, or in terminal and/or axillary racemes or panicles, often in condensed clusters or solitary by reduction of the inflorescence",
    k(
      "flower_perianth_symmetry",
      "radially_symmetrical",
      "actinomorphic_general"
    ),
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    n("flower_perianth_merism", "5"),
    k(
      "inflorescence_type",
      "solitary axillary terminal racemes panicles",
      "solitary axillary terminal raceme panicle"
    ),
    "flower | arrangement | condensed clusters"
  ),
  C(
    "epicalyx usually present, usually persistent, with 3 to many free or connate leafy segments",
    epicalyx
  ),
  C(
    "calyx connate at base, lobes valvate, persistent",
    k("flower_sepal_fusion", "connate", "connate"),
    "calyx lobes | arrangement",
    "calyx | persistence"
  ),
  C(
    "disc none, but nectariferous tissue present at the base of calyx",
    "disc | presence"
  ),
  C(
    "corolla contortate (especially in bud), adnate at base to the staminal tube and falling off with it",
    petal_fusion("adnate", "adnate"),
    "corolla | description"
  ),
  C(
    "stamens many, connate into a long tube, developing centrifugally",
    filament_fusion("connate", "connate"),
    "stamen | count"
  ),
  C(
    "anthers dorsifixed, 1-locular",
    k("flower_anther_attachment", "dorsifixed", "dorsifixed"),
    "anther | division | 1 chamber"
  ),
  C(
    "pollen grains spiny, very large (visible to unaided eye)",
    "pollen | description"
  ),
  C(
    "ovary superior, (3--)5--many-locular, ovules 1--many per locule, placentation axile",
    k("flower_ovary_position", "superior", "superior"),
    carpels("(3--)5--many"),
    n("flower_ovules_per_functional_carpel_count", "1--many"),
    k("flower_gynoecium_placentation", "axile", "axile")
  ),
  C(
    "styles as many as or twice the number of ovary locules, mostly united to various degrees, stigmas as many as styles, on distinct style-arms or almost united",
    "style | count",
    "style | fusion",
    "stigma | count"
  ),
  C(
    "Fruit a schizocarp or a capsule, breaking into separate parts, loculicidally dehiscent, or indehiscent",
    k("fruit_type", "schizocarp capsule", "schizocarp capsule"),
    k("fruit_dehiscence", "dehiscent indehiscent", "dehiscent indehiscent")
  ),
  C(
    "Seeds usually hairy",
    k("seed_surface_hairs", "hairy", "hairs", q = "usually")
  ),
  C(
    "endosperm usually oily; embryo mostly curved; cotyledons usually folded",
    "seed | description | embryo and endosperm"
  )
)

annotated <- function(name, page, ...) {
  taxon(name, "genus", P(page), S("Key to genera (annotation)"), ...)
}
urena <- annotated(
  "Urena",
  234,
  C("A monotypic genus (U. lobata) with pantropical distribution", annotation),
  C(
    "Annual or perennial low shrubs",
    k("plant_growth_form", "shrubs", "shrub"),
    k("life_history", "annual perennial", "annual perennial")
  ),
  C(
    "Leaves palmately lobed and veined, often twice divided or undivided, with extrafloral nectaries on the veins beneath. Flowers axillary, solitary or in clusters; calyx bell-shaped or tubular; staminal tube bearing anthers on the upper half; ovary 5-locular, each locule with one ovule. Fruit breaking-up into 5 dehiscent or indehiscent, 1-seeded mericarps at maturity.",
    annotation
  ),
  C(
    "In Sabah and Sarawak, common on roadsides, waste ground, fallow fields, plantations, and secondary vegetation, from sea level to c. 2000 m.",
    annotation
  )
)
abelmoschus <- annotated(
  "Abelmoschus",
  234,
  C("Six species in S and SE Asia and Australia", annotation),
  C(
    "Herbs or low shrubs",
    k("plant_growth_form", "herbs shrubs", "herb shrub")
  ),
  C(
    "Leaves palmately lobed and veined. Flowers in axillary or terminal racemes; calyx at anthesis spathaceous and falling together with the corolla; staminal tube bearing anthers almost throughout; ovary 5(6--9)-locular, each locule with many ovules. Fruit a loculicidal capsule.",
    annotation
  ),
  C(
    "Two species in Sabah and Sarawak, viz. A. moschatus and A. esculentus. A. moschatus is common in open places, especially on waste ground, roadsides, and secondary vegetation, to 1000 m. A. esculentus is cultivated as a vegetable.",
    annotation
  )
)
gossypium <- annotated(
  "Gossypium",
  235,
  C("About 20--70 species; pantropical", annotation),
  C("Straggling shrubs", k("plant_growth_form", "shrubs", "shrub")),
  C(
    "Leaves mostly palmately lobed or divided. Flowers solitary or in 2--4-flowered racemes, terminal or axillary; calyx cup-shaped; staminal tube bearing anthers throughout; ovary 3--5-locular, each locule with many ovules. Capsule loculicidally dehiscent into 3--5 valves.",
    annotation
  ),
  C(
    "In Sabah and Sarawak, one species, G. barbadense L. var. acuminatum (Roxb.) Mast. is occasionally cultivated in gardens.",
    annotation
  )
)
sida <- annotated(
  "Sida",
  235,
  C(
    "About 150 species, distributed in the tropics and subtropics of the world",
    annotation
  ),
  C(
    "Annual or perennial herbs or low shrubs",
    k("life_history", "annual perennial", "annual perennial", em = "herbs"),
    k("plant_growth_form", "herbs shrubs", "herb shrub")
  ),
  C(
    "Leaves simple, rarely divided or lobed, pinnately or palmately veined, without extrafloral nectaries. Flowers axillary, solitary or clustered; epicalyx lacking or present; calyx bell-shaped; corolla rotate; staminal columm usually shorter than the petals; carpels 5--14, each with one ovule. Fruits globose or flat-rounded; mericarps often more or less 3-angular, indehiscent or dehiscent at apex only, in falling leaving a blunt slender columella. Seeds closely enveloped by the wall of the mericarps.",
    annotation
  ),
  C(
    "Two species in Sabah and Sarawak; S. rhombifolia L. with subsp. rhombifolia and subsp. retusa (L.) Borss., and S. acuta Burm. f. subsp. acuta. Common in open places, especially in the lowlands.",
    annotation
  )
)
abutilon <- annotated(
  "Abutilon",
  235,
  C("About 150 species; in the tropics and subtropics", annotation),
  C(
    "Annual or perennial herbs or low shrubs",
    k("life_history", "annual perennial", "annual perennial", em = "herbs"),
    k("plant_growth_form", "herbs shrubs", "herb shrub")
  ),
  C(
    "Leaves divided or undivided, mostly cordate at base, palmately veined, without extrafloral nectaries. Flowers axillary, solitary or in paniculate clusters; epicalyx absent; calyx usually bell-shaped; corolla rotate, bell-shaped or rarely tubular; staminal column usually much shorter than the petals; carpels 5--40, each with 2--9 ovules. Fruits globose or cylindrical, rarely discoid; mericarps 5--40, follicular, dehiscent, in falling leaving a blunt, slender columella. Seeds 2--9 per mericarp, reniform.",
    annotation
  ),
  C(
    "One species in Sabah and Sarawak, A. indicum (subsp. indicum). Common on waste ground.",
    annotation
  )
)

hibiscus <- taxon(
  "Hibiscus",
  "genus",
  P(236),
  C(
    "Herbs, shrubs or trees",
    k("plant_growth_form", "herbs shrubs trees", "herb shrub tree")
  ),
  C("Indumentum of stellate hairs and/or scales", "plant | indumentum"),
  C(
    "Leaves simple, lobed or entire, spirally arranged, often with extrafloral nectaries",
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_lobation", "lobed entire", "lobed unlobed"),
    k("leaf_arrangement", "spirally", "spiral"),
    nectaries("extrafloral_nectaries", q = "often")
  ),
  C(
    "Flowers axillary, solitary, often in racemes or panicles",
    k("inflorescence_type", "axillary solitary", "axillary solitary"),
    k(
      "inflorescence_type",
      "racemes panicles",
      "raceme panicle",
      q = "often"
    )
  ),
  C(
    "pedicels mostly articulate, at apex rarely thickened into an obconical or discoid hypanthium",
    "pedicel | description"
  ),
  C(
    "epicalyx usually persistent in fruit, 3--many-lobed, lobes free or shortly connate at base",
    epicalyx
  ),
  C(
    "calyx bell-shaped, distinctly 5-lobed, rarely splitting on one side, mostly with distinct venation, sometimes with nectaries, persistent",
    calyx_shape,
    "calyx | venation",
    "calyx | glands | nectaries",
    "calyx | persistence"
  ),
  C(
    "corolla mostly large and showy, of various colours, often yellow with a dark purple centre",
    k(
      "flower_colour",
      "yellow",
      "yellow_orange",
      q = "often"
    ),
    centre,
    "corolla | size"
  ),
  C(
    "stamens connate into a tube",
    filament_fusion("connate", "connate")
  ),
  C(
    "that adnates to the base of corolla, mostly as long as or shorter than the petals, rarely longer",
    filament_fusion("adnates", "adnate"),
    column
  ),
  C(
    "bearing anthers throughout or only in the upper half",
    column
  ),
  C(
    "ovary mostly 5-locular, rarely 10-locular as a result of 5 false dissepiments",
    carpels("5", q = "mostly"),
    "ovary | description | false partitions"
  ),
  C(
    "style 1, distally 5-branched, stigma discoid, capitate or obscure",
    "style | branching",
    stigma_shape
  ),
  C(
    "ovules 3 to many per locule",
    n("flower_ovules_per_functional_carpel_count", "3 to many")
  ),
  C(
    "Fruit a capsule, splitting loculicidally into 5--10 valves",
    k("fruit_type", "capsule", "capsule"),
    k("fruit_dehiscence", "splitting", "dehiscent"),
    "fruit | count | valves"
  ),
  C(
    "Seeds 3 to many per locule, globose or reniform",
    k("seed_shape", "globose reniform", "globoid reniform"),
    seeds_locule
  ),
  C(
    "testa glabrous or hairy",
    k("seed_surface_hairs", "glabrous hairy", "glabrous hairs")
  ),
  S("Ecology"),
  C(
    "Flowers are known to be pollinated by birds",
    k("pollination_vector_known", "birds", "bird")
  )
)

key_lead <- S("Key to Hibiscus species (lead)")
key_annotation <- S("Key to Hibiscus species (annotation)")
surattensis <- taxon(
  "Hibiscus surattensis",
  "species",
  region = region,
  P(236),
  key_lead,
  C("Epicalyx segments long-spathulate, their apices broadened", epicalyx),
  key_annotation,
  C(
    "Herb or low scrambling shrub, to 2 m tall, often rooting at the nodes",
    k(
      "plant_growth_form",
      "herb scrambling_shrub",
      "herb shrub climber"
    ),
    v("plant_height", "to 2 m"),
    "stem | description | rooting at the nodes"
  ),
  C(
    "stems slender, with long internodes, densely covered with recurved prickles, often tinged red",
    prickles("stem"),
    "stem | description"
  ),
  C(
    "Leaves palmately 3--5-lobed, base 5--7-veined, shallowly cordate or obtuse, lobes coarsely toothed",
    k("leaf_lobation", "lobed", "lobed"),
    k("leaf_lamina_division", "palmately_lobed", "palmately_lobed"),
    veined("5--7"),
    k("leaf_base_shape", "cordate obtuse", "cordate obtuse"),
    k("leaf_margin", "toothed", "toothed", em = "leaf lobe")
  ),
  C(
    "extrafloral nectaries absent",
    nectaries("extrafloral_nectaries_absent", FALSE)
  ),
  C("veins prickly beneath", prickles("leaf veins")),
  C("stipules broad and leafy, at base auricled", stipule_shape),
  C(
    "Flowers axillary, solitary",
    k("inflorescence_type", "axillary solitary", "axillary solitary")
  ),
  C("epicalyx segments 9--12, spreading", epicalyx),
  C("calyx bell-shaped, accrescent", calyx_shape, "calyx | persistence"),
  C(
    "corolla yellow and mostly with a dark purple centre",
    colours("yellow", "yellow_orange"),
    centre
  ),
  C(
    "staminal column much shorter than the petals, bearing anthers throughout",
    column
  ),
  C("ovary conical, densely hairy", ovary_shape, ovary_hairs),
  C("stigmas discoid, hairy", stigma_shape, "stigma | indumentum"),
  C(
    "Capsule ovoid to globose, outside densely covered with stiff, simple hairs",
    k("fruit_type", "capsule", "capsule"),
    k("fruit_shape", "ovoid globose", "ovoid globoid"),
    hairy("fruit_surface_hairs", "hairs")
  ),
  C(
    "Seeds many, reniform",
    k("seed_shape", "reniform", "reniform"),
    "seed | count"
  ),
  C(
    "Throughout the tropics of the Old World. In Sabah and Sarawak, common in young secondary forest, occasionally on waste ground near houses or villages, from the lowlands to 1200 m.",
    "section | text | distribution and ecology"
  )
)

radiatus <- taxon(
  "Hibiscus radiatus",
  "species",
  P(237),
  key_lead,
  C("Epicalyx segments linear, their apices not broadened", epicalyx),
  key_annotation,
  C(
    "Herb or low scrambling shrub, to 1 m high",
    k(
      "plant_growth_form",
      "herb scrambling_shrub",
      "herb shrub climber"
    ),
    v("plant_height", "to 1 m")
  ),
  C(
    "Stems slender, typically with recurved prickles",
    k(
      "plant_physical_defence_structures",
      "prickles",
      "prickle",
      em = "stem",
      q = "typically"
    ),
    "stem | description"
  ),
  C(
    "Leaves palmately 3--5-lobed, base 5--7-veined, shallowly heart-shaped or truncate, lobes coarsely toothed",
    k("leaf_lobation", "lobed", "lobed"),
    k("leaf_lamina_division", "palmately_lobed", "palmately_lobed"),
    veined("5--7"),
    k("leaf_base_shape", "heart-shaped truncate", "cordate truncate"),
    k("leaf_margin", "toothed", "toothed", em = "leaf lobe")
  ),
  C(
    "extrafloral nectaries absent",
    nectaries("extrafloral_nectaries_absent", FALSE)
  ),
  C("veins prickly beneath", prickles("leaf veins")),
  C("stipules linear", stipule_shape),
  C(
    "Flowers axillary, solitary",
    k("inflorescence_type", "axillary solitary", "axillary solitary")
  ),
  C("epicalyx segments 10, spreading", epicalyx),
  C("calyx bell-shaped, accrescent", calyx_shape, "calyx | persistence"),
  C(
    "corolla yellow with a dark purple centre",
    colours("yellow", "yellow_orange"),
    centre
  ),
  C(
    "staminal column much shorter than petals, bearing anthers throughout",
    column
  ),
  C("ovary globose, densely hairy", ovary_shape, ovary_hairs),
  C("stigmas capitate", stigma_shape),
  C(
    "Capsules ovoid to globose, outside with dense long appressed bristles",
    k("fruit_type", "capsules", "capsule"),
    k("fruit_shape", "ovoid globose", "ovoid globoid"),
    hairy("fruit_surface_hairs", "bristles")
  ),
  C("Seeds c. 4 per locule, trigonous", seeds_locule, "seed | shape"),
  C(
    "S and SE Asia; in Malesia sometimes planted, also a weed. In Sabah, recorded in the Kinabatangan and Tongod areas.",
    "section | text | distribution and ecology"
  )
) |>
  mutate(notes = if_else(is.na(trait), notes, not_native))

borneensis <- taxon(
  "Hibiscus borneensis",
  "species",
  region = region,
  P(237),
  C(
    "Tree to 30 m tall, c. 80 cm diameter, with small buttresses",
    k("plant_growth_form", "tree", "tree"),
    v("plant_height", "to 30 m"),
    v("stem_diameter", "c. 80 cm"),
    k("stem_base_form", "buttresses", "buttressed")
  ),
  C(
    "crown narrow, appearing cylindric, low-branched",
    k("plant_canopy_form", "cylindric", "columnar"),
    "plant | branching"
  ),
  C(
    "Bark smooth to minutely fissured, tough and fibrous",
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    "bark | texture | tough and fibrous"
  ),
  C(
    "Twig somewhat angular, covered with lenticels and minute stellate hairs",
    k("stem_shape", "angular", "angular"),
    hairy("stem_hairs", "stellate_hairs"),
    "twigs | surface | lenticels"
  ),
  C(
    "Stipules large, 8--10 x 10 mm, orbicular to reniform, auricled, stellate-hairy",
    lw("leaf_stipule", "8--10 x 10 mm"),
    stipule_shape,
    stipule_hairs
  ),
  C(
    "Leaves coriaceous, not glaucous beneath",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_glaucousness", "not_glaucous", "not_glaucous", em = lower)
  ),
  C(
    "on both surfaces with scattered minute stellate hairs, early glabrescent",
    "leaf | indumentum | glabrescent"
  ),
  C(
    "ovate to orbicular, 10--22 x 8--16 cm",
    k("leaf_shape", "ovate orbicular", "ovate orbicular"),
    lw("leaf", "10--22 x 8--16 cm")
  ),
  C(
    "base cordate or truncate, rarely acute",
    k("leaf_base_shape", "cordate truncate", "cordate truncate", q = "usually"),
    k("leaf_base_shape", "acute", "acute", q = "rarely")
  ),
  C(
    "margins coarsely, often doubly crenate",
    k("leaf_margin", "crenate", "toothed_crenate")
  ),
  C(
    "apex acute to acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "at base 5--7-veined, with the veins and intercostal veins forming a cobweb-like pattern",
    veined("5--7"),
    "intercostal veins | description"
  ),
  C(
    "without extrafloral nectaries",
    nectaries("without_extrafloral_nectaries", FALSE)
  ),
  C("petioles 5--13 cm long", v("petiole_length", "5--13 cm")),
  C(
    "Flowers in axillary, few-flowered racemes or panicles, the lower ones occasionally solitary",
    k(
      "inflorescence_type",
      "axillary racemes panicles",
      "axillary raceme panicle"
    ),
    k("inflorescence_type", "solitary", "solitary", q = "occasionally")
  ),
  C(
    "primary peduncles 10--28 cm long, secondary peduncles 4--13 cm long",
    v(
      "inflorescence_peduncle_length",
      "10--28 cm",
      em = "primary peduncle"
    ),
    v(
      "inflorescence_peduncle_length",
      "4--13 cm",
      em = "secondary peduncle"
    )
  ),
  C("pedicels 2--5 cm long", v("pedicel_length", "2--5 cm")),
  C("epicalyx 7--9-lobed, segments coriaceous", epicalyx),
  C(
    "calyx widely bell-shaped, 1.5--2 cm high, c. 1.5 cm wide, coriaceous",
    calyx_shape,
    calyx_size,
    "calyx | texture"
  ),
  C(
    "segments usually recurved, triangular, 6--7 mm wide and long",
    v("flower_sepal_length", "6--7 mm", em = lobe, note = hanging),
    v("flower_sepal_width", "6--7 mm", em = lobe, note = hanging),
    "calyx lobes | shape"
  ),
  C(
    "stellate-tomentose outside, at base with a ring of fairly stiff stellate hairs inside",
    calyx_hairs
  ),
  C(
    "corolla white or pinkish, base pale yellow, shiny",
    colours("white pinkish", "white_cream pink"),
    centre,
    "corolla | surface | shiny"
  ),
  C(
    "petals obovate, 4--6.5 x 2--2.5 cm, apex rounded",
    petal_shape("obovate"),
    lw("flower_petal", "4--6.5 x 2--2.5 cm"),
    "petal apex | shape"
  ),
  C(
    "somewhat rough by coarse minute stellate hairs and short glandular hairs outside, at base with minute stellate hairs inside",
    petal_hairs
  ),
  P(238),
  C(
    "staminal tube as long as petals, 3.5--5.5 cm long, at base downy by slender stellate hairs, for the rest glabrous, bearing anthers almost throughout",
    column,
    "staminal tube | size",
    "staminal tube | indumentum"
  ),
  C("filaments 1--2 mm long", v("flower_filament_length", "1--2 mm")),
  C("anthers 1--1.5 mm long", v("flower_anther_length", "1--1.5 mm")),
  C(
    "ovary conical, c. 7 x 4 mm, hirsute",
    lw("flower_ovary", "c. 7 x 4 mm"),
    ovary_shape,
    ovary_hairs
  ),
  C("5-locular, without false dissepiments", carpels("5")),
  C(
    "styles 4--5 mm long, soft-hairy",
    v("flower_style_length", "4--5 mm"),
    style_hairs
  ),
  C("stigmas capitate, 1.5--2 mm wide", stigma_shape, stigma_size),
  C(
    "Fruits c. 20 x 17 mm, globose to obovoid, covered with fairly long, simple hairs and minute stellate hairs",
    lw("fruit", "c. 20 x 17 mm"),
    k("fruit_shape", "globose obovoid", "globoid obovoid"),
    hairy("fruit_surface_hairs", "hairs")
  ),
  C(
    "Seeds c. 7 per locule, reniform, covered with long red-brown or yellowish woolly hairs",
    k("seed_shape", "reniform", "reniform"),
    k("seed_surface_hairs", "woolly_hairs", "hairs"),
    seeds_locule,
    "seed | colour | colour of the hairs"
  )
)

macrophyllus <- taxon(
  "Hibiscus macrophyllus",
  "species",
  region = region,
  P(238),
  C(
    "Tree to 15--25 m tall, c. 20 cm diameter",
    k("plant_growth_form", "tree", "tree"),
    v("plant_height", "15--25 m", note = "Printed 'to 15--25 m'."),
    v("stem_diameter", "c. 20 cm")
  ),
  C(
    "Bark finely fissured, corky, grey",
    k("bark_texture", "fissured corky", "furrowed corky"),
    k("bark_colour", "grey", "grey")
  ),
  C(
    "Twigs with annular stipular scars, densely covered with minute, brown stellate hairs and coarse, shiny, brown stellate hairs with long arms 8--10 mm long",
    hairy("stem_hairs", "stellate_hairs"),
    twig_scars
  ),
  C(
    "Stipules 8--15 x 2--4 cm, initially cohering along the margins and enclosing the terminal buds, subsequently spreading and falling off, oblong, densely stellate-tomentose outside, sericeous inside",
    lw("leaf_stipule", "8--15 x 2--4 cm"),
    "stipule | persistence",
    stipule_shape,
    stipule_hairs
  ),
  C(
    "Leaves chartaceous, densely stellate hairy on both surfaces",
    k("leaf_constitution", "chartaceous", "chartaceous"),
    hairy("leaf_hairs_adult_leaves", "stellate_hairy", em = "both surfaces")
  ),
  C(
    "lower surface on the midrib and 2--6 basal veins with nectaries",
    nectaries("nectaries", em = "leaf veins")
  ),
  C(
    "more or less orbicular (5--)25--50 cm across",
    k("leaf_shape", "orbicular", "orbicular"),
    v("leaf_width", "(5--)25--50 cm", note = across)
  ),
  C(
    "based 7--9-veined, cordate",
    veined("7--9"),
    k("leaf_base_shape", "cordate", "cordate")
  ),
  C(
    "margin entire or crenulate",
    k("leaf_margin", "entire crenulate", "entire toothed_crenate")
  ),
  C("apex cuspidate", "leaf apex | shape | cuspidate"),
  C(
    "inner 2--6 veins with extra floral nectaries",
    "leaf veins | glands | number of veins with nectaries"
  ),
  C(
    "petioles stout, 4--40 cm long, densely covered with coarse, shiny stellate hairs with long arms to 8--10 mm long",
    v("petiole_length", "4--40 cm"),
    petiole_hairs
  ),
  C(
    "Flowers axillary, solitary or in few-flowered, terminal raceme-like clusters",
    k("inflorescence_type", "axillary solitary", "axillary solitary"),
    "flower | arrangement | raceme-like clusters"
  ),
  C(
    "pedicels stout, 1--2 cm long, stellate-hairy",
    v("pedicel_length", "1--2 cm"),
    "pedicel | indumentum"
  ),
  C(
    "epicalyx cup-shaped, usually shorter than the calyx, 10--14-lobed",
    epicalyx
  ),
  C(
    "calyx bell-shaped, 5-lobed, 2.5--3 cm deep, c. 3 cm wide",
    calyx_shape,
    calyx_size
  ),
  C(
    "segments triangular, acute, 15--18 x 6--7 mm",
    lw("flower_sepal", "15--18 x 6--7 mm", em = lobe),
    "calyx lobes | shape"
  ),
  C(
    "outside with stellate hairs, inside sericeous, without nectaries",
    calyx_hairs,
    "calyx | glands | no nectaries"
  ),
  C(
    "corolla large and showy, yellow with maroon eye, often turning red before falling",
    colours("yellow", "yellow_orange"),
    centre,
    "corolla | colour | change with age"
  ),
  C(
    "petals obovate, apex rounded, 6--7 x 4--5 cm",
    petal_shape("obovate"),
    lw("flower_petal", "6--7 x 4--5 cm"),
    "petal apex | shape"
  ),
  C(
    "outside stellate hairy, inisde with scattered glandular hairs",
    petal_hairs
  ),
  C(
    "staminal tube c. 4 cm long, glabrous, bearing anthers throughout",
    "staminal tube | size",
    "staminal tube | indumentum",
    column
  ),
  C("filaments 3--8 mm long", v("flower_filament_length", "3--8 mm")),
  C("anthers c. 1.5 mm long", v("flower_anther_length", "c. 1.5 mm")),
  C(
    "ovary conical c. 7 x 5 mm, covered with stellate-sericeous hairs, 5-locular",
    lw("flower_ovary", "c. 7 x 5 mm"),
    carpels("5"),
    ovary_shape,
    ovary_hairs
  ),
  C(
    "style 5--6 mm long, pilose",
    v("flower_style_length", "5--6 mm"),
    style_hairs
  ),
  C("stigmas capitate, c. 1.5 mm across", stigma_shape, stigma_size),
  C(
    "Fruit 22--35 x 17--23 mm, ovoid to obovoid, acuminate, with a beak c. 5 mm long",
    lw("fruit", "22--35 x 17--23 mm"),
    k("fruit_shape", "ovoid obovoid", "ovoid obovoid"),
    "fruit apex | shape | beak"
  ),
  C(
    "densely hirsute by simple and stellate hairs",
    hairy("fruit_surface_hairs", "hirsute")
  ),
  C(
    "Seeds many, reniform, brownish black",
    k("seed_shape", "reniform", "reniform"),
    k("seed_colour", "black", "black"),
    "seed | count"
  ),
  C(
    "dorsally densely covered with 3--4 mm long, ferrugineous, partly spirally twisted hairs, otherwise glabrous",
    k("seed_surface_hairs", "hairs", "hairs")
  )
)

tiliaceus <- taxon(
  "Hibiscus tiliaceus subsp. tiliaceus",
  "subspecies",
  region = region,
  P(239),
  C(
    "Tree to 30 m tall, c. 40 cm diameter, without buttresses",
    k("plant_growth_form", "tree", "tree"),
    v("plant_height", "to 30 m"),
    v("stem_diameter", "c. 40 cm"),
    "buttresses | description"
  ),
  C(
    "crown low, spreading and appearing much-branched",
    k("plant_canopy_form", "spreading", "spreading"),
    "plant | branching"
  ),
  C(
    "trunk fairly smooth, with a tough fibrous bark",
    k("bark_texture", "smooth", "smooth"),
    "bark | texture | tough and fibrous"
  ),
  C(
    "Twigs terete, covered with lenticels",
    k("stem_shape", "terete", "terete"),
    "twigs | surface | lenticels"
  ),
  C(
    "usually glabrous but sometimes stellate-hairy, with ring-like stipular scars",
    k("stem_hairs", "glabrous", "glabrous", q = "usually"),
    k("stem_hairs", "stellate-hairy", "hairy", q = "sometimes"),
    twig_scars
  ),
  C(
    "Stipules 1--3.5 x 0.5--1 mm, ultimately spreading, ovate to oblong",
    "stipule | size | printed in mm, probably cm (question 1)",
    stipule_shape
  ),
  C(
    "stellate-hairy outside, usually simple-sericeous inside",
    stipule_hairs
  ),
  C(
    "Leaves 5--9-veined at base, chartaceous to coriaceous",
    veined("5--9"),
    k(
      "leaf_constitution",
      "chartaceous coriaceous",
      "chartaceous coriaceous"
    )
  ),
  C(
    "sparsely stellate-hairy or glabrous above, glaucous and densely stellate-hairy beneath",
    k(
      "leaf_hairs_adult_leaves",
      "stellate-hairy glabrous",
      "hairy glabrous",
      em = upper
    ),
    hairy("leaf_hairs_adult_leaves", "stellate-hairy", em = lower),
    k("leaf_glaucousness", "glaucous", "glaucous", em = lower)
  ),
  C(
    "usually orbicular, 7.5--15 cm across",
    k("leaf_shape", "orbicular", "orbicular", q = "usually"),
    v("leaf_width", "7.5--15 cm", note = across)
  ),
  C(
    "base cordate, margin entire, crenulate, or undulate",
    k("leaf_base_shape", "cordate", "cordate"),
    k("leaf_margin", "entire crenulate", "entire toothed_crenate"),
    k("leaf_margin_posture", "undulate", "undulate")
  ),
  C(
    "apex cuspidate, rarely rounded or obtuse",
    k("leaf_apex_shape", "rounded obtuse", "rounded obtuse", q = "rarely"),
    "leaf apex | shape | cuspidate"
  ),
  C(
    "inner 1--5 veins with extrafloral nectaries",
    nectaries("extrafloral_nectaries", em = "leaf veins")
  ),
  C(
    "petioles stout, 3.5--10 cm long, white hairy towards the junction with the blade",
    v("petiole_length", "3.5--10 cm"),
    petiole_hairs
  ),
  C(
    "Flowers axillary, solitary or in few-flowered, terminal raceme-like clusters",
    k("inflorescence_type", "axillary solitary", "axillary solitary"),
    "flower | arrangement | raceme-like clusters"
  ),
  C(
    "pedicels short, stout, stellate-hairy",
    "pedicel | size",
    "pedicel | indumentum"
  ),
  C(
    "epicalyx cup-shaped, usually shorter than the calyx, spreading and often splitting into 8--11 lobes",
    epicalyx
  ),
  C(
    "calyx bell-shaped, 5-lobed, after anthesis widening and often splitting, with nectaries on the veins and stellate-hairs outside, stellate-velutinous along the margins, for the rest simple-sericeous inside",
    calyx_shape,
    "calyx | glands | nectaries",
    calyx_hairs
  ),
  C(
    "corolla large and showy, bright yellow with maroon eye, fading dull pink after falling",
    colours("yellow", "yellow_orange"),
    centre,
    "corolla | colour | change with age"
  ),
  C(
    "petals fleshy, obovate, 5--7 x 4--5.5 cm, base rounded, apex rounded",
    petal_shape("obovate"),
    lw("flower_petal", "5--7 x 4--5.5 cm"),
    "petal | texture",
    "petal apex | shape"
  ),
  C(
    "stellate-hairy outside, scattered glandular-hairy inside",
    petal_hairs
  ),
  C(
    "staminal tube 2.5--3 cm long, glabrous, yellow, bearing anthers throughout",
    "staminal tube | size",
    "staminal tube | indumentum",
    "staminal tube | colour",
    column
  ),
  C(
    "ovary globose to ovoid, 5-angular, densely sericeous",
    ovary_shape,
    ovary_hairs
  ),
  C(
    "10-locular (5 true and 5 false dissepiments)",
    n(
      "flower_structural_carpels_count",
      "5",
      note = paste(
        "The ovary is 10-locular through 5 false partitions: 5 true",
        "partitions scored as 5 carpels."
      )
    ),
    "ovary | description | false partitions"
  ),
  C(
    "style with 5 glandular hairy arms, purple",
    k("flower_style_colour", "purple", "purple"),
    "style | branching",
    style_hairs
  ),
  C("stigmas capitate, dark purple", stigma_shape, "stigma | colour"),
  C(
    "Fruits globose to obovoid, c. 18 mm across, surrounded by a calyx cup",
    k("fruit_shape", "globose obovoid", "globoid obovoid"),
    v("fruit_width", "c. 18 mm"),
    "fruit | description | enclosed by the calyx"
  ),
  C(
    "simple-sericeous or covered with stellate and simple hairs",
    hairy("fruit_surface_hairs", "sericeous")
  ),
  C(
    "Seeds 5--7 per locule, upper surface dotted with minute warts",
    k("seed_surface_texture", "warts", "bumpy"),
    seeds_locule
  ),
  C(
    "glabrous or more or less densely stellate-hairy, brownish black",
    k("seed_surface_hairs", "glabrous stellate-hairy", "glabrous hairs"),
    k("seed_colour", "black", "black")
  )
)

thespesia <- taxon(
  "Thespesia",
  "genus",
  P(241),
  C("Trees or shurbs", k("plant_growth_form", "trees shrubs", "tree shrub")),
  C("Indumentum of scales or stellate hairs", "plant | indumentum"),
  C(
    "Leaves spirally arranged, occasionally clustered towards the ends of twigs",
    k("leaf_arrangement", "spirally", "spiral", q = "usually"),
    k("leaf_arrangement", "clustered", "clustered", q = "occasionally")
  ),
  C(
    "entire or palmately lobed, palmately veined, often with extrafloral nectaries",
    k("leaf_lobation", "entire lobed", "unlobed lobed"),
    nectaries("extrafloral_nectaries", q = "often"),
    "leaf | venation"
  ),
  C(
    "Flowers solitary, axillary, often in raceme-like clusters",
    k("inflorescence_type", "solitary axillary", "solitary axillary"),
    "flower | arrangement | raceme-like clusters"
  ),
  C(
    "pedicels mostly not articulate, at apex thickened into a hypanthium",
    "pedicel | description"
  ),
  C("epicalyx 3--8-lobed, lobes free, small, caducous", epicalyx),
  C(
    "calyx usually woody, cup-shaped, rim entire or with 5 minute teeth, persistent in fruit",
    "calyx | texture",
    calyx_shape,
    "calyx | persistence"
  ),
  C(
    "corolla large and showy, mostly yellow with a dark purple centre",
    k(
      "flower_colour",
      "yellow",
      "yellow_orange",
      q = "mostly"
    ),
    centre,
    "corolla | size"
  ),
  C(
    "staminal tube much shorter than the petals, bearing anthers throughout",
    column
  ),
  C(
    "ovary 5-locular or as a result of 5 false dissepiments becoming 10-locular",
    carpels("5"),
    "ovary | description | false partitions"
  ),
  C(
    "style 1, short, stigmas clavate, 5-grooved or very rarely 5-lobed",
    "style | count",
    stigma_shape
  ),
  C(
    "Fruit a capsule, indehiscent or loculicidally dehiscent, 5--10-locular",
    k("fruit_type", "capsule", "capsule"),
    k("fruit_dehiscence", "indehiscent dehiscent", "indehiscent dehiscent"),
    "fruit | division"
  ),
  C(
    "fruit wall woody",
    k("fruit_constitution", "woody", "woody", em = "fruit wall")
  ),
  C(
    "Seeds 3--many per locule, obovoid",
    seeds_locule,
    "seed | shape | obovoid"
  ),
  C(
    "seed coat glabrous or short hairy",
    k("seed_surface_hairs", "glabrous hairy", "glabrous hairs")
  )
)

populnea <- taxon(
  "Thespesia populnea",
  "species",
  region = region,
  P(241),
  C(
    "Shrub or small tree to 20 m tall, with rather dense crown",
    k("plant_growth_form", "shrub tree", "shrub tree"),
    v("plant_height", "to 20 m"),
    k("plant_canopy_form", "dense", "dense-crowned")
  ),
  C(
    "Bark light grey, smooth, becoming rugged with deep fissures",
    k("bark_colour", "grey", "grey"),
    k("bark_texture", "smooth fissures", "smooth furrowed")
  ),
  C(
    "Twigs terete, densely covered with brown to silvery minute scales, early glabrescent",
    k("stem_shape", "terete", "terete"),
    paste("twigs | indumentum |", lowest_scale)
  ),
  C(
    "Stipules lanceolate to subulate, acute, 3--10 mm long, scaly",
    v("leaf_stipule_length", "3--10 mm"),
    stipule_shape,
    stipule_hairs
  ),
  C(
    "Leaves coriaceous, densely covered with bronze-green minute scales, early glabrescent",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    paste("leaf | indumentum |", lowest_scale)
  ),
  C(
    "ovate or oblong, triangular to cordate when young, 7--23 x5--16 cm",
    k("leaf_shape", "ovate oblong", "ovate oblong"),
    lw("leaf", "7--23 x 5--16 cm"),
    "leaf | shape | young leaves"
  ),
  C(
    "base deeply cordate, 7-veined",
    k("leaf_base_shape", "cordate", "cordate"),
    veined("7")
  ),
  C("margin entire", k("leaf_margin", "entire", "entire")),
  C(
    "apex acute, acuminate, or long-attenuate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate"),
    "leaf apex | shape | attenuate"
  ),
  C(
    "axils of the basal veins mostly with small, saccate, extrafloral nectaries beneath",
    nectaries("extrafloral_nectaries", q = "mostly", em = "leaf vein axils")
  ),
  C(
    "petioles 5--16 cm long, scaly",
    v("petiole_length", "5--16 cm"),
    petiole_hairs
  ),
  C(
    "Flowers axillary, solitary, large",
    k("inflorescence_type", "axillary solitary", "axillary solitary"),
    "flower | size"
  ),
  C(
    "pedicels 2.5--8 cm long, scaly",
    v("pedicel_length", "2.5--8 cm"),
    "pedicel | indumentum"
  ),
  C("epicalyx segments 3, caducous", epicalyx),
  C("calyx cup- shaped, almost entire", calyx_shape),
  C(
    "corolla bell-shaped, pale yellow with a maroon eye, fading pink on the tree and lasting several days",
    k("flower_shape", "bell-shaped", "campanulate"),
    colours("yellow", "yellow_orange"),
    centre,
    "corolla | colour | change with age",
    "corolla | phenology | lifespan"
  ),
  C(
    "petals obliquely obovate, 6--7 x 4.5--6 cm, apex rounded",
    petal_shape("obovate"),
    lw("flower_petal", "6--7 x 4.5--6 cm"),
    "petal apex | shape"
  ),
  C(
    "staminal tube pale yellow, bearing anthers throughout",
    "staminal tube | colour",
    column
  ),
  C("filaments c. 4 mm long", v("flower_filament_length", "c. 4 mm")),
  C("anthers c. 1.5 mm across", "anther | size | width"),
  C(
    "ovary globose to ovoid, c. 8--10 mm diameter, scaly",
    v("flower_ovary_width", "8--10 mm"),
    ovary_shape,
    ovary_hairs
  ),
  C("10-locular", "ovary | division | 10 chambers, 5 by false partitions"),
  C("style short c. 4 mm long", v("flower_style_length", "c. 4 mm")),
  C(
    "stigma clavate, 5-grooved, c. 5 x3 mm, yellow",
    v("flower_stigma_length", "c. 5 mm"),
    stigma_shape,
    "stigma | colour"
  ),
  C(
    "Fruits depressed subglobose, not splitting, faintly 5-angular, 2--4.5 cm diameter",
    k("fruit_shape", "depressed_subglobose", "globoid"),
    k("fruit_dehiscence", "not_splitting", "indehiscent"),
    v("fruit_width", "2--4.5 cm"),
    "fruit | description | 5-angled in cross-section"
  ),
  C(
    "containing bright yellow gum, subtended by persistent disc-like calyx",
    "fruit | description | gum",
    "calyx | persistence"
  ),
  C(
    "Seeds 4 per locule, obovoid, densely rusty short-hairy or glabrous",
    k("seed_surface_hairs", "short-hairy glabrous", "hairs glabrous"),
    seeds_locule,
    "seed | shape | obovoid"
  )
)

cultivated <- taxon(
  "Hibiscus rosa-sinensis",
  "species",
  P(233),
  S("Uses"),
  C(
    "Several shrubs are cultivated for their showy flowers; of these the bunga raya, Hibiscus rosa-sinensis, is widely grown throughout the tropics",
    k(
      "plant_growth_form",
      "shrubs",
      "shrub",
      note = "Cultivated, not native (p. 233)."
    )
  )
)

own <- bind_rows(
  family,
  urena,
  abelmoschus,
  gossypium,
  sida,
  abutilon,
  hibiscus,
  cultivated,
  surattensis,
  radiatus,
  borneensis,
  macrophyllus,
  tiliaceus,
  thespesia,
  populnea
)
only_annotated <- paste(
  "Annotated only in the key to genera (p. %s), no detailed treatment; only",
  "the habit is scored, at genus rank. Species named there: %s."
)
described_in_key <- paste(
  "Described only in the key to Hibiscus species (p. %s); its key lead and",
  "the text after the name are scored."
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = case_when(
      block %in%
        c("Urena", "Abelmoschus", "Gossypium", "Sida", "Abutilon") ~
        "key annotation",
      block %in% c("Hibiscus surattensis", "Hibiscus radiatus") ~
        "described in key",
      block == "Hibiscus rosa-sinensis" ~ "cultivated",
      .default = "accepted"
    ),
    flag = case_when(
      block == "Urena" ~ sprintf(only_annotated, "234", "U. lobata"),
      block == "Abelmoschus" ~ sprintf(
        only_annotated,
        "234",
        "A. moschatus and A. esculentus (cultivated)"
      ),
      block == "Gossypium" ~ sprintf(
        only_annotated,
        "235",
        "G. barbadense var. acuminatum (cultivated)"
      ),
      block == "Sida" ~ sprintf(
        only_annotated,
        "235",
        "S. rhombifolia subsp. rhombifolia and subsp. retusa, S. acuta"
      ),
      block == "Abutilon" ~ sprintf(only_annotated, "235", "A. indicum"),
      block == "Hibiscus surattensis" ~ sprintf(described_in_key, "236"),
      block == "Hibiscus radiatus" ~ paste(
        sprintf(described_in_key, "237"),
        "Not native: no population region."
      ),
      block == "Hibiscus rosa-sinensis" ~ paste(
        "Cultivated; named only under Uses of the family (p. 233), where it is",
        "called a shrub. No population region."
      ),
      block == "Hibiscus tiliaceus subsp. tiliaceus" ~ paste(
        "The only subspecies treated; the whole account is headed",
        "'subsp. tiliaceus'."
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
