# Kochummen_1995_3: Ochnaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 257-270.
#
# Input:   the clauses typed below from the text layer of Ochnaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version), with the lost
#          range dashes of raw/source_fixes.csv put back;
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Kochummen_1995_3/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Kochummen_1995_3"
page_offset <- 250L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
# A value that depends on a repaired dash (question 1).
restored <- function(f, note = "Range dash restored (raw/source_fixes.csv).") {
  \(raw) add_note(f(raw), note)
}
inner_bark <- function(raw) C(raw, "inner bark | colour")
sapwood <- function(raw) C(raw, "sapwood | colour")
veins <- function(raw) C(raw, "lateral veins | description")
netveins <- function(raw) C(raw, "intercostal veins | description")
midrib <- function(raw) C(raw, "midrib | surface | relief")
petiole <- function(raw, x) C(raw, v("petiole_length", x))
pointed <- "leaf apex | shape | pointed has no level"
tapered <- "leaf base | shape | tapered has no level"
stipule <- k("leaf_stipule_presence", "stipules", "stipule_present")
stipules <- function(raw) C(raw, stipule, "stipules | description")
spiral <- k("leaf_arrangement", "spiral", "spiral")
merism <- function(x) n("flower_perianth_merism", x)
stamens <- function(x, ...) n("flower_fertile_stamens_count", x, ...)
# The author states the number of carpels, also of the 1-celled ovaries.
carpels <- function(x) n("flower_structural_carpels_count", x)
slits <- k(
  "flower_anther_dehiscence",
  "longitudinal_slits",
  "longitudinal_slit"
)
pores <- k("flower_anther_dehiscence", "apical_pores", "poricidal")
capsule <- list(
  k("fruit_type", "capsule", "capsule"),
  k("fruit_dehiscence", "splitting", "dehiscent"),
  "fruit | count | valves"
)
intramarginal <- k(
  "leaf_intramarginal_vein",
  "intramarginal veins",
  "intramarginal_vein_present"
)
tree <- function(raw, height, dbh) {
  C(
    raw,
    k("plant_growth_form"),
    v("plant_height", height),
    v("stem_diameter", dbh)
  )
}
philippines <- str_c(
  "The flowers with yellow or more than five petals and many stamens are ",
  "those of section Notochnella, confined to the Philippines (p. 259)."
)

family <- taxon(
  "Ochnaceae",
  "family",
  P(257),
  C("Shrubs or small to medium-sized trees", k("plant_growth_form")),
  C(
    "Leaves alternate, distichous or spiral",
    k("leaf_phyllotaxis", "alternate", "alternate"),
    k("leaf_arrangement", "distichous spiral", "distichous spiral")
  ),
  C(
    "simple, often toothed along the margins",
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_margin", "toothed", "toothed", q = "often")
  ),
  C("stipules persistent", stipule, "stipules | persistence"),
  C(
    "Inflorescences axillary or terminal, 1--many-flowered, cymose, racemose or thyrsoid",
    k(
      "inflorescence_type",
      "axillary terminal cymose racemose thyrsoid",
      "axillary terminal cyme raceme panicle"
    ),
    n("flowers_per_inflorescence", "1--many")
  ),
  C(
    "Flowers bisexual, regular",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    k("flower_perianth_symmetry")
  ),
  C(
    "sepals 5, usually free, persistent",
    k("flower_sepal_fusion", "free", "free", q = "usually"),
    "sepals | count",
    "sepals | persistence"
  ),
  C("petals 5--10, free", merism("5--10"), petal_fusion("free", "free")),
  C("stamens 5--10--many", stamens("5--many")),
  C(
    "anthers opening by longitudinal slits or apical pores",
    k(
      "flower_anther_dehiscence",
      "longitudinal_slits apical_pores",
      "longitudinal_slit poricidal"
    )
  ),
  C("staminodes 0--many", "staminodes | count"),
  C(
    "carpels (2--)5--10(--15), superior",
    carpels("(2--)5--10(--15)"),
    k("flower_ovary_position", "superior", "superior")
  ),
  C(
    "free with one ovule or united with 2--many ovules per cell",
    n(
      "flower_ovules_per_functional_carpel_count",
      "1--many",
      note = "One ovule in free carpels, 2 to many per cell in united ones."
    ),
    "carpels | fusion"
  ),
  C("styles united", "style | fusion"),
  C("Fruit a drupe, berry or capsule", k("fruit_type"))
)

# Two genera with one species each stand only in the key to genera; they are
# scored at species rank, with the one lead of the key that is about each alone
# (question 2).
neckia <- taxon(
  "Neckia serrata",
  "species",
  region = region,
  P(258),
  S("Key to genera (lead)"),
  C(
    "Stem coarsely bristly with persistent stipules and bracts",
    "stem | surface | bristly"
  ),
  C("Inflorescences axillary, one-flowered", "inflorescence | count | flowers"),
  S("Key to genera (annotation)"),
  C("Understorey shrubs", k("plant_growth_form")),
  stipules("Stipules comb-shaped"),
  C("Leaves spiral", spiral),
  C("blade with toothed margin", k("leaf_margin", "toothed", "toothed")),
  C(
    "Inflorescences axillary",
    k("inflorescence_type", "axillary", "axillary")
  ),
  C(
    "rachis thread-like, 1--5 cm long",
    v("inflorescence_length", "1--5 cm", em = "inflorescence rachis"),
    "inflorescence rachis | shape"
  ),
  C(
    "bracts many; only single flower developing",
    n("flowers_per_inflorescence", "1"),
    "bracts | count"
  ),
  C("pedicels jointed", "pedicel | description"),
  C("Flowers 5-merous", merism("5")),
  C("stamens 5", stamens("5")),
  C("anthers opening by longitudinal slits", slits),
  C("staminodes many", "staminodes | count"),
  C("carpels 3, united, ovary 1-celled", carpels("3"), "ovary | count | cells"),
  C("with distinct style and stigma", "style | description"),
  C("Fruit a capsule, splitting into 3", capsule),
  C(
    "Seed not winged, pitted",
    k("seed_surface_texture", "pitted", "pitted"),
    "seed | description | not winged"
  )
)
indovethia <- taxon(
  "Indovethia calophylla",
  "species",
  region = region,
  P(258),
  S("Key to genera (lead)"),
  C(
    "Leaves oblanceolate, subsessile",
    k("leaf_shape", "oblanceolate", "oblanceolate"),
    k("leaf_petiole_presence", "subsessile", "petiole_absent")
  ),
  C("Staminodes 10", "staminodes | count"),
  S("Key to genera (annotation)"),
  C("Shrublets", k("plant_growth_form")),
  stipules("Stipules comb-shaped"),
  C(
    "Leaves spiral, margin entire or toothed",
    spiral,
    k("leaf_margin", "entire toothed", "entire toothed")
  ),
  C(
    "sepals 5, persistent in fruit",
    "sepals | count",
    "sepals | persistence"
  ),
  C("petals 5, free", merism("5"), petal_fusion("free", "free")),
  C("stamens 5", stamens("5")),
  C("anthers opening by longitudinal slits", slits),
  C("staminodes 10", "staminodes | count"),
  C("carpels 3, united, ovary 1-celled", carpels("3"), "ovary | count | cells"),
  C("with distinct style and stigma", "style | description"),
  C("Fruit a capsule, splitting into 3 including style", capsule),
  C(
    "Seed not winged, surface pitted",
    k("seed_surface_texture", "pitted", "pitted"),
    "seed | description | not winged"
  )
)

brackenridgea <- taxon(
  "Brackenridgea",
  "genus",
  P(259),
  C("Small to medium-sized trees", k("plant_growth_form")),
  stipules("Stipules small, often divided, falling off early"),
  C(
    "Leaves alternate-distichous, glossy above",
    k("leaf_phyllotaxis", "alternate", "alternate"),
    k("leaf_arrangement", "distichous", "distichous"),
    k("leaf_surface_reflectivity", "glossy", "shiny", em = "adaxial surface")
  ),
  veins(
    "lateral veins strongly curved to the apex, often some of the lower ones parallel to the margin"
  ),
  C(
    "Inflorescences thyrsoid of condensed cymes",
    k("inflorescence_type", "thyrsoid", "panicle")
  ),
  C(
    "rachis often growing vegetatively after flowering",
    "inflorescence rachis | description"
  ),
  C(
    "bracts many, at base of inflorescences, falling off early leaving distinct ring-like scars",
    "bracts | description"
  ),
  C("pedicels jointed at base, filiform", "pedicel | description"),
  C("Flowers arranged in 1--4 tiers", "flowers | arrangement | tiers"),
  C(
    "sepals 5, accrescent, fleshy and red in fruit",
    "sepals | count",
    "sepals | description | in fruit"
  ),
  C(
    "petals 5(--10), white or yellow",
    n("flower_perianth_merism", "5(--10)", note = philippines),
    k("flower_colour", "white yellow", "white_cream yellow_orange") |>
      restored(philippines)
  ),
  C("stamens 10 (or many)", stamens("10", note = philippines)),
  C("anthers dehiscing by longitudinal slits", slits),
  C(
    "carpels 5(--10), free, but sharing a common style",
    carpels("5(--10)"),
    "carpels | fusion",
    "style | fusion"
  ),
  C("ovules camptotropous or epitropous", "ovules | description"),
  C("stigma small", "stigma | size"),
  C(
    "Fruit a drupe, 1--2(--5)",
    k("fruit_type", "drupe", "drupe"),
    "fruit | count | drupes per flower"
  ),
  C(
    "greenish becoming almost black on ripening",
    k("fruit_colour", "black", "black")
  ),
  C("surrounded by persistent sepals", "sepals | persistence"),
  S("Ecology"),
  C(
    "Dispersal is mainly by birds because of the conspicuous black fruits on the red torus and calyx",
    k("dispersers", "birds", "birds", q = "mainly")
  )
)
hookeri <- taxon(
  "Brackenridgea hookeri",
  "species",
  region = region,
  P(260),
  tree("Tree to 30 m tall, 60 cm diameter", "to 30 m", "to 60 cm"),
  C(
    "Bark reddish brown, smooth to slightly fissured and scaly",
    k("bark_colour"),
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    "bark | texture | scaly has no level"
  ),
  inner_bark("inner bark reddish brown"),
  C(
    "Leaves elliptic to oblong, rarely obovate, 6--17 x 2.5--7.5 cm",
    k("leaf_shape", "elliptic oblong", "elliptical oblong", q = "usually"),
    k("leaf_shape", "obovate", "obovate", q = "rarely"),
    lw("leaf", "6--17 x 2.5--7.5 cm")
  ),
  C(
    "base cuneate, apex pointed",
    k("leaf_base_shape", "cuneate", "cuneate"),
    pointed
  ),
  midrib("midrib raised above"),
  veins(
    "lateral veins of lower half of leaf curving upwards to almost to leaf apex, running parallel to margins"
  ),
  petiole("petiole 0.6--1 cm long", "0.6--1 cm"),
  C("Flowers clustered in two or more tiers", "flowers | arrangement | tiers"),
  C("pedicel 1--2 cm long", v("pedicel_length", "1--2 cm")),
  C("Fruits 6--9 x 5.5--6 mm", lw("fruit", "6--9 x 5.5--6 mm"))
)
palustris <- taxon(
  "Brackenridgea palustris",
  "species",
  region = region,
  P(260),
  tree("Tree to 30 m tall, 40 cm diameter", "to 30 m", "to 40 cm"),
  C(
    "Bark brown to reddish brown, smooth to scaly",
    k("bark_colour"),
    k("bark_texture", "smooth", "smooth"),
    "bark | texture | scaly has no level"
  ),
  inner_bark("inner bark reddish brown"),
  sapwood("Sapwood white to pale yellow"),
  C(
    "Leaves elliptic to oblong, 5.5--10 x 2--4 cm",
    k("leaf_shape", "elliptic oblong", "elliptical oblong"),
    lw("leaf", "5.5--10 x 2--4 cm")
  ),
  C(
    "base cuneate, apex pointed",
    k("leaf_base_shape", "cuneate", "cuneate"),
    pointed
  ),
  midrib("midrib raised above"),
  veins(
    "lateral veins of lower half curving upwards, running parallel to the margin towards apex"
  ),
  netveins("intercostal veins invisible to very faint"),
  petiole("petiole 0.5--1 cm long", "0.5--1 cm"),
  C("Flowers fascicled in one tier only", "flowers | arrangement | tiers"),
  C("pedicel jointed", "pedicel | description"),
  C("Fruits to 8 x 6 mm", lw("fruit", "to 8 x 6 mm"))
)

euthemis <- taxon(
  "Euthemis",
  "genus",
  P(260),
  C("Shrubs", k("plant_growth_form")),
  stipules("Stipules falling off early"),
  C("Leaves spiral", spiral),
  veins("with numerous close, almost parallel lateral veins"),
  C(
    "margin thick-rimmed, distinctly or faintly toothed",
    k("leaf_margin", "toothed", "toothed"),
    "leaf margin | description"
  ),
  C(
    "Inflorescences terminal and axillary racemes",
    k(
      "inflorescence_type",
      "terminal axillary racemes",
      "terminal axillary raceme"
    )
  ),
  C("sepals persistent in fruit", "sepals | persistence"),
  C(
    "petals 5, white or pink",
    merism("5"),
    k("flower_colour", "white pink", "white_cream pink")
  ),
  C("staminodes 0--5", "staminodes | count"),
  C("stamens 5", stamens("5")),
  C("anthers opening by apical pores", pores),
  C("carpels 5, united", carpels("5"), "carpels | fusion"),
  C("ovary 5-", "ovary | count | cells"),
  P(263),
  C(
    "celled, ovules 2 per cell, pendulous, axile",
    n("flower_ovules_per_functional_carpel_count", "2"),
    k("flower_gynoecium_placentation", "axile", "axile"),
    "ovules | description"
  ),
  C("style distinct, stigma minute", "style | description", "stigma | size"),
  C(
    "Fruit a berry with 5 pyrenes",
    k("fruit_type", "berry", "berry"),
    "pyrenes | count"
  ),
  C("Seeds 1--2 per cell", "seed | count | per cell")
)
leucocarpa <- taxon(
  "Euthemis leucocarpa",
  "species",
  region = region,
  P(263),
  C(
    "Shrub to 2 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 2 m")
  ),
  stipules("Stipules ovate"),
  C(
    "Leaves oblong to linear-oblong, 8--40 x 2--10 cm",
    k("leaf_shape", "oblong linear-oblong", "oblong linear"),
    lw("leaf", "8--40 x 2--10 cm")
  ),
  C("base tapered", tapered),
  C("margin distinctly toothed", k("leaf_margin", "toothed", "toothed")),
  C("apex acute", k("leaf_apex_shape", "acute", "acute")),
  midrib("midrib raised above"),
  veins("lateral veins numerous, 1--2 mm apart"),
  C(
    "petiole winged, 2--5 cm long",
    v("petiole_length", "2--5 cm"),
    k("petiole_shape", "winged", "decurrent")
  ),
  C(
    "Inflorescences in branched racemes",
    k("inflorescence_type", "racemes", "raceme"),
    "inflorescence | branching"
  ),
  C(
    "Fruits globose, 6--10 mm in diameter",
    k("fruit_shape", "globose", "globoid"),
    v("fruit_width", "6--10 mm")
  ),
  C("white when mature", k("fruit_colour", "white", "white"))
)
minor <- taxon(
  "Euthemis minor",
  "species",
  region = region,
  P(265),
  C(
    "Shrub or treelet to 5 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 5 m")
  ),
  C("Twigs black", "twigs | colour"),
  C(
    "Leaves oblong to oblonceolate, 4--15 x 1.5--4 cm",
    k("leaf_shape", "oblong oblonceolate", "oblong oblanceolate"),
    restored(lw("leaf", "4--15 x 1.5--4 cm"))
  ),
  C("base tapered", tapered),
  C("margin faintly toothed", k("leaf_margin", "toothed", "toothed")),
  C(
    "apex rounded with a short point",
    k("leaf_apex_shape", "rounded", "rounded"),
    "leaf apex | shape | short point"
  ),
  midrib("midrib raised above"),
  veins("lateral veins c. 1 mm apart, very faint to invisible"),
  petiole("petiole 0.5--1.5 cm long", "0.5--1.5 cm"),
  C(
    "Inflorescence usually an unbranched raceme",
    k("inflorescence_type", "raceme", "raceme"),
    "inflorescence | branching"
  ),
  C(
    "Flowers sepals and petals pinkish when fresh",
    k("flower_colour", "pinkish", "pink")
  ),
  C(
    "Fruits globose, 4--6 mm in diameter",
    k("fruit_shape", "globose", "globoid"),
    v("fruit_width", "4--6 mm")
  ),
  C(
    "with 5 prominent ridges",
    k("fruit_surface_texture", "ridges", "ribbed")
  )
)

gomphia <- taxon(
  "Gomphia",
  "genus",
  P(265),
  C("Shrubs or small to medium-sized trees", k("plant_growth_form")),
  stipules("Stipules united, falling off early"),
  C("Leaves spiral", spiral),
  C("margin firmly toothed", k("leaf_margin", "toothed", "toothed")),
  C(
    "lateral veins numerous, close and almost parallel, with 2--3 distinct intramarginal veins",
    intramarginal,
    "lateral veins | description"
  ),
  petiole("petiole to 3 mm long", "to 3 mm"),
  C(
    "Inflorescences in terminal and axillary panicles, peduncle persistent",
    k(
      "inflorescence_type",
      "terminal axillary panicles",
      "terminal axillary panicle"
    ),
    "peduncle | persistence"
  ),
  C(
    "sepals 5, enlarged and persistent in fruit",
    "sepals | count",
    "sepals | persistence"
  ),
  C("petals 5", merism("5")),
  C("stamens 10", stamens("10")),
  C("anthers opening by apical pores", pores),
  C("gynophore columnar, 5-ribbed", "gynophore | description"),
  C("carpels 5, free", carpels("5"), "carpels | fusion"),
  C("Fruit a drupe", k("fruit_type", "drupe", "drupe")),
  C("Seed one", n("seeds_per_fruit", "1"))
)
all_year <- function(trait) {
  k(
    trait,
    "throughout the year",
    strrep("y", 12),
    note = "From collected flowering and fruiting samples."
  )
}
serrata <- taxon(
  "Gomphia serrata",
  "species",
  region = region,
  P(265),
  tree(
    "Shrub or medium-sized tree, to 20 m tall, 40 cm diameter",
    "to 20 m",
    "to 40 cm"
  ),
  C("bole slightly fluted", k("stem_base_form", "fluted", "fluted")),
  C(
    "Bark dark grey-brown, scaly",
    k("bark_colour", "grey-brown", "grey brown"),
    "bark | texture | scaly has no level"
  ),
  inner_bark("inner bark pink, fibrous"),
  sapwood("Sapwood pale"),
  C(
    "Leaves shiny above, very",
    k("leaf_surface_reflectivity", "shiny", "shiny", em = "adaxial surface"),
    "leaf | description | variable"
  ),
  P(267),
  C(
    "variable in shape and size, elliptic, oblong, or obovate, 5.5--33 x 2--7.5 cm",
    k(
      "leaf_shape",
      "elliptic oblong obovate",
      "elliptical oblong obovate"
    ),
    lw("leaf", "5.5--33 x 2--7.5 cm")
  ),
  C("base cuneate", k("leaf_base_shape", "cuneate", "cuneate")),
  C(
    "margin faint to distinctly toothed",
    k("leaf_margin", "toothed", "toothed")
  ),
  C("apex pointed", pointed),
  midrib("midrib raised above"),
  C(
    "lateral veins numerous, close, almost parallel, very faint to almost invisible on both surfaces, forming 1--3 distinct wavy intramarginal veins",
    intramarginal,
    "lateral veins | description"
  ),
  netveins("intercostal veins finely reticulate, very faint"),
  petiole("petiole to 3 mm long", "to 3 mm"),
  C(
    "Inflorescences axillary and terminal panicles",
    k(
      "inflorescence_type",
      "axillary terminal panicles",
      "axillary terminal panicle"
    )
  ),
  C("pedicel c. 1 cm long", v("pedicel_length", "c. 1 cm")),
  C(
    "sepals 5, tinged pink, enlarged in fruit",
    "sepals | count",
    "sepals | colour | tinge"
  ),
  C(
    "petals 5, yellow or cream",
    merism("5"),
    k("flower_colour", "yellow cream", "yellow_orange white_cream")
  ),
  C(
    "obliquely obovate to broadly spathulate",
    petal_shape("obovate spathulate")
  ),
  C(
    "stamens 10, subsessile or with very short filaments",
    stamens("10"),
    "filaments | size"
  ),
  C(
    "anthers opening with 2 apical pores, obovoid",
    pores,
    "anthers | shape"
  ),
  C(
    "carpels 5, free, with a single style",
    carpels("5"),
    "carpels | fusion",
    "style | count"
  ),
  C(
    "Fruits kidney-shaped, 1--2(--5)",
    k("fruit_shape", "kidney-shaped", "reniform"),
    "fruit | count | drupes per flower"
  ),
  C(
    "yellowish green, ripening purplish",
    k("fruit_colour", "purplish", "purple")
  ),
  C("0.5--1 x 0.4--0.6 cm", lw("fruit", "0.5--1 x 0.4--0.6 cm")),
  C("with persistent sepals", "sepals | persistence"),
  C("Seed one", n("seeds_per_fruit", "1")),
  S("Ecology"),
  C(
    "Flowering and fruiting samples have been collected throughout the year",
    all_year("flowering_time"),
    all_year("fruiting_time")
  )
)

schuurmansia <- taxon(
  "Schuurmansia",
  "genus",
  P(267),
  C("Shrubs or small trees", k("plant_growth_form")),
  C("Twigs hollow", "twigs | description | hollow"),
  stipules("Stipules entire, narrow, lanceolate"),
  C(
    "Leaves spiral, shiny",
    spiral,
    k("leaf_surface_reflectivity", "shiny", "shiny")
  ),
  C(
    "margin entire or toothed, glandular",
    k("leaf_margin", "entire toothed", "entire toothed"),
    "leaf margin | glands"
  ),
  veins("lateral veins invisible"),
  C(
    "Inflorescences in terminal panicles",
    k("inflorescence_type", "terminal panicles", "terminal panicle")
  ),
  C("sepals 5", "sepals | count"),
  C("petals 5", merism("5")),
  C("stamens 5", stamens("5")),
  C("anthers opening by longitudinal slits", slits),
  C("staminodes many in one or two whorls", "staminodes | count"),
  C("carpels 3, united, ovary 1-celled", carpels("3"), "ovary | count | cells"),
  C("Fruit a capsule, splitting into 3", capsule),
  C("Seeds winged", k("dispersal_appendage", "winged", "wings"))
)
elegans <- taxon(
  "Schuurmansia elegans",
  "species",
  region = region,
  P(268),
  C(
    "Small tree to 5 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 5 m")
  ),
  C(
    "Leaves obovate to oblong, 10--30 x 2.5--10 cm, shiny",
    k("leaf_shape", "obovate oblong", "obovate oblong"),
    lw("leaf", "10--30 x 2.5--10 cm"),
    k("leaf_surface_reflectivity", "shiny", "shiny")
  ),
  C(
    "surface of dried leaves finely reticulate",
    "leaf | surface | of dried leaves"
  ),
  C("base tapered", tapered),
  C(
    "apex rounded to blunt",
    k("leaf_apex_shape", "rounded blunt", "rounded obtuse")
  ),
  veins(
    "lateral veins many, close, almost parallel, very faint on both surfaces"
  ),
  petiole("petiole 5--6 cm long", "5--6 cm"),
  C("Flowers yellow", k("flower_colour")),
  C(
    "Fruits fusiform, c. 2.5 x 0.5 cm",
    k("fruit_shape", "fusiform", "fusiform"),
    lw("fruit", "c. 2.5 x 0.5 cm")
  ),
  C(
    "with pointed tip and persistent sepals",
    "fruit | shape | tip",
    "sepals | persistence"
  ),
  C(
    "Seeds c. 3 mm long with slender wings",
    v("seed_length", "c. 3 mm"),
    k("dispersal_appendage", "wings", "wings")
  )
)

schuurmansiella <- taxon(
  "Schuurmansiella",
  "genus",
  P(268),
  C("Shrubs", k("plant_growth_form")),
  stipules("Stipules needle-like"),
  C("Leaves spiral", spiral),
  C("margin finely toothed", k("leaf_margin", "toothed", "toothed")),
  C(
    "Inflorescences terminal racemes",
    k("inflorescence_type", "terminal racemes", "terminal raceme")
  ),
  C("sepals 5", "sepals | count"),
  C("petals 5", merism("5")),
  C("staminodes many", "staminodes | count"),
  C("stamens 5", stamens("5")),
  C("anthers opening by longitudinal slits", slits),
  C("carpels 3, united, ovary 1-celled", carpels("3"), "ovary | count | cells"),
  C("style short, stigma capitate", "style | size", "stigma | shape"),
  C("Fruit a capsule, splitting into 3", capsule),
  C("Seeds hairy", k("seed_surface_hairs", "hairy", "hairs"))
)
angustifolia <- taxon(
  "Schuurmansiella angustifolia",
  "species",
  region = region,
  P(268),
  C(
    "Shrub to 10 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 10 m")
  ),
  C(
    "Stipules to 12 x 0.5 mm",
    stipule,
    lw("leaf_stipule", "to 12 x 0.5 mm")
  ),
  C(
    "Leaves linear-oblong, 8--17 x 0.7--1.45 cm",
    k("leaf_shape", "linear-oblong", "linear oblong"),
    lw("leaf", "8--17 x 0.7--1.45 cm")
  ),
  C("base tapered, apex pointed", tapered, pointed),
  midrib("midrib raised above"),
  veins("lateral veins invisible to very faint, numerous, close"),
  petiole("petiole 0.5--1 cm long", "0.5--1 cm"),
  C(
    "petals white with pink base",
    k("flower_colour", "white", "white_cream"),
    "petals | colour | pink base"
  ),
  C("stamens purplish", "stamens | colour"),
  C("ovary ovoid", "ovary | shape"),
  C(
    "style short, purplish, stigma capitate",
    k("flower_style_colour", "purplish", "purple"),
    "style | size",
    "stigma | shape"
  ),
  C(
    "Fruits ellipsoid, c. 8.5 x 3 mm",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    lw("fruit", "c. 8.5 x 3 mm")
  )
)

own <- bind_rows(
  family,
  neckia,
  indovethia,
  brackenridgea,
  hookeri,
  palustris,
  euthemis,
  leucocarpa,
  minor,
  gomphia,
  serrata,
  schuurmansia,
  elegans,
  schuurmansiella,
  angustifolia
)
in_key <- c("Neckia serrata", "Indovethia calophylla")
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(block %in% in_key, "described in key", "accepted"),
    flag = case_when(
      block %in% in_key ~
        "The only species of its genus, described only in the key to genera (p. 258); the text after the genus name and the key lead about it alone are scored at species rank.",
      block == "Euthemis minor" ~
        "Leaf size repaired: range dashes lost (p. 265)."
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
