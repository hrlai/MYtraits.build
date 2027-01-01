# SyahidaEmiza_2014: Opiliaceae, Tree Flora of Sabah and Sarawak vol. 8,
# pp. 207--219.
#
# Input:   the clauses typed below from the text layer of Opiliaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/SyahidaEmiza_2014/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "SyahidaEmiza_2014"
page_offset <- 195L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------

male <- "male flower"
female <- "female flower"
bisexual <- "bisexual flower"
stamens <- "flower_fertile_stamens_count"
merism <- "flower_perianth_merism"
slit <- function(term, em = NA) {
  k("flower_anther_dehiscence", term, "longitudinal_slit", em = em)
}
dorsifixed <- function(em = NA) {
  k("flower_anther_attachment", "dorsifixed", "dorsifixed", em = em)
}
perianth_fusion <- function(term, clean, em = NA) {
  k("flower_perianth_fusion_categorical", term, clean, em = em)
}
leaves_glabrous <- k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
smooth <- k("bark_texture", "smooth", "smooth")
twigs_glabrous <- function(q = NULL) {
  k("stem_hairs", "glabrous", "glabrous", em = "twigs", q = q)
}
undulate <- function(term, q = NULL) {
  k("leaf_margin_posture", term, "undulate", q = q)
}
months <- function(trait, m, q = NULL) {
  x <- str_flatten(if_else(1:12 %in% m, "y", "n"))
  k(trait, x, x, q = q, note = "Months as printed.")
}
flowers_and_fruits <- function(m) {
  list(months("flowering_time", m), months("fruiting_time", m))
}
ripe <- "Ripe colour."
raceme_like <- "inflorescence | type | raceme-like or panicle-like"
on_trunk <- "inflorescence | position | cauliflorous"
veins <- "lateral veins | count"
venation <- "leaf | venation"
relief <- "leaf | surface | vein relief"
pimply <- "leaf | texture | pimply"
bracts <- "bracts | description"
disc <- "disc | description"
stigma <- "stigma | description"
embryo <- "seed | description | embryo, cotyledons and endosperm"
fruit_stalk <- "fruit stalk | size"
inner_bark <- "inner bark | colour"
sapwood <- "sapwood | colour"
arrangement <- "flower | arrangement"
tepal_shape <- "perianth lobes | shape and posture"

family <- taxon(
  "Opiliaceae",
  "family",
  P(207),
  C(
    "Root hemi-parasitic",
    \(raw) {
      # one printed term, two levels
      k(
        "parasitic",
        "Root hemi-parasitic",
        "hemiparasitic root_parasitic"
      )(raw) |>
        mutate(single_term = TRUE)
    }
  ),
  C(
    "evergreen trees or shrubs (Champereia, Lepionurus, Melientha and Urobotrya), or liana (Cansjera and Opilia)",
    k("leaf_phenology", "evergreen", "evergreen"),
    k("plant_growth_form", "trees shrubs liana", "tree shrub climber_woody")
  ),
  C(
    "Twigs glabrous or simple-hairy",
    k("stem_hairs", "glabrous simple-hairy", "glabrous hairy", em = "twigs")
  ),
  C(
    "Leaves distichous, simple",
    k("leaf_arrangement", "distichous", "distichous"),
    k("leaf_compoundness", "simple", "simple")
  ),
  C(
    "petioled or sessile",
    k(
      "leaf_petiole_presence",
      "petioled sessile",
      "petiole_present petiole_absent"
    )
  ),
  C(
    "blades often finely tubercled by cystoliths when dry, extremely variable in shape and size",
    "leaf | texture | dry leaves",
    "leaf | shape | variable"
  ),
  C(
    "margin entire sometimes slightly wavy",
    k("leaf_margin", "entire", "entire", q = NA_character_),
    undulate("slightly wavy", q = "sometimes")
  ),
  C("pinnately veined, trinerved or triplinerved at base", venation),
  C(
    "stipules absent",
    k("leaf_stipule_presence", "stipules absent", "stipule_absent")
  ),
  C(
    "Inflorescences axillary, ramiflorous or cauliflorous, rarely terminal, paniculate (Champereia and Melientha), raceme-like (Lepionurus, Opilia and Urobotrya), or spicate (Cansjera)",
    k(
      "inflorescence_type",
      "axillary paniculate spicate",
      "axillary panicle spike",
      q = NA_character_
    ),
    k("inflorescence_type", "terminal", "terminal", q = "rarely"),
    on_trunk,
    raceme_like
  ),
  C("bracts narrowly ovate or scale-like, caducous, rarely persistent", bracts),
  C(
    "Flowers (3--)4--5(--6)-merous, actinomorphic",
    n(merism, "(3--)4--5(--6)"),
    k("flower_perianth_symmetry", "actinomorphic", "actinomorphic_general")
  ),
  C(
    "unisexual (Melientha), bisexual (Cansjera, Lepionurus, Opilia and Urobotrya) or bisexual and female (Champereia)",
    k(
      "flower_structural_sex_type",
      "unisexual bisexual",
      "unisexual bisexual"
    )
  ),
  C(
    "perianth minute, uniseriate, 4--5-lobed",
    n("flower_perianth_whorls_count", "1"),
    "perianth | size",
    "perianth | count | repeats the flower merism"
  ),
  C(
    "lobes free (Champereia, Melientha, Opilia and Urobotrya) or basally united (Cansjera and Lepionurus)",
    perianth_fusion(
      "free basally united",
      "perianth_parts_unfused perianth_parts_fused_at_base"
    )
  ),
  C(
    "stamens as many as and opposite perianth lobes",
    "stamens | arrangement"
  ),
  C(
    "anthers 2-loculed, longitudinally dehiscent",
    slit("longitudinally dehiscent"),
    "anthers | count | locules"
  ),
  C("disc usually present, lobed or annular", disc),
  C("ovary superior", k("flower_ovary_position", "superior", "superior")),
  C(
    "1-loculed, 1-ovuled",
    n("flower_ovules_per_functional_carpel_count", "1"),
    "ovary | count | one locule, placentation not stated"
  ),
  C(
    "style short or absent, stigma entire or shallowly lobed",
    "style | description",
    stigma
  ),
  C("Fruits drupaceous", k("fruit_type", "drupaceous", "drupe")),
  C(
    "ellipsoid or globular, yellow, orange or green",
    k("fruit_shape", "ellipsoid globular", "ellipsoid globoid"),
    k("fruit_colour", "yellow orange green", "yellow orange green")
  ),
  C(
    "pericarp thin, mesocarp fleshy, endocarp woody or crustaceous",
    k("fruit_fleshiness", "fleshy", "fleshy"),
    "fruit | constitution | pericarp and endocarp"
  ),
  C("Seeds one per fruit, large", n("seeds_per_fruit", "1"), "seed | size"),
  C(
    "endosperm oily; embryo terete, radicle opposite to the basal hilum, very short; cotyledons 3--4, linear, much longer than radicle",
    embryo
  )
)

# Two genera with no numbered account: full descriptions stand only in the key
# to genera. Only the habit is scored; section_text.csv keeps the whole text.
in_key <- "Key to genera (annotation)"
opilia <- taxon(
  "Opilia",
  "genus",
  P(208),
  S(in_key),
  C(
    "Woody climbers to 9 m long, c. 5 cm diameter, or erect shrubs or small trees",
    k(
      "plant_growth_form",
      "Woody_climbers shrubs trees",
      "climber_woody shrub tree"
    ),
    "stem | size | genus described only in the key"
  )
)
urobotrya <- taxon(
  "Urobotrya",
  "genus",
  P(209),
  S(in_key),
  C(
    "Shrubs or small trees, 1--5 m tall",
    k("plant_growth_form", "Shrubs trees", "shrub tree"),
    "habit | size | genus described only in the key"
  )
)

cansjera <- taxon(
  "Cansjera",
  "genus",
  P(209),
  C(
    "Lianas or erect shrubs",
    k("plant_growth_form", "Lianas shrubs", "climber_woody shrub")
  ),
  C("Bark greenish, smooth", k("bark_colour", "greenish", "green"), smooth),
  C("Twigs when young pubescent", "twigs | hairs | young twigs"),
  C(
    "Leaves thinly coriaceous or coriaceous, glabrous or strigose",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_hairs_adult_leaves", "glabrous strigose", "glabrous hairy")
  ),
  C(
    "Inflorescences axillary spikes, rarely ramiflorous or cauliflorous",
    k(
      "inflorescence_type",
      "axillary spikes",
      "axillary spike",
      q = NA_character_
    ),
    on_trunk
  ),
  C(
    "rachis strigose; bracts minute, usually persistent",
    "inflorescence | hairs | rachis",
    bracts
  ),
  C(
    "Flowers bisexual, 4(--5)-merous",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    n(merism, "4(--5)")
  ),
  C(
    "perianth lobes united into a campanulate or urceolate tube, lobes small, reflexed",
    perianth_fusion("united into a tube", "perianth_tubular"),
    k("flower_shape", "campanulate urceolate", "campanulate urceolate"),
    tepal_shape
  ),
  C(
    "stamens 4, shorter or as long as perianth tube, filaments filiform",
    n(stamens, "4"),
    "stamens | size | relative to perianth",
    "filaments | shape"
  ),
  C(
    "disc lobed, lobes fleshy, scale-like, alternating with the stamens",
    disc
  ),
  C(
    "ovary ovoid to cylindrical, style short, as long as or hardly exceeding the perianth tube, stigma capitate, 4-lobed",
    "ovary | shape",
    "style | description",
    stigma
  ),
  C("Fruits 1 or 3 per infructescence", "fruit | count | per infructescence"),
  C(
    "ellipsoidal to globular, glabrous",
    k("fruit_shape", "ellipsoidal globular", "ellipsoid globoid"),
    k("fruit_surface_hairs", "glabrous", "glabrous")
  ),
  C("shortly pedicelled or sessile", fruit_stalk),
  C("Seeds: cotyledons 3--4", embryo)
)

cansjera_rheedei <- taxon(
  "Cansjera rheedei",
  "species",
  region = region,
  P(210),
  C(
    "Climber or erect shrub, 4.5--8 m tall",
    k("plant_growth_form", "Climber shrub", "climber shrub"),
    v(
      "plant_height",
      "4.5--8 m",
      note = "One height for climbers and shrubs together."
    )
  ),
  C(
    "Twigs usually densely short-strigose when young, glabrescent when older",
    "twigs | hairs | glabrescent"
  ),
  C(
    "Leaves coriaceous, glabrous",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    leaves_glabrous
  ),
  C(
    "blades ovate to ovate-elliptic or broadly oblanceolate, 3.5--8 x 1.5--3.5(--4) cm",
    k(
      "leaf_shape",
      "ovate ovate-elliptic broadly_oblanceolate",
      "ovate elliptical oblanceolate"
    ),
    lw("leaf", "3.5--8 x 1.5--3.5(--4) cm")
  ),
  C(
    "base cuneate or sometimes rounded",
    k("leaf_base_shape", "cuneate", "cuneate", q = NA_character_),
    k("leaf_base_shape", "rounded", "rounded", q = "sometimes")
  ),
  C(
    "margin entire to slightly undulate",
    k("leaf_margin", "entire", "entire"),
    undulate("slightly undulate")
  ),
  C(
    "apex acuminate to acute",
    k("leaf_apex_shape", "acuminate acute", "acuminate acute")
  ),
  C(
    "midrib prominent on both surfaces, glabrous or sometimes sparsely strigose; lateral veins 2--4 pairs, prominent on both surfaces; intercostal venation reticulate, very fine on both surfaces",
    relief,
    veins,
    venation,
    "midrib | hairs"
  ),
  C(
    "petioles 2--5 mm long, c. 1 mm thick, minutely strigose",
    v("petiole_length", "2--5 mm"),
    v("petiole_width", "c. 1 mm"),
    "petiole | hairs"
  ),
  C("Inflorescences to 9.5 cm long", v("inflorescence_length", "to 9.5 cm")),
  C(
    "rachis strigose; bracts ovate to triangular, c. 0.5 mm long, strigose, margin ciliate, apex acute",
    "inflorescence | hairs | rachis",
    bracts
  ),
  C(
    "Flowers greenish yellow, yellowish towards apex",
    k("flower_colour", "greenish yellow yellowish", "green yellow_orange")
  ),
  C(
    "perianth (1.8--)2.5--3 mm long, 4-lobed",
    n(merism, "4"),
    "perianth | size | tube and lobes together"
  ),
  C(
    "lobes c. 0.5 mm long",
    v("flower_sepal_length", "c. 0.5 mm", em = "perianth lobe")
  ),
  C("filaments c. 2 mm long", v("flower_filament_length", "c. 2 mm")),
  C("anthers broadly ovoid, dorsifixed", dorsifixed(), "anthers | shape"),
  C(
    "ovary cylindric, c. 1 mm long",
    v("flower_ovary_length", "c. 1 mm"),
    "ovary | shape"
  ),
  C(
    "style c. 1 mm long, persistent, whitish",
    v("flower_style_length", "c. 1 mm"),
    k("flower_style_colour", "whitish", "white"),
    "style | persistence"
  ),
  C("stigma 4-lobed", stigma),
  C(
    "disc scales 4--5, free, ovate, c. 0.75 x 0.5 mm, slightly fleshy, strigose, apex acute",
    disc
  ),
  C(
    "Fruits ellipsoid, 1--1.2(--1.5) cm long, 0.8--1(--1.2) cm diameter, glabrous, green turning to orange or red when ripe",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    v("fruit_length", "1--1.2(--1.5) cm"),
    v("fruit_width", "0.8--1(--1.2) cm"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    k("fruit_colour", "orange red", "orange red", note = ripe)
  ),
  C(
    "Seeds with a deeply sunken basal hilium; embryo about 3/4 as long as the seed",
    embryo
  ),
  S("Ecology"),
  C(
    "Flowering and fruiting from February to September",
    flowers_and_fruits(2:9)
  )
)

champereia <- taxon(
  "Champereia",
  "genus",
  P(212),
  C(
    "Small trees or shrubs, gynodioecious",
    k("plant_growth_form", "trees shrubs", "tree shrub"),
    k("sex_type", "gynodioecious", "gynodioecious")
  ),
  C(
    "Bark pale yellow, smooth",
    k("bark_colour", "pale_yellow", "yellow"),
    smooth
  ),
  C(
    "inner bark whitish to creamy; sapwood pale orange to yellowish",
    inner_bark,
    sapwood
  ),
  C(
    "Twigs pale yellow, smooth, wrinkled when dry, glabrous",
    twigs_glabrous(),
    "twigs | colour"
  ),
  C("Leaves variable in form and size", "leaf | shape | variable"),
  C(
    "blade ovate, oblong or lanceolate, thinly coriaceous, minutely pimply on both surfaces, glabrous",
    k("leaf_shape", "ovate oblong lanceolate", "ovate oblong lanceolate"),
    k("leaf_constitution", "coriaceous", "coriaceous"),
    leaves_glabrous,
    pimply
  ),
  C(
    "venation rarely triplinerved or subtriplinerved at base; lateral veins 4--9 pairs",
    venation,
    veins
  ),
  C(
    "Inflorescences axillary panicles or small cymes, often ramiflorous or cauliflorous",
    k(
      "inflorescence_type",
      "axillary panicles cymes",
      "axillary panicle cyme",
      q = NA_character_
    ),
    on_trunk
  ),
  C("bracts minute, caducous", bracts),
  C(
    "Flowers bisexual and female",
    k(
      "flower_structural_sex_type",
      "bisexual female",
      "bisexual unisexual"
    )
  ),
  C("Bisexual flowers distinctly pedicelled", "pedicel | description"),
  C(
    "perianth lobes free, reflexed, fleshy",
    perianth_fusion("free", "perianth_parts_unfused", em = bisexual),
    tepal_shape
  ),
  C(
    "stamens inserted at the base of the perianth lobes, filaments filiform, anthers dehiscing longitudinally",
    slit("dehiscing longitudinally", em = bisexual),
    "stamens | arrangement",
    "filaments | shape"
  ),
  C("disc fleshy, annular and lobed", disc),
  C(
    "ovary small, conical, half immersed in the disc, stigma sessile",
    "ovary | shape",
    "ovary | position | half immersed in the disc",
    stigma
  ),
  C(
    "Female flowers arranged singly or in clusters along the branches of the inflorescence, pedicellate, (4--)5(--6)-merous",
    n(merism, "(4--)5(--6)", em = female),
    arrangement
  ),
  C(
    "Fruits ellipsoid, small, 0.5--1.5 cm long, 0.5--0.8 cm diameter, when ripe turning to orange-reddish, shortly pedicelled",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    v("fruit_length", "0.5--1.5 cm"),
    v("fruit_width", "0.5--0.8 cm"),
    k("fruit_colour", "orange-reddish", "orange red", note = ripe),
    fruit_stalk
  ),
  C(
    "Seeds: embryo nearly as long as the seed, radicle small, cotyledons linear, 3",
    embryo
  )
)

narrow <- "elliptic leaves"
broad <- "broadly elliptic leaves"
tree <- "tree"
shrub <- "shrub"
champereia_manillana <- taxon(
  "Champereia manillana",
  "species",
  region = region,
  P(214),
  C(
    "Small tree, 1.5--10 m tall, c. 7 cm diameter or shrub to 1--2 m tall",
    k("plant_growth_form", "tree shrub", "tree shrub"),
    v("plant_height", "1.5--10 m", em = tree),
    v("plant_height", "to 2 m", em = shrub, note = "Printed 'to 1--2 m'."),
    v("stem_diameter", "c. 7 cm")
  ),
  C(
    "Leaves coriaceous to chartaceous, petioled or subsessile",
    k(
      "leaf_constitution",
      "coriaceous chartaceous",
      "coriaceous chartaceous"
    ),
    k("leaf_petiole_presence", "petioled", "petiole_present"),
    "petiole | description | subsessile leaves"
  ),
  C(
    "blades elliptic, (7--)10--18.5 x (1.8--)4--7 cm or broadly elliptic, (9--)15.5--19 x (4.5--)7--8 cm",
    k(
      "leaf_shape",
      "elliptic broadly_elliptic",
      "elliptical widely_elliptical"
    ),
    lw("leaf", "(7--)10--18.5 x (1.8--)4--7 cm", em = narrow),
    lw("leaf", "(9--)15.5--19 x (4.5--)7--8 cm", em = broad)
  ),
  C("minutely pimply on both surfaces, glabrous", leaves_glabrous, pimply),
  C(
    "base attenuate or sometimes cuneate, rarely rounded",
    k("leaf_base_shape", "attenuate", "attenuate", q = NA_character_),
    k("leaf_base_shape", "cuneate", "cuneate", q = "sometimes"),
    k("leaf_base_shape", "rounded", "rounded", q = "rarely")
  ),
  C(
    "margin entire, wavy when young",
    k("leaf_margin", "entire", "entire"),
    "leaf | margin | young leaves"
  ),
  C(
    "apex acute to acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "midrib prominent on both surfaces; lateral veins 4--7 pairs, prominent or sometimes impressed above; intercostal venation very fine, reticulate",
    relief,
    veins,
    venation
  ),
  C(
    "Inflorescences: flowers usually arranged singly or in clusters of 2--4",
    arrangement
  ),
  C("bracts ovate, apex acute", bracts),
  C(
    "Bisexual flowers: pedicels 2--5 mm long, thickened towards apex, dark brown, sparsely covered with glandular hairs",
    v("pedicel_length", "2--5 mm", em = bisexual),
    "pedicel | shape, colour and hairs"
  ),
  C(
    "perianth lobes 4--5, yellow to orangish, oblong-lanceolate, 1--2 mm long, apex acute",
    n(merism, "4--5", em = bisexual),
    k("flower_colour", "yellow orangish", "yellow_orange", em = bisexual),
    v("flower_sepal_length", "1--2 mm", em = bisexual),
    tepal_shape
  ),
  C(
    "stamens (4--)5, 0.5--1.2 mm long",
    n(stamens, "(4--)5", em = bisexual),
    v("flower_stamen_length", "0.5--1.2 mm", em = bisexual)
  ),
  C(
    "filamens 0.3--1 mm long",
    v("flower_filament_length", "0.3--1 mm", em = bisexual)
  ),
  C(
    "anthers dorsifixed, ovoid, 0.1--0.2 mm long",
    dorsifixed(bisexual),
    v("flower_anther_length", "0.1--0.2 mm", em = bisexual),
    "anthers | shape"
  ),
  C("disc brownish green, crenulate, 5-lobed", disc),
  C(
    "ovary greenish, c. 0.5 mm long",
    k("flower_ovary_colour", "greenish", "green", em = bisexual),
    v("flower_ovary_length", "c. 0.5 mm", em = bisexual)
  ),
  C(
    "stigma brownish, c. 1 mm long",
    v("flower_stigma_length", "c. 1 mm", em = bisexual),
    stigma
  ),
  C(
    "Female flowers green",
    k("flower_colour", "green", "green", em = female)
  ),
  C(
    "pedicels c. 0.5 mm long",
    v("pedicel_length", "c. 0.5 mm", em = female)
  ),
  C(
    "perianth lobes (4--)5, c. 0.5 mm long, apex acute",
    n(merism, "(4--)5", em = female),
    v("flower_sepal_length", "c. 0.5 mm", em = female),
    tepal_shape
  ),
  C("staminodes minute, c. 0.2 mm long", "staminodes | size"),
  C(
    "ovary cylindric to ovoid, c. 0.5 mm long, stigma sessile",
    v("flower_ovary_length", "c. 0.5 mm", em = female),
    "ovary | shape",
    stigma
  ),
  C("Infructescences 3--10 cm long", "infructescence | size"),
  C("Fruits glabrous", k("fruit_surface_hairs", "glabrous", "glabrous")),
  C(
    "pericarp 0.8--1.2 mm thick, green, when ripe turning orange or red to purple",
    v("fruit_wall_thickness", "0.8--1.2 mm"),
    k("fruit_colour", "orange red purple", "orange red purple", note = ripe)
  ),
  C(
    "mesocarp c. 0.5 mm thick",
    v("fruit_wall_thickness", "c. 0.5 mm", em = "mesocarp")
  ),
  C("endocarp woody", "fruit | constitution | pericarp and endocarp")
)

champereia_manillana_var <- taxon(
  "Champereia manillana var. manillana",
  "variety",
  region = region,
  P(214),
  C(
    "Small tree, 1.5--10 m tall, c. 7 cm diameter or shrub to 1--2 m tall",
    k("plant_growth_form", "tree shrub", "tree shrub"),
    v("plant_height", "1.5--10 m", em = tree),
    v("plant_height", "to 2 m", em = shrub, note = "Printed 'to 1--2 m'."),
    v("stem_diameter", "c. 7 cm")
  ),
  C(
    "petioles 3--5 mm long, c. 1 mm diameter or leaves subsessile",
    v("petiole_length", "3--5 mm"),
    v("petiole_width", "c. 1 mm"),
    "petiole | description | subsessile leaves"
  ),
  C(
    "Fruits 0.8--1.5 cm long, 0.5--0.8 cm diameter",
    v("fruit_length", "0.8--1.5 cm"),
    v("fruit_width", "0.5--0.8 cm")
  ),
  C("pedicels 2--4 mm long", fruit_stalk),
  S("Ecology"),
  C(
    "Flowering and fruiting in January to October",
    flowers_and_fruits(1:10)
  )
)

lepionurus <- taxon(
  "Lepionurus",
  "genus",
  P(215),
  C(
    "Shrubs or small trees",
    k("plant_growth_form", "Shrubs trees", "shrub tree")
  ),
  C(
    "Twigs usually glabrous, rarely with short glandular hairs when young, wrinkled when dry",
    twigs_glabrous("usually"),
    "twigs | hairs | young twigs"
  ),
  C(
    "Leaves thinly coriaceous",
    k("leaf_constitution", "coriaceous", "coriaceous")
  ),
  C(
    "blades oblanceolate, margin entire, base attenuate",
    k("leaf_shape", "oblanceolate", "oblanceolate"),
    k("leaf_margin", "entire", "entire"),
    k("leaf_base_shape", "attenuate", "attenuate")
  ),
  C("venation prominent on both surfaces", relief),
  C(
    "Inflorescences axillary, raceme-like, with (2--)3 flowers per bract, rarely cauliflorous or ramiflorous",
    k("inflorescence_type", "axillary", "axillary", q = NA_character_),
    raceme_like,
    arrangement,
    on_trunk
  ),
  C("rachis slender, glabrous", "inflorescence | hairs | rachis"),
  C(
    "bracts pale green, margin ciliate, densely imbricate, caducous before anthesis (lowermost bracts smaller, sterile and persistent)",
    bracts
  ),
  C(
    "Flowers bisexual, pedicellate",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    "pedicel | description"
  ),
  C(
    "perianth united at base, deeply lobed",
    perianth_fusion("united at base", "perianth_parts_fused_at_base")
  ),
  C(
    "stamens usually not exceeding perianth tube, filament flattened",
    "stamens | size | relative to perianth",
    "filaments | shape"
  ),
  C("ovary ovoid-conical, stigma sessile", "ovary | shape", stigma),
  C(
    "Fruits ellipsoid to ovoid or obovoid, glabrous, ripening orange-reddish",
    k("fruit_shape", "ellipsoid ovoid obovoid", "ellipsoid ovoid obovoid"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    k("fruit_colour", "orange-reddish", "orange red", note = ripe)
  ),
  C(
    "Seeds: embryo nearly as long as seed, radicle small, cotyledons 3--4",
    embryo
  ),
  S("Ecology"),
  C("Flowering and fruiting throughout the year", flowers_and_fruits(1:12))
)

lepionurus_sylvestris <- taxon(
  "Lepionurus sylvestris",
  "species",
  region = region,
  P(215),
  C(
    "Shrub to 2.5 m or small tree to 18 m tall, to 19 cm diameter",
    k("plant_growth_form", "Shrub tree", "shrub tree"),
    v("plant_height", "to 2.5 m", em = shrub),
    v("plant_height", "to 18 m", em = tree),
    v("stem_diameter", "to 19 cm")
  ),
  C(
    "Bark greenish or whitish or brownish red, smooth",
    k("bark_colour", "greenish whitish brownish red", "green white brown red"),
    smooth
  ),
  C(
    "inner bark whitish or yellowish or brownish; sapwood pale orange to yellowish or brownish or whitish",
    inner_bark,
    sapwood
  ),
  C(
    "Leaves coriaceous, minutely pimply on both surfaces",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    pimply
  ),
  C(
    "blades glabrous, ovate-lanceolate to oblanceolate, 8.5--18 x 3--7 cm",
    leaves_glabrous,
    k(
      "leaf_shape",
      "ovate-lanceolate oblanceolate",
      "ovate lanceolate oblanceolate"
    ),
    lw("leaf", "8.5--18 x 3--7 cm")
  ),
  C("base attenuate", k("leaf_base_shape", "attenuate", "attenuate")),
  C(
    "margin entire to slightly serrate",
    k("leaf_margin", "entire serrate", "entire toothed_serrate")
  ),
  C(
    "apex acutely acuminate",
    k("leaf_apex_shape", "acuminate", "acuminate")
  ),
  C(
    "midrib and lateral veins prominent on both surfaces especially beneath; lateral veins 3--10 pairs; intercostal venation reticulate, sometimes very fine on both surfaces",
    relief,
    veins,
    venation
  ),
  P(216),
  C(
    "petioles 2--9 mm long, 1--2 mm thick, glabrous",
    v("petiole_length", "2--9 mm"),
    v("petiole_width", "1--2 mm"),
    "petiole | hairs"
  ),
  C(
    "Inflorescences (1.2--)3--6.5 cm long",
    v("inflorescence_length", "(1.2--)3--6.5 cm")
  ),
  C("rachis erect or pendulous", "inflorescence | posture"),
  C(
    "bracts broadly ovate, 2--2.5 x 1 mm, margin short ciliate, apex acuminate or acute",
    lw("flower_bract", "2--2.5 x 1 mm"),
    bracts
  ),
  C(
    "Flowers 4(--5)-merous, pale greenish or yellowish or whitish green",
    n(merism, "4(--5)"),
    k(
      "flower_colour",
      "pale_greenish yellowish whitish green",
      "green yellow_orange white_cream"
    )
  ),
  C("bud green, break off easily", "flower bud | colour"),
  C(
    "pedicels 1--2 mm long, glabrous",
    v("pedicel_length", "1--2 mm"),
    "pedicel | hairs"
  ),
  C(
    "perianth tube c. 0.5 mm long, resting on the cupular hypanthium",
    "perianth tube | size | below the trait minimum",
    "hypanthium | shape"
  ),
  C(
    "perianth lobes 1.5--2 x 1--2 mm, spreading, margin entire, apex acute",
    lw("flower_sepal", "1.5--2 x 1--2 mm", em = "perianth lobe"),
    tepal_shape
  ),
  C(
    "stamens as long as perianth tube, inserted above the cupular hypanthium",
    "stamens | size | relative to perianth",
    "stamens | arrangement"
  ),
  C(
    "filament less than 0.5 mm long",
    v("flower_filament_length", "to 0.5 mm")
  ),
  C(
    "anthers dorsifixed, ovoid, c. 0.5 mm long",
    dorsifixed(),
    v("flower_anther_length", "c. 0.5 mm"),
    "anthers | shape"
  ),
  C("disc irregularly 4-lobed", disc),
  C("ovary c. 1 mm long", v("flower_ovary_length", "c. 1 mm")),
  C("stigma entire or shallowly 4-lobed", stigma),
  C("Fruits single or in clusters of 2--3", "fruit | arrangement"),
  C(
    "ellipsoid-oblong, 1--2 cm long, 0.5--1 cm diameter",
    k("fruit_shape", "ellipsoid-oblong", "ellipsoid oblong"),
    v("fruit_length", "1--2 cm"),
    v("fruit_width", "0.5--1 cm")
  ),
  C("pedicels 2--7 mm long", fruit_stalk),
  S("Ecology"),
  C(
    "Flowering and fruiting in April, July and September",
    flowers_and_fruits(c(4, 7, 9))
  )
)

melientha <- taxon(
  "Melientha",
  "genus",
  P(216),
  C(
    "Dioecious small trees with narrow crown and spreading, drooping branches",
    k("sex_type", "Dioecious", "dioecious"),
    k("plant_growth_form", "trees", "tree"),
    "crown | shape",
    "branches | posture"
  ),
  C("Barks grey, smooth", k("bark_colour", "grey", "grey"), smooth),
  C("inner bark whitish", inner_bark),
  C("Twigs usually glabrous", twigs_glabrous("usually")),
  C(
    "Leaves coriaceous, glabrous",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    leaves_glabrous
  ),
  C(
    "blades elliptic to oblanceolate",
    k("leaf_shape", "elliptic oblanceolate", "elliptical oblanceolate")
  ),
  C(
    "pinnately veined, rarely triplinerved or subtriplinerved at base",
    venation
  ),
  C("petioles short", "petiole | size | short"),
  C(
    "Inflorescences panicle-like, mostly cauliflorous and ramiflorous but also in the axils of the uppermost leaves",
    k("inflorescence_type", "in_the_axils", "axillary", q = NA_character_),
    raceme_like,
    on_trunk
  ),
  C("rachis strigose", "inflorescence | hairs | rachis"),
  C(
    "Flowers unisexual, 4(--5)-merous",
    k("flower_structural_sex_type", "unisexual", "unisexual"),
    n(merism, "4(--5)")
  ),
  C(
    "Male flowers: short pedicelled or sessile, solitary or in groups of 3--5 per bract; bracts minute",
    "pedicel | description",
    arrangement,
    bracts
  ),
  C(
    "perianth lobes free, reflexed",
    perianth_fusion("free", "perianth_parts_unfused", em = male),
    tepal_shape
  ),
  C(
    "filaments very short, attached to the base of the perianth lobes, anthers relatively large",
    "filaments | description",
    "anthers | size"
  ),
  C("disc lobes fleshy, as big as the rudimentary ovary", disc),
  C(
    "Female flowers: pedicels very short but elongated in fruit, solitary per bract or sometimes in groups of 3--4",
    "pedicel | description",
    arrangement
  ),
  C("ovary globose, stigma sessile", "ovary | shape", stigma),
  C(
    "staminodes small, alternating with the broad disc lobes",
    "staminodes | size"
  ),
  C(
    "Fruits large, oblong to obovoid, glabrous",
    k("fruit_shape", "oblong obovoid", "oblong obovoid"),
    k("fruit_surface_hairs", "glabrous", "glabrous")
  ),
  C(
    "Seeds: embryo nearly as long as the seed; cotyledons narrow, 3--4",
    embryo
  )
)

melientha_suavis <- taxon(
  "Melientha suavis",
  "species",
  region = region,
  P(218),
  C(
    "Tree to 13 m tall, to 6 cm diameter",
    k("plant_growth_form", "Tree", "tree"),
    v("plant_height", "to 13 m"),
    v("stem_diameter", "to 6 cm")
  ),
  C("Bark grey, smooth", k("bark_colour", "grey", "grey"), smooth),
  C("inner bark whitish. Sapwood pale brown", inner_bark, sapwood),
  C("Twigs glabrous", twigs_glabrous()),
  C(
    "Leaves: thinly coriaceous, minutely pimply on both surfaces",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    pimply
  ),
  C(
    "blades elliptic, 7--14 x 2.5--3.5 cm",
    k("leaf_shape", "elliptic", "elliptical"),
    lw("leaf", "7--14 x 2.5--3.5 cm")
  ),
  C("base attenuate", k("leaf_base_shape", "attenuate", "attenuate")),
  C("margin entire", k("leaf_margin", "entire", "entire")),
  C("apex acuminate", k("leaf_apex_shape", "acuminate", "acuminate")),
  C(
    "midrib prominent on both surfaces; lateral veins 4--6 pairs, prominent on both surfaces; intercostal venation faintly reticulate",
    relief,
    veins,
    venation
  ),
  C(
    "petioles 1--3 mm long, glabrous",
    v("petiole_length", "1--3 mm"),
    "petiole | hairs"
  ),
  C(
    "Inflorescences and flowers as the genus",
    "inflorescence | description | refers to the genus description"
  ),
  C(
    "Fruits 3.5--4 cm long, 1.8--2.4 cm diameter, green, bright yellow when ripen",
    v("fruit_length", "3.5--4 cm"),
    v("fruit_width", "1.8--2.4 cm"),
    k("fruit_colour", "bright_yellow", "yellow", note = ripe)
  ),
  C(
    "mesocarp thin, yellowish",
    "fruit | constitution | pericarp and endocarp"
  ),
  C("pedicels 2--4 mm long", fruit_stalk),
  C(
    "Seeds ellipsoid, c. 2 cm long, c. 1.5 cm diameter",
    k("seed_shape", "ellipsoid", "ellipsoid"),
    v("seed_length", "c. 2 cm"),
    v("seed_width", "c. 1.5 cm")
  ),
  S("Ecology"),
  C("Fruiting in August", months("fruiting_time", 8))
)

own <- bind_rows(
  family,
  cansjera,
  cansjera_rheedei,
  champereia,
  champereia_manillana,
  champereia_manillana_var,
  lepionurus,
  lepionurus_sylvestris,
  melientha,
  melientha_suavis,
  opilia,
  urobotrya
)
in_key_only <- c("Opilia", "Urobotrya")
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(block %in% in_key_only, "key annotation", "accepted"),
    flag = case_when(
      block %in% in_key_only ~ paste(
        "Described only in the key to genera (pp. 208--209): only the habit is",
        "scored."
      ),
      block == "Champereia manillana" ~
        "Only var. manillana in the region; var. longistaminea of S China is not scored."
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
