# SyahidaEmiza_2013_2: Opiliaceae, Flora of Peninsular Malaysia ser. II vol. 4,
# pp. 325-337.
#
# Input:   the clauses typed below from the text layer of Opiliaceae.pdf
#          (inst/extdata/myflora/FPM/); raw/section_text.csv (Distribution,
#          Ecology, Uses, ... paragraphs, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/SyahidaEmiza_2013_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "SyahidaEmiza_2013_2"
page_offset <- 318L # printed page minus pdf page
region <- "Peninsular Malaysia"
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
smooth <- k("bark_texture", "smooth", "smooth")
twigs_glabrous <- function(q = NULL) {
  k("stem_hairs", "glabrous", "glabrous", em = "twigs", q = q)
}
evergreen <- k("leaf_phenology", "evergreen", "evergreen")
undulate <- function(term, q = NULL) {
  k("leaf_margin_posture", term, "undulate", q = q)
}
months <- function(trait, m, q = NULL) {
  x <- str_flatten(if_else(1:12 %in% m, "y", "n"))
  k(trait, x, x, q = q, note = "Months as printed.")
}
flowers_and_fruits <- function(m, q = NULL) {
  list(months("flowering_time", m, q), months("fruiting_time", m, q))
}
ripe <- "Ripe colour."
raceme_like <- "inflorescence | type | raceme-like or panicle-like"
veins <- "lateral veins | count"
venation <- "leaf | venation"
relief <- "leaf | surface | vein relief"
bracts <- "bracts | description"
disc <- "disc | description"
stigma <- "stigma | description"
embryo <- "seed | description | embryo, cotyledons and endosperm"
fruit_stalk <- "fruit stalk | size"
tepal_shape <- "tepals | shape and posture"
inner_bark <- "inner bark | colour"

family <- taxon(
  "Opiliaceae",
  "family",
  P(325),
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
  C("evergreen", evergreen),
  C(
    "trees, shrubs (Champereia, Lepionurus and Melientha), or liana (Cansjera)",
    k("plant_growth_form", "trees shrubs liana", "tree shrub climber_woody")
  ),
  C(
    "Twigs glabrous or simple-hairy",
    k("stem_hairs", "glabrous simple-hairy", "glabrous hairy", em = "twigs")
  ),
  C(
    "Leaves alternate, simple",
    k("leaf_phyllotaxis"),
    k("leaf_compoundness")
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
    "lamina often finely tubercled by cystoliths when dry, extremely variable in shape and size",
    "leaf | texture | dry leaves",
    "leaf | shape | variable"
  ),
  C(
    "margin entire sometimes slightly wavy",
    k("leaf_margin", "entire", "entire", q = NA_character_),
    undulate("slightly wavy", q = "sometimes")
  ),
  C("pinnately veined or trinerved or triplinerved at base", venation),
  C(
    "stipules absent",
    k("leaf_stipule_presence", "stipules absent", "stipule_absent")
  ),
  C(
    "Inflorescences axillary or cauliflorous, paniculate (Champereia and Melientha), racemose (Lepionurus) or spicate (Cansjera)",
    k(
      "inflorescence_type",
      "axillary paniculate racemose spicate",
      "axillary panicle raceme spike"
    ),
    "inflorescence | position | cauliflorous"
  ),
  C("bracts narrowly ovate or scale-like", bracts),
  C(
    "Flowers (3--)4--5(--6)-merous, actinomorphic, unisexual (Melientha), bisexual (Cansjera and Lepionurus) or bisexual and female (Champereia)",
    n(merism, "(3--)4--5(--6)"),
    k("flower_perianth_symmetry", "actinomorphic", "actinomorphic_general"),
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
    "lobes free (Champereia and Melientha) or basally united (Cansjera and Lepionurus)",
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
  C("disc gland usually present", disc),
  C(
    "ovary superior",
    k("flower_ovary_position", "superior", "superior")
  ),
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
  C(
    "Seeds one per fruit, large",
    n("seeds_per_fruit", "1"),
    "seed | size"
  ),
  C(
    "endosperm oily; embryo terete, radicle opposite to the basal hilum, very short, cotyledons 3--4, linear, much longer than radicle",
    embryo
  )
)

cansjera <- taxon(
  "Cansjera",
  "genus",
  P(326),
  C(
    "Lianas or erect shrubs",
    k("plant_growth_form", "Lianas shrubs", "climber_woody shrub")
  ),
  C("Bark greenish, smooth", k("bark_colour", "greenish", "green"), smooth),
  C("Twigs pubescent when young", "twigs | hairs | young twigs"),
  C(
    "Leaves thinly coriaceous to coriaceous, glabrous or strigose",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_hairs_adult_leaves", "glabrous strigose", "glabrous hairy")
  ),
  C("venation mostly triplinerved or subtriplinerved at base", venation),
  C(
    "Inflorescences axillary spikes",
    k("inflorescence_type", "axillary spikes", "axillary spike")
  ),
  C(
    "rachis strigose; bracts small, persistent",
    "inflorescence | hairs | rachis",
    bracts
  ),
  C(
    "Flowers bisexual, 4(--5)-merous",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    n(merism, "4(--5)")
  ),
  C(
    "perianth united",
    perianth_fusion("united into a tube", "perianth_tubular")
  ),
  C(
    "into a campanulate or urceolate tube, lobes small, reflexed",
    k("flower_shape", "campanulate urceolate", "campanulate urceolate"),
    "perianth lobes | posture"
  ),
  C(
    "stamens 4, shorter or as long as the perianth tube, filaments filiform",
    n(stamens, "4"),
    "stamens | size | relative to perianth",
    "filaments | shape"
  ),
  C("disc lobed, fleshy scales alternating with the stamens", disc),
  C(
    "ovary ovoid to cylindrical, style short, as long as or hardly exceeding the perianth tube, stigma capitate, 4-lobed",
    "ovary | shape",
    "style | description",
    stigma
  ),
  C("Fruits 1 or 3 per infructescence", "fruit | count | per infructescence"),
  C(
    "ellipsoid to globular, glabrous",
    k("fruit_shape", "ellipsoid globular", "ellipsoid globoid"),
    k("fruit_surface_hairs", "glabrous", "glabrous")
  ),
  C("shortly pedicelled or sessile", fruit_stalk),
  C("Seeds: cotyledons 3--4", embryo),
  P(327),
  S("Ecology"),
  C(
    "Flowering throughout the year",
    k(
      "flowering_time",
      strrep("y", 12),
      strrep("y", 12),
      note = "Months as printed."
    )
  )
)

cansjera_rheedei <- taxon(
  "Cansjera rheedei",
  "species",
  region = region,
  P(327),
  C(
    "A large evergreen climber or liana, 8--11 m tall or an erect shrub to 5 m tall",
    k(
      "plant_growth_form",
      "climber liana shrub",
      "climber climber_woody shrub"
    ),
    evergreen,
    v("plant_height_climbing_plant", "8--11 m"),
    v("plant_height", "to 5 m", note = "Height of the shrub form.")
  ),
  C(
    "Twigs usually densely short-strigose when young, glabrescent with age",
    "twigs | hairs | glabrescent"
  ),
  C(
    "petioles 2--5 mm long, c. 1 mm thick, minutely strigose",
    v("petiole_length", "2--5 mm"),
    v("petiole_width", "c. 1 mm"),
    "petiole | hairs"
  ),
  C(
    "lamina ovate to ovate-elliptic or broadly oblanceolate, 5--10 x 2--4 cm, coriaceous, glabrous",
    k(
      "leaf_shape",
      "ovate ovate-elliptic broadly_oblanceolate",
      "ovate elliptical oblanceolate"
    ),
    lw("leaf", "5--10 x 2--4 cm"),
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C(
    "base cuneate or sometimes rounded",
    k("leaf_base_shape", "cuneate", "cuneate", q = NA_character_),
    k("leaf_base_shape", "rounded", "rounded", q = "sometimes")
  ),
  C(
    "margin entire to wavy",
    k("leaf_margin", "entire", "entire"),
    undulate("wavy")
  ),
  C(
    "apex acuminate to acute",
    k("leaf_apex_shape", "acuminate acute", "acuminate acute")
  ),
  C(
    "midrib prominent on both surfaces, glabrous or sometimes strigose; lateral veins 3--7 pairs, prominent on both surfaces; intercostal venation reticulate, very fine on both surfaces",
    relief,
    veins,
    venation,
    "midrib | hairs"
  ),
  C("Inflorescences 1--4 cm long", v("inflorescence_length", "1--4 cm")),
  C(
    "rachis strigose; bracts ovate to triangular, c. 0.5 mm long, strigose, margin ciliate, apex acute",
    "inflorescence | hairs | rachis",
    bracts
  ),
  C(
    "Flowers greenish yellow",
    k("flower_colour")
  ),
  C(
    "perianth (1.8--)2.5--3 mm long, 4-lobed",
    n(merism, "4"),
    "perianth | size | tube and lobes together"
  ),
  C(
    "lobes c. 0.5 mm long, reflexed",
    v("flower_sepal_length", "c. 0.5 mm", em = "perianth lobe"),
    "perianth lobes | posture"
  ),
  C("filaments c. 2 mm long", v("flower_filament_length", "c. 2 mm")),
  C(
    "anthers broadly ovoid, dorsifixed",
    dorsifixed(),
    "anthers | shape"
  ),
  C(
    "ovary cylindric, c. 1 mm long",
    v("flower_ovary_length", "c. 1 mm"),
    "ovary | shape"
  ),
  C(
    "style c. 1 mm long, persistent",
    v("flower_style_length", "c. 1 mm"),
    "style | persistence"
  ),
  C("stigma 4-lobed", stigma),
  C(
    "disc scales 4--5, free, ovate, c. 0.75 x 0.5 mm, slightly fleshy, strigose, apex acute",
    disc
  ),
  C(
    "Fruits ellipsoid, 1--1.3(--1.5) cm long, 0.9--1 cm diameter, glabrous, yellow turning red when ripe",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    v("fruit_length", "1--1.3(--1.5) cm"),
    v("fruit_width", "0.9--1 cm"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    k("fruit_colour", "red", "red", note = ripe)
  ),
  C(
    "Seed with a deeply sunken basal hilum; embryo about three quarters as long as the seed",
    embryo
  ),
  S("Ecology"),
  C("Flowers and fruitsfrom April to November", flowers_and_fruits(4:11))
)

champereia <- taxon(
  "Champereia",
  "genus",
  P(329),
  C("A genus with one species", "genus | count | species")
)

all_varieties <- "Whole species, with var. longistaminea of S China."
champereia_manillana <- taxon(
  "Champereia manillana",
  "species",
  region = region,
  P(329),
  C(
    "Small tree to 10 m tall or a shrub, gynodioecious",
    k("plant_growth_form", "tree shrub", "tree shrub"),
    v("plant_height", "to 10 m"),
    k("sex_type", "gynodioecious", "gynodioecious")
  ),
  C("Bole crooked", "bole | shape"),
  C(
    "Bark pale yellow, smooth",
    k("bark_colour", "pale_yellow", "yellow"),
    smooth
  ),
  C("inner bark whitish to creamy", inner_bark),
  C(
    "Twigs pale yellow, smooth, wrinkled when dry, glabrous",
    twigs_glabrous(),
    "twigs | colour"
  ),
  C(
    "Leaves thinly coriaceous to fleshy or chartaceous",
    k(
      "leaf_constitution",
      "coriaceous fleshy chartaceous",
      "coriaceous fleshy chartaceous"
    )
  ),
  C(
    "petioled or leaves subsessile",
    k("leaf_petiole_presence", "petioled", "petiole_present"),
    "petiole | description | subsessile leaves"
  ),
  P(330),
  C(
    "ovate-lanceolate to oblong, minutely pimply on both surfaces, glabrous",
    k(
      "leaf_shape",
      "ovate-lanceolate oblong",
      "ovate lanceolate oblong"
    ),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous"),
    "leaf | texture | pimply"
  ),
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
    "venation rarely triplinerved or subtriplinerved at base; midrib prominent on both surfaces; lateral veins 3--9 pairs, prominent or sometimes impressed beneath; intercostal venation very fine, reticulate",
    venation,
    relief,
    veins
  ),
  C(
    "Inflorescences axillary panicles or small cymes, often cauliflorous on older branches or on the main trunks and twigs",
    k(
      "inflorescence_type",
      "axillary panicles cymes",
      "axillary panicle cyme",
      q = NA_character_
    ),
    "inflorescence | position | cauliflorous"
  ),
  C("bracts minute, ovate, apex acute, caducous", bracts),
  C(
    "Flowers bisexual and female, usually arranged singly or sometimes in clusters of 2--4",
    k(
      "flower_structural_sex_type",
      "bisexual female",
      "bisexual unisexual",
      q = NA_character_
    ),
    "flower | arrangement"
  ),
  C(
    "Bisexual flowers distinctly pedicelled, pedicels 2--5 mm long, thickened towards apex, dark brown, sparsely covered with glandular hairs",
    v("pedicel_length", "2--5 mm", em = bisexual),
    "pedicel | shape, colour and hairs"
  ),
  C(
    "tepals (perianth lobes) free, 4--5",
    perianth_fusion("free", "perianth_parts_unfused", em = bisexual),
    n(merism, "4--5", em = bisexual)
  ),
  C(
    "cream-brownish to green",
    k(
      "flower_colour",
      "cream-brownish green",
      "white_cream red_brown green",
      em = bisexual
    )
  ),
  C(
    "oblong-lanceolate, reflexed, 1--2 mm long, apex acute",
    v("flower_sepal_length", "1--2 mm", em = bisexual),
    tepal_shape
  ),
  C(
    "stamens inserted at the base of the tepals, (4--)5, 1--2 mm long",
    n(stamens, "(4--)5", em = bisexual),
    v("flower_stamen_length", "1--2 mm", em = bisexual),
    "stamens | arrangement"
  ),
  C(
    "filaments filiform, 1--2 mm long",
    v("flower_filament_length", "1--2 mm", em = bisexual),
    "filaments | shape"
  ),
  C(
    "anthers dorsifixed, ovoid, 0.1--0.2 mm long, dehiscing longitudinally",
    dorsifixed(bisexual),
    v("flower_anther_length", "0.1--0.2 mm", em = bisexual),
    slit("dehiscing longitudinally", em = bisexual),
    "anthers | shape"
  ),
  C(
    "disc fleshy, annular and 5-lobed, brownish green, crenulated",
    disc
  ),
  C(
    "ovary greenish, c. 0.5 mm long, conical, half immersed in the disc",
    k("flower_ovary_colour", "greenish", "green", em = bisexual),
    v("flower_ovary_length", "c. 0.5 mm", em = bisexual),
    "ovary | shape",
    "ovary | position | half immersed in the disc"
  ),
  C(
    "stigma sessile, brownish, c. 1 mm long",
    v("flower_stigma_length", "c. 1 mm", em = bisexual),
    stigma
  ),
  C(
    "Female flowers arranged singly or in clusters along the branches of the inflorescence, green, (4--)5(--6)-merous",
    k("flower_colour", "green", "green", em = female),
    n(merism, "(4--)5(--6)", em = female),
    "flower | arrangement"
  ),
  C(
    "pedicels c. 0.5 mm long",
    v("pedicel_length", "c. 0.5 mm", em = female)
  ),
  C(
    "tepals c. 0.5 mm long, apex acute",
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
  C(
    "Fruits ellipsoid, 4--25 mm long, 4--17 mm diameter, glabrous",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    v("fruit_length", "4--25 mm", note = all_varieties),
    v("fruit_width", "4--17 mm", note = all_varieties),
    k("fruit_surface_hairs", "glabrous", "glabrous")
  ),
  C(
    "pericarp 0.8--1.2 mm thick, green, ripening orange or red to purple",
    v("fruit_wall_thickness", "0.8--1.2 mm"),
    k(
      "fruit_colour",
      "orange red purple",
      "orange red purple",
      note = ripe
    )
  ),
  C(
    "mesocarp c. 0.5 mm thick",
    v("fruit_wall_thickness", "c. 0.5 mm", em = "mesocarp")
  ),
  C("endocarp woody", "fruit | constitution | pericarp and endocarp"),
  C("pedicels 1--5 mm long", fruit_stalk),
  C(
    "Seed: embryo nearly as long as the seed, brownish, radicle small, cotyledons linear, 3",
    embryo
  )
)

champereia_manillana_var <- taxon(
  "Champereia manillana var. manillana",
  "variety",
  region = region,
  P(330),
  C(
    "Small tree to 10 m tall and 8 cm diameter or a shrub",
    k("plant_growth_form", "tree shrub", "tree shrub"),
    v("plant_height", "to 10 m"),
    v("plant_diameter_breast_height", "to 8 cm")
  ),
  C(
    "petioles 2--5 mm long, c. 1 mm diameter or leaves subsessile",
    v("petiole_length", "2--5 mm"),
    v("petiole_width", "c. 1 mm"),
    "petiole | description | subsessile leaves"
  ),
  C(
    "lamina 5--17.5(--19) x 2.5--7(--8.5) cm",
    lw("leaf", "5--17.5(--19) x 2.5--7(--8.5) cm")
  ),
  C("lateral veins 3--6 pairs", veins),
  C(
    "Inflorescences 3--14.5 cm long",
    v("inflorescence_length", "3--14.5 cm")
  ),
  C("bracts 0.5--1 mm long", bracts),
  C(
    "Fruits 4--12(--15) mm long, 4--10 mm diameter",
    v("fruit_length", "4--12(--15) mm"),
    v("fruit_width", "4--10 mm")
  ),
  C("pedicels 1--2(--4) mm long", fruit_stalk),
  P(332),
  S("Ecology"),
  C(
    "Flowers and fruits throughout the year",
    flowers_and_fruits(1:12)
  )
)

lepionurus <- taxon(
  "Lepionurus",
  "genus",
  P(332),
  C("A genus with one species", "genus | count | species")
)

lepionurus_sylvestris <- taxon(
  "Lepionurus sylvestris",
  "species",
  region = region,
  P(334),
  C(
    "Evergreen shrub to 2.5 m tall or sometimes a small tree",
    evergreen,
    k("plant_growth_form", "shrub", "shrub", q = NA_character_),
    k("plant_growth_form", "tree", "tree", q = "sometimes"),
    v("plant_height", "to 2.5 m", q = NA_character_)
  ),
  C(
    "Twigs usually glabrous, rarely with short glandular hairs when young, wrinkled when dry",
    twigs_glabrous("usually"),
    "twigs | hairs | young twigs"
  ),
  C(
    "Leaves alternate, simple, glabrous",
    k("leaf_phyllotaxis"),
    k("leaf_compoundness"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C(
    "petioles terete, 3--5 mm long, 1--2 mm diameter, wrinkled when dry",
    v("petiole_length", "3--5 mm"),
    v("petiole_width", "1--2 mm"),
    "petiole | shape"
  ),
  C(
    "lamina ovate-lanceolate to oblanceolate, 8.5--15.5(--23.5) x 3--4.7(--7.5) cm, papery or thinly coriaceous, minutely pimply on both surfaces",
    k(
      "leaf_shape",
      "ovate-lanceolate oblanceolate",
      "ovate lanceolate oblanceolate"
    ),
    lw("leaf", "8.5--15.5(--23.5) x 3--4.7(--7.5) cm"),
    k("leaf_constitution", "papery coriaceous", "chartaceous coriaceous"),
    "leaf | texture | pimply"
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
    "venation rarely triplinerved or subtriplinerved at base, midrib and lateral veins prominent on both surfaces especially beneath, lateral veins 6--10 pairs; intercostal venation reticulate, sometimes very fine on both surfaces",
    venation,
    relief,
    veins
  ),
  C(
    "Inflorescences axillary, raceme-like, (3--)12--14 cm long, glabrous",
    k("inflorescence_type", "axillary", "axillary"),
    v("inflorescence_length", "(3--)12--14 cm"),
    raceme_like,
    "inflorescence | hairs"
  ),
  C("rachis slender, erect or pendulous", "inflorescence | posture"),
  C(
    "bracts imbricate, pale green, broadly ovate, c. 0.5 x 0.5 mm, margin sparsely short-ciliate, apex acuminate or acute, caducous before anthesis",
    bracts
  ),
  C(
    "Flowers bisexual, (2--)3 flowers per bract, (3--)4(--5)-merous, yellowish",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    n(merism, "(3--)4(--5)"),
    k("flower_colour"),
    "flower | arrangement"
  ),
  C("bud green, breaking off easily", "flower bud | colour"),
  C(
    "pedicels 1--2 mm long, glabrous",
    v("pedicel_length", "1--2 mm"),
    "pedicel | hairs"
  ),
  C(
    "perianth positioned on the cupular hypanthium, united at base",
    perianth_fusion("united at base", "perianth_parts_fused_at_base"),
    "hypanthium | shape"
  ),
  C(
    "tube c. 0.5 mm long, deeply lobed above",
    "perianth tube | size | below the trait minimum"
  ),
  C(
    "lobes 1.5-- 2 x 1-- 2 mm, spreading, margin entire, apex acute",
    lw("flower_sepal", "1.5--2 x 1--2 mm", em = "perianth lobe"),
    "perianth lobes | posture"
  ),
  C(
    "stamens as long as perianth tube, inserted above the cupular hypanthium",
    "stamens | size | relative to perianth",
    "stamens | arrangement"
  ),
  C(
    "filaments flattened, less than 0.5 mm long",
    v("flower_filament_length", "to 0.5 mm"),
    "filaments | shape"
  ),
  C(
    "anthers dorsifixed, ovoid, c. 0.5 mm long",
    dorsifixed(),
    v("flower_anther_length", "c. 0.5 mm"),
    "anthers | shape"
  ),
  C("disc irregularly 4-lobed", disc),
  C(
    "ovary ovoid-conical, c. 1 mm long",
    v("flower_ovary_length", "c. 1 mm"),
    "ovary | shape"
  ),
  C("stigma sessile, entire or shallowly 4-lobed", stigma),
  C("Fruits single or in clusters of 2--3", "fruit | arrangement"),
  C(
    "ellipsoid-oblong to ovoid or obovoid, (0.6--)1--1.4 cm long, (0.4--)0.6--1 cm diameter, glabrous, ripening orange-reddish",
    k(
      "fruit_shape",
      "ellipsoid-oblong ovoid obovoid",
      "ellipsoid oblong ovoid obovoid"
    ),
    v("fruit_length", "(0.6--)1--1.4 cm"),
    v("fruit_width", "(0.4--)0.6--1 cm"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    k("fruit_colour", "orange-reddish", "orange red", note = ripe)
  ),
  C("pedicels 4--6 mm long", fruit_stalk),
  C(
    "Seed: embryo nearly as long as the seed, radicle small; cotyledons 3--4",
    embryo
  ),
  P(335),
  S("Ecology"),
  C("Flowers and fruits from March to December", flowers_and_fruits(3:12))
)

melientha <- taxon(
  "Melientha",
  "genus",
  P(335),
  C("Genus with one species", "genus | count | species")
)

melientha_suavis <- taxon(
  "Melientha suavis",
  "species",
  region = region,
  P(335),
  C(
    "Dioecious small trees to 11 m tall, bole to 10 cm diameter",
    k("sex_type", "Dioecious", "dioecious"),
    k("plant_growth_form", "trees", "tree"),
    v("plant_height", "to 11 m"),
    v("plant_diameter_breast_height", "to 10 cm")
  ),
  C(
    "crown narrow and spreading, branches drooping",
    k("plant_canopy_form", "spreading", "spreading"),
    "branches | posture"
  ),
  C(
    "Bark grey, smooth or fissured",
    k("bark_colour", "grey", "grey"),
    k("bark_texture", "smooth fissured", "smooth furrowed")
  ),
  C(
    "inner bark whitish to yellowish. Sapwood yellowish",
    inner_bark,
    "sapwood | colour"
  ),
  C("Twigs usually glabrous", twigs_glabrous("usually")),
  C(
    "Leaves glabrous",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C(
    "petioles 3--5 mm long, c. 1 mm diameter",
    v("petiole_length", "3--5 mm"),
    v("petiole_width", "c. 1 mm")
  ),
  C(
    "lamina elliptic-lanceolate to oblanceolate, 9--13 x 3--4.5 cm, thinly coriaceous to fleshy",
    k(
      "leaf_shape",
      "elliptic-lanceolate oblanceolate",
      "elliptical lanceolate oblanceolate"
    ),
    lw("leaf", "9--13 x 3--4.5 cm"),
    k("leaf_constitution", "coriaceous fleshy", "coriaceous fleshy")
  ),
  C(
    "wrinkled when dry, sometimes minutely pimply on both surfaces",
    "leaf | texture | pimply"
  ),
  C(
    "base shortly attenuate or cuneate",
    k("leaf_base_shape", "attenuate cuneate", "attenuate cuneate")
  ),
  C(
    "margin slightly serrate to entire",
    k("leaf_margin", "serrate entire", "toothed_serrate entire")
  ),
  C(
    "apex acutely acuminate",
    k("leaf_apex_shape", "acuminate", "acuminate")
  ),
  C(
    "venation rarely triplinerved or subtriplinerved at base, midrib prominent on both surfaces, lateral veins (3--)4--5 pairs; intercostal venation reticulate, sometimes very fine on both surfaces",
    venation,
    relief,
    veins
  ),
  C("Inflorescences panicle-like", raceme_like),
  C(
    "main rachis to 15 cm long, strigose",
    v("inflorescence_length", "to 15 cm", em = "inflorescence rachis"),
    "inflorescence | hairs | rachis"
  ),
  C(
    "in groups on the trunk and singly on branches and in the axils of the uppermost leaves",
    k("inflorescence_type", "in the axils", "axillary"),
    "inflorescence | position | cauliflorous"
  ),
  C("bracts ovate-acute, c. 0.5 mm long, persistent", bracts),
  C(
    "Flowers unisexual, 4(--5)-merous",
    k("flower_structural_sex_type", "unisexual", "unisexual"),
    n(merism, "4(--5)")
  ),
  C(
    "Male flowers sessile or with short pedicels, solitary or in groups of 3--5 per bract",
    "flower | arrangement",
    "pedicel | description"
  ),
  C(
    "tepals greenish, oblong, 1.5--2 mm long, slightly strigose, margin entire, apex acute, free, reflexed",
    k("flower_colour", "greenish", "green", em = male),
    v("flower_sepal_length", "1.5--2 mm", em = male),
    perianth_fusion("free", "perianth_parts_unfused", em = male),
    tepal_shape,
    "tepals | hairs"
  ),
  C(
    "filaments very short, attached to the base of the tepals",
    "filaments | description"
  ),
  C(
    "anthers yellow, relatively large, ovoid, 1--1.5 mm long",
    k("flower_anther_colour", "yellow", "yellow", em = male),
    v("flower_anther_length", "1--1.5 mm", em = male),
    "anthers | shape"
  ),
  C(
    "disc lobes fleshy, as big as the thick rudimentary ovary, ovary irregularly angular, c. 0.5 mm long",
    disc,
    "pistillode | description"
  ),
  C(
    "Female flowers solitary or sometimes in groups of 3--4 per bract",
    "flower | arrangement"
  ),
  C(
    "pedicels less than 0.5 mm long, but elongating in fruit",
    v("pedicel_length", "to 0.5 mm", em = female)
  ),
  C(
    "tepals greenish, c. 1 mm long, acute",
    k("flower_colour", "greenish", "green", em = female),
    v("flower_sepal_length", "c. 1 mm", em = female),
    tepal_shape
  ),
  C(
    "staminodes less than 0. 5 mm long, alternating and as long as",
    "staminodes | size"
  ),
  P(337),
  C(
    "ovary globose, c. 1 mm diameter, stigma sessile",
    v("flower_ovary_width", "c. 1 mm", em = female),
    "ovary | shape",
    stigma
  ),
  C(
    "Fruits large, ellipsoid to slightly ovoid, glabrous, (2.5--)2.7--3 cm long, (1.5--)1.8--2 cm diameter",
    k("fruit_shape", "ellipsoid ovoid", "ellipsoid ovoid"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    v("fruit_length", "(2.5--)2.7--3 cm"),
    v("fruit_width", "(1.5--)1.8--2 cm")
  ),
  C(
    "green to yellowish brown",
    k(
      "fruit_colour",
      "yellowish_brown",
      "brown",
      note = "Green read as the unripe colour; ripeness not stated."
    )
  ),
  C("pedicels 2--5 mm long", fruit_stalk),
  C(
    "Seeds: embryo nearly as long as the seed, cotyledons narrow, 3--4",
    embryo
  ),
  S("Ecology"),
  C(
    "Most trees flower and fruit in June--July",
    flowers_and_fruits(6:7, q = "mostly")
  )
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
  melientha_suavis
)
flags <- distinct(own, block, rank)

# ---- section paragraphs, copy-down, output -----------------------------------
sections <- read_csv(
  file.path(raw_dir, "section_text.csv"),
  col_types = "ccic"
) |>
  transmute(
    block = taxon_name,
    population_region = if_else(
      flags$rank[match(block, flags$block)] %in% c("species", "variety"),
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
  filter(rank %in% c("species", "variety")) |>
  mutate(
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2)
  )
with_pages <- mutate(own, pdf_page = printed_page - page_offset)
species <- filter(members, rank == "species")
copied <- flora_copy_down(
  filter(with_pages, rank %in% c("family", "genus")),
  filter(with_pages, rank == "species"),
  species
)
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)

inherited <- flora_inherit_infraspecific(
  bind_rows(own, mutate(copied, rank = "species")),
  members
)

out <- bind_rows(own, sections, copied, inherited) |>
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
    status = "accepted",
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag = NA_character_
  ) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")
