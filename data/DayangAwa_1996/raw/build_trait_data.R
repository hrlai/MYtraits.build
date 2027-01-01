# DayangAwa_1996: Boraginaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 93-105.
#
# Input:   the clauses typed below from the text layer of Boraginaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/DayangAwa_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "DayangAwa_1996"
page_offset <- 86L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
upper <- "upper surface"
lower <- "lower surface"
lobe <- "corolla lobe"
midrib <- "midrib | surface"
veins <- "lateral veins | description"
cross_veins <- "intercostal veins | description"
calyx_shape <- "calyx | shape"
calyx_size <- "calyx | size"
calyx_kept <- "calyx | persistence"
tube_shape <- "corolla tube | shape"
insertion <- "stamens | arrangement"
exserted <- "stamens | description"
stigma_shape <- "stigma | shape"
endocarp <- "fruit | texture | endocarp"
style_branches <- "style | branching"
annotation <- "section | text | key annotation; only the habit is scored"
not_native <- "Not native: 'introduced weed from tropical America' (p. 97)."
counted <- "Corolla lobes counted (Mabberley_2007 question 3)."
less <- "Printed 'less than 1 cm'; read as a maximum."
currents <- function(term) {
  list(
    k("dispersers", term, "water_currents"),
    k("dispersal_syndrome", term, "hydrochory")
  )
}
solid <- function(trait, level, q = NULL, em = NA) {
  k(trait, level, level, q = q, em = em)
}

family <- taxon(
  "Boraginaceae",
  "family",
  P(93),
  C(
    "Herbs, shrubs, trees, or rarely lianas",
    k(
      "plant_growth_form",
      "herbs shrubs trees",
      "herb shrub tree",
      q = "usually"
    ),
    k("plant_growth_form", "lianas", "climber_woody", q = "rarely")
  ),
  C("parts often scabrid- or hispid-hairy", "plant | indumentum"),
  C(
    "Leaves alternate or spirally arranged, rarely opposite or in rossettes, simple, without stipules",
    solid("leaf_phyllotaxis", "alternate", q = "usually"),
    solid("leaf_phyllotaxis", "opposite", q = "rarely"),
    k("leaf_arrangement", "spirally", "spiral", q = "usually"),
    k("leaf_arrangement", "rossettes", "rosette", q = "rarely"),
    solid("leaf_compoundness", "simple"),
    k("leaf_stipule_presence", "without_stipules", "stipule_absent")
  ),
  C(
    "blade mostly entire or dentate, rarely deeply lobed",
    k(
      "leaf_margin",
      "entire dentate",
      "entire toothed_dentate",
      q = "mostly"
    ),
    k("leaf_lobation", "deeply_lobed", "lobed_deep", q = "rarely")
  ),
  C(
    "Inflorescences spikes, cymes or racemes, often dichotomously branched and composed of 1 or more scorpioid or helicoid cymes, uncoiling as the flowers open, very rarely a solitary flower",
    k(
      "inflorescence_type",
      "spikes cymes racemes",
      "spike cyme raceme",
      q = "usually"
    ),
    solid("inflorescence_type", "solitary", q = "very rarely"),
    "inflorescence | branching"
  ),
  C(
    "Flowers mostly bisexual, radially or bilaterally symmetrical, mostly 5-merous",
    solid("flower_structural_sex_type", "bisexual", q = "mostly"),
    k(
      "flower_perianth_symmetry",
      "radially_symmetrical bilaterally_symmetrical",
      "actinomorphic_general zygomorphic"
    ),
    n("flower_perianth_merism", "5", q = "mostly")
  ),
  C(
    "calyx tubular, cup- or bell-shaped with (4--)5(--8) teeth or lobes, usually persistent in fruit",
    calyx_shape,
    calyx_kept
  ),
  C(
    "corolla gamopetalous, 4--7-lobed, funnel-shaped or bell-shaped",
    petal_fusion("gamopetalous", "connate"),
    k("flower_shape", "funnel-shaped bell-shaped", "funnelform campanulate"),
    "corolla lobes | count"
  ),
  C(
    "stamens as many as corolla lobes, inserted on the corolla tube, alternating with corolla lobes",
    "stamens | count",
    insertion
  ),
  C(
    "filaments slender, often hairy at the base",
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anthers 2-locular, splitting lengthwise, basifixed or subdorsifixed, introrse",
    k("flower_anther_dehiscence", "lengthwise", "longitudinal_slit"),
    k(
      "flower_anther_attachment",
      "basifixed subdorsifixed",
      "basifixed dorsifixed"
    ),
    solid("flower_anther_orientation", "introrse"),
    "anther | division | 2 chambers"
  ),
  C("disc if present annular", "disc | shape"),
  C(
    "ovary superior, entire, 4-lobed or rarely 2-lobed, carpels 2",
    solid("flower_ovary_position", "superior"),
    n("flower_structural_carpels_count", "2"),
    "ovary | shape"
  ),
  C(
    "style 1, terminal or arising from the middle part of ovary lobes, generally simple",
    "style | count",
    "style | arrangement"
  ),
  C("stigmas mostly capitate, bilobed or 4-lobed", stigma_shape),
  C(
    "ovules usually 2 in each carpel, placentation axile",
    n("flower_ovules_per_functional_carpel_count", "2", q = "usually"),
    solid("flower_gynoecium_placentation", "axile")
  ),
  C(
    "Fruit of 4 nutlets or a 1--4-seeded nut, a drupe, or a samara",
    k("fruit_type", "nutlets nut drupe samara", "nutlet nut drupe samara"),
    "fruit | count | nutlets and seeds"
  ),
  C(
    "Seeds with or without endosperm; embryo straight or curved, radicle short",
    "seed | description | embryo and endosperm"
  )
)

annotated <- function(name, page, ...) {
  taxon(name, "genus", P(page), S("Key to genera (annotation)"), ...)
}
trigonotis <- annotated(
  "Trigonotis",
  94,
  C("About 35 species, distributed in Asia and Melanesia", annotation),
  C(
    "Perennial pubescent herbs",
    solid("life_history", "perennial"),
    k("plant_growth_form", "herbs", "herb")
  ),
  C(
    "Flowers solitary in the axils of leaves; calyx deeply 5-lobed or 5-partite, strigose, not or only slightly enlarged in fruit; corolla with 5 rounded lobes; stamens 5, included, inserted at the middle of corolla tube; style short, stigmas capitate. Fruits subsessile or stalked.",
    annotation
  ),
  C(
    "In Borneo, 1 species (T. borneensis), so far known from Sabah (Mt. Kinabalu) only.",
    annotation
  )
)
heliotropium <- annotated(
  "Heliotropium",
  94,
  C(
    "About 300 species, in tropical and temperate zones of both hemispheres",
    annotation
  ),
  C(
    "Erect scabrid herbs, rarely shrublets to 60 cm tall",
    k("plant_growth_form", "herbs", "herb", q = "usually"),
    k("plant_growth_form", "shrublets", "subshrub", q = "rarely"),
    k("stem_growth_habit", "erect", "erect")
  ),
  C(
    "Leaves spirally arranged or the lower ones opposite; base of blade running down the petiole forming a narrow wing. Flowers bisexual, in terminal scorpioid inflorescences; calyx 5-lobed or 5-partite; corolla accrescent at anthesis, limb 5-angular or 5-lobed; stamens included, anthers mucronate or obtuse; ovary 4-lobed, 4-locular, style short, stigmas annular.",
    annotation
  ),
  C(
    "In Sabah and Sarawak, only H. indicum is found, mainly in open waste ground in the lowland and lower montane regions, to 1500 m.",
    annotation
  )
)
cynoglossum <- annotated(
  "Cynoglossum",
  94,
  C(
    "About 60 species, widely distributed throughout the world, except in the arctic regions",
    annotation
  ),
  C(
    "Perennial, biennial, rarely annual, erect soft-hairy herbs",
    k(
      "life_history",
      "perennial biennial",
      "perennial biennial",
      q = "usually"
    ),
    solid("life_history", "annual", q = "rarely"),
    k("plant_growth_form", "herbs", "herb"),
    solid("stem_growth_habit", "erect")
  ),
  C(
    "Leaves entire, lower ones in rossettes, with rather long petioles, upper ones spirally arranged, with short petioles or subsessile. Flowers bisexual, 5-merous, mostly in abracteate often paniculate scorpioid or helicoid inflorescences; calyx deeply divided, after anthesis enlarged and spreading or curved; corolla tube short, throat scaly, lobes patent, rounded or obtuse;",
    annotation
  ),
  P(95),
  C(
    "stamens included; ovary deeply 4-partite, style short, stigmas broad. In Sabah and Sarawak, 1 weedy species (C. lanceolatum), found mainly in shifting cultivation areas, especially in the mountain region up to 3000 m.",
    annotation
  )
)

argusia <- taxon(
  "Argusia",
  "genus",
  P(95),
  C(
    "Herbs, shrubs or small trees",
    k("plant_growth_form", "herbs shrubs trees", "herb shrub tree")
  ),
  C(
    "Leaves spirally arranged, often crowded at the ends of stout branches, entire",
    k("leaf_arrangement", "spirally", "spiral"),
    solid("leaf_arrangement", "crowded", q = "often"),
    solid("leaf_margin", "entire")
  ),
  C(
    "Flowers bisexual, 5-merous, sessile or pedicellate",
    solid("flower_structural_sex_type", "bisexual"),
    n("flower_perianth_merism", "5"),
    "pedicel | presence"
  ),
  C(
    "in terminal, ebracteate, forked scorpioid cymes often combined into branched panicles or corymbs",
    k("inflorescence_type", "terminal cymes", "terminal cyme"),
    k(
      "inflorescence_type",
      "panicles corymbs",
      "panicle corymb",
      q = "often"
    ),
    "bract | presence"
  ),
  C(
    "calyx bell-shaped, 5-lobed, densely hairy",
    calyx_shape,
    "calyx | indumentum"
  ),
  C(
    "corolla tube cylindrical or bell-shaped, lobes spreading, conduplicate in bud",
    tube_shape,
    "corolla lobes | arrangement"
  ),
  C(
    "anthers on very short filaments, mucronulate at apex",
    "filaments | size",
    "anther | shape"
  ),
  C(
    "stigma a thick disc bearing 2 stout sterile lobes, with a receptive ring-like zone around the base",
    stigma_shape
  ),
  C(
    "Fruits drupaceous, dry when mature, breaking up into 2-seeded nutlets",
    k("fruit_type", "drupaceous", "drupe"),
    solid("fruit_fleshiness", "dry"),
    "fruit | division"
  ),
  C(
    "mesocarp vesicular and corky",
    k("fruit_constitution", "corky", "corky", em = "mesocarp")
  )
)

argentea <- taxon(
  "Argusia argentea",
  "species",
  region = region,
  P(95),
  C(
    "Shrub or much-branched small tree to 10 m tall",
    k("plant_growth_form", "shrub tree", "shrub tree"),
    v("plant_height", "to 10 m"),
    "plant | branching"
  ),
  C(
    "Young branches, leaves and inflorescences covered with appressed silky white hairs",
    k("stem_hairs", "silky_hairs", "hairy", em = "young branches"),
    k("leaf_hairs_adult_leaves", "silky_hairs", "hairy"),
    "inflorescence | indumentum"
  ),
  C(
    "Leaves somewhat fleshy when fresh, clustered at the ends of stout branches",
    solid("leaf_constitution", "fleshy"),
    solid("leaf_arrangement", "clustered")
  ),
  C(
    "broadly oblanceolate, 10--20 x 4--8 cm",
    solid("leaf_shape", "oblanceolate"),
    lw("leaf", "10--20 x 4--8 cm")
  ),
  C(
    "base attenuate, apex obtuse to somewhat rounded",
    solid("leaf_base_shape", "attenuate"),
    k("leaf_apex_shape", "obtuse rounded", "obtuse rounded")
  ),
  C(
    "midrib sunken or grooved on the upper leaf surface, lateral veins 3--4 pairs, intercostal veins obscurely reticulate",
    midrib,
    veins,
    cross_veins
  ),
  C("petioles 5--25 mm long", v("petiole_length", "5--25 mm")),
  C(
    "Inflorescence a panicle, 9--18 cm across",
    solid("inflorescence_type", "panicle"),
    v("inflorescence_diameter", "9--18 cm")
  ),
  C(
    "Flowers numerous, initially crowded in compact groups but later displayed in crowded, two-ranked, elongated pairs of scorpioid cymes 2--10 cm long",
    k("inflorescence_type", "cymes", "cyme"),
    v("inflorescence_length", "2--10 cm", em = "cyme"),
    "flower | arrangement"
  ),
  C(
    "calyx 1.5--2 mm long, lobes fleshy, oblong to suborbicular, densely appressed hairy outside, glabrous inside, not much enlarged in fruit",
    calyx_size,
    "calyx lobes | shape",
    "calyx lobes | texture",
    "calyx | indumentum",
    calyx_kept
  ),
  C(
    "corolla white, lobes 4--7 mm broad, ovate-orbicular",
    k("flower_colour", "white", "white_cream"),
    v("flower_petal_width", "4--7 mm", em = lobe),
    petal_shape("ovate orbicular", em = lobe)
  ),
  C("margin entire", "corolla lobes | shape | margin"),
  P(97),
  C(
    "or subdenticulate, base abruptly narrowed, outer surface strigose down the middle",
    "corolla lobes | shape | margin and base",
    "corolla lobes | indumentum"
  ),
  C(
    "tube shorter than the lobes, bell-shaped, 1.5--2 mm long",
    v("flower_tube_length", "1.5--2 mm"),
    tube_shape
  ),
  C(
    "filaments inconspicuous, inserted at 0.4--0.8 mm above the base of the corolla tube",
    insertion
  ),
  C(
    "anthers ovate-oblong, c. 1.5 mm long, half-exerted from the open corolla throat, apex acute, thickened, mucronulate",
    v("flower_anther_length", "c. 1.5 mm"),
    exserted,
    "anther | shape"
  ),
  C(
    "ovary subglobose, 0.8--1.5 mm diameter, glabrous",
    v("flower_ovary_width", "0.8--1.5 mm"),
    "ovary | shape",
    "ovary | indumentum"
  ),
  C(
    "stigmas as long as broad, sessile, composed of a thick stigmatic disc bearing 2 stout oblong lobes",
    stigma_shape
  ),
  C(
    "Fruits when mature dry, smooth, glabrous, depressed globose, 5--8 mm diameter",
    solid("fruit_fleshiness", "dry"),
    solid("fruit_surface_texture", "smooth"),
    solid("fruit_surface_hairs", "glabrous"),
    k("fruit_shape", "depressed_globose", "globoid"),
    v("fruit_width", "5--8 mm")
  ),
  C(
    "splitting into plano-convex halves, each half containing 2 fertile and a small interposed sterile cavity",
    "fruit | division"
  ),
  P(95),
  S("Ecology"),
  C(
    "In A. argentea and A. gnaphalodes, the corky mesocarp facilitates fruit dispersal by oceanic currents",
    currents("oceanic_currents")
  )
)

cordia <- taxon(
  "Cordia",
  "genus",
  P(97),
  C(
    "Trees, shrubs, or climbers (not in Borneo)",
    k("plant_growth_form", "trees shrubs", "tree shrub"),
    "plant | description | climbers, not in Borneo"
  ),
  C(
    "Leaves entire, dentate, or crenate-lobed, spirally arranged, alternate, or subopposite",
    k("leaf_margin", "entire dentate", "entire toothed_dentate"),
    k("leaf_arrangement", "spirally", "spiral"),
    k("leaf_phyllotaxis", "alternate subopposite", "alternate opposite"),
    "leaf | shape | crenate-lobed"
  ),
  C(
    "Inflorescences laxly paniculate, glomerate, capitate, or spicate cymes",
    k("inflorescence_type", "cymes", "cyme"),
    "inflorescence | shape"
  ),
  C(
    "Flowers usually 5-merous, bilaterally symmetrical, polygamous, usually male and hermaphrodite",
    n("flower_perianth_merism", "5", q = "usually"),
    k("flower_perianth_symmetry", "bilaterally_symmetrical", "zygomorphic"),
    solid("sex_type", "polygamous"),
    "flower | sex | male and hermaphrodite"
  ),
  C(
    "calyx obconical, bell-shaped or tubular, 4--5-toothed, usually persistent in fruit",
    calyx_shape,
    calyx_kept
  ),
  C(
    "corolla white, yellow, orange or reddish, salverform, subrotate, funnelform or subtubular, lobes 4--8",
    k(
      "flower_colour",
      "white yellow orange reddish",
      "white_cream yellow_orange red_brown"
    ),
    k(
      "flower_shape",
      "salverform subrotate funnelform subtubular",
      "salverform rotate funnelform tubulate"
    ),
    "corolla lobes | count"
  ),
  C(
    "stamen as many as corolla lobes, inserted on the corolla tube, alternating with the corolla lobes, filaments often hairy at base",
    "stamens | count",
    insertion,
    "filaments | indumentum"
  ),
  C(
    "anthers sagittate or hastate, shortly exserted",
    "anther | shape",
    exserted
  ),
  C(
    "ovary glabrous, 4-locular, with 1 ovule in each locule",
    "ovary | indumentum",
    "ovary | division | 4 chambers of 1 ovule (question 2)"
  ),
  C(
    "style terminal, dichotomous, of a simple column at base then dividing into 2 branches, which in turn fork to produce the 4 ultimate branches each bearing a capitate or clavate stigma",
    style_branches,
    stigma_shape
  ),
  C(
    "Fruit a 1--4-seeded drupe with bony endocarp and watery or glutinous mesocarp, or rarely without fleshy mesocarp and hence a nut surrounded by or seated on the persistent calyx",
    solid("fruit_type", "drupe", q = "usually"),
    solid("fruit_type", "nut", q = "rarely"),
    n("seeds_per_fruit", "1--4"),
    endocarp,
    "fruit | texture | mesocarp",
    calyx_kept
  ),
  C("Seeds without endosperm", "seed | description | endosperm")
)

cylindristachya <- taxon(
  "Cordia cylindristachya",
  "species",
  P(98),
  S("Key to Cordia species (lead)"),
  C(
    "Low, bushy, weedy or planted shrubs",
    k("plant_growth_form", "shrubs", "shrub"),
    solid("stem_growth_habit", "bushy")
  ),
  C(
    "Inflorescences unbranched spikes",
    k("inflorescence_type", "spikes", "spike")
  ),
  S("Key to Cordia species (annotation)"),
  C("Leaves scabrid", "leaf | surface"),
  C(
    "elliptic, 5--10 x 1.5--3 cm",
    k("leaf_shape", "elliptic", "elliptical"),
    lw("leaf", "5--10 x 1.5--3 cm")
  ),
  C(
    "base rounded-attenuate, margin dentate, apex acute",
    k("leaf_base_shape", "rounded attenuate", "rounded attenuate"),
    k("leaf_margin", "dentate", "toothed_dentate"),
    solid("leaf_apex_shape", "acute")
  ),
  C(
    "lateral veins 5--8 pairs, intercostal veins coarsely scalariform, distinct on both surfaces",
    veins,
    cross_veins
  ),
  C(
    "Flowers c. 1 cm across, white, crowded in a terminal spicate cyme, the distal flowers open first",
    v("flower_diameter", "c. 1 cm"),
    k("flower_colour", "white", "white_cream"),
    k("inflorescence_type", "terminal cyme", "terminal cyme"),
    "flower | phenology | opening order"
  ),
  C(
    "Fruit a fleshy drupe, yellowish and turning red when ripe",
    solid("fruit_type", "drupe"),
    solid("fruit_fleshiness", "fleshy"),
    solid("fruit_colour", "red"),
    "fruit | colour | unripe"
  ),
  C(
    "Native of tropical America. In Sabah and Sarawak, common weeds especially in open, rather damp, low lying areas.",
    "section | text | distribution and ecology"
  )
) |>
  mutate(
    notes = if_else(
      is.na(trait) | !is.na(notes),
      notes,
      not_native
    )
  )

dichotoma <- taxon(
  "Cordia dichotoma",
  "species",
  region = region,
  P(98),
  C(
    "Small tree to 13 m tall, 30 cm diameter",
    solid("plant_growth_form", "tree"),
    v("plant_height", "to 13 m"),
    v("stem_diameter", "to 30 cm", note = "Printed after the height; maximum.")
  ),
  C(
    "Bark smooth to vertically cracked, becoming thick and fissured on old trees",
    k("bark_texture", "smooth cracked fissured", "smooth furrowed")
  ),
  C(
    "Leaves membranous to coriaceous",
    k(
      "leaf_constitution",
      "membranous coriaceous",
      "membranous coriaceous"
    )
  ),
  C(
    "ovate or orbicular, 4--16 x 13--10 cm",
    k("leaf_shape", "ovate orbicular", "ovate orbicular"),
    v("leaf_length", "4--16 cm"),
    "leaf | size | width printed as 13--10 cm (question 1)"
  ),
  C(
    "base attenuate, acute, rounded or cordate",
    k(
      "leaf_base_shape",
      "attenuate acute rounded cordate",
      "attenuate acute rounded cordate"
    )
  ),
  C(
    "margin entire, wavy or obscurely dentate, apex acuminate",
    k("leaf_margin", "entire dentate", "entire toothed_dentate"),
    k("leaf_margin_posture", "wavy", "undulate"),
    solid("leaf_apex_shape", "acuminate")
  ),
  C(
    "midrib slightly raised or grooved on the upper leaf surface, lateral veins 3--6 pairs, intercostal veins transverse-reticulate",
    midrib,
    veins,
    cross_veins
  ),
  C(
    "petioles 1.5--4.5 cm long, slender or stout",
    v("petiole_length", "1.5--4.5 cm")
  ),
  C(
    "Inflorescences terminal, 4--11 cm long, forking repeatedly and bearing 10--many flowers",
    solid("inflorescence_type", "terminal"),
    v("inflorescence_length", "4--11 cm"),
    n("flowers_per_inflorescence", "10--many"),
    "inflorescence | branching"
  ),
  C(
    "Flowers male or bisexual, on separate trees",
    k("sex_type", "male bisexual_on_separate_trees", "androdioecious")
  ),
  C("pedicels articulate", "pedicel | description"),
  C(
    "calyx 4--8 mm long, opening by bursting irregularly at apex, not enlarged after anthesis",
    calyx_size,
    "calyx | description"
  ),
  C(
    "corolla white, cream or green, tube less than 1 cm long, with 4--6 spreading lobes, each up to 1 cm long and wide",
    k("flower_colour", "white cream green", "white_cream green"),
    v("flower_tube_length", "to 1 cm", note = less),
    n("flower_perianth_merism", "4--6", note = counted),
    v("flower_corolla_lobe_length", "to 1 cm"),
    v("flower_petal_width", "to 1 cm", em = lobe)
  ),
  C("stamens 4--6", n("flower_fertile_stamens_count", "4--6")),
  C("filaments 4--5 mm long", v("flower_filament_length", "4--5 mm")),
  C("anthers 2--3 mm", v("flower_anther_length", "2--3 mm")),
  C("ovary 4-locular", "ovary | division | 4 chambers (question 2)"),
  C("style 5--6 mm long", v("flower_style_length", "5--6 mm")),
  C("Fruits white", solid("fruit_colour", "white")),
  P(100),
  C(
    "pale green, pink, orange or yellow, ovoid, 1--2.5 x 0.5--1.5 cm",
    k(
      "fruit_colour",
      "green pink orange yellow",
      "green pink orange yellow"
    ),
    solid("fruit_shape", "ovoid"),
    lw("fruit", "1--2.5 x 0.5--1.5 cm")
  ),
  C(
    "persistent calyx shallowly cup-shaped, 0.4--1 cm deep, with a wavy rim",
    calyx_kept,
    calyx_size
  ),
  C(
    "mesocarp mucilagineous; endocarp stony",
    "fruit | texture | mesocarp",
    endocarp
  ),
  C("Seed 1 per fruit", n("seeds_per_fruit", "1"))
)

subcordata <- taxon(
  "Cordia subcordata",
  "species",
  region = region,
  P(100),
  C(
    "Small tree to 15 m tall, 30 cm diameter",
    solid("plant_growth_form", "tree"),
    v("plant_height", "to 15 m"),
    v("stem_diameter", "to 30 cm", note = "Printed after the height; maximum.")
  ),
  C(
    "crown dense, bushy, round",
    k("plant_canopy_form", "dense round", "dense-crowned rounded")
  ),
  C(
    "Bark brown or grey, shallowly fissured and flaky",
    k("bark_colour", "brown grey", "brown grey"),
    k("bark_texture", "fissured flaky", "furrowed flaky")
  ),
  C(
    "Leaves membranous to thin-coriaceous",
    k(
      "leaf_constitution",
      "membranous thin-coriaceous",
      "membranous coriaceous"
    )
  ),
  C(
    "upper surface sparsely tomentose, in older leaves frequently dotted with groups of mineralized epidermal cells",
    k("leaf_hairs_adult_leaves", "tomentose", "hairy", em = upper),
    "leaf | surface | mineralised cells"
  ),
  C(
    "lower surface more or less villulose or tomentulose along the midrib and lateral veins",
    k(
      "leaf_hairs_adult_leaves",
      "villulose tomentulose",
      "hairy",
      em = "lower surface, midrib and lateral veins"
    )
  ),
  C(
    "broadly ovate-elliptic, 6--20 x 5--15 cm",
    k(
      "leaf_shape",
      "broadly_ovate-elliptic",
      "widely_ovate widely_elliptical"
    ),
    lw("leaf", "6--20 x 5--15 cm")
  ),
  C(
    "base acute, rounded or subcordate, occasionally asymmetric",
    k(
      "leaf_base_shape",
      "acute rounded subcordate",
      "acute rounded cordate",
      q = "usually"
    ),
    k("leaf_base_shape", "asymmetric", "oblique", q = "occasionally")
  ),
  C("margin entire", solid("leaf_margin", "entire")),
  C(
    "apex acute to acuminate with a sharp point",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "midrib slightly raised below, lateral veins 4--5 pairs, intercostal veins reticulate, fine and distinct on the lower leaf surface",
    midrib,
    veins,
    cross_veins
  ),
  C("petioles 2--6 cm long", v("petiole_length", "2--6 cm")),
  C(
    "Inflorescences terminal, laxly cymose, 3--5 cm long, 1--4-times forked, 5--20-flowered, often displaced to pseudoterminal position opposing the leaves",
    k("inflorescence_type", "terminal cymose", "terminal cyme"),
    v("inflorescence_length", "3--5 cm"),
    n("flowers_per_inflorescence", "5--20"),
    "inflorescence | branching",
    "inflorescence | arrangement"
  ),
  C("Flowers: pedicels 2--10 mm long", v("pedicel_length", "2--10 mm")),
  C(
    "calyx tubular, 10--20 mm long, 4--8 mm diameter, shallowly 3-lobed, glabrous or sparingly strigose, enlarged after anthesis",
    calyx_shape,
    calyx_size,
    "calyx | indumentum",
    calyx_kept
  ),
  C(
    "corolla trumpet-shaped, orange, tube 3--5 cm long, with 5--7 spreading rounded lobes of 2--3.5 cm across",
    k("flower_shape", "trumpet-shaped", "funnelform"),
    k("flower_colour", "orange", "yellow_orange"),
    v("flower_tube_length", "3--5 cm"),
    n("flower_perianth_merism", "5--7", note = counted),
    v("flower_petal_width", "2--3.5 cm", em = lobe),
    "corolla lobes | shape"
  ),
  C(
    "filaments attached above the middle of the flaring corolla tube",
    insertion
  ),
  C("anthers 2--3.5 mm long", v("flower_anther_length", "2--3.5 mm")),
  C("ovary 4-locular", "ovary | division | 4 chambers (question 2)"),
  C("style 2--3 cm long", v("flower_style_length", "2--3 cm")),
  C(
    "Fruit a nut, ovoid, obovoid or subglobose, 2--3 x 1.5--2.5 cm",
    solid("fruit_type", "nut"),
    k("fruit_shape", "ovoid obovoid subglobose", "ovoid obovoid globoid"),
    lw("fruit", "2--3 x 1.5--2.5 cm")
  ),
  C(
    "completely and tightly enclosed by the enlarged tin-walled persistent calyx",
    "fruit | description | enclosed by the calyx"
  ),
  C(
    "green ripening yellow",
    solid("fruit_colour", "yellow"),
    "fruit | colour | unripe"
  ),
  C(
    "mesocarp firm, corky, dry at maturity",
    solid("fruit_constitution", "corky", em = "mesocarp"),
    solid("fruit_fleshiness", "dry")
  ),
  C(
    "endocarp bony, angular, much ridged and roughened, containing 4 fertile cavities and a central sterile one, usually only two 1-seeded locules developing",
    endocarp,
    "fruit | division | chambers"
  ),
  S("Ecology"),
  C(
    "the fruits are dispersed by ocean currents",
    currents("ocean_currents")
  )
)

ehretia <- taxon(
  "Ehretia",
  "genus",
  P(101),
  C(
    "Trees or erect or rarely scandent shrubs",
    k("plant_growth_form", "trees shrubs", "tree shrub", q = "usually"),
    k("plant_growth_form", "scandent", "climber", q = "rarely"),
    "shrub | description | erect"
  ),
  C(
    "Leaves spirally arranged, usually distinctly stalked",
    k("leaf_arrangement", "spirally", "spiral"),
    k("leaf_petiole_presence", "stalked", "petiole_present", q = "usually")
  ),
  C(
    "Flowers mostly in axillary or terminal, many-flowered cymes, corymbs, or panicles, bisexual",
    k(
      "inflorescence_type",
      "axillary terminal cymes corymbs panicles",
      "axillary terminal cyme corymb panicle",
      q = "mostly"
    ),
    solid("flower_structural_sex_type", "bisexual")
  ),
  C(
    "calyx small, deeply divided into 5 segments, not enclosing the corolla in bud, persistent",
    "calyx lobes | count",
    calyx_kept
  ),
  C(
    "corolla white or yellowish, tube bell-shaped or elongate, lobes obtuse, spreading or recurved",
    k("flower_colour", "white yellowish", "white_cream yellow_orange"),
    tube_shape,
    "corolla lobes | shape"
  ),
  C(
    "stamens inserted on corolla tube, exserted, filaments filiform, anthers ovoid or ellipsoid",
    insertion,
    exserted,
    "filaments | shape",
    "anther | shape"
  ),
  C(
    "ovary entire, 4-ovulate, style terminal, divided into 2 branches above the midpoint, stigmas capitate or elongate",
    "ovary | description | 4 ovules",
    style_branches,
    stigma_shape
  ),
  C(
    "Fruit a drupe, subglobose, at maturity breaking apart into 2-seeded or 1-seeded pyrenes",
    solid("fruit_type", "drupe"),
    k("fruit_shape", "subglobose", "globoid"),
    "fruit | division"
  )
)

timorensis <- taxon(
  "Ehretia timorensis",
  "species",
  region = region,
  P(101),
  C(
    "Small tree to 10 m tall",
    solid("plant_growth_form", "tree"),
    v("plant_height", "to 10 m")
  ),
  C(
    "Bark smooth, whitish grey",
    solid("bark_texture", "smooth"),
    k("bark_colour", "whitish grey", "white grey")
  ),
  C(
    "Twigs pubescent or glabrous",
    k("stem_hairs", "pubescent glabrous", "hairy glabrous")
  ),
  C(
    "Leaves thin-coriaceous, glabrous, drying dark brown to black, lower surface paler",
    k("leaf_constitution", "thin-coriaceous", "coriaceous"),
    solid("leaf_hairs_adult_leaves", "glabrous"),
    "leaf | colour | dried"
  ),
  C(
    "ovate to elliptic, 7--14 x 3--5 cm",
    k("leaf_shape", "ovate elliptic", "ovate elliptical"),
    lw("leaf", "7--14 x 3--5 cm")
  ),
  C(
    "base slightly cuneate, or sometime rounded or subcordate",
    solid("leaf_base_shape", "cuneate", q = "usually"),
    k(
      "leaf_base_shape",
      "rounded subcordate",
      "rounded cordate",
      q = "sometimes"
    )
  ),
  C(
    "margin entire, apex shortly acuminate",
    solid("leaf_margin", "entire"),
    solid("leaf_apex_shape", "acuminate")
  ),
  C(
    "midrib slightly grooved on the upper leaf surface, lateral veins 5--9 pairs, rather straight, ascending, intercoastal veins laxly reticulate",
    midrib,
    veins,
    cross_veins
  ),
  C("petioles 10--17 mm long", v("petiole_length", "10--17 mm")),
  C(
    "Inflorescences much-branched, bearing many flowers, axillary and terminal, 5--11 cm long",
    k("inflorescence_type", "axillary terminal", "axillary terminal"),
    v("inflorescence_length", "5--11 cm"),
    "inflorescence | branching"
  ),
  C(
    "Flowers small, numerous, sessile or subsessile",
    "flower | description | small, many, almost without stalk"
  ),
  C(
    "calyx 1--2 mm long, with 5 small triangular lobes",
    calyx_size,
    "calyx lobes | shape"
  ),
  C(
    "corolla white, subrotate, tube 7--15 mm long",
    k("flower_colour", "white", "white_cream"),
    k("flower_shape", "subrotate", "rotate"),
    v("flower_tube_length", "7--15 mm")
  ),
  C("lobes 2--3 mm", v("flower_corolla_lobe_length", "2--3 mm")),
  P(103),
  C("long, recurved", "corolla lobes | arrangement"),
  C(
    "filaments attached at 0.5--1 mm above the base of corolla tube",
    insertion
  ),
  C("anthers 0.5--0.7 mm long", v("flower_anther_length", "0.5--0.7 mm")),
  C("style 2--3 mm long", v("flower_style_length", "2--3 mm")),
  C(
    "Fruits globose, smooth, 3--4 mm diameter, ripening yellow or orange",
    k("fruit_shape", "globose", "globoid"),
    solid("fruit_surface_texture", "smooth"),
    v("fruit_width", "3--4 mm"),
    k("fruit_colour", "yellow orange", "yellow orange")
  ),
  C(
    "pericarp thin; endocarp breaking up at maturity into 4 separate single-seeded parts",
    "fruit | texture | fruit wall",
    "fruit | division"
  ),
  C("persistent calyx much shorter than the fruit", calyx_kept)
)

pteleocarpa <- taxon(
  "Pteleocarpa",
  "genus",
  P(103),
  C("Trees", k("plant_growth_form", "trees", "tree")),
  C(
    "Leaves spirally arranged, stalked",
    k("leaf_arrangement", "spirally", "spiral"),
    k("leaf_petiole_presence", "stalked", "petiole_present")
  ),
  C(
    "Inflorescences terminal, many-flowered panicles",
    k("inflorescence_type", "terminal panicles", "terminal panicle")
  ),
  C("Flowers: calyx tubular, deeply 5-lobed", calyx_shape),
  C(
    "corolla tube short, 5-lobed",
    n("flower_perianth_merism", "5", note = counted),
    "corolla tube | size"
  ),
  C(
    "stamens 5, exserted from the corolla throat",
    n("flower_fertile_stamens_count", "5"),
    exserted
  ),
  C(
    "ovary thick-stalked, 2-locular, style divided into 2 almost from its base, ovules 1 per locule",
    n(
      "flower_structural_carpels_count",
      "2",
      note = "Ovary locules scored as carpels (one locule per carpel)."
    ),
    n("flower_ovules_per_functional_carpel_count", "1"),
    "ovary | description | stalked",
    style_branches
  ),
  C("Fruit a samara", solid("fruit_type", "samara"))
)

lamponga <- taxon(
  "Pteleocarpa lamponga",
  "species",
  region = region,
  P(103),
  C(
    "Tree to 37 m tall, 50 cm diameter",
    solid("plant_growth_form", "tree"),
    v("plant_height", "to 37 m"),
    v("stem_diameter", "to 50 cm", note = "Printed after the height; maximum.")
  ),
  C("crown bushy; bole straight", "crown | shape", "trunk | shape"),
  C(
    "Bark smooth to shallowly fissured",
    k("bark_texture", "smooth fissured", "smooth furrowed")
  ),
  C(
    "inner bark pale brown or pale orange, laminated",
    "inner bark | colour",
    "inner bark | texture"
  ),
  C("Sapwood pale yellow-brown", "sapwood | colour"),
  C(
    "Leaves membranous to thin-coriaceous, glabrous, withering yellow before shedding",
    k(
      "leaf_constitution",
      "membranous thin-coriaceous",
      "membranous coriaceous"
    ),
    solid("leaf_hairs_adult_leaves", "glabrous"),
    "leaf | colour | withering leaves"
  ),
  C(
    "obovate-elliptic, 3--14 x 1--6 cm",
    k("leaf_shape", "obovate-elliptic", "obovate elliptical"),
    lw("leaf", "3--14 x 1--6 cm")
  ),
  C(
    "base attenuate, margin entire, apex acuminate",
    solid("leaf_base_shape", "attenuate"),
    solid("leaf_margin", "entire"),
    solid("leaf_apex_shape", "acuminate")
  ),
  C(
    "midrib prominent on both sides of the leaf, lateral veins 4--7 pairs, fine, fading toward the margin, intercostal veins finely reticulate",
    midrib,
    veins,
    cross_veins
  ),
  C(
    "Inflorescences terminal, many-branched, many-flowered, to 7 cm long",
    solid("inflorescence_type", "terminal"),
    v("inflorescence_length", "to 7 cm"),
    "inflorescence | branching"
  ),
  C(
    "Flowers bright yellow",
    k("flower_colour", "yellow", "yellow_orange")
  ),
  C("pedicels c. 5 mm long", v("pedicel_length", "c. 5 mm")),
  C(
    "sepals 5, c. 2 mm long, imbricate",
    v("flower_sepal_length", "c. 2 mm"),
    "sepals | arrangement"
  ),
  C(
    "corolla tube c. 2 mm long, corolla lobes 5, 3--6 mm long",
    v("flower_tube_length", "c. 2 mm"),
    n("flower_perianth_merism", "5", note = counted),
    v("flower_corolla_lobe_length", "3--6 mm")
  ),
  C(
    "stamens 5, exserted from the mouth of corolla",
    n("flower_fertile_stamens_count", "5"),
    exserted
  ),
  P(105),
  C("tube", exserted),
  C(
    "ovary c. 3 mm long, stipe c. 1 mm",
    v("flower_ovary_length", "c. 3 mm"),
    "ovary | size | stalk"
  ),
  C(
    "styles 2, c. 0.5--1 mm long",
    v("flower_style_length", "0.5--1 mm"),
    "style | count"
  ),
  C(
    "ovules 1 per locule",
    n("flower_ovules_per_functional_carpel_count", "1")
  ),
  C(
    "Fruits flat, winged, broadly elliptic to orbicular, c. 5.5 x 5 cm",
    k("fruit_shape", "flat", "flattened"),
    k("dispersal_appendage", "winged", "wings"),
    lw("fruit", "c. 5.5 x 5 cm"),
    "fruit | shape | outline"
  ),
  C(
    "pale green or yellowish, ripening pink to light red",
    k("fruit_colour", "pink red", "pink red"),
    "fruit | colour | unripe"
  ),
  C(
    "Seed 1 per fruit, elongate",
    n("seeds_per_fruit", "1"),
    "seed | shape"
  ),
  S("Ecology"),
  C(
    "The winged fruits are dispersed by wind",
    solid("dispersers", "wind"),
    k("dispersal_syndrome", "dispersed_by_wind", "anemochory")
  )
)

own <- bind_rows(
  family,
  trigonotis,
  heliotropium,
  cynoglossum,
  argusia,
  argentea,
  cordia,
  cylindristachya,
  dichotoma,
  subcordata,
  ehretia,
  timorensis,
  pteleocarpa,
  lamponga
)
only_annotated <- paste(
  "Annotated only in the key to genera (p. %s), no detailed treatment; only",
  "the habit is scored, at genus rank. Species named there: %s."
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = case_when(
      block %in% c("Trigonotis", "Heliotropium", "Cynoglossum") ~
        "key annotation",
      block == "Cordia cylindristachya" ~ "described in key",
      .default = "accepted"
    ),
    flag = case_when(
      block == "Trigonotis" ~ sprintf(only_annotated, "94", "T. borneensis"),
      block == "Heliotropium" ~ sprintf(only_annotated, "94", "H. indicum"),
      block == "Cynoglossum" ~ sprintf(
        only_annotated,
        "94--95",
        "C. lanceolatum"
      ),
      block == "Cordia cylindristachya" ~ paste(
        "Described only in the key to Cordia species (p. 98); its key lead and",
        "the text after the name are scored. Introduced weed from tropical",
        "America: no population region."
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
