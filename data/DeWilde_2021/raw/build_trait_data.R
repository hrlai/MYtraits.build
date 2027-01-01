# DeWilde_2021: Cornaceae, Flora of Peninsular Malaysia ser. II vol. 8,
# pp. 143-168.
#
# Input:   the clauses typed below from the text layer of Cornaceae.pdf
#          (inst/extdata/myflora/FPM/, checked against page renders);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/DeWilde_2021/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "DeWilde_2021"
page_offset <- 131L # printed page minus pdf page
region <- "Peninsular Malaysia"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
lobe <- "calyx lobe"
months <- function(trait, m) {
  x <- str_flatten(if_else(1:12 %in% m, "y", "n"))
  k(trait, x, x, note = "Months as printed.")
}
ripe <- "Ripe colour."
fleshy <- k("fruit_fleshiness", "juicy", "fleshy")
glabrescent <- "twigs | indumentum | glabrescent"
stamens_as_petals <- "stamens | count | relative to petals"
corolla_bud <- "corolla | size | corolla in bud"
limb <- "calyx | size | limb"

family <- taxon(
  "Cornaceae",
  "family",
  P(143),
  C(
    "Trees or shrubs (rarely rhizomatous herbs), rarely scandent",
    k("plant_growth_form", "trees shrubs", "tree shrub", q = "usually"),
    k("plant_growth_form", "herbs scandent", "herb climber", q = "rarely")
  ),
  C(
    "Leaves exstipulate",
    k("leaf_stipule_presence", "exstipulate", "stipule_absent")
  ),
  C("simple", k("leaf_compoundness")),
  C(
    "alternate (Alangium) or opposite (Cornus)",
    k("leaf_phyllotaxis")
  ),
  C(
    "petiolate",
    k("leaf_petiole_presence", "petiolate", "petiole_present")
  ),
  C(
    "lamina entire (rarely lobed)",
    k("leaf_lobation", "entire", "unlobed", q = "usually"),
    k("leaf_lobation", "lobed", "lobed", q = "rarely")
  ),
  C("margin entire", k("leaf_margin")),
  C("pinnately or palmately veined", "leaf | venation"),
  C(
    "hairs simple (branched) or 2-armed (Cornus)",
    "plant | indumentum | hair type"
  ),
  C(
    "Inflorescences terminal or lateral",
    k("inflorescence_type", "terminal", "terminal"),
    "inflorescence | arrangement | lateral has no level"
  ),
  C(
    "(thyrsoid) panicles of cymes, rarely in umbels or heads",
    k("inflorescence_type", "panicles", "panicle", q = "usually"),
    k("inflorescence_type", "umbels heads", "umbel head", q = "rarely")
  ),
  C(
    "Flowers small (Cornus), bisexual (rarely dioecious)",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    "flower | size"
  ),
  C("regular", k("flower_perianth_symmetry")),
  C(
    "(4--)5 or 6(--9)-merous",
    n("flower_perianth_merism", "(4--)5--6(--9)")
  ),
  C(
    "calyx adnate to inferior ovary, campanulate, smooth or ribbed, limb 4--10-dentate or -lobed (entire)",
    "calyx | shape",
    "calyx | division"
  ),
  C(
    "petals free, alternate with calyx lobes, valvate",
    petal_fusion("free", "free"),
    "petals | arrangement | aestivation"
  ),
  C(
    "stamens 4 or more (many), in one whorl, alternating with petals",
    n("flower_androecium_structural_whorls_count", "1"),
    "stamens | count"
  ),
  C(
    "filaments free (short connate), filiform or broader",
    filament_fusion("free", "free"),
    "filaments | shape"
  ),
  C(
    "anthers 2-locular, dehiscing lengthwise, basifixed or dorsifixed",
    k(
      "flower_anther_dehiscence",
      "dehiscing lengthwise",
      "longitudinal_slit"
    ),
    k(
      "flower_anther_attachment",
      "basifixed dorsifixed",
      "basifixed dorsifixed"
    )
  ),
  C(
    "nectary pulvinate, around base of style",
    "nectary | description"
  ),
  C(
    "ovary inferior, locules 1 or 2(or 4)",
    k("flower_ovary_position", "inferior", "inferior"),
    "ovary | count | locules; placentation apical, so not scored as carpels"
  ),
  C("style 1, filiform or broader", "style | shape"),
  C(
    "stigma capitate, conical or truncate or deeply 2-lobed",
    "stigma | shape"
  ),
  C(
    "ovules 1 in each locule, apical, pendulous",
    n("flower_ovules_per_functional_carpel_count", "1"),
    k("flower_gynoecium_placentation", "apical", "apical")
  ),
  C(
    "Fruit a drupe, (sub)globose or ellipsoid",
    k("fruit_type"),
    k("fruit_shape", "subglobose ellipsoid", "globoid ellipsoid")
  ),
  C(
    "endocarp (stone) smooth or ribbed, locules 1 or 2 (or 4) with 1 or 2 seed(s) per locule",
    "fruit | texture | endocarp",
    "seed | count | per locule"
  ),
  C(
    "Seeds oblong, endosperm carnose, cotyledons leaf-like, radicle terete",
    "seed | shape | oblong has no level",
    "seed | description | embryo and endosperm"
  )
)

alangium <- taxon(
  "Alangium",
  "genus",
  P(144),
  C(
    "Low or medium trees, (scandent) shrubs, or lianas",
    k(
      "plant_growth_form",
      "trees shrubs lianas",
      "tree shrub climber_woody"
    )
  ),
  C(
    "buttresses and/or stilt roots sometimes present",
    k("stem_base_form", "buttresses", "buttressed", q = "sometimes"),
    k("root_system_type", "stilt roots", "stilt_roots", q = "sometimes")
  ),
  C(
    "twigs usually hairy towards apex, hairs simple or stellate",
    "twigs | indumentum | towards apex"
  ),
  C(
    "sometimes spiny",
    k("plant_physical_defence_structures", q = "sometimes")
  ),
  C("Leaves alternate", k("leaf_phyllotaxis")),
  C(
    "petiole often at both ends joint-like drying (sect. Marlea)",
    "petiole | shape | joint-like when dry"
  ),
  C("lamina simple", k("leaf_compoundness")),
  C("rarely more-or-less lobed", "leaf | division | hedged"),
  C("margin entire", k("leaf_margin")),
  C(
    "venation completely pinnate or 3--5(--7)-veined from the base",
    "leaf | venation"
  ),
  C("domatia sometimes present", "leaf | presence | domatia"),
  C(
    "Inflorescences axillary, essentially cymose, either a single peduncled cyme, or compound, without or with a terminal bud, with 1 or 2 short peduncles",
    k("inflorescence_type", "axillary cymose", "axillary cyme"),
    "inflorescence | description | terminal bud and peduncles"
  ),
  C("bracts small, sometimes caducous or absent", "bracts | size"),
  C("Flowers fragrant", k("flower_scent_production")),
  C(
    "(4--)5 or 6(--9)-merous",
    n("flower_perianth_merism", "(4--)5--6(--9)")
  ),
  C("regular", k("flower_perianth_symmetry")),
  C(
    "bisexual (but A. grisolleoides Capuron dioecious, Madagascar)",
    k("flower_structural_sex_type")
  ),
  C("pedicel articulate at apex", "pedicel | shape | articulate"),
  P(145),
  C(
    "calyx infundibuliform, comprising (enclosing) the somewhat tapering inferior ovary, at apex confluent with free calyx limb with margin truncate or 4--10-lobed",
    k("flower_ovary_position", "inferior", "inferior"),
    "calyx | shape",
    "calyx | division"
  ),
  C(
    "petals white or creamy white (dark yellow or orange, not in Malesia)",
    k("flower_colour", "white creamy", "white_cream")
  ),
  C(
    "4--10, linear, valvate, becoming recurved",
    petal_shape("linear"),
    "petals | count | 4-10; the merous number is scored",
    "petals | arrangement | recurved"
  ),
  C(
    "free or coherent at base",
    petal_fusion("free coherent", "free connate")
  ),
  C(
    "stamens equal in number to petals or 2--4 times as many as petals, (shorter or) nearly as long as petals, in one whorl",
    n("flower_androecium_structural_whorls_count", "1"),
    stamens_as_petals,
    "stamens | size"
  ),
  C(
    "filaments straight or geniculate, free or slightly connate at base, usually more-or-less hairy inside",
    filament_fusion("free connate", "free connate"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anthers basifixed, 2-locular, linear, opening lengthwise",
    k("flower_anther_attachment"),
    k("flower_anther_dehiscence", "opening lengthwise", "longitudinal_slit"),
    "anthers | shape"
  ),
  C("connective glabrous or hairy", "anthers | indumentum | connective"),
  C(
    "nectary intrastaminal, or angular ring-shape",
    "nectary | description"
  ),
  C(
    "ovary inferior, 1(--2)-locular, each locule with 1 apical pendulous ovule",
    k("flower_ovary_position", "inferior", "inferior"),
    k("flower_gynoecium_placentation", "apical", "apical"),
    n("flower_ovules_per_functional_carpel_count", "1"),
    "ovary | count | locules; placentation apical, so not scored as carpels"
  ),
  C(
    "style single, usually nearly as long as petals",
    "style | size | relative to petals"
  ),
  C(
    "stigma capitate and lobed, or conical, with 4 longitudinal stigmatic bands, or 2-armed",
    "stigma | shape"
  ),
  C(
    "Drupe ripening yellow, red, blue or purple",
    k("fruit_type"),
    k("fruit_colour", note = ripe)
  ),
  C(
    "with remnants of calyx and nectary at apex",
    "calyx | persistence"
  ),
  C(
    "ovoid, ellipsoid, or more-or-less fusiform",
    k("fruit_shape", "ovoid ellipsoid", "ovoid ellipsoid")
  ),
  C("flattened or not", "fruit | shape | flattened or not"),
  C(
    "often with longitudinal grooves or ribs",
    k(
      "fruit_surface_texture",
      "grooves ribs",
      "grooved ribbed",
      q = "often"
    )
  ),
  C("1- or 2-seeded", n("seeds_per_fruit", "1--2")),
  C("endocarp stony", "fruit | texture | endocarp"),
  C(
    "Seed: embryo nearly as long as the seed, cotyledons foliaceous, radicle straight; endosperm copious, oily",
    "seed | description | embryo and endosperm"
  )
)

ebenaceum <- taxon(
  "Alangium ebenaceum var. ebenaceum",
  "variety",
  region = region,
  P(147),
  C(
    "Tree 2.5--20 m tall",
    k("plant_growth_form"),
    v("plant_height", "2.5--20 m")
  ),
  C(
    "bole sometimes with stilt-roots or buttresses",
    k("stem_base_form", "buttresses", "buttressed", q = "sometimes"),
    k("root_system_type", "stilt roots", "stilt_roots", q = "sometimes")
  ),
  C("Bark brown, smooth", k("bark_colour"), k("bark_texture")),
  C(
    "Twigs (blackish) brown, 3--5 mm in diameter, at apex (including leaf bud) early glabrescent from minute greyish hairs less than 0.1 mm long",
    "twigs | colour",
    "twigs | size",
    glabrescent
  ),
  C("petiole 1--2(--2.5) cm long", v("petiole_length", "1--2(--2.5) cm")),
  C(
    "lamina drying (green-)brown above, usually purplish brown below",
    "leaf | colour | dried state"
  ),
  C("glabrous", k("leaf_hairs_adult_leaves")),
  C("(sub)coriaceous", k("leaf_constitution", "subcoriaceous", "coriaceous")),
  C(
    "elliptic-oblong, 15--28 x 3--9 cm",
    k("leaf_shape"),
    lw("leaf", "15--28 x 3--9 cm")
  ),
  C(
    "base almost symmetric, rounded or short (long) cuneate",
    k("leaf_base_shape", "rounded cuneate", "rounded cuneate")
  ),
  C(
    "apex acute-acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "veins pinnate, (8--)10--15 per side, (sub)loop-veined; tertiary venation thin, reticulate-scalariform",
    "lateral veins | count",
    "leaf | venation"
  ),
  C(
    "Inflorescences glabrous (early glabrescent from minute hairs less than 0.1 mm long)",
    "inflorescence | indumentum"
  ),
  C(
    "simple or of 2 main branches (peduncles) from the leaf axil, each (5--)10--20-flowered",
    k("inflorescence_type", "leaf axil", "axillary"),
    "inflorescence | count | flowers per main branch"
  ),
  C(
    "peduncle(s) 10(--15) mm long",
    v("inflorescence_peduncle_length", "10(--15) mm")
  ),
  C("Flowers (minutely) densely hairy", "flower | indumentum"),
  C("pedicel to 5 mm long", v("pedicel_length", "to 5 mm")),
  C(
    "corolla in bud minutely greyish hairy, (10--)12--16 mm long, base not swollen, apex frequently narrowed, acute",
    corolla_bud
  ),
  C(
    "ovary and calyx 2--5 mm long, faintly ribbed or not ribbed",
    "ovary | size | with calyx"
  ),
  C(
    "limb broadly cup-shaped or saucer-shaped, spreading, 1.5--3 mm long, at margin 3.5--5 mm wide, entire or faintly lobed",
    limb,
    "calyx | shape"
  ),
  C(
    "petals white, 5 (or 6)",
    k("flower_colour"),
    n("flower_perianth_merism", "5(--6)")
  ),
  C(
    "inside minutely hairy, except narrowed apex, 12--15 mm long",
    v("flower_petal_length", "12--15 mm"),
    "petals | indumentum"
  ),
  C(
    "stamens 5 (or 6)",
    n("flower_fertile_stamens_count", "5(--6)")
  ),
  C(
    "filament 3--5 mm long, broadened, inside near apex swollen and hairy (hairs c. 0.4 mm long)",
    v("flower_filament_length", "3--5 mm"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anther 9--11 mm long, connective glabrous",
    v("flower_anther_length", "9--11 mm"),
    "anthers | indumentum | connective"
  ),
  C(
    "style appressed hairy, 6--9 mm long",
    v("flower_style_length", "6--9 mm"),
    "style | indumentum"
  ),
  C("stigma narrowly conical", "stigma | shape"),
  C(
    "Fruit 1 or 2 per infructescence",
    "infructescence | count | fruits"
  ),
  C("glabrous", k("fruit_surface_hairs")),
  C(
    "ripening pinkish red or purplish black",
    k("fruit_colour", note = ripe)
  ),
  C("fleshy layer translucent juicy and sour", k("fruit_fleshiness")),
  C(
    "broadly ovoid-ellipsoid, (15--)20--30 mm long",
    k("fruit_shape"),
    v("fruit_length", "(15--)20--30 mm")
  ),
  C(
    "smooth or with 10 low ribs",
    k("fruit_surface_texture", "smooth ribs", "smooth ribbed")
  ),
  C(
    "calyx remnant truncate, 2--4 mm long, 3.5--5 mm wide",
    "calyx | persistence"
  )
)

frutescens <- taxon(
  "Alangium frutescens var. frutescens",
  "variety",
  region = region,
  P(148),
  C(
    "Shrub-like climber or liana to 10(--40) m long",
    k("plant_growth_form", "liana", "climber_woody"),
    v(
      "plant_height_climbing_plant",
      "to 10 m",
      q = "usually",
      note = "Printed as length of the climbing plant."
    ),
    v(
      "plant_height_climbing_plant",
      "to 40 m",
      q = "extreme_range",
      note = "Printed as length of the climbing plant."
    )
  ),
  C(
    "not spiny",
    k("plant_physical_defence_structures", "not spiny", "absent")
  ),
  C(
    "sometimes deciduous or evergreen",
    k("leaf_phenology", q = "sometimes")
  ),
  C(
    "Twigs 2--4 mm in diameter, often scattered lenticellate, glabrescent from hairs 0.1--0.2 mm long",
    "twigs | size",
    "twigs | surface | lenticellate",
    glabrescent
  ),
  C("petiole 0.7--1.5 cm long", v("petiole_length", "0.7--1.5 cm")),
  C(
    "lamina (sub)glabrous",
    k("leaf_hairs_adult_leaves", "subglabrous", "glabrous")
  ),
  C(
    "elliptic or (ob)ovate, 5--15 x 3--6 cm",
    k(
      "leaf_shape",
      "elliptic ovate obovate",
      "elliptical ovate obovate"
    ),
    lw("leaf", "5--15 x 3--6 cm")
  ),
  P(149),
  C(
    "base (broadly) rounded, not or slightly asymmetric",
    k("leaf_base_shape", "rounded", "rounded")
  ),
  C("apex acuminate", k("leaf_apex_shape")),
  C(
    "veins 3-plinerved at base, reaching to (halfway or) two thirds, lateral veins 2--3 per side, intercostal venation reticulate",
    "leaf | venation | plinerved at base",
    "lateral veins | count"
  ),
  C("domatia present", "leaf | presence | domatia"),
  C(
    "Inflorescences compound, subsessile or to 8 mm peduncled",
    v("inflorescence_peduncle_length", "to 8 mm"),
    "inflorescence | shape | compound"
  ),
  C(
    "usually axillary to extant foliage leaves",
    k("inflorescence_type", q = "usually")
  ),
  C("hairy or glabrescent", "inflorescence | indumentum"),
  C(
    "(1--)several-flowered, terminal bud of the compound inflorescence remaining dormant",
    "inflorescence | count | flowers",
    "inflorescence | description | terminal bud"
  ),
  C("pedicel 3--8 mm long", v("pedicel_length", "3--8 mm")),
  C("bracteole subapical, minute", "bracteoles | size"),
  C("corolla in bud 15--18 mm long", corolla_bud),
  C(
    "ovary and calyx (2--)3 mm long, hairs c. 0.1 mm long",
    "ovary | size | with calyx"
  ),
  C(
    "limb short, c. 3 mm wide, lobes 6, blunt, c. 0.5 mm long",
    v("flower_sepal_length", "c. 0.5 mm", em = lobe),
    limb,
    "calyx | division"
  ),
  C(
    "petals (5 or) 6, outside finely hairy, 15--18(--20) mm long",
    n("flower_perianth_merism", "(5--)6"),
    v("flower_petal_length", "15--18(--20) mm"),
    "petals | indumentum"
  ),
  C(
    "stamens 10--15, shorter or as long as petals",
    n("flower_fertile_stamens_count", "10--15"),
    v("flower_stamen_length", "7--11 mm")
  ),
  C(
    "filament c. 10 mm long, straight, slender, with a warty knob at one third to halfway from the base, finely hairy on knob and below",
    v("flower_filament_length", "c. 10 mm"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C("anther c. 5 mm long", v("flower_anther_length", "c. 5 mm")),
  C(
    "style glabrous, about as long as petals",
    "style | size | relative to petals"
  ),
  C("stigma small, capitate, 1--2 mm wide", "stigma | shape"),
  C(
    "Fruit 1--3 per infructescence",
    "infructescence | count | fruits"
  ),
  C("ripening red", k("fruit_colour", note = ripe)),
  C(
    "broadly ellipsoid, 10--15 mm long",
    k("fruit_shape"),
    v("fruit_length", "10--15 mm")
  ),
  C("finely ribbed", k("fruit_surface_texture")),
  C("greyish hairy", k("fruit_surface_hairs")),
  C("calyx remnant minute", "calyx | persistence")
)

griffithii <- taxon(
  "Alangium griffithii",
  "species",
  region = region,
  P(150),
  C(
    "Tree, sometimes leaning, 6--18(--25) m tall",
    k("plant_growth_form"),
    v("plant_height", "6--18(--25) m")
  ),
  C(
    "bole sometimes fluted",
    k("stem_base_form", q = "sometimes")
  ),
  C(
    "Bark greyish, brown or blackish, thin, smooth",
    k("bark_colour"),
    k("bark_texture"),
    "bark | size | thin"
  ),
  C(
    "Twigs brown-black, densely fine hairy, glabrescent, 2--5 mm diameter",
    "twigs | colour",
    "twigs | size",
    glabrescent
  ),
  C(
    "thorns absent",
    k("plant_physical_defence_structures", "thorns absent", "absent")
  ),
  C(
    "petiole, pubescent, 0.6--1.2 cm long",
    v("petiole_length", "0.6--1.2 cm"),
    "petiole | indumentum"
  ),
  C(
    "lamina sparsely (densely) hairy, especially on veins",
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C(
    "(narrowly) elliptic or ovate-oblong, 8--18 x 4--8 cm",
    k("leaf_shape", "elliptic ovate oblong", "elliptical ovate oblong"),
    lw("leaf", "8--18 x 4--8 cm")
  ),
  C(
    "base short-cuneate or rounded, conspicuously asymmetric",
    k("leaf_base_shape")
  ),
  C(
    "apex acute-acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "3--5-plinerved at base; lateral veins 3--5 per side; intercostal venation fine, scalariform",
    "leaf | venation | plinerved at base",
    "lateral veins | count"
  ),
  C(
    "Inflorescences (densely) short-hairy, simple, rather compact, sub-dichasially 3(--5)-branched",
    "inflorescence | indumentum",
    "inflorescence | shape | dichasially branched"
  ),
  C(
    "densely (10--)20--40(--60)-flowered",
    n("flowers_per_inflorescence", "(10--)20--40(--60)")
  ),
  C("bracts and bracteoles small, caducous", "bracts | size"),
  C(
    "peduncle 0.5--2 cm long",
    v("inflorescence_peduncle_length", "0.5--2 cm")
  ),
  C("Flowers strongly fragrant", k("flower_scent_production")),
  C("pedicel short (flowers subsessile)", "pedicel | size"),
  C(
    "corolla in bud sparsely (densely) hairy, (8--)10--12 mm long, hardly broadened at base",
    corolla_bud
  ),
  C(
    "ovary and calyx minutely sparsely hairy, 1.5--3 mm long",
    "ovary | size | with calyx"
  ),
  C(
    "limb c. 0.5 mm long, 2.5--3 mm wide, 5-lobed, lobes 0.5--1 mm long, acute, more-or-less spreading",
    v("flower_sepal_length", "0.5--1 mm", em = lobe),
    limb,
    "calyx | division"
  ),
  C(
    "petals white or pale yellow, 5 (or 6) with distinct mid-vein, 10--15 mm long",
    k("flower_colour"),
    n("flower_perianth_merism", "5(--6)"),
    v("flower_petal_length", "10--15 mm")
  ),
  C(
    "stamens equal in number to petals, 7--11 mm long",
    stamens_as_petals,
    v("flower_stamen_length", "15--25 mm")
  ),
  C(
    "filament 3--4.5 mm long, in lower portion thickened and conspicuously whitish long-hairy, upper portion glabrous",
    v("flower_filament_length", "3--4.5 mm"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anthers 4--9 mm long, glabrous, connective glabrous",
    v("flower_anther_length", "4--9 mm"),
    "anthers | indumentum | connective"
  ),
  C(
    "style glabrous, c. 9 mm long",
    v("flower_style_length", "c. 9 mm"),
    "style | indumentum"
  ),
  C("stigma subglobose", "stigma | shape"),
  C(
    "Fruit yellow, ripening purplish blue",
    k("fruit_colour", "purplish blue", "purple blue", note = ripe)
  ),
  C("juicy", fleshy),
  C("glabrescent", "fruit | indumentum | glabrescent"),
  C(
    "broadly ovoid, somewhat flattened, 15(--17) mm long",
    k("fruit_shape"),
    v("fruit_length", "15(--17) mm"),
    "fruit | shape | flattened"
  ),
  C(
    "finely inconspicuously ribbed or smooth",
    k("fruit_surface_texture")
  ),
  S("Ecology"),
  P(152),
  C("flowering in March to November", months("flowering_time", 3:11)),
  C("fruiting in June to November", months("fruiting_time", 6:11))
)

kurzii <- taxon(
  "Alangium kurzii",
  "species",
  region = region,
  P(152),
  C(
    "Tree 5--15(--20) m tall",
    k("plant_growth_form"),
    v("plant_height", "5--15(--20) m")
  ),
  C(
    "crown spreading with drooping young leaves",
    k("plant_canopy_form"),
    "leaf | arrangement | drooping when young"
  ),
  C(
    "Bark grey, smooth, lenticellate",
    k("bark_colour"),
    k("bark_texture"),
    "bark | surface | lenticellate"
  ),
  C(
    "Twigs brown, 2--4 mm diameter, towards apex densely hairy (hairs c. 0.5 mm long), late glabrescent",
    "twigs | colour",
    "twigs | size",
    glabrescent
  ),
  C(
    "thorns absent",
    k("plant_physical_defence_structures", "thorns absent", "absent")
  ),
  C(
    "petiole (0.5--)1--3(--5) cm long, articulate or not",
    v("petiole_length", "(0.5--)1--3(--5) cm"),
    "petiole | shape | articulate"
  ),
  C(
    "lamina subglabrous or hairy above, densely hairy below (rarely glabrescent or truly glabrous, but hair-tufts in veins-axils often present)",
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C(
    "(broadly)ovate or ovate-oblong, 5--28 x 3.5--16 cm",
    k("leaf_shape", "ovate oblong", "ovate oblong"),
    lw("leaf", "5--28 x 3.5--16 cm")
  ),
  C("base asymmetric, cordate", k("leaf_base_shape")),
  C(
    "margin entire (not lobed)",
    k("leaf_margin"),
    k("leaf_lobation", "not lobed", "unlobed")
  ),
  C(
    "apex acute-acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "5--7-plinerved at base; lateral veins 3(--5) per side; intercostal venation (distinctly) scalariform",
    "leaf | venation | plinerved at base",
    "lateral veins | count"
  ),
  C(
    "Inflorescences simple, dichasial, all hairy",
    "inflorescence | shape | dichasially branched",
    "inflorescence | indumentum"
  ),
  C("2--18-flowered", n("flowers_per_inflorescence", "2--18")),
  C(
    "peduncle (0.5--)1--4.5 cm long",
    v("inflorescence_peduncle_length", "(0.5--)1--4.5 cm")
  ),
  C("pedicel 2--20 mm long", v("pedicel_length", "2--20 mm")),
  C(
    "bracts to 4 mm long, caducous",
    v("flower_bract_length", "to 4 mm"),
    "bracts | persistence"
  ),
  C(
    "corolla in bud 18--30 mm long, usually swollen at base, apex obtuse",
    corolla_bud
  ),
  C(
    "ovary and calyx densely hairy (rarely subglabrous), 2.5--4 mm long",
    "ovary | size | with calyx"
  ),
  C(
    "limb c. 1 mm long, 3--5 mm wide, c. 9-lobed, lobes triangular, c. 0.5 mm long",
    v("flower_sepal_length", "c. 0.5 mm", em = lobe),
    limb,
    "calyx | division"
  ),
  C(
    "petals pale yellow or white, (5--)9(--10), short-hairy, (15--)18--30 mm long",
    k("flower_colour"),
    n("flower_perianth_merism", "(5--)9(--10)"),
    v("flower_petal_length", "(15--)18--30 mm"),
    "petals | indumentum"
  ),
  C(
    "stamens equal in number to petals, 15--25 mm long",
    stamens_as_petals,
    "stamens | size"
  ),
  C(
    "filament hairy, 4--8 mm long, thickened",
    v("flower_filament_length", "4--8 mm"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anther linear, 9--17 mm long, with connective (densely) long-hairy all along",
    v("flower_anther_length", "9--17 mm"),
    "anthers | shape",
    "anthers | indumentum | connective"
  ),
  C(
    "style glabrous, 15--24 mm long",
    v("flower_style_length", "15--24 mm"),
    "style | indumentum"
  ),
  C("stigma subglobose", "stigma | shape"),
  C(
    "Fruit ripening purple-black",
    k("fruit_colour", note = ripe)
  ),
  C("glabrous or thinly hairy", k("fruit_surface_hairs")),
  C(
    "ovoid, slightly compressed, 10--15 mm long",
    k("fruit_shape"),
    v("fruit_length", "10--15 mm"),
    "fruit | shape | flattened"
  ),
  C("faintly ribbed", k("fruit_surface_texture"))
)

hirsutum <- taxon(
  "Alangium longiflorum var. hirsutum",
  "variety",
  region = region,
  P(154),
  C(
    "Shrub or tree 2--12 m tall",
    k("plant_growth_form"),
    v("plant_height", "2--12 m")
  ),
  C(
    "often spiny on the trunk",
    k("plant_physical_defence_structures", em = "trunk", q = "often")
  ),
  C(
    "not deciduous in the dry season",
    k(
      "leaf_phenology",
      "not_deciduous",
      "evergreen",
      note = "Read as evergreen."
    )
  ),
  C("Bark grey- brown", k("bark_colour", "grey brown", "grey brown")),
  C(
    "Twigs pale, grey-brown, or brown. 1.5--3 mm diameter, hairy (hairs grey-brown, c. 0.2--0.5 mm long), glabrescent or late-glabrescent",
    "twigs | colour",
    "twigs | size",
    glabrescent
  ),
  C("leaf bud hairy", "leaf bud | indumentum"),
  C("petiole 0.5--1 cm long", v("petiole_length", "0.5--1 cm")),
  C("lamina drying (green) brown", "leaf | colour | dried state"),
  C(
    "densely to sparsely hairy",
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C(
    "elliptic-obovate or obovate- oblong, 6--15 x 2.5--7 cm",
    k("leaf_shape"),
    lw("leaf", "6--15 x 2.5--7 cm")
  ),
  C(
    "base subsymmetric or asymmetric, narrowly or broadly rounded",
    k("leaf_base_shape")
  ),
  C(
    "apex acute-acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "veins 3-plinerved at base; lateral veins (3--)5--7 per side; tertiary venation thin, scalariform and reticulate in-between",
    "leaf | venation | plinerved at base",
    "lateral veins | count"
  ),
  P(156),
  C(
    "domatia often present but not distinct",
    "leaf | presence | domatia"
  ),
  C(
    "Inflorescences 1--2(--3)-flowered",
    n("flowers_per_inflorescence", "1--2(--3)")
  ),
  C(
    "sessile, axillary to foliage leaves, terminal bud not obvious",
    k("inflorescence_type"),
    "inflorescence | description | sessile, terminal bud"
  ),
  C("Flowers all pale or brown short-hairy", "flower | indumentum"),
  C(
    "pedicel (2--)4--8 mm long, with minute bracteole(s) about halfway and at apex",
    v("pedicel_length", "(2--)4--8 mm"),
    "bracteoles | size"
  ),
  C(
    "corolla in bud 20--30 mm long, not swollen at base, apex sub- obtuse",
    corolla_bud
  ),
  C(
    "ovary and calyx 3--4 mm long, finely ribbed",
    "ovary | size | with calyx"
  ),
  C(
    "limb c. 0.5 mm long, at margin 2--3 mm wide, lobes 5 or 6, less than 0.5 mm long, subobtuse, not spreading",
    v("flower_sepal_length", "to 0.5 mm", em = lobe),
    limb,
    "calyx | division"
  ),
  C(
    "petals white, 5--7, inside glabrous except near base, 20--30 mm long",
    k("flower_colour"),
    n("flower_perianth_merism", "5--7"),
    v("flower_petal_length", "20--30 mm"),
    "petals | indumentum"
  ),
  C("stamens 14--17", n("flower_fertile_stamens_count", "14--17")),
  C(
    "filament slender, 10--20 mm long, straight, filiform, hairy at the middle",
    v("flower_filament_length", "10--20 mm"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anther 6--10 mm long, slender, glabrous",
    v("flower_anther_length", "6--10 mm"),
    "anthers | shape"
  ),
  C(
    "style slender, glabrous, 20--30 mm long",
    v("flower_style_length", "20--30 mm"),
    "style | shape"
  ),
  C("stigma capitate, c. 1.5 mm diam", "stigma | shape"),
  C("Fruit solitary", "infructescence | count | fruits"),
  C("ripening pink or red", k("fruit_colour", note = ripe)),
  C("juicy", fleshy),
  C(
    "thinly hairy, subglabrescent",
    "fruit | indumentum | glabrescent"
  ),
  C(
    "ellipsoid, 20--35 mm long, 15--20 mm diameter",
    k("fruit_shape"),
    v("fruit_length", "20--35 mm"),
    v("fruit_width", "15--20 mm")
  ),
  C("not or faintly ribbed", "fruit | surface | not or faintly ribbed"),
  C("calyx remnant small", "calyx | persistence")
)

meyeri <- taxon(
  "Alangium meyeri var. meyeri",
  "variety",
  region = region,
  P(157),
  C(
    "Tree to 21 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 21 m")
  ),
  C(
    "bole straight, sometimes with buttresses",
    k("stem_base_form", q = "sometimes"),
    "bole | shape"
  ),
  C(
    "Bark whitish grey or pale brown, smooth and lenticellate or falling in small thick pieces",
    k("bark_colour"),
    k("bark_texture", "smooth", "smooth"),
    "bark | texture | falling in pieces"
  ),
  C(
    "Twigs brown, not contrasting in colour with petioles and peduncles, 2--4 mm diameter, at apex (including leaf bud) minutely hairy (hairs c. 0.1 mm long), glabrescent",
    "twigs | colour",
    "twigs | size",
    glabrescent
  ),
  C("petiole 1--1.5 cm long", v("petiole_length", "1--1.5 cm")),
  C(
    "lamina drying brown, not purplish brown below",
    "leaf | colour | dried state"
  ),
  C(
    "early glabrescent from minute hairs",
    "leaf | indumentum | glabrescent"
  ),
  C(
    "(narrowly) elliptic or elliptic- oblong, 10--18 x 4--7 cm",
    k("leaf_shape", "elliptic oblong", "elliptical oblong"),
    lw("leaf", "10--18 x 4--7 cm")
  ),
  C(
    "base almost symmetric, rounded or (short) cuneate",
    k("leaf_base_shape", "rounded cuneate", "rounded cuneate")
  ),
  C(
    "apex acute or acute-acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "veins pinnate, 6--10 per side, loop-veined towards apex of lamina; tertiary venation reticulate-scalariform",
    "lateral veins | count",
    "leaf | venation"
  ),
  C(
    "Inflorescences minutely hairy (hairs c. 0.1 mm long)",
    "inflorescence | indumentum"
  ),
  C(
    "of 1 or 2 main branches (peduncles) from the leaf axil, each 2--10-flowered",
    k("inflorescence_type", "leaf axil", "axillary"),
    "inflorescence | count | flowers per main branch"
  ),
  C(
    "sessile or peduncle(s) to 20 mm long",
    v("inflorescence_peduncle_length", "to 20 mm")
  ),
  C("Flowers minutely hairy", "flower | indumentum"),
  C("pedicel 2--4 mm long", v("pedicel_length", "2--4 mm")),
  C(
    "corolla in bud 10--14 mm long, base not swollen, apex (sub)obtuse",
    corolla_bud
  ),
  C(
    "ovary and calyx c. 2 mm long, more-or-less ridged",
    "ovary | size | with calyx"
  ),
  C(
    "limb more-or-less spreading, 1--1.5 mm long, at margin 4--5 mm wide, subtruncate or usually shallowly lobed",
    limb,
    "calyx | division"
  ),
  C(
    "petals 6 (or 7), inside short-hairy, 10--14 mm long",
    n("flower_perianth_merism", "6(--7)"),
    v("flower_petal_length", "10--14 mm"),
    "petals | indumentum"
  ),
  C("stamens equal in number to petals", stamens_as_petals),
  C(
    "filament c. 4 mm long, flattened, outside hairy or glabrous, at apex hairy",
    v("flower_filament_length", "c. 4 mm"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anthers 6--7 mm long, connective glabrous",
    v("flower_anther_length", "6--7 mm"),
    "anthers | indumentum | connective"
  ),
  C(
    "style appressed short-hairy, 6--10 mm long",
    v("flower_style_length", "6--10 mm"),
    "style | indumentum"
  ),
  C("stigma narrowly conical", "stigma | shape"),
  C(
    "Fruit 2--4 per infructescence",
    "infructescence | count | fruits"
  ),
  C("ripening red to purple", k("fruit_colour", note = ripe)),
  C("glabrescent", "fruit | indumentum | glabrescent"),
  C(
    "ovoid-ellipsoid, slightly compressed, 20--25 mm long, 12--15 mm diameter",
    k("fruit_shape"),
    v("fruit_length", "20--25 mm"),
    v("fruit_width", "12--15 mm"),
    "fruit | shape | flattened"
  ),
  C("(6--)10--12-ribbed or not", "fruit | surface | ribbed or not"),
  C(
    "calyx remnant 1--2 mm long, c. 4 mm wide, shallowly lobed",
    "calyx | persistence"
  )
)

nobile <- taxon(
  "Alangium nobile",
  "species",
  region = region,
  P(158),
  C(
    "Tree to 30 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 30 m")
  ),
  C(
    "bole sometimes with plank buttresses",
    k("stem_base_form", q = "sometimes")
  ),
  C("Bark smooth or flaky", k("bark_texture")),
  C(
    "Twigs brown, irregularly angular, 3--8 mm diameter, brown-hairy (hairs 0.2--0.5 mm long), late glabrescent",
    k("stem_shape", em = "twigs"),
    "twigs | colour",
    "twigs | size",
    glabrescent
  ),
  C(
    "leaf bud densely hairy, hairs c. 0.5 mm long",
    "leaf bud | indumentum"
  ),
  C("petiole 1.5--4.5 cm long", v("petiole_length", "1.5--4.5 cm")),
  C(
    "lamina drying greenish brown or brown",
    "leaf | colour | dried state"
  ),
  C(
    "glabrescent above, densely hairy below (hairs 0.3--0.5(--1) mm long)",
    "leaf | indumentum | glabrescent above"
  ),
  C(
    "ovate or (broadly) elliptic or obovate, rarely subcircular, 6--35(--45) x 5--22 cm",
    k(
      "leaf_shape",
      "ovate elliptic obovate",
      "ovate elliptical obovate",
      q = "usually"
    ),
    k("leaf_shape", "subcircular", "orbicular", q = "rarely"),
    lw("leaf", "6--35(--45) x 5--22 cm")
  ),
  C(
    "base asymmetric, cordate (rarely more-or-less rounded)",
    k("leaf_base_shape", "asymmetric cordate", "oblique cordate")
  ),
  C(
    "apex broadly rounded, sometimes with short acumen c. 0.5 cm long",
    k("leaf_apex_shape", "rounded", "rounded", q = "usually"),
    k("leaf_apex_shape", "acumen", "acuminate", q = "sometimes")
  ),
  C(
    "venation 3--5-plinerved at base, lateral pinnate veins 6--10 per side, (not) neatly loop-veined; tertiary venation thin or stout, mostly distinctly scalariform",
    "leaf | venation | plinerved at base",
    "lateral veins | count"
  ),
  C("Inflorescences densely hairy", "inflorescence | indumentum"),
  C(
    "of (1 or) 2 or 3 subsessile or stalked (peduncle) cluster-like cymes from the leaf axil, each 2--4-branched, (1- or) 2- or 3-flowered",
    k("inflorescence_type", "axil cymes", "axillary cyme"),
    "inflorescence | count | flowers per main branch"
  ),
  C(
    "peduncle(s) to 20(--30) mm long",
    v("inflorescence_peduncle_length", "to 20 mm", q = "usually"),
    v("inflorescence_peduncle_length", "to 30 mm", q = "extreme_range")
  ),
  C("Flowers densely hairy, subsessile", "flower | indumentum"),
  C("pedicel c. 1 mm long", v("pedicel_length", "c. 1 mm")),
  C(
    "corolla in bud 10--15 mm long, base swollen, apex blunt or subacute",
    corolla_bud
  ),
  C(
    "ovary and calyx c. 4 mm long, coarsely 5-ribbed",
    "ovary | size | with calyx"
  ),
  C(
    "limb c. 2 mm long, at margin 4--6 mm wide, lobes 5 (or 6), stout, long-triangular, 1.5--2 mm long",
    v("flower_sepal_length", "1.5--2 mm", em = lobe),
    limb,
    "calyx | division"
  ),
  C(
    "petals 5 (or 6), inside largely short grey-hairy, 10--15 mm long",
    n("flower_perianth_merism", "5(--6)"),
    v("flower_petal_length", "10--15 mm"),
    "petals | indumentum"
  ),
  C("stamens equal in number to petals", stamens_as_petals),
  C(
    "filament c. 5 mm long, densely hairy in lower half, glabrous in upper half",
    v("flower_filament_length", "c. 5 mm"),
    "filaments | indumentum"
  ),
  C(
    "anther c. 7 mm long, connective glabrous",
    v("flower_anther_length", "c. 7 mm"),
    "anthers | indumentum | connective"
  ),
  C(
    "style densely hairy in lower half, glabrous in upper half, c. 10 mm long",
    v("flower_style_length", "c. 10 mm"),
    "style | indumentum"
  ),
  C("stigma narrowly conical", "stigma | shape"),
  C(
    "Fruit 1 or 2 (or more?) per infructescence",
    "infructescence | count | fruits"
  ),
  C(
    "ripening (greenish) yellow or reddish",
    k("fruit_colour", note = ripe)
  ),
  C(
    "densely rusty hairy (hairs c. 0.5 mm long)",
    k("fruit_surface_hairs", "hairy", "hairy")
  ),
  C(
    "ellipsoid, 25--30 mm long, 15--20 mm diameter",
    k("fruit_shape"),
    v("fruit_length", "25--30 mm"),
    v("fruit_width", "15--20 mm")
  ),
  C("c. 10-ribbed", k("fruit_surface_texture")),
  C(
    "calyx remnant same as in the flower",
    "calyx | persistence"
  ),
  S("Notes"),
  P(160),
  C(
    "the bracts (bracteoles) are to 5 mm long",
    v("flower_bract_length", "to 5 mm")
  )
)

oblongum <- taxon(
  "Alangium oblongum",
  "species",
  region = region,
  P(160),
  C(
    "Tree 10--30 m tall",
    k("plant_growth_form"),
    v("plant_height", "10--30 m")
  ),
  C(
    "bole sometimes with low sharp buttresses",
    k("stem_base_form", q = "sometimes")
  ),
  C(
    "Bark grey, smooth, except for lenticels",
    k("bark_colour"),
    k("bark_texture"),
    "bark | surface | lenticellate"
  ),
  C(
    "Twigs brown, not contrasting with petioles and peduncles, 2--4(--5) mm diameter, at apex with (dense) minute hairs c. 0.1 mm long, glabrous or early glabrescent",
    "twigs | colour",
    "twigs | size",
    glabrescent
  ),
  C(
    "leaf bud straight, with short minute, scale-like hairs c. 0.1 mm long",
    "leaf bud | indumentum"
  ),
  C("petiole 1.2--1.5 cm long", v("petiole_length", "1.2--1.5 cm")),
  C(
    "lamina drying (greenish) brown, not purplish brown below",
    "leaf | colour | dried state"
  ),
  C(
    "glabrous (early glabrescent)",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C(
    "elliptic or elliptic-oblong, 12--25(--35) x 4--10 cm",
    k("leaf_shape"),
    lw("leaf", "12--25(--35) x 4--10 cm")
  ),
  C(
    "base symmetric, (rounded or) short or long-cuneate",
    k("leaf_base_shape", "rounded cuneate", "rounded cuneate")
  ),
  C(
    "apex acute-acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "veins pinnate, 8--15 per side, loop-veined towards apex of lamina; tertiary venation reticulate or thin-scalariform",
    "lateral veins | count",
    "leaf | venation"
  ),
  C(
    "Inflorescences glabrous (or minutely hairy)",
    "inflorescence | indumentum"
  ),
  C(
    "of 1--3 main branches (peduncles) from the leaf axil, each few-branched, 1--5(--10)-flowered",
    k("inflorescence_type", "leaf axil", "axillary"),
    "inflorescence | count | flowers per main branch"
  ),
  C(
    "peduncle(s) to 10 mm long",
    v("inflorescence_peduncle_length", "to 10 mm")
  ),
  C(
    "Flowers minutely hairy (hairs c. 0.1 mm long)",
    "flower | indumentum"
  ),
  C("pedicel 2--4 mm long", v("pedicel_length", "2--4 mm")),
  C(
    "corolla in bud 12--15 mm long, not swollen at base, apex subobtuse",
    corolla_bud
  ),
  C(
    "ovary and calyx 2--4 mm long, usually 10--12-ribbed",
    "ovary | size | with calyx"
  ),
  C(
    "limb more-or-less spreading, 1(--2) mm long, at margin 3.5--4 mm wide, subtruncate with straight or (faintly) lobed margin",
    limb,
    "calyx | division"
  ),
  C(
    "petals 6, minutely hairy (appearing as glabrous) inside, 12--15 mm long",
    n("flower_perianth_merism", "6"),
    v("flower_petal_length", "12--15 mm"),
    "petals | indumentum"
  ),
  C("stamens equal in number to petals", stamens_as_petals),
  C(
    "filament c. 4 mm long, hairy in upper part, not thickened at base",
    v("flower_filament_length", "c. 4 mm"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anther c. 8 mm long, connective glabrous",
    v("flower_anther_length", "c. 8 mm"),
    "anthers | indumentum | connective"
  ),
  C(
    "style hairy, 8--10 mm long",
    v("flower_style_length", "8--10 mm"),
    "style | indumentum"
  ),
  C("stigma narrowly conical", "stigma | shape"),
  C(
    "Fruit 1--3 per infructescence",
    "infructescence | count | fruits"
  ),
  P(162),
  C("ripening purplish", k("fruit_colour", note = ripe)),
  C("flesh white", "fruit | colour | flesh"),
  C(
    "(sub)glabrous",
    k("fruit_surface_hairs", "subglabrous", "glabrous")
  ),
  C(
    "ovoid-ellipsoid, 20--30(--35) mm long",
    k("fruit_shape"),
    v("fruit_length", "20--30(--35) mm")
  ),
  C(
    "usually (irregularly) coarsely bluntly (6--)10--12-ribbed",
    k("fruit_surface_texture", q = "usually")
  ),
  C("calyx remnant short, c. 5 mm wide", "calyx | persistence")
)

pallens <- taxon(
  "Alangium pallens",
  "species",
  region = region,
  P(164),
  C(
    "Tree 12--15 (elsewhere to 35) m tall",
    k("plant_growth_form"),
    v("plant_height", "12--15 m")
  ),
  C(
    "bole strongly fluted and with buttresses",
    k("stem_base_form")
  ),
  C(
    "Twigs pale brown or whitish, contrasting with blackish colour of dried petioles and peduncles, 2--5 mm diameter",
    "twigs | colour",
    "twigs | size"
  ),
  C(
    "appearing glabrous (hairs minute), sometimes more-or-less angular",
    "twigs | indumentum | minute hairs",
    "twigs | shape | hedged"
  ),
  C(
    "leaf bud pale brownish hairy, hairs short or long, 0.1--0.3(--0.5) long",
    "leaf bud | indumentum"
  ),
  C(
    "petiole drying blackish, 0.6--2 cm long",
    v("petiole_length", "0.6--2 cm")
  ),
  C(
    "lamina drying (greenish) brown, not purplish brown below",
    "leaf | colour | dried state"
  ),
  C("glabrous", k("leaf_hairs_adult_leaves")),
  C(
    "elliptic or oblong, 10--23 x 4--9 cm",
    k("leaf_shape"),
    lw("leaf", "10--23 x 4--9 cm")
  ),
  C(
    "base (sub)symmetric, rounded or cuneate",
    k("leaf_base_shape", "rounded cuneate", "rounded cuneate")
  ),
  C(
    "apex acute-acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "veins pinnate, 8--18 per side, occasionally loop-veined; tertiary venation faintly scalariform",
    "lateral veins | count",
    "leaf | venation"
  ),
  C(
    "Inflorescences (sub)glabrous, drying blackish",
    "inflorescence | indumentum"
  ),
  C(
    "of 1 or 2 main branches (peduncles) from the leaf axil, each few-branched, 1--4(--6)-flowered",
    k("inflorescence_type", "leaf axil", "axillary"),
    "inflorescence | count | flowers per main branch"
  ),
  C(
    "peduncle(s) 5--15 mm long",
    v("inflorescence_peduncle_length", "5--15 mm")
  ),
  C(
    "Flowers (sparingly) minutely stellate hairy",
    "flower | indumentum"
  ),
  C("pedicel 1.5--3 mm long", v("pedicel_length", "1.5--3 mm")),
  C(
    "corolla in bud 10--13 mm long, not swollen at base, apex bluntish or (sub)acute",
    corolla_bud
  ),
  C(
    "ovary and calyx 3--4 mm long, not or somewhat ribbed",
    "ovary | size | with calyx"
  ),
  C(
    "limb broadly saucer-shaped, c. 1.5 mm long, at margin 4--5 mm wide, not or hardly lobed",
    limb,
    "calyx | shape"
  ),
  C(
    "petals 5, inside sparingly hairy, 12--15 mm long",
    n("flower_perianth_merism", "5"),
    v("flower_petal_length", "12--15 mm"),
    "petals | indumentum"
  ),
  C("stamens equal in number to petals", stamens_as_petals),
  C(
    "filament 1.5--3 mm long, inside near apex thickened and hairy",
    v("flower_filament_length", "1.5--3 mm"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anther 8--10 mm long, connective glabrous",
    v("flower_anther_length", "8--10 mm"),
    "anthers | indumentum | connective"
  ),
  C(
    "style (sparingly) hairy, c. 10 mm long",
    v("flower_style_length", "c. 10 mm"),
    "style | indumentum"
  ),
  C("stigma blunt-conical", "stigma | shape"),
  C(
    "Fruit 1--3 per infructescence",
    "infructescence | count | fruits"
  ),
  C("ripening (pink or) red", k("fruit_colour", note = ripe)),
  C("a thick juicy sour layer covering the seed", fleshy),
  C("drying blackish", "fruit | colour | dried state"),
  C("glabrous", k("fruit_surface_hairs")),
  C(
    "flattish, ovoid-ellipsoid, 20--32 mm long, 13--20 mm diameter",
    k("fruit_shape"),
    v("fruit_length", "20--32 mm"),
    v("fruit_width", "13--20 mm"),
    "fruit | shape | flattened"
  ),
  C("smooth or thinly lined", k("fruit_surface_texture")),
  C("calyx remnant small, narrow", "calyx | persistence")
)

ridleyi <- taxon(
  "Alangium ridleyi",
  "species",
  region = region,
  P(164),
  C(
    "Tree to 24 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 24 m")
  ),
  C(
    "bole sometimes with plank buttresses to 1 m high and stilt-roots",
    k("stem_base_form", "buttresses", "buttressed", q = "sometimes"),
    k("root_system_type", "stilt roots", "stilt_roots", q = "sometimes"),
    "bole | size | buttress height"
  ),
  C(
    "Bark grey- brown or reddish brown, smooth, or scaly and dippled",
    k("bark_colour", "grey brown reddish", "grey brown red"),
    k("bark_texture", "smooth", "smooth"),
    "bark | texture | scaly and dippled"
  ),
  C(
    "Twigs brown, not contrasting with petioles and peduncles, (4--)5--10 mm diameter, at apex and leaf bud with dense minute scale- like hairs c. 0.1 mm long, glabrescent",
    "twigs | colour",
    "twigs | size",
    glabrescent
  ),
  C(
    "petiole 1.5--2 cm long, to 3 cm in exceptionally large leaves",
    v("petiole_length", "1.5--2 cm", q = "usually"),
    v(
      "petiole_length",
      "to 3 cm",
      q = "extreme_range",
      note = "In exceptionally large leaves."
    )
  ),
  C("lamina glabrous", k("leaf_hairs_adult_leaves")),
  C(
    "drying greenish brown, not purplish brown below",
    "leaf | colour | dried state"
  ),
  P(166),
  C(
    "elliptic or elliptic-obovate, 15--25(--40) x 10--12(--20) cm",
    k("leaf_shape"),
    lw("leaf", "15--25(--40) x 10--12(--20) cm")
  ),
  C(
    "base symmetric, (rounded or) short cuneate",
    k("leaf_base_shape", "rounded cuneate", "rounded cuneate")
  ),
  C("apex short acuminate", k("leaf_apex_shape")),
  C(
    "veins pinnate, 8--14(--18) per side, loop-veined especially towards apex of lamina; tertiary venation reticulate or faintly fine-scalariform",
    "lateral veins | count",
    "leaf | venation"
  ),
  C(
    "Inflorescences glabrous or with scale-like hairs 0.1 mm long or less",
    "inflorescence | indumentum"
  ),
  C(
    "with 3--10 flowers, simple or 2--3-branched",
    n("flowers_per_inflorescence", "3--10"),
    "inflorescence | shape | branching"
  ),
  C(
    "sessile or peduncle to 5(--10) mm long",
    v("inflorescence_peduncle_length", "to 5 mm", q = "usually"),
    v("inflorescence_peduncle_length", "to 10 mm", q = "extreme_range")
  ),
  C("Flowers minutely hairy", "flower | indumentum"),
  C("pedicel 1--4 mm long", v("pedicel_length", "1--4 mm")),
  C(
    "corolla in bud (12--)15--18 mm long, not thickened at base, apex blunt (or acute)",
    corolla_bud
  ),
  C(
    "ovary and calyx c. 5 mm long, faintly 10--12-ribbed",
    "ovary | size | with calyx"
  ),
  C(
    "limb not or only somewhat spreading, 2(--3) mm long, at margin 4--5 mm wide, (sub)truncate",
    limb,
    "calyx | shape"
  ),
  C(
    "petals cream-coloured, 5 or 6, finely hairy, more-or-less fleshy [carnose], c. 15 mm long (minutely hairy or) glabrous inside",
    k("flower_colour"),
    n("flower_perianth_merism", "5--6"),
    v("flower_petal_length", "c. 15 mm"),
    "petals | indumentum",
    "petals | texture"
  ),
  C("stamens equal in number to petals", stamens_as_petals),
  C(
    "filament c. 5 mm long, broad but not thickened at base, hairy at apex",
    v("flower_filament_length", "c. 5 mm"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anther 10--12 mm long, connective glabrous",
    v("flower_anther_length", "10--12 mm"),
    "anthers | indumentum | connective"
  ),
  C(
    "style glabrous (Borneo) or hairy, cylindrical or obconical, c. 10 mm long",
    v("flower_style_length", "c. 10 mm"),
    "style | indumentum",
    "style | shape"
  ),
  C("stigma conical", "stigma | shape"),
  C(
    "Fruit 1 or 2 per infructescence",
    "infructescence | count | fruits"
  ),
  C("ripening purple or black", k("fruit_colour", note = ripe)),
  C("mesocarp translucent juicy sour", fleshy),
  C(
    "minutely hairy, glabrescent",
    "fruit | indumentum | glabrescent"
  ),
  C(
    "ellipsoid, 30--40 mm long",
    k("fruit_shape"),
    v("fruit_length", "30--40 mm")
  ),
  C(
    "coarsely, deeply 10--12(--14)-ribbed",
    k("fruit_surface_texture")
  ),
  C(
    "calyx remnant broad, subtruncate, 5--7 mm wide",
    "calyx | persistence"
  )
)

rotundifolium <- taxon(
  "Alangium rotundifolium",
  "species",
  region = region,
  P(167),
  C(
    "Tree 8--12 m tall",
    k("plant_growth_form"),
    v("plant_height", "8--12 m")
  ),
  C("Bark smooth, greyish", k("bark_texture"), k("bark_colour")),
  C(
    "Twigs 2--5 mm diameter, dark brown, early or late glabrescent (hairs 0.1--0.5 mm long)",
    "twigs | colour",
    "twigs | size",
    glabrescent
  ),
  C("petiole 2--5.5 cm long", v("petiole_length", "2--5.5 cm")),
  C("lamina drying (pale) brown", "leaf | colour | dried state"),
  C(
    "fine-hairy on the veins below (less so above), otherwise finely hairy or largely glabrous (except vein axils), or (subpersistently) hairy",
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C(
    "subcircular or ovate, rarely more-or-less lobed, 5.5--22 x 3.5--18 cm",
    k("leaf_shape", "subcircular ovate", "orbicular ovate"),
    lw("leaf", "5.5--22 x 3.5--18 cm"),
    "leaf | division | hedged"
  ),
  C(
    "base asymmetric, rounded or (sub)cordate or half-cuneate",
    k(
      "leaf_base_shape",
      "asymmetric rounded subcordate",
      "oblique rounded cordate"
    ),
    "leaf | shape | base half-cuneate"
  ),
  C(
    "apex obtuse or acute-acuminate",
    k(
      "leaf_apex_shape",
      "obtuse acute acuminate",
      "obtuse acute acuminate"
    )
  ),
  C(
    "veins 5--7 plinerved at base and with 4--7 pinnate (lateral) veins at each side of midrib, tertiary venation (thinly) reticulate-scalariform or scalariform",
    "leaf | venation | plinerved at base",
    "lateral veins | count"
  ),
  C(
    "Inflorescences: a solitary simple cyme (2--)5--20-flowered",
    k("inflorescence_type", "cyme", "cyme"),
    n("flowers_per_inflorescence", "(2--)5--20")
  ),
  C("finely hairy or (sub) glabrous", "inflorescence | indumentum"),
  C(
    "peduncle 15--50 mm long",
    v("inflorescence_peduncle_length", "15--50 mm")
  ),
  C("Flowers finely hairy", "flower | indumentum"),
  C("pedicel 6--15 mm long", v("pedicel_length", "6--15 mm")),
  C(
    "corolla in bud (8--)10--15 mm long, not or slightly swollen at base, apex obtuse",
    corolla_bud
  ),
  C(
    "ovary and calyx (1--)2--3 mm long",
    "ovary | size | with calyx"
  ),
  C(
    "limb spreading, c. 1 mm long, at margin c. 3.5 mm wide, lobes 0.3--0.5(1--2 in Borneo) mm long",
    v("flower_sepal_length", "0.3--0.5 mm", em = lobe),
    limb
  ),
  C(
    "petals (6--)7(--9), free (or to c. 0.5 mm connate at base ), inside long-hairy at base, and somewhat hairy at apex, (10--)15 mm long",
    n("flower_perianth_merism", "(6--)7(--9)"),
    petal_fusion("free connate", "free connate"),
    v("flower_petal_length", "(10--)15 mm"),
    "petals | indumentum"
  ),
  C(
    "stamens equal in number to petals, (8--)10--15 mm long",
    stamens_as_petals,
    v("flower_stamen_length", "(8--)10--15 mm")
  ),
  C(
    "filament (1--)3--6 mm long, more-or-less broadened in the middle, hairy, upper portion long-hairy, narrower",
    v("flower_filament_length", "(1--)3--6 mm"),
    "filaments | shape",
    "filaments | indumentum"
  ),
  C(
    "anther 5--12 mm long, connective glabrous or (sparsely) long-hairy inside",
    v("flower_anther_length", "5--12 mm"),
    "anthers | indumentum | connective"
  ),
  C(
    "style (6--)10--15 mm long, glabrous",
    v("flower_style_length", "(6--)10--15 mm"),
    "style | indumentum"
  ),
  C("stigma capitate", "stigma | shape"),
  C(
    "Fruit several per infructescence",
    "infructescence | count | fruits"
  ),
  C("ripening purple-blue", k("fruit_colour", note = ripe)),
  C(
    "thin-hairy or glabrous",
    k("fruit_surface_hairs", "hairy glabrous", "hairy glabrous")
  ),
  C(
    "ovoid-ellipsoid, 16--20(--25) mm long, base cuneate or rounded",
    k("fruit_shape"),
    v("fruit_length", "16--20(--25) mm"),
    "fruit | shape | base"
  ),
  C(
    "more- or-less flattened, sometimes grooved",
    k("fruit_surface_texture", q = "sometimes"),
    "fruit | shape | flattened"
  ),
  C(
    "calyx remnant as calyx in flower (the nectary exserted)",
    "calyx | persistence"
  )
)

own <- bind_rows(
  family,
  alangium,
  ebenaceum,
  frutescens,
  griffithii,
  kurzii,
  hirsutum,
  meyeri,
  nobile,
  oblongum,
  pallens,
  ridleyi,
  rotundifolium
)
# Values of plants outside the region: no region and a note (SKILL.md, Regions)
own <- bind_rows(
  own,
  taxon(
    "Alangium pallens",
    "species",
    P(164),
    C(
      "(elsewhere to 35) m tall",
      v(
        "plant_height",
        "to 35 m",
        note = "Stated for plants elsewhere, not in Peninsular Malaysia."
      )
    )
  ),
  taxon(
    "Alangium rotundifolium",
    "species",
    P(167),
    C(
      "(1--2 in Borneo) mm long",
      v(
        "flower_sepal_length",
        "1--2 mm",
        em = lobe,
        note = "Stated for plants in Borneo, not in Peninsular Malaysia."
      )
    )
  )
)
one_var <- "The only variety in Peninsular Malaysia; it carries the description of the species."
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = if_else(rank == "variety", one_var, NA_character_)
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
