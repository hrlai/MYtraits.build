# Sugau_1995: Pittosporaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 297-304.
#
# Input:   the clauses typed below from the text layer of Pittosporaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Sugau_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Sugau_1995"
page_offset <- 290L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
inner_bark <- function(raw) C(raw, "inner bark | colour")
sapwood <- function(raw) C(raw, "sapwood | colour")
veins <- function(raw) C(raw, "lateral veins | description")
netveins <- function(raw) C(raw, "intercostal veins | description")
midrib <- function(raw) C(raw, "midrib | surface | relief")
petiole <- function(raw, x) C(raw, v("petiole_length", x))
peduncle <- function(raw, x) C(raw, v("inflorescence_peduncle_length", x))
stamens <- function(raw, stamen, filament, anther) {
  C(
    raw,
    v("flower_stamen_length", stamen),
    v("flower_filament_length", filament),
    v("flower_anther_length", anther)
  )
}
# Carpel number of the 1-chambered ovary with basal or parietal placentas: from
# the lobes of the stigma, or the valves of the fruit (question 1).
carpels <- function(x, from, em = NA) {
  n(
    "flower_structural_carpels_count",
    x,
    em = em,
    note = str_c(
      "Carpel number from the ",
      from,
      " (ovary 1-chambered; Sugau_1995 question 1)."
    )
  )
}
valves <- function(raw, ...) {
  C(
    raw,
    carpels("2", "valves of the fruit"),
    "fruit | count | valves",
    ...
  )
}
infructescence <- function(raw) C(raw, "infructescence stalk | description")
rugose <- k("fruit_surface_texture", "rugose", "wrinkled")
placenta <- function(raw) C(raw, "seed | arrangement | attachment")
tip <- "fruit | shape | tip and base"
unknown <- C("Flowers unknown", "flower | description | unknown")

family <- taxon(
  "Pittosporaceae",
  "family",
  P(297),
  C(
    "Small to medium-sized trees, shrubs, or climbers",
    k("plant_growth_form")
  ),
  C(
    "indumentum if present consisting of simple hairs",
    "indumentum | description"
  ),
  C("bark resinous", "bark | sap"),
  C(
    "Leaves spirally arranged, often crowded towards the end of the twigs",
    k("leaf_arrangement", "spirally", "spiral"),
    k("leaf_arrangement", "crowded", "crowded", q = "often")
  ),
  C(
    "simple, mostly entire, pinnately veined",
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_margin", "entire", "entire", q = "mostly"),
    "leaf | venation"
  ),
  C(
    "stipules absent",
    k("leaf_stipule_presence", "stipules_absent", "stipule_absent")
  ),
  C(
    "Inflorescence a few- to many-flowered, axillary or terminal, bracteate corymbose panicle, raceme or thyrse",
    k(
      "inflorescence_type",
      "axillary terminal corymbose_panicle raceme thyrse",
      "axillary terminal panicle raceme"
    ),
    "inflorescence | count | flowers"
  ),
  C(
    "sometimes on bare branches, often also as fascicles of flowers",
    "inflorescence | arrangement | on bare branches, or fascicles"
  ),
  C(
    "Flowers regular, mostly 5-merous, bisexual or functionally unisexual",
    k("flower_perianth_symmetry"),
    n("flower_perianth_merism", "5", q = "mostly"),
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    "flower | sex | functionally unisexual"
  ),
  C("bracteoles often 2", "bracteoles | count"),
  C(
    "sepals 5, free or connate at the base, overlapping",
    n("flower_perianth_merism", "5"),
    k("flower_sepal_fusion", "free connate", "free connate"),
    "sepals | arrangement"
  ),
  C(
    "petals 5, often narrowed at the base and loosely joined as a tube, overlapping, caducous",
    k("flower_petal_fusion", "joined", "connate", q = "often"),
    "petals | description"
  ),
  C(
    "stamens 5, inserted on the sepals, erect, free, or slightly connivent at the base",
    n("flower_fertile_stamens_count", "5"),
    filament_fusion("free", "free"),
    "stamens | arrangement"
  ),
  C(
    "anthers 2-celled, introrse, basifixed",
    k("flower_anther_orientation"),
    k("flower_anther_attachment", "basifixed", "basifixed"),
    "anthers | description | cells"
  ),
  C(
    "dehiscing lengthwise (or by pores)",
    k(
      "flower_anther_dehiscence",
      "lengthwise pores",
      "longitudinal_slit poricidal"
    )
  ),
  C(
    "ovary superior, sometimes shortly stalked, mostly 1-chambered, sometimes completely or incompletely 2-chambered",
    k("flower_ovary_position", "superior", "superior"),
    "ovary | description | stalk and chambers"
  ),
  C(
    "placentas 2--6, basal or on the wall",
    k(
      "flower_gynoecium_placentation",
      "basal on_the_wall",
      "basal parietal"
    ),
    carpels("2--6", "placentas")
  ),
  C(
    "style simple, stigma simple and thickened, or lobed",
    "style | description",
    "stigma | shape"
  ),
  C(
    "ovules numerous, anatropous with one integument",
    "ovules | count",
    "ovules | description"
  ),
  C(
    "Fruit a berry or a loculicidal, 2- or 6-valved capsule",
    k("fruit_type"),
    k("fruit_dehiscence", "loculicidal", "dehiscent", q = "capsule only"),
    "fruit | count | valves"
  ),
  C(
    "Seeds few to many per fruit, embedded in a resinous or oily pulp or fluid, seldom winged",
    "seed | count",
    "seed | description | pulp; seldom winged"
  ),
  C(
    "testa thin, smooth",
    k("seed_surface_texture", "smooth", "smooth"),
    "testa | size"
  ),
  C(
    "endosperm copious, hard; embryo small, close to the hilum; cotyledons small, 2--5",
    "seed | description | endosperm and embryo"
  )
)

pittosporum <- taxon(
  "Pittosporum",
  "genus",
  P(298),
  C(
    "Trees or shrubs, with rhythmic growth; terminal bud protected by scale leaves",
    k("plant_growth_form"),
    "plant | phenology | rhythmic growth",
    "terminal bud | description"
  ),
  C(
    "Leaves entire, often hairy when young",
    k("leaf_margin"),
    "young leaves | indumentum"
  ),
  C(
    "Flowers few to many, in fascicles, thyrses or corymbs, seldom solitary",
    k(
      "inflorescence_type",
      "thyrses corymbs",
      "panicle corymb",
      q = "usually"
    ),
    k("inflorescence_type", "solitary", "solitary", q = "seldom"),
    "inflorescence | arrangement | fascicles"
  ),
  C(
    "white or pale yellow, fragrant",
    k("flower_colour"),
    k("flower_scent_production", "fragrant", "scent_produced")
  ),
  C(
    "sepals free or more or less connate",
    k("flower_sepal_fusion", "free connate", "free connate")
  ),
  C(
    "petals generally ligulate, free or united in the lower part, the free segments spreading or recurved",
    k("flower_petal_fusion", "free united", "free connate"),
    "petals | shape | ligulate has no level",
    "petals | arrangement | posture"
  ),
  C(
    "stamen filaments slender in male flowers, somewhat shorter and slightly broadened at the base in female flowers",
    "flower | sex | male and female, each with stamens and an ovary (Sugau_1995 question 3)",
    "filaments | description"
  ),
  C(
    "anthers generally oblong in male flowers, sagittate and smaller in female flowers",
    "anthers | shape"
  ),
  C(
    "ovary sessile or stalked, glabrous or hairy, 1-chambered, slender in male flowers but stout in female flowers",
    "ovary | description"
  ),
  C(
    "style in female flowers short and with a 2--5-lobed capitate stigma, in male flowers longer and with obscure stigmas",
    "style | size",
    "stigma | shape"
  ),
  C(
    "placentas 2--5, basal or on the ovary wall, ovules few to many",
    k(
      "flower_gynoecium_placentation",
      "basal on_the_wall",
      "basal parietal"
    ),
    carpels("2--5", "placentas"),
    "ovules | count"
  ),
  C(
    "Fruit a loculicidally dehiscent, 2(--6)-valved capsule",
    k("fruit_type"),
    k("fruit_dehiscence", "dehiscent", "dehiscent"),
    "fruit | count | valves"
  ),
  C(
    "usually ripening orange",
    k("fruit_colour", "orange", "orange", q = "usually")
  ),
  C(
    "Seeds 1 to many per fruit, covered by a resinous viscous fluid",
    n("seeds_per_fruit", "1 to many"),
    "seed | description | resinous fluid"
  ),
  C(
    "germination epigeal",
    k("seedling_germination_location", "epigeal", "epigeal")
  )
)

ferrugineum <- taxon(
  "Pittosporum ferrugineum",
  "species",
  region = region,
  P(299),
  C(
    "Small to medium-sized tree, to 15 m tall, occasionally reaching 20 m tall, 25 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 15 m", q = "usually"),
    v("plant_height", "to 20 m", q = "occasionally"),
    v("stem_diameter", "to 25 cm")
  ),
  C("Bark brownish", k("bark_colour")),
  inner_bark("inner bark yellowish"),
  sapwood("Sapwood pale yellow, soft"),
  C(
    "Young shoot more or less densely covered with caducous rusty brown hairs",
    "young shoots | indumentum | caducous"
  ),
  C(
    "Leaves typically elliptic, rarely oblanceolate or obovate, 6--12 x 2--4 cm",
    k("leaf_shape", "elliptic", "elliptical", q = "typically"),
    k(
      "leaf_shape",
      "oblanceolate obovate",
      "oblanceolate obovate",
      q = "rarely"
    ),
    lw("leaf", "6--12 x 2--4 cm")
  ),
  C("papery", k("leaf_constitution")),
  C(
    "pale brown on both surfaces",
    "leaf | colour | probably of dried leaves"
  ),
  C("base cuneate", k("leaf_base_shape")),
  C(
    "margin plane and slightly undulate",
    k("leaf_margin_posture", "plane undulate", "flat undulate")
  ),
  C("apex narrowly acute to gradually acuminate", k("leaf_apex_shape")),
  midrib("midrib sharp on the lower side but depressed on the upper side"),
  veins("lateral veins 5--9 pairs, flat above"),
  netveins("intercostal veins reticulate, fine"),
  petiole(
    "leaf-stalks 8--15 mm long, slender and grooved on the upper side",
    "8--15 mm"
  ),
  C(
    "Inflorescence a many-flowered thyrse, 1.5--5 cm long, borne among leaves on the branches, or terminal",
    k("inflorescence_type", "thyrse terminal", "panicle terminal"),
    v("inflorescence_length", "1.5--5 cm"),
    "inflorescence | arrangement | among the leaves",
    "inflorescence | count | flowers"
  ),
  peduncle("peduncle 1--5 cm long, rusty-hairy", "1--5 cm"),
  C("Flowers pale yellow", k("flower_colour")),
  C(
    "sepals lanceolate to linear, 2--4 mm long, generally rusty hairy",
    v("flower_sepal_length", "2--4 mm"),
    "sepals | shape",
    "sepals | indumentum"
  ),
  C(
    "petals ligulate, 6--8 x 1 mm",
    lw("flower_petal", "6--8 x 1 mm"),
    "petals | shape | ligulate has no level"
  ),
  stamens(
    "stamens 3--4 mm long, filaments 2.5--3 mm long, anthers 0.5--1 mm long",
    "3--4 mm",
    "2.5--3 mm",
    "0.5--1 mm"
  ),
  C(
    "ovary ellipsoid or cylindric, sessile, densely rusty hairy",
    "ovary | shape",
    "ovary | indumentum"
  ),
  C(
    "style 1--1.5 mm long, glabrous",
    v("flower_style_length", "1--1.5 mm"),
    "style | indumentum"
  ),
  C(
    "stigma often scarcely capitate in male flowers, 2-lobed in female flowers",
    carpels("2", "lobes of the stigma", em = "female flower"),
    "stigma | shape"
  ),
  C(
    "Fruits capsular, 1--16 in an infructescence",
    k("fruit_type"),
    "infructescence | count | fruits"
  ),
  C(
    "often broader than long or subglobose, 0.5--1 cm long",
    k("fruit_shape"),
    v("fruit_length", "0.5--1 cm")
  ),
  C(
    "2-valved, generally notched and mucronate apically",
    "fruit | count | valves",
    tip
  ),
  C(
    "narrowed towards the often hairy base, rugose",
    rugose,
    tip,
    "fruit | indumentum | base"
  ),
  C("ripening orange", k("fruit_colour")),
  infructescence("infructescence-stalks 1--5 cm long, hairy"),
  C("Seeds 8--24 per fruit", n("seeds_per_fruit", "8--24")),
  placenta("attached on a placenta halfway to the apex of the fruit"),
  C(
    "shiny black, fixed firmly in a sticky pulp",
    k("seed_surface_reflectivity", "shiny", "shiny"),
    k("seed_colour", "black", "black"),
    "seed | description | pulp"
  )
)

linearifolium <- taxon(
  "Pittosporum linearifolium",
  "species",
  region = region,
  P(300),
  C(
    "Medium-sized tree, to 10 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 10 m")
  ),
  C("Bark smooth, whitish", k("bark_texture"), k("bark_colour")),
  inner_bark("inner bark creamy grey"),
  sapwood("Sapwood white to brown"),
  C(
    "Leaves very narrowly elliptic to linear, 4--7 x 0.5--1.1 cm",
    k("leaf_shape"),
    lw("leaf", "4--7 x 0.5--1.1 cm")
  ),
  C(
    "chartaceous, glabrous",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C("base narrowly cuneate", k("leaf_base_shape")),
  C(
    "margins slightly recurved when dry",
    "leaf margin | shape | recurved when dry"
  ),
  C("apex narrowly acute", k("leaf_apex_shape")),
  midrib(
    "midrib slightly sunken on the upper side but raised on the lower side"
  ),
  veins(
    "lateral veins 5--6 pairs, inconspicuously sunken on the lower side and flattened on the upper side"
  ),
  netveins("reticulations very fine"),
  petiole("stalks 1--5 mm long, slender, grooved on the upper side", "1--5 mm"),
  C("Inflorescence a simple thyrse", k("inflorescence_type")),
  unknown,
  C(
    "Fruits 1--4 in an infructescence, capsule subglobose, 0.8--1.1 cm long",
    k("fruit_type", "capsule", "capsule"),
    k("fruit_shape"),
    v("fruit_length", "0.8--1.1 cm"),
    "infructescence | count | fruits"
  ),
  valves(
    "2-valved, notched and with an abrupt tip, narrowed towards the base",
    tip
  ),
  C(
    "glabrous, rugose",
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    rugose
  ),
  infructescence("infructescence-stalks less than 1 cm long, glabrous"),
  C("Seeds 2--4 per fruit", n("seeds_per_fruit", "2--4")),
  placenta("attached on a placenta at the base of the fruit"),
  C(
    "shiny black",
    k("seed_surface_reflectivity", "shiny", "shiny"),
    k("seed_colour", "black", "black")
  )
)

longisepalum <- taxon(
  "Pittosporum longisepalum",
  "species",
  region = region,
  P(300),
  C(
    "Small tree to 10 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 10 m")
  ),
  C(
    "Leaves in distinct clusters on the twigs, elliptic, 4--6 x 1.5--2 cm",
    k("leaf_arrangement", "clusters", "clustered"),
    k("leaf_shape", "elliptic", "elliptical"),
    lw("leaf", "4--6 x 1.5--2 cm")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C("margin slightly recurved", k("leaf_margin_posture")),
  C(
    "apex acuminate, acumen 0.5--0.8 cm",
    k("leaf_apex_shape", "acuminate", "acuminate"),
    "leaf apex | size | acumen"
  ),
  # The page break splits this clause.
  C(
    "sparsely hairy",
    k("leaf_hairs_adult_leaves", "hairy", "hairy", em = "lower surface")
  ),
  P(302),
  C(
    "on the lower side, not bullate on the upper side",
    "leaf | surface | not bullate"
  ),
  midrib("midrib impressed on the upper side, raised on the lower side"),
  veins(
    "lateral veins 5--7 pairs, finely impressed on the upper side, raised on the lower side"
  ),
  netveins("intercostal veins reticulate, very fine"),
  petiole("stalk c. 5 mm long, slender", "c. 5 mm"),
  C(
    "Inflorescences 3-flowered cymes, terminal on leafy shoots",
    k("inflorescence_type", "cymes terminal", "cyme terminal"),
    n("flowers_per_inflorescence", "3")
  ),
  peduncle("peduncle 2--3 cm long, hairy", "2--3 cm"),
  C(
    "Flowers with sepals free, linear-lanceolate, 6--7 x 1--1.5 mm, hairy, acute, longer than the petals in bud",
    k("flower_sepal_fusion", "free", "free"),
    lw("flower_sepal", "6--7 x 1--1.5 mm"),
    "sepals | shape",
    "sepals | indumentum"
  ),
  C(
    "petals narrowly oblanceolate, c. 8 x 1--2 mm, acute",
    petal_shape("narrowly_oblanceolate", "oblanceolate"),
    lw("flower_petal", "c. 8 x 1--2 mm"),
    "petals | shape | apex"
  ),
  C(
    "stamens 4--5 cm long, filaments c. 3 mm long, anthers c. 2 mm long, apiculate",
    v(
      "flower_stamen_length",
      "4--5 mm",
      note = "Printed '4--5 cm', read as mm: filaments c. 3 mm, anthers c. 2 mm (Sugau_1995 question 2)."
    ),
    v("flower_filament_length", "c. 3 mm"),
    v("flower_anther_length", "c. 2 mm"),
    "anthers | shape | apiculate"
  ),
  C(
    "ovary ellipsoid, subsessile, densely hairy to 1 mm long from the base, stipe with 5 furrows, c. 2 x 1--1.5 mm",
    "ovary | description",
    "ovary | size | ovary or stipe, not clear which"
  ),
  C(
    "Fruits subglobose, c. 0.7 cm across",
    k("fruit_shape"),
    v("fruit_width", "c. 0.7 cm")
  ),
  valves("2-valved, mucronate, rugose", rugose, tip),
  infructescence("infructescence-stalks 2--3 cm long, hairy"),
  C(
    "Seeds 1--4 per fruit, c. 4 x 3 mm",
    n("seeds_per_fruit", "1--4"),
    lw("seed", "c. 4 x 3 mm")
  ),
  placenta("attached on a placenta at the base of the fruit")
)

ramiflorum <- taxon(
  "Pittosporum ramiflorum",
  "species",
  region = region,
  P(302),
  C(
    "Shrub or tree, (3--)5--20(--30)m tall",
    k("plant_growth_form"),
    v("plant_height", "(3--)5--20(--30) m")
  ),
  C(
    "Leaves spirally arranged or in distinct clusters along the twigs, obovate, 5--18 x 2.5--6 cm",
    k("leaf_arrangement", "spirally clusters", "spiral clustered"),
    k("leaf_shape", "obovate", "obovate"),
    lw("leaf", "5--18 x 2.5--6 cm")
  ),
  C(
    "plane, subcoriaceous, glabrous when mature",
    k("leaf_constitution", "subcoriaceous", "coriaceous"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous"),
    "leaf | shape | plane"
  ),
  C("base broadly cuneate", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C(
    "apex abruptly acuminate, acumen for 0.5--1.5 cm long",
    k("leaf_apex_shape", "acuminate", "acuminate"),
    "leaf apex | size | acumen"
  ),
  midrib("midrib flattened on the upper side but raised on the lower side"),
  veins(
    "lateral veins 5--8 pairs, flattened on the upper side but somewhat raised on the lower side"
  ),
  netveins("intercostal veins reticulate, fine"),
  petiole(
    "stalks 15--25 mm long, slender and grooved on the upper side",
    "15--25 mm"
  ),
  C(
    "Inflorescences densely branched and many-flowered, mainly on the bare parts of branches",
    "inflorescence | arrangement | on bare branches",
    "inflorescence | count | flowers"
  ),
  peduncle("peduncles 1--3 cm long, hairy", "1--3 cm"),
  C(
    "bracts ovate, c. 1--1.5 mm, caducous",
    v("flower_bract_length", "c. 1--1.5 mm"),
    "bracts | shape",
    "bracts | persistence"
  ),
  C("pedicels to 6 mm", v("pedicel_length", "to 6 mm")),
  C("Flowers white", k("flower_colour")),
  C(
    "sepals united at their base in a shallow cup, 1.5--2 mm high, otherwise free, with rounded apices",
    k("flower_sepal_fusion", "united", "connate"),
    "calyx | size | cup",
    "sepals | shape"
  ),
  C(
    "petals narrowly elliptic, (4--)5--6(--7) x (1--)2(--3) mm, rounded",
    petal_shape("narrowly_elliptic", "elliptical"),
    lw("flower_petal", "(4--)5--6(--7) x (1--)2(--3) mm"),
    "petals | shape | apex"
  ),
  stamens(
    "stamens 4--5 mm long, filaments 3--5 mm long, anthers oblong, 0.7--2 mm long",
    "4--5 mm",
    "3--5 mm",
    "0.7--2 mm"
  ),
  C(
    "ovary ellipsoid or obovoid, 2--3 x 1--1.5 mm, subsessile, brownish hairy",
    lw("flower_ovary", "2--3 x 1--1.5 mm"),
    "ovary | shape",
    "ovary | indumentum"
  ),
  C("style 1--3 mm long", v("flower_style_length", "1--3 mm")),
  C(
    "stigma 2-lobed",
    carpels("2", "lobes of the stigma"),
    "stigma | shape"
  ),
  C(
    "Fruits varying in number, on woody stalks, ellipsoid to obovoid, compressed, 1--1.5 cm long",
    k("fruit_shape", "ellipsoid obovoid", "ellipsoid obovoid"),
    v("fruit_length", "1--1.5 cm"),
    "fruit | shape | compressed",
    "fruit stalk | texture"
  ),
  C(
    "2-valved, with an abrupt tip, valves hard, 1--2 mm thick, wrinkled",
    k("fruit_constitution", "hard", "hard", em = "valves"),
    v("fruit_wall_thickness", "1--2 mm", em = "valves"),
    k("fruit_surface_texture", "wrinkled", "wrinkled"),
    "fruit | count | valves",
    tip
  ),
  infructescence("infructescence-stalks 1--3 cm long, hairy"),
  C("Seeds many per fruit", "seed | count"),
  placenta(
    "attached to the fruit-wall from the base up to apex of the fruit"
  ),
  C(
    "very irregular in shape to roundish, flat, 2--3 mm diameter",
    v("seed_width", "2--3 mm"),
    "seed | shape | irregular to roundish, flat"
  )
)

resiniferum <- taxon(
  "Pittosporum resiniferum",
  "species",
  region = region,
  P(303),
  C(
    "Small to medium-sized tree, 2--10 m tall, 10--20 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "2--10 m"),
    v("stem_diameter", "10--20 cm")
  ),
  C(
    "Bark thin, whitish to dark brown",
    k("bark_colour"),
    "bark | size | thin"
  ),
  inner_bark("inner bark creamy pink, exudate sticky"),
  sapwood("Sapwood pale white"),
  C(
    "Leaves spirally arranged, markedly obovate, 9--18 x 2.5--5 cm, glabrous",
    k("leaf_arrangement"),
    k("leaf_shape", "obovate", "obovate"),
    lw("leaf", "9--18 x 2.5--5 cm"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C("base narrowly cuneate", k("leaf_base_shape")),
  C(
    "margin sligtly recurved when dry, rather thick",
    "leaf margin | shape | recurved when dry"
  ),
  C(
    "apex abruptly cuspidate",
    "leaf apex | shape | cuspidate has no level"
  ),
  midrib(
    "midrib slender, prominent on the lower side, flattened on the upper side, pale brown"
  ),
  veins(
    "lateral veins 7--10 pairs, flattened on upper side, raised on the lower side"
  ),
  netveins("intercostal veins reticulate, fine"),
  petiole(
    "stalks 8--18 mm long, slender, grooved on the upper side",
    "8--18 mm"
  ),
  C(
    "Inflorescence a false umbel, 1--1.5 cm long, borne on bare branches below the leaves",
    v("inflorescence_length", "1--1.5 cm"),
    "inflorescence | arrangement | false umbel, on bare branches"
  ),
  peduncle(
    "peduncles not conspicuous or only to about 0.5 cm long, slightly hairy",
    "to 0.5 cm"
  ),
  C("Flowers whitish", k("flower_colour")),
  C(
    "sepals united at their lower half into a shallow cup, 1--2 mm high, apices rounded, 1--2 mm long",
    k("flower_sepal_fusion", "united", "connate"),
    "calyx | size | cup and sepal tips",
    "sepals | shape"
  ),
  C(
    "petals narrowly oblong, 9--12 x 1.5--2 mm",
    petal_shape("narrowly_oblong", "oblong"),
    lw("flower_petal", "9--12 x 1.5--2 mm")
  ),
  stamens(
    "stamens 7--9 mm long, filaments slender, 6--7 mm long, anthers 1.5--2 mm long",
    "7--9 mm",
    "6--7 mm",
    "1.5--2 mm"
  ),
  C(
    "ovary ellipsoid, 4--5 x 1.5--2 mm, sessile, densely hairy",
    lw("flower_ovary", "4--5 x 1.5--2 mm"),
    "ovary | shape",
    "ovary | indumentum"
  ),
  C("style 2--2.5 mm long", v("flower_style_length", "2--2.5 mm")),
  C("stigma thickened", "stigma | shape"),
  C(
    "Fruits 1--6 in an infructescence, ripening orange",
    k("fruit_colour"),
    "infructescence | count | fruits"
  ),
  C(
    "capsule globose to ellipsoid, 1.7--2 cm long, very hard when dry",
    k("fruit_type"),
    k("fruit_shape"),
    v("fruit_length", "1.7--2 cm"),
    "fruit | texture | hard when dry"
  ),
  valves(
    "2-valved, notched and with an abrupt tip, rounded to cordate at the base",
    tip
  ),
  C(
    "glabrous, rugose",
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    rugose
  ),
  infructescence(
    "infructescence-stalks inconspicuous or to about 0.5 cm long, hairy to glabrous"
  ),
  C("Seeds many per fruit", "seed | count"),
  placenta("attached to the fruit-wall from the base to the apex of the fruit")
)

silamense <- taxon(
  "Pittosporum silamense",
  "species",
  region = region,
  P(303),
  C(
    "Small tree, bole c. 5 cm diameter",
    k("plant_growth_form"),
    v("stem_diameter", "c. 5 cm")
  ),
  C("Bark smooth, brownish", k("bark_texture"), k("bark_colour")),
  inner_bark("inner bark yellowish"),
  sapwood("Sapwood yellowish"),
  C(
    "Leaves generally elliptic, 5.5--10 x 2.5--4 cm",
    k("leaf_shape", "elliptic", "elliptical", q = "generally"),
    lw("leaf", "5.5--10 x 2.5--4 cm")
  ),
  C(
    "conspicuously bullate on the upper side, persistently thickly rusty-hairy on the lower side",
    k("leaf_hairs_adult_leaves", "rusty-hairy", "hairy", em = "lower surface"),
    "leaf | surface | bullate"
  ),
  C("base cuneate", k("leaf_base_shape")),
  C(
    "margins markedly recurved when dry, rather thick",
    "leaf margin | shape | recurved when dry"
  ),
  C(
    "apex narrowly cuneate to acuminate",
    k("leaf_apex_shape", "acuminate", "acuminate"),
    "leaf apex | shape | cuneate has no level"
  ),
  midrib("midrib sunken on the upper side, raised on the lower side"),
  veins(
    "lateral veins 6--9 pairs, deeply impressed on the upper side, raised on the lower side"
  ),
  petiole(
    "stalks 8--18 mm long, slender, grooved on the upper side",
    "8--18 mm"
  ),
  C(
    "Inflorescence a many-flowered thyrse",
    k("inflorescence_type"),
    "inflorescence | count | flowers"
  ),
  unknown,
  C(
    "Fruits 10--18 in an infructescence, greenish to blue when unripe, black when ripe",
    k("fruit_colour", "black", "black"),
    "fruit | colour | unripe",
    "infructescence | count | fruits"
  ),
  C(
    "capsule subglobose, 0.8--1.1 cm long",
    k("fruit_type"),
    k("fruit_shape"),
    v("fruit_length", "0.8--1.1 cm")
  ),
  valves(
    "2-valved, notched and with an abrupt tip, base narrowed to about 2 mm long",
    tip
  ),
  P(304),
  C(
    "covered with rusty hair",
    k(
      "fruit_surface_hairs",
      "hair",
      "hairy",
      note = "Read as the whole fruit: the key has 'fruits, at least when young, hairy all over' (p. 299)."
    )
  ),
  infructescence("infructescence-stalk 0.8--1.2 cm long, hairy"),
  C("Seeds to 11 per fruit", n("seeds_per_fruit", "to 11")),
  placenta("attached to a placenta at the base of fruit"),
  C("black", k("seed_colour", "black", "black"))
)

own <- bind_rows(
  family,
  pittosporum,
  ferrugineum,
  linearifolium,
  longisepalum,
  ramiflorum,
  resiniferum,
  silamense
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = case_when(
      block %in% c("Pittosporum linearifolium", "Pittosporum silamense") ~
        "Flowers unknown; no flower trait is copied from the family or genus.",
      block == "Pittosporum ramiflorum" ~
        "Not yet recorded from Sarawak (p. 302)."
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
# Flowers of two species are unknown (pp. 300, 303): nothing is copied to them.
copied <- filter(
  copied,
  !(block %in%
    c("Pittosporum linearifolium", "Pittosporum silamense") &
    str_starts(trait, "flower_"))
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
