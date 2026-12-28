# Pereira_1996: Crypteroniaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 135-149.
#
# Input:   the clauses typed below from the text layer of Crypteroniaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Pereira_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Pereira_1996"
page_offset <- 128L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
habit <- function(raw, height, dbh) {
  C(
    raw,
    k("plant_growth_form"),
    v("plant_height", height),
    v("plant_diameter_breast_height", dbh)
  )
}
buttresses <- function(raw) {
  C(raw, k("stem_base_form"), "buttresses | size")
}
inner_bark <- function(raw) C(raw, "inner bark | colour")
sapwood <- function(raw) C(raw, "sapwood | colour")
twigs_glabrous <- C("Twigs glabrous", k("stem_hairs"))
no_wings <- C("internodes not winged", "twigs | presence | not winged")
dried <- function(raw) C(raw, "leaf | colour | dried state")
acumen <- function(raw) C(raw, "leaf | size | acumen")
midrib <- function(raw) C(raw, "midrib | surface | relief")
veins <- function(raw) {
  C(raw, "lateral veins | count", "lateral veins | arrangement | looping")
}
fine_veins <- function(raw) C(raw, "intercostal veins | venation")
leaf_glabrous <- C("glabrous", k("leaf_hairs_adult_leaves"))
petioles <- function(raw, len, thick) {
  C(
    raw,
    v("petiole_length", len),
    v("petiole_width", thick),
    if (str_detect(raw, "glabrous|hairy")) "petiole | indumentum"
  )
}
# Position only: the kind (panicle) comes from the family and genus.
inflorescences <- function(raw, position, len) {
  C(
    raw,
    k("inflorescence_type", position, position),
    v("inflorescence_length", len)
  )
}
axes <- function(raw) C(raw, "inflorescence axis | description")
bracts <- function(raw, x) {
  C(raw, v("flower_bract_length", x), "bracts | description")
}
bracteoles <- function(raw, x) {
  C(raw, v("flower_bracteole_length", x), "bracteoles | description")
}
pedicels <- function(raw, x) {
  C(raw, v("pedicel_length", x), "pedicel | description")
}
bisexual <- C("Flowers bisexual", k("flower_structural_sex_type"))
sepals <- function(raw, x) {
  C(raw, lw("flower_sepal", x), "sepals | description")
}
petals <- function(raw, x) C(raw, lw("flower_petal", x))
stamens <- function(raw, x, em = NA) {
  C(raw, v("flower_stamen_length", x, em = em))
}
filaments <- function(raw, x, em = NA) {
  C(raw, v("flower_filament_length", x, em = em))
}
anthers <- function(raw, x, em = NA) {
  C(
    raw,
    v("flower_anther_length", x, em = em),
    "anthers | size | width"
  )
}
anthers_across <- C(
  "anthers c. 0.5 mm across",
  "anthers | size | across"
)
# One locule per carpel in Crypteronia and Dactylocladus (question 1).
ovary <- function(raw, locules, across, em = NA) {
  C(
    raw,
    n("flower_structural_carpels_count", locules, em = em),
    v("flower_ovary_width", across, em = em)
  )
}
styles <- function(raw, x, em = NA) {
  C(raw, v("flower_style_length", x, em = em), "style | description")
}
stigmas <- function(raw) C(raw, "stigma | shape")
seeds_base <- C(
  "Seeds inserted at the base of the septum",
  "seed | arrangement"
)
wing <- function(raw) {
  C(raw, k("dispersal_appendage", "wing", "wings"), "seed wing | shape")
}

family <- taxon(
  "Crypteroniaceae",
  "family",
  P(135),
  C("Trees", k("plant_growth_form")),
  C(
    "Twigs with swollen nodes marked by a transverse line, internodes finely ridged or winged",
    "twigs | shape | nodes and internodes"
  ),
  C(
    "Leaves simple, opposite, pinnately veined",
    k("leaf_compoundness"),
    k("leaf_phyllotaxis"),
    "leaf | venation"
  ),
  C(
    "stipules absent (except in saplings)",
    k("leaf_stipule_presence", "absent", "stipule_absent")
  ),
  # Split here and in Crypteronia: "many" in a clause stops the copy-down.
  C(
    "Inflorescences terminal and axillary panicles",
    k("inflorescence_type")
  ),
  C("few- to many-branched", "inflorescence | branching"),
  C(
    "Flowers bisexual or unisexual (plant dioecious)",
    k("flower_structural_sex_type"),
    "plant | sex | dioecious, scored on Crypteronia paniculata"
  ),
  C("radially symmetrical", k("flower_perianth_symmetry")),
  C("4--5-merous", n("flower_perianth_merism", "4--5")),
  C(
    "sepals valvate, triangular, persistent or caducous",
    "sepals | description"
  ),
  C(
    "petals present or absent (in Crypteronia), if present, valvate or rarely imbricate, alternate with the sepals, in bud hood-shaped and enveloping the stamens, caducous",
    "petals | description"
  ),
  C(
    "stamens inflexed in bud, persistent or caducous",
    "stamens | description"
  ),
  C(
    "in one or two epipetalous whorls",
    n("flower_androecium_structural_whorls_count", "1--2"),
    "stamens | arrangement | epipetalous"
  ),
  C("filaments sometimes very short", "filaments | size"),
  C(
    "connective broadly to narrowly divergent, conduplicate or not, sometimes with a dorsal tubercle or a large outgrowth",
    "anther connective | description"
  ),
  C(
    "anthers adnate, linear to suborbicular",
    "anthers | fusion | adnate",
    "anthers | shape"
  ),
  C(
    "lengthwise dehiscent",
    k("flower_anther_dehiscence", "lengthwise_dehiscent", "longitudinal_slit")
  ),
  C("introrse", k("flower_anther_orientation")),
  C(
    "ovary superior or inferior",
    k("flower_ovary_position", "superior inferior", "superior inferior")
  ),
  C(
    "2--4(--5)-carpellate, 1--6-locular",
    n("flower_structural_carpels_count", "2--4(--5)"),
    "ovary | count | locules"
  ),
  C("septa not or rarely only partly connate", "ovary | fusion | septa"),
  C(
    "style terminal, terete, mostly persistent",
    style_shape("terete"),
    "style | persistence"
  ),
  stigmas("stigmas capitate to punctate"),
  C(
    "ovules inserted horizontally or vertically on the septum, 1 to many per locule, anatropous",
    "ovules | description"
  ),
  C(
    "placentation parietal, septal or basal",
    k("flower_gynoecium_placentation", "parietal basal", "parietal basal"),
    "ovary | arrangement | septal placentation has no level"
  ),
  C(
    "Fruit a chartaceous to woody capsule",
    k("fruit_type"),
    k("fruit_constitution", "chartaceous woody", "chartaceous woody")
  ),
  C("subglobose to ellipsoid", k("fruit_shape")),
  C("impressed at the septum", "fruit | surface"),
  C(
    "loculicidally dehiscent into 2--6 valves",
    k("fruit_dehiscence", "dehiscent", "dehiscent"),
    "fruit | count | valves"
  ),
  C(
    "sometimes with persistent style and stigma at the apex (Crypteronia)",
    "fruit | persistence | style and stigma"
  ),
  C(
    "Seeds 1 to many, compressed-ellipsoid",
    k("seed_shape", "compressed-ellipsoid", "ellipsoid_flattened"),
    "seed | count"
  ),
  C(
    "located basally, apically, centrally or laterally within its membranous wing",
    k("dispersal_appendage", "wing", "wings"),
    "seed | arrangement | position in the wing"
  ),
  C(
    "raphe running freely within the wing; embryo straight",
    "seed | description | raphe and embryo"
  )
)

axinandra <- taxon(
  "Axinandra",
  "genus",
  P(136),
  C("Trees", k("plant_growth_form")),
  C(
    "Leaves: apex acuminate to caudate or cuspidate",
    k("leaf_apex_shape"),
    "leaf | shape | apex caudate and cuspidate have no level"
  ),
  midrib("midrib flattened above, prominent beneath"),
  C(
    "lateral veins ascending and joining to form looped marginal veins",
    "lateral veins | arrangement | looping"
  ),
  P(137),
  fine_veins("prominent on one or both sides"),
  leaf_glabrous,
  C(
    "Inflorescences terminal or axillary, erect, few-branched",
    k("inflorescence_type"),
    "inflorescence | branching"
  ),
  axes("axes more or less angular"),
  C("bracts triangular", "bracts | shape"),
  C(
    "bracteoles 3 per flower, the two lateral ones often tiny",
    "bracteoles | count",
    "bracteoles | size"
  ),
  bisexual,
  C(
    "receptacle pubescent in flower, glabrous in fruit",
    "receptacle | indumentum"
  ),
  C(
    "sepals (4--)5, caducous in fruit",
    n("flower_perianth_merism", "(4--)5"),
    "sepals | persistence"
  ),
  C(
    "petals, (4--)5, flimsy, valvate-connate or imbricate-conduplicate or imbricate-contorted, more or less connate or coherent and dropping simultaneously as a unit",
    "petals | description"
  ),
  C(
    "stamens (8--)10, 1.5--3.5 mm long, caducous",
    n("flower_fertile_stamens_count", "(8--)10"),
    v("flower_stamen_length", "1.5--3.5 mm"),
    "stamens | persistence"
  ),
  C("filaments terete to more or less flattened", "filaments | shape"),
  C(
    "connective divergent, with distinct dorsal tubercle",
    "anther connective | description"
  ),
  C("anthers broadly linear at apex", "anthers | shape"),
  C("ovary inferior", k("flower_ovary_position", "inferior", "inferior")),
  C(
    "(2--)3-carpellate, (4--)6-locular, glabrous",
    n("flower_structural_carpels_count", "(2--)3"),
    "ovary | count | locules",
    "ovary | indumentum"
  ),
  C(
    "ovules 1 or 2 per locule, inserted basally to the septum",
    "ovules | count | per locule, two locules per carpel",
    "ovules | arrangement"
  ),
  C(
    "style (subulate-)terete, sometimes protruding from mature buds, glabrous, caducous in fruit",
    style_shape("subulate terete"),
    "style | description"
  ),
  stigmas("stigmas punctate"),
  C(
    "Fruits large, woody, globose to ellipsoid",
    k("fruit_constitution"),
    k("fruit_shape"),
    "fruit | size | large"
  ),
  C(
    "splitting into 2--6 valves in the apical part that protrudes from the enlarged receptacle",
    k("fruit_dehiscence", "splitting", "dehiscent"),
    "fruit | count | valves"
  ),
  C(
    "receptacle with distinct encircling rim; valves triangular, coarse, glabrous",
    "fruit | description | receptacle and valves"
  ),
  C(
    "Seeds few, depressed-ellipsoid",
    k("seed_shape", "depressed-ellipsoid", "ellipsoid_flattened"),
    "seed | count"
  ),
  wing("located basally and obliquely in the narrowly oblong wing"),
  C("raphe running along the embryo", "seed | description | raphe")
)

alata <- taxon(
  "Axinandra alata",
  "species",
  region = region,
  P(137),
  C("Tree", k("plant_growth_form")),
  twigs_glabrous,
  C(
    "internodes terete at base, becoming acutely quadrangular upwards with 4 gradually widening wings towards the nodes",
    k(
      "stem_shape",
      "terete quadrangular winged",
      "terete angular winged",
      em = "twigs"
    )
  ),
  C(
    "wings 1--3 mm wide, ending in acute, often upward- curved processes",
    "twigs | size | wings"
  ),
  dried("Leaves drying brown-green above, brown below"),
  C("chartaceous", k("leaf_constitution")),
  C(
    "oblong, 5-10 x 3--5 cm",
    k("leaf_shape"),
    lw("leaf", "5--10 x 3--5 cm")
  ),
  C("base rounded", k("leaf_base_shape")),
  C("apex cuspidate", "leaf | shape | apex cuspidate has no level"),
  acumen("acumen 0.3--0.7 cm long"),
  midrib(
    "midrib flattened on the upper leaf surface, raised on the lower surface"
  ),
  veins(
    "lateral veins 12--14 pairs, distinctly looping towards the margin"
  ),
  P(138),
  C("flattened above, raised below", "lateral veins | surface | relief"),
  fine_veins(
    "intercostal veins prominent on both surfaces, distinctly reticulate"
  ),
  leaf_glabrous,
  petioles(
    "petioles 3--5 mm long, 1--2 mm thick, glabrous",
    "3--5 mm",
    "1--2 mm"
  ),
  inflorescences(
    "Inflorescences axillary, 8--15 cm long",
    "axillary",
    "8--15 cm"
  ),
  axes(
    "main axes 1--1.2 mm thick, ultimate branches 5--7 cm long, rachis pubescent"
  ),
  bracts("bracts c. 1 mm long, sparsely pubescent, caducous", "c. 1 mm"),
  bracteoles(
    "bracteoles of median flowers 1--1.5 mm long, narrowly triangular, densely hairy, persistent",
    "1--1.5 mm"
  ),
  pedicels("pedicels 1--2 mm long, c. 0.5 mm thick, pubescent", "1--2 mm"),
  sepals(
    "Flowers: sepals 0.5--0.8 x 1--1.5 mm, triangular, glabrous inside, pubescent outside",
    "0.5--0.8 x 1--1.5 mm"
  ),
  petals("petals 3.5--4 x 1--1.5 mm", "3.5--4 x 1--1.5 mm"),
  filaments("filaments 1.5--2 mm long", "1.5--2 mm"),
  styles("styles 3--5 mm long, protruding from mature buds", "3--5 mm"),
  C("Fruits not seen", "fruit | presence | not seen")
)

beccariana <- taxon(
  "Axinandra beccariana",
  "species",
  region = region,
  P(138),
  C("Tree", k("plant_growth_form")),
  C("Twigs glabrous to minutely pubescent", k("stem_hairs")),
  no_wings,
  C("Leaves glabrous", k("leaf_hairs_adult_leaves")),
  dried("drying green- brown on both surfaces"),
  C("chartaceous", k("leaf_constitution")),
  C(
    "elliptic to ovate, 5--10 x 2--5 cm",
    k("leaf_shape"),
    lw("leaf", "5--10 x 2--5 cm")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C("apex acuminate to acute", k("leaf_apex_shape")),
  acumen("acumen 0.3--0.5 cm long, tip acute"),
  midrib(
    "midrib flattened on the upper leaf surface, raised on the lower leaf surface"
  ),
  veins(
    "lateral veins 8--12 pairs, looping towards the margin, flattened above, slightly raised below"
  ),
  fine_veins(
    "intercostal veins obscure and faintly reticulate on both sides, glabrous"
  ),
  petioles("petioles 5--8 mm long, 1--2 mm thick", "5--8 mm", "1--2 mm"),
  inflorescences(
    "Inflorescences axillary to terminal, 5--20 cm long",
    "axillary terminal",
    "5--20 cm"
  ),
  axes(
    "main axes 0.3--0.5 mm thick, ultimate branches 4.5--7 cm long, rachis sparsely pubescent to glabrous"
  ),
  bracts("bracts 1--4 mm long, subglabrous, persistent", "1--4 mm"),
  bracteoles(
    "bracteoles of median flowers 0.5--1 mm long, narrowly triangular to triangular",
    "0.5--1 mm"
  ),
  pedicels("pedicels 1--2.5 mm long, c. 0.5 mm thick", "1--2.5 mm"),
  sepals(
    "Flowers: sepals c. 0.5 x 1 mm, triangular, glabrous inside, subglabrous to glabrous outside",
    "c. 0.5 x 1 mm"
  ),
  petals("petals c. 3 x 1 mm", "c. 3 x 1 mm"),
  filaments("filaments 1--1.5 mm long", "1--1.5 mm"),
  styles(
    "styles c. 2 mm long, hardly or not protruding from mature buds",
    "c. 2 mm"
  ),
  C("Fruits 1.5--2 x 1--1.5 cm", lw("fruit", "1.5--2 x 1--1.5 cm")),
  C("valves c. 0.8 cm long", "fruit | size | valves"),
  C("Seeds not seen", "seed | presence | not seen")
)

coriacea <- taxon(
  "Axinandra coriacea",
  "species",
  region = region,
  P(138),
  habit("Tree to 55 m tall, 90 cm diameter", "to 55 m", "to 90 cm"),
  buttresses("buttresses to 2 m tall and 0.5 m wide"),
  C(
    "Bark grey-brown, smooth to flaky",
    k("bark_colour"),
    k("bark_texture")
  ),
  inner_bark("inner bark pale brown to red-brown"),
  sapwood("Sapwood whitish to brown"),
  # The figure on p. 139 splits this clause.
  C("Twigs glabrous to sparsely hairy", k("stem_hairs")),
  P(140),
  no_wings,
  dried("Leaves drying greenish to dark brown above, brown below"),
  C("coriaceous to subcoriaceous", k("leaf_constitution")),
  C(
    "glabrous above, sparsely hairy to glabrous below",
    k("leaf_hairs_adult_leaves", "hairy glabrous", "hairy glabrous")
  ),
  C(
    "elliptic to ovate-elliptic, 5-- 15 x 1.5--7 cm",
    k("leaf_shape"),
    lw("leaf", "5--15 x 1.5--7 cm")
  ),
  C("base cuneate to rounded", k("leaf_base_shape")),
  C(
    "apex acuminate to caudate",
    k("leaf_apex_shape"),
    "leaf | shape | apex caudate has no level"
  ),
  acumen("acumen 0.5--1 cm long, tip obtuse"),
  midrib(
    "midrib flattened on the upper leaf surface, raised on the lower leaf surface"
  ),
  veins(
    "lateral veins 6--12 pairs, looping towards the margin, flattened above, slightly raised below"
  ),
  fine_veins(
    "intercostal veins prominent and distinctly reticulate on both sides"
  ),
  petioles(
    "petioles 3--7 mm long, 1--2 mm thick, glabrous or sparsely hairy",
    "3--7 mm",
    "1--2 mm"
  ),
  inflorescences(
    "Inflorescences axillary to terminal, 2.5--5 cm long",
    "axillary terminal",
    "2.5--5 cm"
  ),
  axes(
    "main axes 1--2 mm thick, angular, ultimate branches 1.5--4 cm long, rachis densely pubescent"
  ),
  bracts("bracts 0.25--1 mm long, subglabrous", "0.25--1 mm"),
  bracteoles(
    "bracteoles of median flowers 0.25--1 mm long, triangular",
    "0.25--1 mm"
  ),
  pedicels("pedicels 1--2 mm long, c. 1 mm thick", "1--2 mm"),
  sepals(
    "Flowers: sepals 0.5--1 x 1--1.5 mm, triangular, glabrous inside, densely to sparsely pubescent outside",
    "0.5--1 x 1--1.5 mm"
  ),
  petals("petals c. 6 x 1.5 mm", "c. 6 x 1.5 mm"),
  filaments("filaments 1.5--2 mm long", "1.5--2 mm"),
  styles("styles 3--5 mm long, protruding from mature buds", "3--5 mm"),
  C("Fruits 1.2--4 x 1--3 cm", lw("fruit", "1.2--4 x 1--3 cm")),
  C(
    "valves 5--6, 0.5--1.7 x 0.3--0.7 cm",
    "fruit | count | valves",
    "fruit | size | valves"
  ),
  wing("Seeds: wings broadly obtuse at apex")
)

crypteronia <- taxon(
  "Crypteronia",
  "genus",
  P(140),
  C("Medium-sized to large trees", k("plant_growth_form")),
  C(
    "buttresses sometimes present",
    k("stem_base_form", q = "sometimes")
  ),
  C(
    "Twigs with nodes somewhat swollen, glabrous to pubescent",
    k("stem_hairs"),
    "twigs | shape | nodes"
  ),
  C("Stipules absent or very small", "stipules | presence"),
  C(
    "Leaves coriaceous, subcoriaceous to chartaceous",
    k("leaf_constitution")
  ),
  C(
    "apex acute, acuminate to caudate",
    k("leaf_apex_shape"),
    "leaf | shape | apex caudate has no level"
  ),
  midrib("midrib flattened or sunken above"),
  C(
    "lateral veins distinctly to vaguely looping",
    "lateral veins | arrangement | looping"
  ),
  fine_veins("intercostal veins prominent on one or both sides"),
  C("glabrous to pubescent", k("leaf_hairs_adult_leaves")),
  C(
    "Inflorescences terminal and/or axillary panicles",
    k("inflorescence_type")
  ),
  C(
    "branching 1--3 orders, many-flowered",
    "inflorescence | branching",
    "inflorescence | count | many flowers"
  ),
  C("bracts 1 per flower", "bracts | count"),
  C(
    "Flowers bisexual or unisexual (only in C. paniculata)",
    k("flower_structural_sex_type")
  ),
  C("sepals persistent even in fruit", "sepals | persistence"),
  C("petals absent", "petals | presence"),
  C(
    "stamens or staminodes 5, as many as sepals, persistent",
    n("flower_fertile_stamens_count", "5"),
    "stamens | persistence"
  ),
  C(
    "functional stamens 1.5--4 mm long, glabrous",
    v("flower_stamen_length", "1.5--4 mm"),
    "stamens | indumentum"
  ),
  C("filaments flattened", "filaments | shape"),
  C(
    "connective tissue divergent, anthers apically or laterally attached to the connective",
    "anther connective | description"
  ),
  C(
    "ovary superior, 2--4-locular",
    k("flower_ovary_position", "superior", "superior"),
    n("flower_structural_carpels_count", "2--4")
  ),
  C(
    "ovules many per locule, inserted horizontally or vertically (basally) to the septum",
    "ovules | count",
    "ovules | arrangement"
  ),
  C(
    "style terete, glabrous to hairy",
    style_shape("terete"),
    "style | indumentum"
  ),
  stigmas("stigmas capitate to punctate"),
  C(
    "Fruits small, hardly larger than the flowers, chartaceous",
    k("fruit_constitution", "chartaceous", "chartaceous"),
    "fruit | size | small"
  ),
  C(
    "typically with persistent styles and stigmas",
    "fruit | persistence | style and stigma"
  ),
  C("subglobose to ovoid-ellipsoid", k("fruit_shape")),
  C("impressed at the septa", "fruit | surface"),
  C(
    "splitting loculicidally into 2--4 valves, styles and stigmas adhering at apex",
    k("fruit_dehiscence", "splitting", "dehiscent"),
    "fruit | count | valves"
  ),
  C(
    "Seeds many, tiny, ovoid-ellipsoid",
    k("seed_shape"),
    "seed | count",
    "seed | size | tiny"
  ),
  C(
    "inserted on the septum or at the base of the septum",
    "seed | arrangement"
  ),
  wing("wing membranous, acute to obtuse at base or apex"),
  C(
    "raphe running closely along the embryo",
    "seed | description | raphe"
  )
)

borneensis <- taxon(
  "Crypteronia borneensis",
  "species",
  region = region,
  P(142),
  habit(
    "Medium-sized tree to 25 m tall, 45 cm diameter",
    "to 25 m",
    "to 45 cm"
  ),
  C("Bark greyish brown, smooth", k("bark_colour"), k("bark_texture")),
  inner_bark("inner bark brown to greyish"),
  sapwood("Sapwood yellowish white to brown"),
  twigs_glabrous,
  dried("Leaves drying dark brown to green- brown on both sides"),
  C("coriaceous to subcoriaceous", k("leaf_constitution")),
  C(
    "broadly ovate, ovate-elliptic to elliptic, 10--26 x 4-- 20 cm",
    k("leaf_shape"),
    lw("leaf", "10--26 x 4--20 cm")
  ),
  C("base cordate, rounded to cuneate", k("leaf_base_shape")),
  C("apex acute to acuminate", k("leaf_apex_shape")),
  acumen("acumen 0.5--1.0 cm long"),
  midrib(
    "midrib distincly sunken on the upper surface, distinctly raised on the lower leaf surface"
  ),
  veins(
    "lateral veins 8--15 pairs, distinctly looping towards the margin, sunken to flattened above, distinctly raised below"
  ),
  fine_veins(
    "intercostal veins obscure above, prominent below, laxly reticulate"
  ),
  leaf_glabrous,
  petioles(
    "petioles 0.5--2 cm long, 2--5 mm thick, glabrous",
    "0.5--2 cm",
    "2--5 mm"
  ),
  inflorescences(
    "Inflorescences terminal or in the axils of fallen leaves on older branches, 14--25 cm long",
    "terminal axillary",
    "14--25 cm"
  ),
  axes(
    "branching to the 2nd or 3rd order, main axis 2--4 mm thick, ultimate branches 5--15 cm long, rachis pubescent"
  ),
  bracts(
    "bracts 2.5--9 mm long, triangular, subglabrous, persistent",
    "2.5--9 mm"
  ),
  bisexual,
  bracteoles(
    "bracteoles (0.5--) 1--2 mm long, narrowly triangular to subulate, sparsely hairy, persistent",
    "(0.5--)1--2 mm"
  ),
  pedicels(
    "pedicels 0.5--2 mm long, c. 0.5 mm thick, minutely papillose or pubescent",
    "0.5--2 mm"
  ),
  sepals(
    "sepals triangular, densely tomentose inside, minutely papillose or tomentose outside, 0.5--1.5 x 0.5--1.5 mm",
    "0.5--1.5 x 0.5--1.5 mm"
  ),
  stamens("stamens 1.5--2.5 mm long", "1.5--2.5 mm"),
  filaments("filaments 1--2 mm long", "1--2 mm"),
  anthers("anthers 0.25--0.5 x 0.2--0.8 mm", "0.25--0.5 mm"),
  ovary("ovary 3(--4)-locular, 1--2 mm across", "3(--4)", "1--2 mm"),
  styles(
    "styles 1--3.5 mm long, minutely densely papillose or tomentose",
    "1--3.5 mm"
  ),
  stigmas("stigmas capitate"),
  C(
    "Fruits subglobose, papillose to densely tomentose",
    k("fruit_shape"),
    k("fruit_surface_hairs", "tomentose", "hairy"),
    "fruit | surface | papillose"
  ),
  seeds_base,
  wing("wing broadly obtuse at apex, tapered or acute at base")
)

elegans <- taxon(
  "Crypteronia elegans",
  "species",
  region = region,
  P(142),
  habit(
    "Medium-sized tree to 27 m tall, 75 cm diameter",
    "to 27 m",
    "to 75 cm"
  ),
  buttresses("buttresses to 1.5 m tall and 1.5 m wide"),
  C(
    "Bark reddish brown to blackish, flaky",
    k("bark_colour"),
    k("bark_texture")
  ),
  inner_bark("inner bark red with deep yellow"),
  sapwood("Sapwood orange- straw-coloured"),
  twigs_glabrous,
  dried("Leaves drying dark brown to brown on both sides"),
  C("subcoriaceous", k("leaf_constitution")),
  C(
    "narrowly elliptic, 7-- 12 x 2--5 cm",
    k("leaf_shape"),
    lw("leaf", "7--12 x 2--5 cm")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C(
    "apex acuminate to caudate",
    k("leaf_apex_shape"),
    "leaf | shape | apex caudate has no level"
  ),
  acumen("acumen 0.5--1.8 cm long"),
  midrib(
    "midrib flattened on the upper leaf surface, raised on the lower leaf surface"
  ),
  veins(
    "lateral veins 8--10 pairs, looping towards the margin, flattened at both sides"
  ),
  fine_veins(
    "intercostal veins prominent and distinctly reticulate or tessellate on both sides"
  ),
  leaf_glabrous,
  petioles("petioles 1--2 cm long, 1--1.5 mm thick", "1--2 cm", "1--1.5 mm"),
  inflorescences(
    "Inflorescences terminal and axillary, up to 24 cm long",
    "terminal axillary",
    "to 24 cm"
  ),
  axes(
    "branching to the 1st or 2nd order, main axis 1--2 mm thick, ultimate branches 7--18 cm long, rachis puberulose"
  ),
  bracts("bracts 0.5--1 mm long, early caducous", "0.5--1 mm"),
  bisexual,
  C(
    "bracteoles 0.5--1.5 mm, narrowly triangular, usually caducous",
    v(
      "flower_bracteole_length",
      "0.5--1.5 mm",
      note = "Dimension not named; read as the length, as in the other species."
    ),
    "bracteoles | description"
  ),
  pedicels(
    "pedicels 0.5--1.5 mm long, c. 0.5 mm thick, puberulose",
    "0.5--1.5 mm"
  ),
  sepals(
    "sepals triangular, sparsely puberulose outside, densely puberulose inside, 0.5--1 x 0.75--1 mm",
    "0.5--1 x 0.75--1 mm"
  ),
  stamens("stamens 1.5--2.5 mm long", "1.5--2.5 mm"),
  filaments("filaments 1--2 mm long", "1--2 mm"),
  anthers_across,
  ovary("ovary 3-locular, 1.5--2 mm across", "3", "1.5--2 mm"),
  styles("styles 1--3 mm long, glabrous", "1--3 mm"),
  stigmas("stigmas punctate"),
  C(
    "Fruits ellipsoid, glabrous to subglabrous",
    k("fruit_shape"),
    k("fruit_surface_hairs")
  ),
  seeds_base,
  wing("wing tapered at base and apex")
)

glabriflora <- taxon(
  "Crypteronia glabriflora",
  "species",
  region = region,
  P(143),
  habit("Tree to 20 m tall, 40 cm diameter", "to 20 m", "to 40 cm"),
  C(
    "Bark reddish brown, cracking",
    k("bark_colour"),
    "bark | texture | cracking has no level"
  ),
  inner_bark("inner bark reddish"),
  sapwood("Sapwood pale yellowish brown"),
  twigs_glabrous,
  dried("Leaves drying dark brown to brown above, pale brown below"),
  C("coriaceous", k("leaf_constitution")),
  C(
    "ovate-elliptic to elliptic, 7--20 x 3--8 cm",
    k("leaf_shape"),
    lw("leaf", "7--20 x 3--8 cm")
  ),
  C("base cordate to rounded", k("leaf_base_shape")),
  C("apex shortly acute", k("leaf_apex_shape")),
  acumen("acumen 0.1--0.4 cm long"),
  midrib(
    "midrib flattened on the upper leaf surface, slightly raised on the lower leaf surface"
  ),
  veins(
    "lateral veins 8--10 pairs, looping towards the margin, flattened above, flattened to slightly raised below"
  ),
  fine_veins(
    "intercostal veins prominent and laxly reticulate on both sides"
  ),
  leaf_glabrous,
  petioles(
    "petioles 0.4--1 cm long, 2--3 mm thick, glabrous",
    "0.4--1 cm",
    "2--3 mm"
  ),
  inflorescences(
    "Inflorescences terminal and in the axils of fallen leaves on older branches, 12--20 cm long",
    "terminal axillary",
    "12--20 cm"
  ),
  axes(
    "branching to the 1st or 2nd order, main axis 1--2 mm thick, ultimate branches 5--20 cm long, rachis puberulose"
  ),
  bracts(
    "bracts 0.5--1 mm long, triangular, glabrous, caducous",
    "0.5--1 mm"
  ),
  bisexual,
  bracteoles(
    "bracteoles 0.5--1 mm long, narrowly triangular, pubescent, persistent",
    "0.5--1 mm"
  ),
  pedicels(
    "pedicels 1-- 1.5 mm long, c. 0.5 mm thick, glabrous",
    "1--1.5 mm"
  ),
  C(
    "sepals triangular, connate, forming a dome-like structure even in the mature flower",
    k("flower_sepal_fusion", "connate", "connate"),
    "sepals | shape"
  ),
  sepals(
    "glabrous on both sides, slightly hairy at margin below, 1--1.5 x 1--1.5 mm",
    "1--1.5 x 1--1.5 mm"
  ),
  stamens("stamens 3--4 mm long", "3--4 mm"),
  filaments("filaments 2.5--3.5 mm long", "2.5--3.5 mm"),
  anthers_across,
  ovary("ovary 3-locular, 1--1.5 mm across", "3", "1--1.5 mm"),
  C("densely minutely papillose", "ovary | surface"),
  styles("styles 2--4.5 mm long, glabrous", "2--4.5 mm"),
  stigmas("stigmas punctate"),
  C(
    "Fruits subglobose, minutely papillose",
    k("fruit_shape"),
    "fruit | surface | papillose"
  ),
  seeds_base,
  wing("wing broadly obtuse at apex, narrowly obtuse at base")
)

griffithii <- taxon(
  "Crypteronia griffithii",
  "species",
  region = region,
  P(143),
  habit(
    "Medium-sized to large tree to 40 m tall, 70 cm diameter",
    "to 40 m",
    "to 70 cm"
  ),
  buttresses("buttresses to 0.6 m tall and 0.6 m wide"),
  C(
    "Bark brownish to grey, smooth to fissured or flaky",
    k("bark_colour"),
    k("bark_texture")
  ),
  inner_bark("inner bark brown to red"),
  sapwood("Sapwood white to yellow or pale brown"),
  twigs_glabrous,
  dried(
    "Leaves drying green-brown to brown or dark brown on both sides"
  ),
  C("coriaceous", k("leaf_constitution")),
  C(
    "elliptic to ovate-elliptic, 9--40 x 4--15 cm",
    k("leaf_shape"),
    lw("leaf", "9--40 x 4--15 cm")
  ),
  C("base cordate to rounded", k("leaf_base_shape")),
  C("apex shortly acute", k("leaf_apex_shape")),
  P(145),
  acumen("acumen 0.1--0.4 cm long"),
  midrib(
    "midrib flattened on the upper leaf surface, raised on the lower leaf surface"
  ),
  veins(
    "lateral veins 8--10(--14) pairs, flattened above, raised below, looping towards the margin"
  ),
  fine_veins("intercostal veins prominent and laxly reticulate beneath"),
  leaf_glabrous,
  petioles(
    "petioles 0.5--1.5 cm long, 3--7 mm thick, glabrous",
    "0.5--1.5 cm",
    "3--7 mm"
  ),
  inflorescences(
    "Inflorescences in the axils of fallen leaves on older branches, 20--45 cm long",
    "axillary",
    "20--45 cm"
  ),
  axes(
    "branching to the 1st or 2nd order, main axis 2--3 mm thick, ultimate branches (15--)20--40 cm long, rachis densely pubescent"
  ),
  bracts(
    "bracts 0.5--1 mm long, triangular, hairy, persistent to caducous",
    "0.5--1 mm"
  ),
  bisexual,
  bracteoles(
    "bracteoles 0.5--1 mm long, triangular with slender tip",
    "0.5--1 mm"
  ),
  pedicels(
    "pedicels 0.1--0.5 mm long, 0.5--1 mm thick, densely pubescent",
    "0.1--0.5 mm"
  ),
  sepals(
    "sepals triangular, broadly spread open in the mature flower, densely to sparsely pubescent on both sides, 1--2 x 1--1.5 mm",
    "1--2 x 1--1.5 mm"
  ),
  stamens("stamens 2--3.5 mm long", "2--3.5 mm"),
  filaments("filaments 1.5--3 mm long", "1.5--3 mm"),
  anthers_across,
  ovary("ovary 3-locular, 1.5--2 mm across", "3", "1.5--2 mm"),
  C("sparsely pubescent", "ovary | indumentum"),
  styles(
    "styles (2--)3--4 mm long, sparsely pubescent at base, glabrous at upper part",
    "(2--)3--4 mm"
  ),
  stigmas("stigmas punctate"),
  C(
    "Fruits subglobose, sparsely pubescent",
    k("fruit_shape"),
    k("fruit_surface_hairs")
  ),
  seeds_base,
  wing("wing tapered or acute at apex, narrowly rectangular at base")
)

macrophylla <- taxon(
  "Crypteronia macrophylla",
  "species",
  region = region,
  P(145),
  habit(
    "Medium-sized tree to 25 m tall, 60 cm diameter",
    "to 25 m",
    "to 60 cm"
  ),
  C(
    "Bark greyish to pale yellowish brown, smooth to flaky",
    k("bark_colour"),
    k("bark_texture")
  ),
  inner_bark("inner bark orange"),
  twigs_glabrous,
  dried("Leaves drying greenish brown above, brown below"),
  C("coriaceous", k("leaf_constitution")),
  C(
    "oblong to ovate-oblong, 18--45 x 8--15 cm",
    k("leaf_shape"),
    lw("leaf", "18--45 x 8--15 cm")
  ),
  C("base cordate to slightly rounded", k("leaf_base_shape")),
  C("apex acute", k("leaf_apex_shape")),
  acumen("acumen c. 0.5 mm long"),
  midrib(
    "midrib flattened on the upper leaf surface, distinctly raised on the lower leaf surface"
  ),
  veins(
    "lateral veins 10--20 pairs, flattened above, raised below, distinctly to vaguely looping towards the margin"
  ),
  fine_veins(
    "intercostal veins prominent and distinctly reticulate to tessellate on both sides"
  ),
  leaf_glabrous,
  petioles(
    "petioles 1--1.5 cm long, 2--5 mm thick, glabrous",
    "1--1.5 cm",
    "2--5 mm"
  ),
  inflorescences(
    "Inflorescences in the axils of leaves on older nodes, 30--40 cm long",
    "axillary",
    "30--40 cm"
  ),
  axes(
    "branching to the 2nd or 3rd order, main axis 3--5 mm thick, rachis pubescent"
  ),
  bracts(
    "bracts 0.5--1 mm long, triangular, short-hairy, caducous",
    "0.5--1 mm"
  ),
  bisexual,
  bracteoles("bracteoles 0.5--1 mm long, narrowly triangular", "0.5--1 mm"),
  pedicels(
    "pedicels 1.5--2 mm long, c. 0.5 mm thick, densely thinly pubescent",
    "1.5--2 mm"
  ),
  C(
    "sepals triangular, 0.5--1 mm across, pubescent on both surfaces",
    v("flower_sepal_width", "0.5--1 mm"),
    "sepals | description"
  ),
  stamens("stamens 1.5--3 mm long", "1.5--3 mm"),
  filaments("filaments 1--2.5 mm long", "1--2.5 mm"),
  anthers("anthers 0.5--1 x 0.5--1 mm", "0.5--1 mm"),
  ovary("ovary (3--)4-locular, 1--2.5 mm across", "(3--)4", "1--2.5 mm"),
  C("densely pubescent to thinly tomentose", "ovary | indumentum"),
  styles("styles 0.2--3 mm long, densely pubescent", "0.2--3 mm"),
  stigmas("stigmas punctate"),
  C(
    "Fruits subglobose, pubescent",
    k("fruit_shape"),
    k("fruit_surface_hairs")
  ),
  seeds_base,
  wing("wing acute at base and apex")
)

male <- "male flower"
female <- "female flower"
paniculata <- taxon(
  "Crypteronia paniculata var. paniculata",
  "variety",
  region = region,
  P(146),
  C(
    "Tree to 36 m tall, 105 m diameter",
    k("plant_growth_form"),
    v("plant_height", "to 36 m"),
    "bole | size | diameter printed in m, a misprint"
  ),
  buttresses("buttresses to 1.5 m tall, 1.2 m wide"),
  C(
    "Bark brown to grey-brown, finely fissured to scaly",
    k("bark_colour"),
    k("bark_texture"),
    "bark | texture | scaly has no level"
  ),
  inner_bark("inner bark brown"),
  sapwood("Sapwood light brown to yellowish white"),
  twigs_glabrous,
  dried(
    "Leaves drying deep brown to brown-green above and greenish-brown below"
  ),
  C("chartaceous", k("leaf_constitution")),
  C(
    "ovate- elliptic to elliptic, 6--21 x 3--10(--12) cm",
    k("leaf_shape"),
    lw("leaf", "6--21 x 3--10(--12) cm")
  ),
  C(
    "base cuneate to sometimes rounded",
    k("leaf_base_shape", "cuneate", "cuneate", q = "usually"),
    k("leaf_base_shape", "rounded", "rounded", q = "sometimes")
  ),
  C("apex shortly to narrowly acuminate", k("leaf_apex_shape")),
  acumen("acumen 0.2--1.5 cm long"),
  midrib(
    "midrib flattened on the upper leaf surface, raised on the lower leaf surface"
  ),
  veins(
    "lateral veins 7--10 pairs, flattened, vaguely looping towards the apex"
  ),
  fine_veins(
    "intercostal veins obscure on both sides, laxly reticulate"
  ),
  leaf_glabrous,
  petioles(
    "petioles 0.2--0.8 cm long, 1--2 mm thick, glabrous",
    "0.2--0.8 cm",
    "1--2 mm"
  ),
  inflorescences(
    "Inflorescences axillary and/or terminal, 9--30 cm long",
    "axillary terminal",
    "9--30 cm"
  ),
  axes(
    "branches to the 1st or 2nd order, main axis 1-- 1.5 mm thick, ultimate branches 10--20 cm long, rachis puberulose"
  ),
  bracts("bracts c. 0.5 mm long, triangular, glabrous, caducous", "c. 0.5 mm"),
  C(
    "Flowers unisexual (plants dioecious)",
    k("flower_structural_sex_type"),
    k("sex_type")
  ),
  bracteoles(
    "bracteoles (0.5--)1--1.5 mm long, narrowly triangular to subulate, glabrous",
    "(0.5--)1--1.5 mm"
  ),
  pedicels(
    "pedicels 1--1.5 mm long, c. 0.5 mm thick, glabrous",
    "1--1.5 mm"
  ),
  sepals(
    "sepals triangular, densely to sparsely puberulose inside, papillose to subglabrous outside, 0.5--1.5 x 0.5--1 mm",
    "0.5--1.5 x 0.5--1 mm"
  ),
  stamens("males: stamens 2--4 mm long", "2--4 mm", em = male),
  filaments("filaments 1.5--3.5 mm long", "1.5--3.5 mm", em = male),
  anthers("anthers c. 0.5 x 0.5--1.5 mm", "c. 0.5 mm", em = male),
  C("pistillodes 0.5--1 mm long", "pistillode | size"),
  C("females: staminodes 0.5--1 mm long", "staminodes | size"),
  ovary(
    "ovary 2-locular, 0.5--1.5 mm across",
    "2",
    "0.5--1.5 mm",
    em = female
  ),
  C("papillose to puberulose", "ovary | indumentum"),
  styles(
    "styles (0.8--)1--1.5 mm long, papillose",
    "(0.8--)1--1.5 mm",
    em = female
  ),
  stigmas("stigmas capitate"),
  C(
    "Fruits subglobose, slightly impressed at the septum",
    k("fruit_shape"),
    "fruit | surface"
  ),
  C(
    "minutely papillose to puberulose",
    k("fruit_surface_hairs", "puberulose", "hairy"),
    "fruit | surface | papillose"
  ),
  C("Seeds inserted on the septum", "seed | arrangement"),
  wing(
    "wing acute or tapered at apex, broadly rectangular at base"
  )
)

dactylocladus <- taxon(
  "Dactylocladus",
  "genus",
  P(147),
  C("Large trees", k("plant_growth_form")),
  C("without buttresses", "bole | presence | not buttressed"),
  C(
    "Twigs quadrangular, swollen at the nodes",
    k("stem_shape", "quadrangular", "angular", em = "twigs"),
    "twigs | shape | nodes"
  ),
  C("Leaves coriaceous", k("leaf_constitution")),
  C(
    "apex typically obtuse, rarely acute",
    k("leaf_apex_shape", "obtuse", "obtuse", q = "typically"),
    k("leaf_apex_shape", "acute", "acute", q = "rarely")
  ),
  midrib(
    "midrib thick, flattened on the upper leaf surface, raised on the lower leaf surface"
  ),
  C(
    "lateral veins vague and flattened on both sides, looping towards the margin",
    "lateral veins | arrangement | looping"
  ),
  fine_veins("intercostal veins almost invisible on both surfaces"),
  leaf_glabrous,
  C(
    "Inflorescences terminal and/or axillary, erect, poorly branched",
    k("inflorescence_type"),
    "inflorescence | branching"
  ),
  C(
    "bracts and bracteoles caducous, minute",
    "bracts | description",
    "bracteoles | description"
  ),
  C("pedicels short", "pedicel | size"),
  bisexual,
  C("sepals triangular, persistent", "sepals | description"),
  C(
    "petals unguiculate, blades irregularly lobed, suborbicular, pubescent on the margin, enclosing stamens in bud, caducous",
    petal_shape("lobed suborbicular", "lobed orbicular"),
    "petals | description"
  ),
  C(
    "functional stamens 0.5--1 mm long, persistent, glabrous",
    v("flower_stamen_length", "0.5--1 mm"),
    "stamens | description"
  ),
  C(
    "anthers oblong to broad-linear, filaments terete",
    "anthers | shape",
    "filaments | shape"
  ),
  C(
    "ovary half-inferior, lower part adnate to the receptacle, puberulose",
    k("flower_ovary_position", "half-inferior", "half_inferior"),
    "ovary | description"
  ),
  C(
    "(3--)4--5-locular",
    n("flower_structural_carpels_count", "(3--)4--5")
  ),
  C(
    "ovules 3 per locule, basally inserted in between the septa, septa not connate",
    n("flower_ovules_per_functional_carpel_count", "3"),
    "ovules | arrangement"
  ),
  C(
    "styles pubescent, persistent, stigmas capitate",
    "style | description",
    "stigma | shape"
  ),
  C(
    "Fruits broad-ellipsoid, small, pubescent, (3--)4--5-valved",
    k("fruit_shape"),
    k("fruit_surface_hairs"),
    "fruit | count | valves"
  ),
  C(
    "Seeds narrow-ellipsoid, flat",
    k("seed_shape", "ellipsoid_flat", "ellipsoid_flattened")
  ),
  wing(
    "situated centrally to the membranous wing, apex obtuse to irregularly shaped, broader than the base"
  ),
  C("raphe running close to the embryo", "seed | description | raphe")
)

roots <- function(term, clean) k("root_system_type", term, clean)
all_year <- strrep("y", 12)
may_august <- "nnnnyyyynnnn"
stenostachys <- taxon(
  "Dactylocladus stenostachys",
  "species",
  region = region,
  P(147),
  habit("Large tree to 40 m tall, 150 cm diameter", "to 40 m", "to 150 cm"),
  C(
    "trunk base of big trees developing masses of small adventitious roots",
    roots("adventitious_roots", "adventitious_roots")
  ),
  C(
    "pneumatophores (sharp-pointed aerial roots) yellowish, appearing at the base or around the tree",
    roots("aerial_roots", "aerial_roots"),
    "root | description | pneumatophores"
  ),
  C(
    "Bark brown to grey, smooth in immature tree",
    k("bark_colour", em = "young bark"),
    k("bark_texture", em = "young bark")
  ),
  C(
    "reddish brown, fissured to scaly in mature tree",
    k("bark_colour", "reddish brown", em = "mature bark"),
    k("bark_texture", "fissured", em = "mature bark"),
    "bark | texture | scaly has no level"
  ),
  inner_bark("inner bark yellowish to brown"),
  sapwood("Sapwood yellow to white, with small canal-like perforations"),
  P(149),
  twigs_glabrous,
  dried("Leaves drying greenish above, brown to greenish below"),
  C(
    "elliptic, ovate, obovate to spathulate, 3.5--10(--15) x 2--7 cm",
    k("leaf_shape"),
    lw("leaf", "3.5--10(--15) x 2--7 cm")
  ),
  C("base cuneate to slightly rounded", k("leaf_base_shape")),
  C("lateral veins 10--15 pairs", "lateral veins | count"),
  C(
    "petioles 0.1--0.7 cm long, 0.1--0.3 mm thick, glabrous",
    v("petiole_length", "0.1--0.7 cm"),
    "petiole | size | thickness of 0.1--0.3 mm looks misprinted",
    "petiole | indumentum"
  ),
  C("Inflorescences 6--16 cm long", v("inflorescence_length", "6--16 cm")),
  axes("branching to the 1st order, rachis pubescent"),
  bracteoles(
    "bracteoles persistent, triangular, c. 0.5 mm long",
    "c. 0.5 mm"
  ),
  pedicels("pedicels 0.25--1 mm long, densely puberulose", "0.25--1 mm"),
  sepals(
    "Flowers: sepals puberulose on both surfaces, c. 0.5 x 0.5--1 mm",
    "c. 0.5 x 0.5--1 mm"
  ),
  stamens("stamens 0.5--1 mm long", "0.5--1 mm"),
  filaments("filaments 0.25--0.5 mm long", "0.25--0.5 mm"),
  anthers("anthers 0.5--0.8 x 0.5 mm", "0.5--0.8 mm"),
  C("ovary c. 1 mm across", v("flower_ovary_width", "c. 1 mm")),
  C("styles 0.5--2 mm long", v("flower_style_length", "0.5--2 mm")),
  stigmas("stigmas capitate"),
  C("Fruits 3--4 mm across", v("fruit_width", "3--4 mm")),
  C("valves 1--2 x 1--1.5 mm", "fruit | size | valves"),
  C("Seeds 2--3 mm long", v("seed_length", "2--3 mm")),
  C("inserted at the base of the septum", "seed | arrangement"),
  S("Ecology"),
  C(
    "Flowering and fruiting throughout the year, particularly from May to August",
    k("flowering_time", may_august, may_august, q = "particularly"),
    k("fruiting_time", may_august, may_august, q = "particularly"),
    k("flowering_time", all_year, all_year, q = "occasionally"),
    k("fruiting_time", all_year, all_year, q = "occasionally")
  ),
  S("Uses"),
  C(
    "The timber is moderately hard and moderately heavy, with density ranging from 495 to 610 kg/m3 air dry",
    n(
      "wood_density",
      "495--610",
      note = "Air dry; the paragraph cites Burgess (1966) and Wong (1982); region not stated."
    )
  )
)

own <- bind_rows(
  family,
  axinandra,
  alata,
  beccariana,
  coriacea,
  crypteronia,
  borneensis,
  elegans,
  glabriflora,
  griffithii,
  macrophylla,
  paniculata,
  dactylocladus,
  stenostachys
)
density <- own$trait %in% "wood_density"
own$unit[density] <- "kg/m3"
own$population_region[density] <- NA
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = case_when(
      block == "Axinandra alata" ~
        "Fruits not seen; no fruit or seed value copied.",
      block == "Axinandra beccariana" ~
        "Seeds not seen; no seed value copied.",
      rank == "variety" ~
        "The only variety in Sabah and Sarawak; it carries the description.",
      .default = NA_character_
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
# Organs not seen (p. 138) get no copied value. Crypteronia stipules are
# "absent or very small", so the family's "absent" is not copied to it.
copied <- filter(
  copied,
  !(block == "Axinandra alata" & str_detect(trait, "^(fruit|seed|dispersal)")),
  !(block == "Axinandra beccariana" & str_detect(trait, "^(seed|dispersal)")),
  !(word(block, 1) == "Crypteronia" & trait == "leaf_stipule_presence")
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
