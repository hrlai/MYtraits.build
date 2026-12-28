# Berhaman_1995_2: Alangiaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 5-14.
#
# Input:   the clauses typed below from the text layer of Alangiaceae.pdf
#          (inst/extdata/myflora/TFSS/, checked against page renders);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Berhaman_1995_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Berhaman_1995_2"
page_offset <- -2L # printed page minus pdf page
region <- "Sabah and Sarawak"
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
stamens_as_petals <- "stamens | count | relative to petals"
persistent <- "calyx | persistence"
inner_bark <- "inner bark | colour"
sapwood <- "sapwood | colour"
veins <- "lateral veins | count"
at_base <- "leaf | venation | veins at base"
dbh <- "plant_diameter_breast_height"
one_locule <- function(x) {
  n(
    "flower_structural_carpels_count",
    x,
    note = "Ovary locules scored as carpels (one locule per carpel)."
  )
}

alangium <- taxon(
  "Alangium",
  "genus",
  P(5),
  C(
    "Trees, more rarely shrubs or woody climbers",
    k("plant_growth_form", "trees", "tree", q = "usually"),
    k(
      "plant_growth_form",
      "shrubs woody_climbers",
      "shrub climber_woody",
      q = "rarely"
    )
  ),
  C(
    "often with thin buttresses or stilt-roots",
    k("stem_base_form", "buttresses", "buttressed", q = "often"),
    k("root_system_type", "stilt roots", "stilt_roots", q = "often")
  ),
  C(
    "Bark smooth, thin, grey-brown, often with pale lichen patches",
    k("bark_texture"),
    k("bark_colour"),
    "bark | size | thin",
    "bark | surface | lichen patches"
  ),
  C("inner bark thick, yellowish brown", inner_bark),
  C(
    "Leaves simple, alternate, entire",
    k("leaf_compoundness"),
    k("leaf_phyllotaxis"),
    k("leaf_margin")
  ),
  C(
    "pinnately veined, or sometimes 3--5-veined at the base",
    "leaf | venation"
  ),
  C(
    "stalk terete or slightly grooved or flattened on upper side",

    "petiole | shape | terete, grooved or flattened"
  ),
  C(
    "stipules none",
    k("leaf_stipule_presence", "stipules none", "stipule_absent")
  ),
  C(
    "Inflorescence an axillary cyme, few- to many-flowered",
    k("inflorescence_type"),
    "inflorescence | count | flowers"
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C(
    "sessile or stalked (the stalks, if present, articulate)",
    "pedicel | presence"
  ),
  C(
    "calyx-tube connate with the ovary wall, truncate or with 4--10 teeth or lobes",
    "calyx | shape",
    "calyx | division"
  ),
  C(
    "petals 4--10, valvate, linear, becoming recurved, alternate with the calyx-teeth",
    n("flower_perianth_merism", "4--10"),
    petal_shape("linear"),
    "petals | arrangement | aestivation"
  ),
  C("usually white", k("flower_colour", q = "usually")),
  C(
    "stamens as many as or 2--6-times the number of petals",
    stamens_as_petals
  ),
  C(
    "anthers linear, dehiscing laterally or introrsely",
    k("flower_anther_orientation"),
    "anthers | shape"
  ),
  C("disc intrastaminal, well-developed", "disc | description"),
  C(
    "ovary inferior, 1--2-celled",
    k("flower_ovary_position", "inferior", "inferior"),
    one_locule("1--2")
  ),
  C(
    "style single, usually as long as the corolla",
    "style | size | relative to petals"
  ),
  C(
    "ovule 1 in each locule, anatropous",
    n("flower_ovules_per_functional_carpel_count", "1"),
    "ovule | shape | anatropous"
  ),
  C(
    "Fruit a drupe, globose to ellipsoid and somewhat bilaterally compressed",
    k("fruit_type"),
    k("fruit_shape", "globose ellipsoid", "globoid ellipsoid"),
    "fruit | shape | flattened"
  ),
  C(
    "often longitudinally ribbed",
    k("fruit_surface_texture", q = "often")
  ),
  P(6),
  C("crowned by the persistent calyx-teeth and disc", persistent),
  C("Seed 1--2 per fruit", n("seeds_per_fruit", "1--2")),
  C(
    "copious endosperm; cotyledons foliaceous, flat, palmately veined at base; radicle straight",
    "seed | description | embryo and endosperm"
  )
)

circulare <- taxon(
  "Alangium circulare",
  "species",
  region = region,
  P(7),
  C(
    "Small to medium-sized tree to 15 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 15 m")
  ),
  C("Bark smooth, grey-brown", k("bark_texture"), k("bark_colour")),
  C("inner bark pale brown", inner_bark),
  C("Sapwood pale yellow", sapwood),
  C("Twigs grey to brown", "twigs | colour"),
  C(
    "Leaves broadly ovate-elliptic-obovate to subcircular, 8.5--10.5 x 8--10 cm",
    k(
      "leaf_shape",
      "broadly_ovate elliptic obovate subcircular",
      "widely_ovate elliptical obovate orbicular"
    ),
    lw("leaf", "8.5--10.5 x 8--10 cm")
  ),
  C("coriaceous", k("leaf_constitution")),
  C(
    "base rounded to cordate, 3-veined",
    k("leaf_base_shape", "rounded cordate", "rounded cordate"),
    at_base
  ),
  C(
    "apex blunt to emarginate",
    k("leaf_apex_shape", "blunt", "obtuse"),
    "leaf | shape | apex emarginate has no level"
  ),
  C(
    "lateral veins 4--5 pairs, slightly raised on both surfaces, glabrous",
    veins,
    "lateral veins | indumentum"
  ),
  C(
    "stalk glabrous, 7--10 mm long, 2--3 mm diameter, grooved on upper surface",
    v("petiole_length", "7--10 mm"),
    v("petiole_width", "2--3 mm"),
    "petiole | indumentum",
    "petiole | shape | grooved"
  ),
  C(
    "Inflorescence a short cyme, 1--2-times branched",
    k("inflorescence_type"),
    "inflorescence | shape | branching"
  ),
  C(
    "stalk 11--14 mm long, finely greyish pubescent",
    v("inflorescence_peduncle_length", "11--14 mm"),
    "inflorescence | indumentum"
  ),
  C("1--3-flowered", n("flowers_per_inflorescence", "1--3")),
  C("Flowers 5-merous", n("flower_perianth_merism", "5")),
  C(
    "subsessile to shortly stalked, stalks 2--3 mm long",
    v("pedicel_length", "2--3 mm")
  ),
  C(
    "calyx funnel-shaped, 3--4 mm long, 3 mm across, finely stellate-pubescent",
    "calyx | size | whole calyx",
    "calyx | shape"
  ),
  C(
    "teeth 5, triangular, to 1 mm high",
    v("flower_sepal_length", "to 1 mm", em = lobe),
    "calyx | division"
  ),
  C(
    "petals linear-lanceolate, c. 28 mm long, c. 5 mm wide at base",
    petal_shape("linear lanceolate"),
    v("flower_petal_length", "c. 28 mm"),
    v("flower_petal_width", "c. 5 mm", note = "Width at the base.")
  ),
  C(
    "abaxial side covered with minute stellate hairs",
    "petals | indumentum"
  ),
  C(
    "stamens as many as petals, linear, 10--11 mm long",
    v("flower_stamen_length", "10--11 mm"),
    stamens_as_petals
  ),
  C("ovary 1-celled", one_locule("1")),
  C(
    "style hairy, 22--26 mm long",
    v("flower_style_length", "22--26 mm"),
    "style | indumentum"
  ),
  C("Fruit and seed unknown", "fruit | description | unknown")
)

griffithii <- taxon(
  "Alangium griffithii",
  "species",
  region = region,
  P(8),
  C(
    "Medium-sized tree to 20 m tall, 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 20 m"),
    v(dbh, "to 30 cm")
  ),
  C(
    "sometimes with spreading buttresses to 50 cm wide",
    k("stem_base_form", q = "sometimes"),
    "bole | size | buttress width"
  ),
  C(
    "Bark smooth, grey to dark brown",
    k("bark_texture"),
    k("bark_colour")
  ),
  C("inner bark pale yellow", inner_bark),
  C("Sapwood white to pale yellow", sapwood),
  C(
    "Twigs dark brown, smooth to hairy",
    "twigs | colour",
    "twigs | indumentum | smooth to hairy"
  ),
  C(
    "Leaves chartaceous, elliptic to narrowly ovate, 5.5--18.5 x 2--8 cm",
    k("leaf_constitution"),
    k("leaf_shape", "elliptic narrowly_ovate", "elliptical narrowly_ovate"),
    lw("leaf", "5.5--18.5 x 2--8 cm")
  ),
  C(
    "length at least twice the width",
    "leaf | shape | length relative to width"
  ),
  C(
    "hairy on the lower surface, mainly on the main veins",
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C("grey to dark brown when dry", "leaf | colour | dried state"),
  C(
    "base cuneate, asymmetric, 3--5-veined",
    k("leaf_base_shape"),
    at_base
  ),
  C("apex acuminate", k("leaf_apex_shape")),
  C(
    "midrib flat on upper side, hairy on the lower surface",
    "midrib | relief"
  ),
  C(
    "lateral veins 4--5(--6) pairs, usually glabrous between the veins on upper surface",
    veins
  ),
  C(
    "stalk 5--15 mm long, sparse to densely hairy",
    v("petiole_length", "5--15 mm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescence hairy, 3--4-times branched, 3--6.5 cm long, many-flowered",
    v("inflorescence_length", "3--6.5 cm"),
    "inflorescence | indumentum",
    "inflorescence | shape | branching"
  ),
  C(
    "stalk 1--2.2 cm long",
    v("inflorescence_peduncle_length", "1--2.2 cm")
  ),
  C(
    "Flowers 5-merous, white to cream",
    n("flower_perianth_merism", "5"),
    k("flower_colour")
  ),
  C("fragrant", k("flower_scent_production")),
  C(
    "calyx-tube densely hairy, with teeth 0.25--0.5 mm long, limb spreading",
    v("flower_sepal_length", "0.25--0.5 mm", em = lobe),
    "calyx | indumentum"
  ),
  C(
    "petals linear, swollen at base, glabrous to sparsely hairy outside, cream, 8.5--15 mm long",
    petal_shape("linear"),
    v("flower_petal_length", "8.5--15 mm"),
    "petals | indumentum",
    "petals | colour | repeats the flower colour"
  ),
  C(
    "stamens as many as petals, 8--14 mm long",
    v("flower_stamen_length", "8--14 mm"),
    stamens_as_petals
  ),
  C("ovary 1-celled", one_locule("1")),
  C(
    "style glabrous, cream, 8--11 mm long",
    v("flower_style_length", "8--11 mm"),
    "style | indumentum",
    "style | colour"
  ),
  C(
    "Fruit ovoid, 14--21 x 8--10 mm",
    k("fruit_shape"),
    lw("fruit", "14--21 x 8--10 mm")
  ),
  C("dark brown when dry", "fruit | colour | dried state"),
  C("faintly grooved", k("fruit_surface_texture")),
  C("crowned by the persistent calyx-limb", persistent),
  C("dark blue when ripe", k("fruit_colour", note = ripe))
)

havilandii <- taxon(
  "Alangium havilandii",
  "species",
  region = region,
  P(8),
  C(
    "Small to medium-sized tree to 25 m tall, 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 25 m"),
    v(dbh, "to 30 cm")
  ),
  C("with tall prominent thin flying buttresses", k("stem_base_form")),
  C("Bark smooth, greyish", k("bark_texture"), k("bark_colour")),
  C("inner bark yellow", inner_bark),
  C("Sapwood pale whitish to yellowish", sapwood),
  C(
    "Leaves ovate to elliptic, 5--15 x 3.5--6 cm",
    k("leaf_shape", "ovate elliptic", "ovate elliptical"),
    lw("leaf", "5--15 x 3.5--6 cm")
  ),
  C("chartaceous or thinly coriaceous", k("leaf_constitution")),
  C(
    "base typically asymmetric, rarely symmetric, pinnately veined",
    k("leaf_base_shape", "asymmetric", "oblique", q = "usually"),
    "leaf | venation"
  ),
  C(
    "apex long acuminate to acute",
    k("leaf_apex_shape", "acuminate acute", "acuminate acute")
  ),
  C("midrib flat on the upper surface", "midrib | relief"),
  C("lateral veins, 6--9 pairs, raised on the lower surface", veins),
  C(
    "stalk 5--12 mm long, slender",
    v("petiole_length", "5--12 mm"),
    k("petiole_shape", "slender", "slender")
  ),
  C(
    "Inflorescence a short cyme, 1--2-times branched, 1--6-flowered",
    k("inflorescence_type"),
    n("flowers_per_inflorescence", "1--6"),
    "inflorescence | shape | branching"
  ),
  C(
    "stalk 1--1.5 cm long",
    v("inflorescence_peduncle_length", "1--1.5 cm")
  ),
  C("Flowers 4--5-merous", n("flower_perianth_merism", "4--5")),
  C(
    "calyx-tube tomentose, c. 2 mm long, limb with distinct triangular teeth",
    "calyx | size | tube",
    "calyx | division"
  ),
  C(
    "petals 15--20 mm long, prominently dilated at base",
    v("flower_petal_length", "15--20 mm"),
    "petals | shape | base"
  ),
  C(
    "stamens as many as petals, 14--17 mm long",
    v("flower_stamen_length", "14--17 mm"),
    stamens_as_petals
  ),
  C(
    "filaments broadened and thickly woolly hairy at base",
    "filaments | shape",
    "filaments | indumentum"
  ),
  C("ovary 1- celled", one_locule("1")),
  C(
    "style thickly yellow hairy, 11--13 mm long",
    v("flower_style_length", "11--13 mm"),
    "style | indumentum"
  ),
  C(
    "Fruit ellipsoid-ovoid, finely hairy, 10.5-- 18 x 6--9 mm",
    k("fruit_shape"),
    k("fruit_surface_hairs", "hairy", "hairy"),
    lw("fruit", "10.5--18 x 6--9 mm")
  ),
  C("flattened when dried", "fruit | shape | dried state"),
  C("crowned by the persistent calyx-limb", persistent),
  C("ripening pink", k("fruit_colour", note = ripe))
)

javanicum <- taxon(
  "Alangium javanicum",
  "species",
  region = region,
  P(9),
  C(
    "Medium-sized tree to 30 m tall and 35 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 30 m"),
    v(dbh, "to 35 cm")
  ),
  C("often with flying buttresses", k("stem_base_form", q = "often")),
  C(
    "Bark smooth, yellowish to pale brown",
    k("bark_texture"),
    k("bark_colour")
  ),
  C("inner bark yellowish to reddish", inner_bark),
  C("Sapwood yellowish", sapwood),
  C(
    "Leaves ovate-elliptic to obovate, (8--)15(--35) x (2.5--)5.5(--15.5) cm",
    k(
      "leaf_shape",
      "ovate elliptic obovate",
      "ovate elliptical obovate"
    ),
    lw("leaf", "(8--)15(--35) x (2.5--)5.5(--15.5) cm")
  ),
  C("chartaceous to coriaceous", k("leaf_constitution")),
  C(
    "lower surface glabrous to short-hairy on the midrib, or sometimes short velvety all over",
    k("leaf_hairs_adult_leaves", "glabrous hairy", "glabrous hairy")
  ),
  C(
    "drying pale olive-brown to purplish brown",
    "leaf | colour | dried state"
  ),
  C(
    "base cuneate to rounded, symmetric (rarely asymmetric), pinnately veined",
    k(
      "leaf_base_shape",
      "cuneate rounded",
      "cuneate rounded",
      q = "usually"
    ),
    k("leaf_base_shape", "asymmetric", "oblique", q = "rarely"),
    "leaf | venation"
  ),
  C(
    "apex acute to acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "midrib flat to raised, rarely sunken on the upper surface",
    "midrib | relief"
  ),
  C("lateral veins 6--9(--19) pairs", veins),
  C(
    "stalk 0.5--3.8 cm long, slender, sometimes grooved on the upper surface and densely hairy",
    v("petiole_length", "0.5--3.8 cm"),
    k("petiole_shape", "slender", "slender"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescence 1--3-times branched, with up to 35 flowers",
    n("flowers_per_inflorescence", "to 35"),
    "inflorescence | shape | branching"
  ),
  C(
    "stalk 2--8 mm long",
    v("inflorescence_peduncle_length", "2--8 mm")
  ),
  C(
    "Flowers (4--)6(--7)-merous, 2--2.5 cm long",
    n("flower_perianth_merism", "(4--)6(--7)"),
    v("flower_length", "2--2.5 cm")
  ),
  C(
    "calyx-tube campanulate, limb subtruncate, glabrous to densely covered by silky long hairs",
    "calyx | shape",
    "calyx | indumentum"
  ),
  C(
    "corolla usually swollen at base, densely covered by long silky hairs or densely or sparsely stellate-hairy",
    "corolla | shape | base",
    "corolla | indumentum"
  ),
  C(
    "petals 8.5--17 mm long",
    v("flower_petal_length", "8.5--17 mm")
  ),
  C("stamens as many as petals", stamens_as_petals),
  C(
    "filaments uniformly thick throughout, subglabrous to sparsely short-hairy at base",
    "filaments | shape",
    "filaments | indumentum"
  ),
  C("ovary 1-celled", one_locule("1")),
  C(
    "style 4--10 mm long, sparsely white-hairy",
    v("flower_style_length", "4--10 mm"),
    "style | indumentum"
  ),
  C(
    "Fruit ellipsoid-ovoid, variable in size",
    k("fruit_shape"),
    "fruit | size | variable"
  ),
  C(
    "smooth to strongly ridged",
    k("fruit_surface_texture", "smooth ridged", "smooth ribbed")
  ),
  C(
    "crowned by the persistent calyx, 1--5 mm high and 2--10 mm wide",
    persistent
  )
)

kurzii <- taxon(
  "Alangium kurzii",
  "species",
  region = region,
  P(10),
  C(
    "Small tree to 15 m tall, 20 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 15 m"),
    v(dbh, "to 20 cm")
  ),
  C("with short buttresses", k("stem_base_form")),
  C(
    "Bark smooth, dark grey, lenticellate",
    k("bark_texture"),
    k("bark_colour"),
    "bark | surface | lenticellate"
  ),
  C("inner bark orange and cream mottled", inner_bark),
  C("Sapwood soft, pale brown", sapwood),
  C("Leaves thin coriaceous to chartaceous", k("leaf_constitution")),
  C(
    "lower surface velvety (seldom sparsely) hairy",
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C(
    "ovate to broadly ovate, 8--20 x 5--10.5 cm",
    k("leaf_shape", "ovate broadly_ovate", "ovate widely_ovate"),
    lw("leaf", "8--20 x 5--10.5 cm")
  ),
  C(
    "base markedly asymmetric, broadly rounded to cordate, 3--5- veined",
    k(
      "leaf_base_shape",
      "asymmetric rounded cordate",
      "oblique rounded cordate"
    ),
    at_base
  ),
  C(
    "apex acuminate-acute",
    k("leaf_apex_shape", "acuminate acute", "acuminate acute")
  ),
  C(
    "midrib and major veins on upper surface densely hairy",
    "leaf | indumentum | veins"
  ),
  P(12),
  C("lateral veins 5--7 pairs", veins),
  C(
    "stalk 2.5--3 cm long, glabrous to sparsely hairy",
    v("petiole_length", "2.5--3 cm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescence hairy, 2--4-times branched with 3--15 flowers per branch",
    "inflorescence | indumentum",
    "inflorescence | shape | branching",
    "inflorescence | count | flowers per main branch"
  ),
  C(
    "stalk 11--15 mm long",
    v("inflorescence_peduncle_length", "11--15 mm")
  ),
  C(
    "Flowers pale greenish to yellow creamy",
    k(
      "flower_colour",
      "greenish yellow creamy",
      "green yellow_orange white_cream"
    )
  ),
  C(
    "calyx-tube densely hairy, 1.25--2.5 mm long, teeth hairy, 0.25--0.5 mm long",
    v("flower_sepal_length", "0.25--0.5 mm", em = lobe),
    "calyx | size | tube",
    "calyx | indumentum"
  ),
  C(
    "petals (5--)9(--10), 5.5--10 mm long, swollen at base for 2--3 mm, covered by straight hairs",
    n("flower_perianth_merism", "(5--)9(--10)"),
    v("flower_petal_length", "5.5--10 mm"),
    "petals | shape | base",
    "petals | indumentum"
  ),
  C(
    "stamens as many as petals, 5--10 mm long, densely covered with long straight hairs",
    v("flower_stamen_length", "5--10 mm"),
    stamens_as_petals,
    "stamens | indumentum"
  ),
  C("ovary (1--)2-celled", one_locule("(1--)2")),
  C(
    "style glabrous, 5--8 mm long",
    v("flower_style_length", "5--8 mm"),
    "style | indumentum"
  ),
  C(
    "Fruit ellipsoid 1--1.5 x 0.5--0.7 cm",
    k("fruit_shape"),
    lw("fruit", "1--1.5 x 0.5--0.7 cm")
  ),
  C("crowned with the persistent calyx-limb", persistent),
  S("Ecology"),
  C("Flowering from January to July", months("flowering_time", 1:7)),
  C("fruiting from May to August", months("fruiting_time", 5:8))
)

longiflorum <- taxon(
  "Alangium longiflorum",
  "species",
  region = region,
  P(12),
  C(
    "Medium-sized tree to 20 m tall and 25 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 20 m"),
    v(dbh, "to 25 cm")
  ),
  C("Bark smooth, dark brown", k("bark_texture"), k("bark_colour")),
  C("inner bark yellowish", inner_bark),
  C("Sapwood white", sapwood),
  C(
    "Leaves markedly obovate with narrowed base and 4--7 pairs of lateral veins or if elliptic and base rounded then with 6--7 pairs of lateral veins",
    k("leaf_shape", "obovate elliptic", "obovate elliptical"),
    "leaf | shape | base differs by leaf shape",
    veins
  ),
  C(
    "velvety hairy on lower surface",
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C("8--12 x 2.5--8 cm", lw("leaf", "8--12 x 2.5--8 cm")),
  C("chartaceous", k("leaf_constitution")),
  C(
    "base 3-veined, apex long-acuminate",
    k("leaf_apex_shape", "acuminate", "acuminate"),
    at_base
  ),
  C(
    "midrib raised and sparsely hairy on the upper surface",
    "midrib | relief"
  ),
  C(
    "stalk slender, hairy, 8--13 mm long",
    k("petiole_shape", "slender", "slender"),
    v("petiole_length", "8--13 mm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescence a short cyme with 1--5 flowers, densely hairy",
    k("inflorescence_type"),
    n("flowers_per_inflorescence", "1--5"),
    "inflorescence | indumentum"
  ),
  C(
    "almost sessile or with stalk to 1.5 mm long",
    v("inflorescence_peduncle_length", "to 1.5 mm")
  ),
  C(
    "Flowers white, 30--50 mm long",
    k("flower_colour"),
    v("flower_length", "30--50 mm")
  ),
  C(
    "calyx-tube campanulate, densely hairy, teeth 0.25--0.5 mm long, limb 1--1.5 mm long",
    v("flower_sepal_length", "0.25--0.5 mm", em = lobe),
    "calyx | size | limb",
    "calyx | shape",
    "calyx | indumentum"
  ),
  C(
    "petals 5, white, 35--50 mm long, densely hairy outside, swollen at the base",
    n("flower_perianth_merism", "5"),
    v("flower_petal_length", "35--50 mm"),
    "petals | indumentum",
    "petals | shape | base",
    "petals | colour | repeats the flower colour"
  ),
  C(
    "stamens 30--50 mm long, 2--6-times as many as petals",
    v("flower_stamen_length", "30--50 mm"),
    stamens_as_petals
  ),
  C("ovary 1- celled", one_locule("1")),
  C(
    "style glabrous, 30--45 mm long",
    v("flower_style_length", "30--45 mm"),
    "style | indumentum"
  ),
  C(
    "Fruit ellipsoid to ovoid in dry state, rounded at both ends, 20--25 cm long",
    v(
      "fruit_length",
      "20--25 mm",
      note = "Printed '20--25 cm long', read as a source typo for mm (question 1)."
    ),
    "fruit | shape | dried state"
  ),
  C("crowned by the persistent calyx-limb", persistent),
  C(
    "ripening pinkish",
    k("fruit_colour", "pinkish", "pink", note = ripe)
  ),
  S("Ecology"),
  C("Flowering in March to July", months("flowering_time", 3:7)),
  C("fruiting in August to December", months("fruiting_time", 8:12))
)

nobile <- taxon(
  "Alangium nobile",
  "species",
  region = region,
  P(13),
  C(
    "Medium-sized tree to 20 m tall, 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 20 m"),
    v(dbh, "to 30 cm")
  ),
  C("Bark smooth, brown", k("bark_texture"), k("bark_colour")),
  C("inner bark thin, yellow to pale brownish", inner_bark),
  C("Sapwood medium-hard, whitish", sapwood),
  C(
    "Leaves rounded to broadly obovate, 9--23 x 5--18 cm",
    k("leaf_shape", "rounded broadly_obovate", "orbicular widely_obovate"),
    lw("leaf", "9--23 x 5--18 cm")
  ),
  C("chartaceous to coriaceous", k("leaf_constitution")),
  C(
    "upper surface hairy to glabrous, lower surface hairy to densely hairy",
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C(
    "base rounded to cordate, 5-veined",
    k("leaf_base_shape", "rounded cordate", "rounded cordate"),
    at_base
  ),
  C(
    "apex rounded to acute, rarely acute to acuminate",
    k("leaf_apex_shape", "rounded acute", "rounded acute", q = "usually"),
    k("leaf_apex_shape", "acuminate", "acuminate", q = "rarely")
  ),
  C(
    "midrib flattened to raised on the upper surface, densely hairy on the lower surface",
    "midrib | relief"
  ),
  C(
    "lateral veins 9--12 pairs, raised and hairy below, flattened on the upper surface",
    veins
  ),
  C(
    "stalk densely hairy, 2.5--4.5 cm long and 3--5 mm thick",
    v("petiole_length", "2.5--4.5 cm"),
    v("petiole_width", "3--5 mm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescence a short cyme, stalk 5--7 mm long, 1--2-branched with 1--5 flowers",
    k("inflorescence_type"),
    v("inflorescence_peduncle_length", "5--7 mm"),
    n("flowers_per_inflorescence", "1--5"),
    "inflorescence | shape | branching"
  ),
  C(
    "Flowers 4--5-merous, almost sessile",
    n("flower_perianth_merism", "4--5"),
    "pedicel | size"
  ),
  C(
    "calyx-tube campanulate, hairy, lobes 5--7",
    "calyx | shape",
    "calyx | division"
  ),
  C(
    "petals swollen at base, 10--15 mm long, densely hairy outside",
    v("flower_petal_length", "10--15 mm"),
    "petals | shape | base",
    "petals | indumentum"
  ),
  C(
    "stamens as many as petals, 9--14 mm long, with filaments broadened at base",
    v("flower_stamen_length", "9--14 mm"),
    stamens_as_petals,
    "filaments | shape"
  ),
  C("ovary 1-celled", one_locule("1")),
  C(
    "style hairy, 7--12 mm long",
    v("flower_style_length", "7--12 mm"),
    "style | indumentum"
  ),
  C(
    "Fruit ellipsoid-ovoid, 25--30 x 15--20 mm",
    k("fruit_shape"),
    lw("fruit", "25--30 x 15--20 mm")
  ),
  C(
    "grooved, velvety hairy",
    k("fruit_surface_texture", "grooved", "grooved"),
    k("fruit_surface_hairs", "hairy", "hairy")
  ),
  C("crowned by the persistent calyx-limb", persistent)
)

rotundifolium <- taxon(
  "Alangium rotundifolium",
  "species",
  region = region,
  P(13),
  C(
    "Tree to 28 m tall, 40 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 28 m"),
    v(dbh, "to 40 cm")
  ),
  C(
    "Bark smooth to slightly scaly, white to pale grey",
    k("bark_texture"),
    k("bark_colour")
  ),
  C("inner bark yellowish", inner_bark),
  C("Sapwood white to pale yellow", sapwood),
  C("Twig dark brown to pale brown", "twigs | colour"),
  C(
    "Leaves glabrous to sparsely hairy on the lower surface, never velvety",
    k("leaf_hairs_adult_leaves", "glabrous hairy", "glabrous hairy")
  ),
  C(
    "rounded to broadly ovate or triangular-ovate, 9.5--22 x 7.5--14 cm",
    k(
      "leaf_shape",
      "rounded broadly_ovate triangular",
      "orbicular widely_ovate triangular"
    ),
    lw("leaf", "9.5--22 x 7.5--14 cm")
  ),
  C("chartaceous", k("leaf_constitution")),
  C(
    "base rounded to cordate, sometimes cuneate, 3--5-veined",
    k(
      "leaf_base_shape",
      "rounded cordate",
      "rounded cordate",
      q = "usually"
    ),
    k("leaf_base_shape", "cuneate", "cuneate", q = "sometimes"),
    at_base
  ),
  C(
    "apex acuminate to acute",
    k("leaf_apex_shape", "acuminate acute", "acuminate acute")
  ),
  C(
    "midrib and lateral veins on upper surface glabrous",
    "leaf | indumentum | veins"
  ),
  C("lateral veins 5--7 pairs", veins),
  C(
    "stalk 2.5--3.5 cm long, glabrous to sparsely hairy",
    v("petiole_length", "2.5--3.5 cm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescence a cyme, 3--4-times branched with 4--15 flowers, covered by short hairs",
    k("inflorescence_type"),
    n("flowers_per_inflorescence", "4--15"),
    "inflorescence | shape | branching",
    "inflorescence | indumentum"
  ),
  C(
    "stalk 12--20 mm long",
    v("inflorescence_peduncle_length", "12--20 mm")
  ),
  C("Flowers fragrant", k("flower_scent_production")),
  C("white or cream to yellow", k("flower_colour")),
  C(
    "calyx-tube sparsely hairy, 1.5--3 mm long, limb flared with teeth 1--1.5 mm long",
    v("flower_sepal_length", "1--1.5 mm", em = lobe),
    "calyx | size | tube",
    "calyx | indumentum"
  ),
  C("corolla swollen at the base", "corolla | shape | base"),
  C(
    "petals white or cream, 6--14(--18) mm long",
    v("flower_petal_length", "6--14(--18) mm"),
    "petals | colour | repeats the flower colour"
  ),
  C(
    "stamens as many as petals, 6--18 mm long",
    v("flower_stamen_length", "6--18 mm"),
    stamens_as_petals
  ),
  C(
    "ovary usually 1-celled, rarely 2-celled",
    n("flower_structural_carpels_count", "1", q = "usually"),
    n("flower_structural_carpels_count", "2", q = "rarely")
  ),
  C(
    "style glabrous, 5--15 mm long",
    v("flower_style_length", "5--15 mm"),
    "style | indumentum"
  ),
  C(
    "Fruit glabrous or thinly hairy",
    k("fruit_surface_hairs", "glabrous hairy", "glabrous hairy")
  ),
  C(
    "ovate-ellipsoid, cuneate or rounded at base",
    k("fruit_shape", "ovate ellipsoid", "ovoid ellipsoid"),
    "fruit | shape | base"
  ),
  C(
    "crowned by the flared persistent calyx- limb 1--1.5 mm long",
    persistent
  ),
  C("reddish when ripe", k("fruit_colour", note = ripe))
)

# Described only in the key to species: the lead (leaf texture, domatia,
# inflorescence) and the annotation after it are its whole description.
scandens <- taxon(
  "Alangium scandens",
  "species",
  region = region,
  S("Description in key"),
  P(6),
  C("Woody climber", k("plant_growth_form", "woody_climber", "climber_woody")),
  C(
    "Leaves ovate to ovate-elliptic, 8--15.5 x 3.5--6 cm",
    k("leaf_shape", "ovate elliptic", "ovate elliptical"),
    lw("leaf", "8--15.5 x 3.5--6 cm")
  ),
  C("chartaceous to thinly coriaceous", k("leaf_constitution")),
  C("Leaf thinly chartaceous, without domatia", "leaf | domatia | absent"),
  C(
    "base subcordate to rounded",
    k("leaf_base_shape", "subcordate rounded", "cordate rounded")
  ),
  C("apex acuminate", k("leaf_apex_shape")),
  C("lateral veins 6--7 pairs", veins),
  C(
    "stalk hairy, 1--1.5 cm long",
    v("petiole_length", "1--1.5 cm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescence with stalk up to 4 cm long",
    v("inflorescence_peduncle_length", "to 4 cm")
  ),
  C("17--30 flowers", n("flowers_per_inflorescence", "17--30"))
)

own <- bind_rows(
  alangium,
  circulare,
  griffithii,
  havilandii,
  javanicum,
  kurzii,
  longiflorum,
  nobile,
  rotundifolium,
  scandens
)
key_var <- "Described only in the key to varieties: not scored, inherits nothing."
flags <- tribble(
  ~block                              , ~rank     , ~status          , ~flag                                                      ,
  "Alangiaceae"                       , "family"  , "accepted"       , "One genus; the treatment has no family description."      ,
  "Alangium scandens"                 , "species" , "accepted"       , "Described only in the key to species: scored in full."    ,
  "Alangium sp. 1"                    , "species" , "unnamed"        , "Unnamed woody climber in the key to species: not scored." ,
  "Alangium javanicum var. javanicum" , "variety" , "key annotation" , key_var                                                    ,
  "Alangium javanicum var. meyeri"    , "variety" , "key annotation" , key_var                                                    ,
  "Alangium javanicum var. ebenaceum" , "variety" , "key annotation" , key_var                                                    ,
  "Alangium kinabaluense"             , "species" , "excluded"       , "Excluded by the author (Polyosma hookeri): not scored."
) |>
  rows_append(
    distinct(own, block, rank) |>
      filter(block != "Alangium scandens") |>
      mutate(
        status = "accepted",
        flag = if_else(
          block == "Alangium circulare",
          "Fruit and seed unknown.",
          NA_character_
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
  filter(with_pages, rank %in% c("family", "genus")),
  filter(with_pages, rank %notin% c("family", "genus")),
  members
)
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)
# The fruit and seed of A. circulare are unknown.
copied <- filter(
  copied,
  !(block == "Alangium circulare" & str_detect(trait, "^(fruit|seed)"))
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
