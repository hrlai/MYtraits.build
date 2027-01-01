# Chung_1995_2: Oxalidaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 287-295.
#
# Input:   the clauses typed below from the text layer of Oxalidaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Chung_1995_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Chung_1995_2"
page_offset <- 280L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
leaflet <- "leaflet"
months <- function(trait, x) {
  \(raw) flora_row(trait, x, flora_calendar(x), raw = raw)
}
tree <- function(raw, height, dbh, ...) {
  C(
    raw,
    k("plant_growth_form"),
    v("plant_height", height),
    v("stem_diameter", dbh),
    "buttresses | presence",
    ...
  )
}
inner_bark <- function(raw) C(raw, "inner bark | colour")
sapwood <- function(raw) C(raw, "sapwood | colour")
twigs <- function(raw) C(raw, k("stem_shape", em = "twigs"))
# A unifoliolate leaf is a compound leaf with one leaflet.
unifoliolate <- function(raw, length, width) {
  C(
    raw,
    k("leaf_compoundness", "unifoliolate", "compound"),
    v("petiole_length", length),
    v("petiole_width", width)
  )
}
petiolule <- function(raw) C(raw, "petiolule | size")
blade <- function(raw, x) {
  C(raw, k("leaf_shape", em = leaflet), lw("leaflet", x))
}
base <- function(raw) C(raw, k("leaf_base_shape", em = leaflet))
apex <- function(raw, ...) C(raw, k("leaf_apex_shape", em = leaflet), ...)
veins <- function(raw) C(raw, "lateral veins | description")
intercostal <- function(raw) C(raw, "intercostal veins | description")
together <- "inflorescence | count"
pedicel <- function(raw) {
  C(raw, "pedicel | size | in two parts, below and above the joint")
}
# The two filament lengths of a flower are its two whorls.
filaments <- function(raw, form, short, long) {
  C(
    raw,
    v(
      "flower_filament_length",
      short,
      em = paste0(form, "-styled flower, shorter filaments")
    ),
    v(
      "flower_filament_length",
      long,
      em = paste0(form, "-styled flower, longer filaments")
    )
  )
}
style <- function(raw, form, x, ...) {
  C(raw, v("flower_style_length", x, em = paste0(form, "-styled flower")), ...)
}
sepals_in_fruit <- "sepals | indumentum"
flowering <- function(raw, x) C(raw, months("flowering_time", x))
fruiting <- function(raw, x) C(raw, months("fruiting_time", x))
both <- function(raw, x) {
  C(raw, months("flowering_time", x), months("fruiting_time", x))
}
# Key annotations: only the habit is scored, at genus rank.
annotated <- function(name, page, ...) {
  taxon(name, "genus", P(page), S("Key to genera (annotation)"), ...)
}
annotation <- "section | text | key annotation; only the habit is scored"

family <- taxon(
  "Oxalidaceae",
  "family",
  P(287),
  C("Trees, shrubs, climbers or herbs", k("plant_growth_form")),
  C(
    "Leaves alternate or spiral",
    k("leaf_phyllotaxis"),
    k("leaf_arrangement")
  ),
  C(
    "compound with a terminal leaflet or simple",
    k("leaf_compoundness", "compound simple", "compound simple"),
    "leaf | division | with a terminal leaflet"
  ),
  C("pinnately veined", "leaf | venation"),
  C(
    "stipules sometimes present",
    k(
      "leaf_stipule_presence",
      "stipules present",
      "stipule_present",
      q = "sometimes"
    )
  ),
  C("stalk usually with a basal joint", "petiole | description | joint"),
  C(
    "Inflorescences axillary, pseudoterminal or on the branches, racemes, panicles or cymes, 1- to many-flowered",
    k(
      "inflorescence_type",
      "axillary racemes panicles cymes",
      "axillary raceme panicle cyme"
    ),
    n("flowers_per_inflorescence", "1 or more"),
    "inflorescence | arrangement | pseudoterminal or on the branches"
  ),
  C(
    "Flowers bisexual, regular (actinomorphic), 5-merous",
    k("flower_structural_sex_type"),
    k("flower_perianth_symmetry", "regular", "actinomorphic_general"),
    n("flower_perianth_merism", "5")
  ),
  C(
    "heterotristylous (with short, medium and long-styled forms), heterodistylous (with short and long-styled forms) or homostylous (with all styles of similar length)",
    "flower | description | heterostyly"
  ),
  C("stalk jointed", "pedicel | description | joint"),
  C(
    "sepals 5, free or fused at the base, persistent",
    "sepals | count",
    k("flower_sepal_fusion", "free fused", "free connate"),
    "sepals | persistence"
  ),
  C(
    "petals 5, clawed, often falling off early",
    "petals | count",
    "petals | shape | clawed",
    "petals | persistence"
  ),
  C(
    "stamens 10, arranged in two whorls, 5 opposite and 5 alternate with petals",
    n("flower_fertile_stamens_count", "10"),
    n("flower_androecium_structural_whorls_count", "2"),
    "stamens | arrangement | opposite and alternate with the petals"
  ),
  C(
    "connate at the base into an annulus",
    filament_fusion("connate", "connate")
  ),
  C(
    "persistent, of which 5 are sometimes sterile (staminodes)",
    n("flower_fertile_stamens_count", "5", q = "sometimes"),
    "stamens | persistence"
  ),
  C(
    "anther dorsifixed, versatile, dehiscing extrorsely by longitudinal slits",
    k("flower_anther_attachment", "dorsifixed", "dorsifixed"),
    k("flower_anther_orientation", "extrorsely", "extrorse"),
    k("flower_anther_dehiscence", "longitudinal slits", "longitudinal_slit"),
    "anthers | description | versatile"
  ),
  C("disc absent", "disc | presence"),
  C(
    "ovary superior, 5-locular",
    k("flower_ovary_position", "superior", "superior"),
    n(
      "flower_structural_carpels_count",
      "5",
      note = "Ovary locules scored as carpels."
    )
  ),
  C(
    "ovules anatropous, bitegmic, tenuinucellate (with a thin nucellus, Averrhoa) or crassi-nucellate (with a thick nucellus, Oxalis and Biophytum)",
    "ovule | description"
  ),
  C(
    "1 or more per locule",
    n("flower_ovules_per_functional_carpel_count", "1 or more")
  ),
  C(
    "placentation axile",
    k("flower_gynoecium_placentation", "axile", "axile")
  ),
  C(
    "styles 5, of the same or different length, terminal, free, erect or recurved",
    "styles | count",
    "styles | fusion",
    "styles | description"
  ),
  C(
    "Fruit a dry 5-valved capsule or a berry",
    k("fruit_type"),
    "fruit | texture | dry, capsule only",
    "fruit | count | valves, capsule only"
  ),
  C(
    "Seeds 1 to many per fruit",
    n("seeds_per_fruit", "1 or more")
  ),
  C(
    "sometimes arillate (except for species of Sarcotheca and Averrhoa bilimbi)",
    k("dispersal_appendage", "arillate", "aril", q = "sometimes")
  ),
  C("endosperm fleshy; embryo straight", "seed | description")
)

oxalis <- annotated(
  "Oxalis",
  288,
  C("Herbs", k("plant_growth_form")),
  C(
    "Leaves trifoliolate; leaflets usually obcordate. Inflorescences cymose to pseudoumbellate, one- to many-flowered. Sepals shortly connate at base; petals connivent above the claw. Capsules dehiscing loculicidally, the valves remaining attached to the central axis. Seeds usually few, ejaculatory apparatus and testa smooth.",
    annotation
  )
)

biophytum <- annotated(
  "Biophytum",
  288,
  C(
    "Herbs or usually sympodially branched dwarf shrubs",
    k("plant_growth_form", "herbs", "herb"),
    k("plant_growth_form", "dwarf shrubs", "shrub", q = "usually"),
    "stem | branching | sympodial"
  ),
  C(
    "Stipules bristle-like (setaceous). Leaves paripinnate, in tufts at the end of the stems or branches; leaflets opposite. Flowers terminal, usually in pedunculate, bracteate pseudo-umbels, heterodistylous, heterotristylous or homostylous; sepals free; petals twisted, connivent above the claw. Capsules split loculicidally to the base, forming a 5-rayed star-shaped fruit without leaving a columella. Seeds 1--6 per cell, ejaculatory apparatus and aril white, thin.",
    annotation
  )
)

dapania <- annotated(
  "Dapania",
  288,
  C(
    "Common woody climbers in primary lowland forests",
    k("plant_growth_form", "woody climbers", "climber_woody"),
    "habitat | description"
  ),
  C(
    "Leaves alternate, estipulate; stalks jointed in the middle. Inflorescences racemose, on the branches or axillary, solitary to fascicled. Flowers androdioecious; sepals 5, connate at the lower half, margins ciliate; petals 5, free, imbricate. Capsules fleshy, loculicidally dehiscent. Seeds hard; aril enveloping the seed.",
    annotation
  )
)

averrhoa <- annotated(
  "Averrhoa",
  289,
  C(
    "Shrubs or small trees, cultivated as fruit trees",
    k(
      "plant_growth_form",
      "shrubs trees",
      "shrub tree",
      note = "Cultivated plants."
    )
  ),
  C(
    "Stipules absent. Leaves spirally arranged or clustered at the end of branches, imparipinnate; leaflets entire, sub-opposite, subsessile, 3 or more pairs. Inflorescences panicles, axillary or borne on the trunk. Flowers heterodistylous or heterotristylous; sepals shortly connate at base; petals twisted, free or connivent above the claw, pink to dark red; stamens all fertile or 5 fertile and 5 sterile; ovary syncarpous with 3--7 superimposed pendulous ovules in each of the 5 locules. Fruit a large juicy berry. Seeds numerous, elliptic, flat; aril, if present, fleshy, attached to the entire adaxial placenta, 2-lobed, and enveloping the seed; cotyledons thin, flat; germination epigeal. Both species prefer a climate with a dry season, but also do well in wetter climates. A. carambola has been cultivated successfully in frost-free subtropics up to 30°S in Australia and 32°N in Israel. For healthy growth, both species require adequate moisture and well-drained soils. In Malaysia, A. carambola has been planted and thrives well in well-drained peat soils. Vernacular name: belimbing (Malay).",
    annotation
  )
)

sarcotheca <- taxon(
  "Sarcotheca",
  "genus",
  P(289),
  C(
    "Trees or shrubs; bole deeply fluted",
    k("plant_growth_form"),
    k("stem_base_form", "bole deeply fluted")
  ),
  C(
    "Bark reddish or reddish brown, scaly or dippled",
    k("bark_colour", "reddish, reddish brown", "red brown"),
    "bark | texture | scaly or dippled"
  ),
  inner_bark("inner bark reddish"),
  sapwood("Sapwood pale"),
  C(
    "Stipules absent",
    k("leaf_stipule_presence", "stipules absent", "stipule_absent")
  ),
  C(
    "Leaves alternate, unifoliolate or trifoliolate",
    k("leaf_phyllotaxis"),
    k("leaf_compoundness", "unifoliolate trifoliolate", "compound"),
    "leaf | division | trifoliolate in S. diversifolia only"
  ),
  C("margin entire", k("leaf_margin", "entire", "entire", em = leaflet)),
  C(
    "leaf-stalks jointed, proximal parts and leaflet stalks swollen and wrinkled",
    "petiole | description | joint",
    "petiolule | description"
  ),
  C(
    "Inflorescences axillary or terminal panicles, one to several together",
    k(
      "inflorescence_type",
      "axillary terminal panicles",
      "axillary terminal panicle"
    ),
    together
  ),
  C(
    "Flowers heterodistylous, arranged in more or less stalked cymes, scattered along a simple or sparsely branched rachis",
    "flower | description | heterostyly",
    "inflorescence | description | cymes along the rachis"
  ),
  C("cymes subtended by small caducous bracts", "bracts | description"),
  C(
    "sepals unequal, persistent (except in S. diversifolia), imbricate",
    "sepals | description",
    "sepals | persistence"
  ),
  C(
    "shortly connate at base",
    k("flower_sepal_fusion", "connate", "connate")
  ),
  C(
    "abaxial surface strigose with appressed hairs",
    "sepals | indumentum"
  ),
  C(
    "petals twisted, imbricate, free at base, usually fused above and falling off as a single unit",
    k("flower_petal_fusion", "fused", "connate", q = "usually"),
    "petals | arrangement",
    "petals | fusion | free at base"
  ),
  C(
    "adaxial surface with minute papillae in the upper half",
    "petals | surface"
  ),
  C("stamens all fertile", "stamens | description | all fertile, no number"),
  C(
    "ovary glabrous to hairy, ovules 2 in each locule",
    n("flower_ovules_per_functional_carpel_count", "2"),
    "ovary | indumentum"
  ),
  C(
    "Fruits fleshy, red at least when dry, usually 5-ridged",
    k("fruit_fleshiness", "fleshy", "fleshy"),
    k("fruit_surface_texture", "ridged", "ribbed", q = "usually"),
    "fruit | colour | when dry"
  ),
  C(
    "Seeds flat, without aril, testa reddish, smooth to wrinkled, hard",
    k("seed_colour", "reddish", "red_brown"),
    k("seed_surface_texture", "smooth wrinkled", "smooth wrinkled"),
    "seed | shape | flat has no level",
    "seed | description | without aril (negative phrase, not scored)",
    "testa | texture"
  ),
  C(
    "cotyledons thin, flat; germination epigeal",
    k("seedling_germination_location", "epigeal", "epigeal"),
    "cotyledons | description"
  )
)

diversifolia <- taxon(
  "Sarcotheca diversifolia",
  "species",
  region = region,
  P(290),
  tree(
    "Small to medium-sized tree to 30 m tall, 50 cm diameter, sometimes with equal buttresses to 2 m tall",
    "to 30 m",
    "to 50 cm",
    k("stem_base_form", "buttresses", "buttressed", q = "sometimes"),
    "buttresses | size"
  ),
  C(
    "Bark smooth, pock-marked or occasionally scaly, reddish brown",
    k("bark_texture", "smooth", "smooth"),
    k("bark_colour", "reddish brown"),
    "bark | texture | pock-marked or scaly"
  ),
  inner_bark("inner bark generally light red or pink"),
  sapwood("Sapwood white, pale yellow or sometimes pinkish"),
  twigs("Twigs rounded"),
  C(
    "Leaves trifoliolate, stalks 5--17 mm long, 1--2.5 mm thick",
    k("leaf_compoundness", "trifoliolate", "compound"),
    k("leaf_lamina_division", "trifoliolate", "trifoliate"),
    v("petiole_length", "5--17 mm"),
    v("petiole_width", "1--2.5 mm")
  ),
  C("rachis 8--31 mm long, 0.75--2 mm thick", "rachis | size"),
  C(
    "leaflets ovate to elliptic or lanceolate",
    k("leaf_shape", em = leaflet)
  ),
  C(
    "lateral leaflets 2.5--10.5 x 1--4 cm",
    lw("leaflet", "2.5--10.5 x 1--4 cm", em = "lateral leaflets")
  ),
  C(
    "sometime falling off early but leaving a scar",
    "leaflet | persistence"
  ),
  C(
    "terminal leaflet often twice the size of the other leaflets",
    "terminal leaflet | size"
  ),
  C(
    "papery to thinly leathery, glabrous",
    k("leaf_constitution", em = leaflet),
    k("leaf_hairs_adult_leaves", em = leaflet)
  ),
  base("base acute to broadly rounded"),
  apex("apex acute to caudate", "leaflet | shape | apex caudate has no level"),
  veins("lateral veins 2--5 pairs, prominent on both surfaces"),
  intercostal("intercostal veins net-like"),
  petiolule("leaflet stalk 3.5--8 mm long, 0.75--2 mm thick"),
  C(
    "Inflorescences 1--4 panicles together, shorter than the subtending leaf, loosely branched",
    k("inflorescence_type", "panicles", "panicle"),
    together,
    "inflorescence | size",
    "inflorescence | branching"
  ),
  C(
    "1--9 cm long, rusty hairy, becoming glabrous at mature state",
    v("inflorescence_length", "1--9 cm"),
    "inflorescence | indumentum"
  ),
  P(291),
  pedicel(
    "Flower stalk with proximal part 2.5--5 mm long, distal part 1--3 mm long"
  ),
  C(
    "sepals purplish, ovate to oblong, 2.5--5 x 1.5--3 mm, apex acute to emarginate",
    lw("flower_sepal", "2.5--5 x 1.5--3 mm"),
    "sepals | colour",
    "sepals | shape"
  ),
  C(
    "abaxially puberulous to glabrous, mostly falling off, seldom persistent in fruit",
    "sepals | indumentum",
    "sepals | persistence"
  ),
  C(
    "petals pink to red, obovate-oblong to obovate-lanceolate, 8--10 x 2--3.5 mm",
    k("flower_colour"),
    petal_shape("obovate oblong lanceolate"),
    lw("flower_petal", "8--10 x 2--3.5 mm")
  ),
  C(
    "apex rounded to emarginate, 1--2 mm long clawed",
    "petals | shape | apex",
    "petals | size | claw"
  ),
  filaments(
    "filaments in short-styled form 2.5--3.5 mm and 3.5--4.5 mm",
    "short",
    "2.5--3.5 mm",
    "3.5--4.5 mm"
  ),
  filaments(
    "in long-styled form 1.5--2.5 mm and 2.5--3 mm",
    "long",
    "1.5--2.5 mm",
    "2.5--3 mm"
  ),
  C(
    "ovary ellipsoid, puberulous to glabrous",
    "ovary | shape",
    "ovary | indumentum"
  ),
  style("styles in short-styled form 0.5--1 mm long", "short", "0.5--1 mm"),
  style("in long-styled form 2.5--4 mm long", "long", "2.5--4 mm"),
  C(
    "Fruits green when young, greenish yellow when mature, ellipsoid, glabrous, 12--20 x 9--15 mm",
    k("fruit_colour", "greenish yellow"),
    k("fruit_shape", "ellipsoid"),
    k("fruit_surface_hairs"),
    lw("fruit", "12--20 x 9--15 mm"),
    "fruit | colour | when young"
  ),
  C(
    "Seeds none to 7 per fruit, 6--7.5 x 4.5--5 mm, testa smooth",
    n("seeds_per_fruit", "to 7"),
    lw("seed", "6--7.5 x 4.5--5 mm"),
    k("seed_surface_texture", "smooth", "smooth"),
    "seed | count | none in some fruits"
  ),
  S("Ecology"),
  flowering("Flowering in February--November", "February--November"),
  fruiting(
    "fruiting in March--June and September--December",
    "March--June and September--December"
  )
)

glauca <- taxon(
  "Sarcotheca glauca",
  "species",
  region = region,
  P(291),
  tree(
    "Small to medium-sized tree to 21 m tall, 30 cm diameter; no buttresses",
    "to 21 m",
    "to 30 cm"
  ),
  C(
    "Bark smooth to slightly fissured, occasionally scaly, often warty",
    k("bark_texture", "smooth to slightly fissured"),
    "bark | texture | occasionally scaly, often warty"
  ),
  inner_bark("inner bark yellow-brown, sometimes with a pink tinge"),
  sapwood("Sapwood usually white or pale yellow, rarely pink"),
  twigs("Twigs rounded"),
  unifoliolate(
    "Leaves unifoliolate, stalk 7--30 mm long, 0.5--1 mm thick",
    "7--30 mm",
    "0.5--1 mm"
  ),
  petiolule("leaflet stalk 3--6 mm long, 1--1.5 mm thick"),
  blade(
    "blades elliptic to oblong, 4.5--11 x 1.5--5 cm",
    "4.5--11 x 1.5--5 cm"
  ),
  C("slightly larger on sterile twigs", "leaflet | size"),
  C(
    "papery to thinly leathery, glabrous",
    k("leaf_constitution", em = leaflet),
    k("leaf_hairs_adult_leaves", em = leaflet)
  ),
  C(
    "glaucous, dull, grey-green on the abaxial surface",
    k("leaf_glaucousness", em = "leaflet lower surface"),
    k("leaf_surface_reflectivity", em = "leaflet lower surface"),
    k(
      "leaf_surface_colour",
      "grey-green",
      "grey_green",
      em = "leaflet lower surface"
    )
  ),
  C(
    "sometimes shiny on the adaxial surface",
    k(
      "leaf_surface_reflectivity",
      em = "leaflet upper surface",
      q = "sometimes"
    )
  ),
  base("base broadly cuneate to rounded or subcordate"),
  apex(
    "apex acute, acuminate or caudate",
    "leaflet | shape | apex caudate has no level"
  ),
  veins(
    "lateral veins 5--7 pairs, more or less looping and joining near the margin"
  ),
  intercostal("intercostal veins net-like"),
  C(
    "Inflorescences 1--2 panicles together, erect, compact, usually many-flowered, 2--13 cm long",
    k("inflorescence_type", "panicles", "panicle"),
    v("inflorescence_length", "2--13 cm"),
    together,
    "inflorescence | description"
  ),
  C(
    "covered with minute rusty scale-like indumentum",
    "inflorescence | indumentum"
  ),
  pedicel(
    "Flower stalk with proximal part 2--5.5 mm long, distal part 1.5--2 mm long"
  ),
  C(
    "sepals dark red to crimson, ovate to oblong, 1.5--3 x 0.5--1.5 mm, apex rounded",
    lw("flower_sepal", "1.5--3 x 0.5--1.5 mm"),
    "sepals | colour",
    "sepals | shape"
  ),
  C(
    "minutely hairy on the abaxial surface, glabrescent in fruit",
    sepals_in_fruit
  ),
  C(
    "petals red, darker at apex, oblong to lanceolate, 3.5--6 x 1--2 mm",
    k("flower_colour"),
    petal_shape("oblong lanceolate"),
    lw("flower_petal", "3.5--6 x 1--2 mm")
  ),
  C(
    "apex rounded to slightly emarginate, 0.5--1.5-mm-long-clawed",
    "petals | shape | apex",
    "petals | size | claw"
  ),
  P(292),
  filaments(
    "filaments in short-styled form 2--2.5 mm and 2.5--3.5 mm",
    "short",
    "2--2.5 mm",
    "2.5--3.5 mm"
  ),
  filaments(
    "in long-styled form 1--1.5 mm and 1.5--2 mm long",
    "long",
    "1--1.5 mm",
    "1.5--2 mm"
  ),
  C("ovary ellipsoid, rusty hairy", "ovary | shape", "ovary | indumentum"),
  style("styles in short-styled form 0.5--1 mm long", "short", "0.5--1 mm"),
  style("in long-styled form 2.5--3 mm long", "long", "2.5--3 mm"),
  C(
    "Fruits bright pink to dark red, turning black when old",
    k("fruit_colour", "bright pink to dark red"),
    "fruit | colour | when old"
  ),
  C(
    "ellipsoid to nearly round, 7.5--12.5 x 5--11 mm",
    k("fruit_shape"),
    lw("fruit", "7.5--12.5 x 5--11 mm")
  ),
  C(
    "Seeds 1--9 per fruit, 6--7 x 3.5--4 mm, testa smooth",
    n("seeds_per_fruit", "1--9"),
    lw("seed", "6--7 x 3.5--4 mm"),
    k("seed_surface_texture", "smooth", "smooth")
  ),
  S("Ecology"),
  flowering(
    "Flowering in February--April and September--December",
    "February--April and September--December"
  ),
  fruiting("fruiting in October--May", "October--May")
)

macrophylla <- taxon(
  "Sarcotheca macrophylla",
  "species",
  region = region,
  P(292),
  tree(
    "Small tree to 15 m tall, 10 cm diameter; no buttresses",
    "to 15 m",
    "to 10 cm"
  ),
  C("Bark smooth, pale brown", k("bark_texture"), k("bark_colour")),
  inner_bark("inner bark reddish"),
  sapwood("Sapwood white"),
  C(
    "Twigs 4-angled when young and rounded when old",
    k("stem_shape", "4-angled", "angular", em = "young twigs"),
    k("stem_shape", "rounded", "terete", em = "old twigs")
  ),
  unifoliolate(
    "Leaves unifoliolate, stalk 5--12 mm long, 1.5--3 mm thick",
    "5--12 mm",
    "1.5--3 mm"
  ),
  petiolule("leaflet stalk 3--9 mm long, 1--3 mm thick"),
  blade(
    "blades oblong to oblanceolate, 15--26 x 3--9 cm",
    "15--26 x 3--9 cm"
  ),
  C("thinly leathery", k("leaf_constitution", em = leaflet)),
  C(
    "adaxial surface glabrous",
    k("leaf_hairs_adult_leaves", em = "leaflet upper surface")
  ),
  C(
    "abaxial surface puberulous on the veins",
    k("leaf_hairs_adult_leaves", em = "leaflet lower surface")
  ),
  base("base rounded to truncate or subcordate"),
  apex(
    "apex acuminate to cuspidate",
    "leaflet | shape | apex cuspidate has no level"
  ),
  C(
    "midrib puberulous, sunken above",
    "leaflet midrib | indumentum",
    "midrib | surface | relief"
  ),
  veins(
    "lateral veins 6--13 pairs, distinctly prominent on the abaxial surface"
  ),
  intercostal("intercostal veins net-like, distinctly prominent"),
  C(
    "Inflorescences 1--4 panicles together, slender, lax, pendulous",
    k("inflorescence_type", "panicles", "panicle"),
    together,
    "inflorescence | description"
  ),
  C(
    "12--85 cm long, brown-puberulous",
    v("inflorescence_length", "12--85 cm"),
    "inflorescence | indumentum"
  ),
  pedicel(
    "Flower stalk with proximal part to 2 mm long, distal part to 1 mm long"
  ),
  C(
    "sepals obovate to ovate, 1.5--2.5 x 1--1.5 mm, apex rounded",
    lw("flower_sepal", "1.5--2.5 x 1--1.5 mm"),
    "sepals | shape"
  ),
  C("abaxially rusty hairy, puberulous in fruit", sepals_in_fruit),
  C(
    "petals dark red, obovate-oblong to oblanceolate, 3--5 x 1--2 mm",
    k("flower_colour"),
    petal_shape("obovate oblong oblanceolate"),
    lw("flower_petal", "3--5 x 1--2 mm")
  ),
  C(
    "apex obtuse to emarginate, to 0.5-mm-long-clawed",
    "petals | shape | apex",
    "petals | size | claw"
  ),
  filaments(
    "filaments in short-styled form 1--2 mm and 2--3 mm long",
    "short",
    "1--2 mm",
    "2--3 mm"
  ),
  filaments(
    "in long-styled form 1--1.5 mm and 1.5--2.0 mm long",
    "long",
    "1--1.5 mm",
    "1.5--2.0 mm"
  ),
  C(
    "ovary subglobose to ellipsoid, densely hairy",
    "ovary | shape",
    "ovary | indumentum"
  ),
  style(
    "styles in short-styled form 0.25--0.75 mm long",
    "short",
    "0.25--0.75 mm"
  ),
  style("in long-styled form 1--2 mm long", "long", "1--2 mm"),
  C(
    "Fruits dark red, subglobose, 6--11 x 5--8 mm, glabrescent, glossy",
    k("fruit_colour"),
    k("fruit_shape"),
    lw("fruit", "6--11 x 5--8 mm"),
    k("fruit_surface_reflectivity"),
    "fruit | indumentum | glabrescent"
  ),
  C(
    "Seeds to 9 x 4 mm, testa wrinkled",
    v("seed_length", "to 9 mm"),
    v("seed_width", "to 4 mm"),
    k("seed_surface_texture", "wrinkled", "wrinkled")
  ),
  P(294),
  S("Ecology"),
  both("Flowering and fruiting in January-May", "January-May")
)

ochracea <- taxon(
  "Sarcotheca ochracea",
  "species",
  region = region,
  P(294),
  tree(
    "Small tree to 10 m tall, 10 cm diameter; no buttresses",
    "to 10 m",
    "to 10 cm"
  ),
  C("Bark brownish", k("bark_colour")),
  inner_bark("inner bark pale brown"),
  twigs("Twigs rounded"),
  unifoliolate(
    "Leaves unifoliolate, stalk 8--24 mm long, 1.5--2 mm thick",
    "8--24 mm",
    "1.5--2 mm"
  ),
  petiolule("leaflet stalk 3--6 mm long, 1.5--3 mm thick"),
  blade(
    "blades elliptic to oblong, 7.5--19.5 x 4--10 cm",
    "7.5--19.5 x 4--10 cm"
  ),
  C(
    "adaxial surface glabrous",
    k("leaf_hairs_adult_leaves", em = "leaflet upper surface")
  ),
  C(
    "abaxial surface rusty-pubescent to velvety",
    k("leaf_hairs_adult_leaves", em = "leaflet lower surface")
  ),
  base("base obtuse to rounded"),
  C(
    "margin slightly wavy and curved towards the abaxial surface",
    k(
      "leaf_margin_posture",
      "wavy curved_towards_the_abaxial_surface",
      "undulate revolute",
      em = leaflet
    )
  ),
  apex("apex acuminate"),
  veins("lateral veins 6--9 pairs, abaxial surface prominent"),
  intercostal("intercostal veins net-like, prominent"),
  C(
    "Inflorescences 1--2 panicles together, erect to pendulous, compact to elongate, branched in comb-like way, many-flowered, 7--64 cm long, rusty-velvety",
    k("inflorescence_type", "panicles", "panicle"),
    v("inflorescence_length", "7--64 cm"),
    together,
    "inflorescence | description",
    "inflorescence | indumentum"
  ),
  pedicel(
    "Flower stalk with proximal part 4--8 mm long, distal part 0.5--1 mm long"
  ),
  C(
    "sepals reddish brown, obovate, 2.5--3 x 2--3 mm, apex rounded to retuse",
    lw("flower_sepal", "2.5--3 x 2--3 mm"),
    "sepals | colour",
    "sepals | shape"
  ),
  C(
    "rusty-puberulous on the abaxial surface, puberulous in fruit",
    sepals_in_fruit
  ),
  C(
    "petals scarlet, darker at apex, obovate to lanceolate, 6--8 x 1.5--2 mm",
    k("flower_colour"),
    petal_shape("obovate lanceolate"),
    lw("flower_petal", "6--8 x 1.5--2 mm")
  ),
  C(
    "apex obtuse to rounded, 1.5--2.0-mm-long-clawed",
    "petals | shape | apex",
    "petals | size | claw"
  ),
  filaments(
    "filaments in short-styled form c. 2.5 mm and 3.5 mm long",
    "short",
    "c. 2.5 mm",
    "3.5 mm"
  ),
  filaments(
    "in long-styled form 1.5--2 mm and 2--2.5 mm long",
    "long",
    "1.5--2 mm",
    "2--2.5 mm"
  ),
  C("ovary subglobose, rusty hairy", "ovary | shape", "ovary | indumentum"),
  style("styles in short-styled form 0.5--1 mm long", "short", "0.5--1 mm"),
  style("in long-styled form 2--2.5 mm long", "long", "2--2.5 mm"),
  C(
    "Fruits bright red, subglobose to oblong with rounded apex, 8--15 x 6--15 mm",
    k("fruit_colour"),
    k("fruit_shape", "subglobose to oblong"),
    lw("fruit", "8--15 x 6--15 mm"),
    "fruit | shape | rounded apex"
  ),
  C(
    "Seeds 1--2 per fruit, 5--7 x 3--4.5 mm, testa wrinkled",
    n("seeds_per_fruit", "1--2"),
    lw("seed", "5--7 x 3--4.5 mm"),
    k("seed_surface_texture", "wrinkled", "wrinkled")
  ),
  S("Ecology"),
  both("Flowering and fruiting in April--October", "April--October")
)

rubrinervis <- taxon(
  "Sarcotheca rubrinervis",
  "species",
  region = region,
  P(294),
  tree(
    "Small to medium-sized tree to 20 m tall, 30 cm diameter; no buttresses",
    "to 20 m",
    "to 30 cm"
  ),
  C(
    "Bark smooth, thin, reddish to reddish brown",
    k("bark_texture", "smooth", "smooth"),
    k("bark_colour", "reddish, reddish brown", "red brown"),
    "bark | size | thin"
  ),
  inner_bark(
    "inner bark yellow or yellowish brown, sometimes with a pink tinge, fibrous"
  ),
  sapwood("Sapwood white or pale yellow"),
  twigs("Twigs rounded"),
  unifoliolate(
    "Leaves unifoliolate, stalk 6--20 mm long, 1.5--2 mm thick",
    "6--20 mm",
    "1.5--2 mm"
  ),
  petiolule("leaflet stalk 2--4 mm long, 1.5--2 mm thick"),
  blade("blades oblong to lanceolate, 6.5--15 x 2--6 cm", "6.5--15 x 2--6 cm"),
  C("glabrous", k("leaf_hairs_adult_leaves", em = leaflet)),
  C(
    "abaxial surface not or sometimes slightly glaucous",
    k(
      "leaf_glaucousness",
      "not glaucous",
      "not_glaucous",
      em = "leaflet lower surface",
      q = "usually"
    ),
    k(
      "leaf_glaucousness",
      "slightly glaucous",
      "subglaucous",
      em = "leaflet lower surface",
      q = "sometimes"
    )
  ),
  base("base obtuse to rounded"),
  apex("apex acute to acuminate"),
  veins(
    "lateral veins 4--11 pairs, often with reddish tinge, more or less looping and joining near the margin"
  ),
  intercostal(
    "intercostal veins irregular, the more prominent ones running from vein to vein or from vein to midrib, fainter ones net-like"
  ),
  C(
    "Inflorescences 1--2 panicles together, elongate, lax, pendulous, 6--36 cm long, rusty puberulous",
    k("inflorescence_type", "panicles", "panicle"),
    v("inflorescence_length", "6--36 cm"),
    together,
    "inflorescence | description",
    "inflorescence | indumentum"
  ),
  pedicel(
    "Flower stalk with proximal part 3--5 mm long, distal part up to 1 mm long"
  ),
  C(
    "sepals ovate to lanceolate, 1.5--2.5 x 1--1.5 mm, apex acute to emarginate",
    lw("flower_sepal", "1.5--2.5 x 1--1.5 mm"),
    "sepals | shape"
  ),
  C("minutely rusty hairy at base, puberulous in fruit", sepals_in_fruit),
  C(
    "petals red or rarely white, lanceolate, twice as long as sepals",
    k("flower_colour", "red", q = "usually"),
    k("flower_colour", "white", q = "rarely"),
    petal_shape("lanceolate"),
    "petals | size | relative to the sepals"
  ),
  C(
    "apex rounded to emarginate, 0.5--1-mm-long-clawed",
    "petals | shape | apex",
    "petals | size | claw"
  ),
  filaments(
    "filaments in short-styled form 1.5--2 mm and 2.5--3 mm long",
    "short",
    "1.5--2 mm",
    "2.5--3 mm"
  ),
  filaments(
    "in long-styled form 0.5--1 mm and 1--1.5 mm long",
    "long",
    "0.5--1 mm",
    "1--1.5 mm"
  ),
  C("ovary subglobose, densely hairy", "ovary | shape", "ovary | indumentum"),
  P(295),
  style("styles in short-styled form c. 0.5 mm long", "short", "c. 0.5 mm"),
  style("in long-styled form 1.5--2 mm long", "long", "1.5--2 mm"),
  C(
    "Fruits pink to bright red, subglobose, 6--10 x 5--10 mm, glaucous to glossy",
    k("fruit_colour"),
    k("fruit_shape"),
    lw("fruit", "6--10 x 5--10 mm"),
    k("fruit_surface_reflectivity", "glaucous glossy", "glaucous shiny")
  ),
  C(
    "Seeds to 6.5 x 5 mm, testa smooth to more or less wrinkled",
    v("seed_length", "to 6.5 mm"),
    v("seed_width", "to 5 mm"),
    k("seed_surface_texture", "smooth wrinkled", "smooth wrinkled")
  ),
  S("Ecology"),
  both("Flowering and fruiting in March--December", "March--December")
)

own <- bind_rows(
  family,
  oxalis,
  biophytum,
  dapania,
  averrhoa,
  sarcotheca,
  diversifolia,
  glauca,
  macrophylla,
  ochracea,
  rubrinervis
)
annotated_only <- c("Oxalis", "Biophytum", "Dapania", "Averrhoa")
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(block %in% annotated_only, "key annotation", "accepted"),
    flag = case_when(
      block == "Averrhoa" ~
        "Annotated only in the key to genera (p. 289), no detailed treatment; only the habit is scored, at genus rank. Both species are cultivated fruit trees.",
      block %in% annotated_only ~
        "Annotated only in the key to genera (p. 288), no detailed treatment; only the habit is scored, at genus rank."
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
