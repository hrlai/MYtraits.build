# Bojo_1995: Sonneratiaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 443-451.
#
# Input:   the clauses typed below from the text layer of Sonneratiaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Bojo_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Bojo_1995"
page_offset <- 436L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
tree <- function(raw, height, dbh) {
  C(
    raw,
    k("plant_growth_form"),
    v("plant_height", height),
    v("plant_diameter_breast_height", dbh)
  )
}
trunk <- function(raw) C(raw, "trunk | shape")
inner_bark <- function(raw) C(raw, "inner bark | colour")
sapwood <- function(raw) C(raw, "sapwood | colour")
lenticels <- "bark | surface | lenticellate"
twig_posture <- function(raw) C(raw, "twigs | arrangement | posture")
veins <- function(raw, marginal = FALSE) {
  C(
    raw,
    if (marginal) {
      k(
        "leaf_intramarginal_vein",
        "intra-marginal vein",
        "intramarginal_vein_present"
      )
    },
    "lateral veins | description"
  )
}
petiole <- function(raw, x) C(raw, v("petiole_length", x))
bud <- "flower bud"
bud_shape <- "flower bud | shape"
lobe <- "calyx lobe"
calyx <- function(raw) C(raw, "calyx | description")
filaments <- function(raw) C(raw, "filaments | colour")
# One cell per carpel (question 1).
ovary <- function(raw, x) C(raw, n("flower_structural_carpels_count", x))
fruit_base <- function(raw) C(raw, "fruit | description | calyx and style")
merous <- function(raw, x) C(raw, n("flower_perianth_merism", x))
scent <- function(term) k("flower_scent_production", term, "scent_produced")

family <- taxon(
  "Sonneratiaceae",
  "family",
  P(443),
  C("Trees", k("plant_growth_form")),
  C(
    "Bark cream to grey",
    k("bark_colour"),
    "bark | colour | cream has no level"
  ),
  C("smooth or shallowly irregularly flaky", k("bark_texture")),
  inner_bark("inner bark soft, brown"),
  sapwood("Sapwood soft, pale yellow"),
  C(
    "Leaves simple, opposite, biseriate, entire, coriaceous",
    k("leaf_compoundness"),
    k("leaf_phyllotaxis"),
    k("leaf_arrangement", "biseriate", "distichous"),
    k("leaf_margin"),
    k("leaf_constitution")
  ),
  C(
    "short- stalked, without stipules",
    "petiole | size",
    k("leaf_stipule_presence", "without_stipules", "stipule_absent")
  ),
  C(
    "Inflorescences terminal corymbs or 1--3-flowered fascicles",
    k("inflorescence_type"),
    "inflorescence | arrangement | fascicles"
  ),
  C(
    "Flowers bisexual, pedicelled, rather large, regular",
    k("flower_structural_sex_type"),
    k("flower_perianth_symmetry"),
    "flower | size",
    "pedicel | presence"
  ),
  C(
    "sepals persistent, thickly leathery, connate at base to form a tube or cup",
    k("flower_sepal_fusion", "connate", "connate"),
    "sepals | description"
  ),
  C(
    "with 4--8 triangular lobes",
    n("flower_perianth_merism", "4--8"),
    "sepals | shape"
  ),
  C(
    "segments valvate in bud, often reddish inside",
    "sepals | description"
  ),
  C(
    "petals absent or as many as sepals, broad and wrinkled or very narrow and smooth, alternating with the sepals",
    "petals | description"
  ),
  C(
    "stamens 12 to many",
    n("flower_fertile_stamens_count", "12")
  ),
  C(
    "inserted on the sepals, 1--many seriate, inflexed in bud",
    "stamens | arrangement"
  ),
  C("filamens filiform to subulate", "filaments | shape"),
  C("anthers 2-celled, kidney- shaped or oblong", "anthers | shape"),
  C(
    "opening lengthwise",
    k("flower_anther_dehiscence", "lengthwise", "longitudinal_slit")
  ),
  C(
    "ovary superior, sessile and with a broad base, enclosed by the calyx-base until it expands",
    k("flower_ovary_position", "superior", "superior"),
    "ovary | description"
  ),
  ovary("4--20-celled", "4--20"),
  C("septa thin", "ovary | description | septa"),
  C(
    "style 1, long, stout, stigma 1, capitate or slightly lobed",
    "style | description",
    "stigma | shape"
  ),
  C(
    "ovules anatropous many, placentation axile",
    k("flower_gynoecium_placentation", "axile", "axile"),
    "ovules | count"
  ),
  C(
    "Fruits many-seeded berries (in Sonneratia) or dehiscent capsules (in Duabanga)",
    k("fruit_type"),
    "fruit | count | many seeds"
  ),
  fruit_base("subtended by the persistent calyx-tube"),
  C(
    "Seeds small, without endosperm; embryo straight",
    "seed | size",
    "seed | description | endosperm and embryo"
  ),
  S("Ecology"),
  C(
    "The flowers produce a mild sour to musty odour",
    scent("mild sour to musty odour")
  ),
  C(
    "expand at sunset, last for only one night",
    k("flower_opening_time", "sunset", "evening"),
    "flower | phenology | open for one night"
  ),
  C(
    "are pollinated by nectarivorous bats",
    k("pollination_syndrome", "nectarivorous bats", "bat")
  )
)

duabanga <- taxon(
  "Duabanga",
  "genus",
  P(443),
  C("dehiscent capsules (in Duabanga)", k("fruit_type")),
  P(445),
  C("Medium-sized to big trees", k("plant_growth_form")),
  C(
    "crown monopodial, rather open, ultimate branches drooping",
    k("stem_branching_form"),
    k("plant_canopy_form"),
    "branches | arrangement | posture"
  ),
  C(
    "bole with insignificant concave buttresses at base",
    k("stem_base_form")
  ),
  C(
    "Bark smooth, pale ochreous-cream or grey",
    k("bark_texture"),
    k("bark_colour"),
    "bark | colour | ochreous-cream has no level"
  ),
  inner_bark("inner bark pale yellow, soft, fibrous"),
  sapwood("Sapwood white, soft"),
  C(
    "Twigs 4-angled or winged, often with an interpetiolar ridge",
    k("stem_shape", em = "twigs"),
    "twigs | shape | interpetiolar ridge"
  ),
  C(
    "Leaves oblong-ovate, base heart-shaped",
    k("leaf_shape"),
    k("leaf_base_shape", "heart-shaped", "cordate")
  ),
  C(
    "glaucous beneath, coriaceous",
    k("leaf_glaucousness", em = "lower surface"),
    k("leaf_constitution")
  ),
  veins(
    "lateral veins prominent beneath, looped at the margin forming intra- marginal veins",
    marginal = TRUE
  ),
  C("petioles short", "petiole | size"),
  C(
    "Flowers 5--many, in terminal corymbs",
    k("inflorescence_type"),
    "inflorescence | count | flowers"
  ),
  merous("4--8-merous", "4--8"),
  calyx("calyx fleshy, green, cup-shaped with triangular segments"),
  C(
    "petals shortly clawed, white or yellowish, broad, wrinkled",
    k("flower_colour"),
    "petals | description"
  ),
  C(
    "stamens 12 or many, 1-seriate",
    n("flower_fertile_stamens_count", "12"),
    n("flower_androecium_structural_whorls_count", "1")
  ),
  C(
    "anther recurved over one end of the connective",
    "anthers | description"
  ),
  ovary("ovary 4--8-celled", "4--8"),
  C("stigma stout, lobed", "stigma | shape"),
  C(
    "Fruits 4--8-valved, loculicidally dehiscent",
    k("fruit_dehiscence", "dehiscent", "dehiscent"),
    "fruit | count | valves"
  ),
  C(
    "Seeds tailed at both ends by the extended testa",
    "seed | shape | tails"
  ),
  S("Ecology"),
  P(446),
  C(
    "The seeds are readily dispersed by wind",
    k("dispersal_syndrome", "dispersed by wind", "anemochory"),
    k("dispersers", "wind", "wind")
  )
)

moluccana <- taxon(
  "Duabanga moluccana",
  "species",
  region = region,
  P(446),
  tree("Tree to 45 m tall and 100 cm diameter", "to 45 m", "to 100 cm"),
  C("with or without buttresses", "buttresses | presence"),
  trunk("trunk columnar"),
  C(
    "Bark smooth becoming fissured or scaly with age, lenticellate",
    k("bark_texture"),
    "bark | texture | scaly has no level",
    lenticels
  ),
  C("grey or brownish", k("bark_colour")),
  inner_bark("inner bark yellowish or pale brown, soft and fibrous"),
  sapwood("Sapwood cream, darkening purplish on exposure"),
  C("Twigs 3--8 mm diameter, slender", "twigs | size"),
  C(
    "4-angled, becoming terete with age",
    k("stem_shape", "4-angled", "angular", em = "twigs"),
    "twigs | shape | with age"
  ),
  C(
    "hairy when young, glabrescent",
    "twigs | indumentum | glabrescent"
  ),
  C(
    "Leaves ovate, oblong or oblanceolate, 10--26 x 4--13 cm",
    k("leaf_shape"),
    lw("leaf", "10--26 x 4--13 cm")
  ),
  C(
    "dark green above, paler beneath",
    k("leaf_surface_colour", "dark green", "dark_green", em = "upper surface"),
    "leaf | colour | lower surface"
  ),
  C("leathery", k("leaf_constitution")),
  C(
    "base shallowly heart-shaped",
    k("leaf_base_shape", "heart-shaped", "cordate")
  ),
  C("apex acuminate", k("leaf_apex_shape")),
  C("midrib prominent beneath", "midrib | surface | relief"),
  veins(
    "lateral veins 11--26 pairs, joined near the margin to form an intra-marginal vein",
    marginal = TRUE
  ),
  petiole("petioles 5--10 mm long", "5--10 mm"),
  C(
    "Inflorescences few to many-flowered, dense or rather lax",
    "inflorescence | description"
  ),
  C(
    "pubescent at first, becoming glabrous",
    "inflorescence | indumentum | with age"
  ),
  C(
    "Flower-buds 2 x 1.5 cm, ovoid, ribbed, acute",
    lw("bud", "2 x 1.5 cm", em = bud),
    bud_shape
  ),
  merous("Flowers 4-merous", "4"),
  C("with musty odour", scent("musty odour")),
  calyx("calyx-tube c. 2 cm across at anthesis"),
  C(
    "lobes 4, c. 1--2 cm deep",
    v(
      "flower_sepal_length",
      "c. 1--2 cm",
      em = lobe,
      note = "Printed as the depth of the lobes."
    )
  ),
  C(
    "petals 4, c. 2 x 1.2 cm, yellowish or cream, falling off early",
    lw("flower_petal", "c. 2 x 1.2 cm"),
    k("flower_colour"),
    "petals | persistence"
  ),
  C("stamens 12", n("flower_fertile_stamens_count", "12")),
  C(
    "anthers yellow turning to pale brown",
    k("flower_anther_colour", "yellow", "yellow"),
    "anthers | colour | with age"
  ),
  C(
    "style c. 40 mm long, dark red",
    v("flower_style_length", "c. 40 mm"),
    k("flower_style_colour", "red", "red")
  ),
  C("stigma dark green", "stigma | colour"),
  C(
    "Fruits ovoid or oblong, 4-valved, 1.5--3 x 1--2 cm",
    k("fruit_shape"),
    lw("fruit", "1.5--3 x 1--2 cm"),
    "fruit | count | valves"
  ),
  C("Seeds c. 0.7 mm long", v("seed_length", "c. 0.7 mm"))
)

sonneratia <- taxon(
  "Sonneratia",
  "genus",
  P(447),
  C(
    "Small to medium-sized glabrous trees",
    k("plant_growth_form"),
    "plant | indumentum | glabrous, organ not named"
  ),
  C(
    "with sympodial crown and low branching",
    "crown | branching | sympodial has no level"
  ),
  C(
    "bole fluted at base",
    k("stem_base_form", "fluted", "fluted")
  ),
  C(
    "surrounded by spindle-shaped breathing roots (pneumatophores)",
    "root | description | pneumatophores"
  ),
  C("buttresses absent", "buttresses | presence"),
  C(
    "Bark smooth, becoming scaly or finely fissued with age, lenticellate",
    k("bark_texture", "smooth fissued", "smooth furrowed"),
    "bark | texture | scaly has no level",
    lenticels
  ),
  C(
    "pale grey- green to dark brownish grey",
    k("bark_colour", "grey green brownish grey", "grey green brown")
  ),
  inner_bark("inner bark pinkish or brownish, rather watery"),
  twig_posture(
    "Young twigs (branchlets) drooping or erect, distinctly jointed above the nodes"
  ),
  C(
    "4-angled, becoming terete with age",
    k("stem_shape", "4-angled", "angular", em = "twigs"),
    "twigs | shape | with age"
  ),
  C(
    "Flowers in terminal clusters of 1--3",
    k("inflorescence_type"),
    "inflorescence | count | flowers"
  ),
  merous("4--8-merous", "4--8"),
  calyx(
    "calyx cup-shaped, 4--8-lobed, segments ovate or triangular, often reddish within"
  ),
  C(
    "petals absent or 4--8, narrow, and falling off early",
    "petals | description"
  ),
  C(
    "stamens many, falling off early",
    "stamens | count",
    "stamens | persistence"
  ),
  ovary("ovary 10- to many-celled", "10"),
  C("style slender, sinuous in bud", "style | shape"),
  C(
    "Fruits indehiscent berries",
    k("fruit_type"),
    k("fruit_dehiscence", "indehiscent", "indehiscent")
  ),
  C(
    "depressed-globose",
    "fruit | shape | depressed-globose has no level"
  ),
  fruit_base(
    "tipped by the persistent style and seated on the persistent star-like calyx-cup"
  ),
  C("pericarp leathery", "pericarp | texture"),
  C(
    "Seeds many, embedded in foul-smelling pulp, not tailed at both ends; embryo straight",
    "seed | count",
    "seed | description | pulp and embryo"
  ),
  S("Ecology"),
  C(
    "The flowers are ephemeral and pollinated by nectar-feeding bats and birds",
    k("pollination_syndrome", "nectar-feeding bats and birds", "bat bird"),
    "flower | phenology | ephemeral"
  ),
  C(
    "The fruits are water-dispersed",
    k("dispersal_syndrome", "water-dispersed", "hydrochory"),
    k("dispersers", "water", "water")
  )
)

alba <- taxon(
  "Sonneratia alba",
  "species",
  region = region,
  P(449),
  tree("Tree to 40 m tall and 70 cm diameter", "to 40 m", "to 70 cm"),
  trunk("stems usually crooked"),
  C(
    "crown rather open, more or less broadly oblong, low-branching",
    k("plant_canopy_form"),
    "crown | shape | oblong has no level"
  ),
  twig_posture("Young twigs erect"),
  C(
    "Bark slightly cracked to fissured",
    k("bark_texture"),
    "bark | texture | cracked has no level"
  ),
  C(
    "grey to brownish above normal tide mark, lenticels usually present",
    k("bark_colour"),
    lenticels
  ),
  inner_bark(
    "inner bark not laminated, mottled cream and pinkish brown"
  ),
  C("Leaves fleshy", k("leaf_constitution")),
  C(
    "broadly obovate to rarely ovate, 3.5--10 x 2--7.5 cm",
    k("leaf_shape", "broadly_obovate", "widely_obovate", q = "usually"),
    k("leaf_shape", "ovate", "ovate", q = "rarely"),
    lw("leaf", "3.5--10 x 2--7.5 cm")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C("apex broadly rounded", k("leaf_apex_shape")),
  veins("lateral veins 7--9 pairs, thin, inconspicuous"),
  petiole("petioles 7--13 mm, stout", "7--13 mm"),
  C(
    "Flower-buds oblong, 2--2.5 x 1.5 cm",
    lw("bud", "2--2.5 x 1.5 cm", em = bud),
    bud_shape
  ),
  C(
    "Flowers solitary or in terminal clusters of 2--3",
    k("inflorescence_type"),
    "inflorescence | count | flowers"
  ),
  merous("6--7(--8)-merous", "6--7(--8)"),
  calyx(
    "calyx 1.5--2.5 cm long, cup obconical, ribbed or angular, angles as many as segments and alternating with them"
  ),
  C(
    "segments 6--7, ovate-oblong, 1.3--2 cm long",
    v("flower_sepal_length", "1.3--2 cm", em = lobe),
    "calyx | shape | lobes"
  ),
  calyx("inner surface red, especially at base"),
  C(
    "petals 6--7, linear, inconspicous and almost resemble the filaments, white, pink at base",
    petal_shape("linear"),
    k("flower_colour"),
    "petals | description"
  ),
  filaments("filaments white"),
  ovary("ovary 14--18-celled", "14--18"),
  C(
    "Fruits 4--5 cm long, 3--4 cm across, dark green",
    v("fruit_length", "4--5 cm"),
    v("fruit_width", "3--4 cm"),
    k("fruit_colour")
  ),
  fruit_base("subtended by the ribbed calyx-cup")
)

caseolaris <- taxon(
  "Sonneratia caseolaris",
  "species",
  region = region,
  P(450),
  tree("Tree to 20 m tall and 30 cm diameter", "to 20 m", "to 30 cm"),
  trunk("stems frequently leaning and crooked"),
  C("crown rather open", k("plant_canopy_form")),
  C(
    "Bark smooth, greenish grey and lenticellate when young",
    k("bark_texture", em = "young bark"),
    k("bark_colour", em = "young bark"),
    lenticels
  ),
  C(
    "becoming irregularly fissured and pale brown with age",
    k("bark_texture", em = "mature bark"),
    k("bark_colour", em = "mature bark")
  ),
  inner_bark("inner bark cream or pinkish brown, faintly laminated"),
  C("exudate watery", "bark | sap"),
  twig_posture(
    "Young twigs drooping, yellowish brown turning to greenish brown with age"
  ),
  C(
    "Leaves elliptic to elliptic-ovate, 3.8--9.5 x 2--8 cm",
    k("leaf_shape", "elliptic ovate", "elliptical ovate"),
    lw("leaf", "3.8--9.5 x 2--8 cm")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C("apex blunt or subacuminate", k("leaf_apex_shape")),
  veins("lateral veins 8--12 pairs, thin and inconspicuous"),
  petiole("petiole 7--11 mm long, reddish", "7--11 mm"),
  C(
    "Flower buds broadly ovoid or oblong to subglobose, 2--2.5 x 1--1.5 cm",
    lw("bud", "2--2.5 x 1--1.5 cm", em = bud),
    bud_shape
  ),
  merous("Flowers 6--8-merous", "6--8"),
  calyx(
    "calyx at anthesis shallowly cup-shaped, smooth, segments 6--8, usually longer than the tube, cream or pale yellow inside, base crimson, forming a crimson ring around the fruit"
  ),
  C(
    "petals linear-lanceolate, 6--8, 20--25 x 1.5--2 mm, dark red",
    petal_shape("linear lanceolate"),
    lw("flower_petal", "20--25 x 1.5--2 mm"),
    k("flower_colour")
  ),
  filaments("filaments white, bright pink at base"),
  ovary("ovary 16--21-celled", "16--21"),
  C(
    "Fruits c. 4 cm long, 7.5 cm across, dark green",
    v("fruit_length", "c. 4 cm"),
    v("fruit_width", "7.5 cm"),
    k("fruit_colour")
  ),
  fruit_base(
    "crowned with persistent conically thickened style base, subtended by the flattened, green calyx-tube with horizontally spreading lobes"
  )
)

ovata <- taxon(
  "Sonneratia ovata",
  "species",
  region = region,
  P(450),
  tree("Tree to 20 m tall and 20 cm diameter", "to 20 m", "to 20 cm"),
  trunk("stems short and usually twisted"),
  C(
    "Bark grey, smooth to slightly fissured, lenticellate",
    k("bark_colour"),
    k("bark_texture"),
    lenticels
  ),
  inner_bark("inner bark pale brown to reddish, faintly laminated"),
  twig_posture("Young twigs erect, greyish brown"),
  # The page break splits the leaf size.
  C(
    "Leaves usually ovate to orbicular or broadly ovate, 2.5--7.5 x",
    k(
      "leaf_shape",
      "ovate orbicular broadly_ovate",
      "ovate orbicular widely_ovate",
      q = "usually"
    ),
    v("leaf_length", "2.5--7.5 cm")
  ),
  P(451),
  C("3--9 cm", v("leaf_width", "3--9 cm")),
  C(
    "base rounded or subcordate",
    k("leaf_base_shape")
  ),
  C("apex broadly rounded", k("leaf_apex_shape")),
  veins(
    "adaxial surface slightly corrugated by the fine but conspicuous 9--10 pairs of lateral veins"
  ),
  petiole("petioles 4--11 mm long", "4--11 mm"),
  C(
    "Flowers usually in terminal clusters of 2--3(--4), occasionally solitary",
    k("inflorescence_type", "terminal", "terminal", q = "usually"),
    k("inflorescence_type", "solitary", "solitary", q = "occasionally"),
    "inflorescence | count | flowers"
  ),
  C(
    "buds broadly ovoid, apex rounded or obtuse, finely verruculose, 1.5--2 x 1--1.5 cm",
    lw("bud", "1.5--2 x 1--1.5 cm", em = bud),
    bud_shape
  ),
  calyx(
    "calyx cup-shaped, tapering abruptly into a stalk-like base, ribbed"
  ),
  C(
    "segments usually 6, ovate-triangular, 13--15 mm long",
    n("flower_perianth_merism", "6", q = "usually"),
    v("flower_sepal_length", "13--15 mm", em = lobe),
    "calyx | shape | lobes"
  ),
  calyx("inner surface tinged reddish at base"),
  C("petals absent", "petals | presence"),
  filaments("filaments white"),
  ovary("ovary 13--15- celled", "13--15"),
  C(
    "Fruits c. 4 cm long, 7 cm across",
    v("fruit_length", "c. 4 cm"),
    v("fruit_width", "7 cm")
  ),
  C(
    "dark green when young, turning to yellowish green when ripe",
    k("fruit_colour", "yellowish green", "yellow green"),
    "fruit | colour | unripe"
  )
)

own <- bind_rows(
  family,
  duabanga,
  moluccana,
  sonneratia,
  alba,
  caseolaris,
  ovata
) |>
  # "12 to many", "12 or many" and "10- to many" give the lower bound only
  mutate(
    value_type = if_else(
      str_detect(trait_value_raw, "\\d(-? to| or) many") &
        str_detect(coalesce(trait, ""), "(stamens|carpels)_count$"),
      "minimum",
      value_type
    )
  )
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = if_else(
      block == "Sonneratia ovata",
      "Not recorded with certainty in Sabah (p. 451).",
      NA_character_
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
# "With or without buttresses" (p. 446) is not scored, so the genus value is
# not copied.
copied <- filter(
  copied,
  !(block == "Duabanga moluccana" & trait == "stem_base_form")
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
