# Wong_1995_4: Goodeniaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 213-218.
#
# Input:   the clauses typed below from the text layer of Goodeniaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Wong_1995_4/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Wong_1995_4"
page_offset <- 206L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
lobe <- "calyx lobe"
veins <- function(raw) C(raw, "lateral veins | description")
bracts <- function(raw) C(raw, "bracts | description")
stigma <- function(raw) C(raw, "stigma | indumentum | indusium")
axil_tufts <- "leaf axils | indumentum | hair tufts"
petiole <- function(raw, x) C(raw, v("petiole_length", x))
leaves <- function(raw, x) {
  C(
    raw,
    k("leaf_arrangement"),
    k("leaf_shape"),
    lw("leaf", x)
  )
}
# The glabrous lamina; the tufts of hairs stand in the leaf axils.
glabrous_leaf <- function(raw, ...) {
  C(
    raw,
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous"),
    axil_tufts,
    ...
  )
}
inflorescence <- function(raw, x) {
  C(
    raw,
    v("inflorescence_length", x),
    "inflorescence | branching"
  )
}
peduncle <- function(raw, x) C(raw, v("inflorescence_peduncle_length", x))
calyx <- function(raw, x) {
  C(
    raw,
    v("flower_sepal_length", x, em = lobe),
    "calyx | shape | cup and lobes",
    "calyx | indumentum"
  )
}
corolla <- function(raw, tube, free) {
  C(
    raw,
    v("flower_tube_length", tube, em = "corolla tube"),
    v("flower_corolla_lobe_length", free, em = "corolla lobe"),
    "corolla | indumentum"
  )
}
stamens <- function(raw, filament, anther) {
  C(
    raw,
    v("flower_filament_length", filament),
    v("flower_anther_length", anther)
  )
}
style <- function(raw, x) C(raw, v("flower_style_length", x))
fruits <- function(raw, x) {
  C(
    raw,
    k("fruit_shape"),
    v("fruit_length", x),
    k("fruit_surface_texture", "ridged", "ribbed")
  )
}
family <- taxon(
  "Goodeniaceae",
  "family",
  P(213),
  C(
    "Small trees, shrubs or herbs, or scrambling-climbing plants",
    k(
      "plant_growth_form",
      "trees shrubs herbs climbing_plants",
      "tree shrub herb climber"
    ),
    k("plant_climbing_mechanism", "scrambling", "scrambling")
  ),
  C(
    "Leaves spirally arranged or opposite, or whorled, simple, pinnately veined",
    k("leaf_arrangement"),
    k("leaf_phyllotaxis", "opposite whorled", "opposite whorled"),
    k("leaf_compoundness"),
    "leaf | venation"
  ),
  C("leaf axils often with hair tufts", axil_tufts),
  C(
    "stipules none",
    k("leaf_stipule_presence", "stipules_none", "stipule_absent")
  ),
  C(
    "Inflorescences cymose, bracteate",
    k("inflorescence_type"),
    "bracts | presence"
  ),
  C(
    "Flowers 5-merous, bisexual, protandrous (male parts maturing first)",
    n("flower_perianth_merism", "5"),
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    k("flower_dichogamy", "protandrous", "protandrous")
  ),
  C("calyx tubular with distinct lobes", "calyx | shape"),
  C(
    "corolla members fused into one or two broad lip-like structures in the open flower, the lobes with thin membranous margins",
    petal_fusion("fused", "connate"),
    "corolla | shape | one or two lips",
    "corolla | description | lobe margins"
  ),
  C(
    "stamens 5, free, borne on the calyx, filaments linear",
    n("flower_fertile_stamens_count", "5"),
    filament_fusion("free", "free"),
    "filaments | shape",
    "stamens | arrangement"
  ),
  C(
    "anthers basifixed and introrse, 2-celled",
    k("flower_anther_attachment", "basifixed", "basifixed"),
    k("flower_anther_orientation"),
    "anthers | description | cells"
  ),
  C("disc none", "disc | presence"),
  C(
    "ovary 2-celled or imperfectly 1-celled",
    n(
      "flower_structural_carpels_count",
      "2",
      note = "Ovary cells scored as carpels (Wong_1995_4 question 1)."
    ),
    "ovary | description | imperfectly 1-celled"
  ),
  C("style cylindrical", "style | shape"),
  C(
    "stigma surround-ed by a cup-shaped structure (indusium) with ciliate margin",
    "stigma | description | indusium"
  ),
  C(
    "ovules 1--many, placentation axile or basal",
    k("flower_gynoecium_placentation", "axile basal", "axile basal"),
    "ovules | count"
  ),
  C("Fruits capsular or drupaceous", k("fruit_type")),
  C(
    "Seeds 1--many, with endosperm",
    n("seeds_per_fruit", "1--many"),
    "seed | description | endosperm"
  )
)

scaevola <- taxon(
  "Scaevola",
  "genus",
  P(213),
  C(
    "Shrubs or small trees, or scrambling-climbing plants",
    k(
      "plant_growth_form",
      "shrubs trees climbing_plants",
      "shrub tree climber"
    ),
    k("plant_climbing_mechanism", "scrambling", "scrambling")
  ),
  C(
    "Leaves spirally arranged or opposite, or whorled, entire or crenate to dentate",
    k("leaf_arrangement"),
    k("leaf_phyllotaxis", "opposite whorled", "opposite whorled"),
    k("leaf_margin")
  ),
  C(
    "the margins and tip provided with glands",
    "leaf | glands | on the margin and tip"
  ),
  C(
    "leaf-stalks with broad insertion on the shoots",
    "petiole | description | insertion"
  ),
  C(
    "Flowers in axillary, bracteate cymes",
    k("inflorescence_type"),
    "bracts | presence"
  ),
  C(
    "calyx-tube fused to the ovary",
    "calyx | fusion | tube fused to the ovary"
  ),
  # Split before "to form", which the copy-down reads as an alternative (#378).
  C("corolla members all fused", petal_fusion("fused", "connate")),
  C(
    "to form a broad lip-like structure in the open flower",
    "corolla | shape | one lip"
  ),
  C(
    "the free lobes with membranous margins and fimbriate at their base",
    "corolla | description | lobe margins"
  ),
  C(
    "ovary inferior",
    k("flower_ovary_position", "inferior", "inferior")
  ),
  P(214),
  C(
    "or semi-inferior, 1--2-celled",
    k("flower_ovary_position", "semi-inferior", "half_inferior"),
    n(
      "flower_structural_carpels_count",
      "1--2",
      note = "Ovary cells scored as carpels (Wong_1995_4 question 1)."
    )
  ),
  C(
    "ovules 1 per ovary cell",
    n("flower_ovules_per_functional_carpel_count", "1")
  ),
  C(
    "Fruits drupaceous, with a hard stone",
    k("fruit_type"),
    "fruit | description | stone"
  ),
  C("Seeds 1 or 2", n("seeds_per_fruit", "1--2"))
)

chanii <- taxon(
  "Scaevola chanii",
  "species",
  region = region,
  P(214),
  C(
    "Shrub or treelet, to 2--3 m high",
    k("plant_growth_form"),
    v("plant_height", "to 3 m")
  ),
  leaves(
    "Leaves spirally arranged, obovate, 1--7 x 0.6--3 cm",
    "1--7 x 0.6--3 cm"
  ),
  C("margin minutely crenate-dentate", k("leaf_margin")),
  C("coriaceous", k("leaf_constitution")),
  # The page break splits this clause.
  C(
    "glabrous except for small tufts of silvery white hairs",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous"),
    axil_tufts
  ),
  P(216),
  C(
    "in the leaf axils, and tiny silvery round scales all over the young leaves",
    "young leaves | indumentum | scales"
  ),
  veins("lateral veins 4--8 pairs, inconspicuous"),
  petiole(
    "stalks very short, only 1--2 mm long at most, inconspicuous",
    "1--2 mm"
  ),
  inflorescence(
    "Inflores-cences 1.5--2.5 cm long, branched only 1--2-times",
    "1.5--2.5 cm"
  ),
  peduncle("peduncle 0.7--2 cm long", "0.7--2 cm"),
  bracts("first pair of bracts triangular-linear, small"),
  C(
    "glabrous except for tufts of pale hairs in the bract axils",
    "inflorescence | indumentum"
  ),
  C("Flowers sessile", "flower | description | sessile"),
  calyx(
    "calyx cup obovoid, glabrous, the lobes triangular, less than 1 mm long, pale pilose on the margins",
    "to 1 mm"
  ),
  corolla(
    "corolla sparsely pale hairy on the outside, the fused part 4--6 mm long, the free lobes 4--6 mm long, pale pilose inside",
    "4--6 mm",
    "4--6 mm"
  ),
  stamens(
    "stamens with filaments c. 3 mm long, anthers 0.7--1 mm long",
    "c. 3 mm",
    "0.7--1 mm"
  ),
  style("style 6--8 mm long", "6--8 mm"),
  stigma(
    "indusium around the stigma glabrous on the surface, densely pale hairy on the margin"
  ),
  fruits("Fruits obovoid, 3.5--5 mm long, slightly ridged", "3.5--5 mm")
)

micrantha <- taxon(
  "Scaevola micrantha",
  "species",
  region = region,
  P(216),
  C(
    "Shrub or small tree to 10 m tall, 5 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 10 m"),
    v("stem_diameter", "to 5 cm")
  ),
  C("Bark dark grey to greenish grey", k("bark_colour")),
  C("smooth to slightly flaky", k("bark_texture")),
  leaves(
    "Leaves spirally arranged, obovate to oblanceolate, 8--15 x 2--5.5 cm",
    "8--15 x 2--5.5 cm"
  ),
  C("margin crenate to distinctly dentate", k("leaf_margin")),
  C("chartaceous to thinly coriaceous", k("leaf_constitution")),
  C(
    "subglabrous (with scattered hairs on the stalk, leaf base and midrib on the lower side) to scantily short-hairy to velvety on the lower side",
    k(
      "leaf_hairs_adult_leaves",
      "scattered_hairs short-hairy velvety",
      "hairy",
      em = "lower surface",
      note = "Every state has hairs; at the least scattered hairs on the leaf base and midrib."
    )
  ),
  C("the leaf axils with tufts of silvery white hairs", axil_tufts),
  veins("lateral veins 6--11 pairs, inconspicuous"),
  petiole("stalks 4--17 mm long, distinct", "4--17 mm"),
  inflorescence(
    "Inflorescences 5--9 cm long, branched 3--6-times",
    "5--9 cm"
  ),
  peduncle("peduncle 2--3.5 cm long", "2--3.5 cm"),
  bracts(
    "first pair of bracts ovate and leaf-like, much larger than subsequent bracts"
  ),
  C("glabrous to pale velvety all over", "inflorescence | indumentum"),
  C(
    "Flowers on stalks 0.5--1.5 mm long",
    v("pedicel_length", "0.5--1.5 mm")
  ),
  calyx(
    "calyx-cup obovoid, glabrous to densely pale pilose, the lobes triangular, c. 0.5 mm long, short-hairy on the margins to pale pilose all over",
    "c. 0.5 mm"
  ),
  corolla(
    "corolla scantily to densely pale pilose all over the outside, the fused part 5--7 mm long, the free lobes 4--5 mm long, pale pilose inside",
    "5--7 mm",
    "4--5 mm"
  ),
  stamens(
    "stamens with filaments c. 4 mm long, anthers c. 1.5 mm long",
    "c. 4 mm",
    "c. 1.5 mm"
  ),
  style("style 6--7 mm long", "6--7 mm"),
  stigma(
    "indusium around the stigma scantily hairy to pale pilose on the surface, densely pale-hairy on the margin"
  ),
  fruits("Fruits obovoid, 5--6 mm long, slightly ridged", "5--6 mm")
)

muluensis <- taxon(
  "Scaevola muluensis",
  "species",
  region = region,
  P(217),
  C(
    "Shrub or treelet to c. 1 m high",
    k("plant_growth_form"),
    v("plant_height", "to 1 m")
  ),
  leaves(
    "Leaves spirally arranged, obovate, 4--6.5 x 2--3 cm",
    "4--6.5 x 2--3 cm"
  ),
  C("margin only minutely and inconspicuously crenate", k("leaf_margin")),
  C("thinly coriaceous", k("leaf_constitution")),
  glabrous_leaf(
    "glabrous except for scattered short pale hairs on the stalk and tufts of short pale hairs in the leaf axils",
    "petiole | indumentum"
  ),
  veins(
    "lateral veins 5--6 pairs, slightly elevated on both surfaces when dry"
  ),
  petiole("stalks 5--13 mm long, distinct", "5--13 mm"),
  inflorescence(
    "Inflorescences 1--2 cm long, branched only 1--2-times",
    "1--2 cm"
  ),
  peduncle("peduncle to 1 cm long only", "to 1 cm"),
  bracts("first pair of bracts tiny triangular structures"),
  C(
    "glabrous except for scanty pale hairs in the bract axils",
    "inflorescence | indumentum"
  ),
  C("Flowers sessile", "flower | description | sessile"),
  calyx(
    "calyx-cup obovoid, glabrous, the lobes triangular, c. 0.5 mm long, glabrous to sparsely short-hairy on the margins",
    "c. 0.5 mm"
  ),
  corolla(
    "corolla sparsely pale-hairy on the outside, the fused part 6--6.5 mm long, the free lobes 4.5--5 mm long, pale pilose inside",
    "6--6.5 mm",
    "4.5--5 mm"
  ),
  stamens(
    "stamens with filaments c. 4 mm long, anthers c. 1 mm long",
    "c. 4 mm",
    "c. 1 mm"
  ),
  style("style 6--6.5 mm long", "6--6.5 mm"),
  stigma(
    "indusium around the stigma with pale long hairs all over, densely pale hairy on the margin"
  ),
  fruits("Fruits obovoid, 4--5 mm long, slightly ridged", "4--5 mm"),
  C("ripening black", k("fruit_colour", "black", "black"))
)

sericea <- taxon(
  "Scaevola sericea",
  "species",
  region = region,
  P(217),
  C(
    "Shrub or small tree to 10 m tall and 10 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 10 m"),
    v("stem_diameter", "to 10 cm")
  ),
  C(
    "Bark yellowish green to grey, smooth",
    k("bark_colour"),
    k("bark_texture")
  ),
  leaves(
    "Leaves spirally arranged, obovate, 12--26 x 5--10 cm",
    "12--26 x 5--10 cm"
  ),
  C(
    "base decurrent to the node",
    "leaf base | shape | decurrent has no level"
  ),
  C(
    "margin crenate to subentire",
    k("leaf_margin", "crenate subentire", "toothed_crenate entire")
  ),
  C("apex obtuse, rounded", k("leaf_apex_shape")),
  C("thickly succulent to thinly coriaceous", k("leaf_constitution")),
  C(
    "glabrous to scantily hairy to tomentose on both sides",
    k(
      "leaf_hairs_adult_leaves",
      "glabrous hairy tomentose",
      "glabrous hairy"
    )
  ),
  C("the leaf axils with dense tufts of pale long-hairs", axil_tufts),
  veins("lateral veins 8--12 pairs, slightly elevated on upper side"),
  C(
    "stalks nil or very short, hardly 1--2 mm long",
    k(
      "leaf_petiole_presence",
      "nil very_short",
      "petiole_absent petiole_present"
    ),
    v("petiole_length", "1--2 mm")
  ),
  inflorescence(
    "Inflorescences (4--)6--10 cm long, branched (2--)3--5(--6)-times",
    "(4--)6--10 cm"
  ),
  peduncle("peduncle c. 1 cm long", "c. 1 cm"),
  bracts("first pair of bracts linear-triangular"),
  C("glabrous to densely short-hairy all over", "inflorescence | indumentum"),
  C(
    "Flowers sessile on the slender cyme branches",
    "flower | description | sessile"
  ),
  calyx(
    "calyx cup obovoid-ellipsoid, glabrous to scantily to densely pale hairy, the lobes linear to lanceolate, 2--3 mm, elongating to 5--7 mm long, scantily to densely short-hairy all over",
    "2--3 mm"
  ),
  corolla(
    "corolla scantily to densely pale-hairy all over the outside, the fused part 15--20 mm long, the free lobes 5--8(--10) mm long, pale pilose inside",
    "15--20 mm",
    "5--8(--10) mm"
  ),
  stamens(
    "stamens with filaments 10--15 mm long, anthers 2--3 mm long",
    "10--15 mm",
    "2--3 mm"
  ),
  style("style 15--20 mm long", "15--20 mm"),
  stigma(
    "indusium around the stigma scantily to densely hairy all over, densely pale-hairy on the margin"
  ),
  C(
    "Fruits broadly obovoid to subglobose, 8--12 x 10--15 mm",
    k("fruit_shape"),
    lw("fruit", "8--12 x 10--15 mm")
  ),
  C(
    "conspicuously ribbed, fleshy, stone to 8 mm across",
    k("fruit_surface_texture", "ribbed", "ribbed"),
    k("fruit_fleshiness", "fleshy", "fleshy"),
    "stone | size"
  ),
  S("Ecology"),
  P(218),
  C(
    "Flowers and fruits all year round",
    k(
      "flowering_time",
      "all year round",
      "yyyyyyyyyyyy",
      note = "'All year round' scored as every month."
    ),
    k(
      "fruiting_time",
      "all year round",
      "yyyyyyyyyyyy",
      note = "'All year round' scored as every month."
    )
  ),
  C(
    "The stones, with a corky outer layer, are buoyant and adapted to dispersal by sea currents",
    k("dispersal_syndrome", "dispersal by sea currents", "hydrochory"),
    k("dispersers", "sea currents", "water_currents"),
    "stone | description | buoyant, corky outer layer"
  ),
  C(
    "The seeds remain viable after long periods in sea water, but will germinate only with fresh water as after being washed ashore on a rainy day (Lesko & Walker, Ecology 50 (1969) 730)",
    k(
      "germination_cues",
      "fresh water as on a rainy day",
      "rain",
      note = "Cited result (Lesko and Walker 1969); place not stated, so no population region. Wong_1995_4 question 3."
    ),
    "seed | description | viable in sea water",
    src = "Lesko_1969"
  )
) |>
  mutate(
    population_region = if_else(
      source_id %in% "Lesko_1969",
      NA_character_,
      population_region
    )
  )

verticillata <- taxon(
  "Scaevola verticillata",
  "species",
  region = region,
  P(218),
  C("Shrub or treelet", k("plant_growth_form")),
  C(
    "Leaves in whorls of four, obovate, 2--5.5 x 0.5--2 cm",
    k("leaf_phyllotaxis"),
    k("leaf_shape", "obovate", "obovate"),
    lw("leaf", "2--5.5 x 0.5--2 cm")
  ),
  C(
    "margin minutely crenate and recurved strongly",
    k("leaf_margin"),
    k("leaf_margin_posture", "recurved", "revolute")
  ),
  C("thickly succulent to coriaceous", k("leaf_constitution")),
  C(
    "densely tomentose but later glabrescent on upper side, densely woolly tomentose on lower side and stalk, leaf axils with tufts of pale long-hair",
    k(
      "leaf_hairs_adult_leaves",
      "tomentose",
      "hairy",
      em = "lower surface",
      note = "Lower side; the glabrescent upper side is not scored."
    ),
    axil_tufts,
    "petiole | indumentum"
  ),
  veins(
    "lateral veins 8--12 pairs, inconspicuous to slightly elevated on upper side"
  ),
  petiole("stalks very short, 3--6 mm long", "3--6 mm"),
  inflorescence(
    "Inflorescences 1.5--2 cm long, branched only 2--4-times",
    "1.5--2 cm"
  ),
  peduncle(
    "peduncle to 0.7--1.2 cm long only, the branches very short",
    "0.7--1.2 cm"
  ),
  bracts(
    "first pair of bracts slightly larger and broader than subsequent bracts"
  ),
  C("densely hairy all over", "inflorescence | indumentum"),
  C("Flowers sessile", "flower | description | sessile"),
  C(
    "calyx-cup obovoid, scantily to densely short-hairy all over, the lobes of different sizes and shapes (one ovate and c. 2.5 mm long, one triangular and c. 1 mm long, three rounded and c. 0.5 mm long), scantily short-hairy on the surface, densely long-hairy on the margin",
    v("flower_sepal_length", "c. 2.5 mm", em = "calyx lobe (the ovate one)"),
    v(
      "flower_sepal_length",
      "c. 1 mm",
      em = "calyx lobe (the triangular one)"
    ),
    v(
      "flower_sepal_length",
      "c. 0.5 mm",
      em = "calyx lobe (the three rounded ones)"
    ),
    "calyx | shape | cup and lobes",
    "calyx | indumentum"
  ),
  corolla(
    "corolla densely woolly tomentose on the outside, the fused part 5--6 mm long, the free lobes 5--6 mm long, pale pilose inside",
    "5--6 mm",
    "5--6 mm"
  ),
  stamens(
    "stamens with filaments 4.5--5 mm long, anthers c. 1 mm long",
    "4.5--5 mm",
    "c. 1 mm"
  ),
  style("style 6.5--7 mm long", "6.5--7 mm"),
  stigma(
    "indusium around the stigma with pale long hairs around the base, densely pale-hairy on the margin"
  ),
  fruits(
    "Fruits obovoid-ellipsoid, 3--3.5 mm long, slightly ridged",
    "3--3.5 mm"
  ),
  C(
    "glabrescent except for the hairy persistent calyx-lobes",
    "fruit | indumentum | glabrescent"
  )
)

own <- bind_rows(
  family,
  scaevola,
  chanii,
  micrantha,
  muluensis,
  sericea,
  verticillata
)
flags <- distinct(own, block, rank) |>
  mutate(status = "accepted", flag = NA_character_)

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
# The five species are shrubs or small trees: only other species of the genus
# climb. "Ovary inferior or semi-inferior" is an alternative split over two
# pages, so neither state is copied.
copied <- filter(
  copied,
  trait %notin% c("plant_climbing_mechanism", "flower_ovary_position")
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
