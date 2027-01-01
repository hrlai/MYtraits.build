# Pereira_1995: Staphyleaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 453-462.
#
# Input:   the clauses typed below from the text layer of Staphyleaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Pereira_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Pereira_1995"
page_offset <- 446L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
leaflet <- "leaflet"
upper <- "leaflet upper surface"
lower <- "leaflet lower surface"
months <- function(trait, x, q = NULL) {
  \(raw) flora_row(trait, x, flora_calendar(x), raw = raw) |> set_q(q)
}
# A value whose range dash is missing in the electronic version.
restored <- function(f, note = "Range dash restored (raw/source_fixes.csv).") {
  \(raw) add_note(f(raw), note)
}
tree <- function(raw, height, dbh, ...) {
  C(
    raw,
    k("plant_growth_form"),
    v("plant_height", height),
    v("stem_diameter", dbh),
    ...
  )
}
inner_bark <- function(raw) C(raw, "inner bark | colour")
sapwood <- function(raw) C(raw, "sapwood | colour")
stipules <- function(raw, x, persistent, ...) {
  C(raw, lw("leaf_stipule", x), "stipules | persistence", ...)
}
stipule_hairs <- function(raw) C(raw, "stipules | indumentum")
# The length of the leaf is that of the whole compound leaf.
leaves <- function(raw, count, length, f = identity) {
  C(
    raw,
    k("leaf_compoundness", "foliolate", "compound"),
    n("leaflet_count", count),
    f(v("leaf_length", length, em = "compound leaf"))
  )
}
petiole <- function(raw, length, width = NULL, f = identity) {
  C(
    raw,
    f(v("petiole_length", length)),
    if (!is.null(width)) f(v("petiole_width", width)),
    "petiole | indumentum"
  )
}
rachis <- function(raw) C(raw, "rachis | size", "rachis | indumentum")
petiolule <- function(raw, ...) {
  C(raw, "petiolule | size", "petiolule | indumentum", ...)
}
dried <- function(raw) C(raw, "leaflet | colour | when dry")
acumen <- "leaflet | size | acumen"
apex <- function(raw, ...) C(raw, k("leaf_apex_shape", em = leaflet), ...)
veins <- function(raw) C(raw, "lateral veins | description")
intercostal <- function(raw) C(raw, "intercostal veins | description")
serrate <- k("leaf_margin", "serrate", "toothed_serrate", em = leaflet)
panicles <- function(raw, position, x, ...) {
  C(
    raw,
    k(
      "inflorescence_type",
      paste(position, "panicles"),
      paste(position, "panicle")
    ),
    v("inflorescence_length", x),
    "inflorescence | indumentum | rachis",
    ...
  )
}
sepals <- function(raw, x, ...) {
  C(raw, lw("flower_sepal", x), "sepals | shape", ...)
}
petals <- function(raw, shape, clean, x, ...) {
  C(raw, petal_shape(shape, clean), lw("flower_petal", x), ...)
}
stamens <- function(raw, x, ...) C(raw, v("flower_stamen_length", x), ...)
filaments <- function(raw, x, ...) C(raw, v("flower_filament_length", x), ...)
anthers <- function(raw, x) {
  C(raw, v("flower_anther_length", x), "anthers | shape | apiculate or not")
}
pistils <- function(raw, pistil, style) {
  C(raw, v("flower_pistil_length", pistil), v("flower_style_length", style))
}
ovary <- function(raw, across, cells, ovules) {
  C(
    raw,
    v("flower_ovary_width", across),
    n(
      "flower_structural_carpels_count",
      cells,
      note = "Ovary cells scored as carpels."
    ),
    n("flower_ovules_per_functional_carpel_count", ovules)
  )
}
lines <- "fruit | shape | horns or radial lines at the apex"
wall <- function(raw, x, ...) {
  C(raw, v("fruit_wall_thickness", x), "fruit wall | texture", ...)
}
seeds <- function(raw, x, count) {
  C(
    raw,
    k("seed_colour", "brown", "red_brown"),
    lw("seed", x),
    n("seeds_per_fruit", count)
  )
}

family <- taxon(
  "Staphyleaceae",
  "family",
  P(453),
  C(
    "Trees or shrubs, non-laticiferous",
    k("plant_growth_form"),
    "plant | description | no latex"
  ),
  C(
    "Leaves simple to compound (imparipinnate to paripinnate), oppposite or alternate",
    k("leaf_compoundness", "simple compound", "simple compound"),
    k("leaf_phyllotaxis", "opposite alternate", "opposite alternate"),
    "leaf | division | pinnate, compound leaves only"
  ),
  C(
    "leaflet margin toothed",
    k("leaf_margin", "toothed", "toothed", em = leaflet)
  ),
  C(
    "stipules usually falling off early",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    "stipules | persistence"
  ),
  C(
    "Inflorescences terminal, subterminal or axillary panicles or racemes",
    k(
      "inflorescence_type",
      "terminal axillary panicles racemes",
      "terminal axillary panicle raceme"
    ),
    "inflorescence | arrangement | subterminal"
  ),
  C(
    "Flowers bisexual, sometimes unisexual, actinomorphic (with regular symmetry)",
    k("flower_structural_sex_type", "bisexual", "bisexual", q = "usually"),
    k(
      "flower_structural_sex_type",
      "unisexual",
      "unisexual",
      q = "sometimes"
    ),
    k("flower_perianth_symmetry", "actinomorphic", "actinomorphic_general")
  ),
  C(
    "sepals 5, imbricate",
    n("flower_perianth_merism", "5"),
    "sepals | arrangement | aestivation"
  ),
  C(
    "petals 5, imbricate",
    "petals | count",
    "petals | arrangement | aestivation"
  ),
  C(
    "stamens 5, alternating with the petals outside the disc",
    n("flower_fertile_stamens_count", "5"),
    "stamens | arrangement"
  ),
  C(
    "anthers 2-celled, longitudinally dehiscent, dorsifixed",
    k("flower_anther_dehiscence", "longitudinally", "longitudinal_slit"),
    k("flower_anther_attachment", "dorsifixed", "dorsifixed"),
    "anthers | count | cells"
  ),
  C("disc present or absent", "disc | presence"),
  C(
    "ovary superior, 2--4-celled",
    k("flower_ovary_position", "superior", "superior"),
    n(
      "flower_structural_carpels_count",
      "2--4",
      note = "Ovary cells scored as carpels."
    )
  ),
  C(
    "styles 2--4, free or fused together, stigmas capitate or coherent, forming a peltate structure",
    "styles | count",
    "styles | fusion",
    "stigma | shape"
  ),
  C(
    "ovules one or more per cell, placentation axile or basal",
    n("flower_ovules_per_functional_carpel_count", "1 or more"),
    k("flower_gynoecium_placentation", "axile basal", "axile basal")
  ),
  C(
    "Fruit an indehiscent berry, follicle or inflated capsule",
    k("fruit_type"),
    "fruit | description | indehiscent, berry only"
  ),
  C(
    "Seeds one to several, arillate or exarillate",
    "seed | count",
    "seed | description | with or without aril"
  ),
  C(
    "embryo straight; cotyledons flat; endosperm fleshy or horny",
    "seed | description",
    "cotyledons | shape"
  )
)

turpinia <- taxon(
  "Turpinia",
  "genus",
  P(454),
  C("Trees or shrubs", k("plant_growth_form")),
  C(
    "Twigs smooth, terete, pithy, glabrous or hairy",
    k("stem_shape", "terete", "terete", em = "twigs"),
    k("stem_hairs", "glabrous hairy", "glabrous hairy", em = "twigs"),
    "twigs | description | smooth, pithy"
  ),
  C(
    "Stipules interpetiolar, entire or bifid at apex",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    "stipules | description"
  ),
  C(
    "falling off early (except in T. stipulacea), leaving prominent scars",
    "stipules | persistence"
  ),
  C(
    "Leaves opposite-decussate",
    k("leaf_phyllotaxis", "opposite", "opposite"),
    k("leaf_arrangement", "decussate", "decussate")
  ),
  C(
    "unifoliolate, trifoliolate to pinnate (imparipinnate or paripinnate)",
    k("leaf_compoundness", "unifoliolate trifoliolate pinnate", "compound"),
    k(
      "leaf_lamina_division",
      "trifoliolate pinnate",
      "trifoliate pinnately_compound"
    )
  ),
  C("petioles wrinkled at base", "petiole | surface"),
  C(
    "glands present at base of leaflets and at the insertion of petiolules to the rachis",
    "leaflet | glands"
  ),
  C(
    "leaflets chartaceous to coriaceous",
    k("leaf_constitution", em = leaflet)
  ),
  C(
    "margin serrate to crenate",
    k(
      "leaf_margin",
      "serrate crenate",
      "toothed_serrate toothed_crenate",
      em = leaflet
    )
  ),
  C("midrib prominent", "midrib | surface | relief"),
  C(
    "Inflorescences axillary, terminal to subterminal panicles or racemes",
    k(
      "inflorescence_type",
      "axillary terminal panicles racemes",
      "axillary terminal panicle raceme"
    ),
    "inflorescence | arrangement | subterminal"
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C(
    "outer sepals broader than the inner ones, ovate, margin ciliate",
    "sepals | shape",
    "sepals | indumentum"
  ),
  C(
    "petals of equal size, longer than sepals, margin ciliate",
    "petals | size",
    "petals | indumentum"
  ),
  C(
    "stamens of equal size, broad at the base, glabrous",
    "stamens | description"
  ),
  C("anthers oval, apex sometimes apiculate", "anthers | shape"),
  C("disc lobed, fleshy", "disc | description"),
  C(
    "ovary superior, (2--)3(--4)-celled",
    k("flower_ovary_position", "superior", "superior"),
    n(
      "flower_structural_carpels_count",
      "(2--)3(--4)",
      note = "Ovary cells scored as carpels."
    )
  ),
  C(
    "styles closely adnate together forming a peltate stigma",
    "styles | fusion",
    "stigma | shape"
  ),
  C(
    "ovules one to numerous in each cell, in axile plancentation in 2 rows",
    n("flower_ovules_per_functional_carpel_count", "1 or more"),
    k("flower_gynoecium_placentation", "axile", "axile"),
    "ovule | arrangement | in two rows"
  ),
  C(
    "Fruit a globose to subglobose or trilobed, indehiscent, fleshy berry",
    k("fruit_type"),
    k("fruit_shape", "globose subglobose", "globoid"),
    k("fruit_dehiscence", "indehiscent", "indehiscent"),
    k("fruit_fleshiness", "fleshy", "fleshy"),
    "fruit | shape | trilobed has no level"
  ),
  C(
    "typically crowned by three radial lines or horn-like structures (remains of the styles) on top",
    lines
  ),
  C("fruit wall thin to thick, fleshy", "fruit wall | texture"),
  C(
    "Seeds mostly angular, one to a few in each cell, pale to dark brown",
    k("seed_colour", "brown", "red_brown"),
    "seed | shape | angular has no level",
    "seed | count | per cell"
  ),
  C("cotyledon flat, roundish", "cotyledons | shape"),
  S("Ecology"),
  C(
    "Evergreen understorey trees or shrubs",
    k("leaf_phenology", "evergreen", "evergreen"),
    "habitat | description | understorey"
  )
)

borneensis <- taxon(
  "Turpinia borneensis",
  "species",
  region = region,
  P(456),
  tree("Tree to 20 m tall and 20 cm diameter", "to 20 m", "to 20 cm"),
  C("Bark shallowly fissured, pale brown", k("bark_texture"), k("bark_colour")),
  inner_bark("inner bark greyish"),
  sapwood("Sapwood brownish"),
  stipules(
    "Stipules 3--8 x 2--4 mm, not very conspicuous, falling off early from leafy twigs",
    "3--8 x 2--4 mm"
  ),
  stipule_hairs("glabrous, margin sparsely hairy to entire"),
  leaves(
    "Leaves 3--5(--7)-foliolate, (13--) 16--35(--40) cm long",
    "3--5(--7)",
    "(13--)16--35(--40) cm"
  ),
  petiole(
    "petioles 3--11 cm long, 1--2 mm thick, glabrous",
    "3--11 cm",
    "1--2 mm"
  ),
  rachis("leaf-rachis 4.5--13 cm long, glabrous"),
  petiolule("petiolules of lateral leaflets 2--15 mm long, glabrous"),
  dried("leaflets drying pale green above"),
  C(
    "chartaceous, glabrous, not shiny",
    k("leaf_constitution", em = leaflet),
    k("leaf_hairs_adult_leaves", em = leaflet),
    "leaflet | surface | not shiny"
  ),
  P(457),
  C(
    "ovate-elliptic to lanceolate, 5--18 x 2--7 cm",
    k("leaf_shape", em = leaflet),
    lw("leaflet", "5--18 x 2--7 cm")
  ),
  C(
    "base cuneate, sometimes rounded or oblique",
    k("leaf_base_shape", "cuneate", "cuneate", em = leaflet, q = "usually"),
    k(
      "leaf_base_shape",
      "rounded oblique",
      "rounded oblique",
      em = leaflet,
      q = "sometimes"
    )
  ),
  C(
    "margin finely serrate, not recurved",
    serrate,
    "leaflet | shape | margin not recurved"
  ),
  apex(
    "apex narrowly acuminate to caudate, acumen (0.5--)1--2 cm long",
    "leaflet | shape | apex caudate has no level",
    acumen
  ),
  veins(
    "lateral veins 7--11 pairs, distinctly looping at the margin, prominent on lower surface"
  ),
  intercostal(
    "intercostal veins reticulate or distinctly tessellate and prominent, with no or very few straight cross-veins between the lateral veins on both surfaces"
  ),
  panicles(
    "Inflorescences axillary panicles, to 30 cm long, rachis subglabrous",
    "axillary",
    "to 30 cm"
  ),
  C("Flowers cream to pale yellow", k("flower_colour")),
  sepals("sepals ovate, thin, 1.2--2 x 1--1.8 mm", "1.2--2 x 1--1.8 mm"),
  petals(
    "petals obovate, 1.2--2 x 0.8--1.5 mm",
    "obovate",
    "obovate",
    "1.2--2 x 0.8--1.5 mm"
  ),
  stamens(
    "stamens 0.8--1.8 mm long, glabrous",
    "0.8--1.8 mm",
    "stamens | indumentum"
  ),
  filaments(
    "filaments 0.5--1.5 mm long, glabrous",
    "0.5--1.5 mm",
    "filaments | indumentum"
  ),
  anthers("anthers 0.4--0.5 mm long, apiculate or not", "0.4--0.5 mm"),
  pistils(
    "pistils 1--2 mm long, styles 0.6--1.8 mm long",
    "1--2 mm",
    "0.6--1.8 mm"
  ),
  ovary(
    "ovary 0.6--1 mm across, 3(--4)-celled, each cell with 3--4 ovules",
    "0.6--1 mm",
    "3(--4)",
    "3--4"
  ),
  C(
    "Fruits globose, 8--18 mm diameter, without short apical horns but with three radial lines at the apex, wrinkled",
    k("fruit_shape", "globose", "globoid"),
    v("fruit_width", "8--18 mm"),
    k("fruit_surface_texture", "wrinkled", "wrinkled"),
    lines
  ),
  wall("wall thin, not brittle, 0.5--1 mm thick", "0.5--1 mm"),
  seeds(
    "Seeds pale to dark brown, 4--10 x 6--10 mm, 1--4 in each fruit",
    "4--10 x 6--10 mm",
    "1--4"
  ),
  S("Ecology"),
  C(
    "Flowering has been recorded from November to March",
    months("flowering_time", "November to March")
  ),
  C(
    "fruiting has been noted from May to October",
    months("fruiting_time", "May to October")
  )
)

calciphila <- taxon(
  "Turpinia calciphila",
  "species",
  region = region,
  P(457),
  tree("Tree to 25 m tall and 50 cm diameter", "to 25 m", "to 50 cm"),
  C(
    "Bark creamy yellow, slightly flaky",
    k("bark_colour", "yellow", "yellow"),
    k("bark_texture", "flaky", "flaky")
  ),
  stipules(
    "Stipules 2.5--3.5 x 2--2.5 mm, not very conspicuous, falling off early from leafy twigs",
    "2.5--3.5 x 2--2.5 mm"
  ),
  stipule_hairs("glabrous, margin hairy"),
  leaves(
    "Leaves 1--3-foliolate, 9--16(--25) cm long",
    "1--3",
    "9--16(--25) cm"
  ),
  petiole(
    "petioles 1.5--4(--7.5) cm long, 1--2 mm thick, glabrous",
    "1.5--4(--7.5) cm",
    "1--2 mm"
  ),
  rachis("leaf-rachis 1.5--4 cm long, glabrous"),
  petiolule("petiolules of the lateral leaflets 5--14 mm long, glabrous"),
  dried("leaflets drying pale green to brown above"),
  C(
    "coriaceous, glabrous, slightly shiny on lower or both surfaces",
    k("leaf_constitution", em = leaflet),
    k("leaf_hairs_adult_leaves", em = leaflet),
    k("leaf_surface_reflectivity", "shiny", "shiny", em = leaflet)
  ),
  C(
    "ovate to ovate-elliptic, 6.5--15 x 3.5--6.5 cm",
    k("leaf_shape", em = leaflet),
    lw("leaflet", "6.5--15 x 3.5--6.5 cm")
  ),
  C(
    "base rounded to slightly cuneate, sometimes oblique",
    k(
      "leaf_base_shape",
      "rounded cuneate",
      "rounded cuneate",
      em = leaflet,
      q = "usually"
    ),
    k(
      "leaf_base_shape",
      "oblique",
      "oblique",
      em = leaflet,
      q = "sometimes"
    )
  ),
  C(
    "margin shallowly serrate, sometimes slightly undulate, not recurved",
    serrate,
    k(
      "leaf_margin_posture",
      "undulate",
      "undulate",
      em = leaflet,
      q = "sometimes"
    ),
    "leaflet | shape | margin not recurved"
  ),
  apex("apex shortly acuminate, acumen 0.4--1 cm long", acumen),
  C(
    "midrib and lateral veins raised and distinct on lower surface",
    "midrib | surface | relief",
    "lateral veins | surface | relief"
  ),
  veins(
    "lateral veins 6--8 pairs, ascending, parallel, open or looping towards the margin"
  ),
  intercostal(
    "intercostal veins reticulate or distinctly tessellate beneath, with no or very few straight cross-veins between the lateral veins"
  ),
  panicles(
    "Inflorescences axillary panicles to 25 cm long, rachis densely hairy at the distal end",
    "axillary",
    "to 25 cm"
  ),
  C("Flowers not known in mature state", "flower | description | not known"),
  C(
    "Fruits globose to subglobose, 5--10 mm diameter, without short apical horns but with three radial lines at the apex, smooth",
    k("fruit_shape", "globose subglobose", "globoid"),
    v("fruit_width", "5--10 mm"),
    k("fruit_surface_texture", "smooth", "smooth"),
    lines
  ),
  wall("wall 0.1--0.3 mm thick, brittle", "0.1--0.3 mm"),
  seeds(
    "Seeds dark brown to reddish brown, 4--8 x 5--8 mm, 1--6 in each fruit",
    "4--8 x 5--8 mm",
    "1--6"
  )
)

grandis <- taxon(
  "Turpinia grandis",
  "species",
  region = region,
  P(457),
  tree("Tree to 20 m tall and 30 cm diameter", "to 20 m", "to 30 cm"),
  C("Bark smooth, greyish", k("bark_texture"), k("bark_colour")),
  inner_bark("inner bark yellowish"),
  sapwood("Sapwood pale white"),
  stipules(
    "Stipules 4 x 3--5 mm, not very conspicuous, falling off early from leafy twigs",
    "4 x 3--5 mm"
  ),
  P(459),
  stipule_hairs("densely hairy, margin hairy"),
  leaves(
    "Leaves 1-3-foliolate, 20--39 cm long",
    "1--3",
    "20--39 cm",
    restored
  ),
  petiole(
    "petioles 2.5--9 cm long, 2--4 mm thick, minutely hairy",
    "2.5--9 cm",
    "2--4 mm",
    restored
  ),
  rachis("leaf-rachis 3--8 cm long, short-hairy"),
  petiolule("petiolules of lateral leaflets 5--15 mm long, minutely hairy"),
  dried("leaflets drying dark brown above"),
  C(
    "ovate to ovate-oblong, 14--25 x 7--13 cm",
    k("leaf_shape", em = leaflet),
    lw("leaflet", "14--25 x 7--13 cm")
  ),
  C(
    "thickly chartaceous, sparsely to densely short-hairy beneath",
    k("leaf_constitution", em = leaflet),
    k("leaf_hairs_adult_leaves", "hairy", "hairy", em = lower)
  ),
  C(
    "base narrowly rounded to cuneate, sometimes asymmetric",
    k(
      "leaf_base_shape",
      "rounded cuneate",
      "rounded cuneate",
      em = leaflet,
      q = "usually"
    ),
    k(
      "leaf_base_shape",
      "asymmetric",
      "oblique",
      em = leaflet,
      q = "sometimes"
    )
  ),
  C(
    "margin sharply serrate, not recurved",
    serrate,
    "leaflet | shape | margin not recurved"
  ),
  apex("apex shortly acuminate, acumen 0.5--1 cm", acumen),
  C(
    "midrib sparsely to densely short-hairy",
    "leaflet midrib | indumentum"
  ),
  veins(
    "lateral veins 7--12 pairs, ascending, parallel, open or sometimes looping towards the margin, distinct beneath"
  ),
  C(
    "sparsely to densely short-hairy",
    "leaflet veins | indumentum"
  ),
  intercostal(
    "intercostal veins pseudo-scalariform (with many almost straight cross-veins between the lateral veins)"
  ),
  panicles(
    "Inflorescences axillary or terminal panicles to 35 cm long, rachis densely to sparsely hairy",
    "axillary terminal",
    "to 35 cm"
  ),
  C("Flowers pale yellowish", k("flower_colour")),
  sepals("sepals ovate, thin, 1.8--2.5 x 1--2 mm", "1.8--2.5 x 1--2 mm"),
  petals(
    "petals linear obovate, 2--3 x 1--1.5 mm",
    "linear obovate",
    "linear obovate",
    "2--3 x 1--1.5 mm"
  ),
  stamens(
    "stamens 2.5--3 mm long, glabrous",
    "2.5--3 mm",
    "stamens | indumentum"
  ),
  filaments("filaments 2--3 mm long", "2--3 mm"),
  anthers("anthers 0.5--0.6 mm long, not apiculate", "0.5--0.6 mm"),
  pistils(
    "pistils 2--3 mm long, styles 1.5--2 mm long",
    "2--3 mm",
    "1.5--2 mm"
  ),
  ovary(
    "ovary 1--1.1 mm across, 3- celled, each cell with (5--)6--8(--9) ovules",
    "1--1.1 mm",
    "3",
    "(5--)6--8(--9)"
  ),
  C(
    "Fruits globose, 10--20 mm diameter, without short apical horns but with three radial lines at the apex, wrinkled",
    k("fruit_shape", "globose", "globoid"),
    v("fruit_width", "10--20 mm"),
    k("fruit_surface_texture", "wrinkled", "wrinkled"),
    lines
  ),
  wall("wall not brittle, 1.5--2 mm thick", "1.5--2 mm"),
  seeds(
    "Seeds pale brown, 5--8 x 5--8 mm, 5--14 in each fruit",
    "5--8 x 5--8 mm",
    "5--14"
  ),
  S("Ecology"),
  C("Flowers recorded around May", months("flowering_time", "May")),
  C(
    "fruits from October to November",
    months("fruiting_time", "October to November")
  )
)

nitida <- taxon(
  "Turpinia nitida",
  "species",
  region = region,
  P(459),
  tree("Tree to 15 m tall and 40 cm diameter", "to 15 m", "to 40 cm"),
  C(
    "Bark fissured or lenticellate, greyish brown to black",
    k("bark_texture", "fissured", "furrowed"),
    k("bark_colour"),
    "bark | texture | or lenticellate"
  ),
  inner_bark("inner bark reddish brown"),
  sapwood("Sapwood pale yellow"),
  stipules(
    "Stipules 3.5--10 x 2--5 mm, not very conspicuous, falling off early from leafy twigs",
    "3.5--10 x 2--5 mm"
  ),
  stipule_hairs("glabrous, margin entire to sparsely hairy"),
  leaves(
    "Leaves 1--3--5--7-foliolate, (15--)18--35(--39) cm long",
    "1--7",
    "(15--)18--35(--39) cm"
  ),
  petiole(
    "petioles 3--13 cm long, 2--4(--6) mm thick, glabrous",
    "3--13 cm",
    "2--4(--6) mm"
  ),
  rachis("leaf-rachis 2--18 cm long, glabrous"),
  petiolule("petiolules of lateral leaflets 1--25 mm long, glabrous"),
  dried("leaflets, drying pale green, sometimes pale brown"),
  C(
    "oblong, elliptic-oblong to lanceolate or ovate, 6--21 x 3--11 cm",
    k("leaf_shape", em = leaflet),
    lw("leaflet", "6--21 x 3--11 cm")
  ),
  C(
    "thickly coriaceous, glabrous, typically shiny on upper surface",
    k("leaf_constitution", em = leaflet),
    k("leaf_hairs_adult_leaves", em = leaflet),
    k(
      "leaf_surface_reflectivity",
      "shiny",
      "shiny",
      em = upper,
      q = "typically"
    )
  ),
  C(
    "base rounded to acute, sometimes asymmetric",
    k(
      "leaf_base_shape",
      "rounded acute",
      "rounded acute",
      em = leaflet,
      q = "usually"
    ),
    k(
      "leaf_base_shape",
      "asymmetric",
      "oblique",
      em = leaflet,
      q = "sometimes"
    )
  ),
  C(
    "margin sharply to shallowly serrate, strongly recurved",
    serrate,
    k("leaf_margin_posture", "recurved", "revolute", em = leaflet)
  ),
  apex(
    "apex acuminate to cuspidate, acumen 0.5--1.5(--2) cm long",
    "leaflet | shape | apex cuspidate has no level",
    acumen
  ),
  veins(
    "lateral veins 6--11 pairs, ascending arcuately half way, parallel, open or sometimes looping towards the margin, obscure on upper surface"
  ),
  intercostal(
    "intercostal veins reticulate or distinctly tessellate, with no or very few straight cross-veins between the lateral veins on lower surface"
  ),
  panicles(
    "Inflorescences axillary or terminal panicles, to 45 cm long, rachis glabrous or sparsely hairy",
    "axillary terminal",
    "to 45 cm"
  ),
  C(
    "Flowers yellowish to pink-tinged",
    k("flower_colour", "yellowish", "yellow_orange"),
    "flower | colour | pink tinge"
  ),
  sepals(
    "sepals oblong to ovate, 1.5--3.5 x 1.5--2.5 mm, thin",
    "1.5--3.5 x 1.5--2.5 mm"
  ),
  petals(
    "petals spathulate, 2--4 x 1.5--2 mm",
    "spathulate",
    "spathulate",
    "2--4 x 1.5--2 mm"
  ),
  stamens("stamens 1.8--4 mm long", "1.8--4 mm"),
  C(
    "filaments 1.5--8 mm long",
    "filaments | size | longer than the stamens (Pereira_1995 question 2)"
  ),
  anthers(
    "anthers 0.8--1 mm long, slightly to distinctly apiculate",
    "0.8--1 mm"
  ),
  pistils(
    "pistils 2.5--3.5 mm long, styles 2--3 mm long",
    "2.5--3.5 mm",
    "2--3 mm"
  ),
  ovary(
    "ovary 1--2 mm across, (2--)3(--4)-celled, each cell with (3--)4--7(--8) ovules",
    "1--2 mm",
    "(2--)3(--4)",
    "(3--)4--7(--8)"
  ),
  C(
    "Fruits 3-lobed, typically with three short apical horns at the apex, smooth, woody, 8--20 mm diameter",
    k("fruit_surface_texture", "smooth", "smooth"),
    k("fruit_constitution", "woody", "woody"),
    v("fruit_width", "8--20 mm"),
    "fruit | shape | trilobed has no level",
    lines
  ),
  P(460),
  wall("wall not brittle, 1.5--5 mm thick", "1.5--5 mm"),
  C(
    "Seeds pale brown, 5--8 mm across, 1--7 in each fruit",
    k("seed_colour", "brown", "red_brown"),
    v("seed_width", "5--8 mm"),
    n("seeds_per_fruit", "1--7")
  ),
  S("Ecology"),
  C(
    "Flowers documented around November to May",
    months("flowering_time", "November to May")
  ),
  C(
    "fruits mostly during July to September",
    months("fruiting_time", "July to September", q = "mostly")
  )
)

sphaerocarpa <- taxon(
  "Turpinia sphaerocarpa",
  "species",
  region = region,
  P(460),
  tree(
    "Tree to 35 m tall and 90 cm in diameter; buttresses to 6 m high",
    "to 35 m",
    "to 90 cm",
    k("stem_base_form", "buttresses", "buttressed"),
    "buttresses | size"
  ),
  C(
    "Bark slightly fissured, flaky to smooth, greyish brown, yellowish brown to pale brown",
    k("bark_texture"),
    k("bark_colour")
  ),
  inner_bark("inner bark yellowish to brown"),
  sapwood("Sapwood yellow to white"),
  stipules(
    "Stipules 4--7 x 3--5 mm, not very conspicuous, falling off early from leafy twigs",
    "4--7 x 3--5 mm"
  ),
  stipule_hairs(
    "glabrous to minutely hairy, margin entire to sparsely hairy"
  ),
  leaves("Leaves 3--5--7--9-foliolate, 9--46 cm long", "3--9", "9--46 cm"),
  petiole(
    "petioles (2--)4--11 cm long, 1--5 mm thick, glabrous",
    "(2--)4--11 cm",
    "1--5 mm"
  ),
  rachis("leaf-rachis 2--18 cm long, glabrous"),
  petiolule("petiolules of the lateral leaflets 1--15 mm long, glabrous"),
  dried("leaflets drying greenish brown to dark purplish brown"),
  C(
    "ovate-elliptic, elliptic, ovate, sometimes lanceolate to oblanceolate",
    k(
      "leaf_shape",
      "ovate-elliptic, elliptic, ovate",
      em = leaflet,
      q = "usually"
    ),
    k(
      "leaf_shape",
      "lanceolate to oblanceolate",
      em = leaflet,
      q = "sometimes"
    )
  ),
  C(
    "5--19 x 2.5--11 cm",
    restored(
      lw("leaflet", "5--19 x 2.5--11 cm"),
      "Width printed as '22.5--11' (raw/source_fixes.csv)."
    )
  ),
  C(
    "chartaceous to coriaceous, glabrous, not shiny to shiny above",
    k("leaf_constitution", em = leaflet),
    k("leaf_hairs_adult_leaves", em = leaflet),
    "leaflet | surface | not shiny to shiny"
  ),
  C(
    "base rounded to cuneate sometimes asymmetric",
    k(
      "leaf_base_shape",
      "rounded cuneate",
      "rounded cuneate",
      em = leaflet,
      q = "usually"
    ),
    k(
      "leaf_base_shape",
      "asymmetric",
      "oblique",
      em = leaflet,
      q = "sometimes"
    )
  ),
  C(
    "margin shallowly to deeply serrate, not recurved",
    serrate,
    "leaflet | shape | margin not recurved"
  ),
  apex(
    "apex shortly acuminate to cuspidate, acumen 0.4--1 cm long",
    "leaflet | shape | apex cuspidate has no level",
    acumen
  ),
  C(
    "midrib raised and distinct on lower surface",
    "midrib | surface | relief"
  ),
  veins(
    "lateral veins 5--10 pairs, ascending, parallel, open or looping towards the margin"
  ),
  intercostal(
    "intercostal veins pseudoscalariform (with many almost straight cross-veins between the lateral veins) to reticulate with wide areoles, obscurely or distinctly tessellate (with no or very few straight cross-veins between the lateral veins)"
  ),
  panicles(
    "Inflorescences axillary to terminal panicles, 17--40 cm long, rachis sparsely to densely hairy at the distal end",
    "axillary terminal",
    "17--40 cm"
  ),
  sepals("Flowers with sepals ovate, thin, 1--2 x 1--2 mm", "1--2 x 1--2 mm"),
  petals(
    "petals spathulate to linear obovate, 1.7--3.5(--4) x 0.8--1.5 mm, thin",
    "spathulate linear obovate",
    "spathulate linear obovate",
    "1.7--3.5(--4) x 0.8--1.5 mm",
    "petals | texture"
  ),
  stamens("stamens 1.5--3.5 mm long", "1.5--3.5 mm"),
  filaments("filaments 1--3 mm long", "1--3 mm"),
  anthers("anthers 0.4--0.6 mm long, apiculate or not", "0.4--0.6 mm"),
  pistils(
    "pistils 1.5--3.5 mm long, styles 1--3 mm long",
    "1.5--3.5 mm",
    "1--3 mm"
  ),
  ovary(
    "ovary 0.8--1.2(--1.5) mm across, (2--) 3-celled, each cell with (4--)5--7(--9) ovules",
    "0.8--1.2(--1.5) mm",
    "(2--)3",
    "(4--)5--7(--9)"
  ),
  C("Fruits 5--18 mm diameter", v("fruit_width", "5--18 mm")),
  C(
    "slightly trilobed at the apex and with three short apical horns, or globose and without short apical horns but sometimes with three radial lines at the apex",
    k("fruit_shape", "globose", "globoid"),
    "fruit | shape | or slightly trilobed, no level",
    lines
  ),
  C(
    "smooth to wrinkled upon drying",
    k("fruit_surface_texture", "smooth", "smooth"),
    "fruit | surface | when dry"
  ),
  wall(
    "wall not brittle, 0.5--3 mm thick (rarely 0.1--0.3 mm)",
    "0.5--3 mm",
    v("fruit_wall_thickness", "0.1--0.3 mm", q = "rarely")
  ),
  seeds(
    "Seeds pale brown to dark brown, 2--9 x 2--9 mm, 1--7 in each fruit",
    "2--9 x 2--9 mm",
    "1--7"
  )
)

stipulacea <- taxon(
  "Turpinia stipulacea",
  "species",
  region = region,
  P(461),
  tree("Tree to 10 m tall and 10 cm diameter", "to 10 m", "to 10 cm"),
  C(
    "Bark thin, greyish, slightly fissured",
    k("bark_texture"),
    k("bark_colour"),
    "bark | size | thin"
  ),
  inner_bark("inner bark dull pale brownish"),
  sapwood("Sapwood pale yellow"),
  stipules(
    "Stipules 14--25 x 4--15 mm, conspicuous and persistent on apices of leafy twigs, woody",
    "14--25 x 4--15 mm",
    "stipules | texture"
  ),
  stipule_hairs("glabrous, margin entire"),
  leaves(
    "Leaves 7--9--11-foliolate, 20--43 cm long",
    "7--11",
    "20--43 cm"
  ),
  petiole("petioles 5--8 cm long, stout, glabrous", "5--8 cm"),
  C("leaf-rachis 20--30 cm long", "rachis | size"),
  petiolule(
    "petiolules of lateral leaflets 3--11 cm, stout, glabrous",
    "petiolule | description | cm probably printed for mm (Pereira_1995 question 3)"
  ),
  dried("leaflets drying reddish brown to greenish brown above"),
  C(
    "ovate-elliptic, 7--14 x 2--7 cm, chartaceous to thinly coriaceous, glabrous",
    k("leaf_shape", "ovate-elliptic", em = leaflet),
    lw("leaflet", "7--14 x 2--7 cm"),
    k("leaf_constitution", em = leaflet),
    k("leaf_hairs_adult_leaves", em = leaflet)
  ),
  C("base cuneate to rounded", k("leaf_base_shape", em = leaflet)),
  C(
    "margin shallowly undulate to deeply serrate",
    serrate,
    k("leaf_margin_posture", "undulate", "undulate", em = leaflet)
  ),
  apex("apex shortly acuminate, acumen 0.5--0.8 cm long", acumen),
  veins(
    "lateral veins 8--11 pairs, ascending, parallel, or open towards the margin, distinct on lower surface"
  ),
  intercostal(
    "intercostal veins pseudoscalariform (with many almost straight cross-veins between the lateral veins)"
  ),
  panicles(
    "Inflorescences axillary panicles, to 35 cm long, rachis subglabrous",
    "axillary",
    "to 35 cm"
  ),
  sepals(
    "Flowers with sepals oblong to ovate, 2--3.5 x 1.5--2.5 mm, thick",
    "2--3.5 x 1.5--2.5 mm"
  ),
  petals(
    "petals linear to elliptic, 2.5--4.5 x 1--1.5 mm, thin",
    "linear elliptic",
    "linear elliptical",
    "2.5--4.5 x 1--1.5 mm",
    "petals | texture"
  ),
  stamens(
    "stamens 2--3 mm long, glabrous",
    "2--3 mm",
    "stamens | indumentum"
  ),
  filaments("filaments 1.8--2.8 mm", "1.8--2.8 mm"),
  anthers("anthers 0.4--0.7 mm long, distinctly apiculate", "0.4--0.7 mm"),
  pistils(
    "pistils 2--3 mm long, styles c. 2 mm long",
    "2--3 mm",
    "c. 2 mm"
  ),
  ovary(
    "ovary 1--1.5 mm across, 3-celled, each cell with (2--)3--4 ovules",
    "1--1.5 mm",
    "3",
    "(2--)3--4"
  ),
  C(
    "Fruits globose, (6--)10--16 mm diameter, without short apical horns but with three radial lines at the apex, wrinkled",
    k("fruit_shape", "globose", "globoid"),
    v("fruit_width", "(6--)10--16 mm"),
    k("fruit_surface_texture", "wrinkled", "wrinkled"),
    lines
  ),
  wall("wall not brittle, 0.5--1.5 mm thick", "0.5--1.5 mm"),
  seeds(
    "Seeds dark brown, 6--10 x 6--10 mm, 1--4 in each fruit",
    "6--10 x 6--10 mm",
    "1--4"
  )
)

own <- bind_rows(
  family,
  turpinia,
  borneensis,
  calciphila,
  grandis,
  nitida,
  sphaerocarpa,
  stipulacea
)
# The two varieties stand only in a key under their species, which has the
# full description: not scored (maintainer's rule, 2026-12-07).
varieties <- tibble(
  block = paste(
    "Turpinia sphaerocarpa var.",
    c("sphaerocarpa", "microcerotis")
  ),
  rank = "variety"
)
flags <- bind_rows(distinct(own, block, rank), varieties) |>
  mutate(
    status = if_else(rank == "variety", "infraspecific annotation", "accepted"),
    flag = case_when(
      rank == "variety" ~
        "Annotated only in the key to varieties (p. 461); the full description is that of the species. Annotation kept unmapped, no trait scored.",
      block == "Turpinia calciphila" ~
        "'Flowers not known in mature state' (p. 457): no flower trait is copied from the genus or family."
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
# The mature flowers of T. calciphila are not known, and the fruit of T. nitida
# is 3-lobed and woody, against "globose" and "fleshy" in the genus.
copied <- filter(
  copied,
  !(block == "Turpinia calciphila" & str_starts(trait, "flower_")),
  !(block == "Turpinia nitida" &
    trait %in% c("fruit_shape", "fruit_fleshiness"))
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
