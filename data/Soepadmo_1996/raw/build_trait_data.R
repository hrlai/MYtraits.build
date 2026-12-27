# Soepadmo_1996: Ulmaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 383-402.
#
# Input:   the clauses typed below from the text layer of Ulmaceae.pdf
#          (inst/extdata/myflora/TFSS/, checked against page renders);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Soepadmo_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Soepadmo_1996"
page_offset <- 376L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
male <- "male flower"
female <- "female flower"
male_inf <- "male inflorescence"
female_inf <- "female inflorescence"
mixed_inf <- "mixed inflorescence"
with_unit <- function(f, unit) function(raw) mutate(f(raw), unit = .env$unit)
ratio <- function(x) {
  with_unit(n("leaf_length_to_width_ratio", x), "{dimensionless}")
}
perianth <- function(x, em) lw("flower_sepal", x, em)
merism <- function(x, em) n("flower_perianth_merism", x, em)
dbh <- function(x) v("plant_diameter_breast_height", x)
buttress <- function(q = NULL) {
  k("stem_base_form", "buttresses", "buttressed", q = q)
}
ripe <- "Ripe colour."
all_year <- function(trait) {
  k(trait, "yyyyyyyyyyyy", "yyyyyyyyyyyy", note = "Throughout the year.")
}
no_unit <- "No unit printed; read as mm."
bird <- k("dispersers", "birds", "birds", note = "Frugivorous birds.")
veins <- "lateral veins | count"
relief <- "leaf | venation | relief"
intercostal <- "leaf | venation | intercostal veins"
widest <- "leaf | shape | widest point"
pistillode <- "pistillode | description"
inner_bark <- "inner bark | colour"
bark_lenticels <- "bark | surface | lenticellate"
young_parts <- "young parts | indumentum | several organs"
glabrescent <- "twigs | indumentum | glabrescent"
endosperm <- "seed | description | endosperm and embryo"
anther_diameter <- "anthers | size | diameter"
female_width <- "female flower | size | width"
timber <- C(
  "The timber of Trema orientalis and T. tomentosa is soft and light, with density ranging from 415--465 kg/m3 air dry",
  with_unit(
    n(
      "wood_density",
      "415--465",
      note = "Air dry; one range for both species; region not stated."
    ),
    "kg/m3"
  )
)

family <- taxon(
  "Ulmaceae",
  "family",
  P(383),
  C(
    "Monoecious, unarmed shrubs or trees",
    k("sex_type"),
    k("plant_physical_defence_structures"),
    k("plant_growth_form")
  ),
  C(
    "without milky sap, mucilage cells or canals often present",
    "plant | sap"
  ),
  C(
    "Indumentum of simple, bulbous-based, unicellular hairs and/or multicellular glandular hairs",
    "plant | indumentum | hair type"
  ),
  C(
    "Stipules extrapetiolar or intrapetiolar (Parasponia, not in Borneo), caducous or rarely persistent, basally or peltately (several species of Celtis) attached at the nodes",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    "stipules | persistence",
    "stipules | attachment"
  ),
  C(
    "Leaves simple, alternate",
    k("leaf_compoundness"),
    k("leaf_phyllotaxis")
  ),
  C("pinnately veined or 3-veined at base", "leaf | venation"),
  C(
    "Inflorescences male, female, or mixed (bearing functionally male and female or bisextual flowers), 1--many-flowered",
    "inflorescence | sex",
    "inflorescence | count | flowers"
  ),
  C(
    "lax or condensed panicles, racemes, or thyrses, axillary, subterminal, or borne on leafless older twigs, or on short, lateral leafless new shoots",
    k(
      "inflorescence_type",
      "panicles racemes axillary subterminal",
      "panicle raceme axillary terminal"
    ),
    "inflorescence | position | on leafless twigs"
  ),
  C("bracts caducous or rarely persistent", "bracts | persistence"),
  C(
    "Flowers unisexual, bisexual, or functionally unisexual",
    k(
      "flower_structural_sex_type",
      "unisexual bisexual",
      "unisexual bisexual"
    )
  ),
  C(
    "male flowers solitary or in condensed cymose clusters along the main axes, sessile or short-stalked",
    "male flower | arrangement"
  ),
  C("perianth (4--)5(--7)-lobed", merism("(4--)5(--7)", male)),
  C(
    "lobes free or variously connate",
    k(
      "flower_perianth_fusion_categorical",
      "free connate",
      "perianth_parts_unfused perianth_parts_partially_fused",
      em = male
    )
  ),
  C(
    "imbricate or induplicate-valvate in bud, stamens erect in bud, as many as and opposite perianth lobes",
    "perianth | arrangement | aestivation",
    "stamens | count | relative to perianth lobes"
  ),
  C(
    "anthers dorsifixed or subdorsifixed, dehiscing lengthwise, introrse or extrorse",
    k("flower_anther_attachment", "dorsifixed", "dorsifixed"),
    k(
      "flower_anther_dehiscence",
      "dehiscing lengthwise",
      "longitudinal_slit"
    ),
    k(
      "flower_anther_orientation",
      "introrse extrorse",
      "introrse extrorse"
    )
  ),
  C(
    "pistillodes if present either well-developed or rudimentary, densely whitish to silvery soft- or hirsute-pubescent",
    pistillode
  ),
  C(
    "female and bisexual flowers sessile or stalked, solitary in the axils of upper new leaves or arranged in various types of inflorescences",
    "female flower | arrangement"
  ),
  C(
    "perianth herbaceous or thin- coriaceous, (4--)5(--7)-lobed, lobes imbricate, connate at base",
    merism("(4--)5(--7)", female),
    k(
      "flower_perianth_fusion_categorical",
      "connate at base",
      "perianth_parts_fused_at_base",
      em = female
    ),
    "perianth | texture"
  ),
  C(
    "caducous or persistent, staminodes or stamens as many as perianth lobes or absent",
    "perianth | persistence",
    "staminodes | count"
  ),
  C(
    "ovary superior, 2-carpellate, 1-locular",
    k("flower_ovary_position", "superior", "superior"),
    n("flower_structural_carpels_count", "2")
  ),
  C("sessile, style 1, tubular or absent", "style | presence"),
  C(
    "stigmatic arms 2, slender, often bifid to deeply lobed at the tip, stigmas papillose",
    "stigma | shape"
  ),
  C(
    "ovule 1, anatropous or hemi-anatropous, subapical and pendulous",
    n("flower_ovules_per_functional_carpel_count", "1"),
    k("flower_gynoecium_placentation", "subapical", "apical"),
    "ovule | shape | anatropous"
  ),
  C(
    "Fruit a samara (Ulmus, not in Borneo) or drupe",
    k("fruit_type", "drupe", "drupe"),
    "fruit | type | samara outside the region"
  ),
  C(
    "rounded, angular or compressed and lens-shaped in cross-section",
    "fruit | shape | cross-section"
  ),
  C(
    "Seeds with scanty or copious or mostly without endosperm; embryo large, curved or straight (not in Borneo), cotyledons plano-convex, fleshy, variously curved or folded",
    endosperm
  ),
  C(
    "germination epigeal",
    k("seedling_germination_location", "epigeal", "epigeal")
  )
)

aphananthe <- taxon(
  "Aphananthe",
  "genus",
  P(384),
  C(
    "Deciduous or semi-deciduous trees, often buttressed",
    k(
      "leaf_phenology",
      "deciduous semi-deciduous",
      "deciduous semi_deciduous"
    ),
    k("plant_growth_form", "trees", "tree"),
    buttress("often")
  ),
  C(
    "Stipules basally attached, not leaving circular scars after falling",
    "stipules | attachment"
  ),
  C(
    "Leaves glabrous, coriaceous",
    k("leaf_hairs_adult_leaves"),
    k("leaf_constitution")
  ),
  C("3-veined at base or pinnately veined", "leaf | venation"),
  C(
    "Inflorescences axillary; bracts caducous",
    k("inflorescence_type"),
    "bracts | persistence"
  ),
  C(
    "male inflorescence a condensed, many-flowered raceme, borne on the lower parts of new shoots",
    k("inflorescence_type", "raceme", "raceme", em = male_inf),
    "male inflorescence | count | flowers"
  ),
  C(
    "mixed inflorescence 2--3-flowered",
    n("flowers_per_inflorescence", "2--3", em = mixed_inf)
  ),
  C(
    "males 4--5-merous, perianth lobes membranous, imbricate in bud",
    merism("4--5", male),
    "perianth | texture"
  ),
  C(
    "filaments subulate, anthers dorsifixed, ovoid-subreniform, non- apiculate, introrse",
    k("flower_anther_attachment", "dorsifixed", "dorsifixed"),
    k("flower_anther_orientation", "introrse", "introrse"),
    "filaments | shape",
    "anthers | shape"
  ),
  C(
    "pistillodes absent, replaced by a cluster of whitish to silvery, erect, soft, simple hairs",
    pistillode
  ),
  C(
    "females solitary in the axils of upper leaves of new shoot, or in clusters of 2--3, perianth lobes 4--5, persistent, staminodes absent",
    merism("4--5", female),
    "female flower | arrangement",
    "perianth | persistence"
  ),
  C(
    "ovary sessile, ovoid-ellipsoid, rounded to angular in cross-section, stigmatic arms tubular, ovule anatropous",
    "ovary | shape",
    "stigma | shape"
  ),
  C(
    "Fruit a drupe, ovoid-globose",
    k("fruit_type"),
    k("fruit_shape", "ovoid globose", "ovoid globoid")
  ),
  C(
    "faintly 3--5-angular or almost rounded in cross-section; endocarp hard and persistent",
    "fruit | shape | cross-section",
    "fruit | texture | endocarp"
  ),
  C(
    "Seeds with scanty endosperm; testa membranous, several-celled thick; cotyledons narrow, more or less equal, involute",
    endosperm
  )
)

cuspidata <- taxon(
  "Aphananthe cuspidata",
  "species",
  region = region,
  P(385),
  C(
    "Tree to 30 m tall, 60 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 30 m"),
    dbh("to 60 cm")
  ),
  C(
    "buttresses to 1 m high, and 2 m wide",
    buttress(),
    "bole | size | buttress"
  ),
  C(
    "Bark surface rough, grey- brown, often flaky",
    k("bark_texture", "rough", "rough"),
    k("bark_texture", "flaky", "flaky", q = "often"),
    k("bark_colour", "grey brown", "grey brown")
  ),
  C(
    "Young twigs sparsely, minutely appressed-pubescent, glabrescent; older twigs sparsely lenticellate",
    glabrescent,
    "twigs | surface | lenticellate"
  ),
  C(
    "Stipules narrow, ovate-acute, 2--3 x 1 mm",
    lw("leaf_stipule", "2--3 x 1 mm"),
    "stipules | shape"
  ),
  C("Leaves pinnately veined", "leaf | venation"),
  C(
    "ovate-elliptic to elliptic-oblong, (5--)10--14(--20) x (2--)3--6(--8) cm",
    k("leaf_shape", "ovate elliptic oblong", "ovate elliptical oblong"),
    lw("leaf", "(5--)10--14(--20) x (2--)3--6(--8) cm")
  ),
  C(
    "base rounded, subcordate or attenuate, symmetric or occasionally slightly asymmetric",
    k(
      "leaf_base_shape",
      "rounded subcordate attenuate",
      "rounded cordate attenuate"
    ),
    k("leaf_base_shape", "asymmetric", "oblique", q = "occasionally")
  ),
  C(
    "margin entire, recurved, or rarely distantly serrulate in the upper half",
    k("leaf_margin", "entire", "entire", q = "usually"),
    k("leaf_margin", "serrulate", "toothed_serrate", q = "rarely"),
    k("leaf_margin_posture", "recurved", "revolute")
  ),
  C(
    "apex cuspidate or acuminate, acumen to 2 cm long, pointed",
    k("leaf_apex_shape", "acuminate", "acuminate"),
    "leaf | shape | apex cuspidate has no level",
    "leaf | size | acumen"
  ),
  C(
    "midrib strongly raised beneath, impressed to flattish above",
    relief
  ),
  C(
    "lateral veins (5--)7--8(--10) pairs, slightly raised beneath, flattish above, subparallel, arching and forming an angle of more than 60o with the midrib, weakly joining near the margin" |>
      str_replace("60o", "60\u00ba"),
    veins,
    "lateral veins | angle | lower bound only"
  ),
  C(
    "intercostal veins finely reticulate to subscalariform, indistinct on both surfaces",
    intercostal
  ),
  C(
    "petioles glabrous, (5--)8--12(--15) mm long, 1--2 mm thick, grooved on the upper side",
    v("petiole_length", "(5--)8--12(--15) mm"),
    v("petiole_width", "1--2 mm"),
    "petiole | indumentum",
    "petiole | shape | grooved"
  ),
  C("Inflorescences male or mixed", "inflorescence | sex"),
  C(
    "male inflorescences to 4 cm long, 10--30-flowered",
    v("inflorescence_length", "to 4 cm", em = male_inf),
    n("flowers_per_inflorescence", "10--30", em = male_inf)
  ),
  C(
    "mixed inflorescences 2--3-flowered",
    n("flowers_per_inflorescence", "2--3", em = mixed_inf)
  ),
  C(
    "bracts ovate-acute, 0.25--0.5 x 0.25 mm",
    lw("flower_bract", "0.25--0.5 x 0.25 mm"),
    "bracts | shape"
  ),
  C(
    "males globose, 1.5--2 mm diameter, short-stalked or rarely sessile",
    v("flower_diameter", "1.5--2 mm", em = male),
    "male flower | shape"
  ),
  C(
    "perianth lobes obovate-lanceolate, c. 2 x 1 mm",
    perianth("c. 2 x 1 mm", male),
    "perianth | shape"
  ),
  C("anthers c. 1 mm diameter", anther_diameter),
  C(
    "females solitary or 2--3 together, ovoid-ellipsoid, c. 2 x 1 mm",
    v("flower_length", "c. 2 mm", em = female),
    "female flower | shape",
    female_width
  ),
  C(
    "perianth lobes coriaceous, ovate-acute, c. 2 x 1 mm",
    perianth("c. 2 x 1 mm", female),
    "perianth | shape"
  ),
  C(
    "ovary sessile, ovoid, glabrous, c. 1.5 x 1 mm",
    lw("flower_ovary", "c. 1.5 x 1 mm", female),
    "ovary | indumentum"
  ),
  C(
    "stigmatic arms 2--3 mm long",
    v("flower_stigma_length", "2--3 mm", em = female)
  ),
  C(
    "Fruits fleshy, ovoid, glabrous",
    k("fruit_fleshiness"),
    k("fruit_shape"),
    k("fruit_surface_hairs")
  ),
  C(
    "including the beak 13--20 x 6--12 mm",
    v("fruit_length", "13--20 mm", note = "Including the beak."),
    v("fruit_width", "6--12 mm")
  ),
  C("stalk to 3 cm long, c. 1 mm thick", "fruit | size | stalk"),
  S("Ecology"),
  C(
    "The deciduous or semideciduous habit",
    k(
      "leaf_phenology",
      "deciduous semideciduous",
      "deciduous semi_deciduous"
    )
  ),
  C(
    "turn to deep red when ripe",
    k("fruit_colour", "red", "red", note = ripe)
  )
)

celtis <- taxon(
  "Celtis",
  "genus",
  P(387),
  C(
    "Small to large, monoecious or polygamo-monoecious trees; often buttressed",
    k("plant_growth_form", "trees", "tree"),
    k(
      "sex_type",
      "monoecious polygamo-monoecious",
      "monoecious polygamonoecious"
    ),
    buttress("often")
  ),
  C(
    "Bark smooth or finely fissured, often conspicuously warty lenticellate",
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    bark_lenticels
  ),
  C(
    "Twigs initially densely yellow-brown or rufous-hairy, glabrescent",
    glabrescent
  ),
  C(
    "Buds enclosed by the overlapping stipules or exposed",
    "leaf bud | description"
  ),
  C(
    "Stipules thick and tough, peltately or basally attached at the nodes, caducous or permanent (not in Borneo)",
    "stipules | attachment",
    "stipules | persistence"
  ),
  C("Leaves 3-veined at base", "leaf | venation"),
  C(
    "Inflorescences male, female, or mixed, branched racemes or panicles, few- to many-flowered, axillary or subterminal on new shoots",
    k(
      "inflorescence_type",
      "racemes panicles axillary subterminal",
      "raceme panicle axillary terminal"
    ),
    "inflorescence | sex",
    "inflorescence | count | flowers"
  ),
  C(
    "males globular, stalked or sessile, perianth lobes (4- )5, imbricate in bud, membranous, boat-shaped, at anthesis recurved, caducous",
    merism("(4--)5", male),
    "male flower | shape",
    "perianth | arrangement | aestivation"
  ),
  C(
    "stamens inserted on the densely pilose receptacle, filaments subulate, incurved in bud and then spreading, exserted at anthesis",
    "stamens | arrangement",
    "filaments | shape"
  ),
  C(
    "anthers ovoid to subreniform, dorsifixed, extrorse",
    k("flower_anther_attachment", "dorsifixed", "dorsifixed"),
    k("flower_anther_orientation", "extrorse", "extrorse"),
    "anthers | shape"
  ),
  C("pistillodes always present", pistillode),
  C(
    "functionally female and bisexual flowers ovoid, stalked, perianth lobes (4--)5, imbricate in bud, connate at base",
    merism("(4--)5", female),
    k(
      "flower_perianth_fusion_categorical",
      "connate at base",
      "perianth_parts_fused_at_base",
      em = female
    ),
    "female flower | shape"
  ),
  C(
    "membranous, sparsely pubescent outside, boat-shaped, at anthesis recurved, caducous, stamens or staminodes well-developed and functional or rarely rudimentary",
    "perianth | indumentum",
    "staminodes | presence"
  ),
  C(
    "ovary ovoid-ellipsoid, sessile, style short or absent, stigmatic arms elongate, divergent, the tips entire to deeply bifid, ovule anatropous",
    "ovary | shape",
    "style | presence",
    "stigma | shape"
  ),
  C(
    "Fruit a drupe, fleshy, ovoid, ellipsoid or globose",
    k("fruit_type"),
    k("fruit_fleshiness"),
    k(
      "fruit_shape",
      "ovoid ellipsoid globose",
      "ovoid ellipsoid globoid"
    )
  ),
  C(
    "3--5-angular to almost rounded in cross-section; exocarp thick and firm; mesocarp thin and fleshy, containing slimy substances; endocarp hard and persistent, smooth or variously ridged or pitted",
    "fruit | shape | cross-section",
    "fruit | texture | fruit wall layers"
  ),
  C(
    "testa membranous, chalazal area broad, dark-coloured and close to the minute hilum; endosperm scanty, oily or gelatinous; cotyledons broad, foliaceous, equal or unequal in thickness, flat or conduplicate, variously folded",
    endosperm
  )
)

philippensis <- taxon(
  "Celtis philippensis",
  "species",
  region = region,
  P(388),
  C(
    "Low stunted shrub or treelet to large tree to 40 m tall, 80 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 40 m"),
    dbh("to 80 cm")
  ),
  C(
    "buttresses, if present, to 4.5 m tall",
    buttress("sometimes"),
    "bole | size | buttress"
  ),
  C(
    "Bark smooth to finely fissured, pale grey to grey-brown",
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    k("bark_colour")
  ),
  C(
    "Twigs sparsely lenticellate, subsulcate",
    "twigs | surface | lenticellate"
  ),
  C(
    "glabrous or sparsely appressed-hairy",
    k("stem_hairs", "glabrous hairy", "glabrous hairy")
  ),
  C(
    "Stipules thick and tough, peltately attached, ovate-acute, 3-- 6 x 1--3 mm",
    lw("leaf_stipule", "3--6 x 1--3 mm"),
    "stipules | attachment",
    "stipules | shape"
  ),
  C(
    "overlapping, completely enclosing the bud, sparsely appressed-hairy or glabrous",
    "stipules | indumentum"
  ),
  C(
    "Leaves thick-coriaceous, tough and not brittle on drying, glabrous",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C("grey to dark brown", "leaf | colour | dried state"),
  C(
    "elliptic-oblong, lanceolate-oblong to ovate-suborbicular, (6--)8--14(--16) x 3--9 cm",
    k(
      "leaf_shape",
      "elliptic oblong lanceolate ovate suborbicular",
      "elliptical oblong lanceolate ovate orbicular"
    ),
    lw("leaf", "(6--)8--14(--16) x 3--9 cm")
  ),
  C(
    "base rounded or attenuate-rounded, rarely truncate, mostly symmetric",
    k(
      "leaf_base_shape",
      "rounded attenuate",
      "rounded attenuate",
      q = "usually"
    ),
    k("leaf_base_shape", "truncate", "truncate", q = "rarely")
  ),
  C(
    "margin entire and slightly undulate",
    k("leaf_margin", "entire", "entire"),
    k("leaf_margin_posture", "undulate", "undulate")
  ),
  C(
    "apex rounded to acute",
    k("leaf_apex_shape", "rounded acute", "rounded acute")
  ),
  C(
    "midrib and lateral veins raised beneath, impressed to flattish above",
    relief
  ),
  C(
    "lateral veins 1(--2) pairs, basal veins ascending, arching and running throughout the length of the blade or rarely to about three-quarters the length of the blade",
    veins
  ),
  C(
    "intercostal veins finely and densely reticulate or subscalariform or tessellate, usually distinct beneath",
    intercostal
  ),
  C(
    "petioles (3--)5--13(--17) mm long, (1--)2--3(--4) mm thick, somewhat grooved on the adaxial side, glabrous or sparsely appressed-hairy",
    v("petiole_length", "(3--)5--13(--17) mm"),
    v("petiole_width", "(1--)2--3(--4) mm"),
    "petiole | shape | grooved",
    "petiole | indumentum"
  ),
  C(
    "Inflorescences male or mixed, much- branched panicles, many-flowered",
    k("inflorescence_type", "panicles", "panicle"),
    "inflorescence | sex"
  ),
  C(
    "including the bracts densely yellow-brown to rufous soft-hairy",
    "inflorescence | indumentum"
  ),
  C(
    "bracts ovate-acute, c. 3 x 1 mm",
    lw("flower_bract", "c. 3 x 1 mm"),
    "bracts | shape"
  ),
  C(
    "male inflorescences borne on the lower parts of new shoots, 2--4 cm long, to 40-flowered",
    v("inflorescence_length", "2--4 cm", em = male_inf),
    n("flowers_per_inflorescence", "to 40", em = male_inf)
  ),
  C(
    "mixed inflorescences borne on the upper parts of new shoots, to 5 cm long, to 50-flowered, with the bisexual flowers on the distal parts of the rachis",
    v("inflorescence_length", "to 5 cm", em = mixed_inf),
    n("flowers_per_inflorescence", "to 50", em = mixed_inf)
  ),
  C(
    "males c. 2 mm across",
    v("flower_diameter", "c. 2 mm", em = male)
  ),
  C(
    "perianth lobes ovate-elliptic, 1.5--2 x 1 mm",
    perianth("1.5--2 x 1 mm", male),
    "perianth | shape"
  ),
  C(
    "filaments 1--1.5 mm long",
    v("flower_filament_length", "1--1.5 mm", em = male)
  ),
  C(
    "anthers subreniform, 0.5--1 x 0.5 mm",
    v("flower_anther_length", "0.5--1 mm", em = male),
    "anthers | shape"
  ),
  C(
    "pistillodes ovoid-cylindrical, compressed, 1--1.5 x 0.5 mm",
    pistillode
  ),
  C(
    "functionally female and bisexual flowers c. 2--2.5 x 2 mm",
    v("flower_length", "2--2.5 mm", em = female),
    female_width
  ),
  C(
    "perianth lobes ovate-elliptic, c. 2--2.5 x 1 mm",
    perianth("2--2.5 x 1 mm", female),
    "perianth | shape"
  ),
  C(
    "filaments 1--2 mm long",
    v("flower_filament_length", "1--2 mm", em = female)
  ),
  C("anthers 0.5--1 mm diameter", anther_diameter),
  C(
    "ovary ovoid-cylindrical, 2--3(--4) x (1--)1.5--2 mm, glabrous except at the base",
    lw("flower_ovary", "2--3(--4) x (1--)1.5--2 mm", female),
    "ovary | shape",
    "ovary | indumentum"
  ),
  C(
    "stigmatic arms spreading, c. 1--1.5 mm long, bilobed to bifid at the tip",
    v("flower_stigma_length", "1--1.5 mm", em = female),
    "stigma | shape"
  ),
  C(
    "Fruits ovoid- ellipsoid, more-or-less rounded in cross section, only beaked when young, 8--13(--15) x 5--10 mm",
    k("fruit_shape", "ovoid ellipsoid", "ovoid ellipsoid"),
    lw("fruit", "8--13(--15) x 5--10 mm"),
    "fruit | shape | cross-section and beak"
  ),
  C("glabrous", k("fruit_surface_hairs")),
  C(
    "exocarp less than 1 mm thick, sometimes lenticellate",
    k("fruit_surface_texture", q = "sometimes"),
    "fruit | size | fruit wall layer"
  ),
  C("turning orange to red when ripe", k("fruit_colour", note = ripe)),
  C("endocarp more or less smooth", "fruit | texture | endocarp"),
  C("Seeds with unequal cotyledons", endosperm)
)

timorensis <- taxon(
  "Celtis timorensis",
  "species",
  region = region,
  P(390),
  C(
    "Tree to 25 m tall, 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 25 m"),
    dbh("to 30 cm")
  ),
  C(
    "Bark smooth, brownish grey, lenticellate",
    k("bark_texture"),
    k("bark_colour"),
    bark_lenticels
  ),
  C("inner bark pale brown, fibrous", inner_bark),
  C(
    "Twigs initially rather densely rufous-pubescent, glabrescent; older twigs glabrous, rather densely lenticellate",
    glabrescent,
    "twigs | surface | lenticellate"
  ),
  C(
    "Stipules basally attached, free and scarious, linear-lanceolate, 5--10 x 1--2 mm",
    lw("leaf_stipule", "5--10 x 1--2 mm"),
    "stipules | attachment",
    "stipules | shape"
  ),
  C(
    "Leaves thin-coriaceous, brittle on drying",
    k("leaf_constitution", "coriaceous", "coriaceous")
  ),
  C(
    "except for the midrib and lateral veins glabrous",
    k(
      "leaf_hairs_adult_leaves",
      "hairy_veins",
      "hairy",
      note = "Hairs on the midrib and lateral veins only."
    )
  ),
  C(
    "upper surface dull grey to dark brown, lower surface chocolate-brown",
    "leaf | colour | dried state"
  ),
  C(
    "ovate-elliptic, (6--)10--12(--17) x (2-- )4--5(--8) cm",
    k("leaf_shape"),
    lw("leaf", "(6--)10--12(--17) x (2--)4--5(--8) cm")
  ),
  C(
    "base rounded to subcordate, asymmetric",
    k(
      "leaf_base_shape",
      "rounded subcordate asymmetric",
      "rounded cordate oblique"
    )
  ),
  C(
    "margin undulate and distantly crenate at least in the upper half",
    k("leaf_margin", "crenate", "toothed_crenate"),
    k("leaf_margin_posture", "undulate", "undulate")
  ),
  C(
    "apex acute to acuminate, acumen to 2 cm long",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate"),
    "leaf | size | acumen"
  ),
  C(
    "midrib and lateral veins flattish to impressed above, raised beneath",
    relief
  ),
  C(
    "lateral veins 2(--3) pairs, arching and ascending, the basal pair running to half to three-quarters the length of the blade, joining along the margin",
    veins
  ),
  C(
    "intercostal veins subscalariform, sparse, rather distinct beneath",
    intercostal
  ),
  C(
    "petioles 5--15 mm long, 1--2 mm thick, adaxially grooved",
    v("petiole_length", "5--15 mm"),
    v("petiole_width", "1--2 mm"),
    "petiole | shape | grooved"
  ),
  C(
    "Inflorescences male or mixed, racemose, lax; axes slender, always longer than the petioles",
    k("inflorescence_type", "racemose", "raceme"),
    "inflorescence | sex",
    "inflorescence | size | relative to petiole"
  ),
  C(
    "including the bracts sparsely rufous-hairy",
    "inflorescence | indumentum"
  ),
  C(
    "bracts narrowly ovate-acute, c. 3--5 x 1--2 mm",
    lw("flower_bract", "3--5 x 1--2 mm"),
    "bracts | shape"
  ),
  C(
    "male inflorescences borne on the lower leafless parts of new shoots, much-branched, 10--20-flowered, to 3 cm long",
    n("flowers_per_inflorescence", "10--20", em = male_inf),
    v("inflorescence_length", "to 3 cm", em = male_inf)
  ),
  C(
    "mixed inflorescences borne in the axils of new leaves, 4--7-flowered, to 2--3 cm long",
    n("flowers_per_inflorescence", "4--7", em = mixed_inf),
    v(
      "inflorescence_length",
      "2--3 cm",
      em = mixed_inf,
      note = "Printed 'to 2--3 cm long'."
    ),
    k("inflorescence_type", "axils", "axillary", em = mixed_inf)
  ),
  C(
    "males c. 2 mm diameter, perianth lobes 1.5--2 x 1 mm",
    v("flower_diameter", "c. 2 mm", em = male),
    perianth("1.5--2 x 1 mm", male)
  ),
  C(
    "filaments 1--1.5 mm long",
    v("flower_filament_length", "1--1.5 mm", em = male)
  ),
  C(
    "anthers reniform, c. 1 x 0.5 mm",
    v("flower_anther_length", "c. 1 mm", em = male),
    "anthers | shape"
  ),
  C("pistillodes present but strongly reduced in size", pistillode),
  C(
    "bisexual flowers (functionally female) 2--3 mm diameter, perianth lobes 1.5--2 x 1 mm",
    v("flower_diameter", "2--3 mm", em = female),
    perianth("1.5--2 x 1 mm", female)
  ),
  C(
    "filaments 0.5--1 mm long",
    v("flower_filament_length", "0.5--1 mm", em = female)
  ),
  C(
    "anthers subreniform, 0.5--0.75 x 0.5 mm",
    v("flower_anther_length", "0.5--0.75 mm", em = female),
    "anthers | shape"
  ),
  C(
    "ovary ovoid-ellipsoid, c. 2 x 1 mm",
    lw("flower_ovary", "c. 2 x 1 mm", female),
    "ovary | shape"
  ),
  C(
    "stigmatic arms 1--1.5 mm long, spreading",
    v("flower_stigma_length", "1--1.5 mm", em = female)
  ),
  C(
    "Fruits ovoid, more-or-less 4-angular in cross-section, strongly beaked",
    k("fruit_shape", "ovoid", "ovoid"),
    "fruit | shape | cross-section and beak"
  ),
  C(
    "(4--)5--8(--10) x --6 mm",
    v("fruit_length", "(4--)5--8(--10) mm"),
    "fruit | size | width printed without its lower value"
  ),
  C("glabrous", k("fruit_surface_hairs")),
  C("Seeds with equal cotyledons", endosperm)
)

gironniera <- taxon(
  "Gironniera",
  "genus",
  P(391),
  C(
    "Shrubs to large trees, very rarely buttressed",
    k("plant_growth_form", "shrubs trees", "shrub tree"),
    buttress("very rarely")
  ),
  C(
    "Bark smooth to finely fissured, grey-brown, often rugose with pustular lenticels",
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    k("bark_colour"),
    bark_lenticels
  ),
  C(
    "inner bark usually pinkish, fibrous inwards, granular outwards",
    inner_bark
  ),
  C("Sapwood hard, pale fawn", "sapwood | colour"),
  C(
    "Young parts densely or sparsely covered with golden yellow or yellowish brown indumentum",
    young_parts
  ),
  C(
    "Stipules basally attached, overlapping and completely enclosing the ellipsoid- cylindrical terminal buds, after falling leaving distinct circular scars around the nodes",
    "stipules | attachment"
  ),
  C(
    "Leaves pinnately veined, lateral veins parallel and regularly spaced",
    "leaf | venation"
  ),
  C(
    "Inflorescences male or female, very rarely mixed, axillary or borne on older, leafless twigs, 1--many-flowered, paniculate, racemose or thyrsoid",
    k(
      "inflorescence_type",
      "axillary paniculate racemose",
      "axillary panicle raceme"
    ),
    "inflorescence | sex",
    "inflorescence | position | on leafless twigs"
  ),
  C(
    "bracts caducous in male inflorescences, rather persistent in female and mixed inflorescences",
    "bracts | persistence"
  ),
  C(
    "males globular, sessile or short-stalked, perianth lobes 4--6, imbricate in buds",
    merism("4--6", male),
    "male flower | shape"
  ),
  C(
    "stamens (4-- )5(--6), glabrous or hairy, filaments subulate, inflexed",
    n("flower_fertile_stamens_count", "(4--)5(--6)", em = male),
    "filaments | shape"
  ),
  C(
    "anthers introrse, ovoid-reniform, apiculate, sub-dorsifixed",
    k("flower_anther_orientation"),
    k("flower_anther_attachment", "sub-dorsifixed", "dorsifixed"),
    "anthers | shape"
  ),
  C(
    "pistillodes present, rather well-developed or strongly rudimentary, densely covered with long whitish or silky erect hairs",
    pistillode
  ),
  C(
    "females ovoid-ellipsoid, compressed, perianth lobes 4--5, usually unequal in size, persistent, staminodes absent",
    merism("4--5", female),
    "female flower | shape",
    "perianth | persistence"
  ),
  C(
    "ovary ovoid-ellipsoid, strongly compressed, sessile, densely or sparsely appressed-hairy, glabrescent",
    "ovary | shape",
    "ovary | indumentum"
  ),
  C(
    "stigmatic arms to 1.5 cm long, curled in bud, later spreading, rather persistent; ovules anatropous",
    v("flower_stigma_length", "to 1.5 cm", em = female),
    "stigma | shape"
  ),
  C(
    "Fruit a drupe, compressed ovoid-globose, lens- shaped in cross-section, subtended by persistent perianth lobes",
    k("fruit_type"),
    k("fruit_shape", "ovoid globose", "ovoid globoid"),
    "fruit | shape | cross-section"
  ),
  C(
    "exocarp thin, strongly adnate to the hard and persistent endocarp",
    "fruit | texture | fruit wall layers"
  ),
  C(
    "Seeds mostly sterile; testa membranous, several-celled thick; endosperm absent; cotyledons fleshy, narrow, equal, curved",
    endosperm
  ),
  S("Ecology"),
  C(
    "Flowering and fruiting throughout the year",
    all_year("flowering_time"),
    all_year("fruiting_time")
  ),
  C("Pollination is most likely by wind", "flower | pollination | hedged"),
  C(
    "The drupes which turn bright yellow or orange when ripe are mostly sterile, and dispersed by frugivorous birds",
    k("fruit_colour", "yellow orange", "yellow orange", note = ripe),
    bird
  )
)

nervosa <- taxon(
  "Gironniera nervosa",
  "species",
  region = region,
  P(392),
  C(
    "Medium-sized to large tree to 40 m tall, 60 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 40 m"),
    dbh("to 60 cm")
  ),
  C("buttresses sometimes present", buttress("sometimes")),
  C(
    "Bark smooth or finely fissured, grey-green to dark grey-brown, often hoop-marked and lenticellate",
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    k("bark_colour"),
    bark_lenticels
  ),
  C("inner bark pale yellow", inner_bark),
  C(
    "Young twigs, stipules, terminal buds, petioles, inflorescences and fruits densely covered with long or short silky, soft, erect or appressed, yellowish-brown hairs",
    young_parts
  ),
  C(
    "Terminal buds ovoid-ellipsoid or conical 1--3 x 0.2--0.6 cm",
    lw("bud", "1--3 x 0.2--0.6 cm", "leaf bud"),
    "leaf bud | shape"
  ),
  C(
    "Stipules 1.5--3.5 x 0.25--0.5 cm",
    lw("leaf_stipule", "1.5--3.5 x 0.25--0.5 cm")
  ),
  C(
    "Leaves thick-coriaceous, rigid",
    k("leaf_constitution", "coriaceous", "coriaceous")
  ),
  C(
    "upper surface glabrous except for the midrib and lateral veins, lower surface densely covered with long, yellowish brown, soft, silky, slender hairs",
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C(
    "elliptic-lanceolate to elliptic-oblong, (6--)10--20(--29) x (2.5--)4--10(-- 13) cm",
    k(
      "leaf_shape",
      "elliptic lanceolate oblong",
      "elliptical lanceolate oblong"
    ),
    lw("leaf", "(6--)10--20(--29) x (2.5--)4--10(--13) cm")
  ),
  C(
    "broadest at the middle, length 2--3 times the width",
    ratio("2--3"),
    widest
  ),
  C(
    "base rounded, subcordate, or attenuate, often asymmetric",
    k(
      "leaf_base_shape",
      "rounded subcordate attenuate",
      "rounded cordate attenuate"
    ),
    k("leaf_base_shape", "asymmetric", "oblique", q = "often")
  ),
  C(
    "margin entire and recurved or rarely distantly serrulate in the upper half",
    k("leaf_margin", "entire", "entire", q = "usually"),
    k("leaf_margin", "serrulate", "toothed_serrate", q = "rarely"),
    k("leaf_margin_posture", "recurved", "revolute")
  ),
  C(
    "apex rounded-acute or acuminate",
    k(
      "leaf_apex_shape",
      "rounded acute acuminate",
      "rounded acute acuminate"
    )
  ),
  C(
    "midrib and lateral veins strongly raised beneath, flattish or impressed above",
    relief
  ),
  C(
    "lateral veins (10--)12--16(--18) pairs, adjacent veins 5--8 mm apart, straight and parallel for the most part, arching but not joining near the margin",
    veins
  ),
  C(
    "intercostal veins densely scalariform or subscalariform, distinctly raised beneath, obscure to faintly visible above",
    intercostal
  ),
  C(
    "petioles (3--)5--10(--15) mm long, 1--2(--3) mm thick, terete, subterete or flat on the upper side near the base",
    v("petiole_length", "(3--)5--10(--15) mm"),
    v("petiole_width", "1--2(--3) mm"),
    "petiole | shape | terete or flat above"
  ),
  C(
    "Inflorescences male or female, axillary, borne on separate twigs",
    k("inflorescence_type", "axillary", "axillary"),
    "inflorescence | sex"
  ),
  C(
    "bracts ovate-acute, 1--2 x 0.5--1 mm",
    lw("flower_bract", "1--2 x 0.5--1 mm"),
    "bracts | shape"
  ),
  C(
    "male inflorescences slender, lax, pendent, much-branched panicles of 5--10-flowered, condensed cyme-like clusters, 7--8 cm long, up to 100-flowered",
    k("inflorescence_type", "panicles", "panicle", em = male_inf),
    v("inflorescence_length", "7--8 cm", em = male_inf),
    n("flowers_per_inflorescence", "to 100", em = male_inf),
    "male inflorescence | arrangement | clusters"
  ),
  C(
    "female inflorescences unbranched or branched panicles, 2.5--6 cm long, (2--)5--20(--25)-flowered",
    k("inflorescence_type", "panicles", "panicle", em = female_inf),
    v("inflorescence_length", "2.5--6 cm", em = female_inf),
    n("flowers_per_inflorescence", "(2--)5--20(--25)", em = female_inf)
  ),
  C(
    "males 1--2 mm diameter, sessile or short-stalked",
    v("flower_diameter", "1--2 mm", em = male)
  ),
  C(
    "perianth lobes broadly ovate-acute, (1--)1.5--2 x 1--1.5 mm, densely short, appressed-hairy outside",
    perianth("(1--)1.5--2 x 1--1.5 mm", male),
    "perianth | shape",
    "perianth | indumentum"
  ),
  C(
    "stamens (4--)5(--6), sparsely covered with short, appressed hairs",
    n("flower_fertile_stamens_count", "(4--)5(--6)", em = male),
    "stamens | indumentum"
  ),
  C(
    "filaments 1--1.5 mm long",
    v("flower_filament_length", "1--1.5 mm", em = male)
  ),
  C(
    "anthers ovoid-reniform, 0.5--1 mm diameter, glabrous or hairy",
    anther_diameter,
    "anthers | shape",
    "anthers | indumentum"
  ),
  C("pistillodes strongly rudimentary", pistillode),
  C(
    "females sessile or short-stalked, 2-- 3 x 1.5--2 mm",
    v("flower_length", "2--3 mm", em = female),
    female_width
  ),
  C(
    "perianth lobes narrowly ovate-acute, 1.5--2 x 1 mm, densely appressed short-hairy outside",
    perianth("1.5--2 x 1 mm", female),
    "perianth | shape",
    "perianth | indumentum"
  ),
  C(
    "ovary densely appressed-hairy, 1.5--3 x 1--2 mm",
    lw("flower_ovary", "1.5--3 x 1--2 mm", female),
    "ovary | indumentum"
  ),
  C(
    "stigmatic arms 5--10 mm long",
    v("flower_stigma_length", "5--10 mm", em = female)
  ),
  C(
    "Fruits subglobose or ovoid, dull orange",
    k("fruit_shape", "subglobose ovoid", "globoid ovoid"),
    k(
      "fruit_colour",
      "orange",
      "orange",
      note = "Only colour printed; ripeness not stated."
    )
  ),
  C(
    "5--10 x 3--6 mm, 3--5 mm thick, short-beaked",
    lw("fruit", "5--10 x 3--6 mm"),
    v("fruit_height", "3--5 mm"),
    "fruit | shape | beak"
  )
)

parvifolia <- taxon(
  "Gironniera parvifolia",
  "species",
  region = region,
  P(393),
  C(
    "Small to medium-sized tree to 20 m tall, 20 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 20 m"),
    dbh("to 20 cm")
  ),
  C(
    "Bark smooth to finely fissured, lenticellate, grey-green or grey-brown",
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    k("bark_colour"),
    bark_lenticels
  ),
  C("inner bark pale yellow or pinkish", inner_bark),
  C(
    "Terminal buds (5--)8--15(--18) x 1--3 mm",
    lw("bud", "(5--)8--15(--18) x 1--3 mm", "leaf bud")
  ),
  C(
    "Stipules linear-acute, (6--)8--20(--23) x 2--5 mm",
    lw("leaf_stipule", "(6--)8--20(--23) x 2--5 mm"),
    "stipules | shape"
  ),
  C(
    "Leaves chartaceous to thin-coriaceous",
    k(
      "leaf_constitution",
      "chartaceous coriaceous",
      "chartaceous coriaceous"
    )
  ),
  C(
    "glabrous or rarely sparsely appressed-hairy",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", q = "usually"),
    k("leaf_hairs_adult_leaves", "hairy", "hairy", q = "rarely")
  ),
  C(
    "elliptic-lanceolate, very rarely elliptic-obovate, (4--)7--15(--19) x (1.5-- )3--5(--6) cm",
    k(
      "leaf_shape",
      "elliptic lanceolate",
      "elliptical lanceolate",
      q = "usually"
    ),
    k(
      "leaf_shape",
      "elliptic obovate",
      "elliptical obovate",
      q = "very rarely"
    ),
    lw("leaf", "(4--)7--15(--19) x (1.5--)3--5(--6) cm")
  ),
  C(
    "length 3--3.5 times the width, broadest at or above the middle",
    ratio("3--3.5"),
    widest
  ),
  C(
    "base attenuate or rounded, more or less symmetric",
    k("leaf_base_shape", "attenuate rounded", "attenuate rounded")
  ),
  C(
    "margin entire or sometimes minutely and distantly serrulate in the upper half especially in young specimens",
    k("leaf_margin", "entire", "entire", q = "usually"),
    k("leaf_margin", "serrulate", "toothed_serrate", q = "sometimes")
  ),
  C(
    "apex attenuate-acute or rounded-acuminate, acumen to 2.5 cm",
    k(
      "leaf_apex_shape",
      "acute rounded acuminate",
      "acute rounded acuminate"
    ),
    "leaf | size | acumen"
  ),
  C(
    "midrib and lateral veins slightly raised beneath, flattish above",
    relief
  ),
  C(
    "lateral veins (4--)6--8(--10) pairs, adjacent veins 7--10 mm apart, subparallel for the most part and forming an angle of up to 60o with the midrib, arching and joining along the margin" |>
      str_replace("60o", "60\u00ba"),
    veins,
    "lateral veins | angle | upper bound only"
  ),
  C(
    "intercostal veins densely finely tessellate, visible beneath, obscure above",
    intercostal
  ),
  C(
    "petioles (4--)5--7(--10) mm long, 1--3 mm thick, adaxially grooved, sparsely appressed- pubescent, glabrescent",
    v("petiole_length", "(4--)5--7(--10) mm"),
    v("petiole_width", "1--3 mm"),
    "petiole | shape | grooved",
    "petiole | indumentum"
  ),
  C(
    "Inflorescences male or female, axillary, borne on separate twigs",
    k("inflorescence_type", "axillary", "axillary"),
    "inflorescence | sex"
  ),
  C(
    "including bracts sparsely appressed-pubescent, glabrescent",
    "inflorescence | indumentum"
  ),
  C(
    "bracts ovate-acute, membranous, c. 1 x 0.5 mm",
    lw("flower_bract", "c. 1 x 0.5 mm"),
    "bracts | shape"
  ),
  C(
    "male inflorescence a slender, pendulous, unbranched or little-branched raceme, 10 --30-flowered",
    k("inflorescence_type", "raceme", "raceme", em = male_inf),
    n("flowers_per_inflorescence", "10--30", em = male_inf)
  ),
  C(
    "axes 5--8 cm long, 0.3--0.7 mm thick",
    v(
      "inflorescence_length",
      "5--8 cm",
      em = male_inf,
      note = "Length of the axis."
    ),
    "male inflorescence | size | axis thickness"
  ),
  C(
    "female inflorescence a slender, 1--3(--5)-flowered raceme, 4 --10 cm long, axes 0.2--0.3 mm thick",
    k("inflorescence_type", "raceme", "raceme", em = female_inf),
    n("flowers_per_inflorescence", "1--3(--5)", em = female_inf),
    v("inflorescence_length", "4--10 cm", em = female_inf),
    "female inflorescence | size | axis thickness"
  ),
  C(
    "males solitary or in clusters of 3--5 along the axes, short-stalked or sessile, 1--3 mm diameter",
    v("flower_diameter", "1--3 mm", em = male),
    "male flower | arrangement"
  ),
  C(
    "perianth lobes broadly ovate, 1--2.5 x 1--2 mm",
    perianth("1--2.5 x 1--2 mm", male),
    "perianth | shape"
  ),
  C(
    "stamens (4--)5(--6), filaments 1--1.5 mm long",
    n("flower_fertile_stamens_count", "(4--)5(--6)", em = male),
    v("flower_filament_length", "1--1.5 mm", em = male)
  ),
  C(
    "anthers ovoid-reniform, 0.7--1 mm diameter, glabrous",
    anther_diameter,
    "anthers | shape"
  ),
  C(
    "pistillodes strongly rudimentary or cylindrical, to 0.5 mm across, densely covered with long, yellowish white wavy hairs",
    pistillode
  ),
  C(
    "females 2--3 x 2 mm, short-stalked",
    v("flower_length", "2--3 mm", em = female),
    female_width
  ),
  C(
    "perianth lobes mostly 4, 1.5--2.5 x 1--2 mm",
    n("flower_perianth_merism", "4", em = female, q = "mostly"),
    perianth("1.5--2.5 x 1--2 mm", female)
  ),
  C(
    "ovary sparsely appressed-pubescent, 2--3 x 2 mm",
    lw("flower_ovary", "2--3 x 2 mm", female),
    "ovary | indumentum"
  ),
  C(
    "stigmatic arms to 1.5 mm long",
    v("flower_stigma_length", "to 1.5 mm", em = female)
  ),
  C(
    "Fruits 7--8 x 5--6 mm, 3--4 mm thick",
    lw("fruit", "7--8 x 5--6 mm"),
    v("fruit_height", "3--4 mm")
  ),
  P(394),
  C("ripening orange", k("fruit_colour", note = ripe)),
  C(
    "sparsely appressed-pubescent, glabrescent; beak 5--10 mm long",
    "fruit | indumentum | glabrescent",
    "fruit | size | beak"
  )
)

subaequalis <- taxon(
  "Gironniera subaequalis",
  "species",
  region = region,
  P(394),
  C(
    "Small to large tree to 40 m tall, 60 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 40 m"),
    dbh("to 60 cm")
  ),
  C(
    "buttresses up to 1.5 m high",
    buttress(),
    "bole | size | buttress"
  ),
  C(
    "Bark smooth to finely fissured, pustular or lenticellate, grey brown",
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    k("bark_colour"),
    bark_lenticels
  ),
  C(
    "inner bark granular outwards, fibrous inwards, yellow- brown",
    inner_bark
  ),
  C("Sapwood pale yellow", "sapwood | colour"),
  C(
    "Young twigs, stipules, petioles, and inflorescences sparsely appressed- hairy, glabrescent",
    young_parts
  ),
  C(
    "Terminal buds ellipsoid, 2--3 x 0.25--0.5 cm, densely appressed, yellowish pubescent",
    lw("bud", "2--3 x 0.25--0.5 cm", "leaf bud"),
    "leaf bud | shape",
    "leaf bud | indumentum"
  ),
  C(
    "Stipules linear-lanceolate, 1.5--2.5 x 0.25--0.5 cm",
    lw("leaf_stipule", "1.5--2.5 x 0.25--0.5 cm"),
    "stipules | shape"
  ),
  C(
    "Leaves thick-coriaceous",
    k("leaf_constitution", "coriaceous", "coriaceous")
  ),
  C(
    "except for midrib and lateral veins glabrous",
    "leaf | indumentum | scored from the vein clause"
  ),
  C(
    "broadly ovate-elliptic to elliptic-oblong, (6--) 10--20(--27) x (3--)5-- 9(--13) cm",
    k(
      "leaf_shape",
      "broadly_ovate elliptic oblong",
      "widely_ovate elliptical oblong"
    ),
    lw("leaf", "(6--)10--20(--27) x (3--)5--9(--13) cm")
  ),
  C(
    "length 2 --2.5 times the width, broadest below or at the middle",
    ratio("2--2.5"),
    widest
  ),
  C(
    "base attenuate or rounded, more or less asymmetric",
    k("leaf_base_shape", "attenuate rounded", "attenuate rounded"),
    "leaf | shape | base symmetry hedged"
  ),
  C(
    "margin entire or occasionally (especially when young) distantly serrulate in the upper half",
    k("leaf_margin", "entire", "entire", q = "usually"),
    k("leaf_margin", "serrulate", "toothed_serrate", q = "occasionally")
  ),
  C(
    "apex rounded or attenuate-acute",
    k("leaf_apex_shape", "rounded acute", "rounded acute")
  ),
  C(
    "midrib and lateral veins prominent beneath, flattish above, sparsely yellowish-brown, appressed short-hairy or glabrous beneath",
    k("leaf_hairs_adult_leaves", "hairy glabrous", "hairy glabrous"),
    relief
  ),
  C(
    "lateral veins (5--) 6--8 (-- 10) pairs, adjacent veins 10 -- 15 mm apart, arching and joining along the margin",
    veins
  ),
  C(
    "intercostal veins laxly subscalariform, clearly visible beneath, flattish and faintly visible or obscure above",
    intercostal
  ),
  C(
    "petioles (5-) 10--15 (--26) mm long, 1--3 (--5) mm thick, terete or adaxially flat near the base",
    v("petiole_length", "(5--)10--15(--26) mm"),
    v("petiole_width", "1--3(--5) mm"),
    "petiole | shape | terete or flat above"
  ),
  C(
    "Inflorescences male or female, axillary, borne on separate or rarely on the same twigs",
    k("inflorescence_type", "axillary", "axillary"),
    "inflorescence | sex"
  ),
  C(
    "including bracts sparsely to densely yellowish-brown, appressed short-hairy, glabrescent",
    "inflorescence | indumentum"
  ),
  C(
    "bracts ovate-acute, 1 -- 2 x 0.5 -- 1 mm",
    lw("flower_bract", "1--2 x 0.5--1 mm"),
    "bracts | shape"
  ),
  C(
    "male inflorescences pendent, little-branched panicles, 40 -- 100-flowered, axes 3--8 cm long, 0.5 -- 1 mm thick",
    k("inflorescence_type", "panicles", "panicle", em = male_inf),
    n("flowers_per_inflorescence", "40--100", em = male_inf),
    v(
      "inflorescence_length",
      "3--8 cm",
      em = male_inf,
      note = "Length of the axis."
    ),
    "male inflorescence | size | axis thickness"
  ),
  C(
    "female inflorescences racemose or more commonly paniculate (branched), axes 3 -- 6 cm long, 1 --1.5 mm thick, (2--)5 -- 10(--15)-flowered",
    k(
      "inflorescence_type",
      "racemose paniculate",
      "raceme panicle",
      em = female_inf
    ),
    n("flowers_per_inflorescence", "(2--)5--10(--15)", em = female_inf),
    v(
      "inflorescence_length",
      "3--6 cm",
      em = female_inf,
      note = "Length of the axis."
    ),
    "female inflorescence | size | axis thickness"
  ),
  C(
    "males 1.5 -- 2.5 mm diameter, sessile or short- stalked, solitary along the axes or in clusters of 3 --5 on short, condensed secondary branches of the panicle",
    v("flower_diameter", "1.5--2.5 mm", em = male),
    "male flower | arrangement"
  ),
  C(
    "perianth lobes sparsely appressed short-hairy, glabrescent, broadly ovate-rounded, 2--2.5 x 1-- 2 mm",
    perianth("2--2.5 x 1--2 mm", male),
    "perianth | shape",
    "perianth | indumentum"
  ),
  C(
    "stamens 5, filaments 1--2 mm long",
    n("flower_fertile_stamens_count", "5", em = male),
    v("flower_filament_length", "1--2 mm", em = male)
  ),
  C(
    "anthers ovoid-subreniform, c. 1 mm long",
    v("flower_anther_length", "c. 1 mm", em = male),
    "anthers | shape"
  ),
  P(396),
  C(
    "pistillodes cylindrical, to 1 mm long, or strongly rudimentary, densely covered with long, yellowish, wavy or erect hairs",
    pistillode
  ),
  C(
    "females solitary and short-stalked along the axes, 2--4 x mm",
    v("flower_length", "2--4 mm", em = female),
    "female flower | size | width missing in print"
  ),
  C(
    "perianth lobes broadly ovate-acute, 1.5--2 x 1--1.5 mm, sparsely appressed-pubescent outside",
    perianth("1.5--2 x 1--1.5 mm", female),
    "perianth | shape",
    "perianth | indumentum"
  ),
  C(
    "ovary 2--3 x 2 mm, densely appressed-pubescent, glabrescent",
    lw("flower_ovary", "2--3 x 2 mm", female),
    "ovary | indumentum"
  ),
  C(
    "stigmatic arms to 2 cm long",
    v("flower_stigma_length", "to 2 cm", em = female)
  ),
  C(
    "Fruits 10--12 x 8--9 mm, 5--6 mm thick",
    lw("fruit", "10--12 x 8--9 mm"),
    v("fruit_height", "5--6 mm")
  ),
  C(
    "sparsely appressed-pubescent, glabrescent; beak 2--5 mm long",
    "fruit | indumentum | glabrescent",
    "fruit | size | beak"
  ),
  C(
    "ripening yellow-orange",
    k("fruit_colour", "yellow orange", "yellow orange", note = ripe)
  ),
  S("Ecology"),
  C(
    "Flowering and fruiting throughout the year",
    all_year("flowering_time"),
    all_year("fruiting_time")
  )
)

trema <- taxon(
  "Trema",
  "genus",
  P(396),
  C(
    "Trees or shrubs, often buttressed and with spreading and drooping branches",
    k("plant_growth_form", "trees shrubs", "tree shrub"),
    buttress("often"),
    "branches | arrangement"
  ),
  C(
    "Stipules basally attached, overlapping but free, caducous",
    "stipules | attachment",
    "stipules | persistence"
  ),
  C("Leaves pinnately veined and 3-veined at base", "leaf | venation"),
  C(
    "Inflorescences axillary, paniculate or thyrsoid, many-flowered, condensed or lax",
    k(
      "inflorescence_type",
      "axillary paniculate",
      "axillary panicle"
    ),
    "inflorescence | count | flowers"
  ),
  C(
    "male, female or mixed (with structurally bisexual but functionally male and female flowers in the same inflorescence), variously densely pubescent",
    "inflorescence | sex",
    "inflorescence | indumentum"
  ),
  C("bracts caducous", "bracts | persistence"),
  C(
    "males globose, perianth lobes (4--)5, induplicate- valvate in bud",
    merism("(4--)5", male),
    "male flower | shape",
    "perianth | arrangement | aestivation"
  ),
  C(
    "anthers dorsifixed, introrse",
    k("flower_anther_attachment"),
    k("flower_anther_orientation")
  ),
  C("pistillodes present, hirsute", pistillode),
  C(
    "females ovoid, perianth lobes (4--)5, glabrous or sparsely short-hairy, staminodes rarely present",
    merism("(4--)5", female),
    "female flower | shape",
    "perianth | indumentum",
    "staminodes | presence"
  ),
  C(
    "ovary ovoid, glabrous, slightly compressed, sessile, style short, ovules anatropous or hemi-anatropous",
    "ovary | shape",
    "ovary | indumentum",
    "style | size"
  ),
  C(
    "Fruit a drupe, compressed, lens-shaped in cross-section",
    k("fruit_type"),
    "fruit | shape | cross-section"
  ),
  C(
    "exocarp fleshy and fibrous; endocarp stony and very hard, pitted",
    "fruit | texture | fruit wall layers"
  ),
  C(
    "Seeds with scanty or copious endosperm; cotyledons equal, curved",
    endosperm
  ),
  S("Ecology"),
  P(397),
  C(
    "Flowering and fruiting prolifically throughout the year",
    all_year("flowering_time"),
    all_year("fruiting_time")
  ),
  C(
    "Pollination is by wind or insects",
    k("pollination_syndrome", "wind insects", "wind insect")
  ),
  C(
    "The fruits, which turn orange, red or black when ripe, are dispersed by frugivorous birds, especially bulbuls",
    k(
      "fruit_colour",
      "orange red black",
      "orange red black",
      note = ripe
    ),
    bird
  )
)

angustifolia <- taxon(
  "Trema angustifolia",
  "species",
  region = region,
  P(398),
  C(
    "Small tree to 7 m tall, 15 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 7 m"),
    dbh("to 15 cm")
  ),
  C("Bark smooth, grey-brown", k("bark_texture"), k("bark_colour")),
  C("inner bark greenish", inner_bark),
  C(
    "Twigs slender, spreading and drooping, densely covered with rufous, multicellular glandular hairs and glaucous short and matted simple hairs, subglabrescent",
    "twigs | shape",
    glabrescent
  ),
  C(
    "Stipules linear-lanceolate, 1--2(--3) x 1 mm",
    lw("leaf_stipule", "1--2(--3) x 1 mm"),
    "stipules | shape"
  ),
  C(
    "Leaves chartaceous to thin-coriaceous",
    k(
      "leaf_constitution",
      "chartaceous coriaceous",
      "chartaceous coriaceous"
    )
  ),
  C(
    "discolorous, upper surface strongly scabrate, dark chocolate-brown to blackish-brown",
    "leaf | colour | discolorous",
    "leaf | surface | scabrate"
  ),
  C(
    "lower surface densely rough tomentose with short, matted, rufous to glaucous simple and multicellular glandular hairs",
    k("leaf_hairs_adult_leaves", "tomentose", "hairy")
  ),
  C(
    "narrowly ovate-lanceolate to lanceolate, (3--)4--6(--8) x (1--)2--3(--4) cm",
    k(
      "leaf_shape",
      "narrowly_ovate lanceolate",
      "narrowly_ovate lanceolate"
    ),
    lw("leaf", "(3--)4--6(--8) x (1--)2--3(--4) cm")
  ),
  C(
    "length 3--3.5 times the width, broadest below or at the middle",
    ratio("3--3.5"),
    widest
  ),
  C(
    "base symmetric, rounded to attenuate",
    k("leaf_base_shape", "rounded attenuate", "rounded attenuate")
  ),
  C("margin finely serrate throughout", k("leaf_margin")),
  C(
    "apex acute to acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "midrib and lateral veins slightly raised beneath, impressed above",
    relief
  ),
  C("lateral veins 3--5 pairs, straight, ascending", veins),
  C(
    "intercostal veins fine, subscalariform to tessellate, obscure above, faintly visible beneath",
    intercostal
  ),
  C(
    "petioles (2--)3--6(--8) long, 0.5--1 mm thick, densely short-hairy",
    v(
      "petiole_length",
      "(2--)3--6(--8) mm",
      note = no_unit
    ),
    v("petiole_width", "0.5--1 mm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescences male or mixed, rufous tomentose, much-branched, (5-- )10--15(--30)-flowered, axillary, very condensed, shorter than or as long as the petioles",
    k("inflorescence_type", "axillary", "axillary"),
    n("flowers_per_inflorescence", "(5--)10--15(--30)"),
    "inflorescence | sex",
    "inflorescence | indumentum"
  ),
  C(
    "bracts narrowly ovate-acute, 0.5--1 x 0.25--0.5 mm",
    lw("flower_bract", "0.5--1 x 0.25--0.5 mm"),
    "bracts | shape"
  ),
  C(
    "males 1--2 mm diameter, perianth lobes 5, subelliptic, (0.75--)1--1.5 x 1 mm",
    v("flower_diameter", "1--2 mm", em = male),
    merism("5", male),
    perianth("(0.75--)1--1.5 x 1 mm", male),
    "perianth | shape"
  ),
  C(
    "filaments to 1 mm long",
    v("flower_filament_length", "to 1 mm", em = male)
  ),
  C(
    "pistillodes obovoid-ellipsoid, 0.75--1 x 0.5 mm, strongly compressed",
    pistillode
  ),
  C(
    "females c. 2 x 1 mm, perianth lobes 5, narrowly lanceolate, acute, 0.5-- 1 x 0.25--0.5 mm",
    v("flower_length", "c. 2 mm", em = female),
    merism("5", female),
    perianth("0.5--1 x 0.25--0.5 mm", female),
    female_width,
    "perianth | shape"
  ),
  C("staminodes absent", "staminodes | presence"),
  C(
    "ovary 1--2 x 1 mm",
    lw("flower_ovary", "1--2 x 1 mm", female)
  ),
  C(
    "stigmatic arms c. 0.5--1 mm long, incurved or spreading",
    v("flower_stigma_length", "0.5--1 mm", em = female)
  ),
  C(
    "Fruits subglobose, 1.5--2 mm across",
    k("fruit_shape"),
    v("fruit_width", "1.5--2 mm")
  ),
  C(
    "turning to orange or red when ripe",
    k("fruit_colour", note = ripe)
  ),
  C("Seeds with copious endosperm", endosperm)
)

cannabina <- taxon(
  "Trema cannabina",
  "species",
  region = region,
  P(399),
  C(
    "Shrub or much-branched treelet to 6 m tall, 10 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 6 m"),
    dbh("to 10 cm")
  ),
  C(
    "Bark smooth, grey-brown, lenticellate",
    k("bark_texture"),
    k("bark_colour"),
    bark_lenticels
  ),
  C(
    "Twigs slender, spreading, often drooping, sparsely covered with short, appressed silvery hairs, glabrescent",
    "twigs | shape",
    glabrescent
  ),
  C(
    "Stipules linear-lanceolate, 5--7 x 1--2 mm",
    lw("leaf_stipule", "5--7 x 1--2 mm"),
    "stipules | shape"
  ),
  C(
    "Leaves chartaceous to thin-coriaceous",
    k(
      "leaf_constitution",
      "chartaceous coriaceous",
      "chartaceous coriaceous"
    )
  ),
  C(
    "upper surface glabrous and scabrate, lower surface glabrous or occasionally sparsely appressed hairy on the midrib and veins",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", q = "usually"),
    k("leaf_hairs_adult_leaves", "hairy", "hairy", q = "occasionally"),
    "leaf | surface | scabrate"
  ),
  C(
    "narrowly to broadly ovate or elliptic-lanceolate, (3--)5--10(--13) x (1.5--)2--4(-- 5.5) cm",
    k(
      "leaf_shape",
      "narrowly_ovate broadly_ovate elliptic lanceolate",
      "narrowly_ovate widely_ovate elliptical lanceolate"
    ),
    lw("leaf", "(3--)5--10(--13) x (1.5--)2--4(--5.5) cm")
  ),
  C(
    "length 2--3(--4) times the width, broadest below or at the middle",
    ratio("2--3(--4)"),
    widest
  ),
  C(
    "base rounded to attenuate, very rarely subcordate, mostly symmetric",
    k(
      "leaf_base_shape",
      "rounded attenuate",
      "rounded attenuate",
      q = "usually"
    ),
    k("leaf_base_shape", "subcordate", "cordate", q = "very rarely")
  ),
  C(
    "margin serrulate to denticulate for its entire length",
    k(
      "leaf_margin",
      "serrulate denticulate",
      "toothed_serrate toothed_dentate"
    )
  ),
  C(
    "apex acute to caudate with a sharp tip",
    k("leaf_apex_shape", "acute", "acute"),
    "leaf | shape | apex caudate has no level"
  ),
  C(
    "midrib and lateral veins slightly raised beneath, impressed above",
    relief
  ),
  C(
    "lateral veins (2--)3--4(--5) pairs, subparallel for the most part and arching towards margin",
    veins
  ),
  C(
    "intercostal veins fine, subscalariform, obscure to visible beneath",
    intercostal
  ),
  C(
    "petioles (7--)8--12(--15) long, 1--2 mm thick, glabrescent",
    v(
      "petiole_length",
      "(7--)8--12(--15) mm",
      note = no_unit
    ),
    v("petiole_width", "1--2 mm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescences male or mixed; axes slender, less than 1 mm thick, (5--)10--15(--20)- flowered, at anthesis lax, 1--2.5 cm long, sparsely greyish appressed-hairy",
    n("flowers_per_inflorescence", "(5--)10--15(--20)"),
    v("inflorescence_length", "1--2.5 cm"),
    "inflorescence | sex",
    "inflorescence | indumentum"
  ),
  C(
    "bracts ovate-acute, 2--3 x 1 mm",
    lw("flower_bract", "2--3 x 1 mm"),
    "bracts | shape"
  ),
  C(
    "males 1--2 mm diameter, sparsely hairy outside, glabrescent",
    v("flower_diameter", "1--2 mm", em = male),
    "perianth | indumentum"
  ),
  C(
    "perianth lobes (4--)5, membranous, oblong-lanceolate, c. 1--1.5 x 0.5--1 mm",
    merism("(4--)5", male),
    perianth("1--1.5 x 0.5--1 mm", male),
    "perianth | shape"
  ),
  C(
    "filaments c. 1 mm long",
    v("flower_filament_length", "c. 1 mm", em = male)
  ),
  C(
    "anthers c. 0.5--1 x 0.5 mm",
    v("flower_anther_length", "0.5--1 mm", em = male)
  ),
  C(
    "pistillodes obovoid, compressed, 0.5--1 x 0.5 mm",
    pistillode
  ),
  C(
    "females 1.5--2 x 1--1.5 mm",
    v("flower_length", "1.5--2 mm", em = female),
    female_width
  ),
  C(
    "perianth lobes mostly 5, membranous, glabrous, ovate-acute, 1--1.5 x 0.5 mm",
    n("flower_perianth_merism", "5", em = female, q = "mostly"),
    perianth("1--1.5 x 0.5 mm", female),
    "perianth | shape"
  ),
  C("staminodes absent", "staminodes | presence"),
  C(
    "ovary 0.5--1 x 0.5 mm",
    lw("flower_ovary", "0.5--1 x 0.5 mm", female)
  ),
  C("stigmatic arms spreading or incurved", "stigma | shape"),
  C(
    "Fruits ovoid, 2--3 x 2 mm",
    k("fruit_shape"),
    lw("fruit", "2--3 x 2 mm")
  ),
  C(
    "turning to deep-orange or red when ripe",
    k("fruit_colour", "orange red", "orange red", note = ripe)
  ),
  C("Seeds with copious endosperm", endosperm)
)

orientalis <- taxon(
  "Trema orientalis",
  "species",
  region = region,
  P(400),
  C(
    "Small to large tree to 36 m tall, 90 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 36 m"),
    dbh("to 90 cm")
  ),
  C(
    "buttresses, if present, to 2 m high",
    buttress("sometimes"),
    "bole | size | buttress"
  ),
  C(
    "Bark smooth to finely fissured, lenticellate, grey-brown or whitish grey",
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    k("bark_colour"),
    bark_lenticels
  ),
  C("inner bark greenish to reddish-brown", inner_bark),
  C(
    "Twigs, stipules, petioles, and inflorescences densely tomentose with appressed and matted or erect silvery simple hairs and short multicellular glandular hairs",
    young_parts
  ),
  C(
    "Stipules linear-lanceolate to ovate-acute, 2--6 x 1-- 2 mm",
    lw("leaf_stipule", "2--6 x 1--2 mm"),
    "stipules | shape"
  ),
  C(
    "Leaves thick-coriaceous, or rarely thin-coriaceous, often rigid and brittle",
    k("leaf_constitution", "coriaceous", "coriaceous")
  ),
  C(
    "usually discolorous, upper surface dull grey-brown or grey-green (in dried specimens)",
    "leaf | colour | discolorous",
    "leaf | colour | dried state"
  ),
  C(
    "scabrate and sparsely covered with bulbous-based simple hairs, lower surface densely tomentose with a combination of silvery, glaucous or grey-brown, long appressed simple hairs and shorter crowded multicellular glandular or crisped hairs which completely cover the lamina surface",
    k("leaf_hairs_adult_leaves", "tomentose", "hairy"),
    "leaf | surface | scabrate"
  ),
  C(
    "ovate, ovate-lanceolate to narrowly elliptic- lanceolate, (6--)10--15(--20) x (1.5--)4--7(--10) cm",
    k(
      "leaf_shape",
      "ovate lanceolate narrowly_elliptic",
      "ovate lanceolate narrowly_elliptical"
    ),
    lw("leaf", "(6--)10--15(--20) x (1.5--)4--7(--10) cm")
  ),
  C(
    "length (2--)3--4(--5.5) times the width, broadest at or mostly below the middle",
    ratio("(2--)3--4(--5.5)"),
    widest
  ),
  C(
    "base cordate, rounded or sometimes truncate, mostly asymmetric",
    k("leaf_base_shape", "cordate rounded", "cordate rounded"),
    k("leaf_base_shape", "truncate", "truncate", q = "sometimes"),
    k("leaf_base_shape", "asymmetric", "oblique", q = "mostly")
  ),
  C(
    "margin serrate to denticulate for its entire length",
    k(
      "leaf_margin",
      "serrate denticulate",
      "toothed_serrate toothed_dentate"
    )
  ),
  C(
    "apex acute-acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "midrib and lateral veins strongly raised beneath, impressed above",
    relief
  ),
  C("lateral veins 5--8 pairs", veins),
  C(
    "intercostal veins subscalariform to tessellate, sometimes strongly raised and distinct beneath",
    intercostal
  ),
  C(
    "petioles (7--)10--15(--20) mm long, 1--2 mm thick, densely short-pubescent",
    v("petiole_length", "(7--)10--15(--20) mm"),
    v("petiole_width", "1--2 mm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescences male and female on separate twigs, much-branched panicles or thyrses, lax or condensed at anthesis, axes stout, 1--2 mm thick",
    k("inflorescence_type", "panicles", "panicle"),
    "inflorescence | sex",
    "inflorescence | size | axis thickness"
  ),
  C(
    "bracts ovate-acute, 2--3 x 1 mm",
    lw("flower_bract", "2--3 x 1 mm"),
    "bracts | shape"
  ),
  C(
    "male inflorescences 3--5 cm long, 20--100-flowered",
    v("inflorescence_length", "3--5 cm", em = male_inf),
    n("flowers_per_inflorescence", "20--100", em = male_inf)
  ),
  C(
    "female inflorescences to 4 cm long, (3--)5--15(-- 20)-flowered",
    v("inflorescence_length", "to 4 cm", em = female_inf),
    n("flowers_per_inflorescence", "(3--)5--15(--20)", em = female_inf)
  ),
  C(
    "males 1.5--2 mm diameter, perianth lobes ciliate, 1.5--2 x 1 mm",
    v("flower_diameter", "1.5--2 mm", em = male),
    perianth("1.5--2 x 1 mm", male),
    "perianth | indumentum"
  ),
  C(
    "filaments 1-- 1.5 mm",
    v("flower_filament_length", "1--1.5 mm", em = male)
  ),
  C(
    "anthers c. 1 x 0.5 mm",
    v("flower_anther_length", "c. 1 mm", em = male)
  ),
  C(
    "pistillodes obovoid-conical, compressed, 0.5--1 x 0.5 mm",
    pistillode
  ),
  C(
    "females 2-- 3 x 1--2 mm",
    v("flower_length", "2--3 mm", em = female),
    female_width
  ),
  C(
    "perianth lobes ovate-acute, 1--1.5 x 0.5 mm, ciliate and densely short-pubescent, glabrescent",
    perianth("1--1.5 x 0.5 mm", female),
    "perianth | shape",
    "perianth | indumentum"
  ),
  C("staminodes absent", "staminodes | presence"),
  C(
    "ovary ovoid-conical, c. 2 x 1 mm",
    lw("flower_ovary", "c. 2 x 1 mm", female),
    "ovary | shape"
  ),
  C(
    "stigmatic arms slender, 1--1.5 mm long, spreading",
    v("flower_stigma_length", "1--1.5 mm", em = female)
  ),
  C(
    "Fruits ovoid, 3--5 x 2--4 mm",
    k("fruit_shape"),
    lw("fruit", "3--5 x 2--4 mm")
  ),
  C(
    "turning to deep purple or black when ripe",
    k("fruit_colour", "purple black", "purple black", note = ripe)
  ),
  C("glabrous", k("fruit_surface_hairs")),
  C("stalks to 3 mm long", "fruit | size | stalk"),
  C("Seeds with scanty to copious endosperm", endosperm),
  S("Uses (genus)"),
  P(397),
  timber
)

tomentosa <- taxon(
  "Trema tomentosa",
  "species",
  region = region,
  P(402),
  C(
    "Shrub to medium-sized tree, (3-)5-15(-24) m tall, (5-)10-30(-50) cm diameter",
    k("plant_growth_form"),
    v("plant_height", "(3--)5--15(--24) m"),
    dbh("(5--)10--30(--50) cm")
  ),
  C(
    "Bark grey- brown, smooth to finely fissured, lenticellate",
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    k("bark_colour", "grey brown", "grey brown"),
    bark_lenticels
  ),
  C("inner bark yellowish green", inner_bark),
  C(
    "Young parts, inflorescences, petioles, and stipules densely and thickly tomentose with grey-brown, erect, velvety simple hairs",
    young_parts
  ),
  C(
    "Stipules linear-lanceolate, 2-6 x 1-1.5 mm",
    lw("leaf_stipule", "2--6 x 1--1.5 mm"),
    "stipules | shape"
  ),
  C(
    "Leaves thick-coriaceous, rarely thin-coriaceous, more or less concolorous",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    "leaf | colour | concolorous"
  ),
  C(
    "drying dark-chocolate brown to blackish brown",
    "leaf | colour | dried state"
  ),
  C("upper surface strongly scabrate", "leaf | surface | scabrate"),
  C(
    "lower surface densely velvety tomentose with grey-brown to glaucous simple hairs (lamina surface between hairs visible even under low magnification)",
    k("leaf_hairs_adult_leaves", "tomentose", "hairy")
  ),
  C(
    "broadly ovate to ovate-elliptic, (5-)8-15(-20) x (2-)4-7(-9) cm",
    k(
      "leaf_shape",
      "broadly_ovate ovate elliptic",
      "widely_ovate ovate elliptical"
    ),
    lw("leaf", "(5--)8--15(--20) x (2--)4--7(--9) cm")
  ),
  C(
    "length 2.5-3 times the width, broadest mostly below the middle",
    ratio("2.5--3"),
    widest
  ),
  C(
    "base cordate, subcordate, rarely rounded or truncate, mostly strongly asymmetric, rarely symmetric",
    k("leaf_base_shape", "cordate", "cordate", q = "usually"),
    k(
      "leaf_base_shape",
      "rounded truncate",
      "rounded truncate",
      q = "rarely"
    ),
    k("leaf_base_shape", "asymmetric", "oblique", q = "mostly")
  ),
  C("margin serrate throughout", k("leaf_margin")),
  C(
    "apex acute to acuminate- caudate, acumen sharp, 0.5-3 cm long",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate"),
    "leaf | size | acumen"
  ),
  C(
    "midrib and lateral veins strongly raised beneath, impressed above",
    relief
  ),
  C("lateral veins 5-6 pairs, subparallel, ascending", veins),
  C(
    "intercostal veins subscalariform to tessellate, often rather distinct beneath",
    intercostal
  ),
  C(
    "petioles 10-15 mm long, 1-2 mm thick",
    v("petiole_length", "10--15 mm"),
    v("petiole_width", "1--2 mm")
  ),
  C(
    "Inflorescences male, female, or mixed, axes 1-2 mm thick",
    "inflorescence | sex",
    "inflorescence | size | axis thickness"
  ),
  C(
    "bracts ovate-acute, c. 1 x 0.5 mm",
    lw("flower_bract", "c. 1 x 0.5 mm"),
    "bracts | shape"
  ),
  C(
    "male and mixed inflorescences 3-4.5 (-6) cm long, lax, 10-100-flowered",
    v(
      "inflorescence_length",
      "3--4.5(--6) cm",
      em = "male and mixed inflorescence"
    ),
    n(
      "flowers_per_inflorescence",
      "10--100",
      em = "male and mixed inflorescence"
    )
  ),
  C(
    "female inflorescences to 5 cm long, axes stout, 1-2 mm thick",
    v("inflorescence_length", "to 5 cm", em = female_inf),
    "female inflorescence | size | axis thickness"
  ),
  C(
    "5-15-fTowered",
    n(
      "flowers_per_inflorescence",
      "5--15",
      em = female_inf,
      note = "Text layer 'fTowered' for 'flowered'."
    )
  ),
  C(
    "males 1-2 mm diameter, perianth lobes mostly 5, elliptic, c. 1.5 x 1 mm",
    v("flower_diameter", "1--2 mm", em = male),
    n("flower_perianth_merism", "5", em = male, q = "mostly"),
    perianth("c. 1.5 x 1 mm", male),
    "perianth | shape"
  ),
  C(
    "filaments c. 1 mm long, flat, glabrous",
    v("flower_filament_length", "c. 1 mm", em = male),
    "filaments | shape"
  ),
  C(
    "anthers c. 1 x 0.5 mm",
    v("flower_anther_length", "c. 1 mm", em = male)
  ),
  C(
    "pistillodes obovoid-ellipsoid, compressed, 1-1.5 x 0.5 mm",
    pistillode
  ),
  C(
    "females c. 2 x 1 mm, perianth lobes 4-5, ovate-acute, c. 1 x 0.5 mm",
    v("flower_length", "c. 2 mm", em = female),
    merism("4--5", female),
    perianth("c. 1 x 0.5 mm", female),
    female_width,
    "perianth | shape"
  ),
  C(
    "staminodes absent or strongly rudimentary",
    "staminodes | presence"
  ),
  C(
    "ovary c. 1.5 x 0.5-1 mm",
    v("flower_ovary_length", "c. 1.5 mm", em = female),
    v("flower_ovary_width", "0.5--1 mm", em = female)
  ),
  C(
    "stigmatic arms slender, c. 1 mm long, spreading",
    v("flower_stigma_length", "c. 1 mm", em = female)
  ),
  C(
    "Fruits ovoid, c . 3 x 2 mm",
    k("fruit_shape"),
    lw("fruit", "c. 3 x 2 mm")
  ),
  C("turning to black when ripe", k("fruit_colour", note = ripe)),
  C("glabrous", k("fruit_surface_hairs")),
  C("Seeds with copious endosperm", endosperm),
  S("Uses (genus)"),
  P(397),
  timber
)

own <- bind_rows(
  family,
  aphananthe,
  cuspidata,
  celtis,
  philippensis,
  timorensis,
  gironniera,
  nervosa,
  parvifolia,
  subaequalis,
  trema,
  angustifolia,
  cannabina,
  orientalis,
  tomentosa
)
own$population_region[own$trait %in% "wood_density"] <- NA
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
# Genus Ecology statements stay at genus rank.
copied <- filter(
  copied,
  trait %notin% c("dispersers", "flowering_time", "fruiting_time")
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
