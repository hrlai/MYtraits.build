# Haron_1996: Caprifoliaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 107-117.
#
# Input:   the clauses typed below from the text layer of Caprifoliaceae.pdf
#          (inst/extdata/myflora/TFSS/); raw/section_text.csv (Distribution,
#          Ecology, ... paragraphs and key annotations, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Haron_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Haron_1996"
page_offset <- 100L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
lower <- "lower surface"
corymb <- k(
  "inflorescence_type",
  "terminal umbellate corymb",
  "terminal umbel corymb"
)
style_max <- v("flower_style_length", "to 1 mm")
petiole <- function(x) v("petiole_length", x)
peduncle <- function(x) v("inflorescence_peduncle_length", x)
lobes5 <- n("flower_perianth_merism", "5")
smooth_seed <- k("seed_surface_texture", "smooth", "smooth")
rough_seed <- k("seed_surface_texture", "rough", "rough")
grooved <- k("fruit_surface_texture", "grooved", "grooved")
ripeness <- "Only colour printed; ripeness not stated."
caudate <- "leaf | shape | cuspidate apex has no level"
midrib <- "midrib | shape"
veins <- c("lateral veins | count", "lateral veins | venation")
intercostal <- "leaf | venation | intercostal veins"
punctate <- "leaf | surface | punctate or papillose"
leaf_glands <- "leaf | glands | at the base"
young <- "young parts | indumentum"
buds <- "flower buds | shape"
calyx_tube <- "calyx | size | tube"
calyx_lobes <- "calyx lobes | shape"
stigma <- "stigma | description"
ovary <- "ovary | shape"
exserted <- "stamens | arrangement | exserted"
section_shape <- "fruit | shape | in cross-section"
inner_bark <- "inner bark | colour"
bracteoles <- "bracteoles | presence"
rays <- "inflorescence | count | primary rays"

family <- taxon(
  "Caprifoliaceae",
  "family",
  P(107),
  C(
    "Shrubs, small trees, sometimes lianas or perennial herbs",
    k("plant_growth_form", "Shrubs trees", "shrub tree", q = "usually"),
    k(
      "plant_growth_form",
      "lianas herbs",
      "climber_woody herb",
      q = "sometimes"
    )
  ),
  C("twigs terete", k("stem_shape", "terete", "terete", em = "twigs")),
  C(
    "Leaves simple or rarely compound",
    k("leaf_compoundness", "simple", "simple", q = "usually"),
    k("leaf_compoundness", "compound", "compound", q = "rarely")
  ),
  C("opposite or alternate", k("leaf_phyllotaxis")),
  C("sometimes with stipules", "stipule | presence | sometimes"),
  C(
    "Inflorescences terminal, corymbose cymes, panicles or umbellate corymbs",
    k(
      "inflorescence_type",
      "terminal corymbose cymes panicles umbellate corymbs",
      "terminal corymb cyme panicle umbel"
    )
  ),
  C("Flowers bisexual or unisexual", k("flower_structural_sex_type")),
  C(
    "radially or bilaterally symmetrical",
    k(
      "flower_perianth_symmetry",
      "radially or bilaterally symmetrical",
      "actinomorphic_general zygomorphic"
    )
  ),
  C("4--5-merous", n("flower_perianth_merism", "4--5")),
  C(
    "calyx (4--)5-lobed or toothed, the lobes usually small, calyx tube fused to the ovary",
    "calyx lobes | count",
    "calyx | fusion"
  ),
  C(
    "corolla (3--)5-lobed or sometimes 2-limbed, lobes imbricate in bud, corolla tube variable from very short to long and narrow",
    "corolla lobes | count",
    "corolla | shape"
  ),
  C(
    "stamens inserted on the corolla tube, usually as many as corolla lobes",
    "stamens | arrangement",
    "stamens | count"
  ),
  C("anthers dorsifixed or basifixed", k("flower_anther_attachment")),
  C(
    "usually introrse, rarely extrorse",
    k("flower_anther_orientation", "introrse", "introrse", q = "usually"),
    k("flower_anther_orientation", "extrorse", "extrorse", q = "rarely")
  ),
  C("2-locular, the locules parallel", "anthers | count | thecae"),
  C("opening by longitudinal slits", k("flower_anther_dehiscence")),
  C("ovary inferior", k("flower_ovary_position", "inferior", "inferior")),
  C(
    "2--5(--8)-locular",
    n("flower_structural_carpels_count", "2--5(--8)")
  ),
  C("style simple with capitate or lobed stigma", "style | division", stigma),
  C("ovules 1 to numerous, pendulous, anatropous", "ovules | count"),
  C("placentation axile", k("flower_gynoecium_placentation")),
  C(
    "Fruit usually a fleshy berry or a drupe, sometimes an achene or a capsule",
    k("fruit_type", "berry drupe", "berry drupe", q = "usually"),
    k("fruit_type", "achene capsule", "achene capsule", q = "sometimes"),
    k("fruit_fleshiness", "fleshy", "fleshy", q = "usually")
  ),
  C("Seeds one to several per fruit", "seeds | count"),
  C("testa bony, rarely membranous", "seeds | texture | testa"),
  S("Ecology"),
  C(
    "Flowers of most species are pollinated by insects such as bees, flies and beetles, although self-pollination may also occur",
    k(
      "pollination_vector_known",
      "insects bees flies beetles",
      "insect bee fly beetle",
      q = "most",
      note = "Family statement about most species; not copied down."
    )
  )
)

viburnum <- taxon(
  "Viburnum",
  "genus",
  P(108),
  C("Trees, shrubs or treelets", k("plant_growth_form")),
  C("Leaves simple, opposite", k("leaf_compoundness"), k("leaf_phyllotaxis")),
  C(
    "pinnately or palmately (non-Bornean taxa) veined",
    "leaf | venation"
  ),
  C("without stipules", k("leaf_stipule_presence")),
  C(
    "Inflorescence a terminal, umbellate corymb or a few-flowered panicle",
    k(
      "inflorescence_type",
      "terminal umbellate corymb panicle",
      "terminal umbel corymb panicle"
    )
  ),
  C(
    "bracts and bracteoles usually small, caducous",
    "bracts | size",
    "bracts | persistence"
  ),
  C(
    "Flowers bisexual, radially symmetrical",
    k("flower_structural_sex_type"),
    k("flower_perianth_symmetry")
  ),
  C(
    "calyx tube turbinate or cylindrical, limb 5-toothed",
    "calyx | shape"
  ),
  C("corolla white, pink or yellowish", k("flower_colour")),
  C("rotate, bell-shaped or tubular", k("flower_shape")),
  C("5-lobed", lobes5),
  C("stamens 5, exserted", n("flower_fertile_stamens_count", "5"), exserted),
  C("anthers basifixed or dorsifixed", k("flower_anther_attachment")),
  C("ovary 1-locular", "ovary | count | locules (question 1)"),
  C(
    "style short, conical",
    k("flower_style_shape", "conical", "conical"),
    "style | size"
  ),
  C("stigmas 3", "stigma | count (question 1)"),
  C("ovules anatropous, pendulous, solitary", "ovules | count (question 1)"),
  C("Fruit a drupe", k("fruit_type")),
  C(
    "crowned by persistent calyx and style",
    "fruit | description | crowned by the calyx and style"
  ),
  C("Seeds oblong", "seeds | shape | oblong has no level"),
  C(
    "testa horny or stony; endosperm often hard and copiously folded",
    "seeds | texture | testa",
    "seeds | description | endosperm"
  )
)

v_amplificatum <- taxon(
  "Viburnum amplificatum",
  "species",
  region = region,
  P(109),
  C(
    "Small treelet to 6 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 6 m")
  ),
  C("Sapwood white", "sapwood | colour"),
  C("Bark smooth, greyish brown", k("bark_texture"), k("bark_colour")),
  C("inner bark pale cream", inner_bark),
  C("Young parts sparsely hairy to almost glabrous", young),
  C(
    "Leaves thin-coriaceous, glabrous",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves")
  ),
  C(
    "broadly elliptic to rarely elliptic-obovate",
    k("leaf_shape", "broadly elliptic", "widely_elliptical", q = "usually"),
    k("leaf_shape", "elliptic-obovate", "elliptical obovate", q = "rarely")
  ),
  C("7.7--19.8 x 4.6--8.1 cm", lw("leaf", "7.7--19.8 x 4.6--8.1 cm")),
  C("base cuneate to acute", k("leaf_base_shape")),
  C("margins entire", k("leaf_margin")),
  C("apex cuspidate", caudate),
  C(
    "midrib flat and slightly sunken above, raised and rounded beneath",
    midrib
  ),
  C(
    "lateral veins 5--8 pairs, visible but not prominent on both surfaces",
    veins
  ),
  P(110),
  C(
    "intercostal veins visible but not prominent on both surfaces",
    intercostal
  ),
  C("petioles 1.3--2.9 cm long", petiole("1.3--2.9 cm")),
  C(
    "Inflorescence a terminal corymb",
    k("inflorescence_type")
  ),
  C("peduncles to 12 cm", peduncle("to 12 cm")),
  C("primary rays to 7", rays),
  C("Flower buds ovoid to subglobose", buds),
  C("calyx tube c. 1.5 mm long", calyx_tube),
  C("lobes 5, narrowly ellipsoid", lobes5, calyx_lobes),
  C("corolla bell-shaped", k("flower_shape")),
  C("stamens c. 1 mm long", v("flower_stamen_length", "c. 1 mm")),
  C("anthers basifixed", k("flower_anther_attachment")),
  C("ovary slightly oblong", ovary),
  C(
    "style less than 1 mm long, tubular",
    style_max,
    k("flower_style_shape", "tubular", "terete")
  ),
  C("stigmas fused", stigma),
  C(
    "Fruits greenish, narrowly oblong to ellipsoid, grooved, c. 16 x 3 mm",
    k("fruit_colour", "greenish", "green", note = ripeness),
    k("fruit_shape"),
    grooved,
    lw("fruit", "c. 16 x 3 mm")
  ),
  C("bilobed in cross-section", section_shape),
  C(
    "Seeds oblong, almost black, with rough surface",
    k("seed_colour", "black", "black"),
    rough_seed,
    "seeds | shape | oblong has no level"
  )
)

v_beccarii <- taxon(
  "Viburnum beccarii",
  "species",
  region = region,
  P(110),
  C(
    "Shrub or treelet to 5 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 5 m")
  ),
  C("Bark smooth", k("bark_texture")),
  C("inner bark light brown", inner_bark),
  C(
    "Twigs terete, glabrous",
    k("stem_shape", "terete", "terete", em = "twigs"),
    k("stem_hairs", "glabrous", "glabrous", em = "twigs")
  ),
  C("Young parts densely covered with minute, short, stiff hairs", young),
  C(
    "Leaves thick-coriaceous, densely punctate on both surfaces, not shiny above",
    k("leaf_constitution"),
    punctate
  ),
  C(
    "elliptic-orbicular, 7.3--9.8 x 5.6--7.5 cm",
    k("leaf_shape"),
    lw("leaf", "7.3--9.8 x 5.6--7.5 cm")
  ),
  C("base rounded", k("leaf_base_shape")),
  C("margins entire", k("leaf_margin")),
  C("apex cuspidate", caudate),
  C(
    "midrib flat beneath, at base on both sides without distinct glands",
    midrib,
    leaf_glands
  ),
  C(
    "lateral veins 5--6 pairs, obscure above, prominent beneath",
    veins
  ),
  C("intercostal veins visible beneath, obscure above", intercostal),
  C("petioles, 1.7--2.3 cm long", petiole("1.7--2.3 cm")),
  C("Inflorescence a terminal corymb", k("inflorescence_type")),
  C("peduncles 4--8 cm long", peduncle("4--8 cm")),
  C("Flowers with clavate calyx tube, to 0.3 cm long", calyx_tube),
  C(
    "petals white, tubular, lobes 5, acute",
    k("flower_colour"),
    k("flower_shape"),
    lobes5,
    "corolla lobes | shape"
  ),
  C(
    "stamens about 4 mm long, attached to the base of corolla tube",
    v("flower_stamen_length", "c. 4 mm"),
    "stamens | arrangement"
  ),
  C("ovary glabrous, cylindrical", "ovary | indumentum", ovary),
  C("style less than 1 mm long", style_max),
  C("stigmas capitate", stigma),
  C(
    "Fruits ovoid to globose, grooved",
    k("fruit_shape"),
    grooved
  ),
  C(
    "green with reddish base when young, ripening blackish red",
    k("fruit_colour", "blackish red", "black red"),
    "fruit | colour | unripe"
  ),
  C("10--11 x 8--10 mm", lw("fruit", "10--11 x 8--10 mm")),
  C("somewhat unequally 4-angular in cross-section", section_shape),
  C(
    "Seeds ovoid, dark brown to almost black, smooth",
    k("seed_shape"),
    k("seed_colour"),
    smooth_seed
  )
)

v_clemensae <- taxon(
  "Viburnum clemensae",
  "species",
  region = region,
  P(110),
  C(
    "Small tree to 13 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 13 m")
  ),
  C("Bark brown", k("bark_colour")),
  C("inner bark yellow to brown", inner_bark),
  C("Young parts sparsely hairy", young),
  C(
    "Leaves thin-coriaceous, densely papillose on both surfaces",
    k("leaf_constitution"),
    punctate
  ),
  C(
    "elliptic-oblanceolate, 4.9--12.5 x 2--5.5 cm",
    k("leaf_shape"),
    lw("leaf", "4.9--12.5 x 2--5.5 cm")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C("margins entire", k("leaf_margin")),
  C("apex acute to acuminate", k("leaf_apex_shape")),
  C("midrib slightly sunken above, raised and rounded beneath", midrib),
  P(113),
  C("glands distinct at base on both sides", leaf_glands),
  C(
    "lateral veins 5--6 pairs, visible but not prominent beneath, obscure above",
    veins
  ),
  C(
    "intercostal veins visible but not prominent on both surfaces",
    intercostal
  ),
  C("petioles 1--3 cm", petiole("1--3 cm")),
  C("Inflorescences terminal panicles", k("inflorescence_type")),
  C("peduncles to 8.5 cm long", peduncle("to 8.5 cm")),
  C("bracts and bracteoles minute", "bracts | size"),
  C("Flower buds subglobose", buds),
  C("calyx tube 1.5--2 mm long", calyx_tube),
  C("lobes 5, triangular", lobes5, calyx_lobes),
  C("petals white", k("flower_colour")),
  C("anthers basifixed", k("flower_anther_attachment")),
  C("ovary ovoid-oblong", ovary),
  C("style less than 1 mm long", style_max),
  C("stigma surface rounded", stigma),
  C(
    "Fruits ovoid-ellipsoid to obovoid, 13 x 6--7 mm",
    k("fruit_shape"),
    lw("fruit", "13 x 6--7 mm")
  ),
  C(
    "subtended by remains of calyx lobes",
    "fruit | description | crowned by the calyx and style"
  ),
  C(
    "not compressed and more-or-less rounded in cross-section",
    section_shape
  ),
  C("Seeds black", k("seed_colour"))
)

v_hispidulum <- taxon(
  "Viburnum hispidulum",
  "species",
  region = region,
  P(113),
  C(
    "Tree to 30 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 30 m")
  ),
  C("Bark fissured", k("bark_texture")),
  C("inner bark orange", inner_bark),
  C("Sapwood cream-yellow", "sapwood | colour"),
  C("Young parts sparsely hispidulous", young),
  C(
    "Leaves thin-coriaceous, densely punctate on both surfaces",
    k("leaf_constitution"),
    punctate
  ),
  C(
    "lower surface hispidulous, especially on midrib and lateral veins",
    k("leaf_hairs_adult_leaves", "hispidulous", "hairy", em = lower)
  ),
  C(
    "elliptic-oblong, 6.6--17 x 2.8--7.8 cm",
    k("leaf_shape"),
    lw("leaf", "6.6--17 x 2.8--7.8 cm")
  ),
  C("base cuneate to slightly rounded", k("leaf_base_shape")),
  C("margins entire", k("leaf_margin")),
  C("apex cuspidate", caudate),
  C("midrib raised and angular beneath", midrib),
  C(
    "lateral veins 6--9 pairs, visible but not prominent beneath, obscure above",
    veins
  ),
  C(
    "intercostal veins visible but not prominent beneath, obscure above",
    intercostal
  ),
  C("petioles 1.3--6 cm long", petiole("1.3--6 cm")),
  C("Inflorescence a terminal, umbellate corymb", corymb),
  C("penduncles 6.7--9 cm long", peduncle("6.7--9 cm")),
  C("primary rays to 6", rays),
  C("bracteoles present", bracteoles),
  C(
    "Flower buds globose, rotate-cupular when open",
    k("flower_shape", "rotate-cupular", "rotate cup-shaped"),
    buds
  ),
  C("calyx tube c. 2 mm long", calyx_tube),
  C("lobes 5, triangular", lobes5, calyx_lobes),
  C(
    "petals white, with a strong sweet scent",
    k("flower_colour"),
    k("flower_scent_production", "scent", "scent_produced")
  ),
  C("stamens exserted", exserted),
  C(
    "anthers dorsifixed, yellowish, thick",
    k("flower_anther_attachment"),
    k("flower_anther_colour", "yellowish", "yellow")
  ),
  C("ovary cylindrical", ovary),
  C("style c. 1 mm long", v("flower_style_length", "c. 1 mm")),
  C("stigmas capitate", stigma),
  C(
    "Fruits ellipsoid to obovoid, c.10 x 5--6 mm",
    k("fruit_shape"),
    lw("fruit", "c. 10 x 5--6 mm")
  ),
  C(
    "green, ripening black",
    k("fruit_colour", "black", "black"),
    "fruit | colour | unripe"
  ),
  C("biconvex in cross-section", section_shape),
  C(
    "Seeds oblong-ellipsoid, dark brown to black with rough surface",
    k("seed_shape", "ellipsoid", "ellipsoid"),
    k("seed_colour"),
    rough_seed
  )
)

v_lutescens <- taxon(
  "Viburnum lutescens",
  "species",
  region = region,
  P(115),
  C(
    "Shrub or treelet to 9 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 9 m")
  ),
  C("Twigs terete", k("stem_shape", "terete", "terete", em = "twigs")),
  C("Young parts stellate hairy", young),
  C(
    "Leaves thin-coriaceous, usually glabrous",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves", q = "usually")
  ),
  C(
    "ovate-elliptic to oblong-elliptic, 9.5--11.6 x 4.2--5.5 cm",
    k("leaf_shape"),
    lw("leaf", "9.5--11.6 x 4.2--5.5 cm")
  ),
  C("base cuneate to slightly rounded", k("leaf_base_shape")),
  C(
    "margin entire or faintly denticulate to about one-third from the base",
    "leaf | shape | margin of the lower third"
  ),
  C(
    "upper two-thirds coarsely crenate-serrate to serrulate",
    k(
      "leaf_margin",
      "crenate-serrate serrulate",
      "toothed_crenate toothed_serrate"
    )
  ),
  C("apex acuminate", k("leaf_apex_shape")),
  C("midrib flattened to slightly rounded beneath", midrib),
  C(
    "lateral veins 6--8 pairs, prominent beneath, obscure above",
    veins
  ),
  C("intercostal veins prominent beneath", intercostal),
  C("petioles 1.2--2 cm long", petiole("1.2--2 cm")),
  C(
    "Inflorescence a terminal, sometimes axillary, panicle",
    k("inflorescence_type", "terminal panicle", "terminal panicle"),
    k("inflorescence_type", "axillary", "axillary", q = "sometimes")
  ),
  C("peduncles 2.5--3.4 cm long", peduncle("2.5--3.4 cm")),
  C("bracts and bracteoles present, hairy", "bracts | presence", bracteoles),
  C(
    "Flowers fragrant, cream-white",
    k("flower_scent_production", "fragrant", "scent_produced"),
    k("flower_colour")
  ),
  C("buds ovoid to subglobose", buds),
  C("calyx tube c. 1 mm long", calyx_tube),
  C("lobes 5, ovate-triangular", lobes5, calyx_lobes),
  C(
    "corolla rotate-campanulate",
    k("flower_shape", "rotate-campanulate", "rotate campanulate")
  ),
  C(
    "stamens shortly exserted, c. 1 mm long",
    v("flower_stamen_length", "c. 1 mm"),
    exserted
  ),
  C("anthers basifixed", k("flower_anther_attachment")),
  C("ovary cylindrical", ovary),
  C("style less than 1 mm long", style_max),
  C("stigmas united", stigma),
  C(
    "Fruits oblong-ellipsoid, slightly flattened, grooved, 8--12 x 6 mm, ripening black",
    k("fruit_shape", "oblong-ellipsoid", "oblong ellipsoid"),
    grooved,
    lw("fruit", "8--12 x 6 mm"),
    k("fruit_colour", "black", "black"),
    "fruit | shape | slightly flattened"
  ),
  C("Seed dark brown", k("seed_colour"))
)

v_sambucinum <- taxon(
  "Viburnum sambucinum",
  "species",
  region = region,
  P(115),
  C(
    "Shrub or treelet to 10 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 10 m")
  ),
  C("Young parts hairy", young),
  C("Bark greyish brown, smooth", k("bark_colour"), k("bark_texture")),
  C("Leaves thin-coriaceous", k("leaf_constitution")),
  C(
    "glabrous except for the sparsely hairy veins beneath",
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C(
    "broadly elliptic to oblong-lanceolate, 10.7--14 x 5--7 cm",
    k("leaf_shape"),
    lw("leaf", "10.7--14 x 5--7 cm")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C("margins entire", k("leaf_margin")),
  C("apex cuspidate", caudate),
  C("midrib slightly rounded beneath", midrib),
  C("glands indistinct", leaf_glands),
  C(
    "lateral veins visible but not prominent on both surfaces, 4--6 pairs",
    veins
  ),
  C("intercostal veins visible but not prominent beneath", intercostal),
  C("petioles 1.4--3 cm long", petiole("1.4--3 cm")),
  C("Inflorescence a terminal umbellate corymb", corymb),
  C("peduncles to 3 cm long", peduncle("to 3 cm")),
  C(
    "Flowers cream-white, fragrant",
    k("flower_colour"),
    k("flower_scent_production", "fragrant", "scent_produced")
  ),
  C("bud globose", buds),
  C(
    "calyx tube cylindrical, lobes 5, ovate-triangular",
    lobes5,
    "calyx | shape",
    calyx_lobes
  ),
  C("corolla rotate, lobes 5", k("flower_shape")),
  C(
    "stamens 5, 2--3 mm long, exserted",
    n("flower_fertile_stamens_count", "5"),
    v("flower_stamen_length", "2--3 mm"),
    exserted
  ),
  C(
    "ovary cylindrical, more or less hairy",
    ovary,
    "ovary | indumentum"
  ),
  C("style short, stigmas united", "style | size", stigma),
  C(
    "Fruits dark purple, ovoid to globose, c. 7 x 6 mm",
    k("fruit_colour", "dark purple", "purple", note = ripeness),
    k("fruit_shape"),
    lw("fruit", "c. 7 x 6 mm")
  ),
  C("somewhat unequally 4-angular in cross-section", section_shape),
  C("Seeds dark brown to black", k("seed_colour"))
)

v_vernicosum <- taxon(
  "Viburnum vernicosum",
  "species",
  region = region,
  P(117),
  C(
    "Shrub or treelet to 5 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 5 m")
  ),
  C("Bark dark brown", k("bark_colour")),
  C(
    "Twigs glabrous, terete",
    k("stem_hairs", "glabrous", "glabrous", em = "twigs"),
    k("stem_shape", "terete", "terete", em = "twigs")
  ),
  C("Young parts glabrous", young),
  C(
    "Leaves thick-coriaceous, densely punctate on both surfaces, shiny above",
    k("leaf_constitution"),
    k("leaf_surface_reflectivity", "shiny", "shiny", em = "upper surface"),
    punctate
  ),
  C("glands distinct at base on both sides of midrib", leaf_glands),
  C(
    "obovate to ovate-elliptic, 6.5--7.5 x 4--5.2 cm",
    k("leaf_shape"),
    lw("leaf", "6.5--7.5 x 4--5.2 cm")
  ),
  C("base rounded to cuneate", k("leaf_base_shape")),
  C("margins entire", k("leaf_margin")),
  C(
    "apex rounded, truncate, emarginate, or rarely abruptly cuspidate",
    k("leaf_apex_shape", "rounded", "rounded", q = "usually"),
    "leaf | shape | truncate, emarginate or cuspidate apex has no level"
  ),
  C("midrib angular beneath", midrib),
  C(
    "lateral veins 4--5 pairs, visible on both surfaces but more prominent beneath",
    veins
  ),
  C("intercostal veins visible beneath, obscure above", intercostal),
  C("petioles 8--11 mm long", petiole("8--11 mm")),
  C("Inflorescence a terminal, umbellate corymb", corymb),
  C("peduncles to 5.4 cm long", peduncle("to 5.4 cm")),
  C("bracteoles present", bracteoles),
  C("Flowers ovoid to obovoid in bud", buds),
  C("calyx green, narrowly triangular", "calyx | colour", calyx_lobes),
  C(
    "petals cream-white, ovate triangular",
    k("flower_colour"),
    petal_shape("ovate triangular")
  ),
  C("stamens exserted", exserted),
  C(
    "filaments thick, attached to the base of corolla",
    "filaments | shape",
    "stamens | arrangement"
  ),
  C("ovary cylindrical to narrowly ellipsoid", ovary),
  C("style less than 1 mm long", style_max),
  C("stigmatic surface flat", stigma),
  C(
    "Fruits ovoid, grooved, c. 5 x 4 mm",
    k("fruit_shape"),
    grooved,
    lw("fruit", "c. 5 x 4 mm")
  ),
  C("somewhat unequally 4-angular in cross-section", section_shape),
  C(
    "Seeds ovoid-globose, black, surface rough",
    k("seed_shape"),
    k("seed_colour"),
    rough_seed
  )
)

# Introduced genus described only in the key to genera: growth form only
# (#333). The full annotation is in raw/section_text.csv.
sambucus <- taxon(
  "Sambucus",
  "genus",
  P(108),
  S("Description in key"),
  C(
    "Small trees or shrubs, rarely perennial herbs",
    k("plant_growth_form", "trees shrubs", "tree shrub", q = "usually"),
    k("plant_growth_form", "herbs", "herb", q = "rarely")
  )
)

own <- bind_rows(
  family,
  sambucus,
  viburnum,
  v_amplificatum,
  v_beccarii,
  v_clemensae,
  v_hispidulum,
  v_lutescens,
  v_sambucinum,
  v_vernicosum
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(block == "Sambucus", "key annotation", "accepted"),
    flag = if_else(
      block == "Sambucus",
      "Described only in the key; its one species in Sabah (S. javanicus) is introduced: growth form scored, the rest kept unmapped (#333).",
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
      flags$rank[match(block, flags$block)] == "species",
      region,
      NA_character_
    ),
    trait_value_raw = text,
    value_type = "mode",
    source_section,
    printed_page,
    notes = flora_unmapped_note("section", "text", str_to_lower(source_section))
  )
stopifnot(all(sections$block %in% flags$block))

members <- flags |>
  filter(rank == "species", status == "accepted") |>
  transmute(block, rank, genus = word(block, 1), group = NA, species = block)
with_pages <- mutate(own, pdf_page = printed_page - page_offset)
copied <- flora_copy_down(
  # "placentation axile" (family) does not fit the 1-locular Viburnum ovary
  filter(
    with_pages,
    rank != "species",
    trait %notin% "flower_gynoecium_placentation"
  ),
  filter(with_pages, block %in% members$block),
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
  arrange(match(taxon_name, flags$block), printed_page) |>
  flora_finalise(traits)
write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
write_csv(
  flora_unmapped_summary(out),
  file.path(raw_dir, "unmapped_terms.csv"),
  na = ""
)
flags |>
  mutate(
    n_mapped_rows = map_int(block, \(b) {
      sum(out$taxon_name == b & !is.na(out$trait))
    })
  ) |>
  select(taxon_name = block, taxon_rank = rank, status, n_mapped_rows, flag) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")
