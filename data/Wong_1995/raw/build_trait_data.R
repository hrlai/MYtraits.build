# Wong_1995: Anisophylleaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 15-26.
#
# Input:   the clauses typed below from the text layer of Anisophylleaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version, checked
#          against page renders); raw/section_text.csv (Distribution, Ecology,
#          ... paragraphs, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Wong_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Wong_1995"
page_offset <- 8L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
large <- "larger leaves"
habit <- function(raw, height, dbh = NULL) {
  C(
    raw,
    k("plant_growth_form"),
    v("plant_height", height),
    if (!is.null(dbh)) v("plant_diameter_breast_height", dbh)
  )
}
two_ranks <- function(term) k("leaf_arrangement", term, "distichous")
one_form <- C(
  "Leaves of one form mainly, in two distinct ranks along the branches",
  two_ranks("in two ranks"),
  "leaf | description | one form mainly, leaf_heterophylly not scored"
)
two_forms <- C(
  "Leaves of two forms, in four distinct ranks along the branches",
  k("leaf_heterophylly", "of two forms", "anisophyllous"),
  "leaf | arrangement | four ranks"
)
dried <- "leaf | surface | dried state"
dots <- "leaf | glands"
midrib <- "midrib | surface | thickness and relief"
veins <- "lateral veins | arrangement | origin and relief"
fine_veins <- "intercostal veins | venation"
leaf_glabrous <- k("leaf_hairs_adult_leaves")
axes <- "inflorescence axis | indumentum"
unisexual <- C("Flowers unisexual", k("flower_structural_sex_type"))
calyx <- function(raw, lobes) {
  C(raw, n("flower_perianth_merism", lobes), "calyx | indumentum")
}
petals <- function(raw, x) C(raw, v("flower_petal_length", x))
stamens <- function(raw, x) {
  C(raw, v("flower_stamen_length", x, em = "male flower"))
}
staminodes <- function(raw) C(raw, "staminodes | presence")
pistil <- function(raw, x) {
  C(raw, v("flower_pistil_length", x, em = "female flower"))
}
styles <- function(raw) C(raw, "styles | count")
no_flowers <- C(
  "Inflorescence and flower not known",
  "flower | presence | not known"
)
dry_smooth <- C(
  "smooth on the surface when dry",
  "fruit | surface | dried state"
)
dry_lumpy <- C(
  "irregularly rough-lumpy on the surface when dry",
  "fruit | surface | dried state"
)

family <- taxon(
  "Anisophylleaceae",
  "family",
  P(15),
  C("Trees or shrubs", k("plant_growth_form")),
  C(
    "very rarely (in Combretocarpus) with small stilt-roots or pneumatophore (“breathing”) roots",
    "root | description | stilt-roots and pneumatophores"
  ),
  C(
    "Bark invaginating finely and regularly into wood in most species",
    "bark | description"
  ),
  C(
    "Branches highly differentiated architecturally from the trunk, twigs solid, branch nodes not swollen",
    "branches | description"
  ),
  C(
    "supernumerary axillary buds present (in Anisophyllea) or not",
    "axillary buds | presence"
  ),
  C("Leaves alternate", k("leaf_phyllotaxis")),
  C(
    "(2- ranked in Combretocarpus, basically 4-ranked in Anisophyllea)",
    "leaf | arrangement"
  ),
  C("simple", k("leaf_compoundness")),
  C(
    "often (in Anisophyllea) dimorphic",
    "leaf | description | scored on the genus"
  ),
  C(
    "3--7-veined from the base or (in Combretocarpus) pinnately veined",
    "leaf | venation"
  ),
  C("stipules none", k("leaf_stipule_presence", "none", "stipule_absent")),
  C(
    "Inflorescence fundamentally paniculate or racemose",
    k("inflorescence_type")
  ),
  C("axillary", k("inflorescence_type")),
  C(
    "multiflorous, bisexual or (rarely) unisexual",
    "inflorescence | count | multiflorous",
    "inflorescence | sex"
  ),
  C(
    "Flower unisexual (Anisophyllea, but plants monoecious) or bisexual (Combretocarpus)",
    k("flower_structural_sex_type", "unisexual bisexual", "unisexual bisexual"),
    "plant | sex | monoecious, scored on the genus"
  ),
  C("radially symmetrical", k("flower_perianth_symmetry")),
  C("3--5-merous", n("flower_perianth_merism", "3--5")),
  C("calyx valvate", "calyx | arrangement | aestivation"),
  C("petals free", petal_fusion("free", "free")),
  C("lobed or laciniate, rarely entire", "petals | division"),
  C(
    "stamens free or (in Anisophyllea) epipetalous and episepalous",
    "stamens | fusion"
  ),
  C("2- times the number of petals", "stamens | count | relative to petals"),
  C(
    "anthers 4-celled, dorsifixed, splitting lengthwise",
    k("flower_anther_attachment"),
    k(
      "flower_anther_dehiscence",
      "splitting lengthwise",
      "longitudinal_slit"
    ),
    "anthers | count | cells"
  ),
  C(
    "ovary inferior, 3--5-locular",
    k("flower_ovary_position", "inferior", "inferior"),
    n("flower_structural_carpels_count", "3--5")
  ),
  C(
    "ovules 1--2 per carpel",
    n("flower_ovules_per_functional_carpel_count", "1--2")
  ),
  C("style single or (mostly) several and free", "styles | count"),
  C("disc annular, lobed", "disc | shape"),
  C(
    "Fruit a drupe or (in Combretocarpus) a dry, 3-winged structure",
    k("fruit_type"),
    "fruit | description | dry and winged, scored on the genus"
  ),
  C("Seed one", n("seeds_per_fruit", "1")),
  C(
    "without endosperm; embryo a solid structure with reduced or no cotyledons",
    "seed | description | embryo and endosperm"
  ),
  C("germination hypogeal", k("seedling_germination_location"))
)

anisophyllea <- taxon(
  "Anisophyllea",
  "genus",
  P(16),
  C("Trees and shrubs", k("plant_growth_form")),
  C(
    "trunk not buttressed but sometimes fluted at base",
    k("stem_base_form", "fluted", "fluted", q = "sometimes"),
    "bole | presence | not buttressed"
  ),
  C(
    "Bark smooth or minutely cracked or flaky",
    k("bark_texture"),
    "bark | texture | cracked has no level"
  ),
  C(
    "inner bark invaginating finely and regularly into the wood",
    "inner bark | description"
  ),
  C(
    "Sapwood pale to reddish brown, with conspicuous pale radiating lines",
    "sapwood | colour"
  ),
  C(
    "Branches developing on the young stem in widely separated tiers",
    "branches | arrangement"
  ),
  C(
    "axillary buds several in a series in each leaf axil",
    "axillary buds | arrangement"
  ),
  C("Leaves basically 4-ranked", "leaf | arrangement | four ranks"),
  C(
    "often dimorphic",
    k("leaf_heterophylly", "dimorphic", "anisophyllous", q = "often")
  ),
  C(
    "(but reduced leaves of the two upper ranks hard to notice or fall away early in most species)",
    "leaf | persistence | reduced leaves"
  ),
  C("3--7-veined from the base", "leaf | venation"),
  C(
    "Flower unisexual (but plants monoecious)",
    k("flower_structural_sex_type"),
    k("sex_type")
  ),
  C("3--5-merous", n("flower_perianth_merism", "3--5")),
  C("petals entire, lobed or laciniate", "petals | division"),
  C(
    "stamens epipetalous and episepalous, usually unequal in length",
    "stamens | arrangement",
    "stamens | size | unequal length"
  ),
  C("ovary 3--5-celled", n("flower_structural_carpels_count", "3--5")),
  C("ovule 1 per cell", n("flower_ovules_per_functional_carpel_count", "1")),
  C("styles 3--4, free", "styles | count"),
  C("Fruit a drupe", k("fruit_type")),
  C("ellipsoid or pear-shaped", k("fruit_shape")),
  C("smooth or ridged", k("fruit_surface_texture")),
  C(
    "fruit- wall usually hard and fibrous (fleshy in A. disticha)",
    k("fruit_constitution", "hard fibrous", "hard fibrous", q = "usually"),
    "fruit | texture | fleshy wall, scored on A. disticha"
  ),
  C(
    "Seed solitary, globose to ellipsoid",
    n("seeds_per_fruit", "1"),
    k("seed_shape")
  )
)

beccariana <- taxon(
  "Anisophyllea beccariana",
  "species",
  region = region,
  P(18),
  habit("Small to medium-sized tree to 25 m tall", "to 25 m"),
  C("Bark scrolled to scaly", "bark | texture"),
  C("inner bark brownish", "inner bark | colour"),
  C("Sapwood yellowish", "sapwood | colour"),
  one_form,
  C(
    "elliptic or ovate, 7.5--10.5 x 3--5 cm",
    k("leaf_shape"),
    lw("leaf", "7.5--10.5 x 3--5 cm")
  ),
  C("thinly coriaceous", k("leaf_constitution")),
  C("drying matt or slightly glossy on upper surface", dried),
  C("lower side with scattered tiny but conspicuous dot-glands", dots),
  C("base cuneate", k("leaf_base_shape")),
  C("apex abruptly caudate", "leaf | shape | apex caudate has no level"),
  C(
    "midrib conspicuously thicker than lateral veins, flat to slightly depressed on the upper side",
    midrib
  ),
  C(
    "lateral veins (one or both pairs) arising from the midrib away from the base of the blade, flat or elevated on upper side, elevated on lower side",
    veins
  ),
  C(
    "intercostal veins forming only a loose network or somewhat obscure",
    fine_veins
  ),
  C("glabrous", leaf_glabrous),
  C("stalk 4--8 mm long", v("petiole_length", "4--8 mm")),
  C(
    "Inflorescence a raceme or basally branched panicle to 10 cm long",
    k("inflorescence_type"),
    v("inflorescence_length", "to 10 cm")
  ),
  C("axes minutely pale- brown pubescent", axes),
  unisexual,
  calyx("calyx pubescent outside, lobes 4", "4"),
  petals("petals 0.6--0.7 mm long", "0.6--0.7 mm"),
  stamens("stamens in male 0.5--0.7 mm long", "0.5--0.7 mm"),
  staminodes("replaced by staminodes (stamen rudiments) in the female"),
  pistil("pistil in female 0.5--0.7 mm long", "0.5--0.7 mm"),
  styles("with 4 styles"),
  C(
    "replaced by pistillode (pistil rudiments) in the male",
    "pistillode | presence"
  ),
  C(
    "Fruit ellipsoid, c. 3 x 2.5 cm",
    k("fruit_shape"),
    lw("fruit", "c. 3 x 2.5 cm")
  ),
  dry_smooth
)

chartacea <- taxon(
  "Anisophyllea chartacea",
  "species",
  region = region,
  P(18),
  habit(
    "Medium-sized tree to 33 m tall, 80 cm diameter",
    "to 33 m",
    "to 80 cm"
  ),
  one_form,
  C(
    "elliptic, 5.5--7 x 2.5--3.5 cm",
    k("leaf_shape"),
    lw("leaf", "5.5--7 x 2.5--3.5 cm")
  ),
  C("chartaceous", k("leaf_constitution")),
  C("drying matt on upper surface", dried),
  C("lower side without conspicuous dot-glands", dots),
  C("base cuneate", k("leaf_base_shape")),
  C("apex acuminate", k("leaf_apex_shape")),
  C(
    "midrib not conspicuously thicker than lateral veins, sunken on upper side",
    midrib
  ),
  C(
    "lateral veins arising from the very base of the leaf-blade, sunken on upper side, elevated on lower side",
    veins
  ),
  C("intercostal veins forming only a loose network", fine_veins),
  C("glabrous", leaf_glabrous),
  C("stalk 5--7 mm long", v("petiole_length", "5--7 mm")),
  C(
    "Inflorescence a raceme 1.5--5 cm long",
    k("inflorescence_type"),
    v("inflorescence_length", "1.5--5 cm")
  ),
  C("axis minutely pale-brown pubescent", axes),
  unisexual,
  calyx("calyx pubescent outside, lobes 4", "4"),
  petals("petals 0.6--0.7 mm long", "0.6--0.7 mm"),
  stamens("stamens in male 0.5--0.7 mm long", "0.5--0.7 mm"),
  C(
    "female unknown. Fruit unknown",
    "flower | presence | female flower not known",
    "fruit | presence | not known"
  )
)

corneri <- taxon(
  "Anisophyllea corneri",
  "species",
  region = region,
  P(19),
  habit(
    "Small to medium-sized tree to 30 m tall, 55 cm diameter",
    "to 30 m",
    "to 55 cm"
  ),
  C("Bark smooth", k("bark_texture")),
  C("inner bark dark brown", "inner bark | colour"),
  C("Sapwood reddish brown", "sapwood | colour"),
  one_form,
  C(
    "elliptic or oblong, 7.5--13.5 x 2.5--5.5 cm",
    k("leaf_shape"),
    lw("leaf", "7.5--13.5 x 2.5--5.5 cm")
  ),
  C("thinly coriaceous", k("leaf_constitution")),
  C("drying matt on upper surface", dried),
  C("lower side without conspicuous dot-glands", dots),
  C("base cuneate", k("leaf_base_shape")),
  C("apex acute", k("leaf_apex_shape")),
  C(
    "midrib conspicuously thicker than lateral veins, raised on the upper side",
    midrib
  ),
  C(
    "lateral veins arising from the very base of the leaf-blade, elevated on both sides",
    veins
  ),
  C(
    "intercostal veins forming a dense and tessellated network of raised fine veins",
    fine_veins
  ),
  C("glabrous", leaf_glabrous),
  C("stalk 5--10 mm long", v("petiole_length", "5--10 mm")),
  C(
    "Inflorescence a raceme-like panicle with reduced side-branches, 4--9 cm long",
    k("inflorescence_type"),
    v("inflorescence_length", "4--9 cm")
  ),
  C("axes minutely pale-brown pubescent", axes),
  unisexual,
  calyx("calyx pubescent outside, lobes 4--5", "4--5"),
  petals("petals 0.1--0.2 mm long", "0.1--0.2 mm"),
  stamens("stamens in male 0.3--0.5 mm long", "0.3--0.5 mm"),
  staminodes("replaced by staminodes in the female"),
  pistil("pistil in female 0.5 mm long", "0.5 mm"),
  styles("with 4 styles"),
  C("replaced by pistil rudiments in the male", "pistillode | presence"),
  C(
    "Fruit broadly ellipsoid, 6--13.5 x 4--6 cm",
    k("fruit_shape"),
    lw("fruit", "6--13.5 x 4--6 cm")
  ),
  dry_smooth
)

disticha <- taxon(
  "Anisophyllea disticha",
  "species",
  region = region,
  S("Genus description"),
  P(16),
  C(
    "(fleshy in A. disticha)",
    k("fruit_constitution", note = "Fruit wall, stated in the genus text.")
  ),
  S("Description"),
  P(19),
  habit(
    "Shrub or small tree to 7 m tall, 5 cm diameter",
    "to 7 m",
    "to 5 cm"
  ),
  C("Bark smooth", k("bark_texture")),
  C("inner bark dark brown", "inner bark | colour"),
  C("Sapwood pale brown", "sapwood | colour"),
  two_forms,
  C(
    "those of the lower 2 ranks oblong-rhomboid",
    k("leaf_shape", em = large)
  ),
  C(
    "those of the upper 2 ranks tiny and subulate to falcate",
    "leaf | shape | smaller leaves"
  ),
  C(
    "the larger leaf form 1.5--3.5 x 0.5--1.5 cm",
    lw("leaf", "1.5--3.5 x 0.5--1.5 cm", em = large)
  ),
  C(
    "the smaller leaf form 0.5--0.7 x 0.1--0.3 cm",
    "leaf | size | smaller leaves"
  ),
  C("chartaceous to thinly coriaceous", k("leaf_constitution")),
  C("drying matt on upper surface", dried),
  C("lower side without conspicuous dot-glands", dots),
  C("base cuneate", k("leaf_base_shape")),
  C("apex acute", k("leaf_apex_shape")),
  C(
    "midrib slightly thicker than lateral veins, flat on the upper side",
    midrib
  ),
  C(
    "lateral veins one pair arising from the very base of the leaf-blade and a third (unpaired) lateral vein arising from the midrib away from the base of the leaf-blade on the acroscopic side of the midrib, flat on upper side, elevated on lower side",
    veins
  ),
  P(21),
  C(
    "intercostal veins scalariform or forming a dense and tessellated network of flat to slightly raised pale fine veins",
    fine_veins
  ),
  C("glabrous", leaf_glabrous),
  C(
    "stalk none or very short, 0--1 mm long",
    v("petiole_length", "0--1 mm"),
    "petiole | presence | none or very short"
  ),
  C(
    "Inflorescence a raceme, 0.5--2.7 cm long",
    k("inflorescence_type"),
    v("inflorescence_length", "0.5--2.7 cm")
  ),
  C(
    "in the axils of the large leaves",
    k("inflorescence_type", "in_the_axils", "axillary")
  ),
  C("axes pale-brown fine-hairy", axes),
  unisexual,
  calyx("calyx pubescent outside, lobes (3--)4(--5)", "(3--)4(--5)"),
  petals("petals 1.2--1.3 mm long", "1.2--1.3 mm"),
  stamens("stamens in male 0.3--0.5 mm long", "0.3--0.5 mm"),
  staminodes("replaced by staminodes in the female"),
  pistil("pistil in female 0.5--0.8 mm long", "0.5--0.8 mm"),
  styles("with 1 style"),
  C("replaced by pistil rudiments in the male", "pistillode | presence"),
  C("Fruit usually one per raceme", "fruit | count | per raceme"),
  C(
    "ellipsoid, 1.5--2.5 x 0.5--1 cm",
    k("fruit_shape"),
    lw("fruit", "1.5--2.5 x 0.5--1 cm")
  ),
  C("ripening bright red", k("fruit_colour")),
  dry_smooth
)

ferruginea <- taxon(
  "Anisophyllea ferruginea",
  "species",
  region = region,
  P(21),
  habit(
    "Medium-sized tree to 30 m tall, 40 cm diameter",
    "to 30 m",
    "to 40 cm"
  ),
  C(
    "Bark smooth to cracking or slightly fissured",
    k("bark_texture"),
    "bark | texture | cracking has no level"
  ),
  C("inner bark dark brown", "inner bark | colour"),
  C("Sapwood pale brown", "sapwood | colour"),
  one_form,
  C(
    "ovate to elliptic, 12--16 x 4--6 cm",
    k("leaf_shape"),
    lw("leaf", "12--16 x 4--6 cm")
  ),
  C("coriaceous", k("leaf_constitution")),
  C("drying matt on upper surface", dried),
  C("lower side without conspicuous dot-glands", dots),
  C("base cuneate to rounded", k("leaf_base_shape")),
  C(
    "apex acute to shortly cuspidate",
    k("leaf_apex_shape", "acute", "acute"),
    "leaf | shape | apex cuspidate has no level"
  ),
  C(
    "midrib slightly thicker than lateral veins, raised on the upper side",
    midrib
  ),
  C(
    "lateral veins (one or both pairs) arising from the midrib away from the base of the leaf- blade, elevated on both sides",
    veins
  ),
  C(
    "intercostal veins forming a dense and tessellated network of raised fine veins",
    fine_veins
  ),
  C(
    "glabrous on upper side, rusty hairy on lower side (the remains of the hairs always visible even on old leaves under 10X magnification)",
    k("leaf_hairs_adult_leaves", "hairy_below", "hairy")
  ),
  C("stalk 10--17 mm long", v("petiole_length", "10--17 mm")),
  C(
    "Inflorescence a panicle, 4--9 cm long",
    k("inflorescence_type"),
    v("inflorescence_length", "4--9 cm")
  ),
  C("axes minutely pale brown pubescent", axes),
  unisexual,
  calyx("calyx pubescent outside, lobes (3--)4(--5)", "(3--)4(--5)"),
  petals("petals 0.1--0.2 mm long", "0.1--0.2 mm"),
  stamens("stamens in male c. 0.3 mm long", "c. 0.3 mm"),
  staminodes("replaced by staminodes in the female"),
  pistil("pistil in female 0.5 mm long", "0.5 mm"),
  styles("with 4 styles"),
  C("replaced by pistil rudiments in the male", "pistillode | presence"),
  C(
    "Fruit ellipsoid, to 8 x 5.5 cm",
    k("fruit_shape"),
    v("fruit_length", "to 8 cm"),
    v("fruit_width", "to 5.5 cm")
  ),
  dry_smooth
)

globosa <- taxon(
  "Anisophyllea globosa",
  "species",
  region = region,
  P(22),
  habit("Small tree to 10 m tall, 10 cm diameter", "to 10 m", "to 10 cm"),
  C("Bark smooth", k("bark_texture")),
  C("inner bark red-brown", "inner bark | colour"),
  C("Sapwood white", "sapwood | colour"),
  one_form,
  C(
    "narrowly elliptic, 5--7 x 1.5--2.5 cm",
    k("leaf_shape"),
    lw("leaf", "5--7 x 1.5--2.5 cm")
  ),
  C("chartaceous", k("leaf_constitution")),
  C("drying matt on upper surface", dried),
  C("lower side with scattered tiny but conspicuous dot-glands", dots),
  C("base cuneate", k("leaf_base_shape")),
  C(
    "apex acute to acuminate",
    k("leaf_apex_shape", "acute acuminate", "acute acuminate")
  ),
  C(
    "midrib similar to lateral veins in thickness, flat or slightly sunken on the upper side",
    midrib
  ),
  C(
    "lateral veins (one or both pairs) arising from the midrib away from the base of the leaf-blade, flat on the upper side, elevated on the lower side",
    veins
  ),
  C("intercostal veins forming a loose network of fine veins", fine_veins),
  C("glabrous", leaf_glabrous),
  C("stalk 4--7 mm long", v("petiole_length", "4--7 mm")),
  no_flowers,
  C(
    "Fruit globose, 5--5.5 cm across",
    k("fruit_shape"),
    v("fruit_width", "5--5.5 cm")
  ),
  dry_lumpy
)

impressinervia <- taxon(
  "Anisophyllea impressinervia",
  "species",
  region = region,
  P(22),
  habit(
    "Medium-sized tree to 26 m tall, 30 cm diameter",
    "to 26 m",
    "to 30 cm"
  ),
  C(
    "Bark irregularly rough-cracking, finely flaky at the base",
    k("bark_texture", "rough", "rough"),
    "bark | texture | flaky at the base only"
  ),
  C("inner bark red grading to yellow-orange", "inner bark | colour"),
  C("Sapwood pale yellow", "sapwood | colour"),
  one_form,
  C(
    "elliptic or ovate, 4--4.5 x 2--3 cm",
    k("leaf_shape"),
    lw("leaf", "4--4.5 x 2--3 cm")
  ),
  C("chartaceous to thinly coriaceous", k("leaf_constitution")),
  C("drying matt on upper surface", dried),
  C("lower side with scattered tiny but conspicuous dot-glands", dots),
  C("base cuneate to rounded", k("leaf_base_shape")),
  C("apex acute", k("leaf_apex_shape")),
  C(
    "midrib similar to lateral veins in thickness, sunken on the upper side",
    midrib
  ),
  C(
    "lateral veins (one or both pairs) arising from the midrib away from the base of the leaf-blade, sunken on the upper side, elevated on the lower side",
    veins
  ),
  C("intercostal veins forming a loose network of fine veins", fine_veins),
  C("glabrous", leaf_glabrous),
  C("stalk 3--6 mm long", v("petiole_length", "3--6 mm")),
  no_flowers,
  C(
    "Fruit globose, c. 4.5--5 cm across",
    k("fruit_shape"),
    v("fruit_width", "c. 4.5--5 cm")
  ),
  dry_lumpy
)

nitida <- taxon(
  "Anisophyllea nitida",
  "species",
  region = region,
  P(23),
  habit(
    "Medium-sized tree to 23 m tall, 25 cm diameter",
    "to 23 m",
    "to 25 cm"
  ),
  C(
    "Bark smooth to scaly",
    k("bark_texture"),
    "bark | texture | scaly has no level"
  ),
  C("Sapwood brownish", "sapwood | colour"),
  one_form,
  C(
    "broadly elliptic-ovate to almost round, 5.5--10 x 4--5.6 cm",
    k("leaf_shape", "broadly_elliptic-ovate", "widely_elliptical widely_ovate"),
    lw("leaf", "5.5--10 x 4--5.6 cm"),
    "leaf | shape | almost round"
  ),
  C("thickly coriaceous", k("leaf_constitution")),
  C("drying glossy on upper surface", dried),
  C("lower side without conspicuous dot-glands", dots),
  C("base obtuse-rounded", k("leaf_base_shape")),
  C(
    "apex acute to slightly cuspidate",
    k("leaf_apex_shape", "acute", "acute"),
    "leaf | shape | apex cuspidate has no level"
  ),
  C(
    "midrib slightly to conspicuously thicker than lateral veins, raised on the upper side",
    midrib
  ),
  C(
    "lateral veins arising from the very base of the leaf-blade, raised on both sides",
    veins
  ),
  C("intercostal veins forming a loose network of fine veins", fine_veins),
  C("glabrous", leaf_glabrous),
  C("stalk 10--15 mm long", v("petiole_length", "10--15 mm")),
  no_flowers,
  C(
    "Infructescence axis covered in persistent velvety purple-brown hairs",
    "infructescence | indumentum"
  ),
  C(
    "Fruit broadly ellipsoid, to 5 x 2.5 cm",
    k("fruit_shape"),
    v("fruit_length", "to 5 cm"),
    v("fruit_width", "to 2.5 cm")
  ),
  dry_smooth
)

rhomboidea <- taxon(
  "Anisophyllea rhomboidea",
  "species",
  region = region,
  P(23),
  habit("Shrub or small tree to 4 m tall", "to 4 m"),
  two_forms,
  C(
    "those of the lower 2 ranks oblong-rhomboid",
    k("leaf_shape", em = large)
  ),
  C(
    "those of the upper 2 ranks much smaller and falcate-elliptic to falcate-ovate",
    "leaf | shape | smaller leaves"
  ),
  C(
    "the larger leaf form 3.5--10 x 1.2--3.5 cm",
    lw("leaf", "3.5--10 x 1.2--3.5 cm", em = large)
  ),
  C(
    "the smaller leaf form 0.6--1.4 x 0.3--0.8 cm",
    "leaf | size | smaller leaves"
  ),
  C("chartaceous to thinly coriaceous", k("leaf_constitution")),
  C("drying matt on upper surface", dried),
  C("lower side without conspicuous dot-glands", dots),
  C(
    "base cuneate to right-angled",
    k("leaf_base_shape"),
    "leaf | shape | base right-angled has no level"
  ),
  C("apex acute", k("leaf_apex_shape")),
  C(
    "midrib slightly or not thicker than lateral veins, flat on the upper side",
    midrib
  ),
  C(
    "lateral veins one pair arising from the very base of the leaf-blade and a third (unpaired) lateral vein arising from the midrib away from the base of the leaf-blade on the acroscopic side of the midrib, flat on upper side, elevated on lower side",
    veins
  ),
  C(
    "intercostal veins scalariform or forming a loosely tessellated network of flat to slightly raised pale fine-veins or obscure",
    fine_veins
  ),
  C(
    "glabrous to slightly hairy on the main veins on the lower side",
    k("leaf_hairs_adult_leaves")
  ),
  C(
    "stalk none or very short, 0--3 mm long",
    v("petiole_length", "0--3 mm"),
    "petiole | presence | none or very short"
  ),
  C(
    "Inflorescence a raceme or panicle with short side-branches, 1.5--8(--10) cm long",
    k("inflorescence_type"),
    v("inflorescence_length", "1.5--8(--10) cm")
  ),
  C(
    "in the axils of the large leaves",
    k("inflorescence_type", "in_the_axils", "axillary")
  ),
  C("axes rusty to pale brown fine-hairy", axes),
  unisexual,
  calyx("calyx pubescent outside, lobes 4", "4"),
  petals("petals 1.5--2 mm long", "1.5--2 mm"),
  stamens("stamens in male 1--1.5 mm long", "1--1.5 mm"),
  staminodes("replaced by staminodes in the female"),
  pistil("pistil in female 1--1.5 mm long", "1--1.5 mm"),
  styles("with 1 style"),
  C("replaced by pistil rudiments in the male", "pistillode | presence"),
  C("Fruit usually several per raceme", "fruit | count | per raceme"),
  C(
    "ellipsoid, 1.5--2.5 x 0.5--1 cm",
    k("fruit_shape"),
    lw("fruit", "1.5--2.5 x 0.5--1 cm")
  ),
  dry_smooth,
  C("ripening pinkish", k("fruit_colour"))
)

stilt <- function(q) {
  k("root_system_type", "stilt-roots", "stilt_roots", q = q)
}
combretocarpus <- taxon(
  "Combretocarpus",
  "genus",
  P(25),
  C("Trees", k("plant_growth_form")),
  C(
    "very rarely with small stilt-roots or pneumatophore (“breathing”) roots",
    stilt("very rarely"),
    "root | description | pneumatophores"
  ),
  C(
    "Bark invaginating finely and regularly into wood",
    "bark | description"
  ),
  C(
    "Leaves alternate, 2-ranked on the branches",
    k("leaf_phyllotaxis"),
    two_ranks("2-ranked")
  ),
  C("pinnately veined", "leaf | venation"),
  C(
    "Inflorescence paniculate, bisexual",
    k("inflorescence_type"),
    "inflorescence | sex"
  ),
  C("Flower bisexual", k("flower_structural_sex_type")),
  C("radially symmetrical", k("flower_perianth_symmetry")),
  C("3--4-merous", n("flower_perianth_merism", "3--4")),
  C(
    "petals free, linear, entire or sometimes laciniate",
    petal_fusion("free", "free"),
    petal_shape("linear"),
    "petals | division"
  ),
  C(
    "stamens free, inserted between the lobes of the disc",
    filament_fusion("free", "free"),
    "stamens | arrangement"
  ),
  C(
    "ovary inferior, 3-sided, 3(--4)-locular",
    k("flower_ovary_position", "inferior", "inferior"),
    n("flower_structural_carpels_count", "3(--4)"),
    "ovary | shape"
  ),
  C(
    "ovules 2 per carpel",
    n("flower_ovules_per_functional_carpel_count", "2")
  ),
  C("styles 3--4 and free", "styles | count"),
  C("disc annular, lobed", "disc | shape"),
  C(
    "Fruit a dry, 3(--4)-winged structure",
    k("fruit_fleshiness"),
    k("dispersal_appendage", "winged", "wings", note = "Wings of the fruit."),
    "fruit | description | dry winged fruit, no fruit type printed"
  ),
  C(
    "Seed solitary, narrow, spindle-shaped",
    n("seeds_per_fruit", "1"),
    k("seed_shape")
  )
)

rotundatus <- taxon(
  "Combretocarpus rotundatus",
  "species",
  region = region,
  P(25),
  habit(
    "Medium-sized or large tree to 40 m tall, 1 m diameter",
    "to 40 m",
    "to 1 m"
  ),
  C(
    "trunk base sometimes with small stilt- roots or (in swampy or water-logged sites) with mats of rust-brown “air roots” or (in drier sites) with short, slender, upright, rootlike pneumatophores",
    stilt("sometimes"),
    k("root_system_type", "air_roots", "aerial_roots", q = "sometimes"),
    "root | description | pneumatophores"
  ),
  C(
    "Bark grey-brown to brown, deeply fissured",
    k("bark_colour"),
    k("bark_texture")
  ),
  C("inner bark yellowish to reddish brown", "inner bark | colour"),
  C("Sapwood pale yellow", "sapwood | colour"),
  C(
    "Leaves broadly elliptic to ovate or nearly round, 8--14 x 5.5--9.5 cm",
    k("leaf_shape", "broadly elliptic to ovate"),
    lw("leaf", "8--14 x 5.5--9.5 cm"),
    "leaf | shape | nearly round"
  ),
  C("coriaceous", k("leaf_constitution")),
  C("base cuneate to obtuse", k("leaf_base_shape")),
  C("apex rounded", k("leaf_apex_shape")),
  C(
    "midrib flat to slightly raised on upper side, raised on lower side",
    midrib
  ),
  C(
    "lateral veins 6--10 pairs, flat on upper side, raised on lower side",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C(
    "intercostal veins forming a loose network of veins, often obscure",
    fine_veins
  ),
  C("glabrous", leaf_glabrous),
  C("stalk 7--14 mm long", v("petiole_length", "7--14 mm")),
  C(
    "Inflorescence of one or more panicles to 9 cm long arising from the leaf-axil",
    k("inflorescence_type", "panicles leaf-axil", "panicle axillary"),
    v("inflorescence_length", "to 9 cm")
  ),
  C("the base becoming tuberculate with age", "inflorescence | surface"),
  P(26),
  C("Flowers yellow", k("flower_colour")),
  C(
    "calyx-cup conical with 3 sides, 2.5--4 x 2 mm, glabrous",
    "calyx | shape",
    "calyx | size | cup"
  ),
  C(
    "lobes ovate, 2.5--3 x 1.5--2 mm",
    lw("flower_sepal", "2.5--3 x 1.5--2 mm", em = "calyx lobe"),
    "calyx | shape | lobes"
  ),
  C(
    "outside glabrous, inside scantily pale long-hairy",
    "calyx | indumentum"
  ),
  C(
    "petals c. 2 mm long, linear",
    v("flower_petal_length", "c. 2 mm"),
    petal_shape("linear")
  ),
  C("entire or laciniate (the divisions also linear)", "petals | division"),
  C(
    "stamens with filaments 2--2.5 mm long",
    v("flower_filament_length", "2--2.5 mm")
  ),
  C(
    "anthers ovoid, c. 0.3 mm long",
    v("flower_anther_length", "c. 0.3 mm"),
    "anthers | shape"
  ),
  C("styles 1--1.5 mm long", v("flower_style_length", "1--1.5 mm")),
  C(
    "Fruit 3(--4)-winged, 2--3 cm long, 1.5--2 cm wide",
    k("dispersal_appendage", "winged", "wings", note = "Wings of the fruit."),
    v("fruit_length", "2--3 cm"),
    v("fruit_width", "1.5--2 cm")
  ),
  C("wings semicircular, membranous", "fruit wings | shape"),
  C(
    "Seed solitary in each fruit, elongate to spindle-shaped",
    n("seeds_per_fruit", "1"),
    k("seed_shape", "spindle-shaped"),
    "seed | shape | elongate"
  ),
  S("Ecology"),
  C(
    "Keruntum trees coppice easily",
    k(
      "resprouting_capacity_non_fire_disturbance",
      "coppice_easily",
      "resprouts_after_non-fire_stem_loss"
    )
  )
)

own <- bind_rows(
  family,
  anisophyllea,
  beccariana,
  chartacea,
  corneri,
  disticha,
  ferruginea,
  globosa,
  impressinervia,
  nitida,
  rhomboidea,
  combretocarpus,
  rotundatus
)
no_flower <- c(
  "Anisophyllea globosa",
  "Anisophyllea impressinervia",
  "Anisophyllea nitida"
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = "accepted",
    flag = case_when(
      block == "Anisophyllea chartacea" ~
        "Female flowers and fruits unknown; nothing copied for them.",
      block %in% no_flower ~
        "Inflorescence and flowers unknown; nothing copied for them.",
      .default = NA_character_
    )
  ) |>
  bind_rows(tibble(
    block = "Anisophyllea glandulifolia",
    rank = "species",
    status = "excluded",
    flag = "Shown to be Driessenia microthrix (Melastomataceae), p. 25; not scored."
  ))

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
# The family's "drupe" excludes Combretocarpus, whose fruit is dry and winged.
# Organs the species text calls unknown (pp. 18, 22, 23) get no copied value.
copied <- filter(
  copied,
  !(block %in% no_flower & str_detect(trait, "^(flower|inflor|sex)")),
  !(block == "Anisophyllea chartacea" & str_detect(trait, "^(fruit|seed|sex)")),
  !(block == "Combretocarpus rotundatus" & trait == "fruit_type")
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
