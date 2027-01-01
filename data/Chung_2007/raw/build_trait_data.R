# Chung_2007: Cunoniaceae, Tree Flora of Sabah and Sarawak vol. 6,
# pp. 1-9.
#
# Input:   the clauses typed below from the text layer of Cunoniaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2008 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Chung_2007/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Chung_2007"
page_offset <- -6L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
leaflet <- "leaflet"
lateral <- "lateral leaflets"
largest <- "largest lateral leaflets"
terminal <- "terminal leaflet"
upper <- "upper leaflet surface"
lower <- "lower leaflet surface"
young <- "young twigs"
male <- "male flower"
female <- "female flower"
bisexual <- "bisexual flower"
raceme <- "raceme"
stipules <- "stipule | description"
stipule_hairs <- "stipule | indumentum"
axis_hairs <- "petiole and rachis | indumentum"
axis_shape <- "petiole and rachis | shape"
segments <- "rachis | size | between leaflet pairs"
notches <- "leaflet margin | count | notches"
petiolules <- "petiolules | size"
midrib <- "midrib | surface"
side_veins <- "lateral veins | surface"
dried <- "leaflet | colour | dried"
peduncle_hairs <- "peduncle | indumentum"
raceme_hairs <- "raceme axis | indumentum"
pairs_infl <- "inflorescence | count | pairs of dyads"
pedicel_hairs <- "pedicel | indumentum"
calyx_hairs <- "calyx lobes | indumentum"
calyx_kept <- "calyx lobes | persistence"
disc <- "disc | description"
pistillode <- "pistillode | description"
staminodes <- "staminodes | size"
ovary_hairs <- "ovary | indumentum"
style_shape_note <- "style | shape"
midrib_only <- "Hairs on the midrib only."
valves_note <- paste(
  "Capsule valve length scored as fruit length (Cheek_2012 question 4)."
)
tuft <- "A tuft of hairs at both ends of the seed."

level <- function(trait, x, q = NULL, em = NA, note = NA) {
  k(trait, x, x, q = q, em = em, note = note)
}
# Pairs of lateral leaflets. "(0--)", a leaf with one leaflet, is below the
# smallest value that leaflet_count allows, so it stays unmapped.
pairs <- function(x, q = NULL) {
  list(
    \(raw) {
      mutate(n("leaflet_count", x, em = lateral)(raw), unit = "pairs")
    },
    k("leaf_compoundness", "pairs_of_lateral_leaflets", "compound"),
    k(
      "leaf_lamina_division",
      "pairs_of_lateral_leaflets",
      "pinnately_compound",
      q = q
    )
  )
}
one_leaflet <- "leaf | division | one leaflet"
hairy <- function(trait, term, em = NA, q = NULL, note = NA) {
  k(trait, term, "hairy", em = em, q = q, note = note)
}
valves <- function(length) {
  list(
    v("fruit_length", length, note = valves_note),
    "fruit valves | size | width"
  )
}
hair_tuft <- function(q = NULL) {
  k("dispersal_appendage", "tuft_of_hairs", "hairs", q = q, note = tuft)
}

family <- taxon(
  "Cunoniaceae",
  "family",
  P(1),
  C("Trees or shrubs", k("plant_growth_form", "trees shrubs", "tree shrub")),
  C(
    "Twigs almost flat or angular when young, becoming terete with lenticels and longitudinal fissures when older",
    k("stem_shape", "flat angular", "flattened angular", em = young),
    level("stem_shape", "terete", em = "older twigs"),
    "twigs | surface | lenticels and fissures"
  ),
  C("Indumentum of simple hairs", "plant | indumentum"),
  C(
    "Stipules interpetiolar, one pair per node between petiole bases, triangular to ovate or almost orbicular, sometimes bifurcate to deeply divided at apex",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    stipules
  ),
  C(
    "Leaves opposite and decussate, imparipinnate, trifoliolate or unifoliolate, usually petiolate",
    level("leaf_phyllotaxis", "opposite"),
    level("leaf_arrangement", "decussate"),
    k(
      "leaf_lamina_division",
      "imparipinnate trifoliolate",
      "pinnately_compound trifoliate"
    ),
    k("leaf_petiole_presence", "petiolate", "petiole_present", q = "usually"),
    one_leaflet
  ),
  C(
    "Leaflets pinnately veined, margin crenate to serrate or entire",
    k(
      "leaf_margin",
      "crenate serrate entire",
      "toothed_crenate toothed_serrate entire",
      em = leaflet
    ),
    "leaflet | venation"
  ),
  C(
    "Inflorescences axillary or terminal, paniculate, thrysoid or racemose with a straight peduncle, or capitate",
    k(
      "inflorescence_type",
      "axillary terminal paniculate thrysoid racemose capitate",
      "axillary terminal panicle raceme head"
    ),
    "peduncle | shape"
  ),
  C(
    "Flowers radially symmetrical, occasionally protandrous, bisexual or unisexual (plants dioecious or polygamo-dioecious)",
    k(
      "flower_perianth_symmetry",
      "radially_symmetrical",
      "actinomorphic_general"
    ),
    level("flower_dichogamy", "protandrous", q = "occasionally"),
    level("flower_structural_sex_type", "bisexual unisexual"),
    k(
      "sex_type",
      "dioecious polygamo-dioecious",
      "dioecious polygamodioecious"
    )
  ),
  C(
    "sepals 3--6(--9), usually 4 or 5, imbricate, free or basally connate",
    n("flower_perianth_merism", "3--6(--9)"),
    level("flower_sepal_fusion", "free connate"),
    "sepals | arrangement"
  ),
  C(
    "petals as many as sepals, alternate with them",
    "petals | count"
  ),
  C(
    "stamens usually twice as many as sepals, alternipetalous ones often slightly longer than alternisepalous stamens, filaments usually slender and longer than petals",
    "stamens | count",
    "filaments | description"
  ),
  C(
    "anthers dorsifixed, versatile, opening longitudinally",
    level("flower_anther_attachment", "dorsifixed"),
    k("flower_anther_dehiscence", "longitudinally", "longitudinal_slit"),
    "anther | description | versatile"
  ),
  C(
    "disc free, annular or composed of segments, rarely adnate to the ovary, or absent",
    disc
  ),
  C(
    "ovary superior, (2--)3--5(--14)-carpellate, syncarpous, each carpel with its own free style",
    level("flower_ovary_position", "superior"),
    n("flower_structural_carpels_count", "(2--)3--5(--14)"),
    "ovary | fusion",
    "style | fusion"
  ),
  C(
    "styles often diverging and ending in a small inconspicuous stigma, or rarely with decurrent stigmas",
    "style | description",
    "stigma | description"
  ),
  C(
    "ovules (1--)2--many in each locule, often in two rows, placentation axile to pendulous",
    n("flower_ovules_per_functional_carpel_count", "(1--)2--many"),
    level("flower_gynoecium_placentation", "axile"),
    "ovule | arrangement"
  ),
  C(
    "Fruits dehicent, capsular, usually small",
    k("fruit_dehiscence", "dehicent", "dehiscent"),
    k("fruit_type", "capsular", "capsule"),
    "fruit | size"
  ),
  C(
    "Seeds small, glabrous or hairy; endosperm starchy",
    k("seed_surface_hairs", "glabrous hairy", "glabrous hairs"),
    "seed | description | endosperm"
  )
)

weinmannia <- taxon(
  "Weinmannia",
  "genus",
  P(2),
  C("Trees or shrubs", k("plant_growth_form", "trees shrubs", "tree shrub")),
  C("Branching not dichotomous", "plant | branching"),
  C(
    "Twigs sometimes slightly thickened or flattened at nodes, often with prominent pale lenticels",
    "twigs | shape",
    "twigs | surface | lenticels"
  ),
  C(
    "Stipules elliptic, ovate, orbicular to subreniform, often caducous and leaving a prominent annular scar at the node; in young shoots, a pair of opposite stipules often salverform and amplexicaul",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    stipules
  ),
  C(
    "Terminal and lateral vegetative buds enclosed by a pair of bud scales (stipules)",
    "bud | description"
  ),
  C(
    "Leaves with 1-13 pairs of sessile or subsessile, opposite lateral leaflets or rarely unifoliolate",
    pairs("1--13", q = "usually"),
    one_leaflet
  ),
  C("petiole and rachis sometimes winged", axis_shape),
  C(
    "leaflets chartaceous to coriaceous, glabrous or sparsely to densely pubescent",
    level("leaf_constitution", "chartaceous coriaceous", em = leaflet),
    k(
      "leaf_hairs_adult_leaves",
      "glabrous pubescent",
      "glabrous hairy",
      em = leaflet
    )
  ),
  C(
    "lateral ones often with an unequal base, frequently smaller than the terminal leaflets",
    k("leaf_base_shape", "unequal", "oblique", q = "often", em = lateral),
    "leaflet | size"
  ),
  C(
    "domatia absent; blades with or without multicellular trichome bases",
    "domatia | presence",
    "leaflet | surface"
  ),
  C(
    "margin toothed or crenulate",
    k(
      "leaf_margin",
      "toothed crenulate",
      "toothed toothed_crenate",
      em = leaflet
    )
  ),
  C(
    "Inflorescences composed of racemes",
    k("inflorescence_type", "racemes", "raceme")
  ),
  C("arranged in groups of two", "inflorescence | arrangement"),
  P(3),
  C(
    "(diads) or four (tetrads) born on a sterile axis (= peduncle), which is either axillary and often inserted in series at distal node(s), or terminal, or a combination of these",
    level("inflorescence_type", "axillary terminal"),
    "inflorescence | arrangement"
  ),
  C(
    "individual racemes with up to 100 or more flowers",
    "raceme | count | flowers"
  ),
  C(
    "Flowers unisexual or bisexual, pedicellate, 4-merous",
    level("flower_structural_sex_type", "unisexual bisexual"),
    n("flower_perianth_merism", "4"),
    "pedicel | presence"
  ),
  C(
    "buds inserted singly or in small fascicles, each bud or fascicle subtended by a carinate, often caducous bract",
    "flower bud | arrangement",
    "bract | description"
  ),
  C(
    "calyx lobes 4, aestivation imbricate",
    "calyx lobes | arrangement"
  ),
  C(
    "petals 4, usually elliptic, ovate or obovate, base constricted, apex rounded or irregularly emarginate, membranous, often ciliolate",
    k(
      "flower_petal_shape",
      "elliptic ovate obovate",
      "elliptical ovate obovate",
      q = "usually"
    ),
    "petal apex | shape",
    "petal | texture",
    "petal | indumentum"
  ),
  C(
    "stamens twice as many as calyx lobes, filaments filiform",
    "stamens | count",
    "filaments | shape"
  ),
  C(
    "anthers broadly cordate, deeply incised at base and apiculate at apex",
    "anther | shape"
  ),
  C(
    "disc divided into 8 free lobes alternating with the filaments, each lobe oblong to obcuneate, sometimes broadly oblong with flanges on either side, usually glabrous",
    disc
  ),
  C(
    "gynoecium 2-carpellate, with the carpels fused at the level of ovary",
    n("flower_structural_carpels_count", "2"),
    "ovary | fusion"
  ),
  C(
    "ovary ovoid, 2-locular, styles 2, free, subulate, glabrous, furrowed on adaxial side",
    style_shape("subulate"),
    "ovary | shape",
    "style | fusion",
    "style | indumentum"
  ),
  C(
    "stigmas terminal, small or sometimes capitate and papillose",
    "stigma | shape"
  ),
  C(
    "ovules 8--16 per locule",
    n("flower_ovules_per_functional_carpel_count", "8--16")
  ),
  C(
    "Fruits septifragal capsules dehiscing from the apex; free central column often present",
    k("fruit_type", "capsules", "capsule"),
    k("fruit_dehiscence", "dehiscing", "dehiscent"),
    "fruit | description | central column"
  ),
  C(
    "valves coriaceous, boat-shaped, with a dark exocarp and smooth, yellow endocarp with extended margins",
    level("fruit_constitution", "coriaceous", em = "fruit valves"),
    "fruit valves | shape",
    "fruit | colour | outer and inner layers"
  ),
  C(
    "styles usually persistent; calyx lobes persistent or not",
    "style | persistence",
    calyx_kept
  ),
  C(
    "Seeds elliptic in outline and circular in transverse section, minutely sculptured",
    "seed | shape | outline and section",
    "seed | surface"
  ),
  C(
    "usually with a tuft of hairs at each end or sometimes hairy all over (outside Borneo)",
    hair_tuft("usually"),
    "seed | indumentum | hairy all over, outside Borneo"
  )
)

aphanoneura <- taxon(
  "Weinmannia aphanoneura",
  "species",
  region = region,
  P(4),
  C(
    "Tree or shrub, 2--20 m tall, to 35 cm diameter",
    level("plant_growth_form", "tree shrub"),
    v("plant_height", "2--20 m"),
    v("stem_diameter", "to 35 cm")
  ),
  C(
    "Bark dark brown, scaly; inner bark brownish",
    k("bark_colour", "dark_brown", "brown_dark"),
    "bark | texture | scaly",
    "inner bark | colour"
  ),
  C("Sapwood pale yellow", "sapwood | colour"),
  C(
    "Twigs adpressed puberulent or glabrescent when young, becoming glabrous with numerous lenticels and prominent leaf scars when older",
    hairy("stem_hairs", "puberulent", em = young),
    level("stem_hairs", "glabrous", em = "older twigs"),
    "twigs | surface | lenticels and leaf scars"
  ),
  C(
    "Stipules often persistent at distal nodes, suborbicular, usually flat, to 1.7 x 1.9 cm",
    v("leaf_stipule_length", "to 1.7 cm"),
    v("leaf_stipule_width", "to 1.9 cm"),
    stipules
  ),
  C(
    "(rarely spathulate, c. 0.6 x 0.4 cm)",
    "stipule | size | rare form"
  ),
  C(
    "abaxial surface glabrous or strigose towards the base, adaxial surface glabrous",
    stipule_hairs
  ),
  C(
    "Leaves with (0--)1--4(--5) pairs of lateral leaflets, to 16 cm long",
    pairs("1--4(--5)", q = "usually"),
    one_leaflet,
    v("leaf_length", "to 16 cm", em = "compound leaf")
  ),
  C(
    "petiole and rachis semiterete, flat, slightly ridged or channelled above, sometimes narrowly winged, wings extending to 1 mm on either side of midline, glabrous or tomentose",
    axis_shape,
    axis_hairs
  ),
  C("petioles 0.7--2.8 cm long", v("petiole_length", "0.7--2.8 cm")),
  C("rachis segments between pairs of leaflets 0.5--1.9 cm long", segments),
  C(
    "leaflets coriaceous, not bullate",
    level("leaf_constitution", "coriaceous", em = leaflet),
    "leaflet | surface | not bullate"
  ),
  C(
    "margin flat or slightly recurved, crenate, with 6--11 notches on each side of the largest lateral leaflets",
    k(
      "leaf_margin_posture",
      "flat recurved",
      "flat revolute",
      em = leaflet
    ),
    k("leaf_margin", "crenate", "toothed_crenate", em = leaflet),
    notches
  ),
  C(
    "glabrous except for some hairs on midrib below",
    hairy(
      "leaf_hairs_adult_leaves",
      "hairs_on_midrib",
      em = lower,
      note = midrib_only
    )
  ),
  C(
    "sometimes shiny above",
    level("leaf_surface_reflectivity", "shiny", q = "sometimes", em = upper)
  ),
  C("drying chestnut below, grey or dark chestnut above", dried),
  C("lateral leaflets almost sessile, drying chesnut-brown", petiolules, dried),
  C(
    "narrowly elliptic or narrowly obovate, largest 2.4--7 x 0.6--1.9 cm",
    k(
      "leaf_shape",
      "narrowly_elliptic narrowly_obovate",
      "narrowly_elliptical narrowly_obovate",
      em = lateral
    ),
    lw("leaflet", "2.4--7 x 0.6--1.9 cm", em = largest)
  ),
  C(
    "base cuneate, unequal, apex acute to obtuse",
    k("leaf_base_shape", "cuneate unequal", "cuneate oblique", em = lateral),
    level("leaf_apex_shape", "acute obtuse", em = lateral)
  ),
  C(
    "terminal leaflets narrowly elliptic to obovate, 3--9.4 x 0.7--2.7 cm",
    k(
      "leaf_shape",
      "narrowly_elliptic obovate",
      "narrowly_elliptical obovate",
      em = terminal
    ),
    lw("leaflet", "3--9.4 x 0.7--2.7 cm", em = terminal)
  ),
  C(
    "base narrowly cuneate to attenuate, apex acute to obtuse",
    level("leaf_base_shape", "cuneate attenuate", em = terminal),
    level("leaf_apex_shape", "acute obtuse", em = terminal)
  ),
  C(
    "midrib prominent below, slightly sunken above; lateral and intercostal veins flat on both surfaces",
    midrib,
    side_veins
  ),
  C("petiolules of 0.3--1.2 cm long", petiolules),
  C("Inflorescences usually of 1 or 2 pairs of opposite dyads", pairs_infl),
  C(
    "peduncles 0.3--1.9 cm long, glabrous or adpressed puberulent",
    v("inflorescence_peduncle_length", "0.3--1.9 cm"),
    peduncle_hairs
  ),
  C(
    "individual racemes 7--8(--14) cm long, axes puberulent, rarely tomentose",
    v("inflorescence_length", "7--8(--14) cm", em = raceme),
    raceme_hairs
  ),
  C(
    "Flowers unisexual",
    level("flower_structural_sex_type", "unisexual")
  ),
  C(
    "pedicels 1.8--3.6 mm long, puberulous",
    v("pedicel_length", "1.8--3.6 mm"),
    pedicel_hairs
  ),
  C(
    "calyx lobes 0.5--0.8 x 0.4--0.9 mm, glabrous",
    lw("flower_sepal", "0.5--0.8 x 0.4--0.9 mm", em = "calyx lobe"),
    calyx_hairs
  ),
  C(
    "petals oblong or irregularly obovate, 1.2--1.5 x 0.7--0.8 mm, apex rounded or emarginate",
    petal_shape("oblong obovate"),
    lw("flower_petal", "1.2--1.5 x 0.7--0.8 mm"),
    "petal apex | shape"
  ),
  C(
    "disc lobes 0.3--0.5 mm long, oblong and discrete or with thin flanges forming an almost continuous disc",
    "disc | size",
    disc
  ),
  C(
    "Male flowers: filaments 2.1--2.6 mm long",
    v("flower_filament_length", "2.1--2.6 mm", em = male)
  ),
  C(
    "pistillodes 0.5--0.7 mm long, pubescent, styles 0.1--0.2 mm long, incurved",
    "pistillode | size",
    pistillode
  ),
  C("Female flowers: staminodes to 1.7 mm long", staminodes),
  C(
    "ovary c. 1 mm long, densely pubescent",
    v("flower_ovary_length", "c. 1 mm", em = female),
    ovary_hairs
  ),
  C(
    "styles c. 1.8 mm long, straight",
    v("flower_style_length", "c. 1.8 mm", em = female),
    style_shape_note
  ),
  C(
    "Fruit valves 2.5--3.5 x 1.3--1.5 mm at dehiscence",
    valves("2.5--3.5 mm")
  ),
  C(
    "exocarp pubescent",
    hairy("fruit_surface_hairs", "pubescent")
  ),
  C("calyx lobes persistent", calyx_kept),
  C(
    "Seeds c. 0.9 mm long, with a tuft of hairs at both ends",
    v("seed_length", "c. 0.9 mm"),
    hair_tuft()
  )
)

clemensiae <- taxon(
  "Weinmannia clemensiae",
  "species",
  region = region,
  P(7),
  C(
    "Treelet or small tree, 1.5--10 m tall",
    k("plant_growth_form", "treelet tree", "tree"),
    v("plant_height", "1.5--10 m")
  ),
  C(
    "Twigs (young) densely tomentose-velutinous",
    hairy("stem_hairs", "tomentose-velutinous", em = young)
  ),
  C(
    "Stipules usually caducous, almost orbicular, to 1 x 1.2 cm",
    v("leaf_stipule_length", "to 1 cm"),
    v("leaf_stipule_width", "to 1.2 cm"),
    stipules
  ),
  C(
    "abaxial surface densely sericeous towards the base, adaxial surface velutinous",
    stipule_hairs
  ),
  C(
    "Leaves with 6--13 pairs of lateral leaflets, to 13 cm; long",
    pairs("6--13"),
    v("leaf_length", "to 13 cm", em = "compound leaf")
  ),
  C(
    "petiole and rachis terete, not winged, densely tomentose-velutinous",
    axis_shape,
    axis_hairs
  ),
  C("petioles 0.5--1 cm long", v("petiole_length", "0.5--1 cm")),
  C("rachis segments between pairs of leaflets 0.4--0.9 cm long", segments),
  C(
    "leaflets coriaceous, bullate",
    level("leaf_constitution", "coriaceous", em = leaflet),
    "leaflet | surface | bullate"
  ),
  C(
    "margin strongly recurved and often rolled, usually obscurely crenate with 5--7 notches on each side of the largest lateral leaflets",
    k("leaf_margin_posture", "recurved", "revolute", em = leaflet),
    k(
      "leaf_margin",
      "crenate",
      "toothed_crenate",
      q = "usually",
      em = leaflet
    ),
    notches
  ),
  C(
    "sparsely to densely pubescent below, puberulent above or glabrous",
    hairy("leaf_hairs_adult_leaves", "pubescent", em = lower),
    k(
      "leaf_hairs_adult_leaves",
      "puberulent glabrous",
      "hairy glabrous",
      em = upper
    )
  ),
  C("midrib sericeous", "midrib | indumentum"),
  C(
    "lateral leaflets sessile, inserted almost at 90° to the rachis",
    petiolules,
    "leaflet | arrangement"
  ),
  C(
    "elliptic or almost oblong, largest 1.4--2.7 x 0.6--1 cm, proximal leaflets smaller",
    k("leaf_shape", "elliptic oblong", "elliptical oblong", em = lateral),
    lw("leaflet", "1.4--2.7 x 0.6--1 cm", em = largest),
    "leaflet | size"
  ),
  C(
    "base rounded to cordate, symmetrical, apex broadly acute",
    level("leaf_base_shape", "rounded cordate", em = lateral),
    level("leaf_apex_shape", "acute", em = lateral)
  ),
  C(
    "terminal leaflet elliptic, 1.9--3.3 x 0.7--1 cm",
    k("leaf_shape", "elliptic", "elliptical", em = terminal),
    lw("leaflet", "1.9--3.3 x 0.7--1 cm", em = terminal)
  ),
  C(
    "base rounded to rarely cordate, apex acute",
    level("leaf_base_shape", "rounded", q = "usually", em = terminal),
    level("leaf_base_shape", "cordate", q = "rarely", em = terminal),
    level("leaf_apex_shape", "acute", em = terminal)
  ),
  C(
    "midrib prominent below, sunken above; lateral veins almost at 90° angle to midrib, prominent below; intercostal venation obscure",
    midrib,
    side_veins,
    "lateral veins | arrangement | angle to the midrib"
  ),
  C("petiolules of 0.3--0.5 cm long", petiolules),
  C("Inflorescence of 1 pair of opposite dyads", pairs_infl),
  C(
    "peduncles 0.3--0.7 cm long, densely tomentose-velutinous",
    v("inflorescence_peduncle_length", "0.3--0.7 cm"),
    peduncle_hairs
  ),
  C(
    "individual racemes to 10.5 cm long, axes densely tomentose-velutinous",
    v("inflorescence_length", "to 10.5 cm", em = raceme),
    raceme_hairs
  ),
  C(
    "Flowers unisexual (or sometimes ?bisexual)",
    level("flower_structural_sex_type", "unisexual", q = "usually"),
    "flower | sex | doubtfully bisexual"
  ),
  C(
    "pedicels 1--1.5 mm long, with short erect hairs",
    v("pedicel_length", "1--1.5 mm"),
    pedicel_hairs
  ),
  C(
    "calyx lobes 0.8--0.9 x 0.6--0.8 mm, hirsute",
    lw("flower_sepal", "0.8--0.9 x 0.6--0.8 mm", em = "calyx lobe"),
    calyx_hairs
  ),
  C(
    "petals obovate to almost orbicular, 1.1--1.5 x 1--1.1 mm, apex rounded",
    petal_shape("obovate orbicular"),
    lw("flower_petal", "1.1--1.5 x 1--1.1 mm"),
    "petal apex | shape"
  ),
  C(
    "disc lobes oblong or broadly oblong, 0.4--0.5 mm long",
    "disc | size",
    disc
  ),
  C(
    "Male flowers: filaments c. 2.5 mm long",
    v("flower_filament_length", "c. 2.5 mm", em = male)
  ),
  C(
    "pistillodes c. 0.6 mm long, densely pubescent, styles 0.1 mm long, incurved",
    "pistillode | size",
    pistillode
  ),
  C("Female flowers: staminodes to 1.9 mm long", staminodes),
  C(
    "ovary 1.5--2 mm long, densely pubescent",
    v("flower_ovary_length", "1.5--2 mm", em = female),
    ovary_hairs
  ),
  C(
    "styles c. 1 mm long, straight, pubescent at base",
    v("flower_style_length", "c. 1 mm", em = female),
    style_shape_note,
    "style | indumentum"
  ),
  C(
    "Fruit valves 3.7--4.5 x 1.8--2.2 mm at dehiscence",
    valves("3.7--4.5 mm")
  ),
  C(
    "exocarp densely pubescent",
    hairy("fruit_surface_hairs", "pubescent")
  ),
  C("calyx lobes persistent", calyx_kept),
  C(
    "Seeds (immature) c. 0.9 mm long, with tuft of hairs at both ends",
    "seed | size | immature seeds",
    hair_tuft()
  )
)

fraxinea <- taxon(
  "Weinmannia fraxinea",
  "species",
  region = region,
  P(8),
  C(
    "Tree to 25(--40) m tall with small thick buttresses",
    level("plant_growth_form", "tree"),
    v("plant_height", "to 25(--40) m"),
    k("stem_base_form", "buttresses", "buttressed")
  ),
  C(
    "Bark grey to dark brown, smooth and lenticellate to fissured and scaly",
    k("bark_colour", "grey dark_brown", "grey brown_dark"),
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    "bark | surface | lenticels and scales"
  ),
  C(
    "inner bark red-brown, fibrous with cream wedges outwards",
    "inner bark | colour",
    "inner bark | texture"
  ),
  C("Sapwood white", "sapwood | colour"),
  C(
    "Twigs puberulent to tomentose, rarely glabrous when young, glabrescent and with numerous lenticels when older",
    hairy("stem_hairs", "puberulent tomentose", em = young, q = "usually"),
    level("stem_hairs", "glabrous", em = young, q = "rarely"),
    "twigs | surface | lenticels"
  ),
  C(
    "Stipules often caducous, almost orbicular, subreniform or broadly spathulate, 0.8--1.5 x 0.8--1.8 cm",
    lw("leaf_stipule", "0.8--1.5 x 0.8--1.8 cm"),
    stipules
  ),
  C(
    "abaxial surface strigose towards the base, adaxial surface glabrous",
    stipule_hairs
  ),
  C(
    "Leaves with (0--)1--8 pairs of lateral leaflets, 5.5--15.5 cm long",
    pairs("1--8", q = "usually"),
    one_leaflet,
    v("leaf_length", "5.5--15.5 cm", em = "compound leaf")
  ),
  C(
    "petiole and rachis terete, not winged, glabrous to tomentose-velutinous",
    axis_shape,
    axis_hairs
  ),
  C("petioles 1--3 cm long", v("petiole_length", "1--3 cm")),
  C("rachis segments between pairs of leaflets 1--2.5 cm long", segments),
  C(
    "leaflets chartaceous to subcoriaceous, not bullate",
    k(
      "leaf_constitution",
      "chartaceous subcoriaceous",
      "chartaceous coriaceous",
      em = leaflet
    ),
    "leaflet | surface | not bullate"
  ),
  C(
    "margin flat or slightly recurved, rounded or triangular crenate, with 8--14 notches on each side in the largest lateral leaflets",
    k(
      "leaf_margin_posture",
      "flat recurved",
      "flat revolute",
      em = leaflet
    ),
    k("leaf_margin", "crenate", "toothed_crenate", em = leaflet),
    notches
  ),
  C(
    "glabrous except for hirsute hairs on midrib below and sometimes also above towards base",
    hairy(
      "leaf_hairs_adult_leaves",
      "hairs_on_midrib",
      em = lower,
      note = midrib_only
    ),
    "leaflet | indumentum | upper midrib"
  ),
  C(
    "sometimes almost shiny above",
    level("leaf_surface_reflectivity", "shiny", q = "sometimes", em = upper)
  ),
  C("drying greenish brown", dried),
  C(
    "lateral leaflets almost sessile, lanceolate to narrowly elliptic or narrowly ovate to ovate",
    k(
      "leaf_shape",
      "lanceolate narrowly_elliptic narrowly_ovate ovate",
      "lanceolate narrowly_elliptical narrowly_ovate ovate",
      em = lateral
    ),
    petiolules
  ),
  C(
    "largest (2.2--)4.2--8.5(--12) x (0.8--)1.2--3.5(--4.5) cm (proximal leaflets usually smaller than distal ones)",
    lw(
      "leaflet",
      "(2.2--)4.2--8.5(--12) x (0.8--)1.2--3.5(--4.5) cm",
      em = largest
    ),
    "leaflet | size"
  ),
  C(
    "base rounded to cuneate, unequal, apex narrowly acute to acuminate",
    k(
      "leaf_base_shape",
      "rounded cuneate unequal",
      "rounded cuneate oblique",
      em = lateral
    ),
    level("leaf_apex_shape", "acute acuminate", em = lateral)
  ),
  C(
    "terminal leaflets narrowly elliptic to narrowly ovate, 2.5--10 x 1--3.3 cm",
    k(
      "leaf_shape",
      "narrowly_elliptic narrowly_ovate",
      "narrowly_elliptical narrowly_ovate",
      em = terminal
    ),
    lw("leaflet", "2.5--10 x 1--3.3 cm", em = terminal)
  ),
  C(
    "base attenuate, apex acuminate",
    level("leaf_base_shape", "attenuate", em = terminal),
    level("leaf_apex_shape", "acuminate", em = terminal)
  ),
  C(
    "midrib prominent below, sunken above; lateral and intercostal veins slightly prominent below, almost flat above",
    midrib,
    side_veins
  ),
  C("petiolules of 0.3--1.5 cm long", petiolules),
  C(
    "Inflorescences 1--3 of opposite pairs of lateral dyads or tetrads",
    pairs_infl
  ),
  C(
    "peduncles 0.3--1.8 cm long, minutely puberulent to tomentose",
    v("inflorescence_peduncle_length", "0.3--1.8 cm"),
    peduncle_hairs
  ),
  C(
    "individual racemes 7.5--15 cm long, axes minutely puberulent to tomentose",
    v("inflorescence_length", "7.5--15 cm", em = raceme),
    raceme_hairs
  ),
  C(
    "Flowers unisexual or bisexual",
    level("flower_structural_sex_type", "unisexual bisexual")
  ),
  C(
    "pedicels (1.1--)1.5--3 mm long, minutely hairy",
    v("pedicel_length", "(1.1--)1.5--3 mm"),
    pedicel_hairs
  ),
  C(
    "calyx lobes triangular, 0.6--0.9 mm long, hirsute at base",
    v("flower_sepal_length", "0.6--0.9 mm", em = "calyx lobe"),
    "calyx lobes | shape",
    calyx_hairs
  ),
  C(
    "petals oblong to obovate, 1.1--1.8 x 0.7--1.2 mm, apex rounded or rarely emarginate",
    petal_shape("oblong obovate"),
    lw("flower_petal", "1.1--1.8 x 0.7--1.2 mm"),
    "petal apex | shape"
  ),
  C(
    "disc lobes free and oblong, 0.2--0.5 mm long, or rarely forming an almost complete ring",
    "disc | size",
    disc
  ),
  C(
    "Male flowers: filaments c. 2.9 mm long",
    v("flower_filament_length", "c. 2.9 mm", em = male)
  ),
  C(
    "pistillodes c. 0.5 mm long, densely pubescent, styles c. 0.1 mm, incurved",
    "pistillode | size",
    pistillode
  ),
  C("Female flowers: staminodes 0.6--1.2 mm long", staminodes),
  C(
    "ovary 0.6--1.2 mm long, densely pubescent",
    v("flower_ovary_length", "0.6--1.2 mm", em = female),
    ovary_hairs
  ),
  C(
    "styles 1--1.3 mm long, straight",
    v("flower_style_length", "1--1.3 mm", em = female),
    style_shape_note
  ),
  C(
    "Bisexual flowers: filaments 3--3.5 mm long",
    v("flower_filament_length", "3--3.5 mm", em = bisexual)
  ),
  C(
    "ovary 0.6--0.8 mm long, pubescent",
    v("flower_ovary_length", "0.6--0.8 mm", em = bisexual),
    ovary_hairs
  ),
  C(
    "styles 1.5--2 mm long, straight",
    v("flower_style_length", "1.5--2 mm", em = bisexual),
    style_shape_note
  ),
  C(
    "Fruit valves 2.5--4(--6) x 1.5--2(--3.1) mm at dehiscence",
    valves("2.5--4(--6) mm")
  ),
  C(
    "exocarp pubescent",
    hairy("fruit_surface_hairs", "pubescent")
  ),
  C("calyx lobes usually persistent", calyx_kept),
  C(
    "Seeds 0.8--1.1 mm long, with a tuft of hairs at both ends, hairs to 2 mm long",
    v("seed_length", "0.8--1.1 mm"),
    hair_tuft(),
    "seed | indumentum | hair length"
  ),
  P(1),
  S("Ecology"),
  C(
    "in Borneo (Mt. Kinabalu) beetles and flies were observed visiting flowers of W. fraxinea",
    k(
      "flower_visitor",
      "beetles flies",
      "beetle fly",
      note = "From the Ecology paragraph of the family."
    )
  )
)

own <- bind_rows(family, weinmannia, aphanoneura, clemensiae, fraxinea)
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
  filter(
    with_pages,
    rank %in% c("family", "genus"),
    source_section == "Description"
  ),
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
