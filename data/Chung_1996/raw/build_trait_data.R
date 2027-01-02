# Chung_1996: Erythroxylaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 167-174.
#
# Input:   the clauses typed below from the text layer of Erythroxylaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Chung_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Chung_1996"
page_offset <- 160L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
upper <- "upper surface"
lower <- "lower surface"
lobe <- "calyx lobe"
short_styled <- "short-styled flower"
long_styled <- "long-styled flower"
veins <- "lateral veins | description"
cross_veins <- "intercostal veins | description"
midrib <- "midrib | surface"
clusters <- "flower | arrangement | flowers in a cluster"
tube_size <- "staminal tube | size"
fruit_section <- "fruit | description | triangular in cross-section"
chambers <- "fruit | division | fertile and sterile chambers"
endosperm <- "seed | description | endosperm"
tip <- "leaf apex | description | outermost tip"
petiole_hairs <- "petiole | indumentum"
pedicel_hairs <- "pedicel | indumentum"
locules <- "Ovary locules scored as carpels (one locule per carpel)."
maximum <- "Printed after the height; read as a maximum."

family <- taxon(
  "Erythroxylaceae",
  "family",
  P(167),
  C("Shrubs or trees", k("plant_growth_form", "shrubs trees", "shrub tree")),
  C(
    "Stipules intrapetiolar, rarely extrapetiolar, completely fused or rarely bifid, often caducous",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    "stipule | arrangement",
    "stipule | fusion",
    "stipule | persistence"
  ),
  C(
    "Leaves alternate (distichous) or rarely opposite (Aneulophus), simple, entire",
    k("leaf_phyllotaxis", "alternate", "alternate", q = "usually"),
    k(
      "leaf_phyllotaxis",
      "opposite",
      "opposite",
      q = "rarely",
      note = "Aneulophus, an African genus."
    ),
    k("leaf_arrangement", "distichous", "distichous", q = "usually"),
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_margin", "entire", "entire")
  ),
  C(
    "Flowers axillary, solitary or in clusters, bisexual, heterostylous (with short- and long-styled forms), 5-merous, radially symmetrical",
    k("inflorescence_type", "axillary solitary", "axillary solitary"),
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    n("flower_perianth_merism", "5"),
    k(
      "flower_perianth_symmetry",
      "radially_symmetrical",
      "actinomorphic_general"
    ),
    clusters,
    "style | description | heterostylous"
  ),
  C(
    "calyx campanulate, lobes 5, imbricate or valvate, persistent",
    "calyx | shape",
    "calyx lobes | arrangement",
    "calyx lobes | persistence"
  ),
  C(
    "petals 5, free, caducous, imbricate or involute in bud, usually with a ligular appendage near the base on the inner side",
    petal_fusion("free", "free"),
    "petal | persistence",
    "petal | arrangement",
    "petal | description | ligular appendage"
  ),
  C(
    "stamens 10, in two whorls of 5, filaments connate at least at the base",
    n("flower_fertile_stamens_count", "10"),
    n("flower_androecium_structural_whorls_count", "2"),
    filament_fusion("connate", "connate")
  ),
  C(
    "anthers basifixed, 2-locular, dehiscing longitudinally",
    k("flower_anther_attachment", "basifixed", "basifixed"),
    k("flower_anther_dehiscence", "longitudinally", "longitudinal_slit"),
    "anther | division | 2 chambers"
  ),
  C("disc absent", "disc | presence"),
  C(
    "ovary superior, mostly 3-carpellate, 3-locular with 2 of the locules usually sterile, fertile locule 1- or 2-ovulate",
    k("flower_ovary_position", "superior", "superior"),
    n("flower_structural_carpels_count", "3", q = "mostly"),
    n("flower_ovules_per_functional_carpel_count", "1--2"),
    "ovary | description | sterile chambers"
  ),
  C(
    "styles 3, erect, free or partly connate, stigmas capitate (often oblique) or clavate",
    "style | count",
    "style | fusion",
    "stigma | shape"
  ),
  C("ovules pendulous, anatropous", "ovules | description"),
  C("Fruit a drupe", k("fruit_type", "drupe", "drupe")),
  C(
    "endocarp hard",
    k("fruit_constitution", "hard", "hard", em = "endocarp")
  ),
  C("Seeds with or seldom without endosperm; embryo straight", endosperm)
)

erythroxylum <- taxon(
  "Erythroxylum",
  "genus",
  P(168),
  C("Shrubs or trees", k("plant_growth_form", "shrubs trees", "shrub tree")),
  C(
    "Young twigs flattened, usually becoming terete when older",
    k("stem_shape", "flattened", "flattened", em = "young twigs"),
    k("stem_shape", "terete", "terete", em = "older twigs", q = "usually")
  ),
  C(
    "small distichous bracts (ramenta) often found at the base of lateral twigs and between the leaves",
    "ramenta | description"
  ),
  C(
    "Stipules small, entire, rarely two-lobed, often 2-keeled below, sometimes emarginate or 2-dentate at apex, caducous and leaving a distinct scar",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    "stipule | shape",
    "stipule | persistence"
  ),
  C(
    "Leaves alternate (distichous), involute in bud, pinnately veined",
    k("leaf_phyllotaxis", "alternate", "alternate"),
    k("leaf_arrangement", "distichous", "distichous"),
    "leaf | description | rolled in bud",
    "leaf | venation"
  ),
  C("midrib often sunken above, prominent below", midrib),
  C(
    "lateral veins numerous, fine, joining and forming marginal loops and anastomosing irregularly with the intermediate lateral, intercostal, and intramarginal veins to form a distintive reticulate venation",
    veins
  ),
  C("petioles articulate at the base", "petiole | description"),
  C(
    "Flowers appearing as the leaves mature, subtended by bracts",
    "flower | phenology | with the new leaves",
    "bract | presence"
  ),
  C(
    "pedicels thickened under the calyx, mostly angular, with 2 bracteoles at the base",
    "pedicel | shape",
    "bracteole | count"
  ),
  C(
    "calyx lobes imbricate in bud, persistent",
    "calyx lobes | arrangement",
    "calyx lobes | persistence"
  ),
  C(
    "petals alternating with the calyx lobes, with a 3-lobed, ligule-like appendage inserted on the apex of the claw",
    "petal | arrangement",
    "petal | description | ligular appendage"
  ),
  C(
    "stamens 10, arranged in 2 whorls of 5, persistent, filaments connate into a persistent staminal tube at base, outermost alternate with the petals, arising directly from the staminal tube, innermost sometimes ventral to the obtuse or dentate rim of the staminal tube",
    n("flower_fertile_stamens_count", "10"),
    n("flower_androecium_structural_whorls_count", "2"),
    filament_fusion("connate", "connate"),
    "stamens | arrangement",
    "stamens | persistence"
  ),
  C(
    "anthers ellipsoid, basifixed, cordate at the base",
    k("flower_anther_attachment", "basifixed", "basifixed"),
    "anther | shape"
  ),
  C(
    "ovary (1--)3-locular, only one locule fertile, with 1 ovule",
    n("flower_structural_carpels_count", "(1--)3", note = locules),
    n("flower_ovules_per_functional_carpel_count", "1"),
    "ovary | description | sterile chambers"
  ),
  C(
    "styles 3, erect, free or partly connate, stigmas capitate (often oblique) or clavate, rounded or rarely acute",
    "style | count",
    "style | fusion",
    "stigma | shape"
  ),
  C(
    "Fruit a drupe, 3-locular, with one containing a seed, the other two empty but enlarged",
    k("fruit_type", "drupe", "drupe"),
    n("seeds_per_fruit", "1"),
    chambers
  ),
  C(
    "mesocarp pulpy",
    k("fruit_constitution", "pulpy", "fleshy", em = "mesocarp")
  ),
  C(
    "endocarp hard and connate into a 3-locular pyrene",
    k("fruit_constitution", "hard", "hard", em = "endocarp")
  ),
  C(
    "Seeds flattened; with or without endosperm; testa thin-coriaceous; embryo oblong, straight, erect, cotyledons flat to planoconvex, radicle distinct, pointing towards the fruit apex",
    "seed | shape | flattened",
    endosperm,
    "seed | texture | testa"
  )
)

# Three forms are described only in keys. By the rule for infraspecific taxa the
# text of the two forms of E. cuneatum is kept and not scored. Forma calcicola,
# in the key to species, is the only text on E. iwahigense: scored in full, like
# a species described only in a key (user, 2027-01-01; #408).
annotation <- "section | text | key annotation of a form; not scored"

calcicola <- taxon(
  "Erythroxylum iwahigense forma calcicola",
  "forma",
  region = region,
  P(169),
  # the key line adds the habit; the flowers and pedicels repeat the description
  S("Key to Erythroxylum species (lead)"),
  C(
    "Shrub or treelet to 1.5 m tall",
    k("plant_growth_form", "shrub treelet", "shrub tree"),
    v("plant_height", "to 1.5 m")
  ),
  S("Description in key"),
  C(
    "Leaves thick-coriaceous",
    k("leaf_constitution", "coriaceous", "coriaceous")
  ),
  C(
    "elliptic or obovate, (1.6--)2.4--4(--4.3) x (1.1--)1.3--1.8(--2) cm",
    k("leaf_shape", "elliptic obovate", "elliptical obovate"),
    lw("leaf", "(1.6--)2.4--4(--4.3) x (1.1--)1.3--1.8(--2) cm")
  ),
  C(
    "base cuneate, apex acute with rounded or emarginate tip, rarely obtuse with rounded tip",
    k("leaf_base_shape", "cuneate", "cuneate"),
    k("leaf_apex_shape", "acute", "acute", q = "usually"),
    k("leaf_apex_shape", "obtuse", "obtuse", q = "rarely"),
    tip
  ),
  C("lateral veins (12--)14--20 pairs, 1--2(--2.5) mm apart", veins),
  C(
    "intercostal veins distinct, prominent to faint on both surfaces",
    cross_veins
  ),
  C(
    "Flowers solitary, pedicels 16--19 mm long",
    k("inflorescence_type", "solitary", "solitary"),
    v("pedicel_length", "16--19 mm")
  ),
  S("Key to Erythroxylum species (annotation)"),
  C(
    "Endemic to Sarawak. Very uncommon, known only from the type collection. Limestone hills to 1000 m. The typical form, E. iwahigense forma iwahigense from Palawan Is., differs from the present form by its thin-coriaceous leaves and broader spacing between lateral veins, (3--)4--8(--10) mm.",
    "section | text | distribution"
  )
)

cuneatum <- taxon(
  "Erythroxylum cuneatum",
  "species",
  region = region,
  P(169),
  C(
    "Shrub or small to large tree to 40 m tall, 65 cm diameter",
    k("plant_growth_form", "shrub tree", "shrub tree"),
    v("plant_height", "to 40 m"),
    v("stem_diameter", "to 65 cm", note = maximum)
  ),
  C(
    "Bark grey to reddish brown, smooth to finely fissured and sometimes scaly, lenticellate, brittle",
    k("bark_colour", "grey reddish_brown", "grey red brown"),
    k("bark_texture", "smooth fissured", "smooth furrowed", q = "usually"),
    "bark | surface | scaly",
    "bark | description | lenticels, brittle"
  ),
  C(
    "inner bark orange-brown to reddish brown. Sapwood pale yellow; heartwood dark reddish brown",
    "inner bark | colour",
    "sapwood | colour",
    "heartwood | colour"
  ),
  C("Twigs drying brown to black", "twigs | colour | dried"),
  C(
    "Stipules triangular to lanceolate, as long as petiole",
    "stipule | shape",
    "stipule | size | relative to the petiole"
  ),
  C(
    "Leaves chartaceous to thin-coriaceous, glabrous",
    k(
      "leaf_constitution",
      "chartaceous coriaceous",
      "chartaceous coriaceous"
    ),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C(
    "elliptic to elliptic-lanceolate or obovate, 1.9--12 x 0.9--5.8 cm",
    k(
      "leaf_shape",
      "elliptic elliptic-lanceolate obovate",
      "elliptical lanceolate obovate"
    ),
    lw("leaf", "1.9--12 x 0.9--5.8 cm")
  ),
  C(
    "base cuneate, acute to obtuse, apex obtuse to acute, with emarginate, rounded or rarely pointed tip",
    k("leaf_base_shape", "cuneate acute obtuse", "cuneate acute obtuse"),
    k("leaf_apex_shape", "obtuse acute", "obtuse acute"),
    tip
  ),
  C("midrib sunken above", midrib),
  C("lateral veins 8--15 pairs, 2--13 mm apart", veins),
  C(
    "intercostal veins slightly raised to faint on both surfaces",
    cross_veins
  ),
  C(
    "petioles 2--9 mm long, 0.5--1 mm thick, glabrous",
    v("petiole_length", "2--9 mm"),
    v("petiole_width", "0.5--1 mm"),
    petiole_hairs
  ),
  C(
    "Flowers in clusters of 2--6(--8), or rarely solitary but never exclusively so",
    k("inflorescence_type", "solitary", "solitary", q = "rarely"),
    clusters
  ),
  C(
    "pedicels 3--10 mm long, 0.2--0.7 mm thick, glabrous",
    v("pedicel_length", "3--10 mm"),
    "pedicel | size | thickness",
    pedicel_hairs
  ),
  C(
    "calyx lobes 0.5--1.2 mm high, triangular to lanceolate",
    v("flower_sepal_length", "0.5--1.2 mm", em = lobe),
    "calyx lobes | shape"
  ),
  C(
    "petals white, greenish white to light",
    k(
      "flower_colour",
      "white greenish_white light_green",
      "white_cream green",
      em = "petals",
      note = "The clause ends on p. 170: 'light green'."
    )
  ),
  P(170),
  C(
    "green, 3--4 x 1.5--2 mm, claw distinctly narrowing towards the base, about a third as long as the petal",
    lw("flower_petal", "3--4 x 1.5--2 mm"),
    "petal | description | claw"
  ),
  C(
    "filaments in short-styled form c. 2--3.5 mm long (for equal stamens) and c. 1.5--4.5 mm long (for unequal stamens)",
    v(
      "flower_filament_length",
      "2--3.5 mm",
      em = "short-styled flower with equal stamens"
    ),
    v(
      "flower_filament_length",
      "1.5--4.5 mm",
      em = "short-styled flower with unequal stamens"
    )
  ),
  C(
    "in long-styled form c. 2--4 mm long (for equal stamens) and 0.5--1.5 mm long (for unequal stamens)",
    v(
      "flower_filament_length",
      "2--4 mm",
      em = "long-styled flower with equal stamens"
    ),
    v(
      "flower_filament_length",
      "0.5--1.5 mm",
      em = "long-styled flower with unequal stamens"
    )
  ),
  C("staminal tube longer than calyx lobes, 1.5--2 mm high", tube_size),
  C("anthers 0.3--0.5 mm across", "anther | size | width"),
  C(
    "ovary ellipsoid or ovoid, longer than staminal tube, 3-locular",
    n("flower_structural_carpels_count", "3", note = locules),
    "ovary | shape",
    "ovary | size | relative to the staminal tube"
  ),
  C(
    "styles in short-styled form 1--2 mm long, shortly connate at base",
    v("flower_style_length", "1--2 mm", em = short_styled),
    "style | fusion"
  ),
  C(
    "in long-styled form 2--5 mm long, connate to a third to a half of their length",
    v("flower_style_length", "2--5 mm", em = long_styled),
    "style | fusion"
  ),
  C(
    "stigma in short-styled form oblong-ovoid or clavate, in long-styled form capitate, in both forms broader than the style",
    "stigma | shape"
  ),
  C(
    "Fruits ripening bright red, ellipsoid, 8--12 x 2.5--4.5 mm, curved, glabrous, apex acute, triangular with curved sides in cross section",
    k("fruit_colour", "red", "red", note = "Colour when ripe."),
    k("fruit_shape", "ellipsoid curved", "ellipsoid curved"),
    lw("fruit", "8--12 x 2.5--4.5 mm"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    "fruit apex | shape",
    fruit_section
  ),
  C(
    "locules arranged in a triangular position, with the fertile one nearly of the same size as the 2 sterile locules",
    chambers
  ),
  C("Seeds 6--10 x 1.5--3 mm", lw("seed", "6--10 x 1.5--3 mm")),
  C("endosperm present", endosperm)
)

forma_cuneatum <- taxon(
  "Erythroxylum cuneatum forma cuneatum",
  "forma",
  region = region,
  P(170),
  S("Key to forms (lead)"),
  C("Leaf apex obtuse with rounded or emarginated tip", annotation),
  S("Key to forms (annotation)"),
  C(
    "Shrub or small tree to 5 m tall, 5 cm diameter. Stipules lanceolate, (2.5--)4--6(--7.5) mm long. Leaves obovate or elliptic to elliptic-lanceolate, (1.9--)3.5--9.5(--12) x (0.9--)1.9--4.5(--5.8) cm; base cuneate, apex obtuse with emarginate or rounded tip; lateral veins 8--12 pairs, (2--)3--9(--13) mm apart; petioles (2--)3--7(--9) mm long. Calyx lobes 0.5--1(--1.2) mm high, triangular. Fruits 8--10 x 2.5--4.5 mm. Seeds 6--8 x 1.5--3 mm.",
    annotation
  ),
  C(
    "Myanmar, Thailand, Indo-China, Sumatra (Banka and Riouw Islands), Peninsular Malaysia, Singapore, Anambas and Natuna Islands, Java (western part, Kangean), Borneo (Sabah only), Philippines, Lesser Sunda Islands (Sumbawa) and Maluku. Seasonal monsoon forest, lowland mixed dipterocarp forest, beaches; also (rarely) on mountain peaks and limestone. In Sabah, uncommon, found along beaches and on islands. No record from Sarawak, Brunei and Kalimantan.",
    annotation
  )
)

forma_sumatranum <- taxon(
  "Erythroxylum cuneatum forma sumatranum",
  "forma",
  region = region,
  P(170),
  S("Key to forms (lead)"),
  C(
    "Leaf apex acute with rounded or emarginate or rarely pointed tip",
    annotation
  ),
  S("Key to forms (annotation)"),
  C(
    "Trees to 40 m tall, 65 cm diameter. Stipules triangular, (2--)2.5--4(--5) mm long. Leaves elliptic to narrowly elliptic, lanceolate or rarely obovate, (2.8--)4.2--7.7(--10.2) x (0.9--)1.7--2.8(--3.2) cm; base acute to obtuse, apex acute with rounded or emarginate or rarely acute tip; lateral veins 8--15 pairs, (2--)3--7(--9) mm apart; petioles (2--)3--5(--7) mm long. Calyx lobes 0.5--1.2 mm high, triangular to lanceolate. Fruits 9--12 x 2.5--4 mm. Seeds 8--10 x 1.5--2.5 mm.",
    annotation
  ),
  C(
    "Sumatra, Borneo and the Philippines. In Borneo, found in mixed dipterocarp forest to",
    annotation
  ),
  P(171),
  C(
    "150 m; rather common in Sabah, but uncommon in Sarawak; also known in Kalimantan.",
    annotation
  )
)

latifolium <- taxon(
  "Erythroxylum latifolium",
  "species",
  region = region,
  P(171),
  C(
    "Shrub or small tree to 6 m tall",
    k("plant_growth_form", "shrub tree", "shrub tree"),
    v("plant_height", "to 6 m")
  ),
  C("Twigs brown to grey-brown", "twigs | colour"),
  C(
    "Stipules triangular, (2.5--)3--3.5(--4) mm long",
    v("leaf_stipule_length", "(2.5--)3--3.5(--4) mm"),
    "stipule | shape"
  ),
  C(
    "Leaves chartaceous or thin-coriaceous",
    k(
      "leaf_constitution",
      "chartaceous coriaceous",
      "chartaceous coriaceous"
    )
  ),
  C(
    "elliptic or rarely obovate, (5.5--)6.2--13(--17) x (2.5--)2.8--5.7(--6.4) cm",
    k("leaf_shape", "elliptic", "elliptical", q = "usually"),
    k("leaf_shape", "obovate", "obovate", q = "rarely"),
    lw("leaf", "(5.5--)6.2--13(--17) x (2.5--)2.8--5.7(--6.4) cm")
  ),
  C(
    "base cuneate to acute, apex acute with rounded or pointed tip, sometimes cuspidate or rarely obtuse with rounded or emarginate tip",
    k("leaf_base_shape", "cuneate acute", "cuneate acute"),
    k("leaf_apex_shape", "acute", "acute", q = "usually"),
    k("leaf_apex_shape", "obtuse", "obtuse", q = "rarely"),
    "leaf apex | shape | cuspidate has no level",
    tip
  ),
  C("midrib sunken above", midrib),
  C("lateral veins 9--14 pairs, (3--)5--13(--16) mm apart", veins),
  C(
    "intercostal veins distinct, slightly prominent below, faint above",
    cross_veins
  ),
  C(
    "petioles (3--)4--8(--10) mm long, 0.8--1.5 mm thick, glabrous",
    v("petiole_length", "(3--)4--8(--10) mm"),
    v("petiole_width", "0.8--1.5 mm"),
    petiole_hairs
  ),
  C("Flowers in clusters of 2--4", clusters),
  C(
    "pedicels 5--6 mm long, 0.8--1 mm thick, glabrous",
    v("pedicel_length", "5--6 mm"),
    "pedicel | size | thickness",
    pedicel_hairs
  ),
  C(
    "calyx lobes 1--1.2 mm high, triangular",
    v("flower_sepal_length", "1--1.2 mm", em = lobe),
    "calyx lobes | shape"
  ),
  C("petals 5", n("flower_perianth_merism", "5")),
  C(
    "stamens 10, staminal tube shorter than or at most as long as the calyx lobes",
    n("flower_fertile_stamens_count", "10"),
    tube_size
  ),
  C(
    "Fruits broadly obovoid, 9--12 x 4.5--8 mm, not curved, glabrous, apex acute, triangular with curved sides in cross-section",
    k(
      "fruit_shape",
      "obovoid",
      "obovoid",
      note = "The key (p. 169) has 'broadly ellipsoid' (question 3)."
    ),
    lw("fruit", "9--12 x 4.5--8 mm"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    "fruit | shape | not curved",
    "fruit apex | shape",
    fruit_section
  ),
  C(
    "locules arranged in a triangle, with the fertile one nearly of the same size as the 2 sterile locules",
    chambers
  ),
  C("Seeds 7--9 x 3--5 mm", lw("seed", "7--9 x 3--5 mm")),
  C("endosperm present", endosperm)
)

sarawakanum <- taxon(
  "Erythroxylum sarawakanum",
  "species",
  region = region,
  P(171),
  C(
    "Shrub or treelet to c. 5 m tall, 4 cm diameter",
    k("plant_growth_form", "shrub treelet", "shrub tree"),
    v("plant_height", "to 5 m", note = "Printed as 'to c. 5 m'."),
    v("stem_diameter", "to 4 cm", note = maximum)
  ),
  C("Twigs grey-brown", "twigs | colour"),
  C(
    "Stipules triangular, 2--2.5 mm long",
    v("leaf_stipule_length", "2--2.5 mm"),
    "stipule | shape"
  ),
  C(
    "Leaves thick-coriaceous, drying brown and glabrous above, pruinose below",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = upper),
    k("leaf_glaucousness", "pruinose", "glaucous", em = lower),
    "leaf | colour | dried"
  ),
  C(
    "obovate or elliptic, (4.3--)5.5--9(--10.5) x (2.2--)2.8--5(--5.5) cm",
    k("leaf_shape", "obovate elliptic", "obovate elliptical"),
    lw("leaf", "(4.3--)5.5--9(--10.5) x (2.2--)2.8--5(--5.5) cm")
  ),
  C(
    "base broadly cuneate to acute, apex obtuse with emarginate tip",
    k("leaf_base_shape", "cuneate acute", "cuneate acute"),
    k("leaf_apex_shape", "obtuse", "obtuse"),
    tip
  ),
  C("midrib sunken above", midrib),
  C("lateral veins (6--)8--12 pairs, (4--)7--12(--13) mm apart", veins),
  C(
    "intercostal veins distinctly prominent above, faint below",
    cross_veins
  ),
  C(
    "petioles (6--)7--10(--12) mm long, 1--2 mm thick, glabrous",
    v("petiole_length", "(6--)7--10(--12) mm"),
    v("petiole_width", "1--2 mm"),
    petiole_hairs
  ),
  C("Flowers in clusters of 2--4", clusters),
  C(
    "pedicels 4--5 mm long, c. 0.5 mm thick, glabrous",
    v("pedicel_length", "4--5 mm"),
    "pedicel | size | thickness",
    pedicel_hairs
  ),
  C(
    "calyx lobes 1.4--1.8 mm high, triangular",
    v("flower_sepal_length", "1.4--1.8 mm", em = lobe),
    "calyx lobes | shape"
  ),
  C("petals 5", n("flower_perianth_merism", "5")),
  C(
    "stamens 10, staminal tube shorter than or at most as long as the calyx lobes",
    n("flower_fertile_stamens_count", "10"),
    tube_size
  ),
  C(
    "Fruits ellipsoid, 9 x 3.5--4 mm, glabrous, with a rounded top, triangular with curved sides in cross-section",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    lw("fruit", "9 x 3.5--4 mm"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    "fruit apex | shape",
    fruit_section
  ),
  C("locules arranged in a triangle", chambers),
  P(174),
  C(
    "with 2 sterile ones as large as the fertile one, seldom curved",
    chambers,
    "fruit | shape | seldom curved"
  ),
  C("Seeds 6--8 x 2.5--3 mm", lw("seed", "6--8 x 2.5--3 mm")),
  C("endosperm present", endosperm)
)

own <- bind_rows(
  family,
  erythroxylum,
  calcicola,
  cuneatum,
  forma_cuneatum,
  forma_sumatranum,
  latifolium,
  sarawakanum
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = case_when(
      startsWith(block, "Erythroxylum cuneatum forma") ~
        "infraspecific annotation",
      .default = "accepted"
    ),
    flag = case_when(
      block == "Erythroxylum iwahigense forma calcicola" ~ paste(
        "Described only in the key to Erythroxylum species (p. 169); the",
        "only text on the species: scored in full like a species described",
        "only in a key (question 1)."
      ),
      rank == "forma" ~ paste(
        "Annotated only in the key to forms (p. 170); the full description is",
        "that of the species. Annotation kept unmapped, no trait scored."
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
  filter(
    rank %notin% c("family", "genus"),
    flags$status[match(block, flags$block)] == "accepted"
  ) |>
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
