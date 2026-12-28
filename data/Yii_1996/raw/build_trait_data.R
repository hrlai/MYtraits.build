# Yii_1996: Lythraceae, Tree Flora of Sabah and Sarawak vol. 2, pp. 225-232.
#
# Input:   the clauses typed below from the text layer of Lythraceae.pdf
#          (inst/extdata/myflora/TFSS/); raw/section_text.csv (Distribution,
#          Ecology, ... paragraphs and key annotations, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Yii_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Yii_1996"
page_offset <- 218L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
upper <- "upper surface"
lower <- "lower surface"
bud <- "flower bud"
lobe <- "calyx lobe"
calyx_shape <- "calyx | shape"
calyx_size <- "calyx | size"
calyx_hairs <- "calyx | indumentum"
calyx_fruit <- "fruiting calyx | description"
bud_ridges <- "flower buds | description | ridges and tip"
stamens_many <- "stamens | count | numerous"
ovary_shape <- "ovary | shape"
ovary_hairs <- "ovary | indumentum"
stigma <- "stigma | shape"
ovules <- "ovules | count | numerous"
inflo_hairs <- "inflorescence | indumentum"
petal_margin <- "petals | shape | margin"
petal_claw <- "petals | shape | clawed"
fruit_tip <- "fruit | shape | apex"

family <- taxon(
  "Lythraceae",
  "family",
  P(225),
  C(
    "Herbs, shrubs or trees, occasionally scrambling shrubs or vines (not in Borneo)",
    k(
      "plant_growth_form",
      "Herbs shrubs trees",
      "herb shrub tree",
      q = "usually"
    ),
    k(
      "plant_growth_form",
      "scrambling shrubs vines",
      "shrub climber",
      q = "occasionally"
    )
  ),
  C(
    "Young twigs usually quadrangular, gradually becoming terete, smooth or sometimes spiny",
    k(
      "stem_shape",
      "quadrangular",
      "angular",
      em = "young twigs",
      q = "usually"
    ),
    k("plant_physical_defence_structures", "spiny", "spine", q = "sometimes")
  ),
  C("Leaves simple, entire", k("leaf_compoundness"), k("leaf_margin")),
  C(
    "mostly opposite-decussate and crowded at the ends of twigs",
    k("leaf_phyllotaxis", "opposite", "opposite", q = "mostly"),
    k(
      "leaf_arrangement",
      "decussate crowded",
      "decussate crowded",
      q = "mostly"
    )
  ),
  C("stipules minute or absent", "stipule | presence | minute or absent"),
  C(
    "Inflorescences axillary or terminal racemes or panicles",
    k("inflorescence_type")
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C(
    "radially or rarely bilaterally symmetrical",
    k(
      "flower_perianth_symmetry",
      "radially symmetrical",
      "actinomorphic_general",
      q = "usually"
    ),
    k(
      "flower_perianth_symmetry",
      "bilaterally symmetrical",
      "zygomorphic",
      q = "rarely"
    )
  ),
  C(
    "calyx bell-shaped or tubular, smooth or ridged, free from ovary, persistent in fruit",
    calyx_shape,
    "calyx | persistence"
  ),
  C(
    "calyx lobes 3--6, valvate",
    n("flower_perianth_merism", "3--6"),
    "calyx | arrangement | valvate"
  ),
  C(
    "petals as many as calyx lobes, crinkled and usually caducous or absent (Ammannia, Peplis & Rotala, not in Borneo)",
    "petals | count",
    "petals | persistence"
  ),
  C(
    "stamens twice as many as petals or numerous, inserted on the inside of receptacle",
    stamens_many,
    "stamens | arrangement"
  ),
  C("filaments equal or unequal", "filaments | size"),
  C("anthers 2-locular", "anthers | count | thecae"),
  C(
    "ovary superior or semi-superior",
    k(
      "flower_ovary_position",
      "superior semi-superior",
      "superior half_inferior"
    )
  ),
  C("2--6-locular", n("flower_structural_carpels_count", "2--6")),
  C("style one, stigma capitate", "style | count", stigma),
  C("ovules numerous", ovules),
  C("Fruit a loculicidal capsule", k("fruit_type"), k("fruit_dehiscence")),
  C("adnate to the base of the persistent calyx", calyx_fruit),
  C(
    "Seeds numerous, straight and small",
    "seeds | count | numerous",
    "seeds | shape"
  ),
  C("with or without wings", "seeds | presence | wings, with or without"),
  C("endosperm absent", "seeds | description | endosperm")
)

lagerstroemia <- taxon(
  "Lagerstroemia",
  "genus",
  P(226),
  C(
    "Deciduous or semi-deciduous trees or shrubs",
    k("leaf_phenology", "Deciduous semi-deciduous", "deciduous semi_deciduous"),
    k("plant_growth_form")
  ),
  C(
    "crown usually bushy and spreading",
    k("plant_canopy_form", "spreading", "spreading", q = "usually"),
    "crown | shape | bushy"
  ),
  C("bole often fluted", k("stem_base_form", q = "often")),
  C("buttresses small or absent", "buttresses | presence | small or absent"),
  C(
    "Bark smooth, papery, grey to light fawn-brown mottled, flaking",
    k("bark_texture", "smooth papery flaking", "smooth papery flaky"),
    k("bark_colour", "grey light fawn-brown", "grey brown_light")
  ),
  C(
    "inner bark fibrous or laminated, grey fawn, staining purple",
    "inner bark | texture",
    "inner bark | colour"
  ),
  C("Sapwood white to pale yellowish brown", "sapwood | colour"),
  C(
    "Axillary buds conspicuous, elongated and pointed",
    "axillary buds | shape"
  ),
  C("Leaves opposite", k("leaf_phyllotaxis")),
  C("entire", k("leaf_margin")),
  C("coriaceous", k("leaf_constitution")),
  C(
    "often withering orange or red before falling",
    "leaf | colour | withering leaves"
  ),
  C("Inflorescence a large panicle", k("inflorescence_type")),
  C(
    "terminal or in the axils of upper leaves",
    k("inflorescence_type", "terminal in the axils", "terminal axillary")
  ),
  C(
    "Flowers large, showy, pink-mauve, fading white",
    k("flower_colour", "pink-mauve", "pink blue_purple"),
    "flower | colour | fading white"
  ),
  C("scentless", k("flower_scent_production", "scentless", "scent_absent")),
  C(
    "calyx funnel- or bell-shaped, coriaceous, smooth or ridged",
    calyx_shape,
    "calyx | texture"
  ),
  C("lobes acute or acuminate, valvate", "calyx lobes | shape"),
  C("petals 6 or more", n("flower_perianth_merism", "6 or more")),
  C("delicate, crinkled", "petals | texture"),
  C("stamens numerous, in few rows", stamens_many, "stamens | arrangement"),
  C("filaments slender, anthers minute", "filaments | shape", "anthers | size"),
  C(
    "ovary globose or ellipsoid, fused to the base of calyx cup",
    ovary_shape,
    "ovary | fusion"
  ),
  C(
    "Fruit a large woody capsule",
    k("fruit_type"),
    k("fruit_constitution", "woody", "woody")
  ),
  C(
    "splitting longitudinally into 6 parts at the apical end",
    k("fruit_dehiscence", "splitting", "dehiscent")
  ),
  C(
    "Seeds numerous, elongated, with apical wing",
    k("dispersal_appendage", "wing", "wings"),
    "seeds | count | numerous",
    "seeds | shape | elongated"
  )
)

l_piriformis <- taxon(
  "Lagerstroemia piriformis",
  "species",
  region = region,
  P(228),
  C(
    "Tree to 15 m tall, 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 15 m"),
    v("plant_diameter_breast_height", "to 30 cm")
  ),
  C(
    "Leaves coriaceous, greyish green and glabrous above",
    k("leaf_constitution"),
    k("leaf_surface_colour", "greyish green", "grey_green", em = upper)
  ),
  C(
    "brownish green and minutely hairy along the veins beneath",
    k("leaf_surface_colour", "brownish green", "green_brown", em = lower),
    k("leaf_hairs_adult_leaves", "hairy", "hairy")
  ),
  C(
    "elliptic or ovate, 5--8 x 3--4.2 cm",
    k("leaf_shape"),
    lw("leaf", "5--8 x 3--4.2 cm")
  ),
  C(
    "base asymmetric or rarely symmetric and cuneate, shortly decurrent",
    k("leaf_base_shape", "asymmetric", "oblique", q = "usually"),
    k("leaf_base_shape", "cuneate", "cuneate", q = "rarely"),
    "leaf | shape | decurrent base"
  ),
  C("apex acute or acuminate", k("leaf_apex_shape")),
  C("lateral veins 6--8 pairs", "lateral veins | count"),
  C("petioles 3--6 mm long", v("petiole_length", "3--6 mm")),
  C(
    "Inflorescences 7--20 cm long, 7--15 cm across, minutely velvety hairy",
    v("inflorescence_length", "7--20 cm"),
    v("inflorescence_diameter", "7--15 cm"),
    inflo_hairs
  ),
  C("Flower buds 9--12 x 5 mm", lw("bud", "9--12 x 5 mm", bud)),
  C(
    "obscurely apiculate at the apex, ridges 6, superficial, straight in the developing buds, slightly angular in the lower parts, slightly thickened along the suture at the top, finely furrowed",
    bud_ridges
  ),
  C("calyx c. 8 x 5 mm", calyx_size),
  C("lobes c. 3 mm long", v("flower_sepal_length", "c. 3 mm", lobe)),
  C(
    "petals obovate, c. 6 x 4 mm, margins frilly or wavy",
    petal_shape("obovate"),
    lw("flower_petal", "c. 6 x 4 mm"),
    petal_margin
  ),
  C(
    "stamens numerous, only 6 thicker and longer ones with filaments",
    stamens_many
  ),
  C("ovary ovoid, glabrous", ovary_shape, ovary_hairs),
  C("style c. 1.5 mm long", v("flower_style_length", "c. 1.5 mm")),
  C(
    "Fruits broadly ellipsoid, c. 15 x 11 mm, conspicuously beaked",
    k("fruit_shape"),
    lw("fruit", "c. 15 x 11 mm"),
    fruit_tip
  ),
  C(
    "persistent calyx c. 10 x 10 mm, abruptly narrowed at the base, slightly ridged at the lower half of the tube, lobes c. 4 x 3 mm, recurved",
    calyx_fruit
  )
)

l_pustulata <- taxon(
  "Lagerstroemia pustulata",
  "species",
  region = region,
  P(228),
  C(
    "Tree to 17 m tall, 60 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 17 m"),
    v("plant_diameter_breast_height", "to 60 cm")
  ),
  C(
    "Leaves oblong-elliptic 10--17 x 4--6 cm",
    k("leaf_shape"),
    lw("leaf", "10--17 x 4--6 cm")
  ),
  C("base cuneate", k("leaf_base_shape")),
  C(
    "margin slightly recurved",
    k("leaf_margin_posture", "recurved", "revolute")
  ),
  C("apex acuminate", k("leaf_apex_shape")),
  C(
    "glabrous with distinct pustules on both surfaces",
    k("leaf_hairs_adult_leaves"),
    "leaf | surface | pustules"
  ),
  C("lateral veins 10--12 pairs", "lateral veins | count"),
  C("petioles 5--10 mm long", v("petiole_length", "5--10 mm")),
  C(
    "Inflorescences to 32 cm long, greyish hairy",
    v("inflorescence_length", "to 32 cm"),
    inflo_hairs
  ),
  C(
    "calyx pustulate and hairy, 10--12 mm deep (including 4--6 mm obconical base), ribs 6, distinct",
    calyx_hairs,
    calyx_size,
    calyx_shape
  ),
  C(
    "lobes c. 5 x 2 mm, distinctly recurved",
    lw("flower_sepal", "c. 5 x 2 mm", lobe),
    "calyx lobes | shape"
  ),
  C("petals 6", n("flower_perianth_merism", "6")),
  C(
    "suborbicular or obovate, c. 15 mm long (including 5-mm claw)",
    petal_shape("suborbicular obovate", "orbicular obovate"),
    v("flower_petal_length", "c. 15 mm"),
    petal_claw
  ),
  C(
    "stamens numerous, erect, inserted at the bottom of the calyx tube",
    stamens_many,
    "stamens | arrangement"
  ),
  C(
    "ovary glabrous, ovoid, gradually narrowed into a conical apex, style long",
    ovary_hairs,
    ovary_shape,
    "style | size"
  ),
  C(
    "Fruits oblong, c. 25 x 20--22 mm, abruptly apiculate at the apex",
    k("fruit_shape"),
    lw("fruit", "c. 25 x 20--22 mm"),
    fruit_tip
  ),
  C(
    "persistent calyx hard, abruptly narrowed into 8--12 mm long obconical base, c. 5 mm deep, lobes spreading, slightly thicker at the margins",
    calyx_fruit
  )
)

l_speciosa <- taxon(
  "Lagerstroemia speciosa",
  "species",
  region = region,
  P(230),
  C(
    "Tree to 10 m tall, 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 10 m"),
    v("plant_diameter_breast_height", "to 30 cm")
  ),
  C(
    "Leaves elliptic-oblong, 5--19 x 4--8 cm",
    k("leaf_shape"),
    lw("leaf", "5--19 x 4--8 cm")
  ),
  C("base cuneate or almost rounded", k("leaf_base_shape")),
  C("apex acute or obtuse", k("leaf_apex_shape")),
  C(
    "glabrous, greyish green above and brown beneath",
    k("leaf_hairs_adult_leaves"),
    k("leaf_surface_colour", "greyish green", "grey_green", em = upper),
    k("leaf_surface_colour", "brown", "brown", em = lower)
  ),
  C(
    "lateral veins 8--15 pairs, distinctly looped and joined to the next pair",
    "lateral veins | count",
    "lateral veins | arrangement | looped"
  ),
  C("petioles 4--9 mm long", v("petiole_length", "4--9 mm")),
  C(
    "Inflorescences 15--40 cm long, 10--20 cm across, covered with caducous, ashy or rusty hairs",
    v("inflorescence_length", "15--40 cm"),
    v("inflorescence_diameter", "10--20 cm"),
    inflo_hairs
  ),
  C("pedicels c. 1.5 mm long", v("pedicel_length", "c. 1.5 mm")),
  C(
    "Flower buds subglobose or pyriform, 10--15 x 6--10 mm",
    lw("bud", "10--15 x 6--10 mm", bud),
    "flower buds | shape"
  ),
  C(
    "shortly apiculate at the apex, 12--14-ridged, ridges of the same length",
    bud_ridges
  ),
  C(
    "calyx ashy or rusty hairy, lobes recurved",
    calyx_hairs,
    "calyx lobes | shape"
  ),
  C("petals 6", n("flower_perianth_merism", "6")),
  C(
    "suborbicular, 15--30 x 10--20 mm, tapering towards the slender claw",
    petal_shape("suborbicular", "orbicular"),
    lw("flower_petal", "15--30 x 10--20 mm"),
    petal_claw
  ),
  C("stamens numerous, subequal", stamens_many),
  C("ovary globose, glabrous or slightly scaly", ovary_shape, ovary_hairs),
  C("style filiform, stigma capitate", style_shape("filiform"), stigma),
  C(
    "Fruits woody, globose, glabrous, c. 22 mm across",
    k("fruit_constitution", "woody", "woody"),
    k("fruit_shape"),
    k("fruit_surface_hairs"),
    v("fruit_width", "c. 22 mm")
  ),
  C("persistent calyx glabrous or slightly hairy, lobes recurved", calyx_fruit)
)

pemphis <- taxon(
  "Pemphis",
  "genus",
  P(230),
  C(
    "Shrubs or rarely trees",
    k("plant_growth_form", "Shrubs", "shrub", q = "usually"),
    k("plant_growth_form", "trees", "tree", q = "rarely")
  ),
  C("stems and branches usually twisted", "stems | shape | twisted"),
  C(
    "Leaves decussate, succulent, subsessile",
    k("leaf_phyllotaxis", "decussate", "opposite"),
    k("leaf_arrangement"),
    k("leaf_constitution"),
    "petiole | presence | subsessile"
  ),
  C(
    "Flowers axillary, solitary or rarely in pairs",
    k("inflorescence_type", "axillary", "axillary"),
    k("inflorescence_type", "solitary", "solitary", q = "usually"),
    "flowers | arrangement | in pairs"
  ),
  C("short-stalked", "pedicel | size"),
  C("radially symmetrical", k("flower_perianth_symmetry")),
  C("6-merous", n("flower_perianth_merism", "6")),
  C(
    "calyx bell-shaped or tubular with broadly triangular lobes",
    calyx_shape,
    "calyx lobes | shape"
  ),
  C("stamens 12--18", n("flower_fertile_stamens_count", "12--18")),
  C(
    "with shorter and longer ones alternating, longer ones opposite the sepals",
    "stamens | arrangement"
  ),
  C("anthers dorsifixed", k("flower_anther_attachment")),
  C(
    "ovary sessile, globose, 1-locular",
    ovary_shape,
    "ovary | count | locules (question 1)"
  ),
  C("style filiform, stigma small, capitate", style_shape("filiform"), stigma),
  C("ovules numerous", ovules),
  C(
    "Fruits obovoid or ellipsoid capsules, inserted inside the calyx tube",
    k("fruit_type"),
    k("fruit_shape"),
    "fruit | arrangement"
  ),
  C(
    "splitting transversely, the upper half falling as a lid",
    k("fruit_dehiscence", "splitting", "dehiscent")
  ),
  C(
    "Seeds cuneate and slightly flattened, with thick, almost corky marginal wings",
    k("seed_shape", "cuneate", "cuneate"),
    k("dispersal_appendage", "wings", "wings"),
    "seeds | shape | slightly flattened"
  )
)

p_acidula <- taxon(
  "Pemphis acidula",
  "species",
  region = region,
  P(232),
  C(
    "Shrub or tree to 10 m tall, 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 10 m"),
    v("plant_diameter_breast_height", "to 30 cm")
  ),
  C("stem usually short and stocky", "bole | shape"),
  C(
    "Bark dark grey-brown, finely fissured",
    k("bark_colour", "dark grey-brown", "grey brown_dark"),
    k("bark_texture")
  ),
  C(
    "inner bark light reddish, laminated",
    "inner bark | colour",
    "inner bark | texture"
  ),
  C(
    "Twigs pale-colured, nodes prominent",
    "twigs | colour",
    "twigs | shape | nodes"
  ),
  C("Leaves thick and fleshy", k("leaf_constitution")),
  C(
    "elliptic-oblong, 1--3.2 x 0.3--0.5 cm, densely and finely hairy",
    k("leaf_shape"),
    lw("leaf", "1--3.2 x 0.3--0.5 cm"),
    k("leaf_hairs_adult_leaves")
  ),
  C("base acute", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C(
    "apex acute, rarely obtuse",
    k("leaf_apex_shape", "acute", "acute", q = "usually"),
    k("leaf_apex_shape", "obtuse", "obtuse", q = "rarely")
  ),
  C(
    "Flower erect, scentless",
    k("flower_orientation", "erect", "up"),
    k("flower_scent_production", "scentless", "scent_absent")
  ),
  C("pedicels 5--10 mm long", v("pedicel_length", "5--10 mm")),
  C("calyx c. 7 mm deep", calyx_size),
  C(
    "petals 6--7 x 3--4 mm, white, elliptic and crinkled",
    lw("flower_petal", "6--7 x 3--4 mm"),
    k("flower_colour"),
    petal_shape("elliptic", "elliptical"),
    "petals | texture"
  ),
  C(
    "Fruits c. 1.5 x 1 cm, reddish green and ripening brown",
    lw("fruit", "c. 1.5 x 1 cm"),
    k("fruit_colour", "brown", "brown"),
    "fruit | colour | unripe"
  )
)

# Cultivated plants described only in the keys: growth form only (#333). The
# full annotation is in raw/section_text.csv.
lawsonia <- taxon(
  "Lawsonia",
  "genus",
  P(226),
  S("Description in key"),
  C("Shrubs or treelets", k("plant_growth_form"))
)
l_indica <- taxon(
  "Lagerstroemia indica",
  "species",
  region = region,
  P(227),
  S("Description in key"),
  C("Shrubs", k("plant_growth_form"))
)
l_floribunda <- taxon(
  "Lagerstroemia floribunda",
  "species",
  region = region,
  P(227),
  S("Description in key"),
  C("Tree to 13 m tall", k("plant_growth_form"))
)

own <- bind_rows(
  family,
  lawsonia,
  lagerstroemia,
  l_indica,
  l_floribunda,
  l_piriformis,
  l_pustulata,
  l_speciosa,
  pemphis,
  p_acidula
)
cultivated <- c("Lawsonia", "Lagerstroemia indica", "Lagerstroemia floribunda")
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(block %in% cultivated, "key annotation", "accepted"),
    flag = if_else(
      block %in% cultivated,
      "Cultivated, described only in the key: growth form scored, the rest kept unmapped (#333).",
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
  filter(with_pages, rank != "species"),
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
