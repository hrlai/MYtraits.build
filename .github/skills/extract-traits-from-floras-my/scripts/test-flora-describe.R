# Run from the repository root: uvr run .github/skills/extract-traits-from-floras-my/scripts/test-flora-describe.R
# The shared description parser gives a value to the organ it belongs to.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_describe.R")
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
d <- flora_describe(
  paste(
    "Tree to 20 m tall, 50 cm diameter; buttresses absent. Leaves glabrous;",
    "elliptic, 5-11 x 2-3.5 cm, base cuneate, rounded or acute, apex with",
    "acumen 1 cm long; lateral veins forming an angle of 50-60\u00ba with the",
    "midrib; stalk 1 mm long, petiolules with hairs 2 mm long. Flowers:",
    "corolla 9 mm long, lower part 4 mm long; style exserted for 3 mm;",
    "stamens 5 or 4. Fruits globose, 2 cm across, with a stalk to 1 cm long;",
    "pileus 7 mm long."
  ),
  dict
)
v <- \(t) {
  x <- d[d$trait %in% t, ]
  paste(x$trait_value_clean, x$value_type, x$unit)
}
stopifnot(
  # the first "to" covers the diameter too
  identical(v("stem_diameter"), "50 maximum cm"),
  length(v("stem_base_form")) == 0,
  identical(v("leaf_hairs_adult_leaves"), "glabrous mode NA"),
  identical(v("leaf_length"), c("5 minimum cm", "11 maximum cm")),
  identical(v("leaf_width"), c("2 minimum cm", "3.5 maximum cm")),
  # a list of bases goes on after the comma
  setequal(
    unlist(strsplit(d$trait_value_clean[d$trait %in% "leaf_base_shape"], " ")),
    c("cuneate", "rounded", "acute")
  ),
  length(v("leaf_secondary_vein_angle")) == 2,
  # a stalk in a leaf sentence is the petiole; "1 mm" is not "1 m"
  identical(v("petiole_length"), "1 mean mm"),
  # sizes of something else
  identical(v("flower_length"), "9 mean mm"),
  length(v("flower_style_length")) == 0,
  length(v("fruit_length")) == 0,
  # "5 or 4" is a range
  startsWith(v("flower_fertile_stamens_count"), c("4 min", "5 max")),
  # clauses stay verbatim, and what is not scored is kept
  "pileus 7 mm long" %in% d$trait_value_raw[is.na(d$trait)],
  "stamens 5 or 4" %in% d$trait_value_raw
)
# a trunk diameter is a maximum after a maximum or a range of heights
trunk <- \(x) {
  d <- flora_describe(x, dict)
  paste(d$trait_value_clean, d$value_type)[d$trait %in% "stem_diameter"]
}
stopifnot(
  identical(trunk("Tree to 20(-25) m tall, 50 cm diameter."), "50 maximum"),
  identical(
    trunk("Tree to 20 m tall, 30-60 cm diameter."),
    c("30 minimum", "60 maximum")
  ),
  identical(trunk("Tree 10-20 m tall, 50 cm diameter."), "50 maximum"),
  identical(trunk("Tree 15 m tall, 50 cm diameter."), "50 mean")
)
# found in the Magnoliaceae (Nooteboom_2012)
m <- flora_describe(
  paste(
    "Tree, evergreen (or elsewhere deciduous). Twigs puberulous, soon",
    "glabrescent. Leaves: lamina (narrowly) elliptic, 9\u201319 \u00d7 4\u201310 cm",
    "(elsewhere to 35 \u00d7 20 cm); apex acuminate (acumen folded when dry);",
    "meeting in an intramarginal vein not close to the margin. Peduncle 5 mm",
    "long (sometimes longer). Flowers pseudo-axillary; outer 3 sepals 2 cm",
    "long; inner sepals 6, oblong; 3 cm long; stamens including the appendage",
    "7 mm long, connective appendage acute; styles probably 4 mm long; ovules",
    "(3\u2013)4 or more per carpel. Fruits 6 cm long, carpels hairy, 1 cm long.",
    "Seeds black with red sarcotesta."
  ),
  dict
)
w <- \(t) {
  x <- m[m$trait %in% t, ]
  paste(x$trait_value_clean, x$cq, x$entity_measured)
}
stopifnot(
  identical(w("leaf_phenology"), "evergreen NA NA"),
  length(w("stem_hairs")) == 0,
  identical(w("leaf_shape"), "narrowly_elliptical elliptical NA NA"),
  identical(w("leaf_length"), c("9 NA NA", "19 NA NA")),
  identical(w("leaf_apex_shape"), "acuminate NA NA"),
  identical(w("leaf_intramarginal_vein_position"), "remote_from_margin NA NA"),
  identical(w("inflorescence_peduncle_length"), "5 NA NA"),
  length(w("inflorescence_type")) == 0,
  identical(
    w("flower_sepal_length"),
    c("2 NA outer sepals", "3 NA inner sepals")
  ),
  identical(w("flower_stamen_length"), "7 NA NA"),
  identical(w("flower_anther_connective_extension"), "present_general NA NA"),
  length(w("flower_style_length")) == 0,
  identical(
    w("flower_ovules_per_functional_carpel_count"),
    c("4 usually NA", "3 extreme_range NA")
  ),
  identical(w("fruit_length"), c("6 NA NA", "1 NA fruit carpel")),
  identical(w("fruit_surface_hairs"), "hairy NA fruit carpel"),
  identical(w("seed_colour"), c("black NA NA", "red_brown NA sarcotesta"))
)
s <- flora_describe(
  "Fruits woody, on woody stalks. Seeds with red sarcotesta.",
  dict
)
stopifnot(
  identical(s$trait_value_clean[s$trait %in% "fruit_constitution"], "woody"),
  "sarcotesta" %in% s$trait_value_clean[s$trait %in% "dispersal_appendage"],
  identical(s$entity_measured[s$trait %in% "seed_colour"], "sarcotesta")
)
# found in the Passifloraceae (DeWilde_2018_2)
p <- flora_describe(
  paste(
    "Climber or creeper to 20(\u2013?50) m long, at base to 15 cm in diameter, with tubers.",
    "Leaves (mostly) spirally arranged; lamina unlobed (lobed in juvenile",
    "forms); whitish green beneath. Inflorescences peduncled to 5 cm long; to",
    "60-flowered in male; 1- or 2-flowered in female. Male flowers including",
    "the 1\u20135 mm-long stipe 8 \u00d7 2 mm; stipe 9 mm long; sepals 5; petals 5",
    "or 6; corolla 4 cm in",
    "diameter; filaments 6 mm long, connate at base into a tube 3 mm; anthers",
    "7 mm long, to 0.5 mm apiculate; style-arms 2 mm long. Fruits with",
    "coriaceous pericarp. Seeds black, 15\u201340, reticulate, enveloped by a white",
    "aril."
  ),
  dict
)
w <- \(t) {
  x <- p[p$trait %in% t, ]
  paste(x$trait_value_clean, x$value_type, x$cq, x$entity_measured)
}
stopifnot(
  identical(w("stem_length"), "20 maximum NA NA"),
  grepl("creeper", p$notes[p$trait %in% "plant_growth_form"]),
  length(w("stem_diameter")) == 0,
  identical(w("storage_organ"), "tuber mode NA NA"),
  identical(w("leaf_arrangement"), "spiral mode mostly NA"),
  identical(w("leaf_lobation"), "unlobed mode NA NA"),
  length(w("leaf_glaucousness")) == 0,
  identical(w("inflorescence_peduncle_length"), "5 maximum NA NA"),
  length(w("inflorescence_length")) == 0,
  identical(
    w("flowers_per_inflorescence"),
    c(
      "60 maximum NA male inflorescence",
      "1 minimum NA female inflorescence",
      "2 maximum NA female inflorescence"
    )
  ),
  identical(w("flower_length"), "8 mean NA male flower"),
  grepl(
    "including the 1\u20135 mm-long stipe",
    p$notes[p$trait %in% "flower_length"]
  ),
  length(w("petiole_length")) == 0,
  identical(
    w("flower_perianth_merism"),
    c("5 minimum NA male flower", "6 maximum NA male flower")
  ),
  identical(
    w("flower_diameter"),
    c("2 mean NA male flower", "4 mean NA male flower corolla")
  ),
  identical(w("flower_filament_length"), "6 mean NA male flower"),
  identical(w("flower_anther_length"), "7 mean NA male flower"),
  length(w("flower_style_length")) == 0,
  identical(w("fruit_constitution"), "coriaceous mode NA pericarp"),
  identical(w("seed_colour"), "black mode NA NA"),
  identical(
    w("seeds_per_fruit"),
    c("15 minimum NA NA", "40 maximum NA NA")
  ),
  identical(w("seed_surface_texture"), "netted mode NA NA")
)
# in a fern the lamina is the whole blade, also beside leaflets
f <- flora_describe(
  "Fronds tufted; laminae ovate, 30-40 x 10-15 cm; leaflets 3-4 cm long.",
  dict
)
stopifnot(
  identical(f$trait_value_clean[f$trait %in% "leaf_length"], c("30", "40")),
  identical(f$trait_value_clean[f$trait %in% "leaflet_length"], c("3", "4"))
)
# paragraphs get pages; a family adds its own organ, and typed clauses replace
# those of the parser
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
paras <- tibble(
  block = "Atuna sp",
  rank = "species",
  text = "Tree to 9 m tall. Flowers: receptacle-tube 3 mm long; petals round.",
  label_len = 0L,
  line_start = list(c(1L, 19L)),
  line_pdf_page = list(c(7L, 8L)),
  line_printed_page = list(c(13L, 14L))
)
own <- flora_describe_paras(
  paras,
  dict,
  hand = taxon(
    "Atuna sp",
    "species",
    C("petals round", petal_shape("round", "orbicular"))
  ),
  routes = add_row(
    flora_asset("flora_routes.csv"),
    organ = "receptacle tube",
    measure = "long",
    trait = "flower_tube_length"
  ),
  organs = add_row(
    flora_asset("flora_organs.csv"),
    organ = "receptacle tube",
    group = "flower",
    type = "organ",
    regex = "receptacle-tubes?"
  )
)
stopifnot(
  identical(
    own$trait,
    c(
      "plant_growth_form",
      "plant_height",
      "flower_tube_length",
      "flower_petal_shape"
    )
  ),
  identical(own$printed_page, c(13L, 13L, 14L, 14L)),
  # a typed clause that the description does not have stops the build
  inherits(
    try(
      flora_describe_paras(
        paras,
        dict,
        taxon("Atuna sp", "species", C("petals 5", "petal | number"))
      ),
      silent = TRUE
    ),
    "try-error"
  )
)
# the last step: higher ranks, varieties, a cultivated species, a later section
paras <- tribble(
  ~block                  , ~rank     , ~section       , ~text                         ,
  "Adenia"                , "genus"   , "Description"  , "Climbers. Leaves simple."    ,
  "Adenia"                , "genus"   , "Note"         , "Leaves vary."                ,
  "Adenia alba"           , "species" , "Description"  , "Climber. Petiole 3 cm long." ,
  "Adenia alba var. nana" , "variety" , "Description"  , "Petiole 1 cm long."          ,
  "Adenia rubra"          , "species" , "Nomenclature" , "Bot. 1 (1900)."              ,
  "Adenia rubra var. ima" , "variety" , "Description"  , "Climber to 6 m long."        ,
  "Adenia culta"          , "species" , "Description"  , "Climber to 2 m long."
) |>
  mutate(
    pdf_page = 1L,
    printed_page = 10L,
    label_len = 0L,
    line_start = map(text, \(x) 1L),
    line_pdf_page = map(text, \(x) 1L),
    line_printed_page = map(text, \(x) 10L)
  )
rows <- .flora_all_rows(
  flora_describe_paras(filter(paras, section == "Description"), dict),
  paras,
  yaml::read_yaml("config/traits.yml")$traits$elements,
  flags = tibble(taxon_name = "Adenia culta", note = "Cultivated, not native."),
  not_copied = tibble(block = "Adenia alba", trait = "leaf_compoundness")
)
of <- \(taxon, t) {
  x <- rows[rows$taxon_name == taxon & rows$trait %in% t, ]
  paste(x$trait_value_clean, x$rank_scored_from, x$population_region)
}
stopifnot(
  identical(
    of("Adenia alba var. nana", "petiole_length"),
    "1 NA Peninsular Malaysia"
  ),
  identical(
    of("Adenia alba var. nana", "plant_growth_form"),
    "climber species Peninsular Malaysia"
  ),
  identical(of("Adenia culta", "leaf_compoundness"), "simple genus NA"),
  identical(of("Adenia culta", "stem_length"), "2 NA NA"),
  all(grepl("Cultivated", rows$notes[rows$taxon_name == "Adenia culta"])),
  length(of("Adenia alba", "leaf_compoundness")) == 0,
  # only its variety is described
  "Adenia rubra" %notin% rows$taxon_name[!is.na(rows$trait)],
  "Leaves vary." %in% rows$trait_value_raw[is.na(rows$trait)]
)
cat("flora_describe: ok\n")
