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
cat("flora_describe: ok\n")
