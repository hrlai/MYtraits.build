# Tipot_1995: Olacaceae, Tree Flora of Sabah and Sarawak vol. 1, pp. 271-285.
#
# Input:   the clauses typed below from the text layer of Olacaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version, checked
#          against page renders); raw/section_text.csv (Distribution, Ecology,
#          Uses, ... paragraphs, verbatim); raw/manual_rows.csv (three species
#          described only in the key to genera).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Tipot_1995/raw/build_trait_data.R
#
# "--" stands for the printed range dash and " x " for the multiplication
# sign.

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
id <- "Tipot_1995"
page_offset <- 264L # printed page minus pdf page
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- scorers -----------------------------------------------------------------
# A taxon is a list of elements in text order: P() sets the printed page, S()
# the section, C() is one verbatim clause with its scorers. A scorer is a
# function of the clause that returns rows; a string "organ | character |
# detail" keeps the clause unmapped. `src` is the cited work of a value the
# flora takes from it.

to_print <- function(x) {
  str_replace_all(
    x,
    c("(?<=\\d|\\))--|--(?=\\d|\\))" = "\u2013", " x " = " \u00d7 ")
  )
}
P <- function(page) structure(list(page), class = "page")
S <- function(section) structure(list(section), class = "section")
C <- function(raw, ..., src = NA_character_) {
  structure(list(raw, list(...), src), class = "clause")
}
set_q <- function(r, q) if (is.null(q)) r else mutate(r, cq = q)
add_note <- function(r, note) if (is.na(note)) r else mutate(r, notes = note)

# Categorical: from the dictionary (scored on `x`, by default the clause), or
# an explicit source term and level.
k <- function(trait, x = NULL, clean = NULL, em = NA, q = NULL, note = NA) {
  function(raw) {
    r <- if (is.null(clean)) {
      flora_cat_rows(trait, coalesce(x, raw), dict, em = as.character(em))
    } else {
      flora_row(trait, x, clean, em = as.character(em), raw = raw)
    }
    if (is.null(r)) {
      stop("Not scored: ", trait, " in '", raw, "'")
    }
    r |> set_q(q) |> add_note(note)
  }
}
# Numeric value with its unit, "to 30 m".
v <- function(trait, x, em = NA, q = NULL, note = NA) {
  function(raw) {
    flora_value_rows(trait, to_print(x), em = as.character(em)) |>
      set_q(q) |>
      add_note(note)
  }
}
# Length x width: "6--13 x 3--7 cm".
lw <- function(organ, x, em = NA) {
  function(raw) {
    flora_dim_rows(
      paste0(organ, c("_length", "_width")),
      to_print(x),
      flora_grab_dims,
      em = as.character(em)
    )
  }
}
# Count: "4--5".
n <- function(trait, x, em = NA, q = NULL, note = NA) {
  function(raw) {
    flora_count_rows(
      trait,
      to_print(x),
      to_print(x),
      em = as.character(em),
      unit = traits[[trait]]$units
    ) |>
      set_q(q) |>
      add_note(note)
  }
}

as_scorers <- function(f) if (is.function(f)) list(f) else as.list(f)
taxon <- function(name, rank, ..., region = NA_character_) {
  page <- NA_integer_
  section <- "Description"
  out <- list()
  for (e in list(...)) {
    if (inherits(e, "page")) {
      page <- as.integer(e[[1]])
    } else if (inherits(e, "section")) {
      section <- e[[1]]
    } else {
      raw <- to_print(e[[1]])
      rows <- map_dfr(list_flatten(map(e[[2]], as_scorers)), \(f) {
        if (is.function(f)) {
          return(f(raw))
        }
        w <- str_split_1(f, "\\s*\\|\\s*")
        flora_row(NA, NA, raw = raw) |>
          mutate(notes = flora_unmapped_note(w[1], w[2], w[3]))
      })
      stopifnot(nrow(rows) > 0)
      out[[length(out) + 1]] <- rows |>
        mutate(
          trait_value_raw = raw,
          piece_text = raw,
          source_section = section,
          printed_page = page,
          source_id = e[[3]]
        )
    }
  }
  bind_rows(out) |>
    mutate(block = name, rank = rank, population_region = region, .before = 1)
}

# ---- descriptions ------------------------------------------------------------
SS <- "Sabah and Sarawak"
upper <- "upper surface"
lower <- "lower surface"
male <- "male flower"
female <- "female flower"
stigma_note <- "Carpel number from the stigma lobes (placentation not axile)."

# Flower traits added to traits.yml in December 2026 (issue #290).
petal_shape <- function(term, clean = term, em = NA) {
  k("flower_petal_shape", term, clean, em = em)
}
petal_fusion <- function(term, clean) k("flower_petal_fusion", term, clean)
style_shape <- function(term) k("flower_style_shape", term, term)
filament_fusion <- function(term, clean, em = NA) {
  k("flower_filament_fusion_categorical", term, clean, em = em)
}

family <- taxon(
  "Olacaceae",
  "family",
  P(271),
  C("Trees, shrubs or climbers", k("plant_growth_form")),
  C("Leaves spirally arranged, rarely distichous", k("leaf_arrangement")),
  C("simple", k("leaf_compoundness")),
  C("entire", k("leaf_margin")),
  C("stalked", k("leaf_petiole_presence", "stalked", "petiole_present")),
  C(
    "without stipules",
    k("leaf_stipule_presence", "without stipules", "stipule_absent")
  ),
  C(
    "when dry often with parchment-like and/or finely tuberculate surface",
    "leaf | surface | dried state"
  ),
  C(
    "pinnately veined with the lateral veins rather distant",
    "leaf | venation"
  ),
  C(
    "Inflorescences axillary cymes, racemes or branched spikes",
    k("inflorescence_type")
  ),
  C(
    "Flowers bisexual, rarely unisexual",
    k("flower_structural_sex_type")
  ),
  C("mostly radially symmetrical", k("flower_perianth_symmetry")),
  C("rarely heterostylus", "style | description | heterostyly"),
  C(
    "calyx often cup-like, shortly 3--7-lobed or dentate",
    "calyx | shape",
    "calyx | division"
  ),
  C("sometimes accrescent", "calyx | persistence | accrescent"),
  C(
    "petals 3--7, free or joined below",
    n("flower_perianth_merism", "3--7"),
    petal_fusion("free joined", "free connate")
  ),
  C(
    "stamens as many or twice the number of petals",
    "stamens | count | relative to petals"
  ),
  C("disc present", "disc | presence"),
  C(
    "ovary mostly superior, rarely inferior",
    k("flower_ovary_position", "superior", "superior", q = "mostly"),
    k("flower_ovary_position", "inferior", "inferior", q = "rarely")
  ),
  C("3--5-loculed", n("flower_structural_carpels_count", "3--5")),
  C(
    "ovule solitary in each locule",
    n("flower_ovules_per_functional_carpel_count", "1")
  ),
  C("style usually 1", "style | count"),
  C("stigma 3--5-lobed", "stigma | division"),
  C("Fruit a drupe", k("fruit_type")),
  C("exocarp thin or fleshy", "fruit | texture | exocarp"),
  C("endocarp crustaceous to woody", "fruit | texture | endocarp"),
  C("Seeds one per fruit", n("seeds_per_fruit", "1")),
  C(
    "with thin testa and abundant endosperm",
    "seed | description | testa and endosperm"
  )
)

anacolosa <- taxon(
  "Anacolosa",
  "genus",
  P(274),
  C("Trees or shrubs", k("plant_growth_form")),
  C("Leaves spiral", k("leaf_arrangement")),
  C("pinnately veined", "leaf | venation"),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C(
    "in axillary cymes or fascicles",
    k("inflorescence_type"),
    "inflorescence | arrangement | fascicle has no level"
  ),
  C(
    "calyx cup-shaped, (5--)6(--7)-dentate or minutely toothed",
    "calyx | shape",
    "calyx | division"
  ),
  C(
    "petals (5--)6(--7), inserted on the margin of the cupular disc, fused in the lower part, fleshy and concave below",
    n("flower_perianth_merism", "(5--)6(--7)"),
    petal_fusion("fused", "connate"),
    "petals | texture"
  ),
  C(
    "stamens (5--)6(--7)",
    n("flower_fertile_stamens_count", "(5--)6(--7)")
  ),
  C("filaments short", "filaments | size"),
  C("anthers ovoid", "anthers | shape"),
  C(
    "disc hypogenous, fused with the ovary-wall, 6-denticulate or furrowed",
    "disc | description"
  ),
  C(
    "ovary superior, incompletely 2(--3)-celled below, 1-celled above",
    k("flower_ovary_position"),
    "ovary | count | cells of an incompletely septate ovary; central placentation, so not scored as carpels"
  ),
  C("style short and thickened at base", "style | shape"),
  C("ovules 2(--3), unitegmic, pendant", "ovules | count"),
  C("placentation central", "ovary | arrangement | central placentation"),
  C(
    "Fruit a drupe, surrounded by the enlarged disc, tipped by the remains of the style, seated on the small persistent calyx",
    k("fruit_type"),
    "fruit | description | disc, style and calyx in fruit"
  ),
  C("pericarp thin, fleshy", k("fruit_fleshiness")),
  C("endocarp thin, crustaceous", "fruit | texture | endocarp"),
  C(
    "embryo minute; endosperm starchy and oily",
    "seed | description | embryo and endosperm"
  )
)

anacolosa_frutescens <- taxon(
  "Anacolosa frutescens",
  "species",
  region = SS,
  P(274),
  C(
    "Erect shrub or small slender tree, to 30 m tall and 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 30 m"),
    v("plant_diameter_breast_height", "to 30 cm")
  ),
  C(
    "Bark smooth to papery or mottled, greenish grey",
    k("bark_texture"),
    k("bark_colour"),
    "bark | surface | mottled"
  ),
  C("inner bark reddish", "inner bark | colour"),
  C("Sapwood yellow to pale red", "sapwood | colour"),
  C("Twigs greyish brown or whitish", "twigs | colour"),
  C(
    "Leaves very variable in shape, from elliptic to elliptic-oblong or lanceolate",
    k("leaf_shape")
  ),
  P(275),
  C("9--18 x 6--9.5 cm", lw("leaf", "9--18 x 6--9.5 cm")),
  C("papery to leathery", k("leaf_constitution")),
  C(
    "glossy above when fresh",
    k("leaf_surface_reflectivity", em = upper)
  ),
  C("brownish and dull in dry state", "leaf | colour | dried state"),
  C(
    "usually with tiny warts or tubercles on both surfaces, or with fine pellucid-dots visible against strong light",
    "leaf | surface | warts and pellucid dots"
  ),
  C("base cuneate, slightly asymmetric", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C("apex acuminate, blunt or rounded", k("leaf_apex_shape")),
  C(
    "lateral veins 5--7 pairs, ascending, rather distant, lowest pair close to the base, faint on upper surface, conspicuous and slightly raised below",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C("petiole stout, 5--12 mm long", v("petiole_length", "5--12 mm")),
  C(
    "Flowers in axillary clusters of 5--15",
    k("inflorescence_type", "axillary"),
    "inflorescence | count | flowers per cluster"
  ),
  C("pedicels 2--5 mm", v("pedicel_length", "2--5 mm")),
  C("calyx shortly 5--7-lobed", "calyx | division"),
  C("glabrous or pale rusty-puberulous", "calyx | indumentum"),
  C("c. 3 mm in diameter", "calyx | size"),
  C(
    "petals 6, ovate-lanceolate, glabrous or rarely puberulous outside, 2--3 x 1--1.5 mm",
    n("flower_perianth_merism", "6"),
    lw("flower_petal", "2--3 x 1--1.5 mm"),
    petal_shape("ovate lanceolate", "ovate lanceolate"),
    "petals | indumentum"
  ),
  C("stamens 6", n("flower_fertile_stamens_count", "6")),
  C("anthers hairy", "anthers | indumentum"),
  C("ovary with 2--3 pendulous ovules", "ovules | count"),
  C(
    "Fruits obovoid to oblong, with persistent calyx",
    k("fruit_shape"),
    "calyx | persistence"
  ),
  C(
    "green, ripening yellow to orange",
    k("fruit_colour", "yellow to orange", note = "Ripe colour.")
  ),
  C("c. 1.2 x 0.8 cm", lw("fruit", "c. 1.2 x 0.8 cm")),
  C("endosperm copious", "seed | description | endosperm")
)

harmandia <- taxon(
  "Harmandia",
  "genus",
  P(275),
  C("Trees monoecious", k("plant_growth_form"), k("sex_type")),
  C("Leaves distichous", k("leaf_arrangement")),
  C("pinnately veined", "leaf | venation"),
  C(
    "Inflorescences short, axillary racemes",
    k("inflorescence_type"),
    "inflorescence | size"
  ),
  C("Flowers unisexual", k("flower_structural_sex_type")),
  C(
    "calyx at anthesis disc-form, shortly 4-dented, much accrescent at maturity forming a frill below the fruit",
    "calyx | shape",
    "calyx | persistence | accrescent"
  ),
  C(
    "petals 4 in male, 6--8 in female flowers",
    n("flower_perianth_merism", "4", em = male),
    n("flower_perianth_merism", "6--8", em = female)
  ),
  C(
    "connate to an urceolate tube at base, free at the upper part",
    k("flower_shape"),
    petal_fusion("connate", "connate")
  ),
  C("disc extra-staminal, annular", "disc | description"),
  C(
    "stamens 4, epipetalous",
    n("flower_fertile_stamens_count", "4", em = male),
    "stamens | arrangement | epipetalous"
  ),
  C(
    "filaments fused into a tube with the free anthers on top",
    filament_fusion("fused", "connate", em = male)
  ),
  C("ovary rudimentary", "pistillode | description"),
  C("staminodal tube without anthers", "staminodes | description"),
  C("ovary pyramidal, 1-celled", "ovary | shape", "ovary | count | cells"),
  C("with 2 pendant ovules", "ovules | count"),
  C(
    "placentation basal",
    k("flower_gynoecium_placentation", "basal", "basal", em = female)
  ),
  C("style short-conical", style_shape("conical")),
  C(
    "stigma 3, sessile",
    n(
      "flower_structural_carpels_count",
      "3",
      em = female,
      note = "Carpel number from the stigmas (placentation not axile)."
    )
  ),
  C(
    "Fruit a drupe, concrescent with the much enlarged calyx below",
    k("fruit_type"),
    "fruit | description | enlarged calyx"
  ),
  C("pericarp fleshy", k("fruit_fleshiness")),
  C("endocarp thin and woody", "fruit | texture | endocarp"),
  C(
    "endosperm oily; embryo excentric",
    "seed | description | embryo and endosperm"
  )
)

harmandia_mekongensis <- taxon(
  "Harmandia mekongensis",
  "species",
  region = SS,
  P(277),
  C(
    "Medium-sized tree to 30 m tall, 30 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 30 m"),
    v("plant_diameter_breast_height", "to 30 cm")
  ),
  C(
    "Bark thin, pale brown to whitish, flaky",
    k("bark_colour"),
    k("bark_texture"),
    "bark | size | thin"
  ),
  C("inner bark pale yellow, granular", "inner bark | colour"),
  C("Sapwood pale yellow", "sapwood | colour"),
  C(
    "Twigs slender, dark brown to black, striate and slightly zig-zag",
    "twigs | colour",
    "twigs | shape | zig-zag"
  ),
  C("Leaves elliptic", k("leaf_shape")),
  C("7--8.5 x 3--4 cm", lw("leaf", "7--8.5 x 3--4 cm")),
  C(
    "subcoriaceous, parchment-like especially on lower surface",
    k("leaf_constitution"),
    "leaf | surface | parchment-like"
  ),
  C(
    "deep green when fresh",
    k("leaf_surface_colour", "deep green", "dark_green")
  ),
  C("base cuneate to slightly rounded", k("leaf_base_shape")),
  C("margin recurved", k("leaf_margin_posture")),
  C("apex pointed", "leaf | shape | apex pointed has no level"),
  C(
    "lateral veins 4--6 pairs, rather inconspicuous on both surfaces",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C("reticulations very faint", "leaf | venation | reticulation"),
  C("petiole 8--10 mm long", v("petiole_length", "8--10 mm")),
  C("Flowers pale green to whitish", k("flower_colour")),
  C(
    "calyx cupular at bud stage, accrescent in fruit",
    "calyx | shape",
    "calyx | persistence | accrescent"
  ),
  C(
    "petals c. 2 mm, connate below, forming an urceolate corolla",
    v("flower_petal_length", "c. 2 mm"),
    k("flower_shape"),
    petal_fusion("connate", "connate")
  ),
  C("stamens 4", n("flower_fertile_stamens_count", "4", em = male)),
  C(
    "filaments connate to a fleshy tube, c. 1.5 mm",
    filament_fusion("connate", "connate", em = male),
    "filaments | size | staminal tube"
  ),
  C(
    "anthers cordate, c. 0.5 mm",
    v("flower_anther_length", "c. 0.5 mm", em = male),
    "anthers | shape"
  ),
  C("pistillodes present", "pistillode | presence"),
  C("staminodal tube without anthers", "staminodes | description"),
  C(
    "ovary conical, tapering to a short style",
    "ovary | shape",
    "style | size"
  ),
  C(
    "stigmas 3, sessile",
    n(
      "flower_structural_carpels_count",
      "3",
      em = female,
      note = "Carpel number from the stigmas (placentation not axile)."
    )
  ),
  C("Fruits ovoid-ellipsoid", k("fruit_shape")),
  C(
    "green, maturing black",
    k("fruit_colour", "black", note = "Ripe colour.")
  ),
  C("c. 3 x 1.5 cm", lw("fruit", "c. 3 x 1.5 cm")),
  C(
    "with an enlarged pale red and fleshy calyx below",
    "calyx | colour | in fruit"
  ),
  C(
    "pericarp fleshy, c. 0.5 mm thick",
    k("fruit_fleshiness", note = "Printed under 'Seeds:'."),
    v(
      "fruit_wall_thickness",
      "c. 0.5 mm",
      note = "Pericarp thickness, printed under 'Seeds:'."
    )
  ),
  C("endocarp woody, c. 0.5 mm thick", "fruit | size | endocarp thickness")
)

ochanostachys <- taxon(
  "Ochanostachys",
  "genus",
  P(277),
  C("Trees", k("plant_growth_form")),
  C("Leaves spiral", k("leaf_arrangement")),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C("on simple or branched axillary spikes", k("inflorescence_type")),
  C(
    "calyx small, cup-shaped, 4--5-lobed, not accrescent",
    "calyx | shape",
    "calyx | division"
  ),
  C(
    "petals 4--5, almost free",
    n("flower_perianth_merism", "4--5"),
    "petals | fusion"
  ),
  C(
    "stamens 8--15, epipetalous, (1--)2(--3) on each petal",
    n("flower_fertile_stamens_count", "8--15"),
    "stamens | arrangement | epipetalous"
  ),
  C("filaments joined at base", filament_fusion("joined", "connate")),
  C("anthers globular to subglobular", "anthers | shape"),
  C(
    "disc hypogynous, fleshy, rather inconspicuous",
    "disc | description"
  ),
  C(
    "ovary superior, incompletely 3--4-chambered",
    k("flower_ovary_position"),
    "ovary | count | cells of an incompletely septate ovary"
  ),
  C("style short", "style | size"),
  C(
    "stigma 3-lobed",
    n("flower_structural_carpels_count", "3", note = stigma_note)
  ),
  C("ovules bitegmic, pendulous", "ovules | arrangement"),
  C(
    "placentation free basal",
    k("flower_gynoecium_placentation", "free basal", "basal")
  ),
  C("Fruit a drupe", k("fruit_type")),
  C("pericarp thin", "fruit | size | pericarp"),
  C("endocarp woody", "fruit | texture | endocarp"),
  C(
    "endosperm starchy; embryo small, apical",
    "seed | description | embryo and endosperm"
  )
)

ochanostachys_amentacea <- taxon(
  "Ochanostachys amentacea",
  "species",
  region = SS,
  P(278),
  C(
    "Small to medium-sized tree, to 30 m tall, 70 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 30 m"),
    v("plant_diameter_breast_height", "to 70 cm")
  ),
  C(
    "bole straight to (often) rather poorly formed",
    "bole | shape"
  ),
  C("at base shortly fluted or buttressed", k("stem_base_form")),
  C(
    "Bark grey-brown to reddish brown",
    k("bark_colour", "grey brown to reddish brown")
  ),
  C(
    "shedding off into thin, irregular scales, exposing lighter coloured patches, giving a dippled appearance",
    "bark | texture | shedding in scales, dippled"
  ),
  C(
    "inner bark finely fibrous, yellowish brown, with discrete droplets of white latex",
    "inner bark | colour",
    "inner bark | presence | latex"
  ),
  C("Sapwood hard, brownish yellow", "sapwood | colour"),
  C("Leaves usually glabrous", k("leaf_hairs_adult_leaves")),
  C("thinly leathery", k("leaf_constitution")),
  C("ovate-elliptic to elliptic-oblong", k("leaf_shape")),
  C("6--13 x 3--7 cm", lw("leaf", "6--13 x 3--7 cm")),
  C(
    "green and shiny above, yellowish green beneath when fresh",
    k("leaf_surface_colour", "green", "green", em = upper),
    k("leaf_surface_colour", "yellowish green", "green_yellow", em = lower),
    k("leaf_surface_reflectivity", "shiny above", em = upper)
  ),
  C("rather dull and brownish when dry", "leaf | colour | dried state"),
  C(
    "usually with blackish dots on both surfaces",
    "leaf | surface | dots"
  ),
  C("base cuneate or rounded", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C("apex acute to acuminate", k("leaf_apex_shape")),
  C(
    "lateral veins 4--6 pairs, rather distant, sunken above prominent below",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C(
    "intercostal veins scalariform, very fine and rather faint",
    "leaf | venation | intercostal veins"
  ),
  C(
    "stalk slender, 1.5--2.5 cm, with a faint, darker, 5 mm, apical knee",
    v("petiole_length", "1.5--2.5 cm"),
    k("petiole_shape", "slender", "slender"),
    "petiole | shape | apical knee"
  ),
  C(
    "Inflorescences simple or branched spikes to 12 cm long",
    k("inflorescence_type"),
    v("inflorescence_length", "to 12 cm")
  ),
  C("Flowers green", k("flower_colour")),
  C(
    "in opposite, well-spaced clusters",
    "inflorescence | arrangement | flower clusters"
  ),
  C("calyx 4--5-toothed, c. 1 mm", "calyx | division", "calyx | size"),
  C(
    "petals (3--)4(--5), ovate to ovate-oblong, c. 2.5 x 1.5 mm",
    n("flower_perianth_merism", "(3--)4(--5)"),
    lw("flower_petal", "c. 2.5 x 1.5 mm"),
    petal_shape("ovate oblong", "ovate oblong")
  ),
  C(
    "ovary depressed ovoid, striate, glabrous",
    "ovary | shape",
    "ovary | indumentum"
  ),
  C("style short, cylindrical", "style | shape"),
  C("Fruits subglobose", k("fruit_shape")),
  C("to 2 cm across", v("fruit_width", "to 2 cm")),
  C("on a slender peduncle of c. 2 mm", "fruit stalk | size"),
  C(
    "pericarp thin, exuding a milky gum",
    "fruit | description | pericarp gum"
  ),
  C("endocarp woody", "fruit | texture | endocarp"),
  C("Seeds subglobose", k("seed_shape"))
)

scorodocarpus <- taxon(
  "Scorodocarpus",
  "genus",
  P(278),
  C(
    "Garlic-smelling tree",
    k("plant_growth_form"),
    "plant | description | garlic smell"
  ),
  C("with straight bole", "bole | shape"),
  C("without buttresses", "bole | presence | buttresses"),
  C("Leaves spiral", k("leaf_arrangement")),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C(
    "in short racemes",
    k("inflorescence_type"),
    "inflorescence | size"
  ),
  C(
    "calyx small, cup-shaped, narrowly 4--5-toothed, not enlarged in fruit",
    "calyx | shape",
    "calyx | division"
  ),
  C("petals 4--5", n("flower_perianth_merism", "4--5")),
  P(281),
  C("hairy within", "petals | indumentum"),
  C(
    "stamens 8--10, in pairs, joined halfway down, and attached to the base of petal",
    n("flower_fertile_stamens_count", "8--10"),
    filament_fusion("joined attached", "connate adnate")
  ),
  C(
    "ovary superior, imperfectly 3--4-celled",
    k("flower_ovary_position"),
    "ovary | count | cells of an incompletely septate ovary"
  ),
  C("style elongate conical", style_shape("conical")),
  C(
    "stigma 3--4-lobed",
    n("flower_structural_carpels_count", "3--4", note = stigma_note)
  ),
  C(
    "ovule 1 in each cell, pendant",
    n("flower_ovules_per_functional_carpel_count", "1")
  ),
  C("placentation free", "ovary | arrangement | free placentation"),
  C("Fruit a drupe", k("fruit_type")),
  C("pericarp thin, fleshy", k("fruit_fleshiness")),
  C("endocarp woody", "fruit | texture | endocarp"),
  C(
    "endosperm fleshy, containing starch and tannin",
    "seed | description | endosperm"
  )
)

scorodocarpus_borneensis <- taxon(
  "Scorodocarpus borneensis",
  "species",
  region = SS,
  P(281),
  C(
    "Medium-sized to large tree, to 40 m tall, 80 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 40 m"),
    v("plant_diameter_breast_height", "to 80 cm")
  ),
  C(
    "all parts with garlic smell especially when crushed or cut",
    "plant | description | garlic smell"
  ),
  C("crown small, dense", k("plant_canopy_form"), "crown | size"),
  C("bole straight, to 25 m", "bole | shape", "bole | size"),
  C(
    "occasionally with small, low buttresses",
    k("stem_base_form", q = "occasionally")
  ),
  C(
    "Bark grey to dark red or brown, fissured and thinly rectangularly flaky",
    k("bark_colour"),
    k("bark_texture")
  ),
  C(
    "inner bark purplish red, inwards with coarse orange flecks",
    "inner bark | colour"
  ),
  C("Sapwood hard, yellow to reddish brown", "sapwood | colour"),
  C("Leaves coriaceous", k("leaf_constitution")),
  C(
    "shiny green above when fresh",
    k("leaf_surface_reflectivity", em = upper),
    k("leaf_surface_colour", "green", "green", em = upper)
  ),
  C("dull olive-green when dry", "leaf | colour | dried state"),
  C("glabrous", k("leaf_hairs_adult_leaves")),
  C("elliptic", k("leaf_shape")),
  C("10--22 x 4--9 cm", lw("leaf", "10--22 x 4--9 cm")),
  C("base cuneate to rounded", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C("apex acuminate", k("leaf_apex_shape")),
  C(
    "lateral veins 5--6 pairs, distant, curving upwards towards margin, flat above, very prominent beneath",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C("reticulation rather faint", "leaf | venation | reticulation"),
  C(
    "petiole 1.5--2 cm, thickened distally or almost at the leaf-base",
    v("petiole_length", "1.5--2 cm"),
    "petiole | shape | thickened distally"
  ),
  C(
    "Inflorescences racemose, to 4 cm, rusty to greyish puberulous",
    k("inflorescence_type"),
    v("inflorescence_length", "to 4 cm"),
    "inflorescence | indumentum"
  ),
  C(
    "Flowers white, c. 1.5 cm long",
    k("flower_colour"),
    v("flower_length", "c. 1.5 cm")
  ),
  C(
    "solitary or grouped in clusters of 2--3 along the rachis",
    "inflorescence | arrangement | flower clusters"
  ),
  C("pedicels c. 1.5--2 mm", v("pedicel_length", "c. 1.5--2 mm")),
  C("calyx small with wavy edges", "calyx | shape"),
  C(
    "petals white or creamy white, 8--10 x 2 mm",
    k("flower_colour"),
    lw("flower_petal", "8--10 x 2 mm")
  ),
  C(
    "woolly inside, reflexed",
    "petals | indumentum",
    "petals | arrangement | reflexed"
  ),
  C("anthers 3--4 mm", v("flower_anther_length", "3--4 mm")),
  C(
    "ovary yellowish green, tapering toward the thickish white style",
    "ovary | colour",
    "style | colour"
  ),
  C("Fruits globose", k("fruit_shape")),
  C(
    "green",
    k("fruit_colour", note = "Only colour printed; ripeness not stated.")
  ),
  C("c. 5 cm across", v("fruit_width", "c. 5 cm")),
  C("peduncle 1 cm", "fruit stalk | size"),
  C("pericarp thin and fleshy", k("fruit_fleshiness")),
  C(
    "endocarp woody with numerous vertical fibre-like hard strands",
    "fruit | texture | endocarp"
  ),
  C("Seeds subglobose", k("seed_shape")),
  S("Silviculture"),
  C("It is evergreen but slow-growing", k("leaf_phenology")),
  C(
    "Fruiting usually occurs during June--September",
    k(
      "fruiting_time",
      "nnnnnyyyynnn",
      "nnnnnyyyynnn",
      q = "usually",
      note = "Months as printed."
    )
  )
)

strombosia <- taxon(
  "Strombosia",
  "genus",
  P(283),
  C("Shrubs or trees", k("plant_growth_form")),
  C(
    "Young twigs distinctly zig-zag, smooth, light coloured, old ones often black",
    "twigs | shape | zig-zag",
    "twigs | colour"
  ),
  C("Leaves spirally arranged", k("leaf_arrangement")),
  C("pinnately veined", "leaf | venation"),
  C("glabrous", k("leaf_hairs_adult_leaves")),
  C(
    "lateral veins rather distant, ascending",
    "leaf | venation | lateral veins"
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C(
    "in sessile or shortly stalked cymes or clusters",
    k("inflorescence_type"),
    "inflorescence | arrangement | cluster has no level"
  ),
  C(
    "calyx cup-shaped, 5-lobed, accrescent and adnate to the pericarp almost to the top of the mature fruit",
    "calyx | shape",
    "calyx | persistence | accrescent"
  ),
  C(
    "petals 5, free, inner parts hairy",
    n("flower_perianth_merism", "5"),
    petal_fusion("free", "free"),
    "petals | indumentum"
  ),
  C(
    "stamens 5, adnate to the petals",
    n("flower_fertile_stamens_count", "5"),
    filament_fusion("adnate", "adnate")
  ),
  C("filaments flat, with simple hairs", "filaments | shape"),
  C("anthers dorsifixed", k("flower_anther_attachment")),
  C("disc prominent, 5-lobed", "disc | description"),
  C(
    "ovary partly sunken into the receptacle, almost entirely covered by the 5-lobed fleshy disc, 3--5-chambered",
    "ovary | arrangement | partly sunken into the receptacle",
    "ovary | count | chambers"
  ),
  C(
    "ovules 3--5 per locule, anatropous",
    "ovules | count | contradicts the family 'ovule solitary in each locule'"
  ),
  C(
    "placentation free central",
    k("flower_gynoecium_placentation", "free central", "free_central")
  ),
  C("style short", "style | size"),
  C(
    "stigmas subglobular, obscurely 3--5-lobed",
    n("flower_structural_carpels_count", "3--5", note = stigma_note),
    "stigma | shape"
  ),
  C("Fruits drupaceous", k("fruit_type")),
  C(
    "crowned by the persistent calyx and style base",
    "calyx | persistence"
  ),
  C("pericarp thin-fleshy", k("fruit_fleshiness")),
  C("mesocarp crustaceous or woody", "fruit | texture | mesocarp"),
  C(
    "embryo small, apical; endosperm fleshy and oily",
    "seed | description | embryo and endosperm"
  )
)

strombosia_javanica <- taxon(
  "Strombosia javanica",
  "species",
  region = SS,
  P(284),
  C(
    "Tree to 40 m tall, 100 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 40 m"),
    v("plant_diameter_breast_height", "to 100 cm")
  ),
  C("bole straight, often with knobs", "bole | shape"),
  C(
    "crown dense and narrow",
    k("plant_canopy_form"),
    "crown | shape | narrow"
  ),
  C(
    "Bark yellowish grey, shallowly irregularly fissured",
    k("bark_colour"),
    k("bark_texture")
  ),
  C("inner bark pinkish, fibrous", "inner bark | colour"),
  C("Sapwood pale yellow", "sapwood | colour"),
  C("Leaves elliptic-oblong", k("leaf_shape")),
  C(
    "(10--)12--18(--24) x 4--8 cm",
    lw("leaf", "(10--)12--18(--24) x 4--8 cm")
  ),
  C("thick membranous to subcoriaceous", k("leaf_constitution")),
  C(
    "drying yellowish olivaceous or brownish",
    "leaf | colour | dried state"
  ),
  C(
    "smooth and shiny above",
    k("leaf_surface_reflectivity", em = upper),
    "leaf | surface | smooth"
  ),
  C("without pellucid-dots", "leaf | surface | pellucid dots"),
  C("base obtuse to rounded", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C("apex subacuminate", k("leaf_apex_shape")),
  C(
    "lateral veins 5--7 pairs, conspicuous and raised below, flat above",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C(
    "petiole slightly swollen distally, 1.5--2 cm",
    v("petiole_length", "1.5--2 cm"),
    "petiole | shape | swollen distally"
  ),
  C(
    "Flowers solitary or in 3--7-flowered fascicles",
    "inflorescence | arrangement | solitary or fascicle; fascicle has no level"
  ),
  C(
    "calyx disc-shaped, 4--5 angular, teeth obscure, c. 3 mm",
    "calyx | shape",
    "calyx | size"
  ),
  C(
    "petals greenish white, reflexed at apex, densely hairy inside, glabrous outside, ovate-lanceolate, 8--10 x 2--3 mm",
    k("flower_colour", "greenish white"),
    lw("flower_petal", "8--10 x 2--3 mm"),
    "petals | indumentum",
    petal_shape("ovate lanceolate", "ovate lanceolate")
  ),
  C("filaments ciliate at the apex", "filaments | indumentum"),
  C(
    "anthers ovate-oblong, c. 0.5 mm",
    v("flower_anther_length", "c. 0.5 mm"),
    "anthers | shape"
  ),
  C("ovary deeply 5-furrowed lengthwise", "ovary | surface"),
  C("style columnar", "style | shape"),
  C(
    "stigma obscurely 5-lobed",
    n("flower_structural_carpels_count", "5", note = stigma_note)
  ),
  C("Fruits ovoid", k("fruit_shape")),
  C("2--3.5 x 1.5--2 cm", lw("fruit", "2--3.5 x 1.5--2 cm")),
  C(
    "green",
    k("fruit_colour", note = "Only colour printed; ripeness not stated.")
  ),
  C(
    "with thin and fleshy pericarp and woody endocarp",
    k("fruit_fleshiness"),
    "fruit | texture | endocarp"
  ),
  C(
    "apex truncate, crowned by the remains of the calyx, disc and style",
    "fruit | shape | apex"
  )
)

strombosia_ceylanica <- taxon(
  "Strombosia ceylanica",
  "species",
  region = SS,
  P(284),
  C(
    "Small to medium-sized tree, 40 m tall, 60 cm diameter",
    k("plant_growth_form"),
    v(
      "plant_height",
      "40 m",
      note = "Printed '40 m tall' without 'to'; may be a maximum."
    ),
    v(
      "plant_diameter_breast_height",
      "60 cm",
      note = "Printed '60 cm diameter' without 'to'; may be a maximum."
    )
  ),
  C("crown dense", k("plant_canopy_form")),
  C(
    "bole straight, closely branched, sometimes buttressed",
    k("stem_base_form", "sometimes buttressed"),
    "bole | shape",
    "bole | branching"
  ),
  C("Bark grey to brown", k("bark_colour")),
  C(
    "peeling off in scroll-shaped patches or scales",
    "bark | texture | peeling in scrolls or scales"
  ),
  C("inner bark reddish brown", "inner bark | colour"),
  C("Sapwood hard, orange-brown", "sapwood | colour"),
  C("Leaves subcoriaceous", k("leaf_constitution")),
  C("elliptic to ovate-oblong", k("leaf_shape")),
  C(
    "8--15(--25) x 3--7(--11) cm",
    lw("leaf", "8--15(--25) x 3--7(--11) cm")
  ),
  C(
    "shiny above when fresh",
    k("leaf_surface_reflectivity", em = upper)
  ),
  C(
    "drying dull or greenish brown or glaucous green",
    "leaf | colour | dried state"
  ),
  C(
    "conspicuously parchment-like, distinctly pellucid-punctulate",
    "leaf | surface | parchment-like, pellucid dots"
  ),
  C("base cuneate to rounded", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C("apex shortly acuminate", k("leaf_apex_shape")),
  C(
    "lateral veins 5--8 pairs, ascending, curved, faint above, slightly raised beneath",
    "lateral veins | count",
    "lateral veins | surface | relief"
  ),
  C("intercostal veins invisible", "leaf | venation | intercostal veins"),
  C(
    "Flowers in clusters or fascicles of 3--6",
    "inflorescence | count | flowers per cluster"
  ),
  C(
    "almost sessile or with 1--2 mm pedicels",
    v(
      "pedicel_length",
      "1--2 mm",
      note = "Flowers 'almost sessile or with' pedicels of this length."
    )
  ),
  C(
    "arising from small woody-warts",
    "inflorescence | arrangement | on woody warts"
  ),
  C(
    "calyx 5-lobed, lobes ovate, obtuse, ciliate",
    "calyx | division",
    "calyx | shape"
  ),
  C(
    "petals 5, greenish white, oblong, hairy inside, glabrous outside",
    n("flower_perianth_merism", "5"),
    k("flower_colour", "greenish white"),
    petal_shape("oblong", "oblong"),
    "petals | indumentum"
  ),
  C("anthers ovate", "anthers | shape"),
  C(
    "ovary semi-inferior",
    k("flower_ovary_position", "semi-inferior", "half_inferior")
  ),
  C("disc conical, faintly 5-lobed", "disc | description"),
  C(
    "style filiform, 2--4 mm",
    v("flower_style_length", "2--4 mm"),
    style_shape("filiform")
  ),
  C(
    "Fruits roundish to subglobose",
    k("fruit_shape", "roundish subglobose", "globoid")
  ),
  C("c. 2--2.5 cm across", v("fruit_width", "c. 2--2.5 cm")),
  C("attenuate at base at maturity", "fruit | shape | base"),
  C(
    "apex with the persistent tiny style",
    "style | persistence"
  ),
  C(
    "pericarp thinly fleshy, pink to purple, rugose or tuberculate",
    k("fruit_fleshiness"),
    k("fruit_colour"),
    k("fruit_surface_texture")
  ),
  C("endocarp thinly woody", "fruit | texture | endocarp"),
  C("Seeds c. 1.2 cm across", v("seed_width", "c. 1.2 cm"))
)

own <- bind_rows(
  family,
  anacolosa,
  anacolosa_frutescens,
  harmandia,
  harmandia_mekongensis,
  ochanostachys,
  ochanostachys_amentacea,
  scorodocarpus,
  scorodocarpus_borneensis,
  strombosia,
  strombosia_javanica,
  strombosia_ceylanica
)
flags <- distinct(own, block, rank)

# ---- section paragraphs, copy-down, output -----------------------------------
sections <- read_csv(
  file.path(raw_dir, "section_text.csv"),
  col_types = "ccic"
) |>
  transmute(
    block = taxon_name,
    population_region = if_else(
      flags$rank[match(block, flags$block)] == "species",
      SS,
      NA_character_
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

members <- flags |>
  filter(rank == "species") |>
  mutate(genus = word(block, 1), group = NA_character_, species = block)
stopifnot(all(sections$block %in% flags$block))
copied <- own |>
  mutate(pdf_page = printed_page - page_offset) |>
  (\(d) {
    flora_copy_down(
      filter(d, rank %in% c("family", "genus")),
      filter(d, rank == "species"),
      members
    )
  })()
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(
    .default = "c",
    pdf_page = "i",
    printed_page = "i"
  ),
  na = ""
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
  bind_rows(select(manual, -in_traits.yml)) |>
  mutate(taxon_name = fct_inorder(taxon_name)) |>
  mutate(
    taxon_name = fct_relevel(taxon_name, flags$block)
  ) |>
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

key_flag <- "Described only in an annotation in the key to genera; growth form scored at species rank (raw/manual_rows.csv), rest of the annotation unmapped."
flags |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status = "accepted",
    flag = case_when(
      block %in% c("Harmandia", "Ochanostachys", "Scorodocarpus") ~
        "Monotypic genus.",
      .default = NA_character_
    )
  ) |>
  bind_rows(
    distinct(manual, taxon_name, taxon_rank) |>
      mutate(status = "key annotation", flag = key_flag)
  ) |>
  left_join(
    out |>
      filter(!is.na(trait)) |>
      count(taxon_name, name = "n_mapped_rows"),
    by = "taxon_name"
  ) |>
  select(taxon_name, taxon_rank, status, n_mapped_rows, flag) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")
